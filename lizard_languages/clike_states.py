"""Function recognition shared by C-like language readers."""

import re
from .code_reader import CodeStateMachine
from .clike_brackets import bracket_spelling


CPP_CONDITIONAL_START = frozenset(("if", "ifdef", "ifndef"))
CPP_CONDITIONAL_ALTERNATIVES = frozenset(("elif", "elifdef", "elifndef", "else"))
CPP_CONDITIONAL_DIRECTIVES = CPP_CONDITIONAL_START | CPP_CONDITIONAL_ALTERNATIVES | {"endif"}


def _starts_return_argument(tokens, groups, branches, directive_pattern, allow_names):
    """Whether the brace before the tokens starts an argument of the return type.

    A less-than comparison can leave an unmatched angle before the real body.
    An argument has no top-level statement, and its template continues after it.
    The whole return type must also close before its body. Otherwise a macro or
    a digraph hides a bracket, and the body would go unnoticed.

    This must hold on every path through the conditionals. A path is its open
    groups, and whether it just closed a brace that the type must continue.
    Another spelling of a directive hides the paths, so it stops the search. So
    does a line splice, or code after a comment on the line of a directive.

    After a closed angle or a conditional, the open angle can be a comparison or
    belong to another path. The brace can then be the body, and a name in it may
    be a macro that opens another brace.
    """
    path = groups + ("}",), False
    # The path at the start of each open conditional, and the paths around the
    # current alternative. The first one skips all alternatives. It is None if
    # it does not contain the brace.
    conditionals = [((branch, False), [None]) for branch in branches]
    previous = "{"
    for token in tokens:
        groups, after_brace = path
        if "??/" in token or (token[0] in "\\#" and "\\" in token):
            return False
        if token.startswith("#"):
            directive = directive_pattern.match(token)
            path = _return_path_after_directive(directive, path, conditionals)
            if path is None:
                return False
            allow_names = allow_names and directive.group(1) not in CPP_CONDITIONAL_DIRECTIVES
            previous = "#"
        elif previous == "#" and token[0] != "\n":
            return False
        elif token.isspace():
            if previous == "#":
                previous = token
        elif not token.startswith(("//", "/*")):
            token = bracket_spelling(token) or token
            if _stops_return_type(token, previous, groups):
                return False
            if after_brace and token not in (">", "]", ",", ".", "==", "!="):
                return False
            if not allow_names and "}" in groups and _NAME.match(token):
                return False
            if not groups and token in ("{", ";"):
                return not any(
                    other and (other[1] or "}" in other[0]) for _, others in conditionals for other in others)
            allow_names = allow_names and not _makes_angle_unclear(token, groups)
            groups = _next_return_groups(groups, token)
            path = groups, token == "}" and groups[-1] in (">", "]")
            previous = token
    return False


def _return_path_after_directive(directive, path, conditionals):
    """The path that continues after the directive, or None to stop the search."""
    name = directive and directive.group(1)
    if name in CPP_CONDITIONAL_START:
        conditionals.append((path, [path]))
    elif conditionals and name in CPP_CONDITIONAL_ALTERNATIVES:
        start, others = conditionals[-1]
        others.append(path)
        if name == "else":
            others[0] = None
        path = start
    elif conditionals and name == "endif":
        groups, after_brace = path
        others = [other for other in conditionals.pop()[1] if other]
        if any(other[0] != groups for other in others):
            return None
        path = groups, after_brace or any(other[1] for other in others)
    elif not name or name in CPP_CONDITIONAL_DIRECTIVES:
        return None
    return path


def _stops_return_type(token, previous, groups):
    """Whether the token cannot belong to a return type with these open groups."""
    if not groups:
        return not _TYPE_OR_BODY_TOKEN.match(token)
    if groups[-1] == "}" and groups[-2] != "}" and (token == ";" or _STATEMENT.match(previous[-1:] + token)):
        return True
    if token == ";":
        return groups[-1] not in (")", "}")
    return previous + token in ("%:", "??", "<%") or groups[-1] == ">" and token in (")", "]", "}")


def _makes_angle_unclear(token, groups):
    """Whether a brace after the token can follow a comparison instead of an open angle."""
    return token == ">" and groups[-1:] != ("}",)


def _next_return_groups(groups, token):
    """The closing brackets that a return type still needs after the token."""
    if groups and token == groups[-1]:
        return groups[:-1]
    end = _RETURN_GROUP_END.get(token)
    inside = groups[-1] if groups else None
    # Inside these two, a macro or a digraph can close any other bracket.
    if end is None or (inside in (")", "}") and end != inside) or (inside == "]" and end == ">"):
        return groups
    return groups + (end,)


_RETURN_GROUP_END = {"(": ")", "[": "]", "{": "}", "<": ">"}
_NAME = re.compile(r"[^\W\d]")
# Two words without an operator start a statement, or one is a macro.
_STATEMENT = re.compile(r"[\w)\]}>]\w")
_TYPE_OR_BODY_TOKEN = re.compile(r"\w|::|&|[*<([={;]$")


# pylint: disable=R0903
class CLikeStates(CodeStateMachine):
    ''' This is the reader for C, C++ and Java. '''
    parameter_bracket_open = '(<'
    parameter_bracket_close = ')>'

    def __init__(self, context):
        super(CLikeStates, self).__init__(context)
        self.bracket_stack = []
        self._saved_tokens = []
        self._return_branches = []
        self._return_groups = ()
        self._return_angle_unclear = False

    def try_new_function(self, name):
        self.context.try_new_function(name)
        self._state = self._state_function
        if name == 'operator':
            self._state = self._state_operator

    def _state_global(self, token):
        if token[0].isalpha() or token[0] in '_~':
            self.try_new_function(token)
        elif token == '[':
            # Check if this might be a lambda expression (C++ only)
            # Java doesn't have lambda expressions, so skip lambda detection for Java
            if not hasattr(self, 'class_name'):  # JavaStates has class_name attribute
                self._state = self._state_lambda_check

    def _state_function(self, token):
        if token == '(':
            self.next(self._state_dec, token)
        elif token == '::':
            self.context.add_to_function_name(token)
            self.next(self._state_name_with_space)
        elif token == '<':
            self.next(self._state_template_in_name, token)
        else:
            self.next(self._state_global, token)

    @CodeStateMachine.read_inside_brackets_then("<>", "_state_function")
    def _state_template_in_name(self, token):
        self.context.add_to_function_name(token)

    def _state_operator(self, token):
        if token != '(':
            self._state = self._state_operator_next
        self.context.add_to_function_name(' ' + token)

    def _state_operator_next(self, token):
        if token == '(':
            self._state_function(token)
        elif token in (';', '{', '}'):
            # Keep '=' for split compound operators such as '%='.
            self.next(self._state_global, token)
        else:
            self.context.add_to_function_name(' ' + token)

    def _state_name_with_space(self, token):
        self._state = self._state_operator \
            if token == 'operator' else self._state_function
        self.context.add_to_function_name(token)

    @CodeStateMachine.read_inside_brackets_then("()", "_state_dec_to_imp")
    def _state_dec(self, token):
        digraph = bracket_spelling(token)
        if token in self.parameter_bracket_open or digraph == '[':
            self.bracket_stack.append(token)
        elif token in self.parameter_bracket_close or digraph == ']':
            if self.bracket_stack:
                self.bracket_stack.pop()
            else:
                self.next(self._state_global)
        elif len(self.bracket_stack) == 1:
            if token != 'void':  # void is a reserved keyword, meaning no parameters
                self.context.parameter(token)
            return
        self.context.add_to_long_function_name(token)

    def _state_dec_to_imp(self, token):
        if token in ('const', '&', '&&'):
            self.context.add_to_long_function_name(" " + token)
        elif token == 'throw':
            self._state = self._state_throw
        elif token == 'throws':
            self._state = self._state_throws
        elif token == '->':
            self._return_groups = ()
            self._return_angle_unclear = False
            self._state = self._state_trailing_return
        elif token == 'noexcept':
            self._state = self._state_noexcept
        elif token == '(':
            long_name = self.context.current_function.long_name
            self.try_new_function(long_name)
            self._state_function(token)
        elif token == '{':
            self.next(self._state_entering_imp, "{")
        elif token == ":":
            self._state = self._state_initialization_list
        elif token == "[":
            self._state = self._state_attribute
            self._state(token)
        elif not (token[0].isalpha() or token[0] == '_'):
            self.context.abandon_declaration()
            self.next(self._state_global, token)
        else:
            self._state = self._state_old_c_params
            self._saved_tokens = [token]

    @CodeStateMachine.read_inside_brackets_then("()")
    def _state_throw(self, _):
        self._state = self._state_dec_to_imp

    @CodeStateMachine.read_until_then(';{')
    def _state_throws(self, token, _):
        self._state = self._state_dec_to_imp
        self._state(token)

    def _state_noexcept(self, token):
        if token == '(':
            self._state = self._state_throw
        else:
            self._state = self._state_dec_to_imp
        self._state(token)

    def _state_trailing_return(self, token):
        token = bracket_spelling(token) or token
        groups = self._return_groups
        if (token == '{' and not groups) or (token == ';' and groups[-1:] not in ((")",), ("}",))):
            self._state = self._state_dec_to_imp
            self._state(token)
        else:
            self._return_groups = _next_return_groups(groups, token)
            self._return_angle_unclear = self._return_angle_unclear or _makes_angle_unclear(token, groups)

    def return_brace_needs_check(self):
        return (self._state == self._state_trailing_return and
                self._return_groups[-1:] in ((">",), ("]",)))

    def check_return_brace(self, following, directive_pattern):
        if not _starts_return_argument(
                following, self._return_groups, self._return_branches, directive_pattern,
                not self._return_angle_unclear):
            self._return_groups = ()

    def read_preprocessor_branch(self, directive):
        in_return_type = self._state == self._state_trailing_return
        self._return_angle_unclear = in_return_type
        if directive in CPP_CONDITIONAL_START:
            self._return_branches.append(self._return_groups if in_return_type else ())
        elif self._return_branches:
            if directive == "endif":
                self._return_branches.pop()
            elif in_return_type:
                # Each alternative starts with the groups open before the first one.
                self._return_groups = self._return_branches[-1]

    def _state_old_c_params(self, token):
        self._saved_tokens.append(token)
        if len(self._saved_tokens) == 2 and token in (';', '=', '{'):
            self._saved_tokens = []  # one trailing specifier, e.g. override
            self._state_dec_to_imp(token)
        elif token == ';':
            self._saved_tokens = []
            self._state = self._state_dec_to_imp
        elif token == '(' and len(self._saved_tokens) == 2 and self._saved_tokens[0] == 'requires':
            self._saved_tokens = []
            self.next(self._state_throw, token)
        elif token in ('{', '('):
            self._state = self._state_global
            for tkn in self._saved_tokens:
                self._state(tkn)

    def _state_initialization_list(self, token):
        self._state = self._state_one_initialization
        if token == '{':
            self.next(self._state_entering_imp, "{")

    @CodeStateMachine.read_until_then('({')
    def _state_one_initialization(self, token, _):
        if token == "(":
            self._state = self._state_initialization_value1
        else:
            self._state = self._state_initialization_value2
        self._state(token)

    @CodeStateMachine.read_inside_brackets_then("()")
    def _state_initialization_value1(self, _):
        self._state = self._state_initialization_list

    @CodeStateMachine.read_inside_brackets_then("{}")
    def _state_initialization_value2(self, _):
        self._state = self._state_initialization_list

    def _state_entering_imp(self, token):
        self.context.confirm_new_function()
        self.next(self._state_imp, token)

    @CodeStateMachine.read_inside_brackets_then("{}")
    def _state_imp(self, _):
        self._state = self._state_global

    @CodeStateMachine.read_inside_brackets_then("[]", "_state_dec_to_imp")
    def _state_attribute(self, _):
        "Ignores function attributes with C++11 syntax, i.e., [[ attribute ]]."
        pass

    def _state_lambda_check(self, token):
        """Check if this is a lambda expression or a function attribute."""
        if token == ']':
            # This is an empty capture list [](params)
            self._state = self._state_lambda_params
        elif token == '[':
            # This is a function attribute [[attribute]]
            self._state = self._state_attribute
        else:
            # This is a lambda with capture list [capture](params)
            self._state = self._state_lambda_capture

    def _state_lambda_params(self, token):
        """Handle lambda parameters and body."""
        if token == '(':
            # Start of parameter list
            self.bracket_stack.append('(')
            self._state = self._state_lambda_param_list
        else:
            # No parameters, check for body or go back to global
            self._state = self._state_lambda_body
            self._state(token)

    def _state_lambda_param_list(self, token):
        """Handle lambda parameter list with proper bracket tracking."""
        if token == '(':
            self.bracket_stack.append('(')
        elif token == ')':
            if self.bracket_stack and self.bracket_stack[-1] == '(':
                self.bracket_stack.pop()
                if not self.bracket_stack:
                    # End of parameter list, check for body
                    self._state = self._state_lambda_body
        elif token in ('<', '['):
            self.bracket_stack.append(token)
        elif token == '>' and self.bracket_stack and self.bracket_stack[-1] == '<':
            self.bracket_stack.pop()
        elif token == ']' and self.bracket_stack and self.bracket_stack[-1] == '[':
            self.bracket_stack.pop()

    def _state_lambda_body(self, token):
        """Skip qualifiers and return types until the body or declaration ends."""
        if token == '{':
            # Start of lambda body
            self.bracket_stack.append('{')
            self._state = self._state_lambda_body_skip
        elif token in (';', ',', ')'):
            # Lambda declaration ended, return to global
            self._state = self._state_global
            self._state(token)

    def _state_lambda_body_skip(self, token):
        """Skip lambda body with proper brace tracking."""
        if token == '{':
            self.bracket_stack.append('{')
        elif token == '}':
            if self.bracket_stack and self.bracket_stack[-1] == '{':
                self.bracket_stack.pop()
                if not self.bracket_stack:
                    # End of lambda body
                    self._state = self._state_global

    def _state_lambda_capture(self, token):
        """Handle lambda capture list."""
        if token == ']':
            # End of capture list, now expect parameters
            self._state = self._state_lambda_params
        # Otherwise, continue in capture list


class CppStates(CLikeStates):  # pylint: disable=R0903
    _initializer_type = None
    _function_try = None
    _handler_end = None

    def _state_function(self, token):
        if token == "=":
            self._state = self._state_initializer_start
        else:
            super()._state_function(token)

    def _state_initializer_start(self, token):
        self._state = self._state_global
        self._state(token)
        if token in ("sizeof", "decltype"):
            self._initializer_type = self.context.current_function

    def _state_dec_to_imp(self, token):
        if token == "try":
            # A function-try-block: the handlers after the body belong
            # to the function, so it stays open until they end.
            self._function_try = self.context.current_function
            self.context.confirm_new_function()
            self.context.add_bare_nesting()
        elif token == "{" and self.context.current_function is self._initializer_type:
            # An operand in an initializer can resemble a function declaration.
            self._initializer_type = None
            self.br_count = 1
            self._state = self._state_initializer
        else:
            super()._state_dec_to_imp(token)

    def _state_entering_imp(self, token):
        if self._function_try is self.context.current_function:
            self.next(self._state_try_body, token)
        else:
            super()._state_entering_imp(token)

    @CodeStateMachine.read_inside_brackets_then("{}", "_state_handlers")
    def _state_try_body(self, _):
        if not self.br_count:
            function = self.context.current_function
            self._handler_end = (
                function.end_line, function.nloc, function.token_count)

    def _state_handlers(self, token):
        if token == "catch":
            self._state = self._state_handler
        else:
            self._end_function_try()
            self.next(self._state_global, token)

    @CodeStateMachine.read_until_then("{")
    def _state_handler(self, token, _):
        self.next(self._state_try_body, token)

    def _end_function_try(self):
        """End the function at its last handler. The token after it has
        already been counted in the function: it counts outside instead."""
        function = self.context.current_function
        end_line, nloc, token_count = self._handler_end
        extra_nloc = function.nloc - nloc
        extra_tokens = function.token_count - token_count
        function.end_line, function.nloc = end_line, nloc
        function.token_count = token_count
        self._function_try = None
        self.context.pop_nesting()
        self.context.current_function.nloc += extra_nloc
        self.context.current_function.token_count += extra_tokens

    def statemachine_before_return(self):
        if self._state == self._state_handlers:
            self._end_function_try()

    def _state_template_in_name(self, token):
        if token == "<":
            if not self.br_count:
                self._state = self._state_template_start
            self.br_count += 1
        elif token == ">":
            self.br_count -= 1
        self.context.add_to_function_name(token)
        if not self.br_count:
            self._state = self._state_function

    def _state_template_start(self, token):
        self._state = self._state_shift_or_digraph if token == "<" else self._state_template_in_name
        self._state_template_in_name(token)

    def _state_shift_or_digraph(self, token):
        if token == "::":
            # This can qualify the shift operand or be part of '<::>'.
            self.context.add_to_function_name(token)
            return
        # The tokenizer joins ':=' when the capture starts with '<:='.
        if token in (":", ":=") or (token == ">" and self.context.current_function.name.endswith("::")):
            self._state = self._state_template_in_name
        else:
            self.br_count = 0
            self._state = self._state_initializer
        self._state(token)

    def _state_initializer(self, token):
        # A braced operand can contain semicolons, as in a lambda body.
        if token in (";", "}") and not self.br_count:
            self._state = self._state_global
        elif token == "{":
            self.br_count += 1
        elif token == "}":
            self.br_count -= 1

'''
Language parser for C, C++ -like languages.
'''

import re
import itertools
from .token_pattern import compiled_token_pattern, tokens_in_span
from .code_reader import CodeStateMachine, CodeReader
from .clike_states import CLikeStates

# Raw strings end only at the opening delimiter, which has at most 16 d-chars.
_CPP_RAW_STRING_TOKEN = (
    r'|(?:u8|u|U|L)?R"(?P<cpp_raw_delimiter>[^\s()\\]{0,16})'
    r'\(.*?\)(?P=cpp_raw_delimiter)"')
# In C and C++, a backslash at the end of a line continues a // comment on the next line.
_C_LINE_COMMENT = r"|\/\/(?:\\\n|[^\n])*"


class CCppCommentsMixin(object):  # pylint: disable=R0903

    @staticmethod
    def get_comment_from_token(token):
        if token.startswith("/*") or token.startswith("//"):
            return token[2:]


def clike_tokens(source_code, addition='', token_class=None):
    """The tokens of a C-like language, in which a // comment ends at its line."""
    return tokens_in_span(clike_token_pattern(addition), source_code, 0, len(source_code), token_class)


def clike_token_pattern(addition=''):
    addition = _CPP_RAW_STRING_TOKEN + \
        r"|(?:\d*\.\d+(?:[eE][-+]?\d+)?)" + \
        r"|(?:\d+\.(?:\d+)?(?:[eE][-+]?\d+)?)" + \
        addition
    return compiled_token_pattern(addition)


# pylint: disable=R0903
class CLikeReader(CodeReader, CCppCommentsMixin):
    ''' This is the reader for C, C++ and Java. '''

    ext = ["c", "cpp", "cc", "cxx", "h", "hh", "hpp"]
    language_names = ['cpp', 'c']
    macro_pattern = re.compile(r"#\s*(\w+)\s*(.*)", re.M | re.S)

    def __init__(self, context):
        super(CLikeReader, self).__init__(context)
        self.parallel_states = (
                CLikeStates(context),
                CLikeNestingStackStates(context),
                CppRValueRefStates(context, self.conditions))

    @staticmethod
    def generate_tokens(source_code, addition='', token_class=None):
        return clike_tokens(source_code, addition + _C_LINE_COMMENT, token_class)

    def _read_macro_directive(self, directive, definition):
        for state in self.parallel_states:
            if isinstance(state, CppRValueRefStates):
                state.read_macro_directive(directive, definition)
                break

    def preprocess(self, tokens):
        tilde = False
        for token in tokens:
            if token == '~':
                tilde = True
            elif tilde:
                tilde = False
                yield "~" + token
            elif not token.isspace() or token == '\n':
                macro = self.macro_pattern.match(token)
                if macro:
                    if macro.group(1) in ('if', 'ifdef', 'elif'):
                        self.context.add_condition()
                    elif macro.group(1) == 'include':
                        yield "#include"
                        yield macro.group(2) or "\"\""
                    for _ in macro.group(2).split('\n')[1:]:
                        yield '\n'
                    if macro.group(1) in _MacroPrefixDefinitions.DIRECTIVES:
                        self._read_macro_directive(macro.group(1), macro.group(2))
                else:
                    yield token


class CppRValueRefStates(CodeStateMachine):
    # pylint: disable=R0903

    # Shared headers can use C identifiers such as bool and wchar_t.
    _REFERENCE_TYPE_KEYWORDS = {
        "auto", "char", "short", "int", "long", "signed", "unsigned", "float", "double", "const", "volatile",
    }
    _REFERENCE_END = {">", ")", ",", ";"}
    _IDLE_TOKENS = {"&&", "typedef", "(", "["}
    _REFERENCE_SCAN_TOKENS = {"=", ";", "{", "}", ")", "&&", "[", "("}
    _LAMBDA_BEFORE = {"=", "(", "return", "co_return", "?", "&&", "||", "!", "+", "{", ",", ":"}
    _LAMBDA_GROUP_TOKENS = set("[](){}<>;=")
    _LAMBDA_IDLE_TOKENS = _LAMBDA_GROUP_TOKENS | _IDLE_TOKENS
    _LAMBDA_SCAN_TOKENS = _LAMBDA_GROUP_TOKENS | _REFERENCE_SCAN_TOKENS
    _LABEL_ADDRESS_PREFIX = {"(", "==", "!=", "not_eq", "!", "not", "sizeof", "__extension__"}
    _PARAMETER_TYPE_KEYWORDS = _REFERENCE_TYPE_KEYWORDS | {"bool", "wchar_t", "char8_t", "char16_t", "char32_t"}
    _NON_LOGICAL_AND = "operator or label"
    _GROUPED_OPERAND = "grouped operand"
    _GROUPED_SUBSCRIPT = "grouped subscript"

    def __init__(self, context, conditions):
        super().__init__(context)
        self._conditions = conditions
        self._recognize_references = context is not None and not context.fileinfo.filename.lower().endswith(".c")
        # Track whether a counted && can still be deducted at an initializer.
        self._initializer_deduction = None
        self._type_before_paren = False
        self._lambda = None
        self._events = self._IDLE_TOKENS
        self._macro_definitions = _MacroPrefixDefinitions()
        self._prefix_macros = set()
        self._macro_candidate = False
        self._macro_prefix_depth = 0

    def read_macro_directive(self, directive, definition):
        if self._recognize_references:
            self._prefix_macros = self._macro_definitions.read(directive, definition)

    def __call__(self, token, reader=None):
        events = self._events
        if events is None or token in events:
            self._state(token)
        if self._prefix_macros:
            self._track_macro_prefix(token)
        self.last_token = token

    def _track_macro_prefix(self, token):
        if self._macro_prefix_depth:
            if token == "," and self._macro_prefix_depth == 1:
                self._macro_prefix_depth = 0
            elif token == "(":
                self._macro_prefix_depth += 1
            elif token == ")":
                self._macro_prefix_depth -= 1
        elif token == "(" and self._macro_candidate:
            self._macro_prefix_depth = 1
        self._macro_candidate = token in self._prefix_macros and self.last_token in self._LAMBDA_BEFORE

    def _set_state(self, state, events=None):
        self._state = state
        self._events = events

    def _state_global(self, token):
        if token == "&&":
            self._initializer_deduction = None
            self._read_reference(token)
        elif token == "typedef":
            self._set_state(self._typedef)
        elif token == "(" and self._recognize_references:
            self._type_before_paren = self.last_token in self._REFERENCE_TYPE_KEYWORDS
        elif token == "[" and self.last_token in self._LAMBDA_BEFORE and self._recognize_references:
            if self._lambda is None:
                self._lambda = _LambdaHeader()
                self._track_lambda(self._lambda)
            elif self._lambda.in_group:
                self._lambda = _LambdaHeader(self._lambda)

    def _read_reference(self, token):
        self._set_state(self._r_value_ref, self._REFERENCE_SCAN_TOKENS)
        if not self._counts_and(token):
            return
        previous = self.last_token
        if self._initializer_deduction is None:
            self._initializer_deduction = True
        if (self._initializer_deduction is not False and
                (previous in self._LABEL_ADDRESS_PREFIX or (previous == "operator" and self._recognize_references))):
            self._initializer_deduction = self._NON_LOGICAL_AND
        # A stand-alone && can be a macro argument. An operator name is also separate.
        if not self._recognize_references or previous in ("operator", ","):
            return
        if previous == "(":
            if self._type_before_paren:
                self._set_state(self._read_unnamed_reference_end)
        elif previous in self._REFERENCE_TYPE_KEYWORDS:
            self.context.add_condition(-1)
            self._initializer_deduction = False
        else:
            self._set_state(self._read_reference_end)

    def _read_unnamed_reference_end(self, token):
        if token == ")":
            self.context.add_condition(-1)
        self._continue_reference(token)

    def _read_reference_end(self, token):
        if token == "...":
            return
        if token == "," and self._macro_prefix_depth == 1:
            self._set_state(self._read_macro_prefix_suffix)
            return
        # The ellipsis before a closing parenthesis can belong to a logical fold.
        if token in self._REFERENCE_END and (self.last_token != "..." or token in (">", ",")):
            self.context.add_condition(-1)
            self._initializer_deduction = False
        elif self._lambda is not None and self._lambda.in_parameter and token.isidentifier():
            self._lambda.references += 1
        self._continue_reference(token)

    def _read_macro_prefix_suffix(self, token):
        # With an empty suffix, the first argument can be a cast type.
        if token == ")":
            self.context.add_condition(-1)
        self._initializer_deduction = False
        self._continue_reference(token)

    def _continue_reference(self, token):
        self._set_state(self._r_value_ref, self._REFERENCE_SCAN_TOKENS)
        if token in self._REFERENCE_SCAN_TOKENS:
            self._r_value_ref(token)

    def _r_value_ref(self, token):
        if token == "&&":
            self._read_reference(token)
            return
        if token in ("[", "("):
            if token == "(":
                if self.last_token == "&&" and self._initializer_deduction is True:
                    self._initializer_deduction = self._GROUPED_OPERAND
                elif (self._initializer_deduction == self._GROUPED_OPERAND and
                      self._recognize_references and self.last_token not in ("&&", "(")):
                    self._set_state(self._read_grouped_argument)
            elif self._initializer_deduction == self._GROUPED_OPERAND and self._recognize_references:
                self._initializer_deduction = self._GROUPED_SUBSCRIPT
            self._state_global(token)
            return
        if token == "=" and self._initializer_deduction:
            if self._initializer_deduction is not True and self._has_grouped_assignment():
                self._set_state(self._read_grouped_assignment_rhs)
                return
            self.context.add_condition(-1)
        self._set_state(self._state_global, self._IDLE_TOKENS)

    def _read_grouped_argument(self, token):
        # A default argument includes a parameter declaration before '='.
        if self.last_token == "(" and token.isidentifier() and token not in self._PARAMETER_TYPE_KEYWORDS:
            return
        if token != "=":
            self._initializer_deduction = True
        self._continue_reference(token)

    def _has_grouped_assignment(self):
        if self._initializer_deduction == self._GROUPED_SUBSCRIPT:
            return self.last_token == "]"
        return self._initializer_deduction == self._GROUPED_OPERAND and self.last_token != "operator"

    def _read_grouped_assignment_rhs(self, token):
        self._set_state(self._state_global, self._IDLE_TOKENS)
        if token == "&&":
            # GNU C and C++ use unary && to take a label's address.
            if self._counts_and(token):
                self.context.add_condition(-1)
        else:
            self._state_global(token)

    def _lambda_head(self, token):
        # A header owns delimiter tracking, while the reference scan runs once per token.
        self._state, self._events = self._lambda.resume
        self._advance_lambda(token)
        header = self._lambda
        if token == "&&" and header is not None and header.in_return_type and self._counts_and(token):
            self._scan_lambda_return_reference(header, token)
        elif self._events is None or token in self._events:
            self._state(token)
        if header is not None and self._lambda is not None:
            self._track_lambda(self._lambda)

    def _scan_lambda_return_reference(self, header, token):
        if header.has_parameter_list:
            header.return_reference_pending = True
            self._initializer_deduction = False
            self._set_state(self._r_value_ref, self._REFERENCE_SCAN_TOKENS)
        else:
            # Keep the normal scan active for a possible message receiver.
            # If it already classified &&, the lambda header need not deduct it.
            self._state(token)
            header.return_reference_pending = self._state == self._read_reference_end

    def _advance_lambda(self, token):
        while self._lambda is not None:
            header = self._lambda
            if header.in_group and not header.in_capture_prefix and token not in self._LAMBDA_GROUP_TOKENS:
                return
            adjustment = header.advance(token, self.last_token)
            if adjustment is None:
                return
            self._lambda = header.parent
            if adjustment:
                self.context.add_condition(-adjustment)

    def _track_lambda(self, header):
        header.resume = self._state, self._events
        events = None
        if header.in_group and not header.in_capture_prefix:
            if self._events is self._IDLE_TOKENS:
                events = self._LAMBDA_IDLE_TOKENS
            elif self._events is self._REFERENCE_SCAN_TOKENS:
                events = self._LAMBDA_SCAN_TOKENS
        self._set_state(self._lambda_head, events)

    @CodeStateMachine.read_until_then(';')
    def _typedef(self, _, tokens):
        if "&&" in self._conditions and "&&" in tokens:
            self.context.add_condition(-sum(self._counts_and(token) for token in tokens if token == "&&"))
        self._set_state(self._state_global, self._IDLE_TOKENS)

    def _counts_and(self, token):
        if "&&" not in self._conditions:
            return False
        # Plain tokens have no extension metadata.
        return token.__class__ is str or not (
            getattr(token, 'is_ignored_condition', False) or getattr(token, 'is_member_name', False))


def _guard_tests(path):
    while path is not None:
        guard, path = path
        yield guard


class _MacroConditional:
    """Keep the guard paths and macro writes of one conditional."""

    def __init__(self, guard, parent):
        # Every path links one guard to the tests it shares with other arms.
        self.arms = [(guard, parent)]
        self.names = set()
        self.has_else = False

    def next_arm(self, guard):
        if self.has_else:
            return
        previous_tests = self._otherwise()
        self.has_else = guard is None
        self.arms.append(previous_tests if self.has_else else (guard, previous_tests))

    def paths(self):
        yield from self.arms
        if not self.has_else:
            yield self._otherwise()

    def _otherwise(self):
        (key, sense), parent = self.arms[-1]
        return (key, not sense), parent


class _MacroPrefixDefinitions:
    """Find local prefix macros whose definitions agree with the current guards."""

    _START = {"if", "ifdef", "ifndef"}
    _ELIF = {"elif", "elifdef", "elifndef"}
    _ALTERNATIVES = _ELIF | {"else"}
    DIRECTIVES = _START | _ALTERNATIVES | {"endif", "define", "undef", "include"}

    _PREFIX_MACRO = re.compile(
        r"(?P<name>\w+)\(\s*(?P<left>\w+)\s*,\s*(?P<right>\w+)\s*\)"
        r"\s*\(\s*(?P=left)\s+(?P=right)\s*\)\s*(?://[^\n]*)?\Z")

    _DEFINED = re.compile(
        r"(?P<negated>!\s*)?defined(?:\s*\(\s*(?P<parenthesized>\w+)\s*\)|\s+(?P<name>\w+))\Z")

    def __init__(self):
        self._branches = []
        self._definitions = {}
        self._prefix_names = set()
        self._active_prefixes = set()
        self._macro_versions = {}
        self._include_version = None

    def read(self, directive, definition):
        if directive in self._START:
            self._branches.append(_MacroConditional(self._guard(directive, definition), self._current_path()))
        elif self._branches and directive in self._ALTERNATIVES:
            guard = self._guard("if" + directive[4:], definition) if directive in self._ELIF else None
            self._branches[-1].next_arm(guard)
        elif self._branches and directive == "endif":
            self._join_conditional()
        elif directive == "include":
            self._include_version = object()

        updating_definition = directive in ("define", "undef")
        if not updating_definition and not self._prefix_names:
            return self._active_prefixes
        guards = self._current_guards()
        if guards is None:
            self._active_prefixes.clear()
            return self._active_prefixes
        if updating_definition:
            name = self._record_definition(directive, definition, self._current_path())
            if name in self._prefix_names and self._is_prefix(name, guards):
                self._active_prefixes.add(name)
            else:
                self._active_prefixes.discard(name)
        else:
            self._active_prefixes = {name for name in self._prefix_names if self._is_prefix(name, guards)}
        return self._active_prefixes

    def _join_conditional(self):
        branch = self._branches.pop()
        if self._branches:
            self._branches[-1].names.update(branch.names)
        names = branch.names & self._prefix_names
        if not names:
            return
        reachable = False
        for path in branch.paths():
            guards = self._compatible_guards(path)
            if guards is None:
                continue
            reachable = True
            names = {name for name in names if self._is_prefix(name, guards)}
            if not names:
                return
        if reachable:
            # After the join, every reachable arm establishes the same role.
            outer = self._current_path()
            for name in names:
                self._definitions[name].append((outer, True))

    def _current_path(self):
        return self._branches[-1].arms[-1] if self._branches else None

    def _current_guards(self):
        return self._compatible_guards(self._current_path())

    @staticmethod
    def _compatible_guards(path):
        guards = {}
        for key, sense in _guard_tests(path):
            if guards.setdefault(key, sense) != sense:
                return None
        return guards

    def _guard(self, directive, definition):
        definition = definition.strip()
        kind = "value" if directive == "if" else "defined"
        sense = directive != "ifndef"
        defined = self._DEFINED.fullmatch(definition) if directive == "if" else None
        if defined:
            definition = defined["parenthesized"] or defined["name"]
            kind = "defined"
            sense = not defined["negated"]
        if not definition.isidentifier():
            # For other compound conditions, use only this conditional's own arms.
            return object(), True
        key = kind, definition, self._macro_versions.get(definition), self._include_version
        return key, sense

    def _record_definition(self, directive, definition, path):
        word = re.match(r"\w+", definition)
        if not word:
            return
        name = word[0]
        if self._branches:
            self._branches[-1].names.add(name)
        self._macro_versions[name] = object()
        is_prefix = directive == "define" and bool(self._PREFIX_MACRO.match(definition))
        if is_prefix:
            self._prefix_names.add(name)
        if path is None:
            self._definitions.pop(name, None)
            if not is_prefix:
                self._prefix_names.discard(name)
                return name
        self._definitions.setdefault(name, []).append((path, is_prefix))
        return name

    def _is_prefix(self, name, guards):
        for path, is_prefix in reversed(self._definitions[name]):
            known = True
            for key, sense in _guard_tests(path):
                active = guards.get(key)
                if active is None:
                    known = False
                elif active != sense:
                    break
            else:
                # A possibly active definition cannot prove an expression role.
                return is_prefix and known
        return False


class _LambdaHeader:
    _GROUPS = {"[": "]", "(": ")", "{": "}", "<": ">"}
    _MODIFIERS = {"mutable", "consteval", "constexpr", "noexcept", "static"}
    _SUFFIX_SECTIONS = {"->", "requires", "requires-expression"}
    _SUFFIX_TOKENS = {"::", "*", "&", "&&", "||", "!", "..."}

    def __init__(self, parent=None):
        self.parent = parent
        self.resume = None
        self.references = 0
        self.return_reference_pending = False
        self.has_parameter_list = False
        self._capture_has_initializer = False
        self._section = "["
        # The parent already opened the child's capture group. Share the delimiter
        # stack so the parent can resume even if the child rejects its capture.
        self._groups = ["]"] if parent is None else parent._groups
        self._outer_depth = len(self._groups) - 1

    @property
    def in_parameter(self):
        return self._section == "(" and len(self._groups) == self._outer_depth + 1

    @property
    def in_return_type(self):
        return self._section == "->" and not self.in_group

    @property
    def in_capture_prefix(self):
        return (self._section == "[" and len(self._groups) == self._outer_depth + 1
                and not self._capture_has_initializer)

    @property
    def in_group(self):
        return len(self._groups) > self._outer_depth

    def advance(self, token, previous):
        """Return None while tracking, or the deduction when tracking ends."""
        section = self._section
        groups = self._groups
        if not self.in_group:
            return self._after_group(token, previous)
        if token == groups[-1]:
            groups.pop()
            if section == "(" and not self.in_group:
                self._section = ")"
            return None
        at_outer_group = len(groups) == self._outer_depth + 1
        if self.in_capture_prefix:
            if token == "=":
                self._capture_has_initializer = True
            elif token == "@" or (
                    token.isidentifier() and (previous.isidentifier() or previous in (")", "]", "}"))):
                # Reject Objective-C literal receivers and adjacent selectors.
                return 0
        if token in (")", "]", "}") or (section == "(" and token == "="):
            return 0
        if at_outer_group and token == ";" and groups[-1] != "}":
            return 0
        if section == "[" and token == "[" and previous == "[" and at_outer_group:
            return 0
        if token in self._GROUPS:
            if token != "<" or groups[-1] == ">" or (section == "(" and at_outer_group):
                groups.append(self._GROUPS[token])
        return None

    def _after_group(self, token, previous):
        if self._section not in ("[", "<"):
            return self._after_parameters(token, previous)
        if token == "(" or (token == "<" and self._section == "["):
            self.has_parameter_list = token == "("
            self._section = token
            self._groups.append(self._GROUPS[token])
            return None
        if token == "->" or token in self._MODIFIERS:
            # C++23 permits these specifiers without a parameter list.
            self._section = ")"
            return self._after_parameters(token, previous)
        return 0

    def _after_parameters(self, token, previous):
        # C++23 permits a trailing requires-clause only after a parameter list.
        if token == "requires" and not self.has_parameter_list:
            return 0
        if self.return_reference_pending:
            self.return_reference_pending = False
            if token in ("{", "requires"):
                self.references += 1
            elif not self.has_parameter_list:
                return 0
        if token == "{":
            if self._section == "requires" and previous == "requires":
                return 0  # A trailing requires clause needs a constraint before the body.
            if self._section != "requires-expression":
                return self.references
            self._section = "requires"
            self._groups.append("}")
        elif token == "(" and previous == "noexcept":
            self._groups.append(")")
        elif token == "->" and self._section == ")":
            self._section = "->"
        elif token == "requires":
            self._section = "requires-expression" if self._section == "requires" else "requires"
        elif self._section in self._SUFFIX_SECTIONS:
            if token in self._GROUPS:
                self._groups.append(self._GROUPS[token])
            elif token not in self._SUFFIX_TOKENS and not token.isidentifier():
                return 0
        elif token not in self._MODIFIERS:
            return 0
        return None


# pylint: disable=R0903
class CLikeNestingStackStates(CodeStateMachine):
    """Machinery to track nesting levels of tokens.

    The main indicators of nesting are braces: '{' and '}'.
    However, the code is complicated due to braceless structures,
    which are control-flow structures in C-like languages.
    Moreover, using braces as nesting level indicators leads to a big caveat;
    C++ initializer lists, uniform initialization,
    and any other constructs with braces add extra nesting level.

    Another complication comes from nested classes inside function bodies
    and control-flow declarations/bodies.
    The handling of these complex cases is unspecified and can be ignored.
    """

    __namespace_separators = ['<', ":", "final", "[", "extends", 'implements']
    _TYPE_KEYWORDS = ("struct", "class", "namespace", "union")
    _reads_cpp_templates = True

    def _state_global(self, token):
        """Dual-purpose state for global and structure bodies."""
        if token == "template" and self._reads_cpp_templates:
            self._state = self._template_declaration
        elif token == ".":
            self._state = self._dot
        elif token in self._TYPE_KEYWORDS:
            self._state = self._read_namespace
        elif token == "{":
            self.context.add_bare_nesting()
        elif token == '}':
            self.context.pop_nesting()

    def _dot(self, _):
        self._state = self._state_global

    def _read_namespace(self, token):
        """Processes declarations right after namespace/class keywords."""
        if token == "[":
            self._state = self._read_attribute
        else:
            self._state = self._read_namespace_name
        self._state(token)

    @CodeStateMachine.read_until_then(')({;')
    def _read_namespace_name(self, token, saved):
        """Processes namespace/class/struct names from declarations."""
        self._state = self._state_global
        if token == "{":
            self.context.add_namespace(''.join(itertools.takewhile(
                lambda x: x not in self.__namespace_separators, saved)))

    @CodeStateMachine.read_inside_brackets_then("<>", "_state_global")
    def _template_declaration(self, _):
        """Ignores template parameters."""
        pass

    @CodeStateMachine.read_inside_brackets_then("[]", "_read_namespace")
    def _read_attribute(self, _):
        """Ignores C++11 attributes inside [[ ]]."""
        pass


class TemplateIdentifierNestingStackStates(CLikeNestingStackStates):
    """Nesting for languages where `template` is an ordinary identifier."""

    _reads_cpp_templates = False

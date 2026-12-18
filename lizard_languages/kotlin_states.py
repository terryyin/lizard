"""State machine for Kotlin declarations and function bodies."""

from .code_reader import CodeStateMachine
from .golike import GoLikeStates
from .swift_states import is_identifier


class _ParameterList:
    """Read each formal declaration once, including its annotations and default."""

    _GROUPS = {'[': 1, '{': 1, ']': -1, '}': -1}

    def __init__(self, context):
        self.context = context
        self.tokens = []
        self.name = None
        self.comma = None
        self.angles = []
        self.depth = 0

    def read(self, token, previous, outer):
        self.depth += self._GROUPS.get(token, 0)
        if outer and not self.depth:
            self._read_outer(token, previous)
        self.tokens.append(token)

    def finish(self, trailing_comma):
        self._add_parameter(self.tokens[:-1] if trailing_comma else self.tokens)
        if trailing_comma:
            self.context.add_to_long_function_name(' ,')

    def _read_outer(self, token, previous):
        # A matched <...> hides commas. A comparison in a default, like
        # limit < 3, leaves the comma before the next name visible.
        if token == '<':
            self.angles.append(self.comma)
        elif token == '>' and self.angles:
            self.comma = self.angles.pop()
        elif token == ',':
            self.comma = len(self.tokens)
        elif token == ':':
            # Skip annotation targets, object supertypes and anonymous return types.
            if len(self.tokens) > 1 and self.tokens[-2] == '@':
                return
            if previous != 'object' and is_identifier(previous):
                self._start_parameter(previous)
        elif self.comma is not None and not self.angles and not self.context.current_function.name:
            # Anonymous functions may omit the type after a parameter name.
            self._start_parameter(None)

    def _start_parameter(self, name):
        # The next name confirms which comma ends the previous declaration.
        if self.comma is not None:
            self._add_parameter(self.tokens[:self.comma])
            self.tokens = self.tokens[self.comma + 1:]
            self.comma = None
        self.angles.clear()
        self.name = name

    def _add_parameter(self, tokens):
        if tokens:
            name = self.name or tokens[-1]
            self.context.parameter(' '.join(tokens), name=name.strip('`'))


class KotlinStates(GoLikeStates):  # pylint: disable=R0902,R0903

    FUNC_KEYWORD = 'fun'
    TYPE_KEYWORD = None
    _ACCESSORS = {'get', 'set'}
    _BEFORE_ACCESSOR_IDENTIFIER = {'.', '::', '@', ':', '=', 'typealias', '(', '[', '?:'}
    _ACCESSOR_MODIFIERS = {'public', 'protected', 'internal', 'private', 'inline', 'external'}
    # The tokens that `_state_global` acts on.
    _GLOBAL_TOKENS = _ACCESSORS | {
        'class', 'object', '->', 'val', 'var', ',', 'interface', 'when', 'fun', '[', '{', '}',
    }
    _EXPRESSION_BODY_ENDERS = {
        'fun', 'class', 'interface', 'val', 'var',
    }
    _TYPE_PUNCTUATION = {'.', '?', '<', '>', ',', '(', ')', '->', '*'}
    # Words that start a declaration when they begin a line.
    _DECLARATION_STARTS = {
        '@', 'fun', 'val', 'var', 'class', 'interface', 'object', 'typealias',
        'init', 'constructor', 'companion', 'enum', 'data', 'sealed', 'annotation',
        'inner', 'value', 'open', 'abstract', 'final', 'override', 'lateinit',
        'const', 'suspend', 'inline', 'operator', 'infix', 'tailrec', 'expect',
        'actual', 'context', 'import', 'package',
    } | _ACCESSORS | _ACCESSOR_MODIFIERS
    _HEADER_OPERATORS = {':', 'where', '.', '->', ',', '<', '(', '&', 'suspend'}

    def __init__(self, context, in_when_cases=False, accessor_declaration_scope=None,
                 expression_bodies=None):
        super().__init__(context)
        self._in_when_cases = in_when_cases
        self._accessor_name = None
        self._accessor_declaration_scope = (
            accessor_declaration_scope or context.global_pseudo_function
        )
        self._expression_bodies = [] if expression_bodies is None else expression_bodies
        self._start_header()

    def statemachine_clone(self):
        return KotlinStates(self.context, expression_bodies=self._expression_bodies)

    def _state_global(self, token):
        if token not in self._GLOBAL_TOKENS:
            return
        if (token in self._ACCESSORS and self.last_token not in self._BEFORE_ACCESSOR_IDENTIFIER
                and self.context.current_function is self._accessor_declaration_scope):
            self._start_header()
            self._accessor_name = token
            self.context.push_new_function(token)
            self._state = self._after_accessor_name
        elif (token in ('class', 'object') and self.last_token != '::'
              and self.context.current_function is not self.context.global_pseudo_function):
            self._state = self._local_class_header
        elif token == '->':
            if self._in_when_cases:
                self.context.add_condition()
            else:
                self._state = self._function_type_result
        elif token in ('val', 'var', ',', 'interface', '['):
            if token != '[':
                self._state = self._expect_declaration_name
            elif self.last_token in ('@', ':'):
                self.next(self._annotation_group, token)
        elif token == 'when':
            self._state = self._when_cases
        else:
            if token == self.FUNC_KEYWORD:
                self._start_header()
                self._accessor_name = None
            super(KotlinStates, self)._state_global(token)

    @CodeStateMachine.read_inside_brackets_then("[]", "_state_global")
    def _annotation_group(self, token):
        # Names in `@get:[Trace set("count")]` cannot be accessors.
        pass

    def _local_class_header(self, token):
        if token == '(':
            self.next(self._local_class_parameters, token)
        elif token == '{':
            self._read_local_class_body()
        elif token in self._EXPRESSION_BODY_ENDERS or token in ('}', ';'):
            self.next(self._state_global, token)

    def _read_local_class_body(self):
        context = self.context
        self.next(self._state_global)
        self.sub_state(KotlinStates(
            context, accessor_declaration_scope=context.current_function,
            expression_bodies=self._expression_bodies,
        ))

    @CodeStateMachine.read_inside_brackets_then("()", "_local_class_header")
    def _local_class_parameters(self, token):
        pass

    def _expect_declaration_name(self, token):
        # A name after `val`, `var` or `,` is not a keyword: `val type`,
        # `(name, set)`. Lambda, anonymous function and `when` arguments,
        # parameters (`, val x`), and `when` branch arrows keep their role.
        if token in ('{', 'when', 'val', 'var', 'fun') or (
                token == '->' and self._in_when_cases):
            self.next(self._state_global, token)
        else:
            self._state = self._state_global

    def _function_type_result(self, token):
        # Only a function type with a lambda initializer starts a function:
        # `val f: () -> Unit = { ... }`. The arrow of a lambda parameter list
        # or of a type with no lambda does not.
        if token == '=':
            self._state = self._lambda_initializer
        elif token not in self._TYPE_PUNCTUATION and not token[0].isupper():
            self.next(self._state_global, token)

    def _lambda_initializer(self, token):
        if token == '{':
            self.context.push_new_function("(anonymous)")
            self.next(self._function_impl, token)
        else:
            self.next(self._state_global, token)

    def _after_accessor_name(self, token):
        # A custom accessor needs parentheses before its body. Without them,
        # `get { ... }` calls a function with a trailing lambda.
        if token == '{':
            self._discard_pending_declaration(token)
        elif token == '(' and self._accessor_name == 'get':
            self._track_type(token)
            self._state = self._after_getter_opening
        else:
            self.next(self._expect_function_impl, token)

    def _after_getter_opening(self, token):
        # A getter has no parameters. An argument such as `get("/")` or
        # `get(route)` calls a function.
        if token == ')':
            self.next(self._expect_function_impl, token)
        else:
            self._discard_pending_declaration(token)

    def _expect_function_impl(self, token):
        if token == '=':
            self.next(KotlinExpressionBody(self))
        elif token == '{':
            self.next(self._function_impl, token)
        elif self._ends_declaration(token):
            # `abstract fun f(): Int` or `private set` has no body.
            self._abandon_bodyless_declaration(token)

    def resume_after_expression(self):
        self.next(self._state_global)

    def _discard_pending_declaration(self, token):
        # The first line and token already count in the enclosing scope.
        self.fold_into_enclosing_function()
        self.context.current_function.nloc -= 1
        self.context.current_function.token_count -= 1
        self.next(self._state_global, token)

    def _ends_declaration(self, token):
        # Kotlin semicolons are optional, so a declaration without a body
        # also ends where the next declaration starts a line, or where the
        # other accessor follows it: `private set public get() { }`.
        ends = token in (';', '}') or (not self._type_is_open() and (
            (self.context.newline and token in self._DECLARATION_STARTS)
            or (token in self._ACCESSORS and token != self._accessor_name
                and (self.last_token == self._accessor_name
                     or self.last_token in self._ACCESSOR_MODIFIERS))))
        self._track_type(token)
        return ends

    def _start_header(self):
        self._parameters = None
        self._trailing_comma = False
        self._type_depth = 0
        self._type_annotated = False

    def _type_is_open(self):
        # The next token continues a type that has an open `<` or `(`, that
        # follows an operator, or that follows an annotation or a context
        # receiver: `List<out`, `T &`, `@A`, `context(String)`.
        return (self._type_depth > 0 or self._type_annotated
                or self.last_token in self._HEADER_OPERATORS)

    def _track_type(self, token):
        # An annotation keeps its role through a qualified name and its
        # arguments: `@a.B(1)`.
        if token in ('<', '('):
            if self._type_depth == 0 and self.last_token == 'context':
                self._type_annotated = True
            self._type_depth += 1
        elif token in ('>', ')'):
            self._type_depth = max(0, self._type_depth - 1)
        elif self._type_depth == 0:
            self._type_annotated = self.last_token == '@' or (
                self._type_annotated and '.' in (token, self.last_token))

    def _function_name(self, token):
        if token == "<":
            self.next(self._template, token)
        elif token == "interface":
            self.fold_into_enclosing_function()
            self.next(self._state_global, token)
        elif token == "@":
            self._state = self._receiver_annotation
        elif token == "(":
            self.next(self._anonymous_parameters, token)
        elif not self._receiver_type_end(token):
            return super(KotlinStates, self)._function_name(token)

    def _receiver_annotation(self, token):
        if token == "[":
            self.next(self._receiver_annotation_group, token)
        else:
            self._state = self._after_receiver_annotation_name

    def _after_receiver_annotation_name(self, token):
        if token == ".":
            self._state = self._receiver_annotation
        elif token == "(":
            self.next(self._receiver_annotation_arguments, token)
        else:
            self.next(self._function_name, token)

    @CodeStateMachine.read_inside_brackets_then("()", "_function_name")
    def _receiver_annotation_arguments(self, _):
        pass

    @CodeStateMachine.read_inside_brackets_then("[]", "_function_name")
    def _receiver_annotation_group(self, _):
        pass

    def _expect_function_dec(self, token):
        if not self._receiver_type_end(token):
            super()._expect_function_dec(token)

    @CodeStateMachine.read_inside_brackets_then("()", "_expect_function_impl")
    def _function_dec(self, token):
        self._read_parameter_list(token)
        if self.br_count == 0:
            self._parameters.finish(self.last_token == ',')
            self._parameters = None

    def _read_parameter_list(self, token):
        if token == '(' and self.br_count == 1:
            self._parameters = _ParameterList(self.context)
        elif token not in ('(', ')'):
            self._parameters.read(token, self.last_token, self.br_count == 1)

    def _receiver_type_end(self, token):
        # In `fun String.f()` and `fun List<T>?.f()`, the name read so far
        # is the receiver type. The function name comes after the dot.
        # A type argument list with a `?`, such as `<T?>`, is one token.
        if token == '.':
            self.context.current_function.name = ''
            self.context.current_function.long_name = ''
            self._state = self._function_name
        return token in ('.', '?') or token[:1] == '<' and token[-1:] == '>' and len(token) > 1

    @CodeStateMachine.read_inside_brackets_then("()", "_after_anonymous_parameters")
    def _anonymous_parameters(self, token):
        self._read_parameter_list(token)
        if self.br_count == 0:
            self._trailing_comma = self.last_token == ','

    def _after_anonymous_parameters(self, token):
        # In `fun ((Int) -> Int)?.apply()`, only the list after the dot
        # declares parameters. Let the name reader handle the dot after `?`.
        parameters, self._parameters = self._parameters, None
        if self._receiver_type_end(token):
            self._state = self._function_name
        else:
            parameters.finish(self._trailing_comma)
            self.next(self._expect_function_impl, token)

    @CodeStateMachine.read_inside_brackets_then("<>", "_function_name")
    def _template(self, tokens):
        pass

    def _when_cases(self, token):
        def callback():
            self.context.add_condition(inc=-1)
            self.next(self._state_global)
        if token != '{':
            return
        self.sub_state(KotlinStates(
            self.context, in_when_cases=True, expression_bodies=self._expression_bodies,
        ), callback)


class KotlinExpressionBody(KotlinStates):  # pylint: disable=R0902,R0903
    """Read an expression in its own scope, like a braced function."""

    ENDERS = {'}', ')', ']', ';', ',', 'else'}
    _CONTINUES_AT_LINE_END = {
        '=', '.', '::', ',', ':', '->', '+', '-', '*', '/', '%', '&&', '||',
        '?:', '==', '!=', '===', '!==', '<', '<=', '>=', 'in', 'is', 'as', 'as?',
        '@', 'if', 'else', 'when', 'object', 'throw',
    }
    _CONTINUES_AT_LINE_START = {'.', '?', '?:', '&&', '||', 'as', 'as?', 'catch', 'finally'}
    _NON_OPERANDS = {
        'if', 'else', 'when', 'try', 'catch', 'finally', 'return', 'throw',
        'is', 'as', 'as?', 'in', 'out', 'by', 'where', 'val', 'var', 'fun',
        'object', 'class', 'interface', 'typealias',
    }
    _BRACKETS = {'(': 1, '[': 1, ')': -1, ']': -1}

    def __init__(self, parent):
        super().__init__(parent.context, expression_bodies=parent._expression_bodies)
        self._parent = parent
        self._function = parent.context.current_function
        self.last_token = '='
        self._depth = self._ifs = self._angles = 0
        self._condition = self._needs_operand = self._cast = False
        self._previous = '='
        self._type_start = self._type_end = self._prefix_end = -1
        self._expression_bodies.append(self)

    def _state_global(self, token):
        # Only the outer level can end at a line break. Let the usual
        # declaration and brace states read nested functions and blocks.
        if self._depth:
            self._depth += self._BRACKETS.get(token, 0)
        else:
            self._read_operand(token)
        if token in ('when', 'object', '{', 'fun'):
            super()._state_global(token)

    def _read_operand(self, token):
        last = self.last_token
        # In `a and b or`, only `and` and `or` need a right operand.
        self._needs_operand = (
            not self._needs_operand and not self._condition and self._is_name(token)
            and (self._is_name(last) or last[0] in '"\'0123456789'
                 or last in (')', ']', '}') or last == '!' and self._previous == '!'))
        self._condition = last == 'if' and token == '('
        # A call such as limit() cannot be the last type in <...>.
        if token == '>' and last == ')' and self._is_name(self._previous):
            self._angles = 0
        self._previous = last
        if token in ('(', '['):
            self._depth = 1
        elif token == 'if':
            self._ifs += 1
        elif token == 'else':
            self._ifs -= 1
        # A cast cannot take a trailing lambda. An unmatched > compares.
        if token in ('as', 'as?', 'is'):
            self._cast = True
        elif not self._angles and token[0] != '<' and token != '.' and last not in ('as', 'as?', 'is', '.'):
            self._cast = False
        if token == '<':
            self._angles += 1
        elif token == '>':
            if self._angles:
                self._angles -= 1
            else:
                self._needs_operand = True
        elif self._angles and not _type_token(token):
            self._angles = 0

    def _is_name(self, token):
        return (token[0].isalpha() or token[0] in '_`') and token not in self._NON_OPERANDS

    def end_body_before(self, tokens, index, line_start):
        """Close this body before the reader counts a new statement or delimiter."""
        if self._depth or self._state not in (self._state_global,) or index <= self._prefix_end:
            return False
        token = tokens[index]
        if token == 'else':
            if self._ifs:
                return False
        elif token == ',':
            if self._function.name or self._in_type_arguments(tokens, index):
                return False
        elif token not in self.ENDERS:
            if token == '<' and not self._angles:
                self._type_start = index
            if token == '@' and (line_start or self.last_token == '='):
                # An annotation can introduce a trailing lambda or the next declaration.
                self._prefix_end, token = _after_annotations(_code_tokens(tokens, index + 1))
                index = self._prefix_end
            if not line_start or self._continues_on(token, tokens, index):
                return False
        self.end()
        return True

    def _in_type_arguments(self, tokens, index):
        # Only an anonymous body can end at a comma. Check the ambiguous
        # list once, including what preceded the comma: n < limit(), ...
        if not self._angles:
            return False
        if index > self._type_end:
            self._type_end = _type_argument_end(tokens, self._type_start, self._cast)
        return index < self._type_end

    def _continues_on(self, token, tokens, index):
        last = self.last_token
        if (self._condition or self._needs_operand or last in self._CONTINUES_AT_LINE_END
                or token in self._CONTINUES_AT_LINE_START):
            return True
        if token == '{' and last in ('try', 'finally', 'do'):
            return True
        if not self._cast and (last == ')' or last.endswith('>')):
            if token == '{':
                return True
            if index + 1 < len(tokens) and tokens[index + 1] == '@':
                # A label can also introduce a separate loop.
                brace, part = next(_code_tokens(tokens, index + 2), (-1, None))
                if part == '{':
                    self._prefix_end = brace
                    return True
        return (token == '>' and self._angles > 0
                or token == '(' and last == 'catch' and self._previous == '}'
                or last == '!' and self._previous != '!')

    def end(self):
        self._expression_bodies.pop()
        self._parent.resume_after_expression()
        self.context.end_of_function()
        # A returned anonymous function may span several lines.
        enclosing = self.context.current_function
        enclosing.end_line = max(enclosing.end_line, self._function.end_line)


def _type_token(token):
    return (token in ('<', '>', '.', ',', '?', '*', '@', ':', '->', '&', '(', ')')
            or token.startswith('<') and token.endswith('>')
            or (token.rstrip('?').isidentifier() or token.startswith('`'))
            and token not in ('if', 'when', 'else', 'true', 'false', 'null', 'try', 'throw'))


def _type_argument_end(tokens, index, cast):
    """Distinguish `a < limit, next` from `emptyMap<K, V>()` at a comma."""
    depth = 1
    groups = []
    previous = '<'
    parts = _code_tokens(tokens, index + 1)
    for position, token in _type_parts(parts):
        if token == '(':
            if previous not in ('<', ',', '(', '->', ':', '.', '&', 'in', 'out', 'suspend', 'context'):
                break  # A call such as abs(value) starts another argument.
            groups.append(previous)
        elif token == ')':
            if not groups:
                break
            prefix = groups.pop()
            if prefix in ('suspend', 'context'):
                _, following = next(_code_tokens(tokens, position + 1), (-1, None))
                if (prefix == 'suspend' and following != '->') or following in (',', '>', ')'):
                    break
                if prefix == 'context':
                    token = prefix
        elif token == '<':
            depth += 1
        elif token == '>':
            depth -= 1
            if not depth:
                if not groups and (cast or _call_suffix(tokens, parts)):
                    return position
                break
        previous = token
    return -1


def _type_parts(parts):
    for position, token in parts:
        if token == '@':
            position, token = _after_annotations(parts)
        if token is None or not _type_token(token):
            return
        yield position, token


def _call_suffix(tokens, parts):
    index, token = next(parts, (-1, None))
    return (token in ('(', '{', '.', '?', '::', '@')
            or token is not None and index + 1 < len(tokens) and tokens[index + 1] == '@')


def _code_tokens(tokens, start):
    for index in range(start, len(tokens)):
        token = tokens[index]
        if token != '\n' and not token.startswith(('//', '/*')):
            yield index, token


def _after_annotations(parts):
    """Read qualified annotations and their arguments, or an @[A B] group."""
    token = '@'
    while token == '@':
        pos, token = next(parts, (-1, None))
        if token != '[':
            pos, token = next(parts, (-1, None))
            while token == '.':
                next(parts, None)
                pos, token = next(parts, (-1, None))
        if token in ('(', '['):
            closing = ')' if token == '(' else ']'
            depth = 1
            for _, part in parts:
                depth += (part == token) - (part == closing)
                if not depth:
                    break
            pos, token = next(parts, (-1, None))
    return pos, token

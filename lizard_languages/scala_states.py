'''
Function state machine for Scala
'''
from . import code_reader
from .golike import GoLikeStates
from .interpolation_braces import INTERPOLATION_CLOSE, INTERPOLATION_OPEN

# A line break inside a body does not end it before a token that cannot
# start a statement, or after an operator that needs a right operand.
CONTINUES_FROM_LINE_START = frozenset((
    '.', '{', 'else', 'catch', 'finally', 'match', 'with', 'yield'))
# After these, an indented block can start at the line break.
_OPENS_BLOCK = frozenset((
    '=', '=>', '?=>', ':', 'else', 'then', 'do', 'yield', 'try', 'finally',
    'match', 'catch', 'throw'))
CONTINUES_AT_LINE_END = _OPENS_BLOCK | frozenset((
    '&&', '||', '+', '-', '*', '/', '%', '++', '::', '==', '!=', '<=', '>=',
    '<', '|', '&', '^', '->', '+=', '-=', ',', '.', 'new'))

_CONTINUES_TYPE = frozenset(('with', 'match', 'forSome'))
_DECLARATION_ENDS = frozenset((';', '}', 'def', 'val', 'var', 'class', 'object', 'trait', 'import'))
CONDITION_KEYWORDS = frozenset(('if', 'while', 'for'))
_OPERATOR_STARTS = frozenset('!#%&*+-/:<=>?\\^|~')
# These cannot continue a result type on a line with less indentation.
_ENDS_TYPE = frozenset('!~+-({}@')


# What a state knows about the body it reads.
_BODY_FIELDS = (
    '_indent', '_body_indent', '_brackets', '_conditions', '_after_condition', '_open_dos', '_in_loop_head',
    '_forgiven')


class _OpenBodies(list):
    """The states whose result type or expression body can end at a line
    break, innermost last, and the indentation and first token of the
    current line."""

    indent = 0
    line_start = ''

    def end_before_line(self, token, after_blank_line):
        while self and self[-1].end_body_before_line(token, after_blank_line):
            pass


class ScalaStates(GoLikeStates):  # pylint: disable=R0903

    FUNC_KEYWORD = 'def'
    TYPE_KEYWORD = None  # Scala's Settings.type is not a Go type declaration.

    def __init__(self, context, open_bodies=None):
        super().__init__(context)
        self._interpolations = 0
        self._brackets = 0
        self._parameter_name = ''
        self._type_complete = False
        self._parameter = []
        # (bracket depth, keyword) of each open `if (`, `while (`, `for (`.
        self._conditions = []
        # The keyword whose condition the last ')' closed, or None.
        self._after_condition = None
        self._open_dos = 0
        # Whether a `do` would be the one of `while ready do`.
        self._in_loop_head = False
        # The forgive directive of the function, kept from those in its body.
        self._forgiven = False
        # The token before the last one in the body: `counter.+` selects a
        # member named `+`, which needs no right operand.
        self._previous = None
        # Nested states share the stack of result types and expression
        # bodies that may end at a line break.
        self.open_bodies = _OpenBodies() if open_bodies is None else open_bodies
        # The indentation of the definition. None: it does not start its
        # line, so the indentation tells nothing.
        self._indent = None
        # The indentation of the first line that belongs to the body alone.
        self._body_indent = None
        self._scope_line = context.current_line
        # The bodies around a function defined in an indented body.
        self._outer_bodies = []

    def statemachine_clone(self):
        return ScalaStates(self.context, self.open_bodies)

    def _state_global(self, token):
        if self._outer_bodies:
            self._resume_outer_body()
            self._function_body(token)
            return
        if token != self.FUNC_KEYWORD and token not in '{}':
            return
        if token == self.FUNC_KEYWORD:
            self._indent = self.open_bodies.indent if self._scope_line != self.context.current_line else None
        # Nested substitutions need no new parser while already inside a block.
        if token is INTERPOLATION_OPEN:
            self._interpolations += 1
        elif token is INTERPOLATION_CLOSE and self._interpolations:
            self._interpolations -= 1
        else:
            super()._state_global(token)

    def _function_name(self, token):
        if token.startswith('`') and len(token) > 2:
            self.context.add_to_function_name(token[1:-1])
            self._state = self._expect_function_dec
        else:
            super()._function_name(token)

    def _expect_function_dec(self, token):
        if token == '(':
            self._brackets = 1
            self._state = self._function_parameters
        elif token == '[':
            super()._expect_function_dec(token)
        elif isinstance(token, _NameContinuation):
            self.context.add_to_function_name(token)
        else:
            # A definition without parameters, such as `def size = 1`, is
            # not a function. Its tokens count in the enclosing function.
            self._abandon_bodyless_declaration(token)

    def _function_parameters(self, token):
        if self._brackets == 1 and token in (',', ')'):
            if self._parameter:
                self._finish_parameter()
            if token == ')':
                self._brackets = 0
                self._state = self._expect_function_impl
            return
        if token == ':' and self._brackets == 1 and not self._parameter_name:
            self._parameter_name = self.last_token.strip('`')
        elif token in ('(', '[', '{'):
            self._brackets += 1
        elif token in (')', ']', '}'):
            self._brackets -= 1
        self._parameter.append(token)

    def _finish_parameter(self):
        # An anonymous context parameter has no outer colon or name.
        self.context.parameter(' '.join(self._parameter), name=self._parameter_name)
        self._parameter_name = ''
        self._parameter = []

    def _expect_function_impl(self, token):
        if token == '(':
            self._expect_function_dec(token)
        elif token == '{':
            # Scala 2 procedure syntax omits '='.
            self.next(self._function_impl, token)
        else:
            self.open_bodies.append(self)
            self._type_complete = False
            self.next(self._read_result_type, token)

    def _read_result_type(self, token):
        """Only a top-level '=' starts the body. A refinement can contain
        braces, declarations and type aliases of its own."""
        if token in ('(', '[', '{'):
            self._brackets += 1
        elif self._brackets:
            if token in (')', ']', '}'):
                self._brackets -= 1
                self._type_complete = True
        elif token == '=':
            self._body_indent = None
            self._state = self._expect_function_body
        elif token in _DECLARATION_ENDS or (token == 'type' and self.last_token != '.'):
            self._end_signature(token)
        else:
            # In `Int Assoc String`, the infix name needs a right operand.
            self._type_complete = not self._type_complete and _is_operand(token)

    def _end_signature(self, token):
        self.open_bodies.pop()
        self._abandon_bodyless_declaration(token)

    def _abandon_bodyless_declaration(self, token):
        if self._outer_bodies:
            # The outer method keeps its own directive in `_forgiven`.
            self.context.forgive = False
        super()._abandon_bodyless_declaration(token)

    def _expect_function_body(self, token):
        """The body starts after '=', on the same line or the next."""
        self._brackets = 0
        self._conditions = []
        self._open_dos = 0
        self._in_loop_head = False
        self._forgiven, self.context.forgive = self.context.forgive, False
        self.next(self._function_body, token)

    def _is_deeper(self):
        return self._indent is not None and self.open_bodies.indent > self._indent

    def _function_body(self, token):
        self._previous = self.last_token
        if token == '{':
            # A line break inside the braces cannot end this body, so the
            # body leaves the open list until its braces close.
            self.open_bodies.pop()
            self.sub_state(self.statemachine_clone(), self._reopen_body)
        elif token in ('(', '['):
            self._open_bracket()
        elif token in (')', ']'):
            self._close_bracket()
        elif token == 'do':
            if not self._in_loop_head:
                self._open_dos += 1
            self._in_loop_head = False
        elif token in ('while', 'for'):
            # Not the `while` that ends `do ... while (cond)`.
            self._in_loop_head = not self._open_dos
        elif token == '}':
            # The brace closes the enclosing block, which ends on this line
            # and owns the brace.
            self.context.current_function.token_count -= 1
            self._end_function_body()
            self.context.current_function.token_count += 1
            self.context.current_function.end_line = self.context.current_line
            self.next(self._state_global, token)
        elif token == ';' and self._brackets <= 0 and not self._open_dos and self._body_indent is None:
            self._end_function_body()
        elif token == 'def':
            # No expression goes on into a definition.
            if self._is_deeper():
                self._start_inner_function(token)
            else:
                self._end_function_body()
                self.next(self._state_global, token)
        elif self._in_loop_head and self._after_condition and self.last_token == ')' and _is_operand(token):
            # The body of `while (cond) body`.
            self._in_loop_head = False

    def _start_inner_function(self, token):
        self._after_condition = None
        self._outer_bodies.append([getattr(self, field) for field in _BODY_FIELDS])
        outer, self._outer_bodies = self._outer_bodies, []
        self.next(self._state_global, token)
        self._outer_bodies = outer

    def _resume_outer_body(self):
        for field, value in zip(_BODY_FIELDS, self._outer_bodies.pop()):
            setattr(self, field, value)
        self._state = self._function_body

    def _open_bracket(self):
        if self.last_token in CONDITION_KEYWORDS:
            if self.last_token == 'while' and self._open_dos:
                # The `while` that ends `do ... while (cond)`.
                self._open_dos -= 1
            else:
                self._conditions.append((self._brackets, self.last_token))
        self._brackets += 1

    def _close_bracket(self):
        self._brackets -= 1
        self._after_condition = None
        if self._conditions and self._brackets == self._conditions[-1][0]:
            self._after_condition = self._conditions.pop()[1]

    def _reopen_body(self):
        self.open_bodies.append(self)
        if self._after_condition and self._previous == ')':
            self._in_loop_head = False
        # `for { ... }` is a loop header, like `for (...)`.
        self._after_condition = 'for' if self._previous == 'for' else None

    def end_body_before_line(self, token, after_blank_line):
        """A line break can end a result type or an expression body.
        Return whether it did."""
        if self._outer_bodies and self._state in (self._state_global,):
            self._resume_outer_body()
        if self._brackets > 0:
            return False
        if self._state in (self._expect_function_body,):
            if self._is_deeper():
                self._body_indent = self.open_bodies.indent
        elif self._state in (self._read_result_type,):
            outdented = self._indent is not None and self.open_bodies.indent < self._indent
            if (self._type_complete and token not in _CONTINUES_TYPE and (
                    token.isidentifier() or (token == '@' and not self._is_deeper())
                    or (outdented and (_is_operand(token) or token in _ENDS_TYPE)))):
                self._end_signature(None)
                return True
        elif (self._state in (self._function_body,)
              and not self._continues_on(token, after_blank_line)):
            self._end_function_body()
            return True
        return False

    def _continues_on(self, token, after_blank_line):
        """Whether `token`, the first on a new line, continues the body."""
        last = self.last_token
        if self._previous == 'end' and self.open_bodies.line_start == 'end':
            # An end marker, such as `end match`, opens nothing.
            last = self.last_token = ''
        indent = self.open_bodies.indent
        if self._body_indent is not None and indent < self._body_indent:
            # The block ended. What follows may still continue the body.
            self._body_indent = None
            if last == '=>':
                # A case without a body.
                return False
        if self._is_deeper():
            if self._body_indent is None and (
                    last in _OPENS_BLOCK or last in CONDITION_KEYWORDS
                    or (last == ')' and self._after_condition and token != '(')):
                self._body_indent = indent
            if self._body_indent is not None or (token[0] in _OPERATOR_STARTS and token not in ('!', '~')):
                return True
        if token in CONTINUES_FROM_LINE_START and (
                self._indent is None or indent >= self._indent):
            # Only one line break may come before a `{` argument, and a
            # `{` after a block starts a block of its own.
            return not (token == '{' and (after_blank_line or last == '}'))
        if self._previous != '.' and (last in CONTINUES_AT_LINE_END or last.startswith('#')):
            return True
        if last == '>' and self._previous == '>':
            # A shift. One `>` can end an XML literal.
            return True
        if last in (')', '}') and self._after_condition:
            # After `if (cond)` or `for { ... }`, the body comes next.
            return True
        # The `while (cond)` of `do ... while (cond)`.
        return token == 'while' and self._open_dos > 0

    def _end_function_body(self):
        self.open_bodies.pop()
        self._end_function()
        self._state = self._state_global

    def _end_function(self):
        end_line = self.context.current_function.end_line
        if self._forgiven is True or not self.context.forgive:
            self.context.forgive = self._forgiven
        self.context.end_of_function()
        if self._outer_bodies:
            self.context.current_function.end_line = end_line

    def statemachine_before_return(self):
        if self._state in (self._expect_function_body, self._function_body):
            self._end_function()
        while self._outer_bodies:
            self._resume_outer_body()
            self._end_function()


def _is_operand(token):
    return token[0].isalnum() or token[0] in '_`"\''


class _NameContinuation(code_reader.MemberName):
    """An adjacent part of a method name split at a dollar sign or operator."""


class LeadingInfixName(str):
    """The start of an operator that continues the line before,
    such as ``and_+`` or a ``+`` before a space."""

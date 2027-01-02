'''
Function state machine for Scala
'''
import re

from . import code_reader
from .golike import GoLikeStates
from .interpolation_braces import INTERPOLATION_CLOSE, INTERPOLATION_OPEN

# A line break inside a body does not end it before a token that cannot
# start a statement, or after an operator that needs a right operand.
_CONTINUES_FROM_LINE_START = frozenset((
    '.', '{', 'else', 'catch', 'finally', 'match', 'with', 'yield'))
_CONTINUES_AT_LINE_END = frozenset((
    '&&', '||', '+', '-', '*', '/', '%', '++', '::', '==', '!=', '=>',
    '<=', '>=', '<', '|', '&', '^', '->', '=', '+=', '-=', ':',
    ',', '.', 'else', 'then', 'do', 'yield', 'try', 'finally', 'match',
    'catch', 'new', 'throw'))

_DECLARATION_ENDS = frozenset((';', '}', 'def', 'val', 'var', 'class', 'object', 'trait', 'import'))
_CONDITION_KEYWORDS = frozenset(('if', 'while', 'for'))
_STARTS_USING_CLAUSE = re.compile(r'[\w`(\[{@"]|=>$')


class _OpenBodies(list):
    """The states whose result type or expression body may end at a line
    break, innermost last."""

    indent = ''  # The leading spaces of the current line.
    has_reliable_braces = False

    def __init__(self):
        super().__init__()
        # The number of the current line, after that of the closest line above
        # it that can enclose it, and so on, by (indentation, is_case).
        self.enclosing_lines = {}

    def read_comment(self, token):
        """The last line of a block comment can start with spaces."""
        if '\n' in token:
            last_line = token.rpartition('\n')[2]
            self.indent = last_line[:-len(last_line.lstrip())]

    def start_line(self, number, is_case):
        """A line can enclose lines with more indentation. A `case` can
        also enclose lines with the same indentation. A line with the
        indentation of the line above changes only the number, unless that
        is a `case`."""
        lines = self.enclosing_lines
        while lines:
            last = next(reversed(lines))
            if not last[0].startswith(self.indent) or not is_case and last == (self.indent, True):
                break
            lines.popitem()
        # Tabs and spaces can alternate. Then no line ends the others.
        lines.pop((self.indent, is_case), None)
        lines[self.indent, is_case] = number

    def is_enclosed_since(self, number):
        """Whether a line below line `number` can enclose the current code."""
        lines = reversed(self.enclosing_lines.items())
        (_, is_case), _ = next(lines, (('', False), 0))
        return is_case or next(lines, ('', 0))[1] > number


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
        # The token before the last one in the body: `counter.+` selects a
        # member named `+`, which needs no right operand.
        self._previous = None
        # Nested states share the stack of result types and expression
        # bodies that may end at a line break.
        self.open_bodies = _OpenBodies() if open_bodies is None else open_bodies

    # The line of the brace that opened this scope, and the indentation of
    # its code, or None if the brace does not end its line.
    _scope_line = 0
    _scope_indent = ''
    # The indentation of a method directly in the braces or at the top
    # level. The code around another one, as in `List(new Object:`, can go
    # on at any indentation.
    _indent = None
    _has_using_clause = False
    # The indentation of a Scala 3 body that starts below the signature.
    _margin = None
    _method = None
    # Whether that body goes on below its first expression.
    _has_more_lines = False

    def statemachine_clone(self):
        clone = ScalaStates(self.context, self.open_bodies)
        clone.start_scope(self.context.current_line)
        return clone

    def start_scope(self, line):
        self._scope_line = line
        self._state = self._first_in_scope

    def _first_in_scope(self, token):
        is_below = self.context.current_line > self._scope_line
        self._scope_indent = self.open_bodies.indent if is_below else None
        self._state = self._state_global
        return self._state_global(token)

    def _state_global(self, token):
        if token != self.FUNC_KEYWORD and token not in '{}':
            return
        if token == self.FUNC_KEYWORD:
            is_direct = (self.open_bodies.indent == self._scope_indent and not self._interpolations
                         and not self.open_bodies.is_enclosed_since(self._scope_line))
            self._indent = self._scope_indent if is_direct else None
            self._has_using_clause = False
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
        if self._parameter == ['using'] and _STARTS_USING_CLAUSE.match(token):
            # Only Scala 3 has `(using Context)`. In Scala 2, `using: Int`
            # and `using$context: Int` are parameters.
            self._has_using_clause = self.open_bodies.has_reliable_braces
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
            self._state = self._expect_function_body
        elif token in _DECLARATION_ENDS or (token == 'type' and self.last_token != '.'):
            self._end_signature(token)
        else:
            # In `Int Assoc String`, the infix name needs a right operand.
            self._type_complete = not self._type_complete and (
                token.isidentifier() or token.startswith('`') or token.isdecimal())

    def _end_signature(self, token):
        self.open_bodies.pop()
        self._abandon_bodyless_declaration(token)

    def _expect_function_body(self, token):
        """The body starts after '=', on the same line or the next."""
        self._brackets = 0
        self._conditions = []
        self._open_dos = 0
        self.next(self._function_body, token)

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
            # Not the `do` of Scala 3 `while (cond) do` or `for (...) do`.
            if not (self.last_token == ')' and
                    self._after_condition in ('while', 'for')):
                self._open_dos += 1
        elif token == '}':
            # The brace closes the enclosing block, which ends on this line
            # and owns the brace.
            self.context.current_function.token_count -= 1
            self._end_function_body()
            self.context.current_function.token_count += 1
            self.context.current_function.end_line = self.context.current_line
            self.next(self._state_global, token)
        elif token == ';' and self._brackets <= 0 and (self._has_more_lines or not self._open_dos):
            self._end_function_body()
        elif token == 'def':
            if self._has_more_lines or self.last_token[0] not in '"`':
                # No expression goes on into a definition.
                self._end_function_body()
                self.next(self._state_global, token)
            else:
                # After a quote, the word is text in a multi-line string,
                # which the tokenizer splits, or a name in backticks. It can
                # also be a definition, so do not extend the body over it.
                self._margin = None

    def _open_bracket(self):
        if self.last_token in _CONDITION_KEYWORDS:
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
        # `for { ... }` is a loop header, like `for (...)`.
        self._after_condition = 'for' if self._previous == 'for' else None

    def end_body_before_line(self, token, after_blank_line):
        """A line break can end a result type or an expression body."""
        indent = self.open_bodies.indent
        is_left = self._margin is not None and not indent.startswith(self._margin)
        if self._brackets > 0 and not (self._has_more_lines and is_left and token == 'def'):
            return
        if self._state in (self._read_result_type,):
            if (self._type_complete and token.isidentifier()
                    and token not in ('with', 'match', 'forSome')):
                self._end_signature(None)
        elif self._state in (self._expect_function_body,):
            # Scala can take a mix of tabs and spaces for no more indentation.
            if (self._has_using_clause and self._indent is not None and len(set(indent)) == 1
                    and indent != self._indent and indent.startswith(self._indent)):
                self._margin = indent
                self._method = self.context.current_function
        elif self._state in (self._function_body,):
            continues = self._continues_on(token, after_blank_line)
            if self._margin is not None and not is_left and token not in (';', '}', 'def'):
                self._has_more_lines = self._has_more_lines or not continues
                return
            # The indented lines, if there are any, end here. After more than
            # one expression, only a selection can still continue the body.
            self._margin = None
            if not continues or self._has_more_lines and token not in ('.', 'match'):
                self._end_function_body()

    def is_in_indented_body(self):
        return self._margin is not None and self._state in (self._function_body,)

    def _continues_on(self, token, after_blank_line):
        """Whether `token`, the first on a new line, continues the body."""
        last = self.last_token
        if token in _CONTINUES_FROM_LINE_START:
            # Only one line break may come before a `{` argument, and a
            # `{` after a block starts a block of its own.
            return not (token == '{' and (after_blank_line or last == '}'))
        if self._previous != '.' and (last in _CONTINUES_AT_LINE_END or last.startswith('#')):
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
        self._margin = None
        self._has_more_lines = False
        self.context.end_of_function()
        self._state = self._state_global

    def statemachine_before_return(self):
        if isinstance(self._state, ScalaStates):
            self.end_unclosed_body()
        elif self._state in (self._expect_function_body, self._function_body):
            self.context.end_of_function()

    def end_unclosed_body(self):
        """The file ends inside a brace. Report the method anyway if only
        its indentation carried it past the end of an expression."""
        if isinstance(self._state, ScalaStates):
            self._state.end_unclosed_body()
        if self._has_more_lines:
            while self._method in self.context.stacked_functions:
                self.context.current_function = self.context.stacked_functions.pop()
            self.context.end_of_function()


class _NameContinuation(code_reader.MemberName):
    """An adjacent part of a method name split at a dollar sign or operator."""

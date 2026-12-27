"""Read a Kotlin expression body until the next statement or delimiter.

The continuation decision stays here, separate from signature parsing.
The reader offers the next significant token before the counters charge it.
"""

from itertools import islice

from .kotlin_states import KotlinStates

_DECLARATIONS = {'fun', 'val', 'var', 'class', 'interface', 'object', 'typealias'}
_MEMBERS = {'init', 'constructor', 'get', 'set'}
_MODIFIERS = KotlinStates._DECLARATION_STARTS - _DECLARATIONS - _MEMBERS - {'@', 'context', 'import', 'package'}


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
        self.statement_ended = False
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
        elif (self._cast and not self._angles and token[0] != '<' and token != '.'
              and last not in ('as', 'as?', 'is', '.', '->', 'suspend')):
            self._cast = token == '->' and last == ')'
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

    def starts_declaration(self, tokens, start):
        """Most declaration words are also names, as in `open(file)`, so a
        modifier needs a declaration after it. `get`, `set`, `init` and
        `constructor` declare something only directly in a class."""
        parts = _code_tokens(tokens, start)
        _, token = next(parts, (-1, None))
        while token == '@' or token in _MODIFIERS:
            _, token = _after_annotations(parts) if token == '@' else next(parts, (-1, None))
        if token == 'get':
            # A getter is `get()` with a body. `get("/")` and `get<T>()` are calls.
            after = [part for _, part in islice(parts, 3)]
            if after[:2] != ['(', ')'] or after[2:] not in (['='], ['{'], [':']):
                return False
        if token in _MEMBERS:
            return self.context.stacked_functions[-1] is self._parent._accessor_declaration_scope
        return token in _DECLARATIONS

    def end_body_before(self, tokens, index, line_start):
        """Close this body before the reader counts a new statement or delimiter."""
        if self._depth or self._state not in (self._state_global,) or index <= self._prefix_end:
            return False
        token = tokens[index]
        origin = token
        if token == 'else':
            if self._ifs:
                return False
        elif token in (',', '->'):
            if self._function.name or self._in_type_arguments(tokens, index):
                return False
            # A when arm owns the arrow after its condition. A cast to a
            # function type owns the arrow after its parameter list.
            if token == '->' and (not self._parent._in_when_cases or self._cast and self.last_token == ')'):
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
        # A bracket or comma ends the callback, but the enclosing statement
        # continues. A new statement or a when arm ends both.
        self.statement_ended = origin not in self.ENDERS
        self.end()
        return True

    def _in_type_arguments(self, tokens, index):
        # Only anonymous bodies end at commas or arm arrows. Check the
        # ambiguous list once, including what preceded the comma: n < limit(), ...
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


class ExpressionBodyEnds:  # pylint: disable=R0903
    '''An expression body ends without a `;` or a `}`. The extensions that
    count nested structures and nesting depth read a `;` there.'''

    before_token = False

'''
Language parser for C Sharp
'''

import re

from .clike import CLikeReader, CLikeStates, \
    TemplateIdentifierNestingStackStates, clike_token_pattern, clike_tokens
from .token_pattern import tokens_in_span


# The reserved words of C#, and `record`, which this reader also reads as
# a type keyword. Only these need `@` to be a name.
_KEYWORDS = (
    'abstract', 'as', 'base', 'bool', 'break', 'byte', 'case', 'catch',
    'char', 'checked', 'class', 'const', 'continue', 'decimal', 'default',
    'delegate', 'do', 'double', 'else', 'enum', 'event', 'explicit',
    'extern', 'false', 'finally', 'fixed', 'float', 'for', 'foreach', 'goto',
    'if', 'implicit', 'in', 'int', 'interface', 'internal', 'is', 'lock',
    'long', 'namespace', 'new', 'null', 'object', 'operator', 'out',
    'override', 'params', 'private', 'protected', 'public', 'readonly',
    'record', 'ref', 'return', 'sbyte', 'sealed', 'short', 'sizeof',
    'stackalloc', 'static', 'string', 'struct', 'switch', 'this', 'throw',
    'true', 'try', 'typeof', 'uint', 'ulong', 'unchecked', 'unsafe',
    'ushort', 'using', 'virtual', 'void', 'volatile', 'while')
_VERBATIM_KEYWORD = r"|@(?:" + "|".join(_KEYWORDS) + r")\b"
_PLAIN_STRINGS = (
    r'|@"(?:""|[^"])*"'
    r'|(?P<csharp_quotes>"{3,})(?!").*?(?P=csharp_quotes)(?!")')
_TOKEN_PATTERNS = _PLAIN_STRINGS + r"|(?:\?\?)" + _VERBATIM_KEYWORD


class CSharpReader(CLikeReader):
    # pylint: disable=R0903

    ext = ['cs']
    language_names = ['csharp']

    # Separated condition categories
    _control_flow_keywords = {'if', 'for', 'while', 'catch'}
    _logical_operators = {'&&', '||'}
    _case_keywords = {'case'}
    _ternary_operators = {'?', '??'}  # C# has both ?: and ?? (null-coalescing)

    def __init__(self, context):
        super(CSharpReader, self).__init__(context)
        self.parallel_states = [
            CSharpStates(context),
            _CSharpNestingStackStates(context)
        ]

    @staticmethod
    def generate_tokens(source_code, addition='', token_class=None):
        if token_class is None and '$' in source_code and ('$"' in source_code or '$@"' in source_code):
            return _literal_tokens(source_code)
        return clike_tokens(source_code, _TOKEN_PATTERNS, token_class)

    def __call__(self, tokens, reader):
        consumers = tuple(state.__call__ for state in self.parallel_states)
        # Call the usual two states directly, but allow custom state lists.
        pair = len(consumers) == 2
        if pair:
            declaration, nesting = consumers
        # Interpolation code belongs to metrics, but cannot start or end
        # a function or class in the surrounding source.
        for token in tokens:
            if not isinstance(token, _InterpolationPart):
                if pair:
                    declaration(token)
                    nesting(token)
                else:
                    for consume in consumers:
                        consume(token)
            yield token
        for state in self.parallel_states:
            state.statemachine_before_return()
        self.eof()


def _name(token):
    """The name in a verbatim identifier: `@if` names `if`."""
    if token[0] == '@' and token[1:2].isidentifier():
        return token[1:]
    return token


class _CSharpNestingStackStates(TemplateIdentifierNestingStackStates):
    # pylint: disable=too-few-public-methods

    def _state_global(self, token):
        # In "where T : class", the keyword is a constraint, not a type.
        if token not in ("class", "struct") or self.last_token != ':':
            super(_CSharpNestingStackStates, self)._state_global(token)


class CSharpStates(CLikeStates):
    def __init__(self, context):
        super(CSharpStates, self).__init__(context)
        self.in_primary_constructor = False
        self.class_name = None
        # (name to restore, brace depth when the type was declared). The
        # type's own "{" is not counted; "{" seen in the global state is.
        self._enclosing_classes = []
        self._open_braces = 0
        self._expression_braces = 0

    def try_new_function(self, name):
        if not self.in_primary_constructor:
            super(CSharpStates, self).try_new_function(name)
            if self.class_name and self.context.current_function:
                self.context.current_function.name = f"{self.class_name}::{name}"

    def _state_dec_to_imp(self, token):
        if token == 'where' and '<' in self.context.current_function.name:
            self._constraint_tokens = [token]
            self._state = self._state_constraints
        elif token == '=>':
            # Expression-bodied member: confirm function and enter expression body
            self.context.confirm_new_function()
            # Claim the function's nesting so no later "{" adopts it.
            self.context.add_bare_nesting()
            self._expression_braces = 0
            self._state = self._state_expression_body
        else:
            super(CSharpStates, self)._state_dec_to_imp(token)

    def _state_constraints(self, token):
        tokens = self._constraint_tokens
        tokens.append(token)
        # The tokenizer splits @T but keeps verbatim keywords such as @if whole.
        size = len(tokens) - (tokens[1] == '@')
        if (size == 2 and not _name(token).isidentifier()
                or size == 3 and token != ':' or token == '}'):
            # Not "where T :", e.g. a query: keep the existing parse.
            self._constraint_tokens = []
            super(CSharpStates, self)._state_dec_to_imp('where')
            for previous in tokens[1:]:
                self._state(previous)
        elif size > 3 and token in (';', '{', '=>'):
            self._constraint_tokens = []
            self.next(self._state_dec_to_imp, token)

    def _state_expression_body(self, token):
        """Read the expression body until semicolon, processing tokens for complexity"""
        if token in ('{', '}'):
            self._expression_braces += 1 if token == '{' else -1
        elif token == ';' and self._expression_braces == 0:
            # End of expression-bodied method, finalize function and return to global state
            self.context.pop_nesting()
            self._state = self._state_global

    def _state_global(self, token):
        if token == '{':
            self._open_braces += 1
        elif token == '}':
            entered_at = (
                self._enclosing_classes[-1][1]
                if self._enclosing_classes else None)
            if entered_at is not None and self._open_braces == entered_at:
                self.class_name = self._enclosing_classes.pop()[0]
            elif self._open_braces > 0:
                self._open_braces -= 1
        if token in ("class", "struct", "record"):
            self._enclosing_classes.append(
                (self.class_name, self._open_braces))
            self.class_name = None
            self._state = self._state_class_declaration
        else:
            super(CSharpStates, self)._state_global(_name(token))

    def _state_class_declaration(self, token):
        if token == '(':  # Primary constructor
            self.in_primary_constructor = True
            self._state = self._state_primary_constructor
        elif token == '{':
            self._state = self._state_global
        elif _name(token)[0].isalpha():
            if not self.class_name:  # Only set class name if not already set
                self.class_name = _name(token)

    @CLikeStates.read_inside_brackets_then("()", "_state_class_declaration")
    def _state_primary_constructor(self, _):
        """Skip primary constructor parameters without counting them as a function"""
        self.in_primary_constructor = False


_CODE_UNITS = (
    r'(?P<literal>\$+"{3,}|\$@"|@\$"|\$")'
    + _PLAIN_STRINGS
    + r'|#[^\n]*|//[^\n]*|/\*.*?\*/|"[^"\\]*(?:\\.[^"\\]*)*"|\'(?:\\.|[^\'\\])*\''
)
# Skip runs of code up to a possible string, comment or directive.
_LITERAL = re.compile(r"""[^$@#/"']+|""" + _CODE_UNITS, re.S)
_HOLE = re.compile(_CODE_UNITS + r'|[()\[\]{}:]', re.S)
_REGULAR_TEXT = re.compile(r'\\.|\{\{|\}\}|["{]', re.S)
_VERBATIM_TEXT = re.compile(r'""|\{\{|\}\}|["{]')
_RAW_TEXT = re.compile(r'"+|\{+')
_FORMAT_END = re.compile(r'\\.|}', re.S)


class _InterpolationPart(str):
    """Part of a literal after its first token, visible only to metrics."""


def _literal_tokens(source):
    """Split only interpolated strings, skipping comments and plain literals."""
    pattern = clike_token_pattern(_TOKEN_PATTERNS)
    pos = 0
    last_dollar = source.rfind('$')
    while pos <= last_dollar:
        matches = _LITERAL.finditer(source, pos)
        opening = next((m for m in matches if m.lastgroup == 'literal'), None)
        if opening is None:
            break
        start = opening.start()
        parts = []
        end = _read_literal(source, opening, parts)
        if end is None:
            break
        # Keep the separate dollar token for regular interpolation.
        if opening.group() == '$"':
            start += 1
        yield from tokens_in_span(pattern, source, pos, start, re.Match.group)
        yield from _emit_literal(source, pattern, start, end, parts)
        pos = end
    yield from tokens_in_span(pattern, source, pos, len(source), re.Match.group)


def _emit_literal(source, pattern, start, end, parts):
    first = True
    for begin, stop in (*parts, (end, end)):
        if start < begin:
            fragment = source[start:begin]
            yield fragment if first else _InterpolationPart(fragment)
            first = False
        for token in tokens_in_span(pattern, source, begin, stop, re.Match.group):
            yield _InterpolationPart(token)
        start = stop


def _read_literal(source, opening, parts):
    """Find a literal end and collect disjoint spans inside its holes."""
    special, quotes, braces = _literal_delimiters(opening.group())
    pos = opening.end()
    parents = []
    # A nested literal suspends a hole. Resume its code after the closing quote.
    hole_start = None
    depth = 0
    while True:
        pattern = special if hole_start is None else _HOLE
        match = pattern.search(source, pos)
        if match is None:
            return None
        token = match.group()
        pos = match.end()
        if hole_start is None:
            if token[0] == '"' and len(token) == quotes:
                if not parents:
                    return pos
                special, quotes, braces, depth = parents.pop()
                hole_start = pos
            elif token[0] == '{' and (
                    len(token) >= braces if quotes >= 3 else token == '{'):
                hole_start = pos
                depth = 0
        elif match.group('literal') is not None:
            parts.append((hole_start, match.start()))
            parents.append((special, quotes, braces, depth))
            special, quotes, braces = _literal_delimiters(token)
            hole_start = None
        elif token in ('(', '[', '{'):
            depth += 1
        elif depth and token in (')', ']', '}'):
            depth -= 1
        elif not depth and token == ':':
            parts.append((hole_start, match.start()))
            pos = _read_format(source, pos, braces, special is not _REGULAR_TEXT)
            if pos is None:
                return None
            hole_start = None
        elif not depth and token == '}' and source.startswith('}' * braces, match.start()):
            parts.append((hole_start, match.start()))
            pos = match.start() + braces
            hole_start = None


def _literal_delimiters(opener):
    prefix = opener.rstrip('"')
    quotes = len(opener) - len(prefix)
    if quotes >= 3:
        return _RAW_TEXT, quotes, prefix.count('$')
    return _VERBATIM_TEXT if '@' in prefix else _REGULAR_TEXT, 1, 1


def _read_format(source, pos, braces, unescaped):
    close = '}' * braces
    if unescaped:
        end = source.find(close, pos)
        return end + braces if end != -1 else None
    for match in _FORMAT_END.finditer(source, pos):
        if match.group() == close:
            return match.end()
    return None

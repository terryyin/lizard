"""Decide whether '<...>' holds TypeScript types or a compared expression."""

import re

from .typescript_type_annotation import TypeScriptTypeAnnotationStates


_BRACKETS = {'(': ')', '[': ']', '{': '}'}
_KEYWORD_TYPES = TypeScriptTypeAnnotationStates.NON_GENERIC_TYPES
# These types cannot be the first name in `Panel.Size`.
_UNQUALIFIED_TYPES = frozenset(('this', 'void', 'null', 'true', 'false'))
# TSX keeps a whole template in one token. TypeScript splits it at each
# interpolation: `slot-${Name & string}`. Only names joined by `&` or `|` pass.
_INTERPOLATED_TYPE = r'\s*[\w$]+(?:\s*[&|]\s*[\w$]+)*\s*'
_TEMPLATE_TYPE = re.compile(r'`(?:[^`$]|\$\{' + _INTERPOLATED_TYPE + r'\})+`')
_LINE_BREAK = re.compile('[\r\n\u2028\u2029]')
_TYPE_OPERATORS = frozenset(('keyof', 'readonly', 'unique'))
_AFTER_BINDING = frozenset((',', ':', '}', ']'))
_MODIFIERS = frozenset(('readonly', 'get', 'set'))
_RESERVED = frozenset((
    'await', 'break', 'case', 'catch', 'class', 'const', 'continue', 'debugger',
    'default', 'delete', 'do', 'else', 'enum', 'export', 'extends', 'finally',
    'for', 'function', 'if', 'import', 'in', 'instanceof', 'new', 'return',
    'super', 'switch', 'throw', 'try', 'typeof', 'var', 'while', 'with',
    'yield'))


def is_type_list(tokens):
    """Whether these tokens after '<', up to the '>' that ends the list, are
    types. Uncommon forms can be missing here, but an expression never passes."""
    try:
        reader = _TypeReader(tokens)
        reader.items(reader.type, '>')
        return reader.at_end()
    except (_NotAType, RecursionError):
        return False


class _NotAType(Exception):
    pass


class _TypeReader:
    """Read types from a list of tokens, one method for each form."""

    def __init__(self, tokens):
        self._tokens = []
        self._line_starts = set()
        for token in tokens:
            if token.isspace() or token.startswith(('//', '/*')):
                if _LINE_BREAK.search(token):
                    self._line_starts.add(len(self._tokens))
            elif token[0] == '<' and len(token) > 2:    # TSX packs `<Name>`
                self._tokens += ['<', *_dotted_name(token[1:-1]), '>']
            elif token[-1] == '?' and len(token) > 1:      # `close?` before ':'
                self._tokens += [token[:-1], '?']
            else:
                self._tokens.append(token)
        self._closers = _matching_closers(self._tokens)
        self._tokens += ('', '')
        self._at = 0

    def at_end(self):
        return self._next == ''

    def items(self, read_item, closer):
        while not self._take(closer):
            read_item()
            if not self._take(','):
                self._expect(closer)
                return

    def type(self, conditional=True):
        if self._starts_signature():
            self._take('abstract')
            self._take('new')
            self._parameters()
            self._expect('=>')
            self._return_type(conditional)
            return
        self._union()
        if conditional and self._same_line and self._take('extends'):
            self.type(conditional=False)
            self._expect('?')
            self.type()
            self._expect(':')
            self.type()

    def _starts_signature(self):
        if self._next in ('new', '<'):
            return True
        if self._next == 'abstract':
            return self._after_next == 'new'
        return self._next == '(' and self._tokens[self._closers[self._at] + 1] == '=>'

    def _parameters(self):
        if self._take('<'):
            self.items(self._type_parameter, '>')
        self._expect('(')
        self.items(self._parameter, ')')

    def _type_parameter(self):
        self._take('const')
        self._name()
        if self._take('extends'):
            self.type()
        if self._take('='):
            self.type()

    def _parameter(self):
        self._take('...')
        if self._next in ('{', '['):
            self._binding_pattern()
        else:
            self._name()
        self._take('?')
        if self._take(':'):
            self.type()

    def _binding_pattern(self):
        """`{ size, limits: [first] }`, but not `[size as number]`."""
        end = self._closers[self._at]
        while self._at < end:
            after_name = _is_name(self._advance())
            if self._next not in _AFTER_BINDING and (after_name or not (
                    _is_name(self._next) or self._next in ('{', '[', '...'))):
                raise _NotAType
        self._at += 1

    def _return_type(self, conditional=True):
        if self._next == 'asserts' and _is_name(self._after_next):
            self._at += 1
        if (_is_name(self._next) and self._after_next == 'is'
                and self._at + 1 not in self._line_starts):
            self._at += 2
        self.type(conditional)

    def _union(self):
        if self._next in ('|', '&'):
            self._at += 1
        self._operand()
        while self._next in ('|', '&'):
            self._at += 1
            self._operand()

    def _operand(self):
        while self._next in _TYPE_OPERATORS:
            self._at += 1
        token = self._advance()
        if token == '(':
            self.type()
            self._expect(')')
        elif token == '[':
            self.items(self._tuple_element, ']')
        elif token == '{':
            self._members()
        elif token == '`':
            self._template()
        elif token == 'infer':
            self._name()
            if self._take('extends'):
                self.type(conditional=False)
        elif token == 'typeof':
            self._reference(self._advance(), query=True)
        elif token == '-' and self._next.isdigit():
            self._at += 1
        elif not (token[:1] in ('"', "'") or token[:1].isdigit()
                  or _TEMPLATE_TYPE.fullmatch(token)):
            self._reference(token)
        while self._same_line and self._take('['):
            if not self._take(']'):
                self.type()
                self._expect(']')

    def _reference(self, token, query=False):
        """`Panel.Size<number>`, `import("./panel").Size` or, in a query,
        `this.size`."""
        if token == 'import':
            self._expect('(')
            if self._advance()[:1] not in ('"', "'"):
                raise _NotAType
            self._expect(')')
        elif not _is_name(token) or token in _RESERVED:
            raise _NotAType
        qualified = self._next == '.'
        if qualified and token in _UNQUALIFIED_TYPES and not query:
            raise _NotAType
        while self._take('.'):
            self._name()
        if self._next == '<' and self._same_line and (
                query or qualified or token not in _KEYWORD_TYPES):
            self._at += 1
            self.items(self.type, '>')

    def _template(self):
        while not self._take('`'):
            if self._advance() == '${':
                if not re.fullmatch(_INTERPOLATED_TYPE, self._advance()):
                    raise _NotAType
                self._expect('}')
            elif self.at_end():
                raise _NotAType

    def _tuple_element(self):
        self._take('...')
        if _is_name(self._next) and (
                self._after_next == ':'
                or self._after_next == '?' and self._tokens[self._at + 2] == ':'):
            self._at += 1
            self._take('?')
            self._at += 1
        self.type()
        self._take('?')

    def _members(self):
        while not self._take('}'):
            self._member()
            if not (self._take(';') or self._take(',')
                    or self._next == '}' or self._at in self._line_starts):
                raise _NotAType

    def _member(self):
        if self._next in _MODIFIERS and (
                _is_name(self._after_next) or self._after_next[:1] in ('[', '"', "'")):
            self._at += 1
        if self._take('['):
            self._computed_name()
        elif self._next[:1] in ('"', "'") or self._next.isdigit():
            self._at += 1
        elif self._next not in ('(', '<'):
            self._name()    # also the `new` of `new (): Panel`
        self._take('?')
        if self._next in ('(', '<'):
            self._parameters()
            if self._take(':'):
                self._return_type()
        elif self._take(':'):
            self.type()

    def _computed_name(self):
        """`[name: string]`, `[Name in Names as Other]` or `[Symbol.iterator]`."""
        self._name()
        if self._take(':'):
            self.type()
        elif self._take('in'):
            self.type()
            if self._take('as'):
                self.type()
        while self._take('.'):
            self._name()
        self._expect(']')

    @property
    def _next(self):
        return self._tokens[self._at]

    @property
    def _after_next(self):
        return self._tokens[self._at + 1]

    @property
    def _same_line(self):
        return self._at not in self._line_starts

    def _advance(self):
        self._at += 1
        return self._tokens[self._at - 1]

    def _take(self, token):
        if self._tokens[self._at] != token:
            return False
        self._at += 1
        return True

    def _expect(self, token):
        if not self._take(token):
            raise _NotAType

    def _name(self):
        if not _is_name(self._advance()):
            raise _NotAType


def _is_name(token):
    return token.replace('$', '_').isidentifier()


def _dotted_name(name):
    return name.replace('.', ' . ').split()


def _matching_closers(tokens):
    closers, opened = {}, []
    for at, token in enumerate(tokens):
        if token in _BRACKETS:
            opened.append(at)
        elif token in (')', ']', '}') and opened:
            closers[opened.pop()] = at
    if opened:
        raise _NotAType
    return closers

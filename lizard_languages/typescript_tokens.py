"""Tokenizers and marked tokens for the TypeScript reader."""

from .code_reader import MemberName

# Match whitespace and single delimiters before trying names and operators.
# Custom patterns and regex literals can include spaces, so they go first.
_SIMPLE_TOKENS = r"|[(){}\[\],;\n]|[^\S\n]+"
# One token, so each ? in ?? is not its own ternary decision.
NULLISH_COALESCING = r"|(?:\?\?)"
OPTIONAL_ACCESS = r"|(?:\?\.(?!\d))"
# An optional member or parameter, "name?: T", "'a-b'?: T" or "f(a?)"; in
# "x?y:0" the "?" opens a ternary.
OPTIONAL_NAME = (r"|(?:(?:\w+|\"(?:\\.|[^\"\\])*\"|\'(?:\\.|[^\'\\])*\')"
                 r"\?(?=\s*(?:[:,)]|\Z)))")
# JavaScript identifiers can contain dollar signs as well as word characters.
# Keep the braces of a Unicode escape out of block and JSX tag detection.
# The preceding backslash still marks the start of an escaped member.
JS_IDENTIFIER = r"|(?:(?<=\\)u\{[0-9a-fA-F]+\}|[\w$]+)"


class Tokenizer(object):
    def __init__(self):
        self.sub_tokenizer = None
        self._ended = False
        self._aborted = False

    def __call__(self, token):
        if self.sub_tokenizer:
            yield from self._sub_tokens(token)
            if self.sub_tokenizer._ended:
                self.sub_tokenizer = None
            return
        for tok in self.process_token(token):
            yield tok

    def _sub_tokens(self, token):
        yield from self.sub_tokenizer(token)

    def stop(self):
        self._ended = True

    def process_token(self, token):
        pass


class JSTokenizer(Tokenizer):
    def __init__(self):
        super().__init__()
        self.depth = 1

    def _sub_tokens(self, token):
        for tok in self.sub_tokenizer(token):
            if self.sub_tokenizer._aborted:
                # An aborted JSX candidate is ordinary JavaScript. Its
                # emitted braces still belong to this tokenizer.
                yield from JSTokenizer.process_token(self, tok)
            else:
                yield tok

    def process_token(self, token):
        if token == "{":
            self.depth += 1
        elif token == "}":
            self.depth -= 1
            if self.depth == 0:
                self.stop()
                return
        yield token


class _ConstructorTypeOpen(str):
    """The opening angle of constructor arguments containing a function type."""

    is_constructor_type = True


class _NonRuntimeQuestion(str):
    """A type question mark excluded by optional-aware metric consumers."""

    is_optional = True


class _MappedTypeQuestion(_NonRuntimeQuestion):
    """A mapped type modifier that also stays out of the CCN counter."""

    is_member_name = True


_NON_RUNTIME_QUESTION = _NonRuntimeQuestion('?')
_MAPPED_TYPE_QUESTION = _MappedTypeQuestion('?')
_ANNOTATION_PUNCTUATION = frozenset(('?', ':'))


class _TypeArgumentComma(str):
    """A comma inside a confirmed call type-argument list."""

    is_type_argument_comma = True


_TYPE_ARGUMENT_COMMA = _TypeArgumentComma(',')


class CallTypeArgument(MemberName):
    """A token of a confirmed call type list that is not a plain list of names.

    Its keywords, question marks and brackets have no runtime meaning."""

    is_optional = True
    is_type_argument = True


class _MemberName(str):
    """A keyword that names a member, `promise.catch(f)`, `{ if: a }` or
    `catch(e) {}` in a class, which no metric counts as a structure."""

    is_member_name = True


_MEMBER_ACCESS = ('.', '?.')
_COMMENT_STARTS = ('//', '/*')
# The tokens that preprocess looks at, in one set for the hot loop.
_MARKED_PUNCTUATION = _ANNOTATION_PUNCTUATION | frozenset(_MEMBER_ACCESS)
# With the reader's conditions: the keywords that a metric counts as a
# structure or a jump.
_STRUCTURE_KEYWORDS = frozenset((
    'else', 'do', 'switch', 'try', 'finally', 'break', 'continue', 'with'))


_NAMED_KEYWORDS = frozenset(('function',))
# After a keyword, these show that it names a member: `{ if: a }`,
# `catch = (e) => e`.  The start of a method's parameters, `catch(e)` or
# `catch<T>(e: T)`, shows it only at the start of a member.  TSX reads
# `<T>` as one token.
_NAME_FOLLOWERS = frozenset((':', '='))
_PARAMETER_STARTS = frozenset(('(', '<'))
# Prefixes of named and namespace exports, including type-only exports.
_EXPORT_FOLLOWERS = {
    'export': ('{', '*', 'type'),
    'type': ('{', '*'),
    '*': ('as',),
}


def read_export_name(prefix, token, keywords):
    """Mark a keyword that names an export. Return the next prefix and the token."""
    if prefix in ('{', 'as') and token in keywords:
        token = _MemberName(token)
    if prefix != '{' or token == '}':
        prefix = token if token in _EXPORT_FOLLOWERS.get(prefix, ()) else ''
    return prefix, token


def _ends_a_number(token):
    """Whether a '.' after this token is a decimal point, `1_000.`."""
    return bool(token) and token[0].isdigit() and token.replace(
        '_', '').isdigit()

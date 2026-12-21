'''
Language parser for Rust lang
'''

from itertools import chain, islice
import re

from .code_reader import CodeReader
from .clike import CCppCommentsMixin
from .rust_states import RustStates
from .token_pattern import compiled_token_pattern, tokens_from_matches


# Rust punctuation is ASCII. U+200E and U+200F are whitespace in Rust.
_NON_ASCII_IDENTIFIER_CHAR = r'[^\x00-\x7f\s\u200e\u200f]'
_RAW_STRING_TOKEN = (
    # Raw text, byte and C strings. Reject prefixes within names and suffixes.
    r'''|(?=[bcr])(?<![A-Za-z0-9_'"])(?<!''' + _NON_ASCII_IDENTIFIER_CHAR + r')'
    r'[bc]?r(?P<rust_raw_hashes>#{0,255})"[^"]*'
    r'(?:"(?!(?P=rust_raw_hashes))[^"]*)*"(?P=rust_raw_hashes)'
    r'(?:(?:[A-Za-z_]|' + _NON_ASCII_IDENTIFIER_CHAR +
    r')(?:[A-Za-z_0-9]|' + _NON_ASCII_IDENTIFIER_CHAR + r')*)?'
)


# Rust permits whitespace and comments between the tokens of an opener.
_ATTRIBUTE_TRIVIA = r'(?:\s|/\*(?:[^*]|\*(?!/))*\*/|//[^\n]*\n)*'
_ATTRIBUTE_OPEN = (
    r'|(?P<rust_attribute_hash>\#)(?=' + _ATTRIBUTE_TRIVIA +
    r'(?:!' + _ATTRIBUTE_TRIVIA + r')?\[)'
)


class RustReader(CodeReader, CCppCommentsMixin):
    # pylint: disable=R0903

    ext = ['rs']
    language_names = ['rust']

    # Separated condition categories
    _control_flow_keywords = {'if', 'for', 'while', 'loop', 'catch', 'where'}
    _logical_operators = {'&&', '||'}
    _case_keywords = set()  # Rust match arms are counted via `=>` in RustStates
    # Note: '?' in Rust is the error propagation operator, not ternary
    _ternary_operators = {'?'}

    # After one of these, `||` opens a closure without parameters.
    _CLOSURE_OPENERS = {'(', '[', '{', ',', ';', ':', '=', '=>', '->',
                        '&&', '||', '|', 'move', 'async', 'return'}

    def __init__(self, context):
        super().__init__(context)
        self.parallel_states = [RustStates(context)]

    @staticmethod
    def generate_tokens(source_code, addition='', token_class=None):
        # Read an interpolation as a unit so the hash cannot start a directive.
        interpolation = ''
        if token_class is None and '#' in source_code and _INTERPOLATION.search(source_code):
            # Match a raw lifetime before its hash can start an interpolation.
            interpolation = r"|'r#\w+|" + _INTERPOLATION.pattern
        # Default separators cannot start a Rust literal or interpolation.
        separators = r"|[^\S\n]+|[\n(){}\[\],;]" if token_class is None else ''
        addition = (
            separators + interpolation +
            r"|(?:r#\w+)"  # raw identifiers, before '#' can start a macro
            r"|\.\.\.|\.\.=|\.\."  # ranges
            # float literals; preprocess splits the fields in t.0.1
            r"|\d[\d_]*\.\d[\d_]*(?:[eE][-+]?[\d_]+)?\w*"
            r"|\*=|/=|%="  # the shared symbols read `*` and `/` first
            # char literals, before lifetimes, which also start with `'`
            r"|(?:'(?:\\(?:x[0-9a-fA-F]{2}|u\{[0-9a-fA-F]+\}|.)|[^'\\\n])')"
            r"|(?:'\w+\b)")  # lifetimes, labels
        raw_strings = 'r"' in source_code or 'r#' in source_code
        if raw_strings:
            addition += _RAW_STRING_TOKEN
        source_code = _flatten_nested_comments(source_code)
        if token_class is None and 'quote' in source_code and _QUOTE_PATH.search(source_code):
            pattern = compiled_token_pattern(addition + _ATTRIBUTE_OPEN)
            return _quote_tokens(_rust_tokens(pattern.finditer(source_code)))
        if token_class is None and '#' in source_code:
            pattern = compiled_token_pattern(addition + _ATTRIBUTE_OPEN)
            return _rust_tokens(pattern.finditer(source_code))
        if token_class is None and raw_strings:
            token_class = _rust_token_text
        return CodeReader.generate_tokens(source_code, addition, token_class)

    def preprocess(self, tokens):
        """Normalize macro interpolations, empty closure openers and tuple fields."""
        openers = self._CLOSURE_OPENERS
        last = None
        for token in tokens:
            if token.isspace():
                if token == '\n':
                    yield token
                continue
            if token == '||' and last in openers:
                yield '|'
            elif token[0] in '/#':
                if token.startswith(('//', '/*')):  # comments do not end an expression
                    yield token
                    continue
                if isinstance(token, _Attribute):
                    yield from self._attribute_tokens(token, tokens)
                    continue
                if _INTERPOLATION.fullmatch(token):
                    # Keep fn #name intact, but expose a repetition's parenthesis.
                    if token.endswith('('):
                        yield '#'
                        token = '('
                    elif token[1].isspace():
                        token = '#' + token[1:].lstrip()
                yield token
            elif last == '.' and token[0].isdigit() and '.' in token:
                # The number after a member dot is two tuple indices: t.0.1
                index, dot, nested_index = token.partition('.')
                yield index
                yield dot
                yield nested_index
            else:
                yield token
            last = token

    def _attribute_tokens(self, token, tokens):
        # Metrics see the attribute, but it is not part of a parameter.
        states, self.parallel_states = self.parallel_states, ()
        try:
            yield token
            for part in islice(tokens, token.remaining):
                if part == '\n' or not part.isspace():
                    yield part
        finally:
            self.parallel_states = states


def _rust_token_text(match):
    token = match[0]
    if match.lastgroup == 'rust_raw_hashes':
        # Extensions identify string tokens by the first quote.
        return '"' + token
    return token


class _Attribute(str):
    """The first line of an attribute and the count of its remaining tokens."""

    remaining = 0


def _rust_tokens(matches):
    for match in matches:
        if match.lastindex is None:
            yield match[0]
        elif match.lastgroup == 'rust_attribute_hash':
            yield from _read_attribute(match, matches)
        else:
            yield _rust_token_text(match)


def _read_attribute(opener, matches):
    # Limit the shared hash grouping to the attribute. Code can follow its
    # closing bracket on the same line.
    group = [opener]
    depth = 0
    for match in matches:
        group.append(match)
        if match[0] == '[':
            depth += 1
        elif match[0] == ']':
            depth -= 1
            if not depth:
                break
    else:
        yield from tokens_from_matches(group, _rust_token_text)
        return

    first = _Attribute(next(tokens_from_matches(group)))
    end = opener.start() + len(first)
    if end == group[-1].end() and 'fn' not in first:
        yield first
        return

    parts = list(map(_rust_token_text, group))
    if 'doc' in parts or 'r#doc' in parts:
        _mask_doc_values(parts)
    if 'fn' in parts and '{' in parts:
        # A procedural attribute can run a block with local functions.
        yield from parts
        return

    # Use source offsets because masking documentation changes token lengths.
    first.remaining = sum(match.start() >= end for match in group)
    yield first
    if first.remaining:
        yield from parts[-first.remaining:]


def _mask_doc_values(parts):
    """Keep doc data out of metrics, including inside nested cfg_attr lists."""
    fields = []
    value_depth = None
    previous = None
    for index, token in enumerate(parts):
        if token.isspace() or token.startswith(('//', '/*')):
            continue
        if value_depth == len(fields) and token in (',', ')', ']'):
            value_depth = None
        if value_depth is not None:
            # Keep each token and line, but read its contents as literal text.
            parts[index] = '"' + token
        if token in ('[', '(', '{'):
            fields.append(not fields or (
                fields[-1] and previous in ('cfg_attr', 'r#cfg_attr') and token == '('))
        elif token in (']', ')', '}'):
            if not fields:
                return
            fields.pop()
        elif token == '=' and fields and fields[-1] and previous in ('doc', 'r#doc'):
            value_depth = len(fields)
        previous = token


# Raw identifiers and strings match at their prefix, before the hash.
# A hash immediately after a string can start an interpolation.
_INTERPOLATION = re.compile(r'#[^\S\n]*(?!(?:b|c)?r#*")(?:\(|r#\w+|[^\W\d]\w*)')
_QUOTE_PATH = re.compile(
    r'\bquote\s*::\s*(?:quote(?:_spanned)?\b|\*|\{[^}]*\bquote(?:_spanned)?\b)'
    r'|\bextern\s+crate\s+quote\b')
_QUOTE_MACROS = {'quote', 'quote_spanned'}
_TOKEN_TREE_DEPTH = {'(': 1, '[': 1, '{': 1, ')': -1, ']': -1, '}': -1}


def _quote_tokens(tokens):
    """Keep macro delimiters visible and mark only the template as data."""
    previous = before = prefix = qualifier = None
    depth = 0
    template = None
    spans = []
    shadows = []
    import_depth = None

    def read_token(token):
        nonlocal previous, before, prefix, qualifier, depth, template, import_depth
        if token.isspace() or (token[0] == '/' and token.startswith(('//', '/*'))):
            return token
        if token in _TOKEN_TREE_DEPTH:
            depth += _TOKEN_TREE_DEPTH[token]
        elif token[0] == '#' and token.endswith('('):
            # The lexer joins the hash and parenthesis of a repetition.
            depth += 1
        if template is not None:
            if depth > template:
                return '"' + token
            template = None
        elif spans and depth == spans[-1] and token == '=>':
            template = spans.pop() - 1
            return '"=>'
        elif previous == '!' and before in _QUOTE_MACROS and token in ('(', '[', '{'):
            direct = prefix == '::' and qualifier == 'quote'
            bare = prefix not in ('$', '::') and not any(name == before for _, name in shadows)
            if direct or bare:
                if before == 'quote_spanned':
                    spans.append(depth)
                else:
                    template = depth - 1
        elif token == 'use':
            import_depth = depth
        elif token == ';' or (previous == 'use' and token == '<'):
            import_depth = None
        elif token in _QUOTE_MACROS:
            if previous == 'as' and import_depth is not None:
                # Import groups do not introduce a scope for their aliases.
                shadows.append((import_depth, token))
            elif (before, previous) == ('macro_rules', '!'):
                shadows.append((depth, token))
        elif token == '}':
            while shadows and shadows[-1][0] > depth:
                shadows.pop()
        qualifier, prefix, before, previous = prefix, before, previous, token
        return token

    for token in tokens:
        if isinstance(token, _Attribute):
            parts = islice(tokens, token.remaining)
            if template is None:
                yield token
                yield from parts
            else:
                # A generated attribute can contain a multiline constraint.
                for part in chain((token,), parts):
                    yield part if part.isspace() or part.startswith(('//', '/*')) else '"' + part
            continue
        token = read_token(token)
        if token[-1] == '(' and token.startswith('"#'):
            yield '"#'
            yield '"('
        else:
            yield token


_CHAR_LITERAL = re.compile(
    r"'(?:\\(?:x[0-9a-fA-F]{2}|u\{[0-9a-fA-F]+\}|.)|[^'\\\n])'")
_RAW_STRING = re.compile(r'[bc]?r(#*)"')


def _may_nest_comments(source):
    """Only scan literals and depth if two openers can precede a closer."""
    start = source.find('/*')
    while start >= 0:
        end = source.find('*/', start + 2)
        if end < 0:
            return False
        # The slash of a possible closer can also start a real comment
        # if the earlier opener was inside a string.
        start = source.find('/*', start + 2)
        if 0 <= start < end:
            return True
    return False


def _flatten_nested_comments(source):
    """Rust block comments nest: `/* a /* b */ c */` is one comment.
    The shared tokenizer ends a block comment at its first `*/`, so a nested
    one (e.g. `src/**/foo.rs` in a doc comment) leaks the rest of the comment
    into the code. Break the inner `*/`s so the comment is read whole.
    Strings, raw strings, char literals and line comments are skipped, so a
    `/*` inside them does not open a comment."""
    if not _may_nest_comments(source):
        return source
    out = []
    i, n = 0, len(source)
    while i < n:
        two = source[i:i + 2]
        if two == '//':
            end = source.find('\n', i)
            end = n if end < 0 else end
        elif two == '/*':
            depth, j = 1, i + 2
            while j < n and depth:
                if source.startswith('/*', j):
                    depth, j = depth + 1, j + 2
                elif source.startswith('*/', j):
                    depth, j = depth - 1, j + 2
                else:
                    j += 1
            if depth:  # unterminated: leave it to the tokenizer
                out.append(source[i:])
                break
            inner = source[i + 2:j - 2]
            out.append('/*' + inner.replace('*/', '* /') + '*/')
            i = j
            continue
        elif source[i] == '"' or (
                source[i] in 'bcr' and (i == 0 or not (
                    source[i - 1].isalnum() or source[i - 1] == '_'))
                and _RAW_STRING.match(source, i)):
            raw = _RAW_STRING.match(source, i) if source[i] != '"' else None
            if raw:
                close = '"' + raw.group(1)
                end = source.find(close, raw.end())
                end = n if end < 0 else end + len(close)
            else:
                j = i + 1
                while j < n and source[j] != '"':
                    j += 2 if source[j] == '\\' else 1
                end = min(j + 1, n)
        elif source[i] == "'":
            match = _CHAR_LITERAL.match(source, i)
            end = match.end() if match else i + 1
        else:
            end = i + 1
        out.append(source[i:end])
        i = end
    return ''.join(out)

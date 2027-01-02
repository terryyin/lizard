'''
Language parser for Rust lang
'''

from itertools import chain, islice
import re

from .code_reader import CodeReader, MemberName
from .clike import CCppCommentsMixin
from .condition_nesting import RustConditionNesting
from .rust_comments import CHAR_LITERAL, flatten_nested_comments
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
# A keyword alone between brackets is macro input, as in Token![fn]. Rust has no other
# use for it there. A `return` or `break` can be alone, so they are not in this list.
_LONE_KEYWORDS = ("else", "fn", "for", "if", "loop", "match", "try", "where", "while")
# Start with one set of letters, so that `re` rejects most other tokens at once.
# This also marks a name such as `en`, which changes nothing.
_LONE_KEYWORD = (
    "|[" + "".join(sorted({word[0] for word in _LONE_KEYWORDS})) +
    "](?:" + "|".join(word[1:] for word in _LONE_KEYWORDS) +
    r")(?=\s*[)\]}])(?P<rust_lone_keyword>)"
)
# Start with the opener, because it is rare. That keeps this search fast and linear.
_MAY_HAVE_LONE_KEYWORD = re.compile(
    r"[(\[{][ \t]*(?:" + "|".join(_LONE_KEYWORDS) + r")\s*[)\]}]")
# A binder lists lifetimes: for<'a>, for<>, for<#[cfg(unix)] 'a>.
# The pattern of a loop can start with a type: for <Unit as Shape>::EMPTY in shapes.
# A comment stops at the next opener, and an attribute at a quote or a comment.
# So the text that all the searches read together grows linearly with the source.
_BINDER_TRIVIA = r'(?:\s|/\*(?:[^*/]|\*(?!/)|/(?!\*))*\*/|//[^\n]*\n)*'
# Start with the plain word, so that `re` rejects other tokens at once.
_BINDER = (
    r"|for(?P<rust_binder>)(?=" + _BINDER_TRIVIA + "<" + _BINDER_TRIVIA +
    r"(?:>|(?:\#" + _BINDER_TRIVIA + r"\[[^\[\]/\"']*\]" + _BINDER_TRIVIA + ")*'))"
)
# This search also reads comments, so it does not skip them. That keeps it linear.
_MAY_HAVE_BINDER = re.compile(r"\bfor\s*(?:/|<\s*['>\#/])")


class RustReader(CodeReader, CCppCommentsMixin):
    # pylint: disable=R0903

    ext = ['rs']
    language_names = ['rust']
    nested_structure_keywords = frozenset((
        'if', 'else', 'for', 'while', 'loop', 'match'))
    nested_functions_own_structures = True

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

    def condition_nesting(self, depth_tokens):
        return RustConditionNesting(self.context, depth_tokens)

    def starts_match_arm(self, token):
        """Whether this "if" or "=>" is the first one of a match arm."""
        return any(state.starts_match_arm(token) for state in self.parallel_states)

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
            r"|" + CHAR_LITERAL.pattern +
            r"|(?:'\w+\b)")  # lifetimes, labels
        raw_strings = 'r"' in source_code or 'r#' in source_code
        if raw_strings:
            addition += _RAW_STRING_TOKEN
        source_code = flatten_nested_comments(source_code)
        if token_class is None:
            addition += _BINDER + _LONE_KEYWORD  # in every file, to compile no second pattern
        if token_class is None and 'quote' in source_code and _QUOTE_PATH.search(source_code):
            pattern = compiled_token_pattern(addition + _ATTRIBUTE_OPEN, source_code)
            return _quote_tokens(_rust_tokens(pattern.finditer(source_code)))
        if token_class is None and '#' in source_code:
            pattern = compiled_token_pattern(addition + _ATTRIBUTE_OPEN, source_code)
            return _rust_tokens(pattern.finditer(source_code))
        if token_class is None and (raw_strings or _MAY_HAVE_BINDER.search(source_code)
                                    or _MAY_HAVE_LONE_KEYWORD.search(source_code)):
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
    if match.lastgroup == 'rust_binder' or (
            match.lastgroup == 'rust_lone_keyword' and _follows_opener(match)):
        # No metric counts a marked keyword as a structure.
        return MemberName(token)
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


def _follows_opener(match):
    # Stay on the line, because the line before can end with a comment.
    source, start = match.string, match.start()
    while start and source[start - 1] in ' \t':
        start -= 1
    return start > 0 and source[start - 1] in '([{'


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

    for token in tokens:
        if isinstance(token, _Attribute):
            yield from _quote_attribute(token, tokens, template is not None)
            continue
        if token.isspace() or (token[0] == '/' and token.startswith(('//', '/*'))):
            yield token
            continue
        if token in _TOKEN_TREE_DEPTH:
            depth += _TOKEN_TREE_DEPTH[token]
        elif token[0] == '#' and token.endswith('('):
            # The lexer joins the hash and parenthesis of a repetition.
            depth += 1
        if template is not None:
            if depth > template:
                if token[-1] == '(' and token[0] == '#':
                    yield from ('"#', '"(')
                else:
                    yield '"' + token
                continue
            template = None
        elif spans and depth == spans[-1] and token == '=>':
            template = spans.pop() - 1
            yield '"=>'
            continue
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
        yield token


def _quote_attribute(token, tokens, generated):
    parts = islice(tokens, token.remaining)
    if not generated:
        yield token
        yield from parts
        return
    # A generated attribute can contain a multiline constraint.
    for part in chain((token,), parts):
        yield part if part.isspace() or part.startswith(('//', '/*')) else '"' + part

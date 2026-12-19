'''
Language parser for Rust lang
'''

import re

from .code_reader import CodeReader
from .clike import CCppCommentsMixin
from .golike import GoLikeStates
from .token_pattern import compiled_token_pattern, tokens_from_matches


# Rust punctuation is ASCII. U+200E and U+200F are whitespace in Rust.
_NON_ASCII_IDENTIFIER_CHAR = r'[^\x00-\x7f\s\u200e\u200f]'
_RAW_STRING_TOKEN = (
    # Raw text, byte and C strings. Reject prefixes within names and suffixes.
    r'''|(?=[bcr])(?<![A-Za-z0-9_'"#])(?<!''' + _NON_ASCII_IDENTIFIER_CHAR + r')'
    r'[bc]?r(?P<rust_raw_hashes>#{0,255})"[^"]*'
    r'(?:"(?!(?P=rust_raw_hashes))[^"]*)*"(?P=rust_raw_hashes)'
    r'(?:(?:[A-Za-z_]|' + _NON_ASCII_IDENTIFIER_CHAR +
    r')(?:[A-Za-z_0-9]|' + _NON_ASCII_IDENTIFIER_CHAR + r')*)?'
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
            # char literals, before lifetimes, which also start with `'`
            r"|(?:'(?:\\(?:x[0-9a-fA-F]{2}|u\{[0-9a-fA-F]+\}|.)|[^'\\\n])')"
            r"|(?:'\w+\b)")  # lifetimes, labels
        custom = token_class is not None
        if 'r"' in source_code or 'r#' in source_code:
            addition += _RAW_STRING_TOKEN
            if token_class is None:
                token_class = _rust_token_text
        source_code = _flatten_nested_comments(source_code)
        if custom or 'quote' not in source_code or not _QUOTE_PATH.search(source_code):
            return CodeReader.generate_tokens(source_code, addition, token_class)
        return _quote_tokens(source_code, addition, token_class)

    def preprocess(self, tokens):
        """Normalize macro interpolations and empty closure openers."""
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
                if token[0] == '/':  # comments do not end an expression
                    yield token
                    continue
                if _INTERPOLATION.fullmatch(token):
                    # Keep fn #name intact, but expose a repetition's parenthesis.
                    if token.endswith('('):
                        yield '#'
                        token = '('
                    elif token[1].isspace():
                        token = '#' + token[1:].lstrip()
                yield token
            else:
                yield token
            last = token


def _rust_token_text(match):
    token = match[0]
    if match.lastgroup == 'rust_raw_hashes':
        # Extensions identify string tokens by the first quote.
        return '"' + token
    return token


class RustStates(GoLikeStates):  # pylint: disable=R0903
    FUNC_KEYWORD = 'fn'
    # In a match subject, a `{` after one of these opens a block.
    _SUBJECT_BLOCK_KEYWORDS = frozenset((
        'unsafe', 'else', 'loop', 'async', 'move', 'const', '!'))
    # In a match subject, each of these takes an expression, then a block.
    _SUBJECT_KEYWORDS_BEFORE_BLOCK = frozenset(('if', 'while', 'for', 'match'))

    def __init__(self, context, in_match_arms=False):
        super().__init__(context)
        self._forgive_enclosing = (context.forgive
                                   and context.current_function is not context.global_pseudo_function)
        self._in_match_arms = in_match_arms
        self._seen_match_arm = False
        self._match_subject_nesting = 0
        self._match_subject_blocks = 0
        # Paren depth of each `if` still waiting for its body, innermost last.
        self._if_body_depths = []
        self._else_pending = False
        self._paren_depth = 0

    def _state_global(self, token):
        if token == '=>':
            if self._in_match_arms:
                if self._seen_match_arm:
                    self.context.add_condition()
                self._seen_match_arm = True
            return
        if token == 'match':
            self._match_subject_nesting = 0
            self._match_subject_blocks = 0
            self._state = self._match_subject
            return
        if self._count_let_else(token):
            return
        super()._state_global(token)

    def _function_name(self, token):
        if token == '(':
            # A bare function type has no name between `fn` and `(`.
            self._fold_signature()
            self.next(self._state_global, token)
        else:
            super()._function_name(token)

    def _expect_function_impl(self, token):
        if token == '{':
            # Bracket depth guards semicolons. A brace still starts the body.
            self.br_count = 0
            super()._expect_function_impl(token)
        elif token in ('[', '('):
            self.br_count += 1
        elif token in (']', ')') and self.br_count:
            self.br_count -= 1
        elif token == ';' and not self.br_count:
            self._fold_signature()
            if not self._forgive_enclosing:
                self.context.forgive = False
            self.next(self._state_global)

    def _fold_signature(self):
        self.fold_into_enclosing_function()
        # The enclosing scope already counted the opening `fn` token.
        self.context.current_function.nloc -= 1
        self.context.current_function.token_count -= 1

    def _function_impl(self, token):
        # A full function body consumes the pending forgiveness.
        self._forgive_enclosing = False
        super()._function_impl(token)

    # Brackets that group the type or pattern of one parameter.
    _PARAMETER_OPENERS = frozenset(('(', '[', '{', '<'))
    _PARAMETER_CLOSERS = frozenset((')', ']', '}', '>'))
    _parameter_nesting = 0

    @GoLikeStates.read_inside_brackets_then("()", '_expect_function_impl')
    def _function_dec(self, token):
        if token == '(' and self.br_count == 1:
            self._parameter_nesting = 0
            return
        if token in self._PARAMETER_OPENERS and (
                # Generic arguments follow a name: Vec<T>, for<'a>.
                # Otherwise `<` compares, as in [u8; (1 < 2) as usize].
                token != '<' or self.last_token.isidentifier()):
            self._parameter_nesting += 1
        elif token in self._PARAMETER_CLOSERS and self._parameter_nesting:
            self._parameter_nesting -= 1
        function = self.context.current_function
        if token in ('(', ')'):
            return
        if token == ',' and self._parameter_nesting and function.full_parameters:
            # A comma inside one parameter, as in HashMap<K, V>,
            # Fn(i32, i32) or (a, b): (u8, u8), does not start another.
            function.full_parameters[-1] += " ,"
            self.context.add_to_long_function_name(" ,")
        else:
            self.context.parameter(token)

    def _count_let_else(self, token):
        """Count `let ... else`. The `else` of an `if` is not another condition.

        Brace bodies are separate state machines, so an `if` and its `else`
        are both seen here with the body omitted. The body is the `{` that
        returns to the parenthesis depth where that `if` began.
        """
        if token != 'else':
            self._else_pending = False
        if token in '([':
            self._paren_depth += 1
        elif token in ')]' and self._paren_depth:
            self._paren_depth -= 1
        if token == 'else':
            if not self._else_pending:
                self.context.add_condition()
            self._else_pending = False
            return True
        if token == 'if':
            self._if_body_depths.append(self._paren_depth)
            return False
        if (token == '{' and self._if_body_depths
                and self._paren_depth == self._if_body_depths[-1]):
            self._if_body_depths.pop()
            self.sub_state(self.statemachine_clone(), self._if_body_closed)
            return True
        return False

    def _if_body_closed(self):
        self._else_pending = True

    def _match_subject(self, token):
        if token in ('(', '['):
            self._match_subject_nesting += 1
        elif token in (')', ']', '}', ';') and not self._match_subject_nesting:
            # No arms: a `match` among the tokens of a macro,
            # as in quote! { match #value #arms; }
            self.next(self._state_global, token)
        elif token in (')', ']', '}'):
            self._match_subject_nesting -= 1
        elif token == '{':
            if (self._match_subject_nesting
                    or self.last_token in self._SUBJECT_BLOCK_KEYWORDS):
                # A block inside the subject: match unsafe { f() } { .. }
                self._match_subject_nesting += 1
            elif self._match_subject_blocks:
                # The block of an `if` in the subject:
                # match if a { 1 } else { 2 } { .. }
                self._match_subject_blocks -= 1
                self._match_subject_nesting += 1
            else:
                self.sub_state(
                    RustStates(self.context, in_match_arms=True),
                    self._end_match)
        elif (token in self._SUBJECT_KEYWORDS_BEFORE_BLOCK
              and not self._match_subject_nesting):
            self._match_subject_blocks += 1

    def _end_match(self):
        self.next(self._state_global)


# Raw identifiers and strings match at their prefix, before the hash.
# A hash immediately after a string can start an interpolation.
_INTERPOLATION = re.compile(r'#[^\S\n]*(?!(?:b|c)?r#*")(?:\(|r#\w+|[^\W\d]\w*)')
_QUOTE_PATH = re.compile(
    r'\bquote\s*::\s*(?:quote(?:_spanned)?\b|\*|\{[^}]*\bquote(?:_spanned)?\b)'
    r'|\bextern\s+crate\s+quote\b')
_QUOTE_MACROS = {'quote', 'quote_spanned'}
_TOKEN_TREE_DEPTH = {'(': 1, '[': 1, '{': 1, ')': -1, ']': -1, '}': -1}


def _quote_tokens(source, addition, token_class):
    """Keep macro delimiters visible and mark only the template as data."""
    matches = compiled_token_pattern(addition).finditer(source)
    previous = before = prefix = qualifier = None
    depth = 0
    template = None
    spans = []
    shadows = []
    import_depth = None

    def read_token(match):
        nonlocal previous, before, prefix, qualifier, depth, template, import_depth
        token = match[0]
        if token.isspace() or token[:2] in ('//', '/*'):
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
        return token if token_class is None else token_class(match)

    for token in tokens_from_matches(matches, read_token):
        if token[:2] == '"#' and token.endswith('('):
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

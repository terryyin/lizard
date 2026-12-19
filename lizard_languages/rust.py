'''
Language parser for Rust lang
'''

from itertools import islice
import re

from .code_reader import CodeReader
from .clike import CCppCommentsMixin
from .golike import GoLikeStates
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
        addition = (
            interpolation +
            r"|(?:r#\w+)"  # raw identifiers, before '#' can start a macro
            # char literals, before lifetimes, which also start with `'`
            r"|(?:'(?:\\(?:x[0-9a-fA-F]{2}|u\{[0-9a-fA-F]+\}|.)|[^'\\\n])')"
            r"|(?:'\w+\b)")  # lifetimes, labels
        raw_strings = 'r"' in source_code or 'r#' in source_code
        if raw_strings:
            addition += _RAW_STRING_TOKEN
        source_code = _flatten_nested_comments(source_code)
        if token_class is None and '#' in source_code:
            pattern = compiled_token_pattern(addition + _ATTRIBUTE_OPEN)
            return _rust_tokens(pattern.finditer(source_code))
        if token_class is None and raw_strings:
            token_class = _rust_token_text
        return CodeReader.generate_tokens(source_code, addition, token_class)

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
    token = match.group(0)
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


class RustStates(GoLikeStates):  # pylint: disable=R0903
    # Rust has no Go type declarations. In macros, `$type` can precede a body.
    TYPE_KEYWORD = None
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

    _SIGNATURE_CLOSERS = {'(': ')', '[': ']', '{': '}', '<': '>'}

    def _skip_type_parameters(self, token):
        self._open_signature_group(token, in_type_parameters=True)

    def _expect_function_impl(self, token):
        if token == '{':
            super()._expect_function_impl(token)
        elif token in ('[', '(', '<'):
            self._open_signature_group(token)
        elif token == '!' and (self.last_token.isidentifier() or self.last_token.startswith('r#')):
            self.next(self._after_type_macro_bang)
        elif token in (';', ')', ']', '}'):
            # A macro can end after a signature without a semicolon.
            # Its closing delimiter still belongs to the enclosing scope.
            self._fold_signature()
            if not self._forgive_enclosing:
                self.context.forgive = False
            self.next(self._state_global, token)

    def _after_type_macro_bang(self, token):
        if token == '{':
            self._open_signature_group(token)
        else:
            self.next(self._expect_function_impl, token)

    def _open_signature_group(self, token, in_type_parameters=False):
        after_group = (self._expect_function_dec if in_type_parameters
                       else self._expect_function_impl)
        ends = [self._SIGNATURE_CLOSERS[token]]

        def read_group(token):
            expected = ends[-1]
            if token == expected:
                ends.pop()
                if not ends:
                    self.next(after_group)
            elif expected == '>' and token in (')', ']', '}'):
                # Macro input can end with a partial type like `Vec<`.
                # The closing delimiter belongs to the enclosing scope.
                self._fold_signature()
                self.next(self._state_global, token)
            elif token in ('[', '(', '{') or (token == '<' and expected == '>'):
                # Angles can be operators inside a const block or macro.
                ends.append(self._SIGNATURE_CLOSERS[token])

        self.next(read_group)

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
_CHAR_LITERAL = re.compile(
    r"'(?:\\(?:x[0-9a-fA-F]{2}|u\{[0-9a-fA-F]+\}|.)|[^'\\\n])'")
_RAW_STRING = re.compile(r'[bc]?r(#*)"')


def _flatten_nested_comments(source):
    """Rust block comments nest: `/* a /* b */ c */` is one comment.
    The shared tokenizer ends a block comment at its first `*/`, so a nested
    one (e.g. `src/**/foo.rs` in a doc comment) leaks the rest of the comment
    into the code. Break the inner `*/`s so the comment is read whole.
    Strings, raw strings, char literals and line comments are skipped, so a
    `/*` inside them does not open a comment."""
    if '/*' not in source:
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

'''
Language parser for Ruby
'''

import re
from functools import lru_cache

from .rubylike import RubylikeReader, RubylikeStateMachine
from .js_style_regex_expression import js_style_regex_expression
from .js_style_regex_context import _REGEX_LITERAL_RE
from .ruby_documentation import may_have_documentation, pattern_for_fragment
from .ruby_nesting import NESTING_METRICS, CombinedNesting
from .source_documentation import tokens_ignoring_documentation
from .token_pattern import compiled_token_pattern, tokens_in_span


class MyToken(str):
    def __new__(cls, value, *_):
        val = value.group(0) if hasattr(value, 'group') else value
        return super(MyToken, cls).__new__(cls, val)

    def __init__(self, value):
        super(MyToken, self).__init__()
        self.begin = value.start() if hasattr(value, 'start') else 0


class _HeredocCall(MyToken):
    def __init__(self, match, executable):
        super().__init__(match)
        self.body_start = match.start('heredoc_body') - self.begin - 1
        self.executable = executable


class _Append(MyToken):
    """The code from `pages <<~MASK` to a later line that reads `MASK`."""


class _HeredocLines(str):
    """Line breaks in a literal whose opener was already emitted."""


class _MethodName(str):
    """A keyword that names a method, `m.end(0)` or `def self.for(user)`:
    neither the reader nor a metric reads it as a structure."""

    is_member_name = True


# The words that the reader or a metric reads as a keyword.
_KEYWORDS = frozenset((
    'begin', 'end', 'do', 'then', 'def', 'class', 'module', 'it', 'not', 'in',
    'if', 'unless', 'else', 'elsif', 'elseif', 'elif', 'case', 'when',
    'while', 'until', 'for', 'foreach', 'and', 'or', 'rescue', 'ensure',
    'try', 'catch', 'finally', 'except', 'switch', 'with', 'return',
    'yield'))
_NAME_BEFORE = frozenset(('.', 'def'))
_RUBY_WORD_TOKENS = r"|\w+:|\$\w+|\.+|:?\@{0,2}\w+\??\!?"


def _paired(opening, closing):
    '''A % literal from its opening to its closing bracket. A pair of
    the same brackets nests, as in `%w(a (b) c)` and `%r{#{a}}`. Real code
    nests at most two levels deep; this allows three.'''
    opening, closing = re.escape(opening), re.escape(closing)
    body = r"(?:\\.|[^" + opening + closing + r"\\])*"
    for _ in range(3):
        body = (r"(?:\\.|[^" + opening + closing + r"\\]|" +
                opening + body + closing + r")*")
    return opening + body + closing


def _any_delimited(one_line, name, excluded=''):
    '''A bracket pair, or any other punctuation that closes itself, such
    as `%q@a@` or `%q#a#`, except the `excluded`. Such a delimiter ends
    the literal on its line, so a `%` in a regex that the reader misses,
    such as `/^%w/`, cannot run far. Only a `%r` regex with such a
    delimiter can span lines, as an `x` flag regex often does.'''
    pairs = "|".join(_paired(pair[0], pair[1])
                     for pair in ('{}', '()', '[]', '<>'))
    line_end = r"\n" if one_line else ""
    delimiter = "(?P=" + name + ")"
    other = ("(?P<" + name + r">[^\w\s(){}\[\]<>" + excluded + "])" +
             r"(?:\\.|(?!" + delimiter + r")[^\\" + line_end + "])*" +
             delimiter)
    return "(?:" + pairs + "|" + other + ")"


# A `%` right after an operand, as in `n%i==0`, is modulo. So is a bare
# `%=`, as in `a %= 2`.
_PERCENT_LITERAL = (r"(?<![\w)\]}])\%(?:[qQwWiIsx]" +
                    _any_delimited(True, 'percent_typed') +
                    r"|" + _any_delimited(True, 'percent_bare', '=') +
                    r"|r" + _any_delimited(False, 'percent_regex') +
                    r"[a-z]*)")
_UNESCAPED_INTERPOLATION = re.compile(r"(?<!\\)(?:\\\\)*#\{")


# A `<<LABEL` after an operator, a comma or an open bracket starts a heredoc.
# After a value, such as `@pages <<-delta` or `self <<-delta`, it appends or
# shifts. After a name and a space, `puts <<~HELP`, it starts a heredoc
# unless the name is a local variable. `_is_append` decides that.
_HEREDOC_LABEL = r"(?:'[^\W\d]\w*'|\"[^\W\d]\w*\"|`[^\W\d]\w*`|[^\W\d]\w*)"
_HEREDOC_OPENER = r"<<[-~]?" + _HEREDOC_LABEL
_HEREDOC_RECEIVER = (
    r"(?<![\w@$])(?<!(?<!:):)(?!(?:class|def|end|self|nil|true|false)\b)"
    r"(?P<heredoc_receiver>[^\W\d]\w*[?!]?)[ \t]+(?=<<)")
_HEREDOC_END = r"^(?(heredoc_indent)[ \t]*)(?P=heredoc_label)\r?$"
_HEREDOC_LINE = r"(?!" + _HEREDOC_END + r")[^\n]*\n"
_SIMPLE_HEREDOC = (
    r"(?:(?<!\\\n)(?<!\\\r\n)^[ \t]*|(?<=[=(,\[{|:+<>&;])[ \t]*|" + _HEREDOC_RECEIVER + r")"
    r"<<(?P<heredoc_indent>[-~])?(?P<heredoc_quote>['\"`])?"
    r"(?P<heredoc_label>[^\W\d]\w*)(?(heredoc_quote)(?P=heredoc_quote))"
    r"(?P<heredoc_suffix>(?:(?!" + _HEREDOC_OPENER + r")[^\n])*)\n"
    # The limit keeps a file with many shifts from being searched again and again.
    r"(?(heredoc_receiver)(?=(?:" + _HEREDOC_LINE + r"){0,200}" + _HEREDOC_END + r"))"
    r"(?P<heredoc_body>(?:" + _HEREDOC_LINE + r")*)" + _HEREDOC_END
)
_HEREDOC_REFERENCE = re.compile(r"(?:[A-Z]\w*(?:::[A-Z]\w*)*|[@$]?[a-z_]\w*)(?:\.[a-z_]\w*[?!]?)*\}")
_FIRST_TEXT = re.compile(
    r"(?:[ \t]*\r?\n)*([ \t]*)((?:end|else|elsif|when|in|rescue|ensure)\b|[)\]}])?")
# A name before one of these signs, or in a `def` line, can be a variable.
_VARIABLES = re.compile(
    r"\b[^\W\d]\w*(?=\s*(?:[,)|}\]:>]|(?:[-+*/%|&^]{0,2}|<<|>>)=(?![=~>])|in\b))"
    r"|(?:=>|\bin\b)\s*\w+|\bdef\b[^\n]*")


def _heredoc_token(match, file):
    if match['heredoc_label'] is None:
        return MyToken(match)
    if match['heredoc_receiver'] and _is_append(match, file):
        return _Append(match)
    body = match['heredoc_body']
    executable = '#{' in body and match['heredoc_quote'] != "'" and any(
        marker[0] == '#{' and not _HEREDOC_REFERENCE.match(body, marker.end())
        for marker in _INTERPOLATION_MARKERS.finditer(body))
    if match['heredoc_receiver'] or executable or match['heredoc_suffix'].strip():
        return _HeredocCall(match, executable)
    return MyToken(match)


def _is_append(match, file):
    """The text of a heredoc is seldom indented like its opener. The statement
    after `pages <<~MASK` is, unless it closes the block around it."""
    source, start = match.string, match.start('heredoc_receiver')
    if source[start-1:start] == '.':
        return False
    line = _FIRST_TEXT.match(source, source.rfind('\n', 0, start) + 1)
    following = _FIRST_TEXT.match(source, match.start('heredoc_body'))
    return (following[1] == line[1] or following[2] is not None) and (
        match['heredoc_receiver'] in _variables_in(file))


@lru_cache(maxsize=1)
def _variables_in(source):
    return frozenset(re.findall(r"\w+", " ".join(_VARIABLES.findall(source))))


_INTERPOLATION_MARKERS = re.compile(r"\\.|#\{", re.S)


class RubyReader(RubylikeReader):
    # pylint: disable=R0903

    _control_flow_keywords = RubylikeReader._control_flow_keywords | {'unless'}
    ext = ['rb']
    language_names = ['ruby']

    def preprocess(self, tokens):
        """Drop spaces, and mark a keyword right after '.', '&.' or 'def'
        on the same line as the name of a method.  At the end of a line,
        call `context.at_line_end` once if the state machine set it."""
        keywords, name_before = _KEYWORDS, _NAME_BEFORE
        context = self.context
        context.at_line_end = None
        name_follows = False
        tokens = _expand_regexp_interpolation(_expand_percent_interpolation(tokens))
        for token in tokens:
            if type(token) is _HeredocLines:
                # The opener is the literal's token. Its disjoint body
                # contributes physical lines after the call closes.
                for _ in token:
                    yield '\n'
                context.add_nloc(len(token))
                continue
            if token.isspace():
                if token != '\n':
                    continue
                if context.at_line_end is not None:
                    # The state machine has read the last token of the
                    # line.  The next line decides if the expression ends.
                    yield token
                    token = yield from self._after_line_end(tokens)
                    if token is None:
                        return
            if name_follows and token in keywords:
                name_follows = False
                yield _MethodName(token)
                continue
            name_follows = token in name_before
            yield token
        if context.at_line_end is not None:
            context.at_line_end()

    def use_reader_nesting(self, metric):
        parser = self.parallel_states[0]
        if isinstance(parser, RubylikeStateMachine):
            nesting = NESTING_METRICS[metric](self.context.current_function)
            if parser.nesting:
                nesting = CombinedNesting(parser.nesting, nesting)
            parser.track_nesting_depth(nesting)

    def _after_line_end(self, tokens):
        """Find the next token after blank and comment lines.  Unless it
        goes on with the expression, `.map` or `&.map`, call
        `context.at_line_end` first.  Then pass on the skipped lines, so
        that a comment such as `#lizard forgive` comes after the end."""
        context = self.context
        skipped = []
        token = None
        for token in tokens:
            if token.isspace() and token != '\n':
                continue
            if token == '\n' or self.get_comment_from_token(token) is not None:
                skipped.append(token)
                continue
            break
        else:
            token = None
        if token not in ('.', '&'):
            at_line_end, context.at_line_end = context.at_line_end, None
            at_line_end()
        yield from skipped
        return token

    @staticmethod
    @js_style_regex_expression(language='ruby')
    def generate_tokens(source_code, addition='', token_class=None):
        addition = (r"|\w+:|\$\w+|\.+|:?\@{0,2}\w+\??\!?"
                    # Keep the colon in ?:, ?\: and $: separate from multiplication.
                    r"|:(?<!\?:)(?<!\?\\:)(?<!\$:)\*\*?"
                    r"|" + _PERCENT_LITERAL + addition)
        plain_tokens = addition
        read_token = MyToken
        if "<<" in source_code:
            addition = "|" + _SIMPLE_HEREDOC + addition

            def read_token(match):
                return _heredoc_token(match, source_code)
        percent_strings = '%(' in source_code or '%Q(' in source_code
        bracket_stack = []
        source = source_code
        while source is not None:
            tokens = tokens_ignoring_documentation(
                source, addition, read_token, pattern_for_fragment(source, source is source_code),
                may_have_documentation(source))
            if read_token is not MyToken:
                tokens = _read_appends(tokens, source, plain_tokens)
            for token in tokens:
                if token == "{":
                    bracket_stack.append("{")
                elif token == "}":
                    if bracket_stack:
                        if bracket_stack.pop() == '#{':
                            source = '"'+source[token.begin + 1:]
                            yield token
                            break
                elif token.startswith('"'):
                    marker = token.find('#{')
                    if marker > 0 and token[marker - 1] == '\\':
                        match = _UNESCAPED_INTERPOLATION.search(token)
                        marker = match.end() - 2 if match else -1
                    if marker != -1:
                        yield token[:marker] + '"'
                        yield '${'  # because #will be regarded as comments
                        bracket_stack.append('#{')
                        source = source[token.begin + marker + 2:]
                        break
                if type(token) is _HeredocCall:
                    yield from tokens_in_span(
                        compiled_token_pattern(r"|\#[^\n]*|" + _HEREDOC_OPENER + plain_tokens),
                        token, 0, token.body_start, MyToken)
                    body = token.executable and _interpolation_tokens(
                        token, token.body_start, len(token), plain_tokens)
                    yield from body or (_HeredocLines("\n" * token.count("\n")),)
                else:
                    if percent_strings and token.startswith(('%(', '%Q(')) and '#{' in token:
                        token.percent_interpolation = addition
                    yield token
            else:
                source = None


def _read_appends(tokens, source, addition):
    for token in tokens:
        if type(token) is _Append:
            yield from tokens_in_span(compiled_token_pattern(r'|\#[^\n]*' + addition), source,
                                      token.begin, token.begin + len(token), MyToken)
        else:
            yield token


def _expand_percent_interpolation(tokens):
    for token in tokens:
        addition = getattr(token, 'percent_interpolation', None)
        if addition is None:
            yield token
        else:
            yield from _percent_interpolation_tokens(token, addition)


def _percent_interpolation_tokens(token, addition):
    start = token.index('(') + 1
    return _interpolation_tokens(token, start, len(token) - 1, addition) or [token]


def _interpolation_tokens(token, start, end, addition):
    fragments = []
    pattern = compiled_token_pattern(r'|\#[^\n]*' + addition)

    while start < end:
        marker = next((match for match in _INTERPOLATION_MARKERS.finditer(token, start, end)
                       if match[0] == '#{'), None)
        if marker is None:
            break
        expression, closing = _interpolation_expression(token, marker.end(), end, pattern)
        if closing is None:
            return []
        fragments.extend(('"'+token[start:marker.start()]+'"', '${'))
        fragments.extend(expression)
        fragments.append(closing)
        start = closing.begin + 1

    if not fragments:
        return []
    fragments.append('"'+token[start:end]+'"')
    return fragments


def _interpolation_expression(token, start, end, pattern):
    parts = []
    braces = 0
    for current in tokens_in_span(pattern, token, start, end, MyToken):
        if current == '{':
            braces += 1
        elif current == '}':
            if not braces:
                return parts, current
            braces -= 1
        parts.append(current)
    return parts, None


_REGEXP_INTERPOLATION_MARKERS = re.compile(r"\\.|#\{[@$]?[A-Za-z_]\w*(?:::[A-Za-z_]\w*)*\}|#\{", re.S)


def _has_regexp_expression(text):
    return '#{' in text and any(marker[0] == '#{' for marker in _REGEXP_INTERPOLATION_MARKERS.finditer(text))


def _plain_heredoc_at(source, opener):
    space = opener
    while space > 0 and source[space-1] in ' \t':
        space -= 1
    word = space
    while word > 0 and (source[word-1].isalnum() or source[word-1] in '_?!'):
        word -= 1
    pattern = re.compile(_SIMPLE_HEREDOC, re.M)
    match = pattern.match(source, word) or pattern.match(source, space) or pattern.match(source, opener)
    if match is None or match['heredoc_receiver'] and _is_append(match, source):
        return None
    if match['heredoc_quote'] == "'" or not _has_regexp_expression(match['heredoc_body']):
        return match
    return None


def _expand_regexp_interpolation(tokens):
    addition = _RUBY_WORD_TOKENS + r"|" + _PERCENT_LITERAL
    for token in tokens:
        if (token.startswith('/') and _has_regexp_expression(token)
                and _REGEX_LITERAL_RE.fullmatch(token)):
            yield from _interpolation_tokens(token, 1, token.rfind('/'), addition) or [token]
        else:
            yield token

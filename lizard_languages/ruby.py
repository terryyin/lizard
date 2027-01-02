'''
Language parser for Ruby
'''

import re
from itertools import chain, repeat

from .rubylike import RubylikeReader, RubylikeStateMachine
from .js_style_regex_context import _MARK_CACHE, REGEX_START_MARKER, REGEX_TOKEN
from .js_style_regex_expression import _yield_unmarked, js_style_regex_expression
from .js_style_regex_forward_scan import mark_forward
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


def _regexp_parts(token, texts):
    """Give the texts of a token its class and their offsets."""
    if not isinstance(token, MyToken):
        yield from texts
        return
    begin = token.begin
    for text in texts:
        part = MyToken(text)
        part.begin = begin
        begin += len(text)
        yield part


class _HeredocLines(str):
    """The line breaks in the text of a heredoc, after its opener's line."""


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


# Without this, `//` hides the rest of its line, as a comment in C does.
_EMPTY_REGEXP = r"//[imxounes]*(?=[ \t]*[,)\]}#])|//(?<!://)[imxounes]*(?=\.\w)"
# `?(` as a value, as in `open ? ?( : ?)`. In `ready ?(a) : b`, a name comes first.
_BRACKET_CHARACTER = (r"\?(?:(?<=[=,(\[{:|&+*<>]\?)|(?<=[=,(\[{:|&+*<>] \?)|(?<=[=,(\[{:|&+*<>]  \?)|(?<=\s\? \?))"
                      r"[(\[{)\]}]")
# A `%` right after an operand, as in `n%i==0`, is modulo. So is a bare
# `%=`, as in `a %= 2`. The two literals above go with each use of this. Each
# starts with a plain character, so that the lexer can skip it fast.
_PERCENT_LITERAL = (_EMPTY_REGEXP + "|" + _BRACKET_CHARACTER + r"|\%(?<![\w)\]}]\%)(?:[qQwWiIsx]" +
                    _any_delimited(True, 'percent_typed') +
                    r"|" + _any_delimited(True, 'percent_bare', '=') +
                    r"|r" + _any_delimited(False, 'percent_regex') +
                    r"[a-z]*)")
_CODE_TOKENS = (r"|\w+:|\$\w+|\.+|:?\@{0,2}\w+\??\!?"
                # Keep the colon in ?:, ?\: and $: separate from multiplication.
                r"|:(?<!\?:)(?<!\?\\:)(?<!\$:)\*\*?"
                r"|" + _PERCENT_LITERAL)
# The line after `def name` cannot start with a division. After `x.` at the end
# of a line, `def def` calls a method, so its `/` can be the name of an operator.
# A slash in `#$/`, `\c/`, `\C-/` or `\M-/` does not end the regexp.
_RETURNED_REGEXP = re.compile(
    r"def[ \t]+(?!def\b)(?:\w+\.)?\w+[?!]?[ \t]*\r?\n[ \t]*(/(?:\\[^cCM]|[^/\\#]|#(?![{$]))+/[a-z]*)", re.S)
# Lines with nothing that could start a text over more than one line, except for
# the text below. A `def` after them is code.
_PLAIN_LINES = re.compile(
    r"(?:(?:[\w \t.,:;()\[\]{}|&=<>!~*+^@-]|\"[^\"\\#\n]*\"|'[^'\\\n]*')*(?:#[^\n]*)?\r?\n)*[ \t]*")
# Heredocs, documentation, data and directives change how the reader takes the
# code after them. The last one is the character of the placeholder below.
_FILE_MARKER = re.compile("<<|=begin|__END__|lizard forgive|GENERATED CODE|\ue001")
# The start of the string that takes the place of a returned regexp.
_REGEXP_PLACEHOLDER = '"\ue001'
_UNESCAPED_INTERPOLATION = re.compile(r"(?<!\\)(?:\\\\)*#\{")


# `<<LABEL` starts a heredoc at the start of an expression. After a name and a
# space, `puts <<~HELP`, it does if a label line follows. After any other value,
# `@pages <<-delta`, it appends or shifts.
_HEREDOC_OPENER = (r"<<[-~]?(?:'[^\W\d]\w*'|\"[^\W\d]\w*\"|`[^\W\d]\w*`"
                   r"|[^\W\d]\w*\b(?![?!]))")
_OPENER_PARTS = re.compile(r"[<~-]|[^<~-]+")
_SPACE = r"(?:[ \t]|\\\r?\n)"
_EXPRESSION_START = re.compile(
    r"(?:(?<!\\\n)(?<!\\\r\n)^|[=(,\[{|:+<>&;])" + _SPACE + r"*\Z", re.M)
_COMMAND_NAME = re.compile(
    r"(?<![\w@$])(?<!(?<!:):)(?!(?:class|def|end|self|nil|true|false)\b)"
    r"[^\W\d]\w*[?!]?" + _SPACE + r"+\Z")
_HEREDOC_REFERENCE = re.compile(r"(?:[A-Z]\w*(?:::[A-Z]\w*)*|[@$]?[a-z_]\w*)(?:\.[a-z_]\w*[?!]?)*\}")
# A parameter or an assigned name. `NAME` stands for it.
_VARIABLE = (
    r"(?<![\w@$.:~<'\"`-])NAME\b(?:\s*,\s*\*?\w+)*(?:\s*,)?\s*(?:[-+*/%|&^]{1,2}|<<|>>)?=(?![=~>])"
    r"|\bdef\s+[^\s(;]+(?:[^\n]*|\s*\([^()]*)(?<![\w@$.~<'\"`-])NAME\b"
    r"|\|[^|\n]*\bNAME\b[^|\n]*\||(?:=>|\bfor\b)\s*NAME\b")


class _Heredocs:
    """Tell the heredocs of a file from its appends and shifts."""

    def __init__(self, source):
        self.source = source
        # Openers without a label line, and whether a name is a variable.
        # Each answer holds for the rest of the file.
        self.unclosed = set()
        self.variables = {}

    def end_of_text(self, opener, before, source, start):
        """The end of the label line of `opener`, which follows `before`, in
        `source` from `start`, or -1 if no line follows. None if `<<` is an
        operator."""
        name = _COMMAND_NAME.search(before)
        label = opener.lstrip('<-~')
        if start < 0 or opener in self.unclosed or name and self.variables.get(label) or not (
                name or _EXPRESSION_START.search(before)):
            return None
        indent = '[ \\t]*' if opener[2] in '-~' else ''
        closing = re.compile('^' + indent + label.strip('\'"`') + r'(?=\r?$)', re.M).search(source, start)
        if not closing or name and _DATA_MARKER.search(source, start, closing.start()):
            self.unclosed.add(opener)
            return None
        if name and (label[0].islower() or label[0] == '_') and (
                self._is_variable(label) or self._is_variable(name[0].split()[0])):
            return None
        return closing.end()

    def _is_variable(self, name):
        if name not in self.variables:
            self.variables[name] = bool(re.search(_VARIABLE.replace('NAME', re.escape(name)), self.source))
        return self.variables[name]


_DATA_MARKER = re.compile(r"^__END__\r?$", re.M)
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
        self.context.at_line_end = None
        return chain(self._code(tokens), self._end_expression())

    def _code(self, tokens):
        keywords, name_before = _KEYWORDS, _NAME_BEFORE
        context = self.context
        name_follows = False
        for token in tokens:
            if token.isspace():
                if type(token) is _HeredocLines:
                    yield from self._end_expression()
                    yield from repeat('\n', len(token))
                    context.add_nloc(len(token))
                    continue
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
            if token[0] == '%' and '#{' in token and token.startswith(('%(', '%Q(')) and not any(
                    isinstance(p, RubylikeStateMachine) and p.reads_signature() for p in self.parallel_states):
                parts = _interpolation_tokens(token)
                if parts:
                    yield from self._code(_yield_unmarked(parts))
                    continue
            yield token

    def _end_expression(self):
        """Call `context.at_line_end` if it is set. This adds no token."""
        at_line_end, self.context.at_line_end = self.context.at_line_end, None
        if at_line_end is not None:
            at_line_end()
        yield from ()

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
            yield from self._end_expression()
        yield from skipped
        return token

    @staticmethod
    def generate_tokens(source_code, addition='', token_class=None):
        code, regexps = source_code, []
        if not addition:
            code, regexps = _take_out_returned_regexps(source_code)
        tokens = RubyReader._code_tokens(code, addition, token_class)
        if not regexps:
            return tokens
        # `code` is a new string, so no later call can use its marks.
        _, marked = _MARK_CACHE.pop(('ruby', id(code)))
        if marked is code and mark_forward(source_code, js_family=False) is not source_code:
            # The marks were only in the regexps that are not in `code`.
            tokens = _yield_unmarked(tokens, _regexp_parts)
        return _put_back_returned_regexps(tokens, regexps)

    @staticmethod
    @js_style_regex_expression(language='ruby', parts_of=_regexp_parts)
    def _code_tokens(source_code, addition='', token_class=None):
        addition = _CODE_TOKENS + addition
        if "<<" in source_code:
            addition += "|" + _HEREDOC_OPENER
            heredocs = _Heredocs(source_code)
        documented = may_have_documentation(source_code)
        bracket_stack = []
        source = source_code
        # While `source` is the rest of an opener's line: the text of the
        # heredoc, and the code after it.
        text = after_text = None
        while source is not None:
            tokens = tokens_ignoring_documentation(
                source, addition, MyToken,
                pattern_for_fragment(source, source is source_code), documented)
            for token in tokens:
                if token[0] not in '{}"<':
                    yield token
                    continue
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
                elif token.startswith('<<') and token != '<<=':
                    begin, end = token.begin, token.begin + len(token)
                    lines = source if text is None else after_text
                    start = source.find('\n', end) if text is None else 0
                    text_end = heredocs.end_of_text(token, source[max(0, begin - 100):begin], lines, start)
                    if text_end is None:
                        yield from _OPENER_PARTS.findall(token)
                        continue
                    yield token
                    source = source[end:start] if text is None else source[end:]
                    added, after_text = lines[start:text_end], lines[text_end:]
                    text = (text or '') + ('\n' * added.count('\n') if token[-1] == "'" else added)
                    break
                yield token
            else:
                if text is not None:
                    yield from _heredoc_text_tokens(text)
                source, text, after_text = after_text, None, None


def _take_out_returned_regexps(source):
    """Put a string of the same length in place of each regexp on the line
    after `def name`, until a line that could start a text. Return the new
    source and the regexps."""
    parts, regexps, begin = [], [], 0
    if REGEX_START_MARKER in source:
        return source, regexps
    for method in _RETURNED_REGEXP.finditer(source):
        if not _PLAIN_LINES.fullmatch(source, begin, method.start()) or _FILE_MARKER.search(
                source, begin, method.end()):
            break
        parts += source[begin:method.start(1)], _REGEXP_PLACEHOLDER.ljust(len(method[1]) - 1, '_') + '"'
        regexps.append(method[1])
        begin = method.end()
    return "".join(parts) + source[begin:] if regexps else source, regexps


def _put_back_returned_regexps(tokens, regexps):
    for regexp in regexps:
        for token in tokens:
            if token.startswith(_REGEXP_PLACEHOLDER):
                begin, token = token.begin, MyToken(regexp)
                token.begin = begin
                yield token
                break
            yield token
    yield from tokens


def _heredoc_text_tokens(text):
    fragments = []
    if '#{' in text and any(
            marker[0] == '#{' and not _HEREDOC_REFERENCE.match(text, marker.end())
            for marker in _INTERPOLATION_MARKERS.finditer(text)):
        fragments = _interpolation_tokens(text)
    return fragments or [_HeredocLines('\n' * text.count('\n'))]


def _interpolation_tokens(token):
    fragments = []
    start = 0
    pattern = compiled_token_pattern(r'|\#[^\n]*' + _CODE_TOKENS + '|' + REGEX_TOKEN, token)
    if '/' in token:
        # Each part after the first starts with an expression.
        token = '#{'.join(mark_forward(part, js_family=False) for part in token.split('#{'))

    while True:
        marker = next((match for match in _INTERPOLATION_MARKERS.finditer(token, start)
                       if match[0] == '#{'), None)
        if marker is None:
            break
        expression, closing = _interpolation_expression(token, marker.end(), pattern)
        if closing is None:
            return []
        fragments.extend(('"'+token[start:marker.start()]+'"', '${'))
        fragments.extend(expression)
        fragments.append(closing)
        start = closing.begin + 1

    if fragments:
        fragments.append('"'+token[start:]+'"')
    return fragments


def _interpolation_expression(token, start, pattern):
    parts = []
    braces = 0
    for current in tokens_in_span(pattern, token, start, len(token), MyToken):
        if current == '{':
            braces += 1
        elif current == '}':
            if not braces:
                return parts, current
            braces -= 1
        parts.append(current)
    return parts, None

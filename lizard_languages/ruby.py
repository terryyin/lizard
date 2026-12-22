'''
Language parser for Ruby
'''

import re
from bisect import bisect_left

from .rubylike import RubylikeReader, RubylikeStateMachine, _ends_value
from .js_style_regex_expression import js_style_regex_expression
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
        self.opener = MyToken(match['heredoc_opener'])
        self.opener.begin = match.start('heredoc_opener')
        start, end = match.span('heredoc_suffix')
        self.suffix_start = start - self.begin
        self.suffix_end = end - self.begin
        self.body_start = match.start('heredoc_body') - self.begin - 1 if executable else None


class _HeredocLines(str):
    """Line breaks in a literal whose opener was already emitted."""


class _HeredocQueue(MyToken):
    def __init__(self, match):
        super().__init__(match)
        self.openers = match['heredoc_queue']
        self.command = match['heredoc_queue_command']


def _heredoc_token(match):
    if match['heredoc_queue']:
        return _HeredocQueue(match)
    body = match['heredoc_body']
    executable = body and '#{' in body and match['heredoc_quote'] != "'" and any(
        marker[0] == '#{' and not _HEREDOC_REFERENCE.match(body, marker.end())
        for marker in _INTERPOLATION_MARKERS.finditer(body))
    if match['heredoc_suffix'] or executable:
        return _HeredocCall(match, executable)
    return MyToken(match)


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


# A `%` right after an operand, as in `n%i==0`, is modulo. So is a bare
# `%=`, as in `a %= 2`.
_PERCENT_LITERAL = (r"(?<![\w)\]}])\%(?:[qQwWiIsx]" +
                    _any_delimited(True, 'percent_typed') +
                    r"|" + _any_delimited(True, 'percent_bare', '=') +
                    r"|r" + _any_delimited(False, 'percent_regex') +
                    r"[a-z]*)")
_UNESCAPED_INTERPOLATION = re.compile(r"(?<!\\)(?:\\\\)*#\{")


# The opener can stand alone, follow an assignment, or appear in a call.
# Keep a shift such as pages <<~mask separate. An apostrophe inside a word
# is never code, so any opener before such text starts a heredoc.
_HEREDOC_MEMBER = r"\.[A-Za-z_]\w*[!?]?(?:\([ \t]*(?:'[^'\r\n]*'|:\w+|\w+)?[ \t]*\))?"
_HEREDOC_COMMAND_NAME = r"[a-z_]\w*[!?]?"
_HEREDOC_COMMAND_PREFIX = r"^[ \t]*(?P<heredoc_queue_command>" + _HEREDOC_COMMAND_NAME + r")[ \t]+"
_MAYBE_HEREDOC_COMMAND = re.compile(_HEREDOC_COMMAND_PREFIX + r"<<", re.M)
_HEREDOC_END = r"^(?(heredoc_indent)[ \t]*)(?P=heredoc_label)\r?$"
_HEREDOC_LINE = r"(?!" + _HEREDOC_END + r")[^\n]*"
_SIMPLE_HEREDOC = (
    r"(?:(?<!\\\n)(?<!\\\r\n)^[ \t]*|(?<==)[ \t]*|(?P<heredoc_call>(?<=[(,])[ \t]*)|(?P<heredoc_prose>))"
    r"(?P<heredoc_opener><<(?P<heredoc_indent>[-~])?"
    r"(?P<heredoc_quote>['\"`])?(?P<heredoc_label>[A-Za-z_]\w*)"
    r"(?(heredoc_quote)(?P=heredoc_quote)))"
    r"(?P<heredoc_suffix>(?(heredoc_prose)(?:(?!<<)[^\r\n])*|(?:" + _HEREDOC_MEMBER + r")*"
    r"(?(heredoc_call)(?:[ \t]*,[ \t]*(?:\w+:[ \t]+)?[:@]?\w+)*[ \t]*[)\]]*)"
    r"(?:[ \t]*\#[^\r\n]*)?))[ \t]*\r?\n"
    # The limit keeps a file with many shifts from being searched again and again.
    r"(?(heredoc_prose)(?=(?:" + _HEREDOC_LINE + r"\n){0,99}?" + _HEREDOC_LINE + r"\w'\w)"
    r"(?=(?:" + _HEREDOC_LINE + r"\n){1,100}" + _HEREDOC_END + r"))"
    r"(?P<heredoc_body>(?:" + _HEREDOC_LINE + r"\n)*)" + _HEREDOC_END
)
_QUEUE_LABEL = r"""(?:'[A-Za-z_]\w*'|"[A-Za-z_]\w*"|`[A-Za-z_]\w*`|[A-Za-z_]\w*)"""
_QUEUE_OPENER = r"<<[-~]?" + _QUEUE_LABEL
_QUEUE_ARGUMENT = r"(?:\w+:[ \t]+)?" + _QUEUE_OPENER + r"(?:" + _HEREDOC_MEMBER + r")*"
_QUEUE_NEXT = r"(?:[ \t]*,[ \t]*" + _QUEUE_ARGUMENT + r")"
# The text of a command's heredocs is found after its receiver is known, so
# a file with many shifts is not searched again for each of them.
_QUEUE_LINE = (
    r"(?:(?<=[(\[,])[ \t]*|" + _HEREDOC_COMMAND_PREFIX + r")(?P<heredoc_queue>" + _QUEUE_ARGUMENT
    + r"(?(heredoc_queue_command)" + _QUEUE_NEXT + r"*|" + _QUEUE_NEXT + r"+))"
    r"[ \t]*[)\]]*(?:[ \t]+(?:if|unless)\b[^#\r\n]+)?[ \t]*(?:\#[^\r\n]*)?\r?\n"
)
_QUEUE_OPENER_RE = re.compile(r"<<([-~]?)(" + _QUEUE_LABEL + ")")
_LABEL_LINE = re.compile(r"^([ \t]*)([A-Za-z_]\w*)\r?$", re.M)
_HEREDOC_REFERENCE = re.compile(r"(?:[A-Z]\w*(?:::[A-Z]\w*)*|[@$]?[a-z_]\w*)\}")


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
        tokens = _expand_percent_interpolation(tokens)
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
            addition += "|" + _QUEUE_LINE + "|" + _SIMPLE_HEREDOC
            read_token = _heredoc_token
        percent_strings = '%(' in source_code or '%Q(' in source_code
        has_documentation = may_have_documentation(source_code)
        has_heredoc_commands = _MAYBE_HEREDOC_COMMAND.search(source_code) is not None
        bracket_stack = []
        source = source_code
        position = 0
        known_locals = set()
        label_lines = None
        while source is not None:
            tokens = tokens_ignoring_documentation(
                source, addition, read_token, pattern_for_fragment(source, source is source_code),
                has_documentation, start=position)
            position = 0
            if has_heredoc_commands:
                tokens = _keep_local_shifts(tokens, source, plain_tokens, known_locals, bracket_stack)
            for token in tokens:
                if type(token) is _HeredocQueue:
                    if label_lines is None:
                        label_lines = _find_label_lines(source)
                    bodies = _queued_heredoc_bodies(token, source, label_lines)
                    header = compiled_token_pattern(
                        r'|\#[^\n]*' + plain_tokens + ('|' + _QUEUE_OPENER if bodies else ''))
                    end_of_opener = token.begin + len(token)
                    yield from tokens_in_span(header, source, token.begin,
                                              end_of_opener - bool(bodies), MyToken)
                    if bodies:
                        for start, position, quoted in bodies:
                            body = ([] if quoted else
                                    _interpolation_tokens(source, start, position, plain_tokens))
                            yield from body or (_HeredocLines('\n' * source.count('\n', start, position)),)
                        break
                    continue
                if token == "{":
                    bracket_stack.append("{")
                elif token == "}":
                    if bracket_stack:
                        opening = bracket_stack.pop()
                        if isinstance(opening, set):
                            known_locals &= opening
                        elif opening == '#{':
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
                    yield token.opener
                    yield from tokens_in_span(
                        compiled_token_pattern(r'|\#[^\n]*' + addition), token,
                        token.suffix_start, token.suffix_end, MyToken)
                    body = (_interpolation_tokens(token, token.body_start, len(token), addition)
                            if token.body_start is not None else [])
                    yield from body or (_HeredocLines('\n' * token.count('\n')),)
                else:
                    if percent_strings and token.startswith(('%(', '%Q(')) and '#{' in token:
                        token.percent_interpolation = addition
                    yield token
            else:
                source = None


def _find_label_lines(source):
    """The lines that hold one word, by word and by whether an indented
    line counts. Each place is counted from the end of the source, which
    stays the same when the lexer drops what it has read."""
    lines = {}
    size = len(source)
    for line in _LABEL_LINE.finditer(source):
        place = (line.start() - size, line.end() - size)
        lines.setdefault((line[2], True), []).append(place)
        if not line[1]:
            lines.setdefault((line[2], False), []).append(place)
    return lines


def _queued_heredoc_bodies(token, source, label_lines):
    bodies = []
    start = token.begin + len(token) - 1
    for indentation, label in _QUEUE_OPENER_RE.findall(token.openers):
        places = label_lines.get((label.strip("'\"`"), bool(indentation)), ())
        closing = bisect_left(places, (start + 1 - len(source),))
        if closing == len(places):
            return []
        end = len(source) + places[closing][1]
        bodies.append((start, end, label.startswith("'")))
        start = end
    return bodies


def _keep_local_shifts(tokens, source, addition, known_locals, bracket_stack):
    """A receiver already declared as a local uses << as an operator.
    The bracket of a `{ |job| ... }` block keeps the locals around it."""
    line_names = set()
    header = None
    previous = None
    pattern_depth = 0
    pattern_key = None
    expression_depth = 0
    statement_tokens = 0
    pin_depth = 0
    pin_scopes = []
    pattern = compiled_token_pattern(r'|\#[^\n]*' + addition)
    for candidate in tokens:
        if type(candidate) is _HeredocQueue and candidate.command in known_locals:
            parts = tokens_in_span(pattern, source, candidate.begin,
                                   candidate.begin + len(candidate), MyToken)
        else:
            parts = (candidate,)
        for token in parts:
            opens_pin = header == 'pattern' and token == '(' and previous == '^'
            if header == 'pattern' and not opens_pin and not token.startswith('#'):
                ends_key = token in (',', '}', ']', ')', 'if', 'unless', 'then', ';') or (
                    token == '\n' and not pattern_depth)
                if ends_key and pattern_key is not None:
                    known_locals.add(pattern_key)
                if ends_key or not token.isspace():
                    pattern_key = None
                if token in ('{', '[', '('):
                    pattern_depth += 1
                elif token in ('}', ']', ')') and pattern_depth:
                    pattern_depth -= 1
                elif pin_depth and token == ')':
                    header = None
                elif token in ('if', 'unless', 'then'):
                    header = None
            if opens_pin:
                # Treat the pin as an expression that can contain its own pattern.
                pin_scopes.append((pin_depth, pattern_depth))
                pin_depth = 1
                pattern_depth = 0
                header = None
            elif pin_depth == 1 and token == ')':
                pin_depth, pattern_depth = pin_scopes.pop()
                header = 'pattern'
            elif pin_depth and token == '(':
                pin_depth += 1
            elif pin_depth and token == ')':
                pin_depth -= 1
            if token in ('\n', ';'):
                if not (header == 'block' or header == 'parameters' and expression_depth
                        or header == 'pattern' and pattern_depth):
                    header = None
                line_names.clear()
                if token == ';' or (previous is not None and (
                        _ends_value(previous) or previous in ('begin', 'do', 'else', 'ensure', 'then'))):
                    statement_tokens = 0
            elif token in ('=', '+=', '-=', '*=', '/=', '%=', '<<='):
                known_locals.update(line_names)
            elif token == 'def' and previous != '.':
                known_locals.clear()
                header = token
                expression_depth = 0
            elif token == 'for':
                header = token
            elif token == 'in' and previous != '.':
                header = None if header == 'for' else 'pattern'
                pattern_depth = 0
            elif (token == '=>' and header is None and not expression_depth and
                  statement_tokens == 1 and previous.lstrip('@$').rstrip('?!').isidentifier()):
                header = 'pattern'
                pattern_depth = 0
            elif token == '|' and header != 'pattern':
                header = 'block' if previous in ('do', '{') else None
                if previous == '{':
                    bracket_stack[-1] = known_locals.copy()
            elif token.isidentifier():
                line_names.add(token)
                if header == 'def':
                    header = 'parameters'
                elif header:
                    known_locals.add(token)
            elif header and token.endswith(':') and token[:-1].isidentifier():
                if header == 'pattern':
                    pattern_key = token[:-1]
                else:
                    known_locals.add(token[:-1])
            if token in ('{', '[', '('):
                expression_depth += 1
            elif token in ('}', ']', ')') and expression_depth:
                expression_depth -= 1
            if not token.isspace() and not token.startswith('#'):
                previous = token
                if token != ';':
                    statement_tokens += 1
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

'''
Language parser for Ruby
'''

import re

from .rubylike import RubylikeReader, RubylikeStateMachine
from .js_style_regex_expression import js_style_regex_expression
from .ruby_documentation import may_have_documentation, pattern_for_fragment
from .source_documentation import tokens_ignoring_documentation


class MyToken(str):
    def __new__(cls, value, *_):
        val = value.group(0) if hasattr(value, 'group') else value
        return super(MyToken, cls).__new__(cls, val)

    def __init__(self, value):
        super(MyToken, self).__init__()
        self.begin = value.start() if hasattr(value, 'start') else 0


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


class _Nesting:
    """One block of a Ruby nesting metric, owned by its parser state."""

    keywords = frozenset(('if', 'while', 'for', 'case', '?'))

    def __init__(self, function, depth=0, parent=None):
        self.function = function
        self.depth = self.peak = self.statement_peak = depth
        self.parent = parent
        self.pending = 0

    def read(self, state, token):
        # A new statement only matters after a decision in this one.
        if self.statement_peak == self.depth and token not in self.keywords:
            return
        if getattr(token, 'is_member_name', False):
            return
        if self.statement_peak > self.depth and state.starts_statement(token):
            self.start_statement()
        if token == '?' or (token in ('if', 'while') and state.follows_value()):
            # A modifier encloses the whole preceding expression, including
            # any blocks that have already closed, as in end.compact if ready.
            self.pending += 1
            self.record(self.statement_peak + 1)

    def start_statement(self):
        self.statement_peak = self.depth
        self.pending = 0

    def condition(self, token, loop=None):
        # A decision in the header ends before the body starts.
        if token in self.keywords and not getattr(token, 'is_member_name', False):
            self.record(self.depth + self.pending + (loop in self.keywords) + 1)

    def block(self, function, opener):
        parent = self if function is self.function else None
        depth = self.depth + self.pending if parent else 0
        if opener in self.keywords:
            depth += 1
            function.max_nesting_depth = max(function.max_nesting_depth, depth)
        return _Nesting(function, depth, parent)

    def finish(self):
        if self.parent is not None:
            if self.peak > self.parent.statement_peak:
                self.parent.record(self.peak)
            return self.parent
        return self

    def end_default(self):
        root = self
        while root.parent is not None:
            root = root.parent
        root.start_statement()
        return root

    def record(self, depth):
        self.statement_peak = max(self.statement_peak, depth)
        self.peak = max(self.peak, depth)
        self.function.max_nesting_depth = max(self.function.max_nesting_depth, depth)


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
        for token in tokens:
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

    def track_nesting_depth(self):
        parser = self.parallel_states[0]
        nesting = _Nesting(self.context.current_function)
        if isinstance(parser, RubylikeStateMachine):
            parser.track_nesting_depth(nesting)
        else:
            parser.nesting = nesting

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
        bracket_stack = []
        source = source_code
        while source is not None:
            tokens = tokens_ignoring_documentation(
                source, addition, MyToken, pattern_for_fragment(source, source is source_code),
                may_have_documentation(source))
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
                yield token
            else:
                source = None

'''Full forward regex-context scan when of/await/for/async structure matters.'''

import re

from .js_style_regex_context import (
    _BASIC_WHITESPACE,
    _CONTROL_HEADERS,
    _JS_WHITESPACE,
    _EXPRESSION_KEYWORDS,
    _LINE_ENDS,
    _after_jump_statement,
    _before_comments,
    _follows_type_arguments,
    _is_js_dividend,
    _skip_ws_back,
    _yield_after_operator,
    _REGEX_DIVISOR,
    _REGEX_LITERAL_RE,
    _RUBY_EXPRESSION_KEYWORDS,
    _STRING_LINE_ENDS,
    _apply_marks,
    _word_before,
)
from .ruby_documentation import match_opaque_span, may_have_documentation
from . import ruby_regexp


_WORD = re.compile(r'[\w$]+')


_RUBY_APPEND = re.compile(r"<<[^\S\r\n]*/")


def _ruby_append_literal(source, start):
    append = _RUBY_APPEND.match(source, start)
    if append:
        literal = ruby_regexp.LITERAL.match(source, append.end() - 1)
        # A slash inside executable interpolation can end this match early,
        # leaving an interpolation unclosed.
        if literal and ('#{' not in literal[0]
                        or literal[0].count('{') == literal[0].count('}')):
            return literal
    return None


def mark_forward(source, js_family, *, jsx=False, operator_language=None):
    """Full forward context when of/await/for/async structure matters."""
    n = len(source)
    i = 0
    can_regex = True
    expect_property = False
    paren_depth = 0
    for_headers = []
    control_headers = []
    operand_close = None
    async_nesting = 0
    pending_async = False
    pending_for = False
    pending_control = False
    marks = []
    match_literal = _REGEX_LITERAL_RE.match
    match_word = _WORD.match
    comments = {} if operator_language else None
    template_starts = {} if operator_language == 'typescript' else None
    keywords = _EXPRESSION_KEYWORDS if js_family else _RUBY_EXPRESSION_KEYWORDS
    whitespace = _JS_WHITESPACE if js_family and not jsx else _BASIC_WHITESPACE
    line_ends = _LINE_ENDS
    if not js_family:
        match_literal = ruby_regexp.LITERAL.match

    def after_operand(next_can_regex=False, next_expect_property=False):
        nonlocal can_regex, expect_property, pending_async
        nonlocal pending_control, pending_for
        can_regex = next_can_regex
        expect_property = next_expect_property
        pending_async = pending_for = pending_control = False

    def skip_string(quote):
        nonlocal i
        i += 1
        while i < n:
            ch = source[i]
            if ch == '\\':
                i += 2
                continue
            if ch == quote:
                i += 1
                return
            if js_family and ch in _STRING_LINE_ENDS:
                return
            i += 1

    def scan_expression(stop_below):
        nonlocal i
        brace_depth = stop_below
        after_operand(next_can_regex=True)
        while i < n:
            ch = source[i]
            if ch == '{':
                brace_depth += 1
                i += 1
                after_operand(next_can_regex=True)
            elif ch == '}':
                brace_depth -= 1
                i += 1
                after_operand()
                if brace_depth < stop_below:
                    return
            else:
                advance()

    def scan_template():
        nonlocal i
        start = i
        i += 1
        while i < n:
            ch = source[i]
            if ch == '\\':
                i += 2
            elif ch == '`':
                if template_starts is not None:
                    template_starts[i] = start
                i += 1
                after_operand()
                return
            elif ch == '$' and i + 1 < n and source[i + 1] == '{':
                i += 2
                scan_expression(1)
            else:
                i += 1
        after_operand()

    def after_word(word):
        nonlocal pending_async, pending_for, async_nesting, pending_control
        if expect_property:
            after_operand()
        elif word == 'async' and js_family:
            after_operand()
            pending_async = True
        elif word == 'function':
            if pending_async:
                async_nesting += 1
            after_operand()
        elif word == 'for' and js_family:
            after_operand()
            pending_for = True
        elif pending_for and word == 'await':
            # `for await` keeps the header role across both keywords.
            return
        elif (word == 'of' and js_family and for_headers
              and paren_depth == for_headers[-1]):
            for_headers.pop()
            after_operand(next_can_regex=True)
        elif word == 'await' and js_family and async_nesting > 0:
            after_operand(next_can_regex=True)
        elif (word == 'yield' and operator_language == 'javascript'
              and _yield_after_operator(source, i - len(word))):
            after_operand()
        elif word in keywords:
            after_operand(next_can_regex=True)
        else:
            after_operand()
            if operator_language and word in _CONTROL_HEADERS:
                pending_control = _word_before(source, i - 1)[0] == word

    def operand_regex_span():
        divisor = _REGEX_DIVISOR.match(source, i)
        prev, _ = _before_comments(source, _skip_ws_back(source, i - 1), comments)
        if _after_jump_statement(source, i, prev, comments):
            literal = match_literal(source, i)
            return literal.span() if literal else None
        if operator_language == 'typescript' and prev >= 0 and source[prev] == '>':
            literal = match_literal(source, i)
            if literal or divisor:
                if _follows_type_arguments(source, prev, comments, template_starts):
                    return divisor.span(1) if divisor else None
                return literal.span() if literal else None
        if divisor is not None:
            word, _ = _word_before(source, prev)
            if prev == operand_close or _is_js_dividend(source, prev, word):
                return divisor.span(1)
        return None

    def advance():
        nonlocal i, can_regex, expect_property, pending_async
        nonlocal paren_depth, async_nesting, operand_close
        ch = source[i]

        if ch in whitespace or (pending_for and ch in _JS_WHITESPACE):
            i += 1
            return
        if js_family and ch == '/' and i + 1 < n and source[i + 1] == '/':
            start = i
            i += 2
            while i < n and source[i] not in line_ends:
                i += 1
            if comments is not None:
                comments[_skip_ws_back(source, i - 1)] = start
            return
        if js_family and ch == '/' and i + 1 < n and source[i + 1] == '*':
            start = i
            i += 2
            while i + 1 < n and not (source[i] == '*' and source[i + 1] == '/'):
                i += 1
            i = min(i + 2, n)
            if comments is not None:
                comments[_skip_ws_back(source, i - 1)] = start
            return
        if not js_family and ch == '#':
            i += 1
            while i < n and source[i] not in '\r\n':
                i += 1
            return
        if ch == '/' and (can_regex or not js_family):
            matched = None
            if can_regex:
                matched = match_literal(source, i)
            elif ruby_regexp.starts_statement(source, i):
                matched = ruby_regexp.statement_literal(source, i)
            elif source.startswith('//', i):
                # Division can touch the opening slash of its right operand.
                i += 1
                after_operand(next_can_regex=True)
                return
            if matched:
                marks.append(i)
                i = matched.end()
                after_operand()
                return
        if operator_language and ch == '/' and not can_regex:
            span = operand_regex_span()
            if span is not None:
                start, i = span
                marks.append(start)
                after_operand()
                return
        if ch in '"\'':
            skip_string(ch)
            after_operand()
            return
        if ch == '`' and js_family:
            scan_template()
            pending_async = False
            return
        if ch == '=' and source.startswith('=>', i):
            i += 2
            after_operand(next_can_regex=True)
            return
        if ch == '?' and source.startswith('?.', i):
            i += 2
            after_operand(next_expect_property=True)
            return
        if ch in '+-' and i + 1 < n and source[i + 1] == ch:
            i += 2
            after_operand()
            return
        if ch.isalpha() or ch in '_$':
            word = match_word(source, i)
            i = word.end()
            after_word(word[0])
            return
        if ch.isdigit():
            i += 1
            while i < n and (source[i].isalnum() or source[i] in '._'):
                i += 1
            after_operand()
            return
        if ch == '(':
            if operator_language:
                control_headers.append(pending_for or pending_control)
            if pending_for:
                for_headers.append(paren_depth + 1)
            if pending_async:
                async_nesting += 1
                pending_async = False
            paren_depth += 1
            i += 1
            after_operand(next_can_regex=True)
            return
        if ch == ')':
            control = control_headers.pop() if control_headers else False
            if operator_language and not control:
                operand_close = i
            paren_depth = max(0, paren_depth - 1)
            while for_headers and for_headers[-1] > paren_depth:
                for_headers.pop()
            i += 1
            after_operand(next_can_regex=control)
            return
        if ch == '.' or operator_language and ch == '#':
            i += 1
            after_operand(next_expect_property=True)
            return
        if ch == '@' and not js_family:
            # A Ruby `@when` or `@@if` is a variable, so the word is a name.
            while i < n and source[i] == '@':
                i += 1
            after_operand(next_expect_property=True)
            return
        if ch == '!' and js_family and not can_regex and _after_assertion_operand(source, i):
            i += 1
            after_operand()
            return
        if ch in '=,({[?:!&|;':
            i += 1
            after_operand(next_can_regex=True)
            return
        if ch == '}':
            if async_nesting and paren_depth == 0:
                async_nesting = max(0, async_nesting - 1)
            i += 1
            after_operand()
            return
        if ch in '];':
            i += 1
            after_operand(next_can_regex=(ch == ';'))
            return
        if (ch in '+-*%~^@' or operator_language and ch == '<'
                or operator_language == 'javascript' and ch == '>'):
            i += 1
            after_operand(next_can_regex=True)
            return
        i += 1
        if js_family:
            blank = ch in _JS_NON_ASCII_SPACES
        else:
            blank = ch == '\\' and source.startswith(('\n', '\r\n'), i)
        if not blank:
            after_operand()

    ruby_append = not js_family and _RUBY_APPEND.search(source) is not None
    ruby_heredocs = not js_family and '<<' in source
    ruby_documentation = not js_family and (ruby_append or may_have_documentation(source))
    if ruby_heredocs or ruby_documentation:
        from .ruby import HEREDOC_OPENER, Heredocs, _PERCENT_LITERAL
        percent_literal = re.compile(_PERCENT_LITERAL, re.S)
        match_opener = re.compile(HEREDOC_OPENER).match
        heredocs = Heredocs(source)
        # The text of the heredocs on this line starts at `text_start`.
        text_start, text_end = n, 0
        special = '<' + '=%_' * ruby_documentation + ':' * ruby_append
        while i < n:
            if i >= text_start:
                i, text_start, text_end = text_end, n, 0
                continue
            char = source[i]
            if char in whitespace:
                i += 1
                continue
            if char not in special:
                advance()
                continue
            if char == '<':
                if opener := match_opener(source, i):
                    line_end = source.find('\n', i)
                    closing = heredocs.end_of_text(opener[0], source[max(0, i - 100):i], source, text_end or line_end)
                    if closing is not None:
                        after_operand()
                        # The rest of the opener's line is code.
                        i, text_start, text_end = opener.end(), line_end, closing
                        continue
                if ruby_append and not expect_property and (matched := _ruby_append_literal(source, i)):
                    marks.append(matched.start())
                    i = matched.end()
                    after_operand()
                    continue
            elif char in '=%_':
                span = match_opaque_span(source, i, percent_literal)
                if span:
                    if char == '%':
                        after_operand()
                    i = span.end()
                    continue
            elif char == ':' and source.startswith('::', i):
                # Like obj.<<, obj::<< calls a method before a division.
                i += 2
                after_operand(next_expect_property=True)
                continue
            advance()
    else:
        while i < n:
            advance()
    return _apply_marks(source, marks)


_JS_NON_ASCII_SPACES = frozenset(
    '\u00a0\u1680\u2000\u2001\u2002\u2003\u2004\u2005'
    '\u2006\u2007\u2008\u2009\u200a\u202f\u205f\u3000\ufeff')
_ASSERTION_SPACES = _JS_NON_ASCII_SPACES | frozenset(' \t\v\f')


def _after_assertion_operand(source, pos):
    """A same-line identifier, index or assertion can take a postfix '!'."""
    operand = pos - 1
    while operand >= 0 and source[operand] in _ASSERTION_SPACES:
        operand -= 1
    if operand < 0:
        return False
    character = source[operand]
    if character in ']!':
        return True
    if not (character.isalnum() or character in '_$'):
        return False
    # A module can use prefix '!' after 'export default' or top-level 'await'.
    word, before = _word_before(source, operand)
    return word not in ('await', 'default') or (before >= 0 and source[before] == '.')

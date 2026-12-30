'''Decide which slashes open a JS/Ruby regex literal versus division.'''

import re

# A dot touches the digits of a decimal integer. A dot after a fraction,
# an exponent or an identifier names a member instead.
_DECIMAL_DOT = re.compile(r'(?:0|[1-9](?:_?[0-9])*)\.')

# One literal grammar shared with balanced template scanning; context decides
# whether a slash opens that literal or remains division.
REGEX_LITERAL = (r"/(?![/*])(?:\\[^\r\n]|\[(?:\\[^\r\n]|[^\\\]\r\n])*\]"
                 r"|[^/\\[\r\n])+/[a-z]*")
# Pre-token marker so REGEX_TOKEN needs no keyword lookbehind (tokens_in_span).
REGEX_START_MARKER = "\ue000"
# Trunk punctuation lookbehind plus marker form for pre-scanned opens.
_EXPRESSION_PUNCTUATION = '=,({[?:!&|;'
_PUNCT_OPEN = rf"(?:\A|(?<=[{_EXPRESSION_PUNCTUATION}]))"
REGEX_TOKEN = (
    _PUNCT_OPEN + r"\s*" + REGEX_LITERAL
    + r"|" + r"\s*" + REGEX_START_MARKER + REGEX_LITERAL[1:]
)
# When nothing was marked, keep the trunk pattern bytes exactly.
REGEX_TOKEN_PUNCT = _PUNCT_OPEN + r"\s*" + REGEX_LITERAL
# JSX text is not code: a slash in it (`9% / 11%</p>`) must not open a
# literal that ends in the next closing tag. In JSX/TSX a literal may not end
# with an unescaped `<` whose slash starts closing-tag syntax (`</p>`, `</>`);
# `/</g` stays a literal.
_JSX_LITERAL = REGEX_LITERAL.replace(
    "+/[a-z]*",
    r"+(?:(?<!(?<!\\)<)|(?!/(?:[A-Za-z][\w.:-]*\s*)?>))/[a-z]*")
REGEX_TOKEN_JSX = (
    _PUNCT_OPEN + r"\s*" + _JSX_LITERAL
    + r"|" + r"\s*" + REGEX_START_MARKER + _JSX_LITERAL[1:]
)
REGEX_TOKEN_PUNCT_JSX = _PUNCT_OPEN + r"\s*" + _JSX_LITERAL
_REGEX_LITERAL_RE = re.compile(REGEX_LITERAL)
# Match an operator before an operand. Compound assignments and arrows can
# precede yield, as can a single question mark in a conditional expression.
_OPERAND_OPERATOR = re.compile(r'(?:[=!]=|(?<!<)<=|(?<!>)>=|(?<!=)>|\?\?|[<+*/%~!&|^-])\Z')


_EXPRESSION_KEYWORDS = frozenset({
    'return', 'typeof', 'instanceof', 'in', 'new', 'delete', 'void',
    'throw', 'case', 'do', 'else', 'yield',
})
# Ruby starts an expression after these words too: `if /^end$/ =~ s`.
_RUBY_EXPRESSION_KEYWORDS = _EXPRESSION_KEYWORDS | frozenset({
    'if', 'unless', 'elsif', 'when', 'while', 'until', 'and', 'or', 'not',
    'then', 'next', 'break',
})
_NEEDS_FORWARD = re.compile(r'\b(?:for|async)\b')

# Cheap gate from the same keyword set; longer names first so ``in`` loses to
# ``instanceof``. Skip the shared scan when no keyword/=> can open a literal.
_MAYBE_KEYWORD_OPEN = re.compile(
    r'(?<![$\w])(?:'
    + '|'.join(sorted(_EXPRESSION_KEYWORDS, key=len, reverse=True))
    + r')\b|=>')
_LINE_TERMINATORS = '\r\n\u2028\u2029'
_LINE_ENDS = frozenset(_LINE_TERMINATORS)
_LINE_BREAK = re.compile(rf'[{_LINE_TERMINATORS}]')
_CONTROL_HEADERS = frozenset(('if', 'while', 'for', 'with'))
_JUMP_KEYWORDS = frozenset(('break', 'continue'))
_UNICODE_ESCAPE = re.compile(r'\\u(?:[\da-fA-F]{4}|\{[\da-fA-F]+\})')
# Keep a divisor's trivia in the lexical span where it belongs.
# Read block comments in runs that cannot cross the first closing */.
_OPERATOR_TRIVIA = rf'(?:[\s\ufeff]|/\*[^*]*\*+(?:[^/*][^*]*\*+)*/|//[^{_LINE_TERMINATORS}]*[{_LINE_TERMINATORS}])'
_DIVISOR_LEAD = '/' + _OPERATOR_TRIVIA + '+'
_REGEX_DIVISOR = re.compile(_DIVISOR_LEAD + '(' + REGEX_LITERAL + ')')
# A leading character set lets the regex engine skip other positions.
# A slash used as the leading operator must be followed by trivia.
_OPERATOR_SLASH = re.compile(r'[+<>/](?:' + _OPERATOR_TRIVIA + r'+|(?<!/))/(?![/*])')
_JS_SPACES = (' \t\v\f\u00a0\u1680\u2000\u2001\u2002\u2003\u2004\u2005'
              '\u2006\u2007\u2008\u2009\u200a\u202f\u205f\u3000\ufeff')
_JS_WHITESPACE = _LINE_ENDS | frozenset(_JS_SPACES)
_BASIC_WHITESPACE = _LINE_ENDS | frozenset(' \t\v\f')
# A slash after a block comment, or at the start of a line after a line comment.
_MAYBE_COMMENT_OPEN = re.compile(
    rf'\*/[{_JS_SPACES}{_LINE_TERMINATORS}]*/|[{_LINE_TERMINATORS}][{_JS_SPACES}]*/(?![/*])')
# A string can hold U+2028 and U+2029, so only these end one that does not close.
_STRING_LINE_ENDS = frozenset('\r\n')
_WORD_CONT = frozenset(
    'abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_$')
_HEX = frozenset('0123456789abcdefABCDEF')
# Pure-function memo for reused source objects (warmed analyzer batches).
_MARK_CACHE = {}


def mark_regex_literal_starts(source, language='js'):
    """Mark regex-open slashes that punctuation lookbehind cannot see.

    Shared decision: a slash opens a literal where an expression can begin;
    a completed operand/member stays division. ``of`` / ``await`` use a
    forward pass when ``for`` / ``async`` appear.
    """
    key = (language, id(source))
    cached = _MARK_CACHE.get(key)
    if cached is not None and cached[0] is source:
        return cached[1]
    result = _mark_regex_literal_starts(source, language)
    _MARK_CACHE[key] = (source, result)
    return result


def _mark_regex_literal_starts(source, language):
    if '/' not in source:
        return source
    # Lazy imports keep scan modules free to import shared helpers here.
    if language == 'ruby':
        from .js_style_regex_forward_scan import mark_forward
        return mark_forward(source, js_family=False)
    jsx = language == 'jsx'
    operator_language = None
    if not jsx and _OPERATOR_SLASH.search(source):
        operator_language = 'javascript' if language == 'javascript' else 'typescript'
    if _NEEDS_FORWARD.search(source):
        from .js_style_regex_forward_scan import mark_forward
        return mark_forward(source, js_family=True, jsx=jsx, operator_language=operator_language)
    if (not operator_language and _MAYBE_KEYWORD_OPEN.search(source) is None
            and (jsx or _MAYBE_COMMENT_OPEN.search(source) is None)):
        return source
    from .js_style_regex_keyword_scan import mark_keyword_slashes
    return mark_keyword_slashes(source, jsx=jsx, operator_language=operator_language)


def _apply_marks(source, marks):
    if not marks:
        return source
    parts = []
    prev = 0
    marker = REGEX_START_MARKER
    for pos in marks:
        parts.append(source[prev:pos])
        parts.append(marker)
        prev = pos + 1
    parts.append(source[prev:])
    return ''.join(parts)


def _is_js_dividend(source, prev, word):
    if prev < 0 or word in ('await', 'default', 'extends'):
        return False
    operand = source[prev]
    return operand.isalnum() or operand in '_$]"`\''


def _after_jump_statement(source, slash, end, comments):
    if end < 0 or _LINE_BREAK.search(source, end + 1, slash) is None:
        return False
    word, before = _word_before(source, end)
    if word not in _JUMP_KEYWORDS:
        # A jump may take one label before the line break.
        if before == end and source[end].isascii() and source[end] != '}':
            return False
        while before >= 0 and source[before] not in _JS_WHITESPACE and source[before] != '/':
            before -= 1
        keyword_end, _ = _before_comments(source, _skip_ws_back(source, before), comments)
        if keyword_end == before or _LINE_BREAK.search(source, keyword_end + 1, before + 1):
            return False
        word, prefix_end = _word_before(source, keyword_end)
        if word not in _JUMP_KEYWORDS:
            return False
        label = _UNICODE_ESCAPE.sub('a', source[before + 1:end + 1])
        if any(character.isascii() and character not in _WORD_CONT for character in label):
            return False
        before = prefix_end
    receiver, _ = _before_comments(source, _skip_ws_back(source, before), comments)
    return receiver < 0 or source[receiver] not in '.#'


def _follows_type_arguments(source, close, comments, template_starts):
    matched, used_advanced_syntax = _read_type_arguments(source, close, comments, template_starts)
    if matched or not used_advanced_syntax:
        return matched
    # Keep divisions the original scan already recognized without the new syntax.
    matched, _ = _read_type_arguments(source, close, comments, None)
    return matched


def _read_type_arguments(source, close, comments, template_starts):
    """Recognize a possible TypeScript angle group before a slash."""
    angles = 1
    group_depth = 0
    conditional_types = 0
    type_parameter_depths = set()
    requires_assertion = False
    pos = close - 1
    while pos >= 0:
        pos, _ = _before_comments(source, _skip_ws_back(source, pos), comments)
        if pos < 0:
            break
        ch = source[pos]
        if ch == '`':
            quote_start = _quoted_start(source, pos)
            pos = quote_start if template_starts is None else template_starts.get(pos, quote_start)
            requires_assertion |= pos != quote_start
        elif ch in '"\'':
            pos = _quoted_start(source, pos)
        elif ch in ')]}':
            group_depth += 1
        elif ch in '([{':
            if group_depth == 0:
                break
            group_depth -= 1
        elif group_depth == 0:
            if ch == '>' and pos > 0 and source[pos - 1] == '=':
                pos -= 1  # A function type's arrow.
                if template_starts is not None:
                    type_parameter_depths.add(angles + 1)
            elif ch == '>':
                angles += 1
            elif ch == '<':
                type_parameter_depths.discard(angles)
                angles -= 1
                if angles == 0:
                    matched = conditional_types == 0 and (
                        not requires_assertion or _starts_asserted_type(source, pos, comments))
                    return matched, requires_assertion
            elif ch == '=' and angles in type_parameter_depths:
                # Generic function types can give their type parameters defaults.
                requires_assertion = True
            elif ch in ';=+*/%!^~':
                break
            elif ch in '&|?.' and source.endswith(('&&', '||', '??', '?.'), 0, pos + 1):
                break
            elif ch == '?':
                conditional_types += 1
            elif conditional_types and ch == 's' and source.endswith('extends', 0, pos + 1):
                word, before = _word_before(source, pos)
                if word == 'extends':
                    conditional_types -= 1
                    pos = before + 1
        pos -= 1
    return False, requires_assertion


def _starts_asserted_type(source, opener, comments):
    """Require an assertion before accepting ambiguous syntax in type arguments."""
    from .typescript_type_annotation import TypeScriptTypeAnnotationStates

    end, _ = _before_comments(source, _skip_ws_back(source, opener - 1), comments)
    if _LINE_BREAK.search(source, end + 1, opener):
        return False
    while True:
        name, before = _word_before(source, end)
        if not name:
            return False
        end, _ = _before_comments(source, _skip_ws_back(source, before), comments)
        if end < 0 or source[end] != '.':
            break
        end, _ = _before_comments(source, _skip_ws_back(source, end - 1), comments)
    operator, before = _word_before(source, end)
    receiver, _ = _before_comments(source, _skip_ws_back(source, before), comments)
    return (operator in ('as', 'satisfies')
            and name not in TypeScriptTypeAnnotationStates.NON_GENERIC_TYPES
            and (receiver < 0 or source[receiver] not in '.#'))


def _quoted_start(source, end):
    quote = source[end]
    pos = end
    while True:
        pos = source.rfind(quote, 0, pos)
        if pos < 0:
            return pos
        before = pos - 1
        while before >= 0 and source[before] == '\\':
            before -= 1
        if (pos - before) % 2:
            return pos


def _before_comments(source, i, comments):
    line_comment = False
    while i in comments:
        start = comments[i]
        line_comment = line_comment or source[start + 1] == '/'
        i = _skip_ws_back(source, start - 1)
    return i, line_comment


def _yield_after_operator(source, start):
    prev = _skip_ws_and_comments_back(source, start - 1)
    if prev < 0 or _OPERAND_OPERATOR.search(source, max(0, prev - 1), prev + 1) is None:
        return False
    # A second yield can be the expression delegated by yield*.
    if source[prev] == '*':
        word, _ = _word_before(source, _skip_ws_and_comments_back(source, prev - 1))
        if word == 'yield':
            return False
    return True


def _skip_ws_back(source, i):
    while i >= 0 and source[i] in _JS_WHITESPACE:
        i -= 1
    return i


def _word_before(source, i, *, unicode_names=True):
    if i < 0 or source[i] not in _WORD_CONT:
        return None, i
    end = i + 1
    while i >= 0 and source[i] in _WORD_CONT:
        i -= 1
    if unicode_names and i >= 0:
        prefix = source[i]
        # A keyword spelling must not be the suffix of a Unicode name.
        if not prefix.isascii() and not prefix.isspace() and prefix != '\ufeff':
            return None, i
        if prefix == '}':
            opening = i - 1
            while opening >= 2 and source[opening] in _HEX:
                opening -= 1
            if opening >= 2 and source.startswith(r'\u{', opening - 2):
                return None, i
    return source[i + 1:end], i


def _skip_ws_and_comments_back(source, i):
    while i >= 0:
        ch = source[i]
        if ch in _BASIC_WHITESPACE:
            i -= 1
        elif ch == '/' and i >= 1 and source[i - 1] == '*':
            i -= 2
            while i >= 1:
                if source[i - 1] == '/' and source[i] == '*':
                    i -= 2
                    break
                i -= 1
        else:
            break
    return i


def _is_property_before(source, i):
    j = _skip_ws_and_comments_back(source, i)
    if j < 0 or source[j] != '.':
        return False
    start = j
    while start and source[start - 1] in '0123456789_':
        start -= 1
    if _DECIMAL_DOT.fullmatch(source, start, j + 1) is None:
        return True
    if not _separate_decimal(source, start):
        return True
    return _follows_exponent_sign(source, start)


def _separate_decimal(source, start):
    if not start:
        return True
    before = source[start - 1]
    if before.isalnum() or before in '_$.':
        return False
    if not before.isascii():
        return before.isspace() or before == '\ufeff'
    if before == '}':
        # An escape at the end of an identifier can precede these digits.
        escape = start - 2
        while escape >= 0 and source[escape] in '0123456789abcdefABCDEF':
            escape -= 1
        if escape < start - 2 and escape >= 2 and source.startswith(r'\u{', escape - 2):
            return False
    return True


def _follows_exponent_sign(source, start):
    if start < 3 or source[start - 1] not in '+-' or source[start - 2] not in 'eE':
        return False
    mantissa = start - 2
    while mantissa and source[mantissa - 1] in '0123456789_.':
        mantissa -= 1
    return mantissa < start - 2 and _separate_decimal(source, mantissa)

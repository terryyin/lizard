'''
Language parser for PHP
'''

from functools import wraps
from itertools import islice
from operator import indexOf
import re
from itertools import compress

from .code_reader import CodeReader, MemberName, _STRUCTURE_KEYWORDS
from .clike import CCppCommentsMixin
from .php_states import MEMBER_ACCESS, PHPLanguageStates
from .token_pattern import compiled_token_pattern

# PHP names include non-ASCII characters. A number can touch the next operator.
_LABEL_START = r'a-zA-Z_\x80-\U0010ffff'
_LABEL_CHAR = _LABEL_START + '0-9'
_WORD_BOUNDARY = rf"(?![{_LABEL_CHAR}]|\\[{_LABEL_START}])"
_DECIMAL_DIGITS = r"[0-9](?:_?[0-9])*"
_NUMBER = (
    r"0[xX][0-9a-fA-F](?:_?[0-9a-fA-F])*|0[bB][01](?:_?[01])*|0[oO][0-7](?:_?[0-7])*"
    rf"|(?:{_DECIMAL_DIGITS}(?:\.(?:{_DECIMAL_DIGITS})?)?|\.{_DECIMAL_DIGITS})(?:[eE][+-]?{_DECIMAL_DIGITS})?"
)
# Match whitespace and delimiters before trying the numeric and word rules.
_WORD_TOKEN = (r"|\n|[^\S\n]+|[(){};,]"
               rf"|(?=[aAoO0-9.])(?<![{_LABEL_CHAR}])(?P<left_number>{_NUMBER})?"
               rf"(?P<operator_word>(?ai:and|or)){_WORD_BOUNDARY}")
_EXPLICIT_TAG = re.compile(r"<\?(?:=|(?i:php)(?=[ \t\r\n]|\Z))")


class _WordOperator(str):
    """A short-circuit word with a symbolic spelling for metrics."""

    is_word_operator = True


_WORD_OPERATORS = {'and': _WordOperator('&&'), 'or': _WordOperator('||')}
_NAME_PREFIX = MEMBER_ACCESS | {'\\'}


class _WordCandidate(str):
    """A word whose source boundaries allow it to be an operator."""


def _normalize_word_operators(preprocess):
    # Resolve words as the analyzer consumes the tokens. Converting earlier
    # would mark the operator in `$rule->function or $fallback` as a name.
    @wraps(preprocess)
    def normalized(reader, tokens):
        tokens = preprocess(reader, tokens)
        # Search the types once and pass through runs of ordinary tokens.
        types = map(type, tokens)
        remaining = iter(tokens)
        start = 0
        while True:
            try:
                offset = indexOf(types, _WordCandidate)
            except ValueError:
                break
            yield from islice(remaining, offset)
            token = next(remaining, None)
            index = start + offset
            yield token if _is_operator_name(tokens, index) else _WORD_OPERATORS[token.lower()]
            start = index + 1
        yield from remaining
    return normalized


def _is_operator_name(tokens, index):
    before = _nearby_code(tokens, range(index - 1, -1, -1))
    previous = next(before, '')
    if previous in _NAME_PREFIX:
        return True
    if previous == '&':
        previous = next(before, '')
    if previous.lower() == 'function' and next(before, '') not in _NAME_PREFIX:
        return True
    # A constant, named argument or enum case can use a keyword.
    after = _nearby_code(tokens, range(index + 1, len(tokens)))
    return next(after, '') in ('=', ':', ';')


def _nearby_code(tokens, positions):
    for index in positions:
        token = tokens[index]
        if token != '\n' and not token.startswith(('//', '/*', '#')):
            yield token


def _literal_boundary(token, pending):
    # The shared tokenizer can split a shell command or an interpolated
    # string at an inner quote. Keep its tokens, but ignore words inside.
    if token == '`' and pending != '}':
        return None if pending else '`'
    if token.startswith('"') and pending != '`':
        closing = token.rfind('}')
        if token.rfind('{$') > closing:
            return '}'
        if closing >= 0:
            return None
    return pending


_BEFORE_MEMBER_NAME = MEMBER_ACCESS | {'function'}
_DECLARATION_KEYWORDS = {'class', 'trait', 'use', 'function'}
_COMMENT_STARTS = ('//', '/*', '#')


def _adjacent_php_code(tokens, index, step):
    end = -1 if step < 0 else len(tokens)
    index += step
    while index != end:
        token = tokens[index]
        if token != '\n' and not token.startswith(_COMMENT_STARTS):
            return token
        index += step
    return None


class _AttributeStart(str):
    starts_attribute = True


class PHPReader(CodeReader, CCppCommentsMixin):
    # pylint: disable=R0903

    ext = ['php']
    semicolon_terminated_branches = True
    language_names = ['php']
    has_do_while = True
    nested_structure_keywords = frozenset((
        'if', 'else', 'for', 'foreach', 'while', 'do', 'try', 'catch', 'switch', 'finally'))

    # Separated condition categories
    _control_flow_keywords = {'if', 'elseif', 'for', 'foreach', 'while', 'catch', 'match'}
    _logical_operators = {'&&', '||'}
    _case_keywords = {'case'}
    _ternary_operators = {'?'}
    # Operators that contain '?' but are not the ternary operator
    _non_ternary_question_operators = r"|(?:\?\?=)|(?:\?\?)|(?:\?->)|(?:\?:)"

    else_if_prefixes = ('}', ';', ':')

    @staticmethod
    def is_else_if(word):
        return word.lower() == 'elseif'

    @staticmethod
    def generate_tokens(source_code, addition='', token_class=None):
        special_tokens = token_class is not None or '#[' in source_code
        if addition == '' and token_class is None:
            # Match delimiters and whitespace before trying PHP-specific rules.
            addition = r"|[()\[\]{},;\n]|[^\S\n]+"
        addition += r"|(?:\$\w+)"
        addition += (
            r"|<<<[ \t]*(?P<heredoc_quote>['\"]?)(?P<heredoc_label>\w+)"
            r"(?P=heredoc_quote)[ \t]*\r?\n.*?"
            r"^[ \t]*(?P=heredoc_label)(?!\w)")
        addition += PHPReader._non_ternary_question_operators
        # PHP comparisons must not use the shared generic angle-bracket rule.
        addition += r"|<<=|<=|<"
        addition += r"|(?P<attribute_start>\#)(?=\[)"
        # A closing tag ends a line comment, but not a string or block comment.
        addition += r"|(?://|\#)[^\n]*?(?=\?>|\n|\Z)|\?>"
        current_pos = 0
        opening_tag = re.compile(r"\<\?(?:php)?")
        while match := opening_tag.search(source_code, current_pos):
            if source_code[current_pos:match.start()]:
                yield '"' + source_code[current_pos:match.start()] + '"'
            # A bare opening tag can be an XML processing instruction.
            words = token_class is None and _EXPLICIT_TAG.match(source_code, match.start())
            pattern = compiled_token_pattern(addition + _WORD_TOKEN if words else addition)
            literal_end = None
            for token_match in pattern.finditer(source_code, match.end()):
                token = token_match[0]
                if words and token != '?>':
                    if token and token[0] in ('"', '`'):
                        literal_end = _literal_boundary(token, literal_end)
                    if token_match.lastgroup is None:
                        yield token
                        continue
                    if token_match.lastgroup == 'operator_word' and not literal_end:
                        if token_match['left_number']:
                            yield token_match['left_number']
                        yield _WordCandidate(token_match['operator_word'])
                        continue
                if token == '?>':
                    current_pos = token_match.end()
                    break
                if special_tokens:
                    if token_class:
                        yield token_class(token_match)
                        continue
                    if token_match.lastgroup == 'attribute_start':
                        yield _AttributeStart(token_match[0])
                        continue
                yield token_match[0]
            else:
                return
        if source_code[current_pos:]:
            yield '"' + source_code[current_pos:] + '"'

    def __init__(self, context):
        super(PHPReader, self).__init__(context)
        self.parallel_states = [PHPLanguageStates(context)]

    @_normalize_word_operators
    def preprocess(self, tokens):
        tokens = [token for token in tokens if not token.isspace() or token == '\n']
        keywords = _STRUCTURE_KEYWORDS | _DECLARATION_KEYWORDS | self.control_flow_keywords | self.case_keywords
        for index in compress(range(len(tokens)), map(keywords.__contains__, tokens)):
            prefix = _adjacent_php_code(tokens, index, -1)
            if prefix in _BEFORE_MEMBER_NAME or (
                    prefix in ('(', ',') and _adjacent_php_code(tokens, index, 1) == ':'):
                tokens[index] = MemberName(tokens[index])
        return tokens

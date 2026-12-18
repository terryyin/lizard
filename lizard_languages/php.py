'''
Language parser for PHP
'''

import re
from itertools import compress, product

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
_WORD_TOKEN = (rf"|(?=[aAoO0-9.])(?<![{_LABEL_CHAR}])(?P<left_number>{_NUMBER})?"
               rf"(?P<operator_word>(?ai:and|or)){_WORD_BOUNDARY}")
# A name after <? can start an XML instruction. A call or variable
# after the name indicates compact PHP such as <?if ($ready and $visible).
_PHP_TAG = re.compile(r"<\?(?:(?i:php)\b|(?![\w:.-])|[\w:.-]+\s*[$(])")
_BEFORE_MEMBER_NAME = MEMBER_ACCESS | {'function'}
_DECLARATION_KEYWORDS = {'class', 'trait', 'use', 'function'}
_COMMENT_STARTS = ('//', '/*', '#')


class _WordOperator(str):
    """A short-circuit word with a symbolic spelling for metrics."""

    is_word_operator = True


# Keep the original spelling of names in the case-sensitive keyword pass.
_WORD_OPERATORS = {
    ''.join(spelling): _WordOperator(symbol)
    for word, symbol in (('and', '&&'), ('or', '||'))
    for spelling in product(*zip(word, word.upper()))
}
_NAME_PREFIX = MEMBER_ACCESS | {'\\'}


class _WordCandidate(str):
    """A word whose source boundaries allow it to be an operator."""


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


def _adjacent_php_code(tokens, index, step, skip=0):
    end = -1 if step < 0 else len(tokens)
    index += step
    while index != end:
        token = tokens[index]
        if token != '\n' and not token.startswith(_COMMENT_STARTS):
            if not skip:
                return token
            skip -= 1
        index += step
    return ''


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
        default = not addition and token_class is None
        pattern = PHPReader._token_pattern(addition, default)
        current_pos = 0
        opening_tag = re.compile(r"\<\?(?:php)?")
        while match := opening_tag.search(source_code, current_pos):
            if source_code[current_pos:match.start()]:
                yield '"' + source_code[current_pos:match.start()] + '"'
            words = default and _PHP_TAG.match(source_code, match.start())
            literal_end = None
            for token_match in pattern.finditer(source_code, match.end()):
                if default and token_match.lastindex is None:
                    yield token_match[0]
                    continue
                token = token_match[0]
                if token == '?>':
                    current_pos = token_match.end()
                    break
                if token_class:
                    yield token_class(token_match)
                elif token_match.lastgroup == 'attribute_start':
                    yield _AttributeStart(token)
                elif words and token_match.lastgroup == 'operator_word' and not literal_end:
                    if token_match['left_number']:
                        yield token_match['left_number']
                    yield _WordCandidate(token_match['operator_word'])
                else:
                    literal_end = _literal_boundary(token, literal_end) if words else None
                    yield token
            else:
                return
        if source_code[current_pos:]:
            yield '"' + source_code[current_pos:] + '"'

    @staticmethod
    def _token_pattern(addition, default):
        if default:
            # Match delimiters and whitespace before trying PHP-specific rules.
            addition = r"|[()\[\]{},;\n]|[^\S\n]+"
        addition += r"|(?:\$\w+)"
        if default:
            # Match ordinary names before the remaining PHP rules. Only
            # named groups need special handling in the default token stream.
            addition += _WORD_TOKEN + r"|[a-zA-Z_]\w*"
            addition += r'|(?P<special>\?>|`|"(?:\\.|[^"\\])*"|")'
        else:
            addition += r"|\?>"
        addition += (
            r"|<<<[ \t]*(?P<heredoc_quote>['\"]?)(?P<heredoc_label>\w+)"
            r"(?P=heredoc_quote)[ \t]*\r?\n.*?"
            r"^[ \t]*(?P=heredoc_label)(?!\w)")
        addition += PHPReader._non_ternary_question_operators
        # PHP comparisons must not use the shared generic angle-bracket rule.
        addition += r"|<<=|<=|<"
        addition += r"|(?P<attribute_start>\#)(?=\[)"
        # A closing tag ends a line comment, but not a string or block comment.
        addition += r"|(?://|\#)[^\n]*?(?=\?>|\n|\Z)"
        return compiled_token_pattern(addition)

    def __init__(self, context):
        super(PHPReader, self).__init__(context)
        self.parallel_states = [PHPLanguageStates(context)]

    def preprocess(self, tokens):
        tokens = [token for token in tokens if not token.isspace() or token == '\n']
        keywords = _STRUCTURE_KEYWORDS | _DECLARATION_KEYWORDS | self.control_flow_keywords | self.case_keywords
        keywords |= _WORD_OPERATORS.keys()
        for index in compress(range(len(tokens)), map(keywords.__contains__, tokens)):
            token = tokens[index]
            prefix = _adjacent_php_code(tokens, index, -1)
            if isinstance(token, _WordCandidate):
                if prefix in _NAME_PREFIX or prefix == '&':
                    continue
                if prefix.lower() == 'function' and _adjacent_php_code(tokens, index, -1, skip=1) not in _NAME_PREFIX:
                    continue
                if _adjacent_php_code(tokens, index, 1) not in ('=', ':', ';'):
                    tokens[index] = _WORD_OPERATORS[token]
            elif prefix in _BEFORE_MEMBER_NAME or (
                    prefix in ('(', ',') and _adjacent_php_code(tokens, index, 1) == ':'):
                tokens[index] = MemberName(token)
        return tokens

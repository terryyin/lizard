'''
Language parser for PHP
'''

import re
from itertools import compress, product

from .code_reader import CodeReader, MemberName, _STRUCTURE_KEYWORDS
from .clike import CCppCommentsMixin
from .php_states import MEMBER_ACCESS, PHPLanguageStates
from .token_pattern import compiled_token_pattern

_BEFORE_MEMBER_NAME = MEMBER_ACCESS | {'function'}
_DECLARATION_KEYWORDS = {'class', 'trait', 'use', 'function'}
_COMMENT_STARTS = ('//', '/*', '#')
_BEFORE_WORD_NAME = _BEFORE_MEMBER_NAME | {'&'}
_AFTER_WORD_NAME = {'=', ':', ';'}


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


class _WordOperator(str):
    is_word_operator = True


_WORD_OPERATORS = {
    ''.join(spelling): _WordOperator(operator)
    for word, operator in (('and', '&&'), ('or', '||'))
    for spelling in product(*zip(word, word.upper()))}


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
            # Match common tokens first. Leave numeric literals to the shared rules.
            addition = r"|[()\[\]{},;\n]|[^\S\n]+|[a-zA-Z_]\w*"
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
        pattern = compiled_token_pattern(addition)
        current_pos = 0
        opening_tag = re.compile(r"\<\?(?:php)?")
        while match := opening_tag.search(source_code, current_pos):
            if source_code[current_pos:match.start()]:
                yield '"' + source_code[current_pos:match.start()] + '"'
            for token_match in pattern.finditer(source_code, match.end()):
                token = token_match[0]
                if token == '?>':
                    current_pos = token_match.end()
                    break
                if special_tokens:
                    if token_class:
                        yield token_class(token_match)
                        continue
                    if token_match.lastgroup == 'attribute_start':
                        yield _AttributeStart(token)
                        continue
                yield token
            else:
                return
        if source_code[current_pos:]:
            yield '"' + source_code[current_pos:] + '"'

    def __init__(self, context):
        super(PHPReader, self).__init__(context)
        self.parallel_states = [PHPLanguageStates(context)]

    def preprocess(self, tokens):
        source = list(tokens)
        tokens = [token for token in source if not token.isspace() or token == '\n']
        keywords = (_STRUCTURE_KEYWORDS | _DECLARATION_KEYWORDS | _WORD_OPERATORS.keys()
                    | self.control_flow_keywords | self.case_keywords)
        word_positions = (
            position for position, token in enumerate(source) if token in _WORD_OPERATORS)
        for index in compress(range(len(tokens)), map(keywords.__contains__, tokens)):
            token = tokens[index]
            prefix = _adjacent_php_code(tokens, index, -1)
            if token in _WORD_OPERATORS:
                position = next(word_positions)
                if not ('\\' in source[max(position - 1, 0):position + 2]
                        or prefix in _BEFORE_WORD_NAME and not isinstance(prefix, MemberName)
                        or _adjacent_php_code(tokens, index, 1) in _AFTER_WORD_NAME):
                    tokens[index] = _WORD_OPERATORS[token]
            elif prefix in _BEFORE_MEMBER_NAME or (
                    prefix in ('(', ',') and _adjacent_php_code(tokens, index, 1) == ':'):
                tokens[index] = MemberName(token)
        return tokens

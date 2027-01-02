'''
Language parser for PHP
'''

import re
from functools import lru_cache
from itertools import compress, product

from .code_reader import CodeReader, MemberName, _STRUCTURE_KEYWORDS
from .clike import CCppCommentsMixin
from .php_states import MEMBER_ACCESS, PHPLanguageStates
from .script_language import ScriptLanguageMixIn
from .token_pattern import compiled_token_pattern

_BEFORE_MEMBER_NAME = MEMBER_ACCESS | {'function'}
_DECLARATION_KEYWORDS = {'class', 'trait', 'use', 'function'}
_COMMENT_STARTS = ('//', '/*', '#')
_BEFORE_WORD_NAME = _BEFORE_MEMBER_NAME | {'&'}
_AFTER_WORD_NAME = {'=', ':', ';'}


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


def _spellings(words):
    """Map each case spelling of the words to the word."""
    return {''.join(spelling): word for word in words for spelling in product(*zip(word, word.upper()))}


_BRANCH_WORDS = _spellings((
    'if', 'elseif', 'else', 'for', 'foreach', 'while', 'do', 'try', 'catch', 'switch', 'finally',
    'endif', 'endfor', 'endforeach', 'endwhile', 'endswitch'))
_STATEMENT_ENDS = (';', '}', ':', '')


class _NullableQuestionMark(MemberName):
    """The `?` of a nullable type, `?int $id`: no metric counts it as a ternary."""


def _is_nullable_type(tokens, index, prefix):
    if prefix in ('(', ',', ':'):
        return True
    # An attribute or a modifier may precede the type. In a ternary such as
    # "ok ? clone $obj : null", the variable does not end a declaration.
    end = index + 1
    while end < len(tokens) and (tokens[end] == '\\' or tokens[end].isidentifier()):
        end += 1
    if end == index + 1:
        return False
    if end < len(tokens) and tokens[end] == '&':
        end += 1
    if end < len(tokens) and tokens[end] == '...':
        end += 1
    return (end < len(tokens) and tokens[end].startswith('$')
            and _adjacent_php_code(tokens, end, 1) in (',', ')', '=', ';', '{'))


@lru_cache(maxsize=1)
def _member_keywords(keywords, structures):
    # Reuse the case spellings across files with the same reader settings.
    return keywords | structures


class _AfterClosingTag(str):
    ends_statement = True


class _InlineText(str):
    is_inline_text = True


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
    nested_structure_keywords = frozenset(_BRANCH_WORDS)
    structure_aliases = _BRANCH_WORDS
    alternative_ends = frozenset(('endif', 'endfor', 'endforeach', 'endwhile', 'endswitch'))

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
        pattern = compiled_token_pattern(addition, source_code)
        current_pos = 0
        opening_tag = re.compile(r"\<\?(?:php)?")
        while match := opening_tag.search(source_code, current_pos):
            if source_code[current_pos:match.start()]:
                yield _InlineText('"' + source_code[current_pos:match.start()] + '"')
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
            yield _InlineText('"' + source_code[current_pos:] + '"')

    @staticmethod
    def get_comment_from_token(token):
        start = token[:1]
        if start == '/':
            return CCppCommentsMixin.get_comment_from_token(token)
        if start == '#' and not getattr(token, 'starts_attribute', False):
            return ScriptLanguageMixIn.get_comment_from_token(token)
        return None

    def __init__(self, context):
        super(PHPReader, self).__init__(context)
        self.parallel_states = [PHPLanguageStates(context)]

    def preprocess(self, tokens):
        source = list(tokens)
        tokens = [token for token in source if not token.isspace() or token == '\n']
        keywords = (_STRUCTURE_KEYWORDS | _DECLARATION_KEYWORDS | frozenset(_WORD_OPERATORS)
                    | self.control_flow_keywords | self.case_keywords | self.ternary_operators)
        keywords = _member_keywords(keywords, frozenset(self.nested_structure_keywords))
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
            elif token == '?':
                if _is_nullable_type(tokens, index, prefix):
                    tokens[index] = _NullableQuestionMark(token)
            elif prefix in _BEFORE_MEMBER_NAME or (
                    prefix in ('(', ',') and _adjacent_php_code(tokens, index, 1) == ':'):
                tokens[index] = MemberName(token)
            elif _BRANCH_WORDS.get(token) in ('else', 'elseif') and prefix not in _STATEMENT_ENDS and (
                    not getattr(prefix, 'is_inline_text', False)
                    or _adjacent_php_code(tokens, index, -1, skip=1) not in _STATEMENT_ENDS):
                # A closing tag ends the statement before this branch.
                tokens[index] = _AfterClosingTag(token)
        return tokens

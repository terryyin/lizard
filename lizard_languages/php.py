'''
Language parser for PHP
'''

import re
from functools import cached_property, lru_cache
from itertools import compress, product, takewhile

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
    return keywords | structures | _OWN_CALL_WORDS


class _AfterClosingTag(str):
    ends_statement = True


class _InlineText(str):
    is_inline_text = True


class _AttributeStart(str):
    starts_attribute = True


class _SourceText:
    """The text of a file.  Only a metric that counts own calls reads it, once."""

    def __init__(self, text):
        self.text = text

    @cached_property
    def is_clear(self):
        """Whether the tokenizer surely reads this text as PHP does."""
        text = self.text
        return not (
            _UNCLEAR_TAG.search(text) or '%>' in text or _END_OF_CODE.search(text)
            # It ends these strings at a quote inside an interpolation.
            or '${' in text or '{$' in text and _OPEN_INTERPOLATION.search(text)
            # For PHP, this ends a line.
            or '\r' in text and text.count('\r') != text.count('\r\n')
            # PHP reads other spaces as parts of a name.
            or not text.isascii() and _OTHER_SPACE.search(text))


class _FirstToken(str):
    """The first token after a tag, which brings the text of the file."""
    source_text = None


class _OwnClass(str):
    """``self`` or ``static`` where a method plainly calls itself."""
    source_text = None

    @property
    def calls_own_method(self):
        return self.source_text is not None and self.source_text.is_clear


class _WordOperator(str):
    is_word_operator = True


_WORD_OPERATORS = {
    ''.join(spelling): _WordOperator(operator)
    for word, operator in (('and', '&&'), ('or', '||'))
    for spelling in product(*zip(word, word.upper()))}


_OWN_CLASS = frozenset(('self', 'static'))
_TYPES = frozenset(('class', 'trait'))
_FUNCTIONS = frozenset(_spellings(('function',)))
# The reader finds no scope at these words.
_OTHER_SCOPES = (_FUNCTIONS | frozenset(_spellings(('fn', 'class', 'trait')))) - _TYPES - {'function'}
# A quote without an end is a token.  So is the start of a comment without an end.
_UNCLEAR_SIGNS = frozenset(('"', "'", '`', '/', '#'))
_OWN_CALL_WORDS = _OWN_CLASS | _OTHER_SCOPES | _UNCLEAR_SIGNS

# Only ``<?php`` and a space start code in every PHP version, also without short tags.
# The tokenizer can read text as code after a heredoc, the end of the code or a tag of PHP 5.
_UNCLEAR_TAG = re.compile(
    r"<(?:<<|\?(?!(?i:php)[ \t\r\n])|(?<=\?><)\?|%(?!\d+\$)"
    r"|(?i:/script\s*>|script\s+language\s*=\s*['\"]?php))")
_END_OF_CODE = re.compile(r"__(?i:halt_compiler)")
_OPEN_INTERPOLATION = re.compile(r"\{\$(?!(?:[^'\"`{}/#\\]|'[^'\"{}\\]*')*\})")
_OTHER_SPACE = re.compile(r"[^\S\x00-\x7f]")


class _OwnCalls:
    """Marks ``self`` and ``static`` where a method plainly calls itself.

    The reader passes the words of a file here in their order."""

    def __init__(self, source, tokens):
        # An inline text can precede the first token.
        self.source_text = next((token.source_text for token in source[:2] if type(token) is _FirstToken), None)
        self.tokens = tokens
        self.own_call = None        # The name of the current function and a parenthesis.
        self.end = 0                # No arguments are read twice, for linear time.
        self.functions = []
        self.names = set()

    def start_function(self, index):
        self.functions.append(index)
        self.own_call = self.tokens[index + 1:index + 3]

    def read(self, index):
        token = self.tokens[index]
        if token in _OWN_CLASS:
            if self.tokens[index + 2:index + 4] == self.own_call and self.tokens[index + 1] == '::':
                self._read_call(index)
        elif token in _OTHER_SCOPES:
            if _adjacent_php_code(self.tokens, index, -1) not in _BEFORE_MEMBER_NAME:
                self.own_call = None
                if token in _FUNCTIONS:
                    self.functions.append(index)
        elif token == '/':
            if _adjacent_php_code(self.tokens, index, 1)[:1] == '*':
                self.source_text = None
        elif token != '#' or getattr(token, 'starts_attribute', False):
            self.source_text = None

    def _read_call(self, index):
        prefix = _adjacent_php_code(self.tokens, index, -1)
        # This can be the end of a longer name, also after a character that PHP 7 ignores.
        if prefix in MEMBER_ACCESS or prefix[0] == '\\' or not ' ' < prefix[-1] < '\x7f':
            return
        self.own_call = None        # The first call decides.
        if index > self.end and self.source_text and self._is_plain(index):
            self.tokens[index] = _OwnClass(self.tokens[index])
            self.tokens[index].source_text = self.source_text

    def _is_plain(self, call):
        method = self.functions[-1]
        head = list(takewhile('{'.__ne__, self.tokens[method:call]))
        return (self._is_first_with_name(method)
                and head.count('(') == head.count(')')
                # A closing tag can end a method that has no body.
                and _InlineText not in map(type, head)
                and self._has_all_arguments(call + 3))

    def _is_first_with_name(self, method):
        """A later function with the name can be in a class inside the first one."""
        for index in self.functions[:-1]:
            name = _adjacent_php_code(self.tokens, index, 1)
            if name == '&':
                name = _adjacent_php_code(self.tokens, index, 1, skip=1)
            self.names.add(name.lower())
        self.functions = [method]
        return self.tokens[method + 1].lower() not in self.names

    def _has_all_arguments(self, start):
        """``f(...)`` and ``f(?)`` are callables, not calls."""
        depth = 0
        previous = ''
        for self.end in range(start, len(self.tokens)):
            token = self.tokens[self.end]
            if token == '\n' or token.startswith(_COMMENT_STARTS) and not getattr(token, 'starts_attribute', False):
                continue
            if (token in _UNCLEAR_SIGNS and token != '/' or previous == '/' and token[0] == '*'
                    or depth == 1 and previous in ('...', '?') and token in (',', ')')):
                return False
            depth += (token in ('(', '[', '{')) - (token in (')', ']', '}'))
            if not depth:
                return token == ')'
            previous = token
        return False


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
        has_hook = token_class is not None or '#[' in source_code
        special_tokens = is_first = True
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
                    if is_first:
                        token = _FirstToken(token)
                        token.source_text = _SourceText(source_code)
                        is_first = False
                        special_tokens = has_hook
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
        own_calls = _OwnCalls(source, tokens)
        for index in compress(range(len(tokens)), map(keywords.__contains__, tokens)):
            token = tokens[index]
            if token in _OWN_CALL_WORDS:
                own_calls.read(index)
                continue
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
            elif token == 'function':
                own_calls.start_function(index)
            elif token in _TYPES:
                own_calls.own_call = None
            elif _BRANCH_WORDS.get(token) in ('else', 'elseif') and prefix not in _STATEMENT_ENDS and (
                    not getattr(prefix, 'is_inline_text', False)
                    or _adjacent_php_code(tokens, index, -1, skip=1) not in _STATEMENT_ENDS):
                # A closing tag ends the statement before this branch.
                tokens[index] = _AfterClosingTag(token)
        return tokens

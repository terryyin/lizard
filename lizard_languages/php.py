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


class _OwnClass(str):
    """``self`` or ``static`` where a method plainly calls itself."""
    calls_own_method = True


class _WordOperator(str):
    is_word_operator = True


_WORD_OPERATORS = {
    ''.join(spelling): _WordOperator(operator)
    for word, operator in (('and', '&&'), ('or', '||'))
    for spelling in product(*zip(word, word.upper()))}


_METHOD = re.compile(r"function (\w+)\(")
_METHOD_OR_SELF_CALL = re.compile(_METHOD.pattern + r"|(?:self|static)::(\w+)\(")
_OWN_CLASS = frozenset(('self', 'static'))
_INNER_SCOPES = frozenset(('function', 'fn', 'class', 'trait'))
# The tokenizer ends these strings at a quote inside an interpolation.
_SPLIT_STRING = re.compile(r"\$\{|\{\$(?!(?:[^'\"`{}/#\\]|'[^'\"{}\\]*')*\})")
# It can also read text as code after a heredoc, a lone carriage return, the end of the code
# or a tag of PHP 5.
_UNCLEAR_TEXT = re.compile(
    r"<<<|\r(?!\n)|__halt_compiler|</script\s*>|%>|<%|<script\s+language\s*=\s*['\"]?php", re.IGNORECASE)
# Only this tag starts code in every PHP version, also without short tags.
_CLEAR_TAG = re.compile(r"<\?php[ \t\r\n]", re.IGNORECASE)


def _may_call_itself(source):
    """Whether ``self::f(`` follows ``function f(``.  Most files stop here."""
    method = ''
    if 'self::' in source or 'static::' in source:
        for match in _METHOD_OR_SELF_CALL.finditer(source):
            if match[2] and match[2] == method:
                return True
            method = match[1] or method
    return False


def _hides_code(token):
    return token == '`' or token[0] == '"' and _SPLIT_STRING.search(token)


class _SelfCalls:
    """Mark ``self`` in ``self::f(...)`` when it calls the method ``f`` around it.

    A closure or a class inside the method can have another ``self``, so the rest
    of that method is left out.  All code after text that the tokenizer can misread
    is left out too, because the text can look like another method."""

    def __init__(self, source, pattern):
        unclear = _UNCLEAR_TEXT.search(source)
        self.source = source
        self.pattern = pattern
        self.limit = unclear.start() if unclear else len(source)
        self.depth = 0
        self.method = None          # ``::f(`` for the method ``f``, while it can be judged
        self.method_depth = None    # the braces around it, also when it cannot
        self.reference_end = 0
        self.previous = ''

    def read(self, match):
        token = match[0]
        first = token[0]
        if first in ' \n\t\r/#' and (token.isspace() or token.startswith(_COMMENT_STARTS)):
            return token
        if token == '{':
            self.depth += 1
        elif token in ('}', ';'):
            self.depth -= token == '}'
            if self.depth == self.method_depth:
                self.method = self.method_depth = None
        elif first in '"`' and _hides_code(token):
            self.limit = 0
        elif self.method_depth is None:
            if first in 'fF' and token.lower() == 'function':
                method = _METHOD.match(self.source, match.start())
                self.method = method and '::%s(' % method[1]
                self.method_depth = self.depth
        elif self.method and first in 'fFcCtTs' and match.start() < self.limit:
            token = self._read_body(token, match.start())
        self.previous = token
        return token

    def _read_body(self, token, start):
        if token.lower() in _INNER_SCOPES and self.previous != '::':
            self.method = None
        elif token in _OWN_CLASS and start >= self.reference_end and self._names_method(token, start):
            calls = self._calls(start)
            if calls is not False:
                self.method = None      # The first call decides.
            if calls:
                return _OwnClass(token)
        return token

    def _names_method(self, receiver, start):
        """Whether this is ``self::f(`` and not the end of a longer name."""
        return (self.source.startswith(self.method, start + len(receiver))
                and self.previous not in MEMBER_ACCESS
                and not self.previous.startswith('\\')
                and self.source[start - 1] < '\x7f')    # PHP 7.0 allows this byte in names.

    def _calls(self, start):
        """Whether this is a call and not a callable, as ``f(...)`` and ``f(?)`` are.

        The result is None if the end of the arguments is not clear."""
        depth = 0
        previous = ''
        calls = True
        for match in self.pattern.finditer(self.source, self.source.index('(', start)):
            token = match[0]
            if (match.end() > self.limit or token == '?>' or _hides_code(token)
                    or match.lastgroup == 'attribute_start'):
                break
            if token.isspace() or token.startswith(_COMMENT_STARTS):
                continue
            if depth == 1 and previous in ('...', '?') and token in (',', ')'):
                calls = False
            depth += (token in ('(', '[', '{')) - (token in (')', ']', '}'))
            if not depth:
                self.reference_end = match.end()
                return calls
            previous = token
        return None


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
        plain = addition == '' and token_class is None
        own_calls = plain and _may_call_itself(source_code)
        special_tokens = token_class is not None or own_calls or '#[' in source_code
        if plain:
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
        self_calls = _SelfCalls(source_code, pattern) if own_calls else None
        current_pos = 0
        opening_tag = re.compile(r"\<\?(?:php)?")
        while match := opening_tag.search(source_code, current_pos):
            if source_code[current_pos:match.start()]:
                yield _InlineText('"' + source_code[current_pos:match.start()] + '"')
            if self_calls and not _CLEAR_TAG.match(source_code, match.start()):
                self_calls = None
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
                        self_calls = None   # Before PHP 8, this starts a comment.
                        yield _AttributeStart(token)
                        continue
                    if self_calls:
                        token = self_calls.read(token_match)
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

'''
Language parser for Scala
'''
import re
from itertools import chain

from lizard_core.combining_marks import reading_marks
from .code_reader import CodeReader
from .token_pattern import compiled_token_pattern, tokens_in_span
from .clike import CCppCommentsMixin
from . import code_reader
from .interpolation_braces import INTERPOLATION_CLOSE, INTERPOLATION_OPEN
from .scala_states import (
    ScalaStates, _NameContinuation, _CONDITION_KEYWORDS,
    _CONTINUES_AT_LINE_END, _CONTINUES_FROM_LINE_START)
from .scala_tokens import (
    RAW_QUOTES, STRING_DELIMITERS, SUBSTITUTION, tokens_with_interpolation,
    tokens_with_nested_comments)
__author__ = 'David Baum'

# A type operator can contain '='. An identifier can end in an operator
# after an underscore, as in `is_<:`. Keep hash operators such as #&& whole.
_SIGNATURE_TOKENS = (
    r'|=:=|<:<|=>>|\?=>'
    r'|(?:#|[^\W\d][\w$]*_)(?:(?!/[*/])[!#%&*+\-/:<=>?@\\^|~])+')
_QUOTED_ARGUMENT = r"'[^\W\d][\w$]*(?![\w$'])"
_COMMENT_STARTS = ('//', '/*')
_END_MARKERS = frozenset(('if', 'while', 'for', 'try'))
# A directive, or a mark after which comment_counter reads no more tokens.
_DIRECTIVE = re.compile(
    r'(?://|/\*)\s*#lizard forgive(?! global)|GENERATED CODE|^// Code generated .* DO NOT EDIT\.\r?$')

# What the tokenizer reads as one token and can hide a quote or a brace, and
# the start of an XML literal. A digit separator is no Scala, so its `'` can
# pair with any other. `_has_quote_or_xml` reads these.
_COMMENT = r"/\*.*?\*/|//[^\n]*|`[^`\r\n]+`"
_LITERAL = (r'|"(?:(?:\\.|[^"\\])*")?' r"|\b\d\w*'[\da-fA-F]|'(?:(?:\\.|[^'\\])*?')?"
            r"|\busing\b|(?<=[\s({])<(?=[^\W\d]|[!?])")


class ScalaReader(CodeReader, CCppCommentsMixin):
    # pylint: disable=R0903

    ext = ['scala']
    language_names = ['scala']
    interpolation_braces = INTERPOLATION_OPEN, INTERPOLATION_CLOSE
    reuse_if_for_plain_else = True

    # Separated condition categories
    _control_flow_keywords = {'if', 'for', 'while', 'catch', 'do'}
    _logical_operators = {'&&', '||'}
    _case_keywords = {'case'}  # Pattern matching
    _ternary_operators = set()
    # Keep the operator or wildcard as an expression token.
    _question_mark = code_reader.MemberName('?')

    @staticmethod
    def starts_statement(token, _previous_line):
        return ((token[0].isalnum() or token[0] == '_')
                and not isinstance(token, _LeadingInfixName))

    branch_headers = _CONDITION_KEYWORDS

    @staticmethod
    def ends_branch(previous, token):
        return (previous not in _CONTINUES_AT_LINE_END and previous not in _CONDITION_KEYWORDS
                and token not in _CONTINUES_FROM_LINE_START)

    def __init__(self, context):
        super(ScalaReader, self).__init__(context)
        self.parallel_states = [ScalaStates(context)]

    @staticmethod
    def generate_tokens(source_code, addition='', token_class=None):
        custom = token_class is not None or addition
        has_delimiters = False
        quotes = ''
        # Quoted macro arguments such as `'input` do not start character literals.
        substitution = SUBSTITUTION.search(source_code)
        if substitution and '${' in source_code and re.search(_QUOTED_ARGUMENT, source_code):
            quotes = '|' + _QUOTED_ARGUMENT + r"|'(?=[{\[][^'])"
        addition = _SIGNATURE_TOKENS + r'|`[^`\r\n]+`' + quotes + addition
        if not custom:
            # Match common separators before trying the signature patterns.
            # A name ending in an underscore or followed by a dollar sign
            # can still be part of an operator definition.
            addition = (r'|[^\S\n]+|[\n(){}\[\],;]|:(?![:=])|=>(?!>)|=(?![=:>])|\.(?!\.\.)'
                        r'|[^\W\d]\w*(?<!_)(?![\w$])' + addition)
            has_delimiters = bool(substitution or RAW_QUOTES.search(source_code))
        addition = addition + STRING_DELIMITERS if has_delimiters else r'|""".*?"""(?!")' + addition
        pattern = compiled_token_pattern(addition, source_code)
        if custom:
            # Scala has no preprocessor: '#' is a type projection or an operator.
            return tokens_in_span(pattern, source_code, 0, len(source_code),
                                  token_class, macros=False)
        tokens = _tokens(pattern, source_code, has_delimiters)
        if 'using' in source_code:
            delimiters = '|[{}]' + STRING_DELIMITERS if has_delimiters else ''
            literals = reading_marks(re.compile(_COMMENT + delimiters + quotes + _LITERAL, re.S), source_code)
            if not _has_quote_or_xml(_tokens(literals, source_code, has_delimiters)):
                tokens = chain(_mark_first_code(tokens), tokens)
        return tokens

    def preprocess(self, tokens):
        """Drop spaces, and offer each line's first code token to the
        function body that it may end, before any counter charges it.
        A '\n' is consumed by line_counter before the states see it."""
        open_bodies = self.parallel_states[0].open_bodies
        # 0: inside a line, 1: at a line start, 2: at a line start after a
        # blank line, 3 and 4: after a comment at such a line start.
        after_line_break = (1, 2, 2, 1, 2)
        line_start = 1
        follows_case = follows_end = False
        # In `end if`, the second word, until the next code shows that it is
        # the last on its line. Then it is no condition.
        end_word = None
        keywords = self._member_name_keywords()
        # After def, wait for the first name part across spaces and comments.
        # Subsequent parts of apply$default$3 or /% must be adjacent.
        name_part = None
        pending = None
        for token in tokens:
            if pending is not None:
                yield _LeadingInfixName(pending) if _symbolic_suffix(token) else pending
                pending = None
            if follows_case and (token == '\n' or not token.isspace()):
                open_bodies.start_line(self.context.current_line, token not in ('class', 'object'))
                follows_case = False
            if end_word is not None:
                ends_line = _ends_line(token)
                if not ends_line and (token.isspace() or token.startswith('/*')):
                    if not token.isspace():
                        yield token
                    continue
                yield code_reader.MemberName(end_word) if ends_line else end_word
                end_word = None
            if name_part is not None:
                if name_part == '':
                    if not token.isspace() and not token.startswith(_COMMENT_STARTS):
                        name_part = token
                        if token in keywords:
                            token = code_reader.MemberName(token)
                elif (token == '$' or (name_part == '$' and re.fullmatch(r'\w+', token))
                      or _symbolic_suffix(name_part) and _symbolic_suffix(token)):
                    name_part = token
                    yield _NameContinuation(token)
                    continue
                else:
                    name_part = None
            if not token.isspace():
                if token == 'def' and name_part is None:
                    name_part = ''
                elif token == '?' and type(token) is str:
                    token = self._question_mark
                if line_start:
                    if not token.startswith(_COMMENT_STARTS):
                        if isinstance(token, _ReliableSource):
                            open_bodies.has_reliable_braces = True
                        if open_bodies.has_reliable_braces:
                            follows_case = token == 'case'
                            if not follows_case:
                                open_bodies.start_line(self.context.current_line, False)
                        if open_bodies:
                            open_bodies[-1].end_body_before_line(
                                token, line_start in (2, 4))
                        follows_end = token == 'end' and open_bodies and open_bodies[-1].is_in_indented_body()
                        if '_' in token and line_start not in (2, 4):
                            # The tokenizer keeps ASCII operator suffixes with the name.
                            if _symbolic_suffix(token.rpartition('_')[2]):
                                token = _LeadingInfixName(token)
                            elif token.endswith('_') and token.isidentifier():
                                pending = token
                                line_start = 0
                                continue
                        line_start = 0
                    else:
                        if open_bodies and _DIRECTIVE.search(token):
                            open_bodies[-1].end_body_before_comment()
                        if line_start < 3:
                            line_start += 2
                elif follows_end and not token.startswith(_COMMENT_STARTS):
                    follows_end = False
                    if token in _END_MARKERS:
                        end_word = token
                        continue
                elif '\n' in token and token.startswith('/*'):
                    # A block comment that ends on a later line.
                    line_start = 3
                if line_start > 2 and '\n' in token:
                    last_line = token.rpartition('\n')[2]
                    open_bodies.indent = last_line[:-len(last_line.lstrip())]
                yield token
            elif token == '\n':
                line_start = after_line_break[line_start]
                open_bodies.indent = ''
                yield token
            elif line_start in (1, 2):
                open_bodies.indent += token
        if pending is not None:
            yield pending
        if end_word is not None:
            yield code_reader.MemberName(end_word)


def _tokens(pattern, source_code, has_delimiters):
    if has_delimiters:
        return tokens_with_interpolation(pattern, source_code)
    if source_code.count('/*') > 1:
        return tokens_with_nested_comments(pattern, source_code)
    return tokens_in_span(pattern, source_code, 0, len(source_code), macros=False)


class _ReliableSource(str):
    """The first code token of a source with a `using` and no macro quote or XML
    literal after it. The tokenizer reads neither, so it can lose their braces."""


def _mark_first_code(tokens):
    """The tokens up to the first one that is no space or comment."""
    for token in tokens:
        if not token.isspace() and not token.startswith(_COMMENT_STARTS):
            yield _ReliableSource(token)
            return
        yield token


def _has_quote_or_xml(tokens):
    has_using = False
    for token in tokens:
        if token == 'using':
            has_using = True
        elif token[0].isalnum():
            return True
        elif has_using and (token == '<' or token[0] == "'" and (
                len(token) == 1 or len(token) > 3 and token[1] != '\\')):
            return True
    return False


def _ends_line(token):
    """Whether no code follows on the line. None follows generated code."""
    return token.startswith(('\n', '//')) or token.startswith('/*') and ('\n' in token or 'GENERATED CODE' in token)


class _LeadingInfixName(str):
    """The identifier part of a Scala 3 operator such as ``and_+``."""


def _symbolic_suffix(token):
    if not token or token.startswith(('//', '/*')):
        return False
    from unicodedata import category  # pylint: disable=import-outside-toplevel

    first = token[0]
    return first in '!#%&*+-/:<=>?@\\^|~' or category(first) in ('Sm', 'So')

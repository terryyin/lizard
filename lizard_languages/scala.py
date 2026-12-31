'''
Language parser for Scala
'''
import re
from copy import copy
from itertools import tee

from .code_reader import CodeReader
from .token_pattern import compiled_token_pattern, tokens_in_span
from .clike import CCppCommentsMixin
from . import code_reader
from .interpolation_braces import INTERPOLATION_CLOSE, INTERPOLATION_OPEN
from .scala_states import (
    ScalaStates, _NameContinuation, _CONDITION_KEYWORDS,
    _CONTINUES_AT_LINE_END, _CONTINUES_FROM_LINE_START)
from .scala_statements import SiblingStatements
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
# A directive, or a mark after which comment_counter reads no more tokens.
_DIRECTIVE = re.compile(
    r'(?://|/\*)\s*#lizard forgive(?! global)|GENERATED CODE|^// Code generated .* DO NOT EDIT\.\r?$')


class ScalaReader(CodeReader, CCppCommentsMixin):
    # pylint: disable=R0903

    ext = ['scala']
    language_names = ['scala']
    interpolation_braces = INTERPOLATION_OPEN, INTERPOLATION_CLOSE
    reuse_if_for_plain_else = True
    nested_structure_keywords = frozenset((
        'if', 'else', 'for', 'foreach', 'while', 'do', 'try', 'catch', 'finally'))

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

    def implied_semicolons(self, tokens):
        """For the nesting extensions. Each one gets its own finder, because the
        extension for nested structures only asks when it reads a token."""
        statements = SiblingStatements(self.parallel_states[0].open_bodies)
        return statements.read(tokens), statements

    @staticmethod
    def generate_tokens(source_code, addition='', token_class=None):
        custom = token_class is not None or addition
        # Quoted macro arguments such as `'input` do not start character literals.
        substitution = SUBSTITUTION.search(source_code)
        if substitution and '${' in source_code and re.search(_QUOTED_ARGUMENT, source_code):
            addition = '|' + _QUOTED_ARGUMENT + r"|'(?=[{\[][^'])" + addition
        addition = _SIGNATURE_TOKENS + r'|`[^`\r\n]+`' + addition
        if not custom:
            # Match common separators before trying the signature patterns.
            # A name ending in an underscore or followed by a dollar sign
            # can still be part of an operator definition.
            addition = (r'|[^\S\n]+|[\n(){}\[\],;]|:(?![:=])|=>(?!>)|=(?![=:>])|\.(?!\.\.)'
                        r'|[^\W\d]\w*(?<!_)(?![\w$])' + addition)
            if substitution or RAW_QUOTES.search(source_code):
                pattern = compiled_token_pattern(addition + STRING_DELIMITERS, source_code)
                return tokens_with_interpolation(pattern, source_code)
        pattern = compiled_token_pattern(r'|""".*?"""(?!")' + addition, source_code)
        if not custom and source_code.count('/*') > 1:
            return tokens_with_nested_comments(pattern, source_code)
        # Scala has no preprocessor: '#' is a type projection or an operator.
        return tokens_in_span(pattern, source_code, 0, len(source_code),
                              token_class, macros=False)

    def preprocess(self, tokens):
        """Drop spaces, and offer each line's first code token to the
        function body that it may end, before any counter charges it.
        A '\n' is consumed by line_counter before the states see it."""
        open_bodies = self.parallel_states[0].open_bodies
        # A copy of this iterator reads ahead.
        tokens, = tee(tokens, 1)
        open_bodies.following = tokens
        has_using = False
        # 0: inside a line, 1: at a line start, 2: at a line start after a
        # blank line, 3 and 4: after a comment at such a line start.
        after_line_break = (1, 2, 2, 1, 2)
        line_start = 1
        keywords = self._member_name_keywords()
        # After def, wait for the first name part across spaces and comments.
        # Subsequent parts of apply$default$3 or /% must be adjacent.
        name_part = None
        pending = None
        for token in tokens:
            if pending is not None:
                yield _LeadingInfixName(pending) if _symbolic_suffix(token) else pending
                pending = None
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
                elif token == 'using' and not has_using:
                    has_using = True
                    open_bodies.has_reliable_braces = not _has_quote_or_xml(copy(tokens))
                if line_start:
                    if not token.startswith(_COMMENT_STARTS):
                        open_bodies.start_line(
                            self.context.current_line, token == 'case' and not _is_case_class(copy(tokens)))
                        if open_bodies:
                            open_bodies[-1].end_body_before_line(
                                token, line_start in (2, 4))
                            # In `end if`, the second word is no condition.
                            if (token == 'end' and open_bodies and open_bodies[-1].is_in_indented_body()
                                    and _is_end_marker(copy(tokens))):
                                name_part = ''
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
                open_bodies.indent = token
        if pending is not None:
            yield pending


def _has_quote_or_xml(tokens):
    """Whether the tokens hold a macro quote such as `'{ $x }` or an XML
    literal. The tokenizer reads neither, so it can lose their braces."""
    before = previous = ' '
    for token in tokens:
        if token[0] == "'" and (len(token) == 1 or len(token) > 3 and token[1] != '\\'):
            return True
        if previous == '<' and (token[0].isalpha() or token[0] in '_!?') and (before.isspace() or before in '({'):
            return True
        before, previous = previous, token
    return False


def _is_case_class(tokens):
    """Whether `class` or `object` follows `case` on its line."""
    for token in tokens:
        if token == '\n' or not token.isspace():
            return token in ('class', 'object')
    return False


def _is_end_marker(tokens):
    """Whether one word is all that follows `end` on its line."""
    words = 0
    for token in tokens:
        if '\n' in token and token.startswith(('\n', '/*')):
            break
        words += not token.isspace() and not token.startswith(_COMMENT_STARTS)
        if words > 1:
            return False
    return words == 1


class _LeadingInfixName(str):
    """The identifier part of a Scala 3 operator such as ``and_+``."""


def _symbolic_suffix(token):
    if not token or token.startswith(('//', '/*')):
        return False
    from unicodedata import category  # pylint: disable=import-outside-toplevel

    first = token[0]
    return first in '!#%&*+-/:<=>?@\\^|~' or category(first) in ('Sm', 'So')

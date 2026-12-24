'''
Language parser for Scala
'''
import re

from .code_reader import CodeReader
from .token_pattern import compiled_token_pattern, tokens_in_span
from .clike import CCppCommentsMixin
from . import code_reader
from .scala_states import (
    ScalaStates, _NameContinuation, _CONDITION_KEYWORDS,
    _CONTINUES_AT_LINE_END, _CONTINUES_FROM_LINE_START)
__author__ = 'David Baum'

# A type operator can contain '='. An identifier can end in an operator
# after an underscore, as in `is_<:`. Keep hash operators such as #&& whole.
_SIGNATURE_TOKENS = (
    r'|=:=|<:<|=>>|\?=>'
    r'|(?:#|[^\W\d][\w$]*_)(?:(?!/[*/])[!#%&*+\-/:<=>?@\\^|~])+')
_QUOTED_ARGUMENT = r"'[^\W\d][\w$]*(?![\w$'])"
_COMMENT_BRACKETS = re.compile(r'/\*|\*/')


_COMMENT_STARTS = ('//', '/*')


class ScalaReader(CodeReader, CCppCommentsMixin):
    # pylint: disable=R0903

    ext = ['scala']
    language_names = ['scala']
    reuse_if_for_plain_else = True

    # Separated condition categories
    _control_flow_keywords = {'if', 'for', 'while', 'catch', 'do'}
    _logical_operators = {'&&', '||'}
    _case_keywords = {'case'}  # Pattern matching
    _ternary_operators = set()
    # Keep the operator or wildcard as an expression token.
    _question_mark = code_reader.MemberName('?')

    named_infix = True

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
        # Quoted macro arguments such as `'input` do not start character literals.
        if '${' in source_code and re.search(_QUOTED_ARGUMENT, source_code):
            addition = '|' + _QUOTED_ARGUMENT + r"|'(?=[{\[][^'])" + addition
        addition = _SIGNATURE_TOKENS + r'|`[^`\r\n]+`' + addition
        if not custom:
            # Match common separators before trying the signature patterns.
            addition = r'|[^\S\n]+|[\n(){}\[\],;]' + addition
        pattern = compiled_token_pattern(r'|""".*?"""(?!")' + addition)
        if not custom and source_code.count('/*') > 1:
            return _tokens_with_nested_comments(pattern, source_code)
        # Scala has no preprocessor: '#' is a type projection or an operator.
        return tokens_in_span(pattern, source_code, 0, len(source_code),
                              token_class, macros=False)

    def preprocess(self, tokens):
        """Drop spaces, and offer each line's first code token to the
        function body that it may end, before any counter charges it.
        A '\n' is consumed by line_counter before the states see it."""
        open_bodies = self.parallel_states[0].open_bodies
        # 0: inside a line, 1: at a line start, 2: at a line start after a
        # blank line, 3: after a comment at a line start, which is no blank.
        after_line_break = (1, 2, 2, 1)
        line_start = 0
        keywords = self._member_name_keywords()
        # After def, wait for the first name part across spaces and comments.
        # Subsequent parts of apply$default$3 must be adjacent.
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
                elif token == '$' or (name_part == '$' and re.fullmatch(r'\w+', token)):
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
                        if open_bodies:
                            open_bodies[-1].end_body_before_line(
                                token, line_start == 2)
                        if '_' in token and line_start != 2:
                            # The tokenizer keeps ASCII operator suffixes with the name.
                            if _symbolic_suffix(token.rpartition('_')[2]):
                                token = _LeadingInfixName(token)
                            elif token.endswith('_') and token.isidentifier():
                                pending = token
                                line_start = 0
                                continue
                        line_start = 0
                    elif line_start == 1:
                        line_start = 3
                elif '\n' in token and token.startswith('/*'):
                    # A block comment that ends on a later line.
                    line_start = 3
                yield token
            elif token == '\n':
                line_start = after_line_break[line_start]
                yield token
        if pending is not None:
            yield pending


class _LeadingInfixName(str):
    """The identifier part of a Scala 3 operator such as ``and_+``."""


def _symbolic_suffix(token):
    if not token or token.startswith(('//', '/*')):
        return False
    from unicodedata import category  # pylint: disable=import-outside-toplevel

    first = token[0]
    return first in '!#%&*+-/:<=>?@\\^|~' or category(first) in ('Sm', 'So')


def _tokens_with_nested_comments(pattern, source):
    """The shared pattern stops at the first closing delimiter."""
    pos = 0
    while True:
        for match in pattern.finditer(source, pos):
            text = match[0]
            if text.startswith('/*') and text.find('/*', 2) != -1:
                pos = _nested_comment_end(source, match.start())
                if pos is None:
                    # No outer close. Keep the original boundary and scan the rest only once.
                    yield text
                    yield from tokens_in_span(pattern, source, match.end(), len(source), macros=False)
                    return
                yield source[match.start():pos]
                break
            yield text
        else:
            return


def _nested_comment_end(source, start):
    depth = 1
    for marker in _COMMENT_BRACKETS.finditer(source, start + 2):
        depth += 1 if marker.group() == '/*' else -1
        if not depth:
            return marker.end()
    return None

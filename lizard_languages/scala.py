'''
Language parser for Scala
'''
import re
from itertools import chain, tee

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
_END_MARKERS = frozenset(('if', 'while', 'for', 'try'))

# An indented body needs all braces and line ends of the file. The tokenizer can
# miss or invent one only in a file with a macro quote, an XML literal, a
# substitution, a backslash before a line end, a line end that only Scala sees,
# or `.5`.
# A directive acts on the method that ends next, so no end may move. Nothing is
# measured below a mark of generated code. An option in a `//> using` line can
# turn indentation off.
_UNRELIABLE = re.compile(r"""'|</|/>|<[!?]|\$[{"]|\\\n|\r(?!\n)|\f|(?<!\d)\.\d"""
                         '|#lizard forgive|GENERATED CODE|DO NOT EDIT')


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
                return _marked(tokens_with_interpolation(pattern, source_code), source_code)
        pattern = compiled_token_pattern(r'|""".*?"""(?!")' + addition, source_code)
        if not custom and source_code.count('/*') > 1:
            return _marked(tokens_with_nested_comments(pattern, source_code), source_code)
        # Scala has no preprocessor: '#' is a type projection or an operator.
        tokens = tokens_in_span(pattern, source_code, 0, len(source_code),
                                token_class, macros=False)
        return tokens if custom else _marked(tokens, source_code)

    def preprocess(self, tokens):
        """Drop spaces, and offer each line's first code token to the
        function body that it may end, before any counter charges it.
        A '\n' is consumed by line_counter before the states see it."""
        open_bodies = self.parallel_states[0].open_bodies
        # A copy of this iterator reads ahead.
        tokens, = tee(tokens, 1)
        open_bodies.following = tokens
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
                open_bodies.passed_on = _LeadingInfixName(pending) if _symbolic_suffix(token) else pending
                yield open_bodies.passed_on
                pending = None
            if follows_case and (token == '\n' or not token.isspace()):
                open_bodies.start_line(self.context.current_line, token not in ('class', 'object'))
                follows_case = False
            if end_word is not None:
                ends_line = _ends_line(token)
                if not ends_line and (token.isspace() or token.startswith('/*')):
                    if not token.isspace():
                        yield token
                    elif '\x85' in token:
                        open_bodies.has_letter_as_space = True
                    continue
                open_bodies.passed_on = code_reader.MemberName(end_word) if ends_line else end_word
                yield open_bodies.passed_on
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
                    open_bodies.passed_on = _NameContinuation(token)
                    yield open_bodies.passed_on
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
                        open_bodies.line += 1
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
                    elif line_start < 3:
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
                open_bodies.passed_on = token
                yield token
            elif token == '\n':
                line_start = after_line_break[line_start]
                open_bodies.indent = ''
                open_bodies.passed_on = token
                yield token
            else:
                if line_start in (1, 2):
                    open_bodies.indent += token
                if '\x85' in token:
                    # Scala takes this character for a letter.
                    open_bodies.has_letter_as_space = True
        if pending is not None:
            yield pending
        if end_word is not None:
            yield code_reader.MemberName(end_word)


class _ReliableSource(str):
    """The first code token of a source with reliable braces."""


def _marked(tokens, source_code):
    """The tokens. If an indented body is safe to read in this source, the
    first code token says so."""
    if 'using' not in source_code or _UNRELIABLE.search(source_code):
        return tokens
    return chain(_mark_first_code(tokens), tokens)


def _mark_first_code(tokens):
    """The tokens up to the first one that is no space or comment."""
    for token in tokens:
        if not token.isspace() and not token.startswith(_COMMENT_STARTS):
            yield _ReliableSource(token)
            return
        yield token


def _ends_line(token):
    return token.startswith(('\n', '//')) or token.startswith('/*') and '\n' in token


class _LeadingInfixName(str):
    """The identifier part of a Scala 3 operator such as ``and_+``."""


def _symbolic_suffix(token):
    if not token or token.startswith(('//', '/*')):
        return False
    from unicodedata import category  # pylint: disable=import-outside-toplevel

    first = token[0]
    return first in '!#%&*+-/:<=>?@\\^|~' or category(first) in ('Sm', 'So')

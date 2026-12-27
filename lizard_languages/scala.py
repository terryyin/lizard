'''
Language parser for Scala
'''
import re

from .code_reader import CodeReader
from .token_pattern import compiled_token_pattern, tokens_in_span
from .clike import CCppCommentsMixin
from . import code_reader
from .interpolation_braces import INTERPOLATION_CLOSE, INTERPOLATION_OPEN
from .scala_layout import Layout
from .scala_states import (
    LeadingInfixName, ScalaStates, _NameContinuation, CONDITION_KEYWORDS,
    CONTINUES_AT_LINE_END, CONTINUES_FROM_LINE_START)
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
_PREFIXES = ('+', '-', '!', '~')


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
                and not isinstance(token, LeadingInfixName))

    branch_headers = CONDITION_KEYWORDS

    @staticmethod
    def ends_branch(previous, token):
        return (previous not in CONTINUES_AT_LINE_END and previous not in CONDITION_KEYWORDS
                and token not in CONTINUES_FROM_LINE_START and token not in ('then', '&&', '||'))

    def __init__(self, context):
        super(ScalaReader, self).__init__(context)
        self.parallel_states = [ScalaStates(context)]
        self._layout = None

    def implied_semicolons(self, tokens):
        """The tokens, and the finder of what the lines imply before each.
        The nesting extensions ask for it. The first one starts it."""
        if self._layout is None:
            self._layout = Layout(self.context, self.parallel_states[0].open_bodies)
            tokens = self._layout.read(tokens)
        return tokens, self._layout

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
                return tokens_with_interpolation(compiled_token_pattern(addition + STRING_DELIMITERS), source_code)
        pattern = compiled_token_pattern(r'|""".*?"""(?!")' + addition)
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
        # 0: inside a line, 1: at a line start, 2: at a line start after a
        # blank line, 3: after a comment at a line start, which is no blank.
        after_line_break = (1, 2, 2, 1)
        line_start = 1
        keywords = self._member_name_keywords()
        # After def, wait for the first name part across spaces and comments.
        # Subsequent parts of apply$default$3 or /% must be adjacent.
        name_part = None
        pending = None
        for token in tokens:
            if pending is not None:
                is_infix = _symbolic_suffix(token) or pending in _PREFIXES and token.isspace()
                yield LeadingInfixName(pending) if is_infix else pending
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
                if line_start:
                    if not token.startswith(_COMMENT_STARTS):
                        open_bodies.end_before_line(token, line_start == 2)
                        open_bodies.line_start = token
                        if token in _PREFIXES:
                            # `+ a` continues the line before, and `+a` does not.
                            pending = token
                            line_start = 0
                            continue
                        if '_' in token and line_start != 2:
                            # The tokenizer keeps ASCII operator suffixes with the name.
                            if _symbolic_suffix(token.rpartition('_')[2]):
                                token = LeadingInfixName(token)
                            elif token.endswith('_') and token.isidentifier():
                                pending = token
                                line_start = 0
                                continue
                        line_start = 0
                    else:
                        if '#lizard forgive' in token:
                            # It belongs to what follows, as an annotation does.
                            open_bodies.end_before_line('@', line_start == 2)
                        if line_start == 1:
                            line_start = 3
                if '\n' in token and token.startswith('/*'):
                    # A block comment that ends on a later line.
                    line_start = 3
                    last_line = token.rpartition('\n')[2]
                    open_bodies.indent = len(last_line) - len(last_line.lstrip())
                yield token
            elif token == '\n':
                line_start = after_line_break[line_start]
                open_bodies.indent = 0
                yield token
            elif line_start in (1, 2):
                open_bodies.indent = len(token)
        if pending is not None:
            yield pending
        # Close complete bodies before an extension closes the global code.
        open_bodies.indent = -1
        open_bodies.end_before_line('def', False)


def _symbolic_suffix(token):
    if not token or token.startswith(('//', '/*')):
        return False
    from unicodedata import category  # pylint: disable=import-outside-toplevel

    first = token[0]
    return first in '!#%&*+-/:<=>?@\\^|~' or category(first) in ('Sm', 'So')

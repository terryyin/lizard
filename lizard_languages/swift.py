'''
Language parser for Apple Swift
'''

from .code_reader import CodeReader
from .clike import CCppCommentsMixin
from .condition_nesting import SwiftConditionNesting
from .swift_conditions import SwiftConditionLists
from .swift_literals import literal_spans, string_parts
from .swift_states import SwiftStates, is_identifier
from .token_pattern import compiled_token_pattern, tokens_in_span

# Backtick names, failable markers, and macros. Compiler directives stay a
# bare "#" so the shared tokenizer still keeps each directive on one line.
_SWIFT_TOKEN_ADDITION = (
    r"|`\w+`"
    r"|\w+\?"
    r"|\w+\!"
    r"|\?\?"
    r"|\#(?!(?:if|elseif|else|endif|sourceLocation|warning|error)\b)\w+"
)


class _OptionalQuestionMark(str):
    """Source punctuation whose Swift lexical role is postfix, not ternary."""

    is_optional = True


_POSTFIX_OPTIONAL = _OptionalQuestionMark('?')


def _swift_token(match):
    token = match.group(0)
    if token == '?':
        source, start = match.string, match.start()
        # Comments have the same lexical role as whitespace in Swift.
        if start and not source[start - 1].isspace() and not source.endswith(
                '*/', 0, start):
            return _POSTFIX_OPTIONAL
    return token


_ENUM_CASE_TOKENS = frozenset(('enum', '{', '}', 'case'))


def _separates_label(token):
    return token == '\n' or token.startswith('//') or token.startswith('/*')


def _next_significant(tokens, index):
    count = len(tokens)
    while index < count and _separates_label(tokens[index]):
        index += 1
    if index < count:
        return index
    return None


class SwiftReplaceLabel:
    _DECLARATION_LABELS = []
    # A keyword after these tokens names a member: `promise.catch { }`.
    _BEFORE_MEMBER_NAME = frozenset(('.',))
    # Swift allows no line break or comment after a `.`.
    _MEMBER_ACCESS_SPANS_LINES = False
    # A Swift declaration puts its type parameters after the name.
    _TYPE_PARAMETERS_BEFORE_NAME = False

    def preprocess(self, tokens):
        tokens = self.mark_member_names(
            tokens, self._BEFORE_MEMBER_NAME,
            line_breaks=self._MEMBER_ACCESS_SPANS_LINES,
            type_parameters=self._TYPE_PARAMETERS_BEFORE_NAME)
        labels = {k for k in self.conditions if k.isalpha()}
        labels.update(self._DECLARATION_LABELS)
        index = 0
        count = len(tokens)
        while index < count:
            if tokens[index] not in ('(', ','):
                index += 1
                continue
            label = _next_significant(tokens, index + 1)
            if label is None or tokens[label] not in labels:
                index += 1
                continue
            colon = _next_significant(tokens, label + 1)
            if colon is not None and is_identifier(tokens[colon]):
                # A declaration may give the label a separate local name:
                # `func f(for value: Int)`.
                colon = _next_significant(tokens, colon + 1)
            if colon is not None and tokens[colon] == ':':
                tokens[label] = '_' + tokens[label]
                index = colon + 1
            else:
                index += 1
        return tokens


class SwiftReader(CodeReader, CCppCommentsMixin, SwiftReplaceLabel):
    # pylint: disable=R0903

    FUNC_KEYWORD = 'def'
    ext = ['swift']
    language_names = ['swift']
    named_infix = False
    _DECLARATION_LABELS = ['init', 'subscript', 'deinit']

    # Separated condition categories
    _control_flow_keywords = {'if', 'for', 'while', 'catch', 'guard'}
    _logical_operators = {'&&', '||'}
    _case_keywords = {'case'}  # Pattern matching
    _ternary_operators = {'?'}

    def __init__(self, context):
        super(SwiftReader, self).__init__(context)
        self.parallel_states = [SwiftStates(context)]
        self._condition_lists = SwiftConditionLists(context)
        self._enum_braces = []
        self._enum_header = False

    def condition_nesting(self, depth_tokens):
        return SwiftConditionNesting(self.context, depth_tokens)

    @staticmethod
    def starts_statement(token, _previous_line):
        return token[0].isalnum() or token[0] in '_`'

    def process_token(self, token):
        if token in _ENUM_CASE_TOKENS:
            self._skip_enum_case_declaration(token)
        scanner = self._condition_lists
        # Ordinary tokens only remember the previous one. Braces, condition
        # keywords, and an already-open list do the real scan.
        if (scanner._lists or scanner._closed_repeat or token == '{'
                or token == '}' or token in scanner._STARTS):
            scanner(token)
        else:
            scanner._previous = token
        if token is _POSTFIX_OPTIONAL:
            self.context.add_condition(-1)

    def _skip_enum_case_declaration(self, token):
        # `case` directly in an enum body declares cases; only `case`
        # in a switch, or a pattern, is a decision. The condition-list
        # scanner still holds the token before this one.
        if token == 'enum' and self._condition_lists._previous != '.':
            self._enum_header = True
        elif token == '{':
            self._enum_braces.append(self._enum_header)
            self._enum_header = False
        elif token == '}':
            if self._enum_braces:
                self._enum_braces.pop()
        elif token == 'case' and self._enum_braces \
                and self._enum_braces[-1] \
                and not getattr(token, 'is_member_name', False):
            self.context.add_condition(-1)

    @staticmethod
    def generate_tokens(source_code, addition='', token_class=None):
        pattern = compiled_token_pattern(_SWIFT_TOKEN_ADDITION + addition, source_code)
        if token_class is None and '?' in source_code:
            token_class = _swift_token
        return _swift_tokens(
            pattern, token_class, source_code, 0, len(source_code))


def _swift_tokens(pattern, token_class, source, start, end):
    for is_literal, span_start, span_end in literal_spans(source, start, end):
        if not is_literal:
            yield from tokens_in_span(
                pattern, source, span_start, span_end, token_class)
        elif source.startswith('/', span_start) or source.find(
                '\\', span_start, span_end) < 0:
            yield source[span_start:span_end]
        else:
            # Literal text stays whole. An interpolation's parentheses are
            # code tokens, so brackets stay balanced for the scanners that
            # track them; the pieces still join into the literal.
            for is_code, part_start, part_end in string_parts(
                    source, span_start, span_end):
                if is_code:
                    yield from _swift_tokens(
                        pattern, token_class, source, part_start, part_end)
                elif part_start < part_end:
                    yield source[part_start:part_end]

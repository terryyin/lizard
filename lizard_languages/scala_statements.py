'''
The ends of sibling Scala statements, for the nesting extensions
'''
import re
from .scala_states import _CONDITION_KEYWORDS, _CONTINUES_AT_LINE_END

# No operand starts with one of these. At the start of a line, it starts a
# statement, unless the code before it is not complete.
_STATEMENT_KEYWORDS = frozenset((
    'if', 'for', 'while', 'try', 'return', 'throw', 'val', 'var', 'def', 'lazy', 'implicit',
    'private', 'protected', 'override', 'final', 'sealed', 'abstract', 'class', 'object', 'trait'))
# The last character of a token that can end a statement. After any other
# symbol, the statement can continue.
_CAN_END = re.compile(r'''[\w$`"')\]}?]$''')
# After any other token, a keyword can be the start of a longer name.
_AFTER_KEYWORD = re.compile(r'[^\S\x85]|[(\[{/;]')
# An element, a comment or an instruction of XML starts with one of these.
_AFTER_XML_BRACKET = re.compile(r'[^\W\d]|[!?]')
# The end of a string with a `$` depends on whether an interpolator is directly
# before it. The tokenizer takes each word for one, but a keyword, `end` and a
# name in backticks are none. A symbol can be the end of a name such as `s_+`,
# which the tokenizer does not take for one.
_NO_INTERPOLATORS = frozenset((
    'abstract', 'case', 'catch', 'class', 'def', 'do', 'else', 'end', 'enum', 'export', 'extends', 'false', 'final',
    'finally', 'for', 'forSome', 'given', 'if', 'implicit', 'import', 'lazy', 'macro', 'match', 'new', 'null',
    'object', 'override', 'package', 'private', 'protected', 'return', 'sealed', 'super', 'then', 'this', 'throw',
    'trait', 'true', 'try', 'type', 'val', 'var', 'while', 'with', 'yield', '_'))
_WORD_OR_BRACKET_END = re.compile(r'[\w$()\[\]{},;]$')
# The head of a lambda on one line, with spaces and comments. The compiler also
# starts a line at a form feed, and any other token can hide a line break.
_LAMBDA_HEAD = re.compile(r'[\w$]+|[(),:]|=>|\u21d2')
_SPACE = re.compile(r'[^\S\n\f]+|/[*/][^\n\f]*')
_ARROWS = ('=>', '\u21d2')
_OPENERS = frozenset('([{')
_CLOSERS = frozenset(')]}')


class StatementStart(str):
    """A keyword that starts a statement. The line break before it ends the
    statement before it."""


class StatementEnds:  # pylint: disable=R0903
    """Tells a nesting extension where a line break ends a statement."""

    # Whether a statement ends before the token that read() passes on.
    before_token = False

    def read(self, tokens):
        for token in tokens:
            self.before_token = isinstance(token, StatementStart)
            yield token


class SiblingStatements:
    """Marks the keywords that start a statement directly in braces.

    Only a keyword with the indentation of the first line in the braces
    ends the statement before it. Before any other line, the statement
    stays open, because the line can belong to it.

    This reads the tokens of the source, with spaces and comments, so the
    marks do not depend on what the extensions do with the tokens."""

    def __init__(self):
        self._scopes = [_Scope('{')]
        # The top level has no indentation, even if its first line has.
        self._scopes[0].indent = ''
        self._previous = '{'  # The last token that is no space or comment.
        self._in_head = False
        self._starts_line = True
        self._indent = ''  # The leading spaces of the current line.
        self._reads_indent = True
        # The braces with only the head of a lambda so far on their line.
        self._lambda_braces = None

    def mark(self, tokens):
        tokens = iter(tokens)
        before = ''
        token = next(tokens, None)
        while token is not None:
            following = None
            if self._hides_code(before, token):
                # A hidden bracket would also change the scope of the code after it.
                yield token
                yield from tokens
                return
            if token.isspace() or token.startswith(('//', '/*')):
                self._read_space(token)
            else:
                # A token of another type can have data of its own.
                if type(token) is str and self._can_start_statement(token):
                    following = next(tokens, None)
                    if following is not None and _AFTER_KEYWORD.match(following):
                        token = StatementStart(token)
                self._read_code(token)
            yield token
            before = token
            token = next(tokens, None) if following is None else following

    def _read_space(self, token):
        """Follow the start of the line and its indentation."""
        if token == '\n':
            if self._lambda_braces is self._scopes[-1]:
                self._lambda_braces.has_lambda_head = self._previous in _ARROWS
            self._lambda_braces = None
            self._starts_line = self._reads_indent = True
            self._indent = ''
            return
        if not _SPACE.fullmatch(token):
            self._lambda_braces = None
        if token.isspace():
            if self._reads_indent:
                self._indent += token
            return
        self._reads_indent = False
        if '\n' in token and token.startswith('/*'):
            last_line = token.rpartition('\n')[2]
            self._indent = last_line[:-len(last_line.lstrip())]
            self._starts_line = True

    def _can_start_statement(self, token):
        """Whether the token starts a statement, if it is a whole word."""
        scope = self._scopes[-1]
        return (
            self._starts_line and token in _STATEMENT_KEYWORDS and scope.indent == self._indent
            and scope.has_statements and not self._in_head
            and _CAN_END.search(self._previous) and self._previous not in _CONTINUES_AT_LINE_END
            # The line can be a guard or part of the body of a case.
            and not scope.has_guards
            # It can be the end of a do-while.
            and not (token == 'while' and scope.has_do))

    def _read_code(self, token):
        scope = self._scopes[-1]
        previous = self._previous
        if self._starts_line and scope.indent is None:
            scope.indent = self._indent
            if previous != '{' and not scope.has_lambda_head:
                # The compiler can use the indentation of the code outside.
                # A later line in the braces can then belong to this code.
                scope.has_statements = False
        if isinstance(token, StatementStart) or token == ';':
            scope.has_for = False
        self._in_head = False
        if previous == 'case' and token not in ('class', 'object') or scope.has_for and (
                token == '\u2190' or token == '-' and previous == '<'):
            scope.has_guards = True
        if token in _CONDITION_KEYWORDS or not _LAMBDA_HEAD.fullmatch(token):
            self._lambda_braces = None
        if token in _OPENERS:
            self._scopes.append(_Scope(token, previous, scope))
            if token == '{':
                self._lambda_braces = self._scopes[-1]
        elif token in _CLOSERS:
            if len(self._scopes) > 1:
                self._in_head = self._scopes.pop().is_head
        elif token in _CONDITION_KEYWORDS:
            scope.has_for = scope.has_for or token == 'for'
            # The keyword of an end marker has no condition.
            self._in_head = previous != 'end' or self._starts_line
        elif token == 'do':
            scope.has_do = True
        self._previous = token
        self._starts_line = self._reads_indent = False

    def _hides_code(self, before, token):
        """Whether the tokens can differ from the code. A symbol such as 'a
        hides everything up to the next apostrophe, a string can end at a
        wrong quote, and XML text can look like code. Scala takes the control
        character U+0085 for a letter, but the tokenizer for a space."""
        if token.startswith("'"):
            return len(token) > 3 and token[1] != '\\' and token[-1] == "'"
        if token.startswith('"'):
            return '$' in token and (
                self._previous in _NO_INTERPOLATORS or not _WORD_OR_BRACKET_END.search(self._previous))
        return before == '<' and _AFTER_XML_BRACKET.match(token) or '\x85' in token and token.isspace()


class _Scope:  # pylint: disable=R0903
    """The code in a pair of brackets."""

    __slots__ = (
        'is_head', 'in_parentheses', 'has_statements', 'has_guards', 'has_do', 'has_for',
        'has_lambda_head', 'indent')

    def __init__(self, bracket, previous=None, outer=None):
        # The condition or the generators of a structure.
        self.is_head = previous in _CONDITION_KEYWORDS
        self.in_parentheses = bracket == '(' or outer is not None and outer.in_parentheses
        self.has_statements = not self.is_head and not self.in_parentheses
        self.has_guards = self.has_do = self.has_for = self.has_lambda_head = False
        # The indentation of the first line, once it has started.
        self.indent = None

'''
The ends of sibling Scala statements, for the nesting extensions
'''
import re
from copy import copy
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


class SiblingStatements:
    """Finds where a line break ends a statement directly in braces.

    Only a keyword with the indentation of the first line in the braces
    ends the statement before it. Before any other line, the statement
    stays open, because the line can belong to it."""

    # Whether a statement ends before the token that read() passes on.
    before_token = False

    def __init__(self, lines):
        self._lines = lines

    def read(self, tokens):
        lines = self._lines
        scopes = [_Scope('{')]
        # The top level has no indentation, even if its first line has.
        scopes[0].indent = ''
        line = 0
        previous = '{'
        in_head = False
        tokens = iter(tokens)
        for token in tokens:
            # An extension that reads ahead moves the lines away from this token.
            if token is not lines.passed_on or lines.has_letter_as_space:
                yield token
                break
            scope = scopes[-1]
            starts_line = lines.line != line
            if starts_line:
                line = lines.line
                if scope.indent is None:
                    scope.indent = lines.indent
                    if previous != '{' and not scope.has_lambda_head:
                        # The compiler can use the indentation of the code outside.
                        # A later line in the braces can then belong to this code.
                        scope.has_statements = False
                elif token in _STATEMENT_KEYWORDS and scope.indent == lines.indent:
                    self.before_token = (
                        scope.has_statements and not in_head
                        and _CAN_END.search(previous) and previous not in _CONTINUES_AT_LINE_END
                        # The line can be a guard or part of the body of a case.
                        and not scope.has_guards
                        # It can be the end of a do-while.
                        and not (token == 'while' and scope.has_do)
                        and _AFTER_KEYWORD.match(next(copy(lines.following), '\n')))
            yield token
            # The next token has to be a new one, also if it is equal.
            lines.passed_on = None
            if self.before_token or token == ';':
                scope.has_for = False
            self.before_token = in_head = False
            if self._hides_code(previous, token):
                # A hidden bracket would also change the scope of the code after it.
                break
            if previous == 'case' and token not in ('class', 'object') or scope.has_for and (
                    token == '\u2190' or token == '-' and previous == '<'):
                scope.has_guards = True
            if token in _OPENERS:
                scopes.append(_Scope(token, previous, scope))
                scopes[-1].has_lambda_head = token == '{' and self._is_lambda_head()
            elif token in _CLOSERS:
                if len(scopes) > 1:
                    in_head = scopes.pop().is_head
            elif token in _CONDITION_KEYWORDS:
                scope.has_for = scope.has_for or token == 'for'
                # The keyword of an end marker has no condition.
                in_head = previous != 'end' or starts_line
            elif token == 'do':
                scope.has_do = True
            previous = token
        yield from tokens

    def _is_lambda_head(self):
        """Whether the rest of the line is only the head of a lambda."""
        previous = None
        depth = 0
        for token in copy(self._lines.following):
            if token == '\n':
                return previous in _ARROWS and depth == 0
            if not _SPACE.fullmatch(token):
                if token in _CONDITION_KEYWORDS or not _LAMBDA_HEAD.fullmatch(token):
                    return False
                depth += (token == '(') - (token == ')')
                previous = token
        return False

    def _hides_code(self, previous, token):
        """Whether the tokens can differ from the code. A symbol such as 'a
        hides everything up to the next apostrophe, a string can end at a
        wrong quote, and XML text can look like code."""
        if token[0] == "'":
            return len(token) > 3 and token[1] != '\\' and token[-1] == "'"
        if token[0] == '"':
            return '$' in token and (
                previous in _NO_INTERPOLATORS or not _WORD_OR_BRACKET_END.search(previous))
        return token == '<' and _AFTER_XML_BRACKET.match(next(copy(self._lines.following), '\n'))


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

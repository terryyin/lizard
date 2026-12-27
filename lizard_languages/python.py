''' Language parser for Python '''

from .code_reader import CodeReader, MemberName
from .script_language import ScriptLanguageMixIn
from .python_structure import PythonIndents, PythonStates, count_spaces
from .python_tokens import FStringExpressionToken, FStringLiteralToken, PrefixedStringToken, \
    generate_tokens as generate_python_tokens


class PythonReader(CodeReader, ScriptLanguageMixIn):

    ext = ['py']
    language_names = ['python']

    # Separated condition categories
    _control_flow_keywords = {'if', 'elif', 'for', 'while', 'except', 'finally'}
    _logical_operators = {'and', 'or'}
    _case_keywords = set()  # Python uses if/elif, not case
    _ternary_operators = set()  # Python uses 'x if c else y' syntax, not ?

    # Tokens that, when immediately following 'case' or 'match' at line start,
    # indicate a variable rather than a soft keyword.
    # '.' → attribute access (case.value, match.group)
    # '=' → assignment (case = 5)
    # ':' → annotated assignment (case: int = 5)
    # ',' → tuple unpacking (case, other = 1, 2)
    # compound assignments (case += 1, etc.)
    # '(' and '[' require deeper lookahead (see _soft_keyword_lookahead) to
    # distinguish pattern starters ('case (x, y):') from function calls
    # ('case(x)') and subscripts ('case[0]').
    _SOFT_KW_VARIABLE_NEXT = frozenset((
        '=', '.', ':', ',',
        '+=', '-=', '*=', '/=', '%=',
        '//=', '**=', '&=', '|=', '^=', '<<=', '>>=', ':=',
    ))

    # Tokens preceding a triple-quoted operand rather than a standalone string.
    _EXPRESSION_PRECEDING_TOKENS = frozenset((
        '=', '+=', '-=', '*=', '/=', '%=', '//=', '**=', '&=', '|=', '^=',
        '<<=', '>>=', '(', 'return', ',', '[', '+', '-', '*', '/', '//', '%',
    ))

    def __init__(self, context):
        super(PythonReader, self).__init__(context)
        self.parallel_states = [PythonStates(context, self)]
        self._last_meaningful_token = None  # Track the last meaningful token
        self._token_before_last = None  # and the one before it, for a string prefix
        self._keyword_case = False   # set by _soft_keyword_lookahead: True when 'case' is a soft keyword
        self._keyword_match = False  # set by _soft_keyword_lookahead: True when 'match' is a soft keyword

    @staticmethod
    def generate_tokens(source_code, addition='', token_class=None):
        return generate_python_tokens(source_code, addition, token_class)

    def process_token(self, token):
        """Process triple-quoted strings used as comments, and Python soft keywords.

        Triple-quoted strings that are not docstrings (i.e., not immediately
        after function definitions) should be treated like comments and not
        counted in NLOC, but only if they appear to be standalone statements
        rather than part of assignments or other expressions.

        'case' used as a soft keyword adds +1 to cyclomatic complexity.
        The keyword-vs-variable distinction is made in _soft_keyword_lookahead
        (called from preprocess) and stored in self._keyword_case before this
        method is invoked.  'match' itself adds no complexity for regular CCN;
        the --modified extension adds +1 for the block via self._keyword_match.

        Returns:
            bool: True if the token was handled specially, False otherwise
        """
        # --- Soft keyword: case ---
        # _keyword_case is pre-set by _soft_keyword_lookahead in preprocess().
        if token == 'case' and self._keyword_case and not isinstance(token, MemberName):
            self.context.add_condition()

        # --- Triple-quoted string comment suppression ---
        if token.startswith(('"""', "'''")) and len(token) >= 6 \
                and not isinstance(token, FStringExpressionToken):
            # Check if this is likely a standalone comment (not a docstring)
            # Docstrings are handled separately in _state_first_line
            current_state = self.parallel_states[0]._state

            # If we're not in the first line state, check if this is a standalone string
            if current_state != current_state.__self__._state_first_line:
                # Check if the immediate previous meaningful token suggests this is part of an expression
                # A prefixed string (f"""...""") arrives as the prefix and then the string:
                # what decides is the token before the prefix.
                preceding = self._last_meaningful_token
                if isinstance(token, PrefixedStringToken):
                    preceding = self._token_before_last
                is_part_of_expression = preceding in self._EXPRESSION_PRECEDING_TOKENS or \
                    isinstance(token, FStringLiteralToken)

                # Only treat as comment if it's NOT part of an expression
                if not is_part_of_expression:
                    # Subtract the NLOC contribution of this triple-quoted string
                    self.context.add_nloc(-(token.count('\n') + 1))

        # Update last meaningful token (ignore whitespace and newlines)
        if not token.isspace():
            self._token_before_last = self._last_meaningful_token
            self._last_meaningful_token = token

        return False  # Continue with normal processing

    def _soft_keyword_lookahead(self, tokens):
        at_line_start = True
        tokens = iter(tokens)
        for token in tokens:
            if token.isspace():
                if ((token == '\n' or '\r' in token) and
                        not isinstance(token, FStringExpressionToken) and
                        not getattr(token, 'is_continuation', False)):
                    at_line_start = True
                yield token
                continue
            if token in ('case', 'match'):
                if at_line_start:
                    is_keyword, header = self._read_soft_keyword_header(tokens)
                    self._keyword_case = is_keyword and token == 'case'
                    self._keyword_match = is_keyword and token == 'match'
                    yield MemberName(token) if token == 'case' and not is_keyword else token
                    self._keyword_case = self._keyword_match = False
                    for part in header:
                        yield MemberName(part) if part == 'case' else part
                    at_line_start = bool(header and (
                        header[-1].isspace() and ('\n' in header[-1] or '\r' in header[-1])))
                    continue
                if token == 'case':
                    token = MemberName(token)
            at_line_start = False
            yield token

    def _read_soft_keyword_header(self, tokens):
        """Recognize a suite colon at the end of a match or case header."""
        header = []
        depth = 0
        started = continued = False
        for token in tokens:
            header.append(token)
            if isinstance(token, FStringExpressionToken):
                continue
            if token in ('\\', '\\\n'):
                # The older lexer splits a CRLF join into three tokens.
                continued = token == '\\'
                continue
            if token.isspace() or token.startswith('#'):
                if '\n' in token or '\r' in token:
                    if not continued and depth == 0:
                        break
                    if '\n' in token:
                        continued = False
                continue
            continued = False
            if not started and token in self._SOFT_KW_VARIABLE_NEXT:
                break
            started = True
            if token in ('(', '[', '{'):
                depth += 1
            elif token in (')', ']', '}'):
                depth -= 1
            elif depth == 0 and token in (':', ';'):
                return token == ':', header
        return False, header

    def preprocess(self, tokens):
        states = self.parallel_states[0]
        indents = PythonIndents(self.context)
        current_leading_spaces = 0
        reading_leading_space = self.is_statement_line = True
        comment_lines = []
        for token in self._soft_keyword_lookahead(tokens):
            if token != '\n':
                if reading_leading_space:
                    if token.isspace():
                        current_leading_spaces += count_spaces(token)
                    else:
                        reading_leading_space = False
                        if token.startswith('#'):
                            comment_lines.append((current_leading_spaces, token))
                            continue
                        current_function = self.context.current_function
                        if (current_function.name == '*global*' or
                                (current_function.long_name.endswith(')') and
                                 not states.reading_return_annotation)):
                            yield from indents.place_comments(comment_lines, current_leading_spaces)
                            indents.set_nesting(current_leading_spaces, token)
            else:
                # Delimiters and interpolations continue the same statement.
                self.is_statement_line = (not isinstance(token, FStringExpressionToken)
                                          and not getattr(token, 'is_continuation', False))
                reading_leading_space = self.is_statement_line
                if states.inline_suite and self.is_statement_line:
                    states.end_inline_line()
                    reading_leading_space = not states.inline_suite
                current_leading_spaces = 0
            if not token.isspace() or token == '\n':
                yield token
        if states.inline_suite:
            states.end_inline_line()
        yield from indents.place_comments(comment_lines, 0)
        indents.reset()

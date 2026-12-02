'''
Language parser for GDSCript
'''
from .python import PythonReader, PythonStates
from .python_tokens import FStringExpressionToken, FStringLiteralToken, generate_tokens


class GDScriptReader(PythonReader):
    # pylint: disable=R0903

    ext = ['gd']
    language_names = ['GDScript']

    # Separated condition categories
    _control_flow_keywords = {'if', 'elif', 'for', 'while', 'catch', 'do'}
    _logical_operators = {'&&', '||', 'and', 'or'}
    _case_keywords = {'case'}
    _ternary_operators = {'?'}

    @staticmethod
    def generate_tokens(source_code, addition='', token_class=None):
        return generate_tokens(source_code, addition, token_class, interpolate=False)

    def __init__(self, context):
        super(GDScriptReader, self).__init__(context)
        self.parallel_states = [GDScriptStates(context, self)]

    def _soft_keyword_lookahead(self, tokens):
        """Wrap the token stream to pre-detect GDScript soft keywords.

        Yields tokens in the original order.  Before yielding 'case' or
        'match' at the start of a statement, reads ahead to the next
        non-whitespace token and sets self._keyword_case / self._keyword_match
        so that downstream consumers (extensions and process_token) can read
        the flag when they receive that token.

        Detection rules (applied in order):
        - If the next non-whitespace token is in _SOFT_KW_VARIABLE_NEXT
          ('=', '.', ':', ',', compound assignments) → variable.
        - If the next non-whitespace token is '(' or '[', scan forward
          tracking bracket depth across all bracket types; if a ':' at
          depth 0 is found before end-of-statement → keyword (case pattern
          or match subject with optional guard), otherwise → variable
          (function call or subscript).
        - Any other following token → keyword.
        """
        at_line_start = True
        tokens_iter = iter(tokens)
        for token in tokens_iter:
            if token == '\n':
                at_line_start = True
                yield token
            elif token.isspace():
                yield token
            elif (at_line_start and token in ('case', 'match')
                  and not isinstance(token, FStringExpressionToken)):
                # Buffer this token; peek at next non-whitespace.
                lookahead = []
                next_real = None
                for t in tokens_iter:
                    lookahead.append(t)
                    if t != '\n' and not t.isspace():
                        next_real = t
                        break
                if next_real in self._SOFT_KW_VARIABLE_NEXT:
                    is_keyword = False
                elif next_real in ('(', '['):
                    # '(' and '[' are valid pattern starters in match/case
                    # ('case (x, y):' / 'case [0]:') but also appear in
                    # function calls ('case(x)') and subscripts ('case[0]').
                    # Disambiguate by scanning past the balanced bracket group
                    # and checking whether a ':' at depth 0 follows — that
                    # colon is the one that opens the case suite.  Guards
                    # ('case (x, y) if cond:') are handled naturally because
                    # the scan continues until it finds the ':'.
                    is_keyword = False
                    depth = 1  # the opening bracket is already in lookahead
                    for t in tokens_iter:
                        lookahead.append(t)
                        if isinstance(t, (FStringExpressionToken, FStringLiteralToken)):
                            # A string's fields do not delimit the statement.
                            continue
                        if t in ('(', '[', '{'):
                            depth += 1
                        elif t in (')', ']', '}'):
                            depth -= 1
                        elif t == ':' and depth == 0:
                            is_keyword = True
                            break
                        elif t == '\n' and depth == 0:
                            break  # end of statement — no pattern colon found
                else:
                    is_keyword = True
                if token == 'case':
                    self._keyword_case = is_keyword
                else:
                    self._keyword_match = is_keyword
                at_line_start = False
                yield token
                yield from lookahead
            else:
                # Not a soft keyword at line start — clear stale flags.
                if token == 'case':
                    self._keyword_case = False
                elif token == 'match':
                    self._keyword_match = False
                at_line_start = False
                yield token


class GDScriptStates(PythonStates):  # pylint: disable=R0903
    def _state_global(self, token):
        if token == 'func':
            self._state = self._function

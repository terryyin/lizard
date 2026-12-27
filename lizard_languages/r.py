'''
Language parser for R
'''

from collections import deque

from .code_reader import CodeReader, CodeStateMachine
from .r_declaration import MAX_RECENT_TOKENS, RDeclarationMixin, is_r_identifier_token
from .script_language import ScriptLanguageMixIn


class RReader(CodeReader, ScriptLanguageMixIn):
    """R language reader for parsing R code and calculating complexity metrics."""

    ext = ['r', 'R']
    language_names = ['r', 'R']
    keeps_spaces = True

    # Separated condition categories
    _control_flow_keywords = {'if', 'else if', 'for', 'while', 'repeat', 'switch',
                              'tryCatch', 'try', 'ifelse'}  # ifelse is a vectorized control function
    # R has both short-circuit (&&, ||) and element-wise (&, |) operators
    # Both types count toward CCN as they represent conditional logic (vectorized or not)
    # Users can use -Enonstrict to exclude logical operators if desired
    _logical_operators = {'&&', '||', '&', '|'}
    _case_keywords = set()
    _ternary_operators = set()

    branch_headers = ('if', 'while', 'for')

    @staticmethod
    def ends_branch(previous, token):
        return (token != 'else' and previous not in ('if', 'while', 'for', 'else', 'repeat')
                and (is_r_identifier_token(previous) or previous in (')', ']', '}')
                     or previous[-1] in '"\'`'))

    def __init__(self, context):
        super(RReader, self).__init__(context)
        self.parallel_states = [RStates(context)]

    @property
    def previous_code_token(self):
        return self.parallel_states[0].previous_code_token

    def preprocess(self, tokens):
        """Offer each token to the function body that it may end, before
        any counter charges it. The states never see a line break."""
        states = self.parallel_states[0]
        for token in tokens:
            if states.can_end and (token == '\n' or not token.isspace() and token[0] != '#'):
                states.end_bodies_before(token)
            yield token
        # Before an extension ends the current function itself.
        states.statemachine_before_return()

    @staticmethod
    def generate_tokens(source_code, addition='', token_class=None):
        """Generate tokens for R code with R-specific patterns."""
        # R-specific token patterns. The raw-string alternative is one token
        # and must precede generic strings, which stop at the first quote.
        r_patterns = (
            r"""|[rR](?P<rq>["'])(?P<rd>-*)(?:\(.*?\)|\[.*?\]|\{.*?\}|\|.*?\|)(?P=rd)(?P=rq)"""
            r"|`(?:\\.|[^`\\])*`"  # Backtick-quoted identifiers
            r"|<-"          # Assignment operator <-
            r"|->"          # Assignment operator ->
            # %% and special operators like %in%, %*%, %>%, %,%, etc. Those with
            # `|` or `&` stay in pieces, and their last % starts no operator.
            r"|%(?<![|&]%)[^\s%|&\"'`]*%"
            r"|\.\.\."      # Ellipsis for variable arguments
            r"|:::"         # Internal namespace operator (must come before ::)
            r"|::"          # Namespace operator
        )

        return ScriptLanguageMixIn.generate_common_tokens(
            source_code,
            r_patterns + addition,
            token_class
        )


_OPENING_BRACKETS = frozenset('([{')
_CLOSING_BRACKETS = frozenset(')]}')
_BODY_ENDS = _CLOSING_BRACKETS.union(',;')
_DECLARATIONS = frozenset(('function', '\\'))
_KEYWORDS = frozenset(('function', 'if', 'else'))
_HEADERS = _DECLARATIONS.union(RReader.branch_headers)
# The body states only record the other tokens.
_STRUCTURE_TOKENS = _OPENING_BRACKETS | _CLOSING_BRACKETS | _DECLARATIONS | _KEYWORDS


class _Body:
    """The body of a function that is still open."""

    def __init__(self, function, depth, names, forgive):
        self.function = function
        self.depth = depth          # Number of brackets open around the function
        self.names = names          # Other names of the function: `a <- b <- function`
        self.forgive = forgive      # The waiting directive of the enclosing function
        self.has_braces = False    # Whether the body starts with a brace that is still open
        self.open_ifs = 0           # `if`s outside brackets that can take an `else`


class RStates(RDeclarationMixin, CodeStateMachine):
    """State machine for parsing R function definitions and complexity."""

    def __init__(self, context):
        super(RStates, self).__init__(context)
        self.recent_tokens = deque(maxlen=MAX_RECENT_TOKENS)  # With their lines, to find function names
        self.can_end = False  # Whether the next token may be outside the innermost body
        self._bodies = []  # Innermost last
        self._brackets = []  # The open ones. 'header' stands for the '(' of a header.
        self._closed_header = False  # Whether the last closed bracket was a header
        self._line_ended = False  # Only an `else` continues the statement of the last line
        self._parameter_depth = 0
        self._parameter_tokens = []

    @property
    def previous_code_token(self):
        """A name such as `is.function` comes in pieces: its last one keeps the dot."""
        tokens = reversed(self.recent_tokens)
        for token, line in tokens:
            if not token.isspace():
                in_name = is_r_identifier_token(token) and next(tokens, None) == ('.', line)
                return '.' + token if in_name else token
        return None

    def _state_global(self, token):
        """Global state - looking for function definitions."""
        if token not in _STRUCTURE_TOKENS or self.last_token == '.' and self._ends_name(token):
            self._record_recent_token(token)
            return
        self._follow_brackets(token)
        self._record_recent_token(token)
        if token in _DECLARATIONS:
            self._start_declaration(allow_anonymous=True)

    def _ends_name(self, token):
        """Whether the keyword is the last piece of a name such as `is.function`."""
        return (token in _KEYWORDS and bool(self.recent_tokens)
                and self.recent_tokens[-1] == ('.', self.context.current_line))

    def _follow_brackets(self, token):
        if token == '(':
            previous = self.last_token
            if previous in _HEADERS or previous is not None and previous.isspace():
                previous = self.previous_code_token
            self._brackets.append('header' if previous in _HEADERS else token)
        elif token in _OPENING_BRACKETS:
            self._brackets.append(token)
        elif token in _CLOSING_BRACKETS and self._brackets:
            self._closed_header = self._brackets.pop() == 'header'

    def _start_body(self, token):
        """The first token of the body tells how it ends."""
        if not token.isspace():
            self._bodies[-1].has_braces = token == '{'
            self.can_end = token != '{'
            self._state = self._function_body
        self._function_body(token)

    def _function_body(self, token):
        """In function body - track where it ends and nested functions.

        The framework counts the conditions."""
        if token not in _STRUCTURE_TOKENS or self.last_token == '.' and self._ends_name(token):
            self.recent_tokens.append((token, self.context.current_line))
            return
        self._follow_brackets(token)
        self._record_recent_token(token)
        body = self._bodies[-1]
        if len(self._brackets) == body.depth:
            if token == '}' and body.has_braces:
                body.has_braces = False
                self.can_end = True
                self._state = self._check_right_assignment
            elif token == 'if':
                body.open_ifs += 1
            elif token == 'else':
                body.open_ifs -= 1
        # A function without a name belongs to the one around it.
        if token in _DECLARATIONS:
            self._start_declaration(allow_anonymous=False)

    def _open_body(self, other_names):
        """The enclosing function keeps the directive that waits for its end."""
        waiting = None
        if self._bodies:
            waiting, self.context.forgive = self.context.forgive, False
        self._bodies.append(_Body(self.context.current_function, len(self._brackets), other_names, waiting))
        self.can_end = False

    def end_bodies_before(self, token):
        """End the bodies that `token`, a line break or code, is not part of."""
        while self.can_end and self._ends_body(token):
            self._end_function()
        if token != '\n':
            self._line_ended = False

    def _ends_body(self, token):
        body = self._bodies[-1]
        if len(self._brackets) > body.depth:
            return False
        if token == '\n':
            # Inside parentheses, a line break is a space.
            if self._brackets and self._brackets[-1] != '{':
                return False
            previous = self.previous_code_token
            # A header needs a body, also on the next line. Without a recent
            # code token, an earlier line break has decided.
            if (previous is None or previous in _HEADERS
                    or previous == ')' and self._closed_header
                    or not RReader.ends_branch(previous, token)):
                return False
            # Outside braces, an `else` cannot start a line.
            self._line_ended = body.open_ifs > 0 and bool(self._brackets)
            return not self._line_ended
        if token == 'else' and not self._ends_name(token):
            return not body.open_ifs
        return self._line_ended or token in _BODY_ENDS

    def _end_function(self):
        """End the innermost function, once for each of its names."""
        body = self._bodies.pop()
        function = body.function
        # After a generated-code marker, -Eoutside has ended the innermost one.
        if self._state in (self._function_params, self._read_params) and self.context.current_function is function:
            self.fold_into_enclosing_function()  # It is a name, or the file ends in the declaration.
            body.names = ()
        else:
            self.context.end_of_function()
        for name in body.names:
            self.context.push_new_function(name)
            self.context.current_function.cyclomatic_complexity = function.cyclomatic_complexity
            self.context.current_function.start_line = function.start_line
            self.context.current_function.end_line = function.end_line
            self.context.end_of_function()
        self._state = self._state_global
        self.can_end = False
        if self._bodies:
            self._state = self._function_body
            self.can_end = not self._bodies[-1].has_braces
            self.context.forgive = body.forgive
            self.context.current_function.end_line = function.end_line

    def _check_right_assignment(self, token):
        """After the closing brace: `->` names the function, and another
        operator continues its body."""
        if token == '->':
            self.can_end = False
            self._state = self._read_right_assignment_name
        elif not token.isspace():
            self._state = self._function_body
            self._function_body(token)

    def _read_right_assignment_name(self, token):
        """Read the function name after right assignment operator."""
        if token.isspace():
            return
        if is_r_identifier_token(token):
            self.context.current_function.name = token
            self._end_function()
        else:
            self._end_function()
            self._state(token)

    def statemachine_before_return(self):
        """Called when processing is complete - end any open functions."""
        while self._bodies:
            self._end_function()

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
    functions_end_without_token = True

    # Separated condition categories
    _control_flow_keywords = {'if', 'else if', 'for', 'while', 'repeat', 'switch',
                              'tryCatch', 'try', 'ifelse'}  # ifelse is a vectorized control function
    # R has both short-circuit (&&, ||) and element-wise (&, |) operators
    # Both types count toward CCN as they represent conditional logic (vectorized or not)
    # Users can use -Enonstrict to exclude logical operators if desired
    # `x %||% y` is null coalescing: `if (is.null(x)) y else x`
    _logical_operators = {'&&', '||', '&', '|', '%||%'}
    _case_keywords = set()
    _ternary_operators = set()

    branch_headers = ('if', 'while', 'for')

    @staticmethod
    def ends_branch(previous, token):
        return (token != 'else' and previous not in ('if', 'while', 'for', 'else', 'repeat')
                and RReader.ends_operand(previous))

    @staticmethod
    def ends_operand(token):
        return (is_r_identifier_token(token) or token in (')', ']', '}')
                or token[-1] in '"\'`')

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
            # The end of a name with a keyword, as in is.function
            r"|\.\.*(?:if|else|for|while|repeat|function)\b[\w.]*"
            r"""|[rR](?P<rq>["'])(?P<rd>-*)(?:\(.*?\)|\[.*?\]|\{.*?\}|\|.*?\|)(?P=rd)(?P=rq)"""
            r"|`(?:\\.|[^`\\])*`"  # Backtick-quoted identifiers
            r"|<-"          # Assignment operator <-
            r"|->"          # Assignment operator ->
            r"|%[^%\n]*%"  # Special operators: %%, %in%, %>%, %||% and any other %text%
            r"|\|>"        # Pipe
            r"|\.\.\."      # Ellipsis for variable arguments
            r"|:::"         # Internal namespace operator (must come before ::)
            r"|::"          # Namespace operator
            # The start of a name with a keyword, as in else.expr
            r"|if\.[\w.]*|else\.[\w.]*|for\.[\w.]*|while\.[\w.]*|repeat\.[\w.]*|function\.[\w.]*"
        )
        # Most tokens are blanks and names, so they come before the common patterns.
        frequent_patterns = r"|[^\S\n]+|[\n(),{}]|[^\W\d]\w*"

        return ScriptLanguageMixIn.generate_common_tokens(
            source_code,
            r_patterns + addition + frequent_patterns,
            token_class
        )


_OPENING_BRACKETS = frozenset('([{')
_CLOSING_BRACKETS = frozenset(')]}')
_BODY_ENDS = _CLOSING_BRACKETS.union(',;')
_DECLARATIONS = frozenset(('function', '\\'))
# A line break after the backslash of a lambda is part of its token.
_HEADERS = _DECLARATIONS.union(RReader.branch_headers, ('\\\n',))
# The body states only record the other tokens.
_STRUCTURE_TOKENS = _OPENING_BRACKETS | _CLOSING_BRACKETS | _DECLARATIONS | {'if', 'else'}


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
        # After a number and an `else` in one token, `1Lelse`: the body with
        # the `if`, or True when that `if` is not in a body.
        self._after_else = None
        self._parameter_depth = 0
        self._parameter_tokens = []

    @property
    def previous_code_token(self):
        return next((token for token, _ in reversed(self.recent_tokens) if not token.isspace()), None)

    def _state_global(self, token):
        """Global state - looking for function definitions."""
        if token not in _STRUCTURE_TOKENS:
            self._record_recent_token(token)
            return
        self._follow_brackets(token)
        self._record_recent_token(token)
        if token in _DECLARATIONS:
            self._start_declaration(allow_anonymous=True)

    def _follow_brackets(self, token):
        if token == '(':
            previous = self.last_token
            if previous is not None and previous.isspace():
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
            self._find_else_after_number(token)
            self._state = self._function_body
        self._function_body(token)

    def _function_body(self, token):
        """In function body - track where it ends and nested functions.

        The framework counts the conditions."""
        if token not in _STRUCTURE_TOKENS:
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
        if token != '\n' or not self.can_end:
            self._line_ended = False
            self._after_else = None
        if token != '\n' and self.can_end:
            self._find_else_after_number(token)

    def _find_else_after_number(self, token):
        """The `else` in `1Lelse` ends the bodies inside its `if`."""
        if token.endswith('else') and self._starts_with_digit(token):
            body = next((body for body in reversed(self._bodies)
                         if body.open_ifs and body.depth == len(self._brackets)), None)
            if body:
                body.open_ifs -= 1
            self._after_else = body or True

    def _ends_body(self, token):
        body = self._bodies[-1]
        if len(self._brackets) > body.depth:
            return False
        if self._after_else:
            return body is not self._after_else
        if token in ('\n', '?'):
            # Comment lines must not push out the last code token.
            while self.recent_tokens[-1][0].isspace():
                self.recent_tokens.pop()
            previous = self.recent_tokens[-1][0]
            # A header needs a body, also on the next line.
            if (previous in _HEADERS or previous == ')' and self._closed_header
                    or not RReader.ends_branch(previous, token)):
                return False
            if token == '?':  # It binds weaker than a function.
                return True
            # Inside parentheses, a line break is a space.
            if self._brackets and self._brackets[-1] != '{':
                return False
            # Outside braces, an `else` cannot start a line.
            self._line_ended = body.open_ifs > 0 and bool(self._brackets)
            return not self._line_ended
        if token == 'else':
            return not body.open_ifs
        return self._line_ended or token in _BODY_ENDS

    def _end_function(self):
        """End the innermost function, once for each of its names."""
        body = self._bodies.pop()
        if self._state in (self._function_params, self._read_params):
            self.fold_into_enclosing_function()  # The file ends in the declaration.
            body.names = ()
        else:
            if self.context.forgive is True:
                body.names = ()  # The directive is for all names.
            self.context.end_of_function()
        self._leave_body(body)

    def _leave_body(self, body):
        """Go back to the enclosing function after `body`, whose function has ended."""
        function = body.function
        for name in body.names:
            self.context.push_new_function(name)
            self.context.current_function.cyclomatic_complexity = function.cyclomatic_complexity
            self.context.current_function.forgiven_metrics = function.forgiven_metrics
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
        if self._bodies and self.context.current_function is not self._bodies[-1].function:
            # After a generated-code marker, -Eoutside has ended the innermost
            # function instead of the global one.
            self._leave_body(self._bodies.pop())
            self.statemachine_before_return()
            self.context.end_of_function()
        while self._bodies:
            self._end_function()

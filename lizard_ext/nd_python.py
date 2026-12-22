"""Nesting depth for Python suites and expressions."""
from lizard_languages.python_token_syntax import FStringFieldStart


_PYTHON_SUITES = frozenset(('if', 'elif', 'else', 'for', 'while', 'try',
                            'except', 'finally', 'with'))
_LINE_STARTS = _PYTHON_SUITES | {'def', 'case', 'async'}
_OPENERS = frozenset(('(', '[', '{'))
_CLOSERS = frozenset((')', ']', '}'))
_ENDS = _CLOSERS | {',', ':', ';', 'else'}
_EXPRESSION_TOKENS = _OPENERS | _ENDS | {'if', 'for', 'lambda'}


def python_depth(tokens, reader):
    context = reader.context
    depth = _PythonDepth(reader)
    expressions = depth.expressions
    scopes = depth.scopes
    quiet_line = None  # the line on which only _EXPRESSION_TOKENS need reading
    for token in tokens:
        line = context.current_line
        if line != quiet_line or type(token) is not str:
            if quiet_line is None or type(token) is not str or token == 'async':
                quiet_line = depth.read(token)
                yield token
                continue
            starts_suite = token in _LINE_STARTS
            if len(expressions) == 1 and (
                    starts_suite or depth.level != len(scopes) or expressions[0] is not None):
                if '\n' in token:
                    # A line join or a string can end on a later line of the same statement.
                    quiet_line = depth.read(token)
                    yield token
                    continue
                depth.start_statement()
                if starts_suite and depth.start_suite(token):
                    depth.last_line = quiet_line = line
                    yield token
                    continue
            # Other lines continue a group, or stay in the same suite with no decision to end.
            depth.last_line = quiet_line = line
        if token in _EXPRESSION_TOKENS:
            if token in _OPENERS:
                expressions.append(None)
            elif expressions[-1] is not None or token not in _ENDS:
                depth.read_expression(token)
            elif token in _CLOSERS:
                if len(expressions) > 1:
                    expressions.pop()
            elif token == ':' and len(expressions) == 1:
                depth.declaring_function = None
        yield token


class _PythonDepth:  # pylint: disable=R0902
    """Track Python suites and the expressions that run inside them."""

    def __init__(self, reader):
        self.reader = reader
        self.context = reader.context
        self.scopes = reader.context.nesting_stack
        self.last_line = None
        self.level = None  # the scope level of a statement that ends no suite
        self.statement_start = True
        self.declaring_function = None
        self.expressions = [None]  # None until the group has a decision or a lambda
        self.field_groups = []  # the open groups around each open f-string field

    def read(self, token):
        """Read any token. Return the line on which only _EXPRESSION_TOKENS can change the depth."""
        line = self.context.current_line
        interpolation = starts_field = 0
        if type(token) is not str or self.field_groups:
            interpolation = getattr(token, 'fields', 0)
            starts_field = isinstance(token, FStringFieldStart)
            while len(self.field_groups) > interpolation - starts_field:
                self._end_field()
        if line != self.last_line:
            if len(self.expressions) == 1 and not interpolation and line - token.count('\n') != self.last_line:
                self.start_statement()
                self.statement_start = True
            self.last_line = line
        if token == '\\\n' or (self.statement_start and token == 'async'):
            return None
        if starts_field:
            self.field_groups.append(len(self.expressions))
            self.expressions.append(None)
        starts_line, self.statement_start = self.statement_start, False
        if not (starts_line and token in _LINE_STARTS and self.start_suite(token)) and token in _EXPRESSION_TOKENS:
            self.read_expression(token)
        return None if self.field_groups else line

    def start_statement(self):
        """End the suites that are not around the statement."""
        function = self.context.current_function
        suites = function.block_levels
        level = self.level = len(self.scopes)
        while suites and suites[-1][0] >= level:
            suites.pop()
        function.nesting_depth = suites[-1][1] if suites else 0
        self.expressions[0] = None
        self.declaring_function = None

    def start_suite(self, token):
        """Return whether the first word of a statement starts a declaration or a suite."""
        function = self.context.current_function
        if token == 'case' and not getattr(self.reader, '_keyword_case', False):
            return False
        depth = function.nesting_depth + 1
        if function.max_nesting_depth < depth:
            function.max_nesting_depth = depth
        if token == 'def':
            # The declaration and its defaults execute in the enclosing scope.
            self.declaring_function = function
        else:
            function.nesting_depth = depth
            function.block_levels.append((self.level, depth))
        self.level += 1
        return True

    def _end_field(self):
        function = self.declaring_function or self.context.current_function
        groups = self.field_groups.pop()
        while len(self.expressions) > groups:
            self._close_group(function)

    def _close_group(self, function):
        group = self.expressions.pop()
        if group:
            group.finish(function)
            if group.peak:
                self._expression().include_group(group.peak)

    def _expression(self):
        expression = self.expressions[-1]
        if expression is None:
            expression = self.expressions[-1] = _PythonExpression()
        return expression

    def read_expression(self, token):
        function = self.declaring_function or self.context.current_function
        expressions = self.expressions
        expression = expressions[-1]
        if token in _OPENERS:
            expressions.append(None)
        elif token in _CLOSERS:
            if len(expressions) > 1:
                self._close_group(function)
        elif token in ('if', 'for'):
            self._expression().add_decision(function, token)
        elif token == 'lambda':
            self._expression().lambda_heads += 1
        elif token == ':' and expression and expression.lambda_heads:
            expression.lambda_heads -= 1
        elif token in (':', ';') and len(expressions) == 1:
            function.nesting_depth = function.block_levels[-1][1] if function.block_levels else 0
            expressions[0] = None
            self.declaring_function = None
        elif not expression:
            pass
        elif token == 'else':
            expression.prefix = 0
        elif token == ':' or not expression.comprehension and not expression.lambda_heads:
            # A dictionary value, a slice bound or an item is a peer of the operand before it.
            expression.finish(function)


class _PythonExpression:
    """Separate peer operands and keep the peak of a nested group."""

    def __init__(self):
        self.levels = self.peak = self.prefix = self.lambda_heads = 0
        self.comprehension = False

    def add_decision(self, function, token):
        self.levels += 1
        self.peak = max(self.peak, self.levels + self.prefix)
        function.nesting_depth += 1
        function.max_nesting_depth = max(function.max_nesting_depth, function.nesting_depth + self.prefix)
        self.prefix = 0
        self.comprehension |= token == 'for'

    def include_group(self, peak):
        self.peak = max(self.peak, self.levels + peak)
        self.prefix = max(self.prefix, peak)

    def finish(self, function):
        function.nesting_depth -= self.levels
        self.levels = self.prefix = 0

"""
The nesting-depth state that the analysis context keeps for each function.

Importing this module patches it into FileInfoBuilder and FunctionInfo.
"""
from lizard import FileInfoBuilder, FunctionInfo


class _ExpressionBrace:
    """The enclosing statement's pending levels, held until the expression closes."""

    __slots__ = ('enclosing_levels', 'condition_depth', 'prev_was_else')

    def __init__(self, function, suspend_condition):
        self.enclosing_levels = function.levels_awaiting_body
        self.condition_depth = function.condition_depth if suspend_condition else None
        self.prev_was_else = function.prev_was_else


def open_expression_brace(function, suspend_condition=False):
    function.block_levels.append(_ExpressionBrace(function, suspend_condition))
    if suspend_condition:
        # Semicolons end statements inside a lambda, even in a call argument.
        function.condition_depth = 0
    function.levels_awaiting_body = 0


class _ExpressionGroup(_ExpressionBrace):
    """A group holds pending levels without suspending the enclosing condition."""

    __slots__ = ('header',)
    condition_depth = None

    def __init__(self, enclosing_levels, header):
        self.enclosing_levels = enclosing_levels
        self.header = header


# Ordinary calls need only a delimiter, even when nested.
_ARGUMENT_GROUP = _ExpressionGroup(0, None)


class NDFileInfoAddition(FileInfoBuilder):

    def add_nd_condition(self, inc=1):
        self.current_function.nesting_depth += inc
        nd_tmp = self.current_function.nesting_depth
        if self.current_function.max_nesting_depth < nd_tmp:
            self.current_function.max_nesting_depth = nd_tmp
        return self.current_function.nesting_depth

    def reset_nd_complexity(self):
        self.current_function.nesting_depth = 0
        self.current_function.levels_awaiting_body = 0
        self.current_function.block_levels = []
        self.current_function.prev_was_else = False
        self.reset_condition_tracking()

    def save_branch_depth(self):
        """A split condition can open or close the same parentheses in each branch."""
        function = self.current_function
        depth = function.nesting_depth
        pending = function.levels_awaiting_body
        condition = function.condition_depth
        blocks = function.block_levels.copy()
        after_else = function.prev_was_else

        def restore():
            if self.current_function is function and function.condition_depth != condition:
                function.nesting_depth = depth
                function.levels_awaiting_body = pending
                function.condition_depth = condition
                function.block_levels = blocks.copy()
                self.set_prev_was_else(after_else is not False)

        return restore

    def open_level(self):
        """A structure opens a level that its body will close."""
        self.current_function.levels_awaiting_body += 1
        return self.add_nd_condition()

    def close_level(self):
        """Release one decision without closing its enclosing loops."""
        if self.current_function.levels_awaiting_body:
            self.current_function.levels_awaiting_body -= 1
            self.add_nd_condition(-1)

    def open_expression(self, header):
        function = self.current_function
        if header is None and not function.levels_awaiting_body:
            function.block_levels.append(_ARGUMENT_GROUP)
            return
        function.block_levels.append(_ExpressionGroup(function.levels_awaiting_body, header))
        function.levels_awaiting_body = 0

    def in_argument_group(self):
        """Check for a group without a control flow header."""
        levels = self.current_function.block_levels
        return bool(levels and isinstance(levels[-1], _ExpressionGroup) and levels[-1].header is None)

    def has_pending_body(self, header):
        """A matching expression can still own a body at depth zero."""
        function = self.current_function
        levels = function.block_levels
        return bool(function.levels_awaiting_body or (
            levels and isinstance(levels[-1], _ExpressionGroup) and levels[-1].header == header))

    def close_expression(self, header=None):
        """Close a group, or just the matching body at the top of the stack."""
        levels = self.current_function.block_levels
        if levels and levels[-1] is _ARGUMENT_GROUP:
            if header is None:
                levels.pop()
        elif levels and isinstance(levels[-1], _ExpressionGroup):
            current = levels[-1].header
            if header is None or header == current:
                self.close_block()
                return current
        return None

    def open_block(self):
        """The block takes over the levels awaiting their body."""
        function = self.current_function
        function.block_levels.append(function.levels_awaiting_body)
        function.levels_awaiting_body = 0

    def close_block(self):
        """Release the levels owned by the closing brace."""
        function = self.current_function
        levels = function.block_levels
        released = levels.pop() if levels else 1
        if isinstance(released, _ExpressionBrace):
            # The enclosing levels have remained part of the nesting depth.
            if released.condition_depth is not None:
                function.condition_depth = released.condition_depth
                function.prev_was_else = released.prev_was_else
            enclosing_levels = released.enclosing_levels
            released = function.levels_awaiting_body
            function.levels_awaiting_body = enclosing_levels
        return self.add_nd_condition(-released)

    def end_statement(self):
        """A statement ends the levels of a braceless body."""
        function = self.current_function
        levels = function.levels_awaiting_body
        if not levels:
            return function.nesting_depth
        function.levels_awaiting_body = 0
        return self.add_nd_condition(-levels)

    def start_do_body(self):
        """The trailing while needs the depth from before the body."""
        function = self.current_function
        if not hasattr(function, 'do_body_levels'):
            function.do_body_levels = []
        function.do_body_levels.append((len(function.block_levels), function.nesting_depth,
                                        function.levels_awaiting_body))

    def end_do_body(self, previous, implied_semicolons):
        """A while inside the body cannot close the do."""
        function = self.current_function
        levels = getattr(function, 'do_body_levels', ())
        if not levels:
            return
        scope, depth, pending = levels[-1]
        if getattr(implied_semicolons, 'while_closes_do_body',
                   previous in (';', '}') and len(function.block_levels) == scope):
            levels.pop()
            del function.block_levels[scope:]
            function.nesting_depth = depth
            function.levels_awaiting_body = pending

    def open_condition(self):
        """A "(" opens a condition, or a level inside one."""
        self.current_function.condition_depth += 1

    def close_condition(self):
        """A ")" closes a level, and the condition with its last level."""
        function = self.current_function
        if function.condition_depth > 0:
            function.condition_depth -= 1
            return function
        if self.stacked_functions:
            # The function did not read the "(" of this ")": the reader
            # started it inside a group that the function around it read.
            enclosing = self.stacked_functions[-1]
            if enclosing.condition_depth > 0:
                enclosing.condition_depth -= 1
                return enclosing
        return None

    def get_condition_depth(self):
        return self.current_function.condition_depth

    def reset_condition_tracking(self):
        self.current_function.condition_depth = 0

    def set_prev_was_else(self, value):
        function = self.current_function
        function.prev_was_else = function.token_count if value else False

    def reuse_if_level(self, reader):
        function = self.current_function
        else_position = function.prev_was_else
        if else_position is False:
            return False
        function.prev_was_else = False
        # A chain continuation needs a new level only after the prior body closes.
        if (not getattr(reader, 'else_if_continues_chain', True)
                or function.levels_awaiting_body > 0):
            return True
        if function.token_count == else_position + 1:
            return False
        # Some readers include whitespace in the token count.
        return getattr(reader, 'previous_code_token', None) != 'else'

    def clear_prev_was_else(self):
        self.current_function.prev_was_else = False


def get_method(cls, name):
    """ python3 doesn't need the __func__ to get the func of the
        method.
    """
    method = getattr(cls, name)
    if hasattr(method, "__func__"):
        method = method.__func__
    return method


def patch(frm, accept_class):
    for method in [k for k in frm.__dict__ if not k.startswith("_")]:
        setattr(accept_class, method, get_method(frm, method))


def patch_append_method(frm, accept_class, method_name):
    old_method = get_method(accept_class, method_name)

    def appended(*args, **kargs):
        old_method(*args, **kargs)
        frm(*args, **kargs)

    setattr(accept_class, method_name, appended)


def _init_nesting_depth_data(self, *_):
    self.nesting_depth = 0
    self.max_nesting_depth = 0
    self.levels_awaiting_body = 0  # structure levels closed by their body
    self.block_levels = []  # levels or expression frames owned by open braces
    self.condition_depth = 0   # Track nesting depth within conditions
    self.prev_was_else = False  # Token position when an "else" is pending


patch(NDFileInfoAddition, FileInfoBuilder)
patch_append_method(_init_nesting_depth_data, FunctionInfo, "__init__")

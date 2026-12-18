"""
This is an extension of lizard, that counts the 'Nesting Depth'
in every function.
"""
from lizard import FileInfoBuilder, FunctionInfo

DEFAULT_ND_THRESHOLD = 7


class LizardExtension(object):  # pylint: disable=R0903

    FUNCTION_INFO = {
            "max_nesting_depth": {
                "caption": "  ND  ",
                "average_caption": " Avg.ND "}}

    @staticmethod
    def set_args(parser):
        parser.add_argument(
            "-N", "--ND",
            help='''Threshold for nesting depth number
            warning. The default value is %d.
            Functions with ND bigger than it will generate warning
            ''' % DEFAULT_ND_THRESHOLD,
            type=int,
            dest="ND",
            default=DEFAULT_ND_THRESHOLD)

    def __call__(self, tokens, reader, l_depth=0):
        implied_semicolons = None
        if hasattr(reader, "implied_semicolons"):
            tokens, implied_semicolons = reader.implied_semicolons(tokens)
        return self._nesting_depth(tokens, reader, l_depth, implied_semicolons)

    @staticmethod
    def _nesting_depth(tokens, reader, l_depth, implied_semicolons):  # pylint: disable=R0912
        interpolations = None
        if getattr(reader, 'has_scala_interpolation', False):
            interpolations = []
            tokens = _scala_nd_tokens(tokens, reader.context)
        if hasattr(reader, "loops"):
            loops = reader.loops
        else:
            loops = {'if', 'foreach', 'for', 'while', 'catch', 'case', 'try', 'def'}
            if '?' in getattr(reader, 'ternary_operators', ('?',)):
                loops.add('?')
        block_ends = getattr(reader, "block_ends", ('}',))
        block_starts = getattr(reader, "block_starts", ('{',))
        if hasattr(reader, "indent_indicator"):
            indent_indicator = reader.indent_indicator
        else:
            indent_indicator = ';'
        # Most tokens cannot change the depth: one lookup skips them.
        depth_tokens = frozenset(
            (indent_indicator, 'else', 'if', '(', ')')
            + (('do',) if getattr(reader, 'has_do_while', False) else ())
        ).union(block_ends, block_starts, loops)
        context = reader.context
        branch_prefixes = getattr(reader, 'else_if_prefixes', None)
        before_word = branch_word = None
        grouped_owner = getattr(reader, 'grouped_logical_object_owner', None)
        recovered_groups = {}
        if grouped_owner:
            depth_tokens = depth_tokens.union(('${',))
        previous = None
        for token in tokens:
            if interpolations is not None and getattr(token, 'is_scala_interpolation', False):
                l_depth = _interpolation_depth(token, context, interpolations)
                yield token
                continue
            if implied_semicolons and implied_semicolons.before_token:
                # The statement ends here as it does at a ";".
                context.clear_prev_was_else()
                if context.get_condition_depth() == 0:
                    l_depth = context.end_statement()
            if token in depth_tokens:
                if token in block_ends:
                    l_depth = context.close_block()
                if token in block_starts or token == indent_indicator:
                    context.clear_prev_was_else()
                # Don't add nesting for "if" when it immediately follows "else" (else if)
                # Syntactically else if is equivalent to else {if} but should not increase depth
                if token == 'else' and not getattr(token, 'is_member_name', False):
                    context.set_prev_was_else(True)
                elif token == 'if' and token in loops and context.get_prev_was_else():
                    context.clear_prev_was_else()
                # Handle opening parenthesis - start of condition
                elif token == '(':
                    if (branch_prefixes is not None and before_word in branch_prefixes
                            and reader.is_else_if(branch_word)
                            and not context.current_function.levels_awaiting_body):
                        l_depth = context.open_level()
                    context.open_condition()
                # Handle closing parenthesis - end of condition
                elif token == ')':
                    owner = context.close_condition()
                    if recovered_groups and owner in recovered_groups and \
                            owner.condition_depth < recovered_groups[owner]:
                        del recovered_groups[owner]

                elif token == 'do' and not getattr(token, 'is_member_name', False):
                    context.start_do_body()

                # Handle other loop keywords (if, for, while, etc.)
                elif token in loops \
                        and not getattr(token, 'is_optional', False) \
                        and not getattr(token, 'is_member_name', False):
                    if token == 'while':
                        context.end_do_body(previous, implied_semicolons)
                    l_depth = context.open_level()

                if token in block_starts:
                    owner = grouped_owner() if grouped_owner and token == '{' else None
                    if owner is not None:
                        # The reader abandons the provisional function here.
                        recovered_groups.setdefault(owner, owner.condition_depth)
                    elif (recovered_groups
                          and getattr(implied_semicolons, 'opens_object', False)
                          and context.current_function in recovered_groups):
                        owner = context.current_function
                    if owner is None:
                        context.open_block()
                    else:
                        _open_expression_brace(owner)
                elif token == '${' and context.current_function in recovered_groups:
                    _open_expression_brace(context.current_function)
                if token == indent_indicator and \
                        context.get_condition_depth() == 0:
                    l_depth = context.end_statement()
            if branch_prefixes is not None:
                # Check the prefix and keyword only when a condition opens.
                before_word, branch_word = branch_word, token
            if l_depth < 0:
                l_depth = 0
                recovered_groups.pop(context.current_function, None)
                context.reset_nd_complexity()
            previous = token
            yield token


class _ExpressionBrace:
    """The enclosing statement's pending levels, held until the expression closes."""

    __slots__ = ('enclosing_levels',)

    def __init__(self, enclosing_levels):
        self.enclosing_levels = enclosing_levels


def _open_expression_brace(function):
    function.block_levels.append(_ExpressionBrace(function.levels_awaiting_body))
    function.levels_awaiting_body = 0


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

    def open_level(self):
        """A structure opens a level that its body will close."""
        self.current_function.levels_awaiting_body += 1
        return self.add_nd_condition()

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
        self.current_function.prev_was_else = value

    def get_prev_was_else(self):
        return getattr(self.current_function, 'prev_was_else', False)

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
    self.prev_was_else = False  # Track "else if" to not add nesting for the if (Issue #418)


def _interpolation_depth(token, context, open_scopes):
    """A substitution preserves the depth of its containing expression."""
    function = context.current_function
    if token == '{':
        open_scopes.append((
            function, function.nesting_depth, function.levels_awaiting_body,
            function.block_levels, function.prev_was_else, function.condition_depth))
        function.levels_awaiting_body = 0
        function.block_levels = []
        function.prev_was_else = False
        context.reset_condition_tracking()
    elif open_scopes:
        owner, depth, awaiting_body, blocks, prev_else, condition_depth = open_scopes.pop()
        owner.nesting_depth = depth
        owner.levels_awaiting_body = awaiting_body
        owner.block_levels = blocks
        owner.prev_was_else = prev_else
        owner.condition_depth = condition_depth
    return function.nesting_depth


def _scala_nd_tokens(tokens, context):
    """Handle Scala XML case boundaries and the levels of indented matches."""
    enclosing = []
    for token in tokens:
        events = getattr(token, 'xml_indent_events', None)
        if events:
            opening, activating, closing = events
            for has_xml in closing:
                owner, outer_levels = enclosing.pop()
                if has_xml:
                    owner.nesting_depth -= owner.levels_awaiting_body
                    owner.levels_awaiting_body = outer_levels
                    owner.prev_was_else = False
            if opening:
                owner = context.current_function
                enclosing.append((owner, owner.levels_awaiting_body))
            if activating:
                # A scope with ordinary patterns keeps its existing metric behavior.
                owner, outer_levels = enclosing[-1]
                protected = min(outer_levels, owner.levels_awaiting_body)
                owner.levels_awaiting_body -= protected
                enclosing[-1] = owner, protected
        if token in ('case', '}') and getattr(token, 'ends_scala_case', False):
            # A closing brace also releases its block's levels in the main loop.
            context.clear_prev_was_else()
            context.end_statement()
        elif token == 'if' and getattr(token, 'is_scala_case_guard', False):
            # A guard uses the case's open level, as an else-if uses its if level.
            context.set_prev_was_else(True)
        yield token


patch(NDFileInfoAddition, FileInfoBuilder)
patch_append_method(_init_nesting_depth_data, FunctionInfo, "__init__")

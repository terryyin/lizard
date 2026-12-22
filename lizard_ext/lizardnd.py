"""
This is an extension of lizard, that counts the 'Nesting Depth'
in every function.
"""
# Importing this module also adds the nesting-depth state to the analysis context.
from .nesting_depth_context import open_expression_brace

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
        use_reader_nesting = getattr(reader, "use_reader_nesting", None)
        if use_reader_nesting is not None:
            use_reader_nesting("max_nesting_depth")
            return tokens
        implied_semicolons = None
        if hasattr(reader, "implied_semicolons"):
            tokens, implied_semicolons = reader.implied_semicolons(tokens)
        if hasattr(reader, 'track_nesting_depth'):
            reader.track_nesting_depth()
            return tokens
        return self._nesting_depth(tokens, reader, l_depth, implied_semicolons)

    @staticmethod
    def _nesting_depth(tokens, reader, l_depth, implied_semicolons):  # pylint: disable=R0912
        if hasattr(reader, "loops"):
            loops = reader.loops
        else:
            loops = {'if', 'foreach', 'for', 'while', 'catch', 'case', 'try', 'def'}
            if '?' in getattr(reader, 'ternary_operators', ('?',)):
                loops.add('?')
        block_ends = getattr(reader, "block_ends", ('}',))
        block_starts = getattr(reader, "block_starts", ('{',))
        expression_blocks = getattr(reader, 'has_expression_blocks', False)
        if hasattr(reader, "indent_indicator"):
            indent_indicator = reader.indent_indicator
        else:
            indent_indicator = ';'
        # Most tokens cannot change the depth: one lookup skips them.
        depth_tokens = frozenset(
            (indent_indicator, 'else', 'if', '(', ')')
            + (('do',) if getattr(reader, 'has_do_while', False) else ())
        ).union(block_ends, block_starts, loops)
        if hasattr(reader, 'nesting_depth_tokens'):
            # The reader tracks groups and statement boundaries together.
            tokens = reader.nesting_depth_tokens(tokens)
            depth_tokens = depth_tokens.difference(('(', ')'))
        context = reader.context
        branch_prefixes = getattr(reader, 'else_if_prefixes', None)
        before_word = branch_word = None
        grouped_owner = getattr(reader, 'grouped_logical_object_owner', None)
        recovered_groups = {}
        if grouped_owner:
            depth_tokens = depth_tokens.union(('${',))
        previous = None
        for token in tokens:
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

                if expression_blocks and token == '{' and context.current_function.condition_depth:
                    # A lambda or initializer inside parentheses is not the control body.
                    open_expression_brace(context.current_function, suspend_condition=True)
                elif token in block_starts:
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
                        open_expression_brace(owner)
                elif token == '${' and context.current_function in recovered_groups:
                    open_expression_brace(context.current_function)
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

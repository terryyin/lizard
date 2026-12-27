"""
This is an extension of lizard, that counts the 'Nesting Depth'
in every function.
"""
# Importing this module also adds the nesting-depth state to the analysis context.
from .nesting_depth_context import open_expression_brace
from .nd_python import python_depth

DEFAULT_ND_THRESHOLD = 7
_DEF_KEYWORD_LANGUAGES = frozenset(('ruby', 'scala'))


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
        if 'python' in getattr(reader, 'language_names', ()):
            return python_depth(tokens, reader)
        use_reader_nesting = getattr(reader, "use_reader_nesting", None)
        if use_reader_nesting is not None:
            use_reader_nesting("max_nesting_depth")
            return tokens
        implied_semicolons = None
        if hasattr(reader, "implied_semicolons"):
            tokens, implied_semicolons = reader.implied_semicolons(tokens)
        return self._nesting_depth(tokens, reader, l_depth, implied_semicolons)

    @staticmethod
    def _nesting_depth(tokens, reader, l_depth, implied_semicolons):  # pylint: disable=R0912
        if hasattr(reader, "loops"):
            loops = reader.loops
        else:
            loops = {'if', 'foreach', 'for', 'while', 'catch', 'case', 'try'}
            if not _DEF_KEYWORD_LANGUAGES.isdisjoint(getattr(reader, 'language_names', ())):
                loops.add('def')
            if '?' in getattr(reader, 'ternary_operators', ('?',)):
                loops.add('?')
        handle_boundary = getattr(reader, 'handle_nesting_boundary', None)
        block_ends = getattr(reader, "block_ends", ('}',))
        block_starts = getattr(reader, "block_starts", ('{',))
        expression_blocks = getattr(reader, 'has_expression_blocks', False)
        interpolation = getattr(reader, 'interpolation_braces', None)
        if hasattr(reader, "indent_indicator"):
            indent_indicator = reader.indent_indicator
        else:
            indent_indicator = ';'
        # Most tokens cannot change the depth: one lookup skips them.
        depth_tokens = frozenset(
            (indent_indicator, 'else', 'if', '(', ')')
            + (('do',) if getattr(reader, 'has_do_while', False) else ())
        ).union(block_ends, block_starts, loops)
        track_lines = False
        conditions = None
        if hasattr(reader, 'nesting_depth_tokens'):
            # The reader tracks groups and statement boundaries together.
            tokens = reader.nesting_depth_tokens(tokens)
            depth_tokens = depth_tokens.difference(('(', ')'))
        elif hasattr(reader, 'condition_nesting'):
            # The reader tracks the groups in a condition.
            depth_tokens = depth_tokens.difference(('(', ')'))
            conditions = reader.condition_nesting(depth_tokens)
        else:
            track_lines = hasattr(reader, 'ends_branch')
        chain = None
        suspended_chains = []
        context = reader.context
        branch_prefixes = getattr(reader, 'else_if_prefixes', None)
        before_word = branch_word = None
        grouped_owner = getattr(reader, 'grouped_logical_object_owner', None)
        recovered_groups = {}
        if grouped_owner:
            depth_tokens = depth_tokens.union(('${',))
        previous = None
        # Nothing else in this loop reads the tokens of such a language.
        skips_tokens = not track_lines and implied_semicolons is None and branch_prefixes is None
        read_tokens = conditions.next_tokens() if conditions else depth_tokens
        for token in tokens:
            if skips_tokens and token not in read_tokens:
                previous = token
                yield token
                continue
            if conditions and (conditions.opened or token in conditions.reads):
                if token == '\n':
                    yield token
                    continue
                read_tokens = conditions.before_token(token, previous)
            if chain is not None:
                chain = chain.before_token(token, reader)
            if implied_semicolons and implied_semicolons.before_token:
                # The statement ends here as it does at a ";".
                context.clear_prev_was_else()
                marks = getattr(implied_semicolons, 'in_function', None)
                for mark in ';' if marks is None else marks:
                    if mark == '{':
                        context.open_block()
                    elif mark == '(':
                        # The structure keeps its level for its body.
                        open_expression_brace(context.current_function, suspend_condition=True)
                    elif mark == '}':
                        l_depth = context.close_block()
                    elif marks or context.get_condition_depth() == 0:
                        # A finder with its own marks also ends the statements
                        # of a block in parentheses.
                        l_depth = context.end_statement()
            if token in depth_tokens \
                    and (type(token) is str or not getattr(token, 'is_type_argument', False)) \
                    and not (handle_boundary and handle_boundary(token)):
                if track_lines and token == 'if':
                    function = context.current_function
                    if function.prev_was_else is not False and not function.levels_awaiting_body:
                        chain = _ElseIfChain(function, context.current_line)
                if token in block_ends:
                    l_depth = context.close_block()
                    if interpolation and token is interpolation[1]:
                        chain = suspended_chains.pop()
                        if chain is not None:
                            chain.resume()
                if token in block_starts or token == indent_indicator:
                    if interpolation and token is interpolation[0]:
                        # Save the enclosing branch before a brace clears it.
                        open_expression_brace(context.current_function, suspend_condition=True)
                        context.clear_prev_was_else()
                        suspended_chains.append(chain)
                        chain = None
                        yield token
                        continue
                    context.clear_prev_was_else()
                if token == 'else' and not getattr(token, 'is_member_name', False):
                    context.set_prev_was_else(True)
                elif token == 'if' and token in loops and context.reuse_if_level(reader):
                    pass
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
                    if owner is not None:
                        open_expression_brace(owner)
                    elif token == '{':
                        # A reader can start a function on its opening brace.
                        yield token
                        context.open_block()
                        continue
                    else:
                        context.open_block()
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
            if conditions and conditions.closing:
                read_tokens = conditions.after_closing()


class _ElseIfChain:
    """Track line boundaries only while an else-if body is pending."""

    def __init__(self, function, line):
        self.function = function
        self.line = line
        self.previous = 'if'
        self.continues = False

    def resume(self):
        """The rest of the string continues the arm after a substitution."""
        if not self.function.condition_depth:
            self.continues = True

    def before_token(self, token, reader):
        if token.isspace():
            return self
        context = reader.context
        if not self.function.levels_awaiting_body or self.function is not context.current_function:
            return None
        if not self.function.condition_depth:
            if self.previous == 'else' and token != 'if':
                context.close_level()
                context.clear_prev_was_else()
                self.continues = False
            elif token == '}' or (self.line != context.current_line and not self.continues
                                  and reader.ends_branch(self.previous, token)):
                context.end_statement()
                return None
            else:
                self.continues = token == '(' and self.previous in reader.branch_headers
        self.line = context.current_line
        self.previous = token
        return self

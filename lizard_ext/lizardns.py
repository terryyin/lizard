"""
This extension counts nested control structures within a function.

The extension is implemented with C++ and Python in mind,
but it is expected to work with other languages supported by Lizard
with its language reader implementing 'nesting_level' metric for tokens.

The code borrows heavily from implementation of Nesting Depth extension
originally written by Mehrdad Meh and Terry Yin.
"""

from functools import partial

from lizard import FunctionInfo
from lizard_languages.code_reader import CodeStateMachine
from .head_up_to_brace import HeadUpToBrace
from .indented_structures import count_indented_structures
# Importing this module also adds the nesting-depth state to the analysis context.
from .nesting_depth_context import patch_append_method
from .structure_scopes import StructureScopes


DEFAULT_NS_THRESHOLD = 3


class LizardExtension(StructureScopes):  # pylint: disable=R0903
    """The intent of the code is to detect control structures as entities.

    The implementation relies on nesting level metric for tokens
    provided by language readers.
    If the following contract for the nesting level metric does not hold,
    this implementation of nested structure counting is invalid.

    If a control structure has started its block (e.g., '{'),
    and its level is **less** than the next structure,
    the next structure is nested.

    If a control structure has *not* started its block,
    and its level is **no more** than the next structure,
    the next structure is nested (compound statement).

    If a control structure level is **higher** than the next structure,
    it is considered closed.

    If a control structure has started its block,
    and its level is **equal** to the next structure,
    it is considered closed.

    The level of any non-structure tokens is treated
    with the same logic as for the next structures
    for control block **starting** and **closing** purposes.
    """

    FUNCTION_INFO = {"max_nested_structures": {"caption": "  NS  "}}

    structures = set(['if', 'else', 'elif', 'for', 'foreach', 'while',
                      'do', 'try', 'catch', 'switch', 'finally',
                      'except', 'with'])
    matching_structures = set(['else', 'elif', 'elseif', 'catch', 'finally'])
    _branch_ends = frozenset(('{', '}', ';'))

    @staticmethod
    def set_args(parser):
        parser.add_argument(
            "--NS",
            help='''Threshold for the number of nested control structures.
            The default value is %d.
            ''' % DEFAULT_NS_THRESHOLD,
            type=int,
            dest="NS",
            default=DEFAULT_NS_THRESHOLD)

    def __init__(self):
        super(LizardExtension, self).__init__(None)
        self._if_head = False
        self._head_up_to_brace = False
        self._head = None
        self._heads_around_literals = []
        self._guard_body = None
        self._continuation = False
        self._aliases = {}
        self._template_opening = None
        self._block_closers = frozenset()
        self._starts_match_arm = None
        self._set_structure_keywords(self.structures)

    def __call__(self, tokens, reader=None):
        use_reader_nesting = getattr(reader, "use_reader_nesting", None)
        if use_reader_nesting is not None:
            use_reader_nesting("max_nested_structures")
            return tokens
        if 'python' in getattr(reader, 'language_names', ()):
            return self._indented_structures(tokens, reader)
        if getattr(reader, 'interpolation_braces', None):
            return self._read_interpolations(tokens, reader)
        if hasattr(reader, 'implied_semicolons'):
            return self._unterminated_statements(tokens, reader)
        if getattr(reader, 'functions_end_without_token', False):
            return self._unterminated_functions(tokens, reader)
        return super(LizardExtension, self).__call__(tokens, reader)

    def _start_file(self, reader):
        super(LizardExtension, self)._start_file(reader)
        self._if_head = False
        self._head_up_to_brace = getattr(reader, 'structure_head_up_to_brace', False)
        self._heads_around_literals = []
        if self._head_up_to_brace:
            reader.mark_literal_braces()
        self._guard_body = getattr(reader, 'guard_body', None)
        self._reuse_if_for_else = getattr(reader, 'reuse_if_for_plain_else', False)
        self._aliases = getattr(reader, 'structure_aliases', None)
        self._template_opening = getattr(reader, 'template_opening', None)
        self._block_closers = getattr(reader, 'alternative_ends', ())
        self._starts_match_arm = getattr(reader, 'starts_match_arm', None)
        structures = getattr(reader, 'nested_structure_keywords', self.structures)
        if structures is not self._structure_keywords:
            self._set_structure_keywords(structures)
        if self._starts_match_arm:
            self._global_tokens |= {'=>'}

    def _set_structure_keywords(self, structures):
        self._structure_keywords = structures
        self._matching_structure_keywords = self.matching_structures & structures
        # The tokens that _state_global reads; it skips the others.
        self._global_tokens = frozenset(structures) | frozenset((
            '{', ';', '}', '${', 'else', '.', '?.'))

    def _unterminated_statements(self, tokens, reader):
        """JavaScript ends a statement without a ';' too: read a ';'
        where the reader finds such an end."""
        self._start_file(reader)
        tokens, implied_semicolons = reader.implied_semicolons(tokens)
        return self._read_with_implied_semicolons(tokens, implied_semicolons)

    def _read_with_implied_semicolons(self, tokens, implied_semicolons):
        for token in tokens:
            if implied_semicolons.before_token:
                self._state(';')
            self._state(token)
            yield token

    def _unterminated_functions(self, tokens, reader):
        """`g <- function(x) if (x) 1` ends without a token that closes the
        `if`. Each function counts its own structures, so set those of the
        enclosing function aside, with the head that the function is in."""
        self._start_file(reader)
        context, enclosing, function = self.context, [], None
        for token in tokens:
            if context.current_function is not function:
                function = context.current_function
                self._change_function(enclosing, token, reader)
            self._state(token)
            yield token

    def _change_function(self, enclosing, token, reader):
        """Several functions can end before one token."""
        depth = len(self.context.stacked_functions)
        while len(enclosing) > depth:
            self.structure_piles, head = enclosing.pop()
            if head:
                self._state, self.br_count = head
            elif token in (',', ')', ']') and reader.previous_code_token != '}':
                self._state = self._state_global
            else:  # As after a block, also for an `else` of the enclosing function.
                self._state = self._block_ending
        if len(enclosing) < depth:
            head = (self._state, self.br_count) if self.br_count else None
            enclosing.append((self.structure_piles, head))
            self.structure_piles = [0]
            if head:
                self._state, self.br_count = self._state_global, 0

    def _indented_structures(self, tokens, reader):
        self.context = reader.context
        yield from count_indented_structures(tokens, reader, self.context, self.structures)

    def _state_global(self, token):
        if token not in self._global_tokens or getattr(token, 'is_type_argument', False):
            return
        # Necessary to prevent functions without nested blocks to fail
        if not hasattr(self.context.current_function, "max_nested_structures"):
            self.context.current_function.max_nested_structures = 0
        if token == '{':
            self._open_if = False
            self._push_scope()
        elif token in ';}':
            self._open_if = False
            if token == '}':
                self._pop_scope()
                if self._resume_head():
                    return
            self._state = self._block_ending
        elif token == '=>':
            self._end_earlier_arms(token)
        elif token in ('.', '?.'):
            self._state = self._member_name
        elif token == self._template_opening:
            self._state = self._template_expression
        elif token in self._structure_keywords and not getattr(token, 'is_member_name', False):
            self._start_structure(token)

    def _start_structure(self, token):
        if getattr(token, 'ends_statement', False):
            self._state_global(';')
            self._state(str(token))
            return
        if self._aliases:
            token = self._aliases.get(token, token)
        if self._starts_match_arm and token == 'if':
            self._end_earlier_arms(token)
        if token in self._block_closers:
            self._state_global('}')
        elif token == 'else':
            self._state = self._after_else
        else:
            self._if_head = token in ('if', 'elseif')
            self._continuation = token == 'elseif'
            self._open_if = (self._reuse_if_for_else and token == 'if'
                             and not self.structure_piles[-1])
            if self._open_if:
                self._state = self._in_if_expression_head
            else:
                self._start_structure_head()

    def _start_structure_head(self):
        if self._head_up_to_brace:
            self.pile_up_within_block()
            self._head = HeadUpToBrace(self.context.current_function)
            self._state = self._in_head_up_to_brace
        else:
            self._state = self._in_structure_head

    def _resume_head(self):
        """Go back to the head around a function literal that has ended."""
        if not self._heads_around_literals or (
                self._heads_around_literals[-1][1] != len(self.structure_piles)):
            return False
        self._head = self._heads_around_literals.pop()[0]
        self._state = self._in_head_up_to_brace
        return True

    def _in_head_up_to_brace(self, token):
        """The `;` of `for i := 0; i < n; i++ {` does not end the structure."""
        if self._head.opens_function_literal(token, self.context.current_function):
            self._heads_around_literals.append((self._head, len(self.structure_piles)))
            self._push_scope()
            self._state = self._state_global
        elif self._head.ends_with(token) or (
                self._head.is_outside_brackets()
                and token in self._structure_keywords):
            self._state = self._state_global
            self._state(token)

    def _template_expression(self, token):
        """Skip the code in a template literal, which is one token, and its }."""
        if token == '}':
            self._state = self._state_global

    def _member_name(self, token):
        """A member named like a structure, promise.catch(f), is not one."""
        self._state = self._state_global
        if token not in self._structure_keywords:
            self._state(token)

    def _end_earlier_arms(self, token):
        """The guard of a match arm has no block. Its level ends when the next arm starts."""
        if self.structure_piles[-1] and self._starts_match_arm(token):
            self.structure_piles[-1] = 0

    def _after_else(self, token):
        """Continue an `else if` chain or reuse an open `if` for plain `else`."""
        if self._aliases:
            token = self._aliases.get(token, token)
        if self._open_if:
            self._open_if = False
            if token not in ('if', '(', '->'):
                self._state = self._state_global
                self._state(token)
                return
        self._if_head = token == 'if'
        self._continuation = True
        self._start_structure_head()
        if token != 'if':
            self._state(token)

    def _in_if_expression_head(self, token):
        # A decision inside the condition needs its own depth.
        if token in self._branch_ends or (self.br_count and token in self._structure_keywords):
            self._open_if = False
            self._state = self._in_structure_head
        self._in_structure_head(token)

    @CodeStateMachine.read_inside_brackets_then("()")
    def _in_structure_head(self, token):
        # File guards do not nest the functions inside them.
        if not self._block_closers or self.context.current_function is not self.context.global_pseudo_function:
            self.pile_up_within_block()
        if self._open_ifs is not None and self._if_head:
            self._remember_if()
        if self._block_closers and token == ')':
            self._state = self._after_head
        elif self._block_closers and token == ':':
            self._after_head(token)
        elif self._guard_body and self._if_head and token == ')':
            self._state = partial(self._in_guard, self._guard_body(self.context, self._global_tokens))
        else:
            self._state = self._state_global
            self._state(token)

    def _in_guard(self, guard, token):
        """Read a ';' where an unbraced guard ends before the next `if`."""
        if not guard.reads(token):
            self._state = self._state_global
            if guard.ends_before(token):
                self._state(';')
            self._state(token)

    def _after_head(self, token):
        self._state = self._state_global
        if token == ':':
            # Later arms of a colon-delimited if share the first arm's block.
            if not self._continuation:
                self._state('{')
            token = ';'
        self._state(token)

    def _block_ending(self, token):
        if self._block_closers and getattr(token, 'is_inline_text', False):
            return  # Text after a closing tag does not separate the statement from its branch.
        if self._aliases and not getattr(token, 'is_member_name', False):
            token = self._aliases.get(token, token)
        # `} finally(e) {` in a class starts a method, not a clause.
        decrement = (token in self._matching_structure_keywords
                     and not getattr(token, 'is_member_name', False)
                     and not (self._block_closers and self.context.current_function
                              is self.context.global_pseudo_function))
        if not (decrement and token in ('else', 'elseif') and self._replace_matching_if()):
            # A callback or initializer can end in a brace before the
            # enclosing expression ends. Keep the matching if until then.
            if (self._open_ifs and not decrement
                    and token not in (';', ')', ']', ',', '.', '?.')):
                self._close_ifs(len(self.structure_piles))
            self._reset_or_decrement_current_scope(decrement=decrement)
        self._state = self._state_global
        self._state(token)


def _init_nested_structure_data(self, *_):
    self.max_nested_structures = 0


patch_append_method(_init_nested_structure_data, FunctionInfo, "__init__")

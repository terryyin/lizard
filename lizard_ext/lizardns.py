"""
This extension counts nested control structures within a function.

The extension is implemented with C++ and Python in mind,
but it is expected to work with other languages supported by Lizard
with its language reader implementing 'nesting_level' metric for tokens.

The code borrows heavily from implementation of Nesting Depth extension
originally written by Mehrdad Meh and Terry Yin.
"""

from lizard import FunctionInfo
from lizard_ext.lizardnd import patch_append_method
from lizard_languages.code_reader import CodeStateMachine
from .indented_structures import count_indented_structures
from .structure_scopes import StructureScopes


DEFAULT_NS_THRESHOLD = 3


def _prefer_reader_structures(read):
    def read_structures(extension, tokens, reader=None):
        track = getattr(reader, 'track_nested_structures', None)
        if track is None:
            return read(extension, tokens, reader)
        track()
        return tokens
    return read_structures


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
    matching_structures = set(['else', 'elif', 'catch', 'finally'])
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
        self._set_structure_keywords(self.structures)

    @_prefer_reader_structures
    def __call__(self, tokens, reader=None):
        if 'python' in getattr(reader, 'language_names', ()):
            return self._indented_structures(tokens, reader)
        if hasattr(reader, 'implied_semicolons'):
            return self._unterminated_statements(tokens, reader)
        return super(LizardExtension, self).__call__(tokens, reader)

    def _start_file(self, reader):
        super(LizardExtension, self)._start_file(reader)
        self._if_head = False
        self._reuse_if_for_else = getattr(reader, 'reuse_if_for_plain_else', False)
        self._open_if = False
        structures = getattr(reader, 'nested_structure_keywords', self.structures)
        if structures is not self._structure_keywords:
            self._set_structure_keywords(structures)

    def _set_structure_keywords(self, structures):
        self._structure_keywords = structures
        self._matching_structure_keywords = self.matching_structures & structures
        # The tokens that _state_global reads; it skips the others.
        self._global_tokens = frozenset(structures) | frozenset((
            '{', ';', '}', 'else', '.', '?.'))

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

    def _indented_structures(self, tokens, reader):
        self.context = reader.context
        yield from count_indented_structures(tokens, reader, self.context, self.structures)

    def _state_global(self, token):
        if token not in self._global_tokens:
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
            self._state = self._block_ending
        elif token in self._structure_keywords:
            if getattr(token, 'is_member_name', False):
                pass                    # member/method name like catch or if
            elif token == 'else':
                self._state = self._after_else
            else:
                self._if_head = token == 'if'
                self._open_if = (self._reuse_if_for_else and token == 'if'
                                 and not self.structure_piles[-1])
                if self._open_if:
                    self._state = self._in_if_expression_head
                else:
                    self._state = self._in_structure_head
        elif token in ('.', '?.'):
            self._state = self._member_name

    def _member_name(self, token):
        """A member named like a structure, promise.catch(f), is not one."""
        self._state = self._state_global
        if token not in self._structure_keywords:
            self._state(token)

    def _after_else(self, token):
        """Continue an `else if` chain or reuse an open `if` for plain `else`."""
        if self._open_if:
            self._open_if = False
            if token not in ('if', '(', '->') and token not in self._branch_ends:
                self._state = self._state_global
                self._state(token)
                return
        self._if_head = token == 'if'
        self._state = self._in_structure_head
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
        self.pile_up_within_block()
        if self._open_ifs is not None and self._if_head:
            self._remember_if()
        self._state = self._state_global
        self._state(token)

    def _block_ending(self, token):
        # `} finally(e) {` in a class starts a method, not a clause.
        decrement = (token in self._matching_structure_keywords
                     and not getattr(token, 'is_member_name', False))
        if not (decrement and token == 'else' and self._replace_matching_if()):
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

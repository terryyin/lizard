"""Count the active control structures in each brace-delimited scope."""

from .extension_base import ExtensionBase


class StructureScopes(ExtensionBase):
    """The active structures of each open scope and the ifs awaiting an else."""

    _use_declaration_depth = False
    _statements_outside = False

    def __init__(self, context):
        super().__init__(context)
        self._body_scopes = None
        self._open_ifs = None
        self._open_if = False
        self.structure_piles = [0]  # Invariant: must always have at least one element

    def _start_file(self, reader):
        super()._start_file(reader)
        self._use_declaration_depth = 'java' in getattr(reader, 'language_names', ())
        # The index in structure_piles of the body of each function.
        self._body_scopes = {} if getattr(reader, 'nested_functions_own_structures', False) else None
        self._statements_outside = getattr(reader, 'statements_outside_functions', False)
        self._open_ifs = [] if getattr(reader, 'semicolon_terminated_branches', False) else None
        self._open_if = False
        self.structure_piles = [0]

    def _read_interpolations(self, tokens, reader):
        """Suspend the enclosing statement while a substitution's own scope is open."""
        self._start_file(reader)
        opening, closing = reader.interpolation_braces
        scopes = []
        ends = None
        if hasattr(reader, 'implied_semicolons'):
            tokens, ends = reader.implied_semicolons(tokens)
        for token in tokens:
            if ends and ends.before_token:
                self._state(';')
            if token is opening:
                scopes.append((self._state, self.br_count, self._open_if, len(self.structure_piles)))
                self._open_if = False
                self._push_scope()
                self._state = self._state_global
                self.br_count = 0
            elif token is closing:
                self._state, self.br_count, self._open_if, pile_count = scopes.pop()
                del self.structure_piles[pile_count:]
            else:
                self._state(token)
            yield token

    def _push_scope(self):
        """Push a new scope level. Safe to call anytime."""
        self.structure_piles.append(0)
        if self._body_scopes is not None:
            self._state = self._enter_scope

    def _enter_scope(self, token):
        """Find the owner of a scope when the reader has read its brace,
        because an arrow function starts at the brace of its body."""
        # The first brace of a function opens its body or a balanced
        # block in its signature, both at the same depth.
        self._body_scopes.setdefault(self.context.current_function, len(self.structure_piles) - 1)
        self._state = self._state_global
        self._state(token)

    def _pop_scope(self):
        """Pop a scope level. Maintains invariant of at least one element."""
        if len(self.structure_piles) > 1:
            if self._open_ifs:
                self._close_ifs(len(self.structure_piles))
            self.structure_piles.pop()

    def _increment_current_scope(self):
        """Increment structure count in current scope. Safe even if piles corrupted."""
        if not self.structure_piles:
            self.structure_piles = [0]  # Restore invariant
        self.structure_piles[-1] += 1

    def _reset_or_decrement_current_scope(self, decrement=False):
        """Reset or decrement current scope counter. Safe even if piles corrupted."""
        if not self.structure_piles:
            self.structure_piles = [0]  # Restore invariant
            return
        if decrement:
            self.structure_piles[-1] -= 1
        else:
            self.structure_piles[-1] = 0

    def pile_up_within_block(self):
        self._increment_current_scope()
        function = self.context.current_function
        levels = self.structure_piles
        # Java's nesting stack records the brace depth at the method
        # declaration. Slot zero is the scope outside those braces.
        if self._use_declaration_depth:
            levels = levels[function.top_nesting_level + 1:]
        elif self._body_scopes is not None and not (
                self._statements_outside and function.top_nesting_level < 0):
            # A function can start inside the structures of another. Statements
            # outside functions have no body, so they keep every scope.
            # Before its body, `for<'a>` in a Rust signature is not a structure.
            levels = levels[self._body_scopes.get(function, len(levels)):]
        cur_level = sum(levels)
        # Is there a path around _state_global?
        if not hasattr(function, "max_nested_structures"):
            function.max_nested_structures = 0
        if function.max_nested_structures < cur_level:
            function.max_nested_structures = cur_level

    def _remember_if(self):
        self._open_ifs.append((len(self.structure_piles), self.structure_piles[-1]))

    def _replace_matching_if(self):
        """The else replaces its if and all the structures in its arm."""
        if self._open_ifs and self._open_ifs[-1][0] == len(self.structure_piles):
            self.structure_piles[-1] = self._open_ifs.pop()[1] - 1
            return True
        return False

    def _close_ifs(self, scope):
        while self._open_ifs and self._open_ifs[-1][0] >= scope:
            self._open_ifs.pop()

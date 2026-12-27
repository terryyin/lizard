"""Find where the body of a control structure ends without a brace."""

from .structure_scopes import StructureScopes


class UnbracedBodies(StructureScopes):
    """Read a body without braces up to the line break that ends it.

    A reader with an unbraced_body turns this on. All other code stays in
    the global state, so only these bodies need the extra work.

    Brackets and lambdas in such a body open a scope of their own. The
    structures in them are nested in the body, but not in each other."""

    def __init__(self, context):
        super().__init__(context)
        self._body = None
        self._body_state = self._state_global
        self._inner_scopes = []
        self._undecided = []

    def _start_file(self, reader):
        super()._start_file(reader)
        self._body = getattr(reader, 'unbraced_body', None)
        self._body_state = self._first_body_token if self._body else self._state_global
        self._inner_scopes = []  # (bracket, depth, in supertypes) in the bodies around this token
        self._undecided = []
        if self._body:
            self._open_ifs = []

    def _first_body_token(self, token):
        if token != ')':
            self._body.start()
            self._state = self._state_global if token == '{' else self._unbraced_body
            self._state(token)

    def _continue_body(self, previous):
        self._body.start(previous)
        self._state = self._unbraced_body

    def _unbraced_body(self, token):
        in_group = self._in_group()
        ends = self._body.ends_before(token, in_group)
        if self._body.undecided:
            self._undecided.append(token)
            return
        if in_group and token in (')', ']'):
            self._close_inner_scope()
            return
        if ends:
            self._end_structures()
            if not in_group:
                self._leave_body(token)
                return
        self._undecided = []
        if token == '}':
            while self._in_group():  # A bracket without an end does not outlive the block.
                self._close_inner_scope()
        if token in ('(', '[', '{'):
            self._open_inner_scope(token)
        elif token in self._global_tokens and token != '.' and not getattr(token, 'is_member_name', False):
            if token == 'else':
                self._close_ifs(len(self.structure_piles) + 1)
                self._replace_matching_if()
            self._state = self._state_global
            self._state(token)

    def _leave_body(self, token):
        """The body ended before the undecided tokens. Read them again."""
        tokens, self._undecided = self._undecided + [token], []
        self._state = self._state_global
        for token in tokens:
            self._state(token)

    def _else_without_brace(self, token):
        """The `else` has replaced its `if`, so it takes the same level."""
        if self.structure_piles[-1] > 0 and self._body.starts_arm(token):
            self._end_structures()
        self._continuation = True
        self._if_head = token == 'if'
        if self._if_head:
            self._state = self._in_structure_head
        else:
            self.pile_up_within_block()
            self._body_state(token)

    def _remember_if(self):
        # After a decision in the condition, the `else` needs its own depth.
        if not self._body or self._open_if or self._continuation or self.structure_piles[-1] > 1:
            super()._remember_if()

    def _end_structures(self):
        self._close_ifs(len(self.structure_piles))
        self._reset_or_decrement_current_scope()

    def _open_inner_scope(self, bracket):
        self._push_scope()
        self._inner_scopes.append((bracket, len(self.structure_piles), self._body.in_supertypes))
        self._body.in_supertypes = False
        if bracket == '{':
            self._state = self._state_global

    def _close_inner_scope(self):
        self._pop_scope()
        self._body.in_supertypes = self._inner_scopes.pop()[2]

    def _in_group(self):
        """Whether the innermost scope is a bracket in an unbraced body."""
        scopes = self._inner_scopes
        return bool(scopes) and scopes[-1][1] == len(self.structure_piles) and scopes[-1][0] != '{'

    def _resume_body(self):
        """The brace of a lambda has closed. The body around it goes on."""
        scopes = self._inner_scopes
        if scopes[-1][1] <= len(self.structure_piles):
            return False
        scopes.pop()
        self._continue_body('}')
        return True

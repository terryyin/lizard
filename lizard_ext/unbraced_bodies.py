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

    def _start_file(self, reader):
        super()._start_file(reader)
        self._body = getattr(reader, 'unbraced_body', None)
        self._body_state = self._first_body_token if self._body else self._state_global
        self._inner_scopes = []  # (bracket, depth, open if) in the bodies around this token

    def _first_body_token(self, token):
        if token != ')':
            self._body.start()
            self._state = self._state_global if token == '{' else self._unbraced_body
            self._state(token)
        elif self._continuation and not self._if_head:
            self._continue_body(token)  # The body of an `else` can start with a group.

    def _continue_body(self, previous):
        self._body.start(previous)
        self._state = self._unbraced_body

    def _unbraced_body(self, token):
        in_group = self._in_group()
        ends = self._body.ends_before(token, in_group)
        if in_group and token in (')', ']'):
            self._close_inner_scope()
            return
        if ends:
            self._end_structures()
            if not in_group:
                self._state = self._state_global
                self._state(token)
                return
        if token == '}':
            while self._in_group():  # A bracket without an end does not outlive the block.
                self._close_inner_scope()
        if token in ('(', '[', '{'):
            self._open_inner_scope(token)
        elif token in self._global_tokens and token != '.' and not getattr(token, 'is_member_name', False):
            self._state = self._state_global
            self._state(token)

    def _end_structures(self):
        self._open_if = False
        self._reset_or_decrement_current_scope()

    def _open_inner_scope(self, bracket):
        self._push_scope()
        self._inner_scopes.append((bracket, len(self.structure_piles), self._open_if))
        self._open_if = False
        if bracket == '{':
            self._state = self._state_global

    def _close_inner_scope(self):
        self._pop_scope()
        self._open_if = self._inner_scopes.pop()[2]

    def _in_group(self):
        """Whether the innermost scope is a bracket in an unbraced body."""
        scopes = self._inner_scopes
        return bool(scopes) and scopes[-1][1] == len(self.structure_piles) and scopes[-1][0] != '{'

    def _resume_body(self):
        """The brace of a lambda has closed. The body around it goes on."""
        scopes = self._inner_scopes
        if scopes[-1][1] <= len(self.structure_piles):
            return False
        self._open_if = scopes.pop()[2]
        self._continue_body('}')
        return True

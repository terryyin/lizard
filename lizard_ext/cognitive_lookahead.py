"""Judgments that wait for the next token: recursive calls and labels."""

from lizard_languages.javascript_expression import FunctionCallParen


class _NextTokenJudgments(object):
    """Remember a word until the next token decides whether it counts."""

    def _arm_word(self, token):
        """Remember identifiers that may need the next token to be judged:
        a call to the function itself and a ``break``/``continue`` label."""
        state = self.state
        function = self.function
        profile = self.profile
        # The reader may still be appending to the name (``A`` -> ``A::f``),
        # so it is compared on every candidate token.
        if token in function.name and (
                (profile.path_operators and self._completes_own_path(token))
                or token == function.unqualified_name
                or (profile.self_is_parameter
                    and state.prev in profile.member_access
                    and function.name.endswith(('.' + token, ':' + token)))):
            previous = state.prev
            # A grouped or type-asserted optional receiver could be `this`.
            if previous in profile.member_access or (
                    previous == '?.' and profile.optional_chaining
                    and state.prev2 not in (')', '!')):
                calls = self._reaches_own_object(token)
            elif profile.methods_need_receiver and '::' in function.name:
                calls = False
            else:
                calls = getattr(token, 'is_member_name', False) or not (
                    profile.reserved_structures
                    and self._is_structure(token))
            if calls:
                state.pending_call = True
                state.pending += 1
        if token in profile.jumps and \
                not getattr(token, 'is_member_name', False):
            state.pending_jump_line = self.line
            state.pending += 1

    def _reaches_own_object(self, token):
        """The receiver before the member operator is the current object, its
        class, or the table that the function is declared in."""
        profile = self.profile
        function = self.function
        receiver = self.state.prev2
        if profile.path_operators and self.state.own_path == function.name.replace(':', '.'):
            return True
        if self.state.prev == '::':
            return receiver in profile.static_references
        return receiver in profile.self_references and (
            not profile.self_is_parameter
            or function.parameters[:1] == [receiver]
            or function.name.endswith(':' + token))    # ``function M:f()``

    def _completes_own_path(self, token):
        """Follow ``M.sub.f`` while it spells the name of the function."""
        state = self.state
        operators = self.profile.path_operators
        if token in operators:
            return False
        # Lua calls ``M:f`` as ``M.f(M)`` too.
        name = self.function.name.replace(':', '.')
        path = ''
        if state.prev in operators and state.prev2 not in operators:    # no ``..``
            # A part that is not in the name leaves an older path behind.
            if state.own_path and state.own_path.endswith(state.prev2):
                path = (state.own_path + state.prev + token).replace(':', '.')
        elif state.prev is not None:    # the declaration is no call
            path = token
        if not name.startswith(path) or (
                path == token and token in self.function.parameters):
            path = ''       # another path, or a parameter that hides the table
        state.own_path = path
        return path == name

    def _is_structure(self, token):
        profile = self.profile
        return (token in profile.ifs or token in profile.loops
                or token in profile.switches or token in profile.catches
                or token in getattr(self.reader, 'reserved_operators', ()))

    def _resolve_pending(self, token):
        state = self.state
        optional_call = state.pending_optional_call
        if optional_call is not None:
            # Only a call can have type arguments after `?.`.
            if token.startswith(('(', '<')) and not state.recursed:
                self.possible_recursions.append((self.function, state, optional_call))
            state.pending_optional_call = None
            state.pending -= 1
        if (state.pending_call and token == '?.' and state.prev2 not in ('.', '?.')
                and getattr(token, 'function', None) is self.function):
            state.pending_call = False
            state.pending_optional_call = token
        if state.pending_call:
            state.pending_call = False
            state.pending -= 1
            if token == '(' and not state.recursed:
                if isinstance(token, FunctionCallParen):
                    self.possible_recursions.append((self.function, state, token))
                else:
                    state.recursed = True
                    self._fundamental()
        if state.pending_jump_line is not None:
            if token not in (';', '}') and \
                    self.line == state.pending_jump_line:
                self._fundamental()
            state.pending_jump_line = None
            state.pending -= 1

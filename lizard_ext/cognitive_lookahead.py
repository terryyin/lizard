"""Judgments that wait for the next token: recursive calls and labels."""

from .cognitive_profile import _MEMBER_ACCESS, _SELF_REFERENCES
from lizard_languages.javascript_expression import FunctionCallParen


class _NextTokenJudgments(object):
    """Remember a word until the next token decides whether it counts."""

    def _arm_word(self, token):
        """Remember identifiers that may need the next token to be judged:
        a call to the function itself and a ``break``/``continue`` label."""
        state = self.state
        function = self.function
        # The reader may still be appending to the name (``A`` -> ``A::f``),
        # so it is compared on every candidate token.
        if token in function.name and token == function.unqualified_name:
            previous = state.prev
            # A grouped or type-asserted optional receiver could be `this`.
            if previous in _MEMBER_ACCESS or (
                    previous == '?.' and self.profile.optional_chaining
                    and state.prev2 not in (')', '!')):
                calls = previous != '::' and state.prev2 in _SELF_REFERENCES
            else:
                calls = getattr(token, 'is_member_name', False) or not (
                    self.profile.reserved_structures
                    and self._is_structure(token))
            if calls:
                state.pending_call = True
                state.pending += 1
        if token in self.profile.jumps and \
                not getattr(token, 'is_member_name', False):
            state.pending_jump_line = self.line
            state.pending += 1

    def _is_structure(self, token):
        profile = self.profile
        return (token in profile.ifs or token in profile.loops
                or token in profile.switches or token in profile.catches
                or token in getattr(self.reader, 'reserved_operators', ()))

    def _resolve_pending(self, token):
        state = self.state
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

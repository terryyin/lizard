"""C++ operator names whose punctuation is not an expression separator."""


class _OperatorNames(object):
    """Keep the punctuation of ``operator,`` and the like out of expressions.

    C++ sources name operators; in C, ``operator`` is an ordinary
    identifier.  In a shared header the token after the comma decides.
    """

    def _init_operator_names(self, reader, profile):
        self.cpp_operator_names = False
        self.operator_comma_followers = ()
        if profile.track_ternary_arms:
            self.cpp_operator_names = reader.cpp_operator_names
            self.operator_comma_followers = reader.operator_comma_followers

    def _after_operator_name(self):
        """Whether the previous token is the punctuation of ``operator<``,
        ``operator,`` or the like."""
        return self.profile.track_ternary_arms and \
            self.state.prev2 == 'operator'

    def _operator_punctuation(self, token):
        """Whether *token* belongs to, or may belong to, an operator name."""
        state = self.state
        if not (self.profile.track_ternary_arms and token in (',', '=')
                and state.prev == 'operator'):
            return False
        if self.cpp_operator_names or state.prev2 == '::':
            return True
        if token == ',' and self.operator_comma_followers:
            state.pending_operator_comma = True
            state.pending += 1
            return True
        return False

    def _resolve_operator_comma(self, token):
        """A token that can start a C operand makes the comma a separator."""
        state = self.state
        state.pending_operator_comma = False
        state.pending -= 1
        if token not in self.operator_comma_followers:
            state.logical.pop(state.pdepth, None)
            self._separate_peers()

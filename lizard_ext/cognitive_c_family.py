"""C, C++ and Objective-C rules for cognitive complexity."""

from lizard_languages.clike_brackets import bracket_spelling

from .cognitive_brace import _BraceCounter
from .cognitive_frames import BODY, BODY_ATTRIBUTE, BODY_PENDING, BODY_PREFIX
from .cognitive_profile import _NOT_TERNARY_NEXT, _is_word


class _CFamilyCounter(_BraceCounter):
    """Ternary arms end at their own brace and bracket depth."""

    _colon_ends_false_arm = True  # A case label or Objective-C selector.
    _not_ternary_next = _NOT_TERNARY_NEXT - {'&&'}  # GNU ``? &&label``
    _operator_keyword = 'operator'

    def __init__(self, reader, profile, gated):
        super().__init__(reader, profile, gated)
        self.cpp_operator_names = reader.cpp_operator_names
        self.operator_comma_followers = reader.operator_comma_followers

    def _bracket_spelling(self, token):
        return bracket_spelling(token) or token

    def _separate_peers(self):
        self._pop_expression_frames(peer_separator=True, same_brace=True)

    def _separator_ends_ternary(self, frame):
        # A comma in the true arm belongs to that arm.
        return frame.conditional_alternate

    def _start_body(self, top, token):
        if top.phase != BODY_PENDING:
            return self._body_prefix(top, token)
        # A leading word or '[' may introduce a label or attribute.
        if (token == '[' and self.profile.lambda_style == 'cpp' or
                token not in self.actions and _is_word(token)):
            top.phase = BODY_PREFIX
            return True
        return super()._start_body(top, token)

    def _body_prefix(self, top, token):
        """Keep the body pending across a label or a balanced attribute."""
        state = self.state
        if top.phase == BODY_ATTRIBUTE:
            if state.pdepth == top.pdepth:
                state.lambda_scan = None  # The final ] does not end a capture.
                top.phase = BODY_PENDING
        elif token == '[' and state.pdepth == top.pdepth + 2:
            top.phase = BODY_ATTRIBUTE
        elif token == ':' and _is_word(state.prev):
            top.phase = BODY_PENDING
        else:
            top.phase = BODY
            return False
        return True

    def _consume_double_ampersand(self):
        state = self.state
        if state.prev in ('?', ':') or (
                state.prev == '=' and not self._after_operator_name()):
            return True  # GNU label address at the start of an operand.
        if state.lambda_scan != 'params':  # ``[](T&& t)``: a type
            state.pending_logical = self._resolve_pending_logical
            state.pending_logical_word = False
        return True

    def _resolve_pending_logical(self, token):
        """C++: ``T&& x = ...`` and ``auto&& x : v`` are not logical ands."""
        state = self.state
        if not state.pending_logical_word and _is_word(token):
            state.pending_logical_word = True
            return True
        state.pending_logical = None
        if not (state.pending_logical_word and token in ('=', ':')):
            self._logical_operator('&&')
        state.pending_logical_word = False
        return False

    # In C, ``operator`` is an ordinary identifier. In a shared header
    # the token after the comma decides whether it names a C++ operator.

    def _after_operator_name(self):
        """Whether the previous token is the punctuation of ``operator<``,
        ``operator,`` or the like."""
        return self.state.prev2 == self._operator_keyword

    def _operator_punctuation(self, token):
        """Whether *token* belongs to, or may belong to, an operator name."""
        if token not in (',', '='):
            return False
        state = self.state
        if self.cpp_operator_names or state.prev2 == '::':
            return True
        if token == ',' and self.operator_comma_followers:
            state.pending_operator_comma = True
            state.pending += 1
            return True
        return False

    def _resolve_pending(self, token):
        if self.state.pending_operator_comma:
            self._resolve_operator_comma(token)
        super()._resolve_pending(token)

    def _resolve_operator_comma(self, token):
        """A token that can start a C operand makes the comma a separator."""
        state = self.state
        state.pending_operator_comma = False
        state.pending -= 1
        if token not in self.operator_comma_followers:
            state.logical.pop(state.pdepth, None)
            self._separate_peers()

"""Control heads and their transition into bodies in brace languages."""

from .cognitive_counter import (
    _ATTRIBUTE_END, _INTERPOLATION_END, _ROUTED_ATTRIBUTE_END, _is_markup,
    _markup_opens_jsx_attribute)
from .cognitive_frames import (
    BODY, BODY_ATTRIBUTE, BODY_PENDING, BODY_PREFIX, BRACE_HEAD, HEAD,
    PAREN_HEAD)
from .cognitive_profile import _is_word


class _BraceHeads(object):
    """Advance a control structure from its header to its body."""

    def _in_head(self, top, token):
        """Advance the head of the innermost structure; True if consumed."""
        state = self.state
        if top.phase == BODY_PENDING:
            return self._start_body(top, token)
        if top.phase == HEAD:
            # In a ternary-capable brace header, '(' can group just an operand.
            if token == '(' and (self.profile.paren_heads or
                                 not self.profile.ternary):
                top.phase = PAREN_HEAD
                top.pdepth = state.pdepth - 1
                return True
            if self.profile.paren_heads:
                if token == '{' and state.pdepth == top.pdepth:
                    self._open_braced_body(top)
                return True
            top.phase = BRACE_HEAD
        if token == ')' and top.phase == PAREN_HEAD and \
                state.pdepth == top.pdepth:
            top.phase = BODY_PENDING
        elif (token == '{' and top.phase == BRACE_HEAD
              and state.pdepth == top.pdepth and state.depth == top.depth):
            self._pop_ternaries()
            self._open_braced_body(top)
        elif top.phase in (BODY_PREFIX, BODY_ATTRIBUTE):
            return self._body_prefix(top, token)
        else:
            return self._in_head_expression(top, token)
        return True

    def _in_head_expression(self, top, token):
        if not self.profile.ternary:
            return True
        if _is_markup(token):
            if _markup_opens_jsx_attribute(token):
                self._open_block()
        elif token in ('{', '${'):
            self._open_block()
        elif (token == '}' or token is _INTERPOLATION_END
              or token is _ATTRIBUTE_END or token is _ROUTED_ATTRIBUTE_END):
            if self.state.depth > top.depth:
                self._close_block()
        elif token in (',', ';'):
            self._pop_expression_frames(peer_separator=True, same_brace=True)
        return token != '?'

    def _start_body(self, top, token):
        if token == '{':
            self._open_braced_body(top)
            return True
        if top.kind == 'else' and token in self.profile.ifs:
            top.kind = 'else if'        # hybrid: already counted, no penalty
            top.phase = HEAD
            top.pdepth = self.state.pdepth
            return True
        # A leading word or '[' needs one more token to identify a label or attribute.
        if self.profile.track_ternary_arms and (
                (token == '[' and self.profile.lambda_style == 'cpp') or
                (token not in self.actions and _is_word(token))):
            top.phase = BODY_PREFIX
            return True
        top.phase = BODY
        top.braced = False
        top.depth = self.state.depth
        return False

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

    def _open_braced_body(self, frame):
        self.state.depth += 1
        frame.phase = BODY
        frame.braced = True
        frame.depth = self.state.depth

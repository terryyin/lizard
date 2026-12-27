"""Control heads and their transition into bodies in brace languages."""

from .cognitive_counter import (
    _ATTRIBUTE_END, _ROUTED_ATTRIBUTE_END, _is_markup,
    _markup_opens_jsx_attribute)
from .cognitive_frames import (
    BODY, BODY_ATTRIBUTE, BODY_PENDING, BODY_PREFIX, BRACE_HEAD, HEAD,
    PAREN_HEAD)


class _BraceHeads(object):
    """Advance a control structure from its header to its body."""

    def _in_head(self, top, token):
        """Advance the head of the innermost structure; True if consumed."""
        state = self.state
        if top.phase in (BODY_PENDING, BODY_PREFIX, BODY_ATTRIBUTE):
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
        else:
            return self._in_head_expression(top, token)
        return True

    def _in_head_expression(self, top, token):
        if not self.profile.ternary:
            return True
        if _is_markup(token):
            if _markup_opens_jsx_attribute(token):
                self._open_block()
        elif token == '{':
            self._open_block()
        elif token == '}' or token is _ATTRIBUTE_END or token is _ROUTED_ATTRIBUTE_END:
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
        top.phase = BODY
        top.braced = False
        top.depth = self.state.depth
        return False

    def _open_braced_body(self, frame):
        self.state.depth += 1
        frame.phase = BODY
        frame.braced = True
        frame.depth = self.state.depth


class _ConditionalHeads(object):
    """Count an ``if``, ``when`` or ``match`` that is an operand in a header."""

    def _in_head(self, top, token):
        if top.phase == HEAD and token == '(':
            # `case page if ready => show(page)`: no brackets of a header.
            top.follows_keyword = self.state.prev in self.actions
        return super()._in_head(top, token)

    def _in_head_expression(self, top, token):
        if not top.follows_keyword:
            return super()._in_head_expression(top, token)
        if token == '{':
            self._open_block()
        elif token == '}':
            if self.state.depth > top.depth:
                self._close_block()
        else:
            return token == 'if' and self._is_generator_guard(top)
        return True

    def _is_generator_guard(self, top):
        """``for (x <- xs if x > 0)``: a filter, not an expression."""
        state = self.state
        return (top.kind == 'loop' and state.depth == top.depth
                and state.pdepth == top.pdepth + 1
                and (state.prev == ';' or self._ends_operand(state.prev)))

    def _structural(self):
        # A structure only adds to nesting once its body begins.
        self._add(1 + sum(frame.phase != PAREN_HEAD for frame in self.state.frames))

    def _close_bracket(self):
        super()._close_bracket()
        state = self.state
        frames = state.frames
        while (frames and frames[-1].pdepth > state.pdepth
               and any(frame.phase == PAREN_HEAD for frame in frames)):
            frames.pop()        # A branch without braces ends here.

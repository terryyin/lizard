"""Ternary frames that end with their expression, not with a statement."""

from .cognitive_frames import BRACE_HEAD, BODY, PAREN_HEAD


class _ExpressionFrames(object):
    """Open and close ternaries by bracket depth and peer separators."""

    _colon_ends_false_arm = False

    def _start_ternary(self):
        if self._head_phase(PAREN_HEAD, BRACE_HEAD):
            # The header's structure only adds to nesting once its body begins.
            self._add(len(self.state.frames))
        else:
            self._structural()
        self._push('ternary', BODY)

    def _pop_expression_frames(self, peer_separator=False, same_brace=False):
        """End ternaries at a closing bracket or a separator at their depth."""
        state = self.state
        frames = state.frames
        while frames and frames[-1].kind == 'ternary':
            frame = frames[-1]
            if same_brace and frame.depth != state.depth:
                break
            if frame.pdepth > state.pdepth or (
                    peer_separator and frame.pdepth == state.pdepth
                    and self._separator_ends_ternary(frame)):
                frames.pop()
            else:
                break

    def _separate_peers(self):
        """An expression comma ends the completed ternaries of its operand."""
        self._pop_expression_frames(peer_separator=True)

    def _separator_ends_ternary(self, frame):
        return True

    def _pop_ternaries(self, same_statement=False):
        frames = self.state.frames
        while frames and frames[-1].kind == 'ternary':
            if same_statement and not self._at_statement_depth(frames[-1]):
                break
            frames.pop()

    def _conditional_alternate(self):
        """Close complete conditionals in the current true arm."""
        state = self.state
        frames = state.frames
        keep = len(frames)
        while keep:
            frame = frames[keep - 1]
            if (frame.kind != 'ternary' or frame.pdepth != state.pdepth
                    or frame.depth != state.depth):
                break
            if not frame.conditional_alternate:
                del frames[keep:]
                frame.conditional_alternate = True
                return
            keep -= 1
        if self._colon_ends_false_arm:
            del frames[keep:]

"""Statement boundaries in brace languages."""

from .cognitive_frames import BODY, BODY_PENDING, BRACE_HEAD


class _BraceStatements(object):
    """End logical sequences and braceless bodies where a statement ends."""

    def _new_line(self, line, token):
        state = self.state
        if state.logical and not state.pdepth and self._ends_logical_sequence(token):
            state.logical.pop(0, None)
        state.line = line
        if not self.profile.newline_ends_statement or state.pdepth or \
                state.prev == ',':
            return
        if (state.logical and self.profile.nested_functions
                and self.reader.starts_statement_after_operand(token, state.prev, state.prev2)):
            state.logical.pop(0, None)
        if state.frames and not state.frames[-1].closing:
            top = state.frames[-1]
            if top.phase == BODY and not top.braced:
                if top.kind == 'ternary' and self._head_phase(BRACE_HEAD):
                    return
                if self.profile.nested_functions and self.reader.continues_conditional(
                        state.prev, token, top.kind == 'ternary'):
                    return
                self._statement_end()

    def _ends_logical_sequence(self, token):
        """True if the first token of a new line starts another expression."""
        starts = getattr(self.reader, 'starts_new_logical_sequence', None)
        return starts and starts(self.state.prev, token)

    def _statement_end(self):
        """Finish the braceless bodies around a statement boundary."""
        self._pop_ternaries(same_statement=True)
        frames = self.state.frames
        for frame in reversed(frames):
            if frame.braced or not self._at_statement_depth(frame) or \
                    frame.phase not in (BODY_PENDING, BODY):
                break
            frame.phase = BODY
            frame.closing = True

    def _end_class_field(self):
        state = self.state
        state.logical.pop(state.pdepth, None)
        frames = state.frames
        while (frames and frames[-1].kind == 'ternary'
               and frames[-1].depth == state.depth
               and frames[-1].pdepth == state.pdepth):
            frames.pop()

    def _semicolon(self):
        if self.state.frames:
            self._statement_end()

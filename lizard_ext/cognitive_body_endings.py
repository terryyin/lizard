"""Finished bodies and the tokens that continue their structures."""

from .cognitive_frames import BODY, BODY_PENDING, _IF_LIKE


class _BodyEndings(object):
    """Mark the bodies that end, then bind or pop them at the next token."""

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

    def _block_closed(self):
        """A '}' has just brought the brace depth down to state.depth."""
        state = self.state
        frames = state.frames
        closed_control_body = False
        while frames and frames[-1].depth > state.depth:
            frame = frames[-1]
            if frame.braced and frame.depth == state.depth + 1 and \
                    frame.kind != 'lambda':
                frame.closing = True   # this '}' ends its body
                closed_control_body = True
                break
            frames.pop()               # lived inside the closed block
        if state.pdepth and not closed_control_body:
            return
        index = len(frames) - 1
        while index >= 0 and frames[index].closing:
            index -= 1
        while index >= 0:              # braceless bodies made of this block
            frame = frames[index]
            if (frame.braced or not self._at_statement_depth(frame)
                    or frame.phase != BODY or frame.kind == 'ternary'):
                break
            frame.closing = True
            index -= 1

    def _resolve_closing(self, token):
        """Now that the token after a finished body is known, decide whether
        it continues that structure.  Returns True if the token is consumed."""
        state = self.state
        frames = state.frames
        bound = False
        if getattr(token, 'is_member_name', False):
            pass                        # `o.else`: no continuation
        elif token == 'else':
            bound = self._bind(_IF_LIKE)
        elif token in self.profile.catches or token == 'finally':
            self._bind(('catch',))
            bound = True                # continues the enclosing try statement
        elif token == 'while' and self._bind(('do',)):
            state.do_tail = True
            bound = True
        if bound:
            for frame in frames:
                frame.closing = False
        else:
            while frames and frames[-1].closing:
                frames.pop()
        if bound and token == 'else':
            self._hybrid()
            self._push('else', BODY_PENDING)
            return True
        return False

    def _bind(self, kinds):
        """Pop the innermost finished frame of the given kinds, and the
        finished frames above it.  Returns False if there is none."""
        frames = self.state.frames
        for index in range(len(frames) - 1, -1, -1):
            if not frames[index].closing:
                return False
            if frames[index].kind in kinds:
                del frames[index:]
                return True
        return False

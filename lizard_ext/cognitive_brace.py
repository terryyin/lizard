"""Brace, parenthesis, and semicolon nesting for cognitive complexity."""

from .cognitive_actions import _BraceActions
from .cognitive_counter import _Counter, _ROUTED_ATTRIBUTE_END
from .cognitive_expression import _ExpressionFrames
from .cognitive_frames import (
    BODY, BODY_PENDING, BRACE_HEAD, PAREN_HEAD, _Frame, _IF_LIKE)
from .cognitive_heads import _BraceHeads
from .cognitive_operator import _OperatorNames
from .cognitive_profile import _EXPRESSION_BREAKERS, _LAMBDA_TRIGGERS, _is_word
from lizard_languages.clike_brackets import (
    BRACKET_DIGRAPHS, BRACKET_DIGRAPH_STARTS, SPLICED_DIGRAPH_LENGTH,
    bracket_spelling)


class _BraceCounter(_BraceActions, _BraceHeads, _ExpressionFrames,  # pylint: disable=R0904
                    _OperatorNames, _Counter):
    """Nesting from braces, parentheses and semicolons (C-like languages).

    A structure is a frame: its *head* (``if (...)``) is followed by a body
    that is either braced or a single statement.  A finished body waits one
    token before its frame is popped, so that ``else``, ``catch``,
    ``finally`` and the ``while`` of a ``do`` bind to the right structure.
    """

    def __init__(self, reader, profile, gated):
        super(_BraceCounter, self).__init__(reader, profile, gated)
        self.lambda_triggers = _LAMBDA_TRIGGERS[profile.lambda_style]
        self.actions = self._keyword_actions(profile)
        self._init_operator_names(reader, profile)
        if not profile.nesting:
            self._process = self._process_flat

    def _process(self, token):  # pylint: disable=E0202
        if token is _ROUTED_ATTRIBUTE_END:
            top = self._top_structure()
            if top is not None and top.phase in (PAREN_HEAD, BRACE_HEAD):
                self._in_head_expression(top, token)
            return
        if token == '?' and getattr(token, 'is_optional', False):
            return
        state = self.state
        line = self.line
        if line != state.line:
            self._new_line(line)
        if state.pending:
            if state.pending_operator_comma:
                self._resolve_operator_comma(token)
            self._resolve_pending(token)
        bracket = token  # The lambda scan keeps the original spelling.
        if _is_word(token):
            self._arm_word(token)
        elif (token in BRACKET_DIGRAPHS or
              len(token) >= SPLICED_DIGRAPH_LENGTH and
              token[0] in BRACKET_DIGRAPH_STARTS) and \
                self.profile.track_ternary_arms:
            bracket = bracket_spelling(token) or token
        if state.pending_logical is not None:
            if self._resolve_pending_logical(token):
                return
        if state.pending_ternary:
            self._resolve_pending_ternary(token)
        frames = state.frames
        if frames and frames[-1].closing:
            if self._resolve_closing(token):
                return
        alternate = token == ':' and (  # GNU ``?:`` omits the middle operand
            getattr(token, 'is_conditional_colon', False) or
            not self.profile.tagged_colons and state.prev != '?')
        if alternate and not self.profile.track_ternary_arms:
            self._conditional_alternate()
        if token in self.logical_ops:
            if token == '&&' and self.profile.rvalue_refs:
                if self.profile.track_ternary_arms and (
                        state.prev in ('?', ':') or state.prev == '=' and
                        not self._after_operator_name()):
                    return  # GNU label address at the start of an operand.
                if state.lambda_scan != 'params':   # ``[](T&& t)``: a type
                    state.pending_logical = token
                    state.pending_logical_word = False
                return
            self._logical_operator(token)
        elif token in _EXPRESSION_BREAKERS:
            if self._operator_punctuation(token):
                return
            state.logical.pop(state.pdepth, None)
        if bracket in ('(', '['):
            self._open_bracket()
        elif bracket in (')', ']'):
            self._close_bracket()
            self._pop_expression_frames()
        if state.lambda_scan is not None or token in self.lambda_triggers:
            if self._scan_lambda(token):
                return
        if alternate and self.profile.track_ternary_arms:
            self._conditional_alternate()   # once the lambda scan saw it
        if frames:
            top = frames[-1]
            if top.kind == 'ternary':
                top = self._top_structure()
            if top is not None and top.phase != BODY and \
                    self._in_head(top, bracket):
                return
        if token == ',':
            self._separate_peers()
        action = self.actions.get(token)
        if action is not None and \
                not getattr(token, 'is_member_name', False):
            action()

    # -- statement boundaries ---------------------------------------------------

    def _new_line(self, line):
        state = self.state
        state.line = line
        if not self.profile.newline_ends_statement or state.pdepth or \
                state.prev == ',':
            return
        if state.frames and not state.frames[-1].closing:
            top = state.frames[-1]
            if top.phase == BODY and not top.braced:
                if top.kind == 'ternary' and self._head_phase(BRACE_HEAD):
                    return
                self._statement_end()

    def _top_structure(self):
        for frame in reversed(self.state.frames):
            if frame.kind != 'ternary':
                return frame
        return None

    def _head_phase(self, *phases):
        top = self._top_structure()
        return top is not None and top.phase in phases

    def _at_statement_depth(self, frame):
        state = self.state
        return frame.depth == state.depth and (
            not self.profile.track_ternary_arms or frame.pdepth == state.pdepth)

    def _statement_end(self):
        """Finish the braceless bodies around a statement boundary."""
        self._pop_ternaries(same_statement=self.profile.track_ternary_arms)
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
        if state.pdepth and not (
                self.profile.track_ternary_arms and closed_control_body):
            return
        index = len(frames) - 1
        while index >= 0 and frames[index].closing:
            index -= 1
        while index >= 0:              # braceless bodies made of this block
            frame = frames[index]
            if (frame.braced or not self._at_statement_depth(frame)
                    or frame.phase != BODY or
                    (self.profile.track_ternary_arms and frame.kind == 'ternary')):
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

    def _in_switch_body(self):
        top = self._top_structure()
        return (top is not None and top.kind == 'switch' and
                top.phase == BODY and top.depth == self.state.depth)

    def _push(self, kind, phase):
        state = self.state
        frame = _Frame(kind, phase, depth=state.depth, pdepth=state.pdepth)
        state.frames.append(frame)
        return frame

    def _open_block(self):
        self.state.depth += 1

    def _close_block(self):
        self.state.depth = max(0, self.state.depth - 1)
        self._block_closed()

    def _semicolon(self):
        state = self.state
        if state.frames and (not state.pdepth or self.profile.track_ternary_arms):
            self._statement_end()

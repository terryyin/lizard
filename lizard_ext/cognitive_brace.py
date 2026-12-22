"""Brace, parenthesis, and semicolon nesting for cognitive complexity."""

from lizard_languages.clike_brackets import (
    BRACKET_DIGRAPHS, BRACKET_DIGRAPH_STARTS, SPLICED_DIGRAPH_LENGTH)

from .cognitive_actions import _BraceActions
from .cognitive_counter import _Counter, _ROUTED_ATTRIBUTE_END
from .cognitive_expression import _ExpressionFrames
from .cognitive_frames import (
    BODY, BODY_PENDING, BRACE_HEAD, PAREN_HEAD, _Frame, _IF_LIKE)
from .cognitive_heads import _BraceHeads
from .cognitive_profile import _EXPRESSION_BREAKERS, _LAMBDA_TRIGGERS, _is_word


class _BraceCounter(_BraceActions, _BraceHeads, _ExpressionFrames,  # pylint: disable=R0904
                    _Counter):
    """Nesting from braces, parentheses and semicolons (C-like languages).

    A structure is a frame: its *head* (``if (...)``) is followed by a body
    that is either braced or a single statement.  A finished body waits one
    token before its frame is popped, so that ``else``, ``catch``,
    ``finally`` and the ``while`` of a ``do`` bind to the right structure.
    """

    _operator_keyword = ''

    def __init__(self, reader, profile, gated):
        super(_BraceCounter, self).__init__(reader, profile, gated)
        self.lambda_triggers = _LAMBDA_TRIGGERS[profile.lambda_style]
        self.actions = self._keyword_actions(profile)
        if profile.not_ternary_next is not None:
            self._not_ternary_next = profile.not_ternary_next
        if not profile.nesting:
            self._process = self._process_flat
        self.expression_breakers = _EXPRESSION_BREAKERS
        if not profile.ternary:
            # Scala operators and Rust error propagation keep the sequence.
            self.expression_breakers = _EXPRESSION_BREAKERS - {'?'}

    def _process(self, token):  # pylint: disable=E0202
        if token is _ROUTED_ATTRIBUTE_END:
            top = self._top_structure()
            if top is not None and top.phase in (PAREN_HEAD, BRACE_HEAD):
                self._in_head_expression(top, token)
            return
        if token == '?' and getattr(token, 'is_optional', False):
            return
        # A plain comma is a str. Asking the instance for the mark on every
        # comma missed the paired bound. Other subclasses can spell ','.
        if type(token) is not str:
            if token == ',' and getattr(type(token), 'is_type_argument_comma', False):
                return
            if (getattr(token, 'is_class_field_boundary', False)
                    and (self.line != self.state.line or token == ';')):
                self._end_class_field()
        state = self.state
        line = self.line
        if line != state.line:
            self._new_line(line, token)
        if state.pending:
            self._resolve_pending(token)
        bracket = token  # The lambda scan keeps the original spelling.
        if _is_word(token):
            self._arm_word(token)
        elif (token in BRACKET_DIGRAPHS or
              len(token) >= SPLICED_DIGRAPH_LENGTH and
              token[0] in BRACKET_DIGRAPH_STARTS):
            bracket = self._bracket_spelling(token)
        if state.pending_logical is not None and state.pending_logical(token):
            return
        if state.pending_ternary:
            self._resolve_pending_ternary(token)
        frames = state.frames
        if frames and frames[-1].closing:
            if self._resolve_closing(token):
                return
        if token == ':' and frames:
            if getattr(token, 'is_case_label_colon', False):
                self._pop_expression_frames(peer_separator=True, same_brace=True)
            elif (getattr(token, 'is_conditional_colon', False) or
                  not self.profile.tagged_colons and state.prev != '?'):
                # ``?:`` is GNU C's omitted middle operand.
                self._conditional_alternate()
        if token in self.logical_ops:
            if token == '&&' and self._consume_double_ampersand():
                return
            self._logical_operator(token)
        elif token in self.expression_breakers:
            if state.prev == self._operator_keyword and self._operator_punctuation(token):
                return
            if state.logical:
                state.logical.pop(state.pdepth, None)
        if bracket in ('(', '['):
            self._open_bracket()
        elif bracket in (')', ']'):
            self._close_bracket()
            if frames and frames[-1].kind == 'ternary':
                self._pop_expression_frames()
        if state.lambda_scan is not None or token in self.lambda_triggers:
            if self._scan_lambda(token):
                return
        if frames:
            top = frames[-1]
            if top.kind == 'ternary':
                top = self._top_structure()
            if top is not None and top.phase != BODY and \
                    self._in_head(top, bracket):
                return
            if token == ',' and frames[-1].kind == 'ternary':
                self._separate_peers()
        action = self.actions.get(token)
        if action is not None and \
                not getattr(token, 'is_member_name', False):
            action()

    def _bracket_spelling(self, token):
        return token

    def _consume_double_ampersand(self):
        return False

    def _after_operator_name(self):
        return False

    def _operator_punctuation(self, token):
        return False

    # -- statement boundaries ---------------------------------------------------

    def _new_line(self, line, token):
        state = self.state
        state.line = line
        if state.logical and not state.pdepth:
            starts = getattr(self.reader, 'starts_new_logical_sequence', None)
            if starts and starts(state.prev, token):
                state.logical.pop(0, None)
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
        return frame.depth == state.depth and frame.pdepth == state.pdepth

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

    def _end_class_field(self):
        state = self.state
        state.logical.pop(state.pdepth, None)
        frames = state.frames
        while (frames and frames[-1].kind == 'ternary'
               and frames[-1].depth == state.depth
               and frames[-1].pdepth == state.pdepth):
            frames.pop()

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
        if self.state.frames:
            self._statement_end()

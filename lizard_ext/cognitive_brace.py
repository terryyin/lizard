"""Brace, parenthesis, and semicolon nesting for cognitive complexity."""

from .cognitive_actions import _BraceActions
from .cognitive_counter import (
    BODY, BODY_PENDING, BRACE_HEAD, PAREN_HEAD, _Counter, _Frame, _IF_LIKE,
    _ROUTED_ATTRIBUTE_END)
from .cognitive_heads import _BraceHeads
from .cognitive_profile import _EXPRESSION_BREAKERS, _LAMBDA_TRIGGERS, _is_word


class _BraceCounter(_BraceActions, _BraceHeads, _Counter):  # pylint: disable=R0904
    """Nesting from braces, parentheses and semicolons (C-like languages).

    A structure is a frame: its *head* (``if (...)``) is followed by a body
    that is either braced or a single statement.  A finished body waits one
    token before its frame is popped, so that ``else``, ``catch``,
    ``finally`` and the ``while`` of a ``do`` bind to the right structure.
    """

    _LINE_EXPRESSION_WORDS = frozenset((
        'as', 'as?', 'as!', 'in', 'is', 'match', 'with', 'yield'))
    _OPERAND_PREFIX_WORDS = _LINE_EXPRESSION_WORDS | {
        'await', 'case', 'do', 'else', 'new', 'return', 'then', 'throw',
        'try', 'try?', 'try!'}

    def __init__(self, reader, profile, gated):
        super(_BraceCounter, self).__init__(reader, profile, gated)
        language = reader.language_names[0]
        self.logical_statement_lines = language in ('kotlin', 'scala', 'swift')
        self.named_infix = language in ('kotlin', 'scala')
        self.kotlin_quoted_infix = language == 'kotlin'
        if language == 'scala':
            reader.track_leading_infix = True
        self.comment_line_count = 0
        self.last_counted_comment = None
        if language == 'kotlin':
            self.read_comment = reader.get_comment_from_token
            reader.get_comment_from_token = self._count_kotlin_comment
        self.lambda_triggers = _LAMBDA_TRIGGERS[profile.lambda_style]
        self.actions = self._keyword_actions(profile)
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
        if self.kotlin_quoted_infix and token.startswith('`'):
            self._remember_quoted_name(token == '`')
        if line != state.line:
            self._new_line(line)
            if self.logical_statement_lines:
                if (state.logical and not state.pdepth
                        and line - self._previous_line > self.comment_line_count):
                    self._reset_logical_at_line_start(token)
                self.comment_line_count = 0
        if state.pending:
            self._resolve_pending(token)
        if _is_word(token):
            self._arm_word(token)
        if state.pending_logical is not None:
            if self._resolve_pending_logical(token):
                return
        if state.pending_ternary:
            self._resolve_pending_ternary(token)
        frames = state.frames
        if frames and frames[-1].closing:
            if self._resolve_closing(token):
                return
        if token == ':' and (  # ``?:`` is GNU C's omitted middle operand
                getattr(token, 'is_conditional_colon', False) or
                not self.profile.tagged_colons and state.prev != '?'):
            self._conditional_alternate()
        if token in self.logical_ops:
            if token == '&&' and self.profile.rvalue_refs:
                if state.lambda_scan != 'params':   # ``[](T&& t)``: a type
                    state.pending_logical = token
                    state.pending_logical_word = False
                return
            self._logical_operator(token)
        elif token in _EXPRESSION_BREAKERS:
            state.logical.pop(state.pdepth, None)
        if token in ('(', '['):
            self._open_bracket()
        elif token in (')', ']'):
            self._close_bracket()
            self._pop_expression_frames()
        if state.lambda_scan is not None or token in self.lambda_triggers:
            if self._scan_lambda(token):
                return
        if frames:
            top = frames[-1]
            if top.kind == 'ternary':
                top = self._top_structure()
            if top is not None and top.phase != BODY and \
                    self._in_head(top, token):
                return
        if token == ',':
            self._pop_expression_frames(peer_separator=True)
        action = self.actions.get(token)
        if action is not None and \
                not getattr(token, 'is_member_name', False):
            action()

    # -- statement boundaries ---------------------------------------------------

    def _new_line(self, line):
        state = self.state
        self._previous_line = state.line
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

    def _reset_logical_at_line_start(self, token):
        state = self.state
        if (not token or not (token[0].isalnum() or token[0] == '_')
                or token in self._LINE_EXPRESSION_WORDS or getattr(token, 'is_leading_infix', False)):
            return
        previous = state.prev
        if self.named_infix and self._needs_infix_operand():
            return
        if self._ends_line_operand(previous):
            state.logical.pop(0, None)

    def _needs_infix_operand(self):
        state = self.state
        previous = state.prev
        if self.kotlin_quoted_infix and previous and previous.startswith('`'):
            return (getattr(state, 'quoted_infix', False)
                    and state.open_quote_line is None)
        return _is_word(previous) and self._ends_line_operand(state.prev2)

    def _remember_quoted_name(self, split):
        state = self.state
        line = self.line
        # The Kotlin reader may split a spaced name into several tokens.
        if split and getattr(state, 'open_quote_line', None) == line:
            state.open_quote_line = None
        else:
            state.quoted_infix = (line == state.line
                                  and self._ends_line_operand(state.prev)
                                  and not self._needs_infix_operand())
            state.open_quote_line = line if split else None

    def _ends_line_operand(self, token):
        return (token in (')', ']', '}', '++', '--', '!!')
                or (token and (token[0].isalnum() or token[0] in "_\"'`")
                    and token not in self._OPERAND_PREFIX_WORDS))

    def _count_kotlin_comment(self, token):
        comment = self.read_comment(token)
        # The line counter keeps the lines of a block comment. Kotlin
        # treats the whole comment as whitespace within the expression.
        if comment and token.startswith('/*'):
            line = self.context.current_line
            if line != self.last_counted_comment:
                self.comment_line_count += len(comment.splitlines()) - 1
                self.last_counted_comment = line
        return comment

    def _top_structure(self):
        for frame in reversed(self.state.frames):
            if frame.kind != 'ternary':
                return frame
        return None

    def _head_phase(self, *phases):
        top = self._top_structure()
        return top is not None and top.phase in phases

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
                    peer_separator and frame.pdepth == state.pdepth):
                frames.pop()
            else:
                break

    def _pop_ternaries(self):
        frames = self.state.frames
        while frames and frames[-1].kind == 'ternary':
            frames.pop()

    def _statement_end(self):
        """A ';' at bracket depth 0 finishes the braceless bodies around it."""
        self._pop_ternaries()
        state = self.state
        frames = state.frames
        for frame in reversed(frames):
            if frame.braced or frame.depth != state.depth or \
                    frame.phase not in (BODY_PENDING, BODY):
                break
            frame.phase = BODY
            frame.closing = True

    def _block_closed(self):
        """A '}' has just brought the brace depth down to state.depth."""
        state = self.state
        frames = state.frames
        while frames and frames[-1].depth > state.depth:
            frame = frames[-1]
            if frame.braced and frame.depth == state.depth + 1 and \
                    frame.kind != 'lambda':
                frame.closing = True   # this '}' ends its body
                break
            frames.pop()               # lived inside the closed block
        if state.pdepth:
            return
        index = len(frames) - 1
        while index >= 0 and frames[index].closing:
            index -= 1
        while index >= 0:              # braceless bodies made of this block
            frame = frames[index]
            if frame.braced or frame.depth != state.depth or \
                    frame.phase != BODY:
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

    def _conditional_alternate(self):
        """Close complete conditionals in the current true arm."""
        state = self.state
        frames = state.frames
        for index in range(len(frames) - 1, -1, -1):
            frame = frames[index]
            if (frame.kind != 'ternary' or frame.pdepth != state.pdepth
                    or frame.depth != state.depth):
                return
            if not frame.conditional_alternate:
                del frames[index + 1:]
                frame.conditional_alternate = True
                return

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
        if not self.state.pdepth:
            self._statement_end()

"""Language-specific cognitive counters and counter selection."""

from lizard_languages.python import PythonReader

from .cognitive_brace import _BraceCounter
from .cognitive_c_family import _CFamilyCounter
from .cognitive_counter import _BRACKETS, _CLOSER_OF, _Counter
from .cognitive_frames import BODY, HEAD, _EXPRESSION_FRAMES, _Frame
from .cognitive_profile import (
    _EXPRESSION_BREAKERS, _GATED_LANGUAGES, _PROFILES, _PYTHON, _Profile,
    _is_word)


class _IndentCounter(_Counter):
    """Nesting from indentation, through the nesting level lizard's Python
    reader derives from it (Python, GDScript)."""

    def _process(self, token):
        state = self.state
        if token == '\\\n':
            state.continued = True
            return
        statement_start = self._track_newline()
        if state.pending:
            self._resolve_pending(token)
        if _is_word(token):
            self._arm_word(token)
        if token in self.logical_ops:
            self._logical_operator(token)
        elif token in _EXPRESSION_BREAKERS or token in ('if', 'else', 'lambda'):
            state.logical.pop(state.pdepth, None)
        if token in ('(', '[', '{'):
            self._open_bracket()
        elif token in (')', ']', '}'):
            self._close_bracket()
            frames = state.frames
            while frames and frames[-1].kind in _EXPRESSION_FRAMES and \
                    frames[-1].pdepth > state.pdepth:
                frames.pop()
            while state.pending_ifs and state.pending_ifs[-1] > state.pdepth:
                state.pending_ifs.pop()    # comprehension filter: no increment
        if statement_start:
            self._statement_keyword(token)
        else:
            self._expression_keyword(token)

    def _track_newline(self):
        """Close the blocks the indentation closed; True at a statement start."""
        state = self.state
        line = self.context.current_line
        new_line = line != state.line and not state.continued
        state.continued = False
        state.line = line
        statement_start = state.after_async
        state.after_async = False
        if new_line and not state.pdepth:
            level = self.context.current_nesting_level
            frames = state.frames
            while frames and (frames[-1].kind in _EXPRESSION_FRAMES or
                              frames[-1].level >= level):
                frames.pop()
            state.logical.clear()
            statement_start = True
        return statement_start

    def _statement_keyword(self, token):
        profile = self.profile
        if token == 'async':
            self.state.after_async = True
        elif token in profile.ifs or token in profile.loops or \
                token in profile.catches or \
                (token in profile.switches and self._match_is_keyword()):
            self._structural()
            self._push(token)
        elif token in profile.else_ifs or token == 'else':
            self._hybrid()
            self._push(token)

    def _expression_keyword(self, token):
        state = self.state
        if token == 'if':
            if state.pdepth:
                state.pending_ifs.append(state.pdepth)   # ternary or comprehension
            else:
                self._structural()
                self._push_expression('ternary')
        elif token == 'else' and state.pending_ifs and \
                state.pending_ifs[-1] == state.pdepth:
            state.pending_ifs.pop()
            self._structural()
            self._push_expression('ternary')
        elif token == 'for' and state.pending_ifs and \
                state.pending_ifs[-1] == state.pdepth:
            state.pending_ifs.pop()     # ``[x for x in y if c for z in w]``
        elif token == 'lambda':
            self._push_expression('lambda')

    def _match_is_keyword(self):
        return getattr(self.reader, '_keyword_match', True)

    def _push(self, kind):
        self.state.frames.append(
            _Frame(kind, BODY, level=self.context.current_nesting_level))

    def _push_expression(self, kind):
        self.state.frames.append(_Frame(kind, BODY, pdepth=self.state.pdepth))


class _StatementCounter(_BraceCounter):
    """End a logical sequence at an implicit statement boundary."""

    _CONTINUATIONS = frozenset((
        'as', 'as?', 'as!', 'in', 'is', 'match', 'with', 'yield'))
    _PREFIXES = _CONTINUATIONS | {
        'await', 'case', 'do', 'else', 'new', 'return', 'then', 'throw',
        'try', 'try?', 'try!'}

    def _ends_logical_sequence(self, token):
        state = self.state
        return (self._ends_operand(state.prev)
                and not state.pending_logical_word
                and token not in self._CONTINUATIONS
                and self.reader.starts_statement(token, state.line))

    @classmethod
    def _ends_operand(cls, token):
        return (token and token not in cls._PREFIXES
                and (token[0].isalnum() or token[0] in "_'\"`"
                     or token in (')', ']', '}', '++', '--')))


class _InfixCounter(_StatementCounter):
    """A named infix operator can continue on the next line."""

    def _logical_operator(self, token):
        super()._logical_operator(token)
        if not self.state.pdepth:
            self.state.pending_logical = self._track_infix

    def _track_infix(self, token):
        """After a left operand, a name needs a right operand: b xor c."""
        state = self.state
        if not state.logical:
            state.pending_logical = None
            state.pending_logical_word = False
            return False
        state.pending_logical_word = (
            not state.pending_logical_word and not state.pdepth
            and (_is_word(token) or token.startswith('`'))
            and self._ends_operand(state.prev))
        return False

    def _switch(self):
        super()._switch()
        self.state.frames[-1].conditionals = []

    def _in_head_expression(self, top, token):
        """Count the ``if`` in Kotlin's ``when (if (a) b else c)``. Code in
        braces keeps its value, and so does every other structure."""
        if (top.kind == 'switch' and top.depth == self.state.depth
                and 'when' in self.profile.switches):
            self._subject_conditional(top, token)
        return super()._in_head_expression(top, token)

    def _subject_conditional(self, top, token):
        state = self.state
        pdepth = state.pdepth
        conditionals = top.conditionals     # (bracket depth, part) of each open `if`
        if state.prev == 'else' and token in ('if', '{'):
            # `else if` is flat. A block ends its `else` and the whole chain.
            conditionals.pop()
        if token == 'if':
            if state.prev != 'else':
                branches = sum(part != HEAD for _, part in conditionals)
                self._add(1 + state.frames.index(top) + branches)
            conditionals.append((pdepth, HEAD))
        elif token == 'else':
            self._hybrid()
            while conditionals and conditionals[-1][0] == pdepth:
                if conditionals.pop()[1] == BODY:
                    break
            conditionals.append((pdepth, 'else'))
        elif token in (')', ']', ','):
            self._end_operand(conditionals, token)

    def _end_operand(self, conditionals, token):
        pdepth = self.state.pdepth
        innermost = pdepth - (token == ',')
        while conditionals and conditionals[-1][0] > innermost:
            conditionals.pop()
        if token == ')' and (pdepth, HEAD) in conditionals[-1:]:
            conditionals[-1] = (pdepth, BODY)       # The end of a condition.


class _GoCounter(_StatementCounter):
    """Go inserts a semicolon independently of the following token."""

    _PREFIXES = frozenset((
        'case', 'chan', 'const', 'default', 'defer', 'else', 'for', 'func',
        'go', 'goto', 'if', 'import', 'interface', 'map', 'package', 'range',
        'select', 'struct', 'switch', 'type', 'var'))

    def _switch_function(self, function):
        previous_state = self.state
        super()._switch_function(function)
        state = self.state
        if state.line is not None and previous_state.prev == '}':
            # The child consumed the last token of the function literal.
            state.prev2, state.prev = state.prev, '}'
            state.line = previous_state.line

    def _new_line(self, line, token):
        state = self.state
        if state.logical and self._inserts_semicolon():
            state.logical.pop(state.pdepth, None)
        super()._new_line(line, token)

    def _ends_logical_sequence(self, token):
        return False  # Go also inserts semicolons inside brackets.

    def _inserts_semicolon(self):
        previous = self.state.prev
        if previous == '.':
            # The shared tokenizer splits a float such as 0. into two tokens.
            number = self.state.prev2
            return bool(number) and number[0].isdigit()
        return self._ends_operand(previous)


class _RCounter(_BraceCounter):
    """A line break ends an R expression, also in a block inside a call."""

    def process(self, token, line=None, function=None):
        """Also track the brackets and the last code token across functions.
        A second call for each token is too slow, so this repeats the shared
        steps that R uses. R needs no candidates, gate or case conversion."""
        if function is None:
            context = self.context
            line, function = context.current_line, context.current_function
        if function is not self.function:
            self._switch_function(function)
        self.line = line
        state = self.state
        self._process(token)
        state.prev2, state.prev = state.prev, token
        if token in _BRACKETS:
            if token in _CLOSER_OF:
                self.openers.append((token, function))
            elif self.openers:
                self.openers.pop()
        if not token.isspace():
            self.previous = token
        return token

    def _new_line(self, line, token):
        state = self.state
        if (state.logical and (not self.openers or self.openers[-1][0] == '{')
                and self.reader.ends_operand(self.previous)):
            state.logical.pop(state.pdepth, None)
        super()._new_line(line, token)


class _InterpolationCounter(_InfixCounter):
    """Count decisions in substitutions without ending the surrounding statement."""

    def __init__(self, reader, profile, gated):
        super().__init__(reader, profile, gated)
        self._opening, self._closing = reader.interpolation_braces
        self._interpolations = []

    def _process(self, token):
        state = self.state
        if token is self._opening:
            self._interpolations.append(
                (state, state.frames, state.depth, state.pdepth, state.logical,
                 state.pending_logical))
            # Only bodies add nesting. The outer condition cannot consume
            # keywords or suppress statement boundaries in the substitution.
            state.frames = [frame for frame in state.frames if frame.phase == BODY]
            state.pdepth = 0
            state.logical = {}
            self._open_block()
        elif token is self._closing:
            if state.pending:
                self._resolve_pending(token)
            outer, frames, depth, pdepth, logical, tracking = self._interpolations.pop()
            outer.frames = frames
            outer.depth = depth
            outer.pdepth = pdepth
            outer.logical = logical
            outer.pending_logical = tracking
            outer.line = self.line
        else:
            if state.line != self.line and '\n' in token:
                # A line break inside literal text continues the string.
                if self.line - token.count('\n') == state.line:
                    state.line = self.line
            _BraceCounter._process(self, token)


def _counter_for(reader):
    if isinstance(reader, PythonReader):
        return _IndentCounter(reader, _PYTHON.for_reader(reader), gated=True)
    name = reader.language_names[0]
    profile = _PROFILES.get(name, _Profile()).for_reader(reader)
    if name == 'go':
        return _GoCounter(reader, profile, gated=False)
    if name == 'r':
        return _RCounter(reader, profile, gated=False)
    if name in ('cpp', 'objectivec'):
        counter = _CFamilyCounter
    elif getattr(reader, 'interpolation_braces', None):
        counter = _InterpolationCounter
    elif hasattr(reader, 'starts_statement'):
        counter = _InfixCounter if reader.named_infix else _StatementCounter
    else:
        counter = _BraceCounter
    return counter(reader, profile, gated=name in _GATED_LANGUAGES)

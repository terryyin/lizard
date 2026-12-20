"""Bracket routing and shared cognitive increments."""

from .cognitive_candidates import _FunctionCandidates
from .cognitive_frames import BODY_PENDING
from .cognitive_profile import (
    _MEMBER_ACCESS, _SELF_REFERENCES, _UNARY_OR_COALESCING, _is_word)
from lizard_languages.javascript_expression import FunctionCallParen

_CLOSER_OF = {'(': ')', '[': ']', '{': '}', '${': '}'}
_BRACKETS = frozenset(_CLOSER_OF) | frozenset(_CLOSER_OF.values())
_JSX_ATTRIBUTE = 'jsx attribute'


class _GroupedObjectDelimiter(str):
    """Delimiters of a group recovered from a provisional parameter list."""


_GROUPED_OBJECT_PAREN = _GroupedObjectDelimiter('(')
_GROUPED_OBJECT_BRACE = _GroupedObjectDelimiter('{')


class _InterpolationEnd(str):
    """A template close that still acts as a logical separator."""


_INTERPOLATION_END = _InterpolationEnd(',')


class _AttributeEnd(str):
    """The synthetic semicolon that the reader uses to end a JSX attribute."""


_ATTRIBUTE_END = _AttributeEnd(';')
_ROUTED_ATTRIBUTE_END = _AttributeEnd(';')


def _is_markup(token):
    """JSX text is no code: ``<p>{name}({count})</p>``."""
    return getattr(token, 'is_jsx_markup', False)


def _markup_opens_jsx_attribute(markup):
    """The reader includes an attribute's opening brace in its tag text."""
    return markup.endswith('{')


class _Counter(_FunctionCandidates):
    """Route tokens and apply the rules shared by all cognitive counters."""

    def __init__(self, reader, profile, gated):
        super(_Counter, self).__init__()
        self.reader = reader
        self.context = reader.context
        self.member_receivers = profile.member_receivers
        self.profile = profile
        if profile.nested_functions:
            self.context.cognitive_formals_end = None
        self.gated = gated
        self.logical_ops = frozenset(
            getattr(reader, 'logical_operators', ())) - _UNARY_OR_COALESCING
        self.line = None
        self.openers = []       # (bracket, function) of each open bracket
        self.possible_recursions = []

    def process(self, token, line=None, function=None):
        """Count the token for its function.  The held tokens come back with
        the line and the function they were read in. Pass the source
        token back to the reader, with a declaration marker if needed."""
        source_token = token
        if function is None:
            context = self.context
            line, function = context.current_line, context.current_function
            if self.profile.nested_functions:
                candidates = self.candidates
                if candidates or self.previous == '(':
                    self._settle()
                if self.previous == ')' and context.cognitive_formals_end is not None:
                    owner = context.cognitive_formals_end
                    context.cognitive_formals_end = None
                    if owner is context.current_function:
                        self._end_parameters(owner)
                in_brackets = (candidates and
                               len(self.openers) >= candidates[-1].depth)
                if token == '(' and type(token) is str and (
                        (self.state is not None and self.state.pending_call)
                        or (candidates and _is_word(self.previous))):
                    token = source_token = FunctionCallParen(token)
                read = token
                if token == ':' and getattr(token, 'ends_arrow_body', False):
                    function = context.stacked_functions[-1]
                elif token in _BRACKETS or token == ';' or _is_markup(token):
                    function, token = self._route(function, token)
                if token is _ATTRIBUTE_END and \
                        function is not context.current_function:
                    # The semicolon still belongs to the expression arrow.
                    # Its attribute boundary also belongs to the outer head.
                    if candidates and self._involved(function):
                        self._hold(function, _ROUTED_ATTRIBUTE_END)
                    else:
                        self.process(_ROUTED_ATTRIBUTE_END, line, function)
                    function, token = context.current_function, read
                held = candidates and self._involved(function)
                if held:
                    self._hold(function, token)
                    top = candidates[-1]
                    if self._keeps_tokens(top, in_brackets, function, read):
                        candidates.pop()
                        self._release(top.function, top.parent)
                self.previous = read
                self.previous_function = context.current_function
                if held:
                    return source_token
        if function is not self.function:
            self._switch_function(function)
        self.line = line
        state = self.state
        if self.gated and not state.body_started:
            if not self._in_body(function):
                return source_token
            state.body_started = True
        if self.profile.case_insensitive:
            token = token.lower()
        self._process(token)
        if token is not _ROUTED_ATTRIBUTE_END:
            state.prev2, state.prev = state.prev, token
        return source_token

    def finish(self):
        """The end of the file: count what is still held."""
        if self.held:
            self._settle()
            del self.candidates[:]
            self._release(*list(self.held))
        for function, state, candidate in self.possible_recursions:
            if not (state.recursed or candidate.starts_function):
                state.recursed = True
                function.cognitive_complexity += 1

    def _route(self, function, token):
        """The function that counts the bracket, and the token to count.

        A closing bracket belongs to the function that counted its opening
        bracket.  The reader can enter or leave a nested function between the
        two (``if (list.some(item => item.ok))``); the enclosing function
        would otherwise never see its bracket close.

        The ``}`` of a template interpolation acts like a comma outside a
        control header. Inside a header it closes just that interpolation."""
        openers = self.openers
        if _is_markup(token):
            if _markup_opens_jsx_attribute(token):
                openers.append((_JSX_ATTRIBUTE, function))
        elif token in _CLOSER_OF:
            if (token == '{' and self.previous in self.logical_ops
                    and self._grouped_object_operand(function)):
                # Keep the outer sequence at its current expression depth.
                openers.append((_GROUPED_OBJECT_BRACE, function))
                return function, '['
            openers.append((token, function))
        elif openers and openers[-1][0] == _JSX_ATTRIBUTE:
            if token == ';':
                _, function = openers.pop()
                token = _ATTRIBUTE_END
        elif openers and _CLOSER_OF[openers[-1][0]] == token:
            opener, function = openers.pop()
            if opener == '${':
                token = _INTERPOLATION_END
            elif opener is _GROUPED_OBJECT_BRACE:
                token = ']'
        return function, token

    def _grouped_object_operand(self, function):
        openers = self.openers
        if not openers or openers[-1][0] != '(':
            return False
        delimiter, owner = openers[-1]
        if delimiter is _GROUPED_OBJECT_PAREN:
            return owner is function
        if self.candidates:
            grouped_owner = getattr(self.reader, 'grouped_logical_object_owner', None)
            if grouped_owner and grouped_owner() is owner:
                # Keep the group marked until its matching ')' pops it.
                openers[-1] = (_GROUPED_OBJECT_PAREN, owner)
                return True
        return False

    def _process(self, token):
        raise NotImplementedError

    # -- increments -----------------------------------------------------------

    def _add(self, amount):
        self.function.cognitive_complexity += amount

    def _structural(self):
        self._add(1 + len(self.state.frames))

    def _hybrid(self):
        self._add(1)

    def _fundamental(self):
        self._add(1)

    # -- fundamental rules shared by all engines ------------------------------

    def _logical_operator(self, token):
        state = self.state
        if state.logical.get(state.pdepth) != token:
            self._fundamental()
            state.logical[state.pdepth] = token

    def _open_bracket(self):
        state = self.state
        if self.member_receivers and (
                state.prev != '(' or state.prev2 in _MEMBER_ACCESS
                or state.prev2 in self.member_receivers):
            # A bare receiver can span only consecutive grouping parentheses.
            # A member access breaks the group even before another opening.
            # Defer the call check until the name matches the function.
            state.receiver_depth = state.pdepth
            state.receiver_prefix = (state.prev2, state.prev)
            if state.frames and state.frames[-1].phase == BODY_PENDING:
                state.receiver_prefix = None
        state.pdepth += 1
        if state.logical:
            state.logical.pop(state.pdepth, None)

    def _close_bracket(self):
        state = self.state
        if self.member_receivers:
            if state.prev2 == '(':
                state.grouped_receiver = state.prev
            elif state.prev != ')':
                state.grouped_receiver = None
        state.pdepth = max(0, state.pdepth - 1)
        if state.logical:
            for depth in [d for d in state.logical if d > state.pdepth]:
                del state.logical[depth]

    def _starts_receiver_group(self):
        state = self.state
        # A deeper pair is inside the group. A shallower one encloses
        # more than the receiver. Only the outermost pair needs its prefix.
        if state.pdepth != state.receiver_depth or state.receiver_prefix is None:
            return state.pdepth >= state.receiver_depth
        before, previous = state.receiver_prefix
        if previous == '.' and before == '.' and ':' in self.member_receivers:
            return True
        if before in _MEMBER_ACCESS or before in self.member_receivers:
            return False
        previous = previous or ''
        if _is_word(previous):
            if hasattr(self.reader, 'precedes_operand'):
                return self.reader.precedes_operand(previous)
            return previous in ('return', 'throw', 'else', 'do', 'in')
        # A variable, literal or computed value can be the target of a call.
        return not (previous.startswith(('$', "'", '"', '`'))
                    or previous in (')', ']', '}', '++', '--')
                    or previous[:1].isdigit())

    def _arm_word(self, token):
        """Remember identifiers that may need the next token to be judged:
        a call to the function itself and a ``break``/``continue`` label."""
        state = self.state
        function = self.function
        if token in self.profile.jumps and not getattr(token, 'is_member_name', False):
            state.pending_jump_line = self.line
            state.pending += 1
        # The reader may still be appending to the name (``A`` -> ``A::f``),
        # so it is compared on every candidate token.
        if token not in function.name:
            return
        previous = state.prev
        member = self.member_receivers and previous in self.member_receivers
        if token != function.unqualified_name and not (
                member and previous == ':' and function.name.endswith('.' + token)):
            return
        if member:
            calls = self._calls_current_receiver()
        # A grouped or type-asserted optional receiver could be `this`.
        elif previous in _MEMBER_ACCESS or (
                previous == '?.' and self.profile.optional_chaining
                and state.prev2 not in (')', '!')):
            calls = previous != '::' and state.prev2 in _SELF_REFERENCES
        else:
            calls = getattr(token, 'is_member_name', False) or not (
                self.profile.reserved_structures
                and self._is_structure(token))
        if calls:
            state.pending_call = True
            state.pending += 1

    def _calls_current_receiver(self):
        state = self.state
        receiver = state.prev2
        if receiver == ')':
            if not state.grouped_receiver or not self._starts_receiver_group():
                return False
            receiver = state.grouped_receiver
        elif state.prev == ':' and state.receiver_is_field:
            return False
        if state.prev == ':':
            return receiver in getattr(self.function, 'method_receivers', ())
        return receiver in self.member_receivers[state.prev]

    def _is_structure(self, token):
        profile = self.profile
        return (token in profile.ifs or token in profile.loops
                or token in profile.switches or token in profile.catches
                or token in getattr(self.reader, 'reserved_operators', ()))

    def _resolve_pending(self, token):
        state = self.state
        if state.pending_call:
            state.pending_call = False
            state.pending -= 1
            if token == '(' and not state.recursed:
                if isinstance(token, FunctionCallParen):
                    self.possible_recursions.append((self.function, state, token))
                else:
                    state.recursed = True
                    self._fundamental()
        if state.pending_jump_line is not None:
            if token not in (';', '}') and \
                    self.line == state.pending_jump_line:
                self._fundamental()
            state.pending_jump_line = None
            state.pending -= 1

"""Bracket routing, control frames, and shared cognitive increments."""

from . import cognitive_profile
from .cognitive_candidates import _FunctionCandidates
from .cognitive_profile import (
    _MEMBER_ACCESS, _SELF_REFERENCES, _UNARY_OR_COALESCING)

HEAD, PAREN_HEAD, BRACE_HEAD, BODY_PENDING, BODY = range(5)

_IF_LIKE = ('if', 'else if')
_CLOSER_OF = {'(': ')', '[': ']', '{': '}', '${': '}'}
_BRACKETS = frozenset(_CLOSER_OF) | frozenset(_CLOSER_OF.values())
_EXPRESSION_FRAMES = ('ternary', 'lambda')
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


class _Frame(object):  # pylint: disable=R0903
    """An open control structure (or lambda / ternary) nesting its body."""

    __slots__ = ('kind', 'phase', 'braced', 'depth', 'pdepth', 'level',
                 'closing', 'conditional_alternate')

    def __init__(self, kind, phase, depth=0, pdepth=0, level=0):
        self.kind = kind
        self.phase = phase
        self.braced = False
        self.depth = depth      # brace depth of the body tokens
        self.pdepth = pdepth    # bracket depth where the frame was opened
        self.level = level      # lizard nesting level (indentation engine)
        self.closing = False    # body finished; waiting for else/catch/...
        self.conditional_alternate = False


class _Counter(_FunctionCandidates):
    """Route tokens and apply the rules shared by all cognitive counters."""

    def __init__(self, reader, profile, gated):
        super(_Counter, self).__init__()
        self.reader = reader
        self.context = reader.context
        self.member_receivers = profile.member_receivers
        self.member_receiver_tokens = ()
        if self.member_receivers:
            self.member_receiver_tokens = self.member_receivers.keys() | {'(', ')'}
            if ':' in self.member_receivers:
                self.member_receiver_tokens.add('.')
        self.profile = profile
        self.gated = gated
        self.logical_ops = frozenset(
            getattr(reader, 'logical_operators', ())) - _UNARY_OR_COALESCING
        self.line = None
        self.openers = []       # (bracket, function) of each open bracket

    def process(self, token, line=None, function=None):
        """Count the token for its function.  The held tokens come back with
        the line and the function they were read in."""
        if function is None:
            context = self.context
            line, function = context.current_line, context.current_function
            if self.profile.nested_functions:
                candidates = self.candidates
                if candidates or self.previous == '(':
                    self._settle()
                in_brackets = (candidates and
                               len(self.openers) >= candidates[-1].depth)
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
                    return
        if function is not self.function:
            self._switch_function(function)
        self.line = line
        state = self.state
        if self.gated and not state.body_started:
            if not self._in_body(function):
                return
            state.body_started = True
        if self.profile.case_insensitive:
            token = token.lower()
        receiver_tokens = self.member_receiver_tokens
        if receiver_tokens and (state.grouped_receiver or token in receiver_tokens):
            self._remember_member_receiver(token)
        self._process(token)
        if token is not _ROUTED_ATTRIBUTE_END:
            state.prev2, state.prev = state.prev, token

    def finish(self):
        """The end of the file: count what is still held."""
        if self.held:
            self._settle()
            del self.candidates[:]
            self._release(*list(self.held))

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
        state.pdepth += 1
        state.logical.pop(state.pdepth, None)

    def _close_bracket(self):
        state = self.state
        state.pdepth = max(0, state.pdepth - 1)
        for depth in [d for d in state.logical if d > state.pdepth]:
            del state.logical[depth]

    def _remember_member_receiver(self, token):
        state = self.state
        grouped = state.grouped_receiver
        state.grouped_receiver = None
        if token in self.member_receivers:
            state.member_receiver = grouped[1] if grouped else state.prev
            if token == ':' and state.prev2 == '.' and not state.receiver_dot_is_concat:
                state.member_receiver = None
        elif token == '.' and ':' in self.member_receivers:
            # Lua reads concatenation as two dots. A single dot selects a field.
            state.receiver_dot_is_concat = state.prev == '.'
        elif token == '(' and self._starts_receiver_group():
            if state.receiver_groups is None:
                state.receiver_groups = {}
            state.receiver_groups[state.pdepth + 1] = self.context.fileinfo.token_count
        elif token == ')' and state.receiver_groups:
            opening = state.receiver_groups.pop(state.pdepth, None)
            if opening is not None:
                # Only a bare name or another grouping of that name
                # identifies the receiver. A call may return any object.
                if self.context.fileinfo.token_count - opening == 2:
                    state.grouped_receiver = (opening, state.prev)
                elif grouped and grouped[0] == opening + 1:
                    state.grouped_receiver = (opening, grouped[1])

    def _starts_receiver_group(self):
        state = self.state
        if state.frames and state.frames[-1].phase == BODY_PENDING:
            return True
        if state.prev == '.' and state.receiver_dot_is_concat:
            return True
        if state.prev2 in _MEMBER_ACCESS or state.prev2 in self.member_receivers:
            return False
        previous = state.prev or ''
        if cognitive_profile._is_word(previous):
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
        if self.member_receivers is not None and state.prev in self.member_receivers:
            self._arm_member_call(token)
            return
        # The reader may still be appending to the name (``A`` -> ``A::f``),
        # so it is compared on every candidate token.
        if token in function.name and token == function.unqualified_name:
            previous = state.prev
            # A grouped or type-asserted optional receiver could be `this`.
            if previous in _MEMBER_ACCESS or (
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

    def _arm_member_call(self, token):
        state = self.state
        function = self.function
        lua_member = state.prev == ':'
        if token not in function.name or (
                token != function.unqualified_name
                and not (lua_member and function.name.endswith('.' + token))):
            return
        if lua_member:
            # A Lua table assignment declares its receiver as its first parameter.
            calls = (function in self.context.lua_member_assignments
                     and function.parameters[:1] == [state.member_receiver])
        else:
            calls = state.member_receiver in self.member_receivers[state.prev]
        if calls:
            state.pending_call = True
            state.pending += 1

    def _is_structure(self, token):
        profile = self.profile
        return (token in profile.ifs or token in profile.loops
                or token in profile.switches or token in profile.catches)

    def _resolve_pending(self, token):
        state = self.state
        if state.pending_call:
            state.pending_call = False
            state.pending -= 1
            if token == '(' and not state.recursed:
                state.recursed = True
                self._fundamental()
        if state.pending_jump_line is not None:
            if token not in (';', '}') and \
                    self.line == state.pending_jump_line:
                self._fundamental()
            state.pending_jump_line = None
            state.pending -= 1

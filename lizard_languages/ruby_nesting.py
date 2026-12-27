"""The nesting metrics of a Ruby function, block by block.

The parser states in rubylike.py open and close the blocks.
"""

STATEMENT_BOUNDARIES = frozenset((';', 'then', 'else', 'elsif', 'when', 'in', 'ensure'))
CONDITIONS = frozenset(('if', 'unless', 'while', 'until', '?'))
_LEVEL_KEYWORDS = frozenset(('if', 'unless', 'while', 'until', 'for', 'case'))
_OPENING = frozenset(('(', '[', '{', '${'))
_BRACKETS = _OPENING | frozenset((',', ')', ']', '}'))
_STATEMENT_TOKENS = STATEMENT_BOUNDARIES | CONDITIONS
# Outside a modifier's condition, a brace opens a block of its own.
_TOKENS_AFTER_CONDITION = _STATEMENT_TOKENS | _BRACKETS - {'{', '${', '}'}
MODIFIER_TOKENS = CONDITIONS | _BRACKETS


class _Group:
    """The conditions of a statement, or of one bracket in it."""

    def __init__(self, level, outer=None):
        self.start = self.level = level
        # The deepest condition since the last comma, and in the group.
        self.argument_peak = self.peak = level
        self.outer = outer

    def cover(self, depth):
        self.argument_peak = max(self.argument_peak, depth)
        self.peak = max(self.peak, depth)

    def end_argument(self):
        self.level = self.argument_peak = self.start


class RubyNesting:
    """One block of a Ruby nesting metric, owned by its parser state.

    `tokens` are those it needs to read. Brackets only matter after the
    first condition of a statement. A bracket that was already open then has
    no group of its own: the statement's first group stands for it."""

    metric = 'max_nesting_depth'
    conditions = CONDITIONS
    level_keywords = _LEVEL_KEYWORDS

    def __init__(self, function, depth=0, parent=None):
        self.function = function
        self.depth = self.peak = depth
        self.parent = parent
        self.start_statement()

    def start_statement(self):
        self.tokens = _STATEMENT_TOKENS
        self.group = _Group(self.depth)

    def read(self, state, token):
        before_condition = self.tokens is _STATEMENT_TOKENS
        if before_condition and token not in self.conditions:
            return
        if getattr(token, 'is_member_name', False):
            return
        if not before_condition:
            if state.starts_statement(token):
                self.start_statement()
            elif token in _BRACKETS:
                self._read_bracket(token)
                return
        if token not in self.conditions:
            return
        group = self.group
        if token == '?':
            group.level += 1
            self.record(group.argument_peak + 1)
        elif state.follows_value():
            # A modifier encloses the whole preceding expression, including
            # any blocks that have already closed, as in end.compact if ready.
            # It stays open until its bracket or statement ends.
            self.record(group.peak + 1)
            group.start += 1
            group.end_argument()

    def _read_bracket(self, token):
        group = self.group
        if token in _OPENING:
            self.group = _Group(group.level, group)
        elif token == ',':
            group.end_argument()
        else:
            self.group = group.outer or _Group(self.depth)
            self.group.cover(group.peak)

    def condition(self, token, loop=None):
        # A decision in the header ends before the body starts.
        if token in self.conditions and not getattr(token, 'is_member_name', False):
            self.record(self.group.level + (loop in self.level_keywords) + 1)

    def block(self, function, opener):
        parent = self if function is self.function else None
        depth = self.group.level if parent else 0
        if opener in self.level_keywords:
            depth += 1
            self._report(function, depth)
        return type(self)(function, depth, parent)

    def finish(self):
        if self.parent is not None:
            if self.peak > self.parent.group.argument_peak:
                self.parent.record(self.peak)
            return self.parent
        return self

    def end_default(self):
        root = self
        while root.parent is not None:
            root = root.parent
        root.start_statement()
        return root

    def record(self, depth):
        self.tokens = _TOKENS_AFTER_CONDITION
        self.group.cover(depth)
        self.peak = max(self.peak, depth)
        self._report(self.function, depth)

    def _report(self, function, depth):
        if depth > getattr(function, self.metric):
            setattr(function, self.metric, depth)


class RubyStructures(RubyNesting):
    """Nested structures: a `do` block is one, and a ternary is not."""

    metric = 'max_nested_structures'
    conditions = CONDITIONS - {'?'}
    level_keywords = _LEVEL_KEYWORDS - {'case'} | {'do'}


class CombinedNesting:
    """Metrics that read the blocks of one parser together."""

    tokens = _TOKENS_AFTER_CONDITION

    def __init__(self, *parts):
        self.parts = parts

    def read(self, state, token):
        for part in self.parts:
            part.read(state, token)

    def condition(self, token, loop=None):
        for part in self.parts:
            part.condition(token, loop)

    def block(self, function, opener):
        return CombinedNesting(*[part.block(function, opener) for part in self.parts])

    def finish(self):
        return CombinedNesting(*[part.finish() for part in self.parts])

    def end_default(self):
        return CombinedNesting(*[part.end_default() for part in self.parts])


NESTING_METRICS = {nesting.metric: nesting for nesting in (RubyNesting, RubyStructures)}

"""The braces that open a JavaScript object literal or class body."""

from .javascript_statements import UNHEADED, opens_object


_CLASS_EXPRESSION_PREFIXES = frozenset((
    '=', '&&=', '||=', '??=', '?', ':', '&&', '||', '??', ','))
# In a block, a "{" after these opens a nested block and not an object.
_NESTED_BLOCK_PREFIXES = UNHEADED | {None, ';', '}', ')', 'catch'}


class JavaScriptObjectEntryMixin:
    # A class body or an object literal: braces that hold members.  The
    # reader also reads blocks such as `catch {` or `case 1: {` as objects.
    holds_members = False
    # The body of a `case`, or a block in it: braces that hold statements.
    _case_block = False
    _possible_regex_line = None
    _slash_can_close_literal = False
    as_namespace = False
    as_namespace_class = False
    _class_expression_roles = None

    def _remember_class_role(self):
        if not hasattr(self.context, 'closed_class_expression'):
            return
        if self._class_expression_roles is None:
            self._class_expression_roles = []
        previous = self._prev_token
        self._class_expression_roles.append(
            self._expression_body or previous in _CLASS_EXPRESSION_PREFIXES
            or previous in ('return', 'throw', 'yield') and not self.context.newline)

    def read_object(self):
        roles = self._class_expression_roles
        class_expression = False
        if roles:
            if self._class_body_pending:
                # A base class expression can leave the derived header open.
                class_expression = roles.pop() and not roles
            else:
                roles.clear()

        def callback(summary):
            if class_expression:
                self.context.closed_class_expression = True
            self._pending_bindings = summary
            self.next(self._state_global)

        object_reader = self._read_binding_candidate(
            '}', callback, as_object=True, track_complexity=False)
        object_reader.as_class = bool(self._class_body_pending)
        object_reader.holds_members = self._opens_members()
        object_reader._case_block = not object_reader.holds_members and (
            self._case_body_start if self.last_token == ':'
            else self._case_block and self.last_token in _NESTED_BLOCK_PREFIXES)
        if object_reader.as_class:
            self._class_body_pending -= 1
        object_reader._static_seen = self._static_seen
        object_reader._async_seen = self._async_seen
        self._static_seen = False
        self._async_seen = False
        if object_reader.as_class and self.as_namespace:
            object_reader.as_namespace_class = True
        return object_reader

    def _opens_members(self):
        """Whether the '{' just read holds members, `x = {` or a class
        body, and not statements, `finally {`."""
        previous = self.last_token
        if self._class_body_pending:
            return True
        if (previous == 'await' and self._prev_token == 'await'
                and getattr(self.context.current_function, 'javascript_async_body', False)):
            return True
        if previous is None:
            # A group's first token, `f({`, but in a block, `finally { {`.
            return not self.as_object
        if previous == ':':
            # A value, `{ a: {`, but in a block, `finally { label: {`.
            return self.holds_members
        if previous == '/':
            # Division takes an object across a line break unless the
            # slash can close a split regex literal on its own line.
            return not (self.context.newline and self._slash_can_close_literal)
        if self.context.newline and (
                previous == '!' or previous[0].isalpha() or previous[0] in '_$'):
            # A "{" that starts a line after a word or a '!' is almost always
            # a block: `return`, `x!`, `[1] as const`, `factory.of`.  An
            # object there, `export default` + line break + `{`, keeps its
            # base reading, without methods named like keywords.
            return False
        # The token of a regular expression starts with a space.
        return opens_object(previous.lstrip())

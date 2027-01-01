"""Class member context, field endings, modifiers, and class new handling."""

from .javascript_expression import active_js_state, ends_expression, is_identifier

# These words continue a class field value or, like `new`, end it themselves.
_VALUE_CONTINUATIONS = frozenset(('in', 'instanceof', 'as', 'satisfies', 'new'))


def completed_field_value(token, previous, postfix_operand=False):
    """Whether a class field value may already have ended with this token."""
    token = token or ''
    # Regex literals can start with whitespace. Preserve other token types.
    if token[:1].isspace():
        token = token.lstrip()
    return (ends_expression(token)
            or token == '!' and postfix_operand
            or previous == '.' and token.isidentifier())


# The tokens before the name of a method in an object literal; it reads
# the first member with no token before it.
_MEMBER_STARTS = frozenset((None, ',', '*', 'async', 'get', 'set'))
_CLASS_MEMBER_STARTS = frozenset((
    None, ';', '}', 'static', 'async', 'get', 'set', 'public', 'protected',
    'private', 'abstract', 'declare', 'override', 'readonly', 'accessor'))


class JavaScriptClassMembersMixin:
    _class_async_modifier = False
    _class_generator_modifier = False

    def _typed_class_member(self):
        return (self.as_class and not self._in_prop_value
                and self.context.class_field_annotations)

    def optional_member_context(self):
        state = active_js_state(self)
        return state._state == state._state_global and state._typed_class_member()

    def member_name_context(self, follower=None):
        """Whether a word before '(' here names a method, `catch(e) {}`."""
        state = active_js_state(self)
        # A semicolonless method's return type can still be open when
        # the next method name reaches the keyword counter.
        if state.as_class and getattr(state._state, 'class_member', False):
            return True
        if follower == '(' and state._state == state._dec:
            # The signature reader has not yet handed this object to its
            # member reader. Mark its first keyword before counting it.
            return (not state._signature and state.last_token in ('{', ',')
                    and state._parameter_bindings.in_object_pattern)
        # The newline flag stays false until this keyword is dispatched, so
        # a completed field value is still open. Expression completion at
        # the class boundary names the method before counters see it.
        if (state.as_class and state.holds_members and state._in_prop_value
                and state._state == state._state_global
                and completed_field_value(
                    state.last_token, state._prev_token,
                    getattr(state, '_postfix_operand', False))):
            return True
        return (state.holds_members
                and state._state in (state._state_global, state._read_decorator)
                and not state._in_prop_value and not state._default_value
                and (state.as_class or state.last_token in _MEMBER_STARTS)
                or state.as_class and getattr(state._state, 'can_end_class_field', False))

    def _read_decorator(self, token):
        """A "(" here calls the decorator, `@Input({transform: f}) size`.
        It does not open the parameters of a method."""
        if token == '(':
            self.next(self._state_global)
            self._read_parenthesis_group()
            self._prev_token = token
        elif self.last_token == '@' and is_identifier(token):
            self.last_tokens = self._prev_token = token
        elif token == '<' and self.context.class_field_annotations:
            self._consume_generic_type_params(self._read_decorator)
        elif not (token[0] == '<' and token[-1] == '>'):    # TSX: `<T>`
            self.next(self._state_global, token)

    def _end_field_before_modifier(self):
        """A modifier at a line start begins the next class member, so a
        field value written without ';' ends before it, as before a name."""
        if self.as_class and self._in_prop_value and self._ends_field_value():
            self._end_statement()

    def _end_field_before_member(self, token):
        """The next member can be named like a keyword, `const(e) {}`."""
        if (self.context.newline and is_identifier(token)
                and token not in _VALUE_CONTINUATIONS):
            self._end_field_before_modifier()

    def _ends_field_value(self):
        if not self.context.newline:
            return False
        return completed_field_value(
            self.last_token, self._prev_token,
            getattr(self, '_postfix_operand', False))

    def _optional_class_member(self):
        if not self._typed_class_member():
            return False
        self.context.add_condition(-1)
        return True

    def _starts_class_member(self):
        return (self.last_token in _CLASS_MEMBER_STARTS
                or self._ends_field_value())

    def _read_class_new(self, token, after_field_type=False):
        """Whether "new" names a class member outside a field value."""
        previous = self.last_token
        if self._class_body_pending and previous == 'extends':
            return False
        if self._in_prop_value:
            if after_field_type:
                self._end_statement()
            else:
                self._end_field_before_modifier()
            if self._in_prop_value:
                return False
        elif not (after_field_type or self._starts_class_member()):
            # A multiline initializer may already have cleared the field flag.
            if not (previous == '*' and (
                    self._class_generator_modifier or self._static_seen
                    or self._async_seen and self._class_async_modifier)):
                return False
        if self.started_function:
            if self._expression_body:
                self._pop_function_from_stack()
            else:
                self._discard_signature()
        if not self._handle_object_member(token):
            self.last_tokens = token
        self._prev_token = ''
        return True

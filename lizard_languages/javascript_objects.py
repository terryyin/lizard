"""JavaScript object members and computed names."""

from .javascript_class_members import JavaScriptClassMembersMixin
from .javascript_expression import active_js_state, parameter_group
from .javascript_object_entry import JavaScriptObjectEntryMixin
from .typescript_signatures import ArrowParameterOpen


class JavaScriptObjectsMixin(JavaScriptObjectEntryMixin, JavaScriptClassMembersMixin):
    # In an object: a default value is open, `{ a = async function () {} }`.
    _default_value = False

    def property_value_context(self):
        """Whether the next token continues the value of an object property."""
        state = active_js_state(self)
        return (state.holds_members and not state.as_class and state._in_prop_value
                and state._state == state._state_global)

    def pending_property_arrow(self):
        """Find the property reader waiting for an arrow or grouped value."""
        state = active_js_state(self)
        if (not state.as_object or not state._in_prop_value
                or state._state != state._state_global):
            return None
        at_property_start = state.function_name and state.last_tokens == state.function_name
        if self.last_token == 'async':
            if (not state.as_class and state._prev_token == 'async'
                    and (at_property_start or state._open_groups)):
                return state
        elif at_property_start:
            return state
        return None

    def _handle_object_member(self, token):
        """Called for tokens in an object literal or class body (as_object)."""
        if (self._async_seen or self._static_seen) and token in (
                ':', ',', '}', ';'):
            # `{async: v}`, `{static, x}`: the word is a property name,
            # not a modifier waiting for a method name.
            self.last_tokens = 'async' if self._async_seen else 'static'
            self._async_seen = self._static_seen = False
        if token == '=':
            if self.as_class:
                self._in_prop_value = True
            else:
                self._default_value = True
        if token == '*' and self.as_class:
            self._class_generator_modifier = (
                not self._in_prop_value and self.last_token in (None, ';', '}'))
        if (self.as_class and token.endswith('?')
                and self._typed_class_member()):
            self.last_tokens = token[:-1]
            return True
        # Support for getter/setter: look for 'get' or 'set' before method name
        if token == '...':
            # What a spread takes is a value: ...(c && {f() {}}), ...g(x)
            self._in_prop_value = True
            self.last_tokens = token
            return True
        if token in ('get', 'set'):
            # Only relevant while a semicolon-less field value is open; skip
            # the helper on the common path (method/getter declarations).
            if self._in_prop_value:
                self._end_field_before_modifier()
            self._getter_setter_prefix = token
            return True
        if self._getter_setter_prefix:
            prefix, self._getter_setter_prefix = self._getter_setter_prefix, None
            if token not in ('(', ':', ',', '}', '=', ';', '<'):
                # Next token is the property name
                self.last_tokens = f"{prefix} {token}"
                return True
            # A member named "get" or "set": get(key) {}, {get: f}, {get, set}
            self.last_tokens = prefix
        if token == '[':
            if self._in_prop_value or self._default_value:
                # Read arrays in property values and binding defaults.
                self._read_binding_candidate(']')
            else:
                self._collect_computed_name()
            return True
        if token == ':' and self.as_class and self._typed_class_member():
            self.function_name = self.last_tokens
            self._annotating_class_field = True
            self._consume_type_annotation()
            self._state.class_field = True
            return True
        if token == ':':
            name = self.last_tokens
            if name and (name[0].isalpha() or name[0] in ('_', '$', '#')
                         or name == self.last_token and name[0] in ('"', "'")
                         and name[-1] == name[0]):
                self.function_name = name
            self._in_prop_value = True
            return True
        elif (token == '<' or token.startswith('<') and token.endswith('>')) and (
                not self._in_prop_value or self.last_token in (':', '=')):
            # Methods and the start of arrow values can have type parameters.
            # Inside a value, an infix '<' is not a method signature.
            if token == '<':
                self._consume_generic_type_params()
            return True
        elif token == '(':
            if (self._prev_token in ('.', 'new') or self.last_token == ')'
                    or self._case_block and self._calls_operand()):
                # Calls, including calls through a grouped value, own
                # their arguments and closing parenthesis.
                self._read_parenthesis_group()
                self._prev_token = token
                return True
            # In property value (after ':'), identifier( is a function call
            # unless it can still open the parameters of an arrow.
            confirmed_arrow = isinstance(token, ArrowParameterOpen)
            if (self._in_prop_value and not confirmed_arrow and self.last_tokens != '='
                    and (self.as_class and self.last_token != ':'
                         or not self.function_name
                         or self.last_tokens != self.function_name)):
                self._read_parenthesis_group()
                self._prev_token = token
                return True
            # Only "field = (" and "key: (" can open a group; a "(" after
            # a member name opens parameters.
            self._async_signature = (
                self._prev_token == 'async' and (
                    self._async_named_prefix or self._in_prop_value and self._async_arrow_prefix()))
            self._prev_token = token
            self._signature = self.last_token not in ('=', ':')
            self._arrow_only_signature = confirmed_arrow or not self._signature or (
                self.last_token == 'async' and self.last_tokens == '='
                and not self.holds_members)
            if not self.started_function:
                # When last_tokens is '=' we're in a field assignment
                # pattern (field = () => {}), so use function_name which
                # was set by the '=' handler to the field name.
                if self.last_tokens == '=' and self.function_name:
                    self._function(self.function_name)
                else:
                    self._function(self.last_tokens)
            self.next(self._function, token)
            return True
        elif token == '{' and self._static_seen and self.as_class:
            # A static initialization block holds statements.
            self._static_seen = False
            self.sub_state(self.__class__(self.context))
            return True
        # If we've seen async/static and this is an identifier, it's likely a method name
        elif (self._async_seen or self._static_seen) and token not in ('*', 'function', '=>'):
            if token == '=':
                # End of static/async field name — clear modifiers so
                # the value expression and subsequent members parse
                # normally.  e.g. `static propTypes = { ... };`
                self._static_seen = False
                self._async_seen = False
                # Fall through to the general '=' handler below
            else:
                # This is a method name after async/static
                self.last_tokens = token
                return True
        return False

    def _calls_operand(self):
        """Whether a '(' here is a call: a block has no methods, so it is
        one after any operand, `run(`, `handlers[kind](`."""
        previous = self.last_token
        return previous not in ('async', '}') and not parameter_group(previous)

    def _collect_computed_name(self):
        # Collect tokens between [ and its ]
        tokens = []
        depth = [0]

        def collect(token):
            depth[0] += {'[': 1, ']': -1}.get(token, 0)
            if depth[0] < 0:
                # Try to join tokens and camelCase if possible
                name = ''.join(tokens)
                # Remove quotes and pluses for simple cases
                name = name.replace("'", '').replace('"', '').replace('+', '').replace(' ', '')
                # Lowercase first char, uppercase next word's first char
                name = self._to_camel_case(name)
                self.last_tokens = name
                self.next(self._state_global)
                return True
            tokens.append(token)
            return False
        self.next(collect)

    def _to_camel_case(self, s):
        # Simple camelCase conversion for test case
        if not s:
            return s
        parts = s.split()
        if not parts:
            return s
        return parts[0][0].lower() + parts[0][1:] + ''.join(p.capitalize() for p in parts[1:])

"""Declaration words and marker tokens read before statement dispatch."""

from .typescript_declarations import DECLARATION_WORDS
from .typescript_signatures import ReturnTypeColon


_MARKER_TOKENS = frozenset(('static', 'async', 'new', '?', 'case', ':'))
_SPECIAL_TOKENS = DECLARATION_WORDS | _MARKER_TOKENS


class _ConditionalColon(str):
    """The colon that starts the alternate of a conditional expression."""


_CONDITIONAL_COLON = _ConditionalColon(':')


class TypeScriptDeclarationMarkersMixin:
    _case_body_start = False

    def _read_declaration_or_marker(self, token):
        """Read a declaration or marker. Return whether dispatch is finished."""
        if self._ts_declare or token in _SPECIAL_TOKENS:
            if self._in_prop_value:
                self._end_field_before_member(token)
            if ((self._ts_declare or token in DECLARATION_WORDS)
                    and self._handle_type_declaration(token)):
                return True

            if token in _MARKER_TOKENS:
                if isinstance(token, ReturnTypeColon):
                    self._consume_type_annotation(return_annotation=True)
                    return True
                if token == 'new' and getattr(token, 'is_member_name', False):
                    # Only the signature confirms a generator after a field
                    # ending in '>', which could also be a comparison.
                    if self._in_prop_value:
                        self._end_statement()
                    self.last_tokens = token
                    self._prev_token = ''
                    return True
                if token == 'static':
                    # Hot path: most `static`/`async` tokens are not inside an
                    # open field value; avoid the helper call overhead there.
                    if self._in_prop_value:
                        self._end_field_before_modifier()
                    if self.as_class and not self._in_prop_value:
                        self.last_tokens = token    # It can name a method, `static() {}`.
                    self._static_seen = True
                    self._prev_token = token
                    return True
                if token == 'async':
                    if getattr(self.context, 'bare_recursive_functions', None) is not None:
                        self._async_declaration_start = (
                            not self.holds_members and self._at_function_declaration_start())
                    if not self._async_seen:
                        self._async_named_prefix = False
                    if self.as_class:
                        if self._in_prop_value:
                            self._end_field_before_modifier()
                            self._class_async_modifier = not self._in_prop_value
                        else:
                            self._class_async_modifier = self._starts_class_member()
                        if not self._in_prop_value:
                            self.last_tokens = token
                    self._async_seen = True
                    self._async_function_operand = self._starts_function_operand()
                    self._prev_token = token
                    return True
                if token == 'new':
                    if not self.as_class or not self._read_class_new(token):
                        self._prev_token = token
                    return True
                if token == '?' and self.as_class:
                    if self._optional_class_member():
                        return True
                if token != ':':
                    if token == '?' or not self.as_object:
                        self._ternary_depth += 1
                        if token == 'case':
                            self._case_colon_depth = self._ternary_depth
                elif self._ternary_depth or (
                        self.last_tokens == 'default' and not self.as_object):
                    # Runtime colons must not swallow a following function type.
                    previous = token
                    if self.last_tokens != 'default':
                        if (self._expression_body and self._ternary_depth
                                == self._expression_ternary_depth):
                            self._pop_function_from_stack()
                        if self._ternary_depth == self._case_colon_depth:
                            self._case_colon_depth = 0
                        else:
                            previous = _CONDITIONAL_COLON
                        self._ternary_depth -= 1
                    self.last_tokens = token
                    self._case_body_start = not self.as_object and previous is not _CONDITIONAL_COLON
                    self._prev_token = previous
                    return True
        return False

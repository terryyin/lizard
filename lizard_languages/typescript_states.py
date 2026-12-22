"""Shared JavaScript and TypeScript runtime state dispatch."""

from .code_reader import CodeStateMachine
from .javascript_bindings import BindingSummary, JavaScriptBindingsMixin
from .javascript_expression import JSXChildBrace, ends_expression, starts_statement
from .javascript_functions import JavaScriptFunctionsMixin
from .javascript_objects import JavaScriptObjectsMixin
from .typescript_declaration_markers import (
    TypeScriptDeclarationMarkersMixin, _CONDITIONAL_COLON)
from .typescript_declarations import TypeScriptDeclarationsMixin
from .typescript_signatures import ArrowParameterOpen, ArrowTypeParameter
from .typescript_state_lifecycle import TypeScriptStateLifecycleMixin
from .typescript_type_annotation import (
    TypeScriptTypeAnnotationStates, can_take_type_arguments)

_TAIL_TOKENS = frozenset(('`', ':', ',', '!', '/'))
_BODY_AND_TAIL_TOKENS = _TAIL_TOKENS | {'{'}
# These operators require a value on their right.
_FUNCTION_OPERAND_PREFIXES = frozenset(('=', '||', '&&', '??', '?'))


class TypeScriptStates(TypeScriptStateLifecycleMixin, JavaScriptBindingsMixin,
                       JavaScriptFunctionsMixin, JavaScriptObjectsMixin,
                       TypeScriptDeclarationMarkersMixin,
                       TypeScriptDeclarationsMixin, CodeStateMachine):
    _async_function_operand = False
    _case_colon_depth = 0
    _function_operand = False
    function_operand_body = False

    def _async_arrow_prefix(self):
        return (self.last_token == 'async' and not self.context.newline
                or isinstance(self.last_token, ArrowTypeParameter))

    def _state_global(self, token):
        if self._pending_bindings:
            self._resolve_pending_bindings(token)
        if self._async_seen:
            if isinstance(token, ArrowTypeParameter):
                return
            if token not in ('(', '=>') and not token.startswith('<'):
                # Keep the prefix through a method name or a bare parameter.
                self._async_named_prefix = (
                    self.last_token == 'async' and not self.context.newline
                    and token.replace('$', '_').isidentifier())
        if self._read_declaration_or_marker(token):
            return
        if token == '<':
            self._generic_prefix = self._prev_token
            if isinstance(token, ArrowTypeParameter):
                # The formal list sees the closing angle and the original prefix.
                self._prev_token = '>'
                self._consume_generic_type_params()
                return
        if self.as_object and self._handle_object_member(token):
            return
        if token in ('.', '?.'):
            self._state = self._field
            self.last_tokens += token
            # A qualified constructor still owns its type arguments.
            if self._prev_token != 'new' or not self.context.class_field_annotations:
                self._prev_token = '.'
            return
        if token == 'function' and not getattr(token, 'is_member_name', False):
            if getattr(self.context, 'bare_recursive_functions', None) is not None:
                self._explicit_function = True
                self._local_function_declaration = self._starts_local_function_declaration()
            self._function_operand = self._starts_function_operand()
            if self.started_function and not self.as_object:
                self._pop_function_from_stack()
            self._signature = True
            self._arrow_only_signature = False
            self._state = self._function
            self._async_signature = (
                self.last_token == 'async' and self._prev_token == 'async'
                and not self.context.newline)
        elif (token in ('if', 'switch', 'for', 'while', 'catch')
              and not getattr(token, 'is_member_name', False)):
            self._condition_kind = token
            self.next(self._expecting_condition_and_statement_block)
        elif (token in ('else', 'do', 'try', 'final')
              and not getattr(token, 'is_member_name', False)):
            self.next(self._expecting_statement_or_block)
        elif token in ('=>',):
            # A return annotation changes last_token, but the parameter
            # list remains the last runtime token before the arrow.
            if self._prev_token != '(':
                self._async_signature = self._async_seen and self._async_named_prefix
            self._arrow_line = self.context.current_line
            if not self._pending_bindings:
                name = (self.last_token if self._async_seen and self.last_token == 'async'
                        else self.last_tokens)
                if name.replace('$', '_').isidentifier():
                    self._pending_bindings = BindingSummary(0, 0, 0, [name])
            self._state = self._arrow_function
        elif token == '=':
            if self._declaration_binding is not None:
                self._declaration_binding = False
            name = self.last_tokens
            if name and (name[0].isalpha() or name[0] in ('_', '$', '#')):
                self.function_name = name
        elif token == '<' and (self._class_body_pending or getattr(token, 'is_constructor_type', False)):
            self._consume_generic_type_params()
        elif token == "(":
            self._async_signature = (
                self._prev_token == 'async' and self._async_arrow_prefix())
            self._parenthesis_prefix = self._prev_token
            if isinstance(token, ArrowParameterOpen):
                self._signature = self._arrow_only_signature = True
                self.next(self._function, token)
            elif (self._prev_token in ('.', 'new')
                    or self._binding_candidate
                    and self._binding_candidate.in_expression):
                self._read_parenthesis_group()
            elif (self.function_name
                  and (self.last_tokens == self.function_name
                       or self._prev_token in ('=', 'async')
                       or self._prev_token == '>'
                       and self._generic_prefix in ('=', 'async'))):
                # Only "name = (" can open a group.
                self._signature = self.last_token != '='
                self._arrow_only_signature = True
                if not self.started_function:
                    self._function(self.function_name)
                self.next(self._function, token)
            else:
                self.function_name = ''
                self._read_parenthesis_group()
            self._parenthesis_group = (
                self._state if isinstance(self._state, self.__class__) else None)
        elif token == '[' and self._prev_token not in ('.', ')', ']', '}'):
            previous = self._prev_token
            operand = (previous and (previous[0].isalnum()
                                     or previous[0] in '_$#\'"`'))
            if (not operand or previous in
                    ('const', 'let', 'var', 'return', 'throw', 'yield', 'await')):
                self._read_binding_candidate(']')
        elif type(token) is JSXChildBrace:
            # Read a JSX child expression like a parenthesized one, so
            # `{(p) => (<a/>)}` and `{c && <a onClick={() => f()}/>}` keep
            # their arrows instead of being taken for an object literal.
            group = self.__class__(self.context)
            group._call_group = True
            self.sub_state(group)
        elif token == '{':
            signature_paren = getattr(self, '_signature_paren', None)
            if signature_paren is not None and self.started_function and not self._expression_body:
                signature_paren.starts_function = True
                self._signature_paren = None
            # Expression arrows read object operands; block bodies and typed
            # signatures awaiting a real body still open a nested function.
            if self.started_function and not self._expression_body:
                self.context.current_function.javascript_async_body = self._async_signature
                self.sub_state(
                    self.__class__(self.context),
                    self._end_function_body)
            elif self._statement_block_start():
                # A block statement, `{ const r = f(() => 1); }`, holds
                # statements rather than object members.
                self._expecting_statement_or_block(token)
            else:
                self.read_object()
        elif token == ')' and self._open_groups:
            self._end_grouped_function_expression()
        elif token in ('}', ')') or (
                token == ']' and self._binding_candidate
                and not self._binding_candidate._frames):
            self._empty_parenthesis = self.last_token is None
            if token == '}' and self.function_operand_body:
                self.context.last_closed_function_operand = self.context.current_function
            self.statemachine_return()
        elif token == ';' or (
                # A binding/object/call reader owns an arrow's enclosing comma.
                # Global expression arrows retain commas in generic calls.
                token == ',' and self._expression_body
                and not getattr(token, 'is_type_argument_comma', False)
                and (self.as_object or self._binding_candidate
                     or self._call_group)
        ) or (
                # After an argument/declarator/generic comma, keep ending
                # expression arrows here, at the next line's first token.
                self.context.newline
                # An object property value can continue across line breaks.
                and (not self.as_object or self.as_class
                     or not self._in_prop_value or self.started_function)
                # A leading operator can continue a class field initializer.
                and (not (self.as_class and self._in_prop_value) or starts_statement(token))
                and (not self._expression_body or self.last_token == ','
                     and not getattr(self.last_token, 'is_type_argument_comma', False))):
            self._end_statement()

        if token in _BODY_AND_TAIL_TOKENS:
            if token == '{' and self._function_operand and self.started_function and not self._expression_body:
                self._state.function_operand_body = True
                self._function_operand = False
            elif token == '`':
                self.next(self._state_template_literal)
            elif token == ':' and not self.as_object:
                self._read_runtime_colon()
                return
            elif token == '!':
                self._postfix_operand = self._assertion_operand()
            elif token == '/':
                line = self.context.current_line
                self._slash_can_close_literal = self._possible_regex_line == line
                # A bare slash after an operand divides. A reader waiting
                # for an operand or a statement may see a split regex.
                if (not self._prev_token or self.last_token in ('}', 'return', 'throw')
                        or not ends_expression(self.last_token or '')):
                    self._possible_regex_line = line
            elif token == ',' and not getattr(token, 'is_type_argument_comma', False):
                if self._declaration_binding is not None:
                    self._declaration_binding = True
                    if self._recursive_declaration_kind:
                        self.next(self._read_declarator)
                if self.as_object:
                    self._in_prop_value = self._default_value = False
        self.last_tokens = token
        # Don't overwrite _prev_token if it's 'new' (preserve for next token)
        if self._prev_token != 'new':
            self._prev_token = token

    def type_argument_context(self):
        if isinstance(self._state, TypeScriptStates):
            return self._state.type_argument_context()
        previous = self.last_token
        if self._class_body_pending or self.started_function and not self._expression_body:
            return False
        if self.as_object and not self.holds_members:
            return False
        if self._state != self._state_global and not (
                isinstance(self._state, TypeScriptTypeAnnotationStates)
                and self._state.runtime_assertion and self._state.accepts_type_arguments()):
            return False
        if previous == '!':
            return getattr(self, '_postfix_operand', False)
        return can_take_type_arguments(previous)

    def _starts_function_operand(self):
        """Check whether the explicit function is in expression position."""
        context = self.context
        if not (getattr(context, 'class_field_annotations', False)
                and hasattr(context, 'last_closed_function_operand')):
            return False
        previous = self.last_token
        if previous == 'async':
            return not context.newline and self._async_function_operand
        return (previous in _FUNCTION_OPERAND_PREFIXES
                or previous == ':' and self._prev_token is _CONDITIONAL_COLON
                or previous in ('return', 'yield', 'throw') and not context.newline)

    def _state_template_literal(self, token):
        if token == '`':
            self.next(self._state_global)

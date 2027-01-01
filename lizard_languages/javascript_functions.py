"""JavaScript function signatures, bodies and optimistic arrow recognition."""

from .javascript_async_parameters import JavaScriptAsyncParametersMixin
from .javascript_bindings import JavaScriptBindings
from .javascript_conditional_colons import JavaScriptConditionalColonsMixin
from .javascript_ended_signatures import JavaScriptEndedSignaturesMixin
from .javascript_expression import (
    FunctionCallParen, JSXChildBrace, JSXMarkup, OPERAND_WORDS,
    active_js_state, ends_expression,
    parameter_group, starts_statement)

from .typescript_type_annotation import TypeScriptTypeAnnotationStates
from .typescript_signatures import ArrowTypeParameter

# Public API kept stable for external callers.
__all__ = (
    'OPERAND_WORDS', 'JSXChildBrace', 'JSXMarkup', 'ends_expression',
    'starts_statement', 'parameter_group', 'JavaScriptFunctionsMixin')


class JavaScriptFunctionsMixin(
        JavaScriptConditionalColonsMixin, JavaScriptEndedSignaturesMixin,
        JavaScriptAsyncParametersMixin):
    _explicit_function = False
    _local_function_declaration = False
    _arrow_only_signature = False

    def _read_parenthesis_group(self):
        """Only possible signatures need provisional binding frames."""
        if parameter_group(self._prev_token):
            return self._read_binding_candidate(')')
        group = self.__class__(self.context)
        group._call_group = True
        self.sub_state(group)
        return group

    def type_literal_context(self):
        """Whether this token is in the braces of an open annotation."""
        active = active_js_state(self)
        if active is not self:
            return active.type_literal_context()
        if isinstance(self._state, TypeScriptTypeAnnotationStates):
            return self._state.in_type_literal
        return (getattr(self._state, '__func__', None) is self._dec.__func__
                and self._parameter_bindings.in_type_literal)

    def return_annotation_context(self):
        """Return ternary depth and whether the completed group proves a signature."""
        state = active_js_state(self)
        group = getattr(state, '_parenthesis_group', None)
        if (state._state == state._state_global and state.last_token == ')'
                and group is not None and parameter_group(state._parenthesis_prefix)):
            return (state._ternary_depth,
                    group._empty_parenthesis or getattr(group, '_typed_parameters', False))
        return None

    def pending_async_parameter(self):
        state = active_js_state(self)
        if state._state == state._after_possible_async_parameter:
            return state
        return None

    def return_type_question(self):
        annotation = active_js_state(self)._state
        return (isinstance(annotation, TypeScriptTypeAnnotationStates)
                and annotation.owns_return_type_question)

    def generic_async_arrow(self):
        """Only an async value can open a generic arrow, not a method named async."""
        state = self.parameter_initializer_arrow('async') or active_js_state(self)
        if (state._state == state._state_global and state._prev_token == 'async'
                and (not state.as_object or state._in_prop_value)):
            return state
        return None

    def parameter_initializer_arrow(self, previous):
        """Find the initializer state that can open an arrow signature."""
        initializer = active_js_state(self)._initializer_reader
        if initializer is None:
            return None
        if previous == '=':
            return initializer if initializer.last_token is None else None
        state = active_js_state(initializer)
        if (state._state == state._state_global and state._prev_token == previous
                and (previous == 'async' or previous == '>'
                     and self.context.class_field_annotations and state._generic_prefix == 'async')):
            return state
        return None

    def _push_function_to_stack(self):
        if self._in_abstract_context:
            return
        self.started_function = True
        self.context.push_new_function(self.function_name or '(anonymous)')

    def _function(self, token):
        if token == '*':
            return
        if token == '<':
            # Generic type params: function name<T>(...) — consume <...>
            # so function_name (already set) is preserved and "(" still
            # opens the parameters.
            self._consume_generic_type_params(self._function)
            return
        if token.startswith('<') and token.endswith('>') and len(token) > 1:
            # Single-token generic from TSX tokenizer (e.g., <T>, <Props>)
            return
        if token != '(':
            if self._local_function_declaration:
                self._local_function_declaration = False
                self._record_recursive_local(token, 'function', self.context.current_function)
            # Only set function_name for valid identifiers
            if token and (token[0].isalpha() or token[0] in ('_', '$', '#')):
                self.function_name = token
            else:
                self.function_name = ''
            # Reset modifiers after setting function name
            self._static_seen = False
            self._async_seen = False
        else:
            recursive_name = ''
            if self._explicit_function:
                recursive_name = self.function_name
                self._explicit_function = self._local_function_declaration = False
            if self._expression_body:
                function = self.context.current_function
                self._arrow_signature = (
                    function.long_name, list(function.full_parameters))
            if not self.started_function:
                self._push_function_to_stack()
                if self.started_function and not self._signature:
                    # For the extensions: this "(" can open a group.
                    self.context.current_function.optimistic = True
                self._signature_paren = token if isinstance(token, FunctionCallParen) else None
            if (self._in_abstract_context and self.as_namespace_class
                    and getattr(self.function_name, 'is_member_name', False)):
                # This signature did not open its own function record.
                self._parameter_bindings = JavaScriptBindings(')', parameters=[])
            else:
                self._parameter_bindings = JavaScriptBindings(
                    ')', self.context.current_function, recursive_name=recursive_name)
            self._decorated_parameters = False
            self._grouped_object_member = None
            self._state = self._dec
            self.context.add_to_long_function_name(" " + token)

    def _dec(self, token):
        if isinstance(token, ArrowTypeParameter):
            self.context.add_to_long_function_name(" " + token)
            return
        if (token in ('as', 'satisfies') and not self._signature
                and self._grouped_object_member and self.last_token == '}'
                and self._parameter_bindings.at_root
                and self.context.class_field_annotations
                and self._assertion_operand()):
            self._consume_type_annotation(chained_assertions=True)
            return
        if not self._signature and self._parameter_bindings.in_object_pattern:
            if token == '(' and self._grouped_object_member:
                self._read_grouped_object_method(token)
                return
            self._grouped_object_member = (
                token if self.last_token in ('{', ',')
                and token.replace('$', '_').isidentifier() else None)
        if token == '(' and self._parameter_bindings.at_start:
            # Grouped expression, such as an arrow IIFE, rather than parameters.
            self._abandon_optimistic_parameter_group()
            self.next(self._state_global)
            self._read_binding_candidate(')')
            return
        if (token == 'async' and not self._signature
                and self._parameter_bindings.at_start
                and self.last_token == '('):
            self.next(self._after_possible_async_parameter)
            self.context.ended_signatures.append(self)
            return
        if token == '@':
            self._decorated_parameters = True  # constructor(@Inject(T) x)
        elif self._expression_operand(token):
            # A call, member access or logical object operand at the group
            # root makes this an expression. Replay the preceding token.
            name = self.last_token
            self._abandon_optimistic_parameter_group()
            self.next(self._state_global, name)
            self.next(self._state_global, token)
            return
        if (token == 'function' and not self._parameter_bindings.defaults
                and not getattr(token, 'is_member_name', False)):
            # The optimistic named-arrow signature is an IIFE expression.
            self._abandon_optimistic_parameter_group()
            self.next(self._state_global, token)
            return
        if (self._parameter_bindings.at_start and self.last_token == '('
                and token.startswith('<') and len(token) > 1):
            # Parenthesized JSX: `c = (<div>…</div>)`, not parameters.
            self._abandon_optimistic_parameter_group()
            self.next(self._state_global, token)
            return
        event = self._read_parameter_binding(token)
        if event.ended:
            if self._parameter_bindings.recursive_name and not self._parameter_bindings.shadowed:
                self.context.bare_recursive_functions.add(self.context.current_function)
            if (self.started_function and not self._expression_body
                    and hasattr(self.context, 'cognitive_formals_end')):
                self.context.cognitive_formals_end = self.context.current_function
            self._state = self._expecting_func_opening_bracket
            self.context.ended_signatures.append(self)
        elif (not event.in_expression or event.root_separator) and token != '(':
            return
        self.context.add_to_long_function_name(" " + token)

    def _expecting_func_opening_bracket(self, token):
        if (token == ':' and self.as_namespace_class
                and getattr(self.function_name, 'is_member_name', False)):
            self._consume_type_annotation(return_annotation=True)
            return
        # Do not reset started_function for arrow functions (=>)
        if token == ':':
            if not self.as_class or self.function_name not in ('new', 'get new', 'set new'):
                self.next(self._state_global)
            self._consume_type_annotation(
                return_annotation=True,
                property_arrow_return=self._in_prop_value and not self.as_class
                and self._arrow_only_signature)
            return
        elif token == ';' and self.as_object and self._in_abstract_context:
            # Abstract method declaration ends with ';' — no body
            if self.started_function:
                self._pop_function_from_stack()
            self._in_abstract_context = False
            self.next(self._state_global)
        elif token != '{' and token != '=>':
            self._discard_signature()
        self.next(self._state_global, token)

    def _field(self, token):
        if token in ('(', '['):
            # Optional calls and subscripts retain ordinary bracket handling;
            # arguments may contain arrow functions and nested expressions.
            self.function_name = ''
            self._prev_token = '.'
            self.next(self._state_global, token)
            return
        if token == '<' and getattr(token, 'is_type_argument', False):
            self.next(self._state_global, token)    # `read?.<() => void>(key)`
            return
        self.last_tokens += token
        self._state = self._state_global

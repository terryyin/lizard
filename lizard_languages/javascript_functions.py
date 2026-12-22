"""JavaScript function signatures, bodies, optimistic arrow recognition,
and where an expression-bodied arrow ends."""

from lizard_core.file_info_builder import FileInfoBuilder

from .javascript_bindings import JavaScriptBindings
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


class _ConditionalColon(str):
    """The separator between a conditional expression's two arms."""

    is_conditional_colon = True


class _ArrowEndingColon(_ConditionalColon):
    """A conditional separator that also ends the preceding arrow body."""

    ends_arrow_body = True


class _CaseLabelColon(str):
    """The separator between a switch case label and its body."""

    is_case_label_colon = True


class _ArrowEndingCaseLabelColon(_CaseLabelColon):
    ends_arrow_body = True


_CONDITIONAL_COLON = _ConditionalColon(':')
_ARROW_ENDING_COLON = _ArrowEndingColon(':')
_CASE_LABEL_COLON = _CaseLabelColon(':')
_ARROW_ENDING_CASE_LABEL_COLON = _ArrowEndingCaseLabelColon(':')


class JavaScriptFunctionsMixin:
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

    def _pop_function_from_stack(self):
        if self.started_function:
            context = self.context
            function = context.current_function
            context.end_of_function()
            if function.defined_in_function:
                # A callback can own the final line of the enclosing arrow.
                enclosing = context.current_function
                enclosing.end_line = max(enclosing.end_line, function.end_line)
        if self._expression_body:
            self._close_expression_body()
        self.started_function = None
        self._in_prop_value = False

    _pending_type_alias = False

    def end_expression_before(self, token):
        """Called by the reader with a line's first token before it is
        counted, so an ended arrow or abandoned signature keeps none of it."""
        if (self._state == self._expecting_func_opening_bracket
                and self.started_function and starts_statement(token)
                and token != '{'):
            # A line break after ")" ends the statement unless "{" opens the
            # body (`function f()\n{`). A line break before "=>" is invalid.
            self._discard_signature()
            if not self.started_function:
                return
        if (self._state == self._state_global and not self._class_body_pending
                and ends_expression(self.last_token)
                and starts_statement(token)):
            self._end_statement()
        elif (isinstance(self._state, TypeScriptTypeAnnotationStates)
              and self._state.runtime_assertion and self._state.ends_before_line(token)):
            # The annotation will replay this token after the counters run.
            self._end_statement()
        elif (self._pending_type_alias and ends_expression(self.last_token)
              and starts_statement(token)):
            # The type keyword at the end of this arrow was an identifier.
            self._pending_type_alias = False
            self.next(self._state_global)
            self._end_statement()

    def end_signature_before(self, token):
        """Called by the reader with the token after a signature's ")"
        before it is counted.  A token that cannot start the body shows that
        the signature was an expression, `x = (a)` + `if (b)`: the function
        is discarded now, so the token counts for the function around it."""
        if token == '{':
            # An initializer such as `x = (value)` needs an arrow.
            # Its following brace belongs to a separate block.
            # pylint: disable-next=comparison-with-callable
            if self._arrow_only_signature and self._state == self._expecting_func_opening_bracket:
                self._discard_signature()
                if not self._class_body_pending:
                    self._end_statement()
                    self.next(self._expecting_statement_or_block)
            return
        if token in ('=>', ':') or (
                token == ';' and self.as_object and self._in_abstract_context):
            return      # for _expecting_func_opening_bracket
        if self._state == self._after_possible_async_parameter:
            if token == '?' and self.context.class_field_annotations:
                return  # Preprocessing distinguishes a spaced optional marker.
            if not self._follows_async_parameter(token):
                self._begin_grouped_async_expression()
            return
        self._discard_signature()

    def _discard_signature(self):
        """The signature was an expression, `x = (a) && b`: discard the
        function that its "(" started.  In an arrow's expression body,
        `v => o.x = (v) && b`, the "(" started none, so the arrow goes on
        with its own signature and without the parameter defaults."""
        if self._expression_body:
            function = self.context.current_function
            function.long_name, function.full_parameters = self._arrow_signature
            self.context.add_condition(-self._parameter_bindings.defaults)
        elif self.started_function:
            self._abandon_function()
        self._state = self._state_global

    def _abandon_function(self):
        """Discard an optimistic signature that proved to be an expression."""
        expression = self.context.current_function
        expression.abandoned = True     # for the extensions
        self.context.forgive = True
        self.context.end_of_function()
        self.started_function = None
        # Conditions, tokens and lines of the expression, as in
        # "x = (a && b) || c", belong to the function around it; its first
        # token and line are counted there already. Parameter defaults stay out.
        self.context.add_condition(expression.cyclomatic_complexity - 1
                                   - self._parameter_bindings.defaults)
        self.context.current_function.token_count += expression.token_count - 1
        self.context.current_function.nloc += expression.nloc - 1
        if self._expression_body:
            self._close_expression_body()

    def _abandon_optimistic_parameter_group(self):
        """Grouped expression (IIFE), not parameters; keep the open "("."""
        self._abandon_function()
        self._open_groups += 1

    def _end_grouped_function_expression(self):
        """")" closes "(() => …)" / "(function () {})", not the outer block."""
        self._open_groups -= 1
        self._pop_function_from_stack()

    def _close_expression_body(self):
        self._expression_body = False
        self.context.expression_arrows.remove(self)

    def _arrow_function(self, token):
        self._push_arrow_function()
        arrow_line = getattr(self, '_arrow_line', None)
        if (arrow_line is not None and self.started_function
                and self.context.current_function):
            # The body may start on the next line: `(e) =>\n  f(e)`.
            self.context.current_function.start_line = arrow_line
        if self.started_function and token != '{':
            self.context.current_function.javascript_async_body = self._async_signature
        if token == '{':
            # A block body closes any expression body (`a => b => {}`).
            if self._expression_body:
                self._close_expression_body()
        elif self.started_function and not self._expression_body:
            # An expression body has no closing token, so a later "{" is an
            # object operand; the reader asks the innermost open one at each
            # line start (end_expression_before). Function-type "=>" must not
            # reach here (see type annotation states).
            self._expression_body = True
            # Nested curried arrows reuse this function and keep its owner.
            self._expression_ternary_depth = self._ternary_depth
            self.context.expression_arrows.append(self)
        # Clear function_name so expression-body ( doesn't re-enter _function
        self.function_name = ''
        # Clear modifiers so the body's opening { isn't captured by the
        # async/static handler in the class body path.
        self._async_seen = False
        self._static_seen = False
        self.next(self._state_global, token)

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

    def _after_possible_async_parameter(self, token):
        if self._follows_async_parameter(token):
            if getattr(token, 'is_optional', False):
                # The default condition counter charged the spaced '?'.
                self.context.add_condition(-1)
            self._read_parameter_binding('async')
            self.next(self._dec, token)
        else:
            self._begin_grouped_async_expression()
            self._replay_token(token)

    @staticmethod
    def _follows_async_parameter(token):
        return token in (')', ',', ':', '=') or getattr(token, 'is_optional', False)

    def _begin_grouped_async_expression(self):
        # An expression such as `(async () => f())` uses the outer group.
        self._abandon_optimistic_parameter_group()
        self.next(self._state_global, 'async')

    def _expression_operand(self, token):
        if token not in ('.', '?.', '(', '{'):
            return False
        bindings = self._parameter_bindings
        name = self.last_token
        if (self._decorated_parameters or not bindings.at_root
                or bindings.in_expression or bindings._in_parameter_type
                or name != bindings.previous):
            return False
        if token == '{':
            return name in ('&&', '||') and not self._expression_body
        return (name not in ('this', 'new')
                and (name[0].isalpha() or name[0] in ('_', '$')))

    def _read_grouped_object_method(self, token):
        """A method signature proves that this brace holds an object."""
        def complete(_):
            self._parameter_bindings.read_token('}', report=False)

        reader = self._read_binding_candidate(
            '}', complete, as_object=True, track_complexity=False)
        reader.holds_members = True
        reader.last_tokens = reader.last_token = self._grouped_object_member
        reader(token)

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

    @classmethod
    def interpolation_tokens(cls, source, tokens):
        """A callback in an interpolation owns its own decisions. Keep its
        functions out of the source file and use the normal expression states
        to distinguish conditional colons from property colons."""
        typed = source.class_field_annotations
        if typed and 'extends' in tokens:
            tokens = list(_without_conditional_types(tokens))
        if not ('=>' in tokens or 'function' in tokens or '{' in tokens):
            # No function or object can own a colon. Keep nested templates
            # on the iterative path even when they contain many ternaries.
            for token in tokens:
                yield _CONDITIONAL_COLON if token == ':' else token
            return
        context = FileInfoBuilder(source.fileinfo.filename)
        context.class_field_annotations = typed
        context.newline = False
        context.expression_arrows = []
        context.ended_signatures = []
        yield from _outer_tokens(cls(context), tokens)

    def conditional_colon(self, token):
        """Mark a switch label or ternary separator in runtime code."""
        state = active_js_state(self)
        if not state._ternary_depth or state.last_tokens == 'default':
            return token
        case_label = state._ternary_depth == state._case_colon_depth
        owner = state._state
        if owner != state._state_global and not (
                case_label and isinstance(owner, TypeScriptTypeAnnotationStates)
                and not owner.owns_colon):
            return token
        if (state._expression_body and
                state._ternary_depth == state._expression_ternary_depth):
            return _ARROW_ENDING_CASE_LABEL_COLON if case_label else _ARROW_ENDING_COLON
        return _CASE_LABEL_COLON if case_label else _CONDITIONAL_COLON

    def _field(self, token):
        if token in ('(', '['):
            # Optional calls and subscripts retain ordinary bracket handling;
            # arguments may contain arrow functions and nested expressions.
            self.function_name = ''
            self._prev_token = '.'
            self.next(self._state_global, token)
            return
        self.last_tokens += token
        self._state = self._state_global


def _without_conditional_types(tokens):
    """An extends clause inside a substitution can own a type question
    mark, regardless of where the template literal type appears."""
    annotation = previous = None
    for token in tokens:
        if token == 'extends' and previous not in ('.', '?.'):
            annotation = TypeScriptTypeAnnotationStates(None)
        previous = token
        if annotation is not None:
            if not annotation(token):
                continue
            annotation = None
        yield token


def _outer_tokens(state, tokens):
    context = state.context
    for token in tokens:
        if token == ':':
            token = state.conditional_colon(token)
        state(token)
        if context.current_function is context.global_pseudo_function:
            yield token

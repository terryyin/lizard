"""JavaScript functions that end: arrow expression bodies, and signatures that
turn out to be expressions."""

from .javascript_expression import ends_expression, starts_statement
from .typescript_type_annotation import TypeScriptTypeAnnotationStates


class JavaScriptEndedSignaturesMixin:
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

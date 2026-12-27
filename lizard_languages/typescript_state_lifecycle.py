"""State lifecycle and statement-block handling for JavaScript and TypeScript."""

from .code_reader import CodeStateMachine
from .javascript_expression import ends_expression


class TypeScriptStateLifecycleMixin:

    def __init__(self, context):
        super().__init__(context)
        self.last_tokens = ''
        self.function_name = ''
        self.started_function = None
        self._signature = False     # the "(" of _function can't open a group
        self.as_object = False
        self.as_class = False
        self._class_body_pending = 0  # Class headers awaiting their bodies.
        self._declaration_binding = None
        self._getter_setter_prefix = None

        self._ts_declare = False  # Track if 'declare' was seen
        self._static_seen = False  # Track if 'static' was seen
        self._async_seen = False  # Track if 'async' was seen
        self._async_signature = False
        self._async_named_prefix = False
        self._prev_token = ''  # Track previous token to detect method calls
        # Token before the last '<': a generic arrow `x = <T>(...)` follows
        # '=' or 'async'; a generic call `x = f<T>(...)` follows a callee.
        self._generic_prefix = ''
        self._in_prop_value = False  # Track if inside property value (after ':')
        self._in_abstract_context = False  # Track abstract method declarations
        self._condition_kind = None
        self._ternary_depth = 0
        self._expression_body = False  # An open expression-bodied arrow
        self._arrow_line = None  # Line of `=>` for expression-body start
        self._call_group = False  # Argument commas end expression arrows
        self._open_groups = 0  # "(" of a group read as parameters
        self._in_condition = False  # Inside `if (...)` / `for (...)`

    def __call__(self, token, reader=None):
        if self._binding_candidate:
            # Only named-formal readers need events for initializer dispatch.
            self._binding_candidate.read_token(token, report=False)
        return CodeStateMachine.__call__(self, token, reader)

    def next(self, state, token=None):
        self._state = state
        if token is not None:
            return self._replay_token(token)
        return None

    def _replay_token(self, token):
        """Dispatch a token this state's binding candidate has already read."""
        return CodeStateMachine.__call__(self, token)

    def _end_statement(self):
        self.function_name = ''
        self._pop_function_from_stack()
        self._static_seen = False
        self._async_seen = False
        self._in_abstract_context = False
        self._in_prop_value = False
        self._prev_token = ''
        if self.last_token != ',':
            self._declaration_binding = None

    def statemachine_before_return(self):
        if self.started_function:
            if getattr(self._state, 'discard_signature', None):
                self._state.statemachine_before_return()
            else:
                self._pop_function_from_stack()

    def _end_function_body(self):
        self.context.last_closed_function_body = self.context.current_function
        self._pop_function_from_stack()

    def _statement_block_start(self):
        """Whether a '{' here starts a statement: right after a ';' or a `case`
        label or at the start of a function body or block, outside any
        expression."""
        if self.last_token == ':':
            return self._case_body_start
        return (self._prev_token in ('', ';') and not self.started_function
                and not self.as_object and not self._binding_candidate
                and not self._call_group and not self._open_groups
                and not self._in_condition
                and not self._pending_bindings
                and self.last_tokens in ('', ';', '{'))

    def starts_for_binding(self):
        state = self
        while isinstance(state._state, TypeScriptStateLifecycleMixin):
            condition = state._state
            if state._condition_kind == 'for' and condition._in_condition:
                return condition.last_token in (None, 'await')
            state = condition
        return False

    def _expecting_condition_and_statement_block(self, token):
        if token == "await":
            return

        if token != '(':
            self.next(self._state_global, token)
            return

        if self._condition_kind == 'catch':
            function = self.context.current_function
            binding = None

            def catch_callback(summary):
                self.context.add_condition(summary.defaults)
                if binding and binding.shadowed:
                    self._read_scoped_body({function})
                else:
                    self.next(self._expecting_statement_or_block)

            candidate = self._read_binding_candidate(')', catch_callback, track_complexity=False)
            functions = getattr(self.context, 'bare_recursive_functions', None)
            if functions is not None and function in functions:
                binding = candidate.track_recursive_name(function.unqualified_name)
            return

        condition = self.__class__(self.context)
        condition._in_condition = True  # `for ({a = 1} of b)`: no block

        def callback():
            if condition.recursive_local_shadows:
                self._read_scoped_body(condition.recursive_local_shadows)
            else:
                self.next(self._expecting_statement_or_block)

        self.sub_state(condition, callback)

    def _read_scoped_body(self, shadows):
        def read_body(token):
            if token != '{':
                # No token ends this body, so the name stays hidden until the enclosing block ends.
                self.recursive_local_scope().update(shadows)
            self._expecting_statement_or_block(token, shadows)

        self.next(read_body)

    def _starts_local_function_declaration(self):
        if (self.last_token == 'async' and self._prev_token == 'async'
                and not self.context.newline):
            return getattr(self, '_async_declaration_start', False)
        return self._at_function_declaration_start()

    def _at_function_declaration_start(self):
        return (self._prev_token in ('', ';', '{', '}')
                or self._prev_token == ':' and self._case_body_start
                or self.context.newline and ends_expression(self._prev_token))

    def _expecting_statement_or_block(self, token, shadows=None):
        def callback():
            self._prev_token = ''
            self.next(self._state_global)
        if token == "{":
            body = self.__class__(self.context)
            if shadows:
                body.recursive_local_shadows = shadows
            self.sub_state(body, callback)
        else:
            self._prev_token = ''
            self.next(self._state_global, token)
            # pylint: disable-next=comparison-with-callable
            if token == 'function' and self._state == self._function:
                self.next(self._braceless_function_declaration)

    def _braceless_function_declaration(self, token):
        """Record a declaration allowed as an if body in non-strict JS."""
        self._function(token)
        if token == '(' and self.started_function:
            self.context.current_function.is_braceless_declaration = True

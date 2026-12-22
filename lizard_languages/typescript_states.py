"""Shared JavaScript and TypeScript runtime state dispatch."""

from .code_reader import CodeStateMachine
from .javascript_bindings import BindingSummary, JavaScriptBindingsMixin
from .javascript_expression import JSXChildBrace, ends_expression, starts_statement
from .javascript_functions import JavaScriptFunctionsMixin
from .javascript_objects import JavaScriptObjectsMixin
from .typescript_signatures import ArrowParameterOpen, ArrowTypeParameter, ReturnTypeColon
from .typescript_declarations import (
    DECLARATION_WORDS, TypeScriptDeclarationsMixin)
from .typescript_type_annotation import TypeScriptTypeAnnotationStates, can_take_type_arguments

# Ordinary tokens skip declaration and marker dispatch together.
_MARKER_TOKENS = frozenset(('static', 'async', 'new', '?', 'case', ':'))
_SPECIAL_TOKENS = DECLARATION_WORDS | _MARKER_TOKENS
_TAIL_TOKENS = frozenset(('`', ':', ',', '!', '/'))


_BODY_AND_TAIL_TOKENS = _TAIL_TOKENS | {'{'}
# These operators require a value on their right.
_FUNCTION_OPERAND_PREFIXES = frozenset(('=', '||', '&&', '??', '?'))


class _ConditionalColon(str):
    """The colon that starts the alternate of a conditional expression."""


_CONDITIONAL_COLON = _ConditionalColon(':')


class _StatementScope:  # pylint: disable=too-few-public-methods
    """The functions whose names a loop or catch hides in its braceless body."""

    def __init__(self, functions, enclosing):
        self.functions = functions | enclosing.functions if enclosing else functions
        self.enclosing = enclosing
        self.open_ifs = 0

    def at_else(self):
        """The scope of the nearest "if" that can own this "else"."""
        scope = self
        while scope and not scope.open_ifs:
            scope = scope.enclosing
        if scope:
            scope.open_ifs -= 1
        return scope


class TypeScriptStates(JavaScriptBindingsMixin, JavaScriptFunctionsMixin,
                       JavaScriptObjectsMixin, TypeScriptDeclarationsMixin,
                       CodeStateMachine):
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
        self._end_statement_scope()
        if self.last_token != ',':
            self._declaration_binding = None

    def _end_statement_scope(self):
        if self.recursive_statement_scope:
            self._ended_statement_scope = self.recursive_statement_scope
            self.recursive_statement_scope = None

    def statemachine_before_return(self):
        if self.started_function:
            if getattr(self._state, 'discard_signature', None):
                self._state.statemachine_before_return()
            else:
                self._pop_function_from_stack()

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
        if self._ts_declare or token in _SPECIAL_TOKENS:
            if ((self._ts_declare or token in DECLARATION_WORDS)
                    and self._handle_type_declaration(token)):
                return

            if token in _MARKER_TOKENS:
                if isinstance(token, ReturnTypeColon):
                    self._consume_type_annotation(return_annotation=True)
                    return
                if token == 'new' and getattr(token, 'is_member_name', False):
                    # Only the signature confirms a generator after a field
                    # ending in '>', which could also be a comparison.
                    if self._in_prop_value:
                        self._end_statement()
                    self.last_tokens = token
                    self._prev_token = ''
                    return
                if token == 'static':
                    # Hot path: most `static`/`async` tokens are not inside an
                    # open field value; avoid the helper call overhead there.
                    if self._in_prop_value:
                        self._end_field_before_modifier()
                    self._static_seen = True
                    self._prev_token = token
                    return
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
                    self._async_seen = True
                    self._async_function_operand = self._starts_function_operand()
                    self._prev_token = token
                    return
                if token == 'new':
                    if not self.as_class or not self._read_class_new(token):
                        self._prev_token = token
                    return
                if token == '?' and self.as_class:
                    if self._optional_class_member():
                        return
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
            # A "catch" continues the statement of its "try".
            self.recursive_statement_scope = self._ended_statement_scope if token == 'catch' else None
            self._ended_statement_scope = None
            self.next(self._expecting_condition_and_statement_block)
        elif token in ('else', 'do', 'try', 'final'):
            if token == 'else' and self._ended_statement_scope:
                self.recursive_statement_scope = self._ended_statement_scope.at_else()
                self._ended_statement_scope = None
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
                and (not self._expression_body or self.last_token == ',')):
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
            elif token == ',':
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

    def _end_function_body(self):
        self.context.last_closed_function_body = self.context.current_function
        self._pop_function_from_stack()

    def _statement_block_start(self):
        """Whether a '{' here starts a statement: right after a ';' or at
        the start of a function body or block, outside any expression."""
        return (self._prev_token in ('', ';') and not self.started_function
                and not self.as_object and not self._binding_candidate
                and not self._call_group and not self._open_groups
                and not self._in_condition
                and not self._pending_bindings
                and self.last_tokens in ('', ';', '{'))

    def starts_for_binding(self):
        state = self
        while isinstance(state._state, TypeScriptStates):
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
                self.recursive_statement_scope = _StatementScope(shadows, self.recursive_statement_scope)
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

    _case_body_start = False
    recursive_statement_scope = None
    _ended_statement_scope = None

    def _expecting_statement_or_block(self, token, shadows=None):
        scope = self.recursive_statement_scope

        def callback():
            self._prev_token = ''
            self._end_statement_scope()
            self.next(self._state_global)
        if token == "{":
            body = self.__class__(self.context)
            if shadows:
                body.recursive_local_shadows = shadows
            self.sub_state(body, callback)
        else:
            self._prev_token = ''
            self.next(self._state_global, token)
            if scope and token != ';':
                # A line break before the body does not end its statement.
                self.recursive_statement_scope = scope
                self._ended_statement_scope = None
                scope.open_ifs += token == 'if'
            # pylint: disable-next=comparison-with-callable
            if token == 'function' and self._state == self._function:
                self.next(self._braceless_function_declaration)

    def _braceless_function_declaration(self, token):
        """Record a declaration allowed as an if body in non-strict JS."""
        self._function(token)
        if token == '(' and self.started_function:
            self.context.current_function.is_braceless_declaration = True

    _async_function_operand = False
    _case_colon_depth = 0
    _function_operand = False
    function_operand_body = False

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

"""JavaScript binding patterns and ownership of initializer complexity."""

from collections import namedtuple
from functools import partial
from weakref import WeakSet

from lizard_core.function_info import FunctionInfo


BindingEvent = namedtuple('BindingEvent', [
    'ended', 'in_expression', 'initializer_started',
    'initializer_ended', 'root_separator',
])
BindingSummary = namedtuple('BindingSummary', [
    'defaults', 'expression_complexity', 'confirmed_defaults', 'full_parameters',
])


class BindingFrame:
    def __init__(self, closing):
        self.closing = closing
        self.initializing = False


class OptionalCallBinding(str):
    """A bare optional callee and the scopes that can bind its name."""

    has_type_arguments = False

    def __new__(cls, token, function, scopes):
        reference = super().__new__(cls, token)
        reference.function = function
        reference.scopes = scopes
        return reference

    def calls(self, function):
        """All of the bindings in these scopes are now known."""
        return not any(function in scope for scope in self.scopes)


def recursive_var_scope(context):
    """Share hoisted var shadows across blocks without retaining discarded functions."""
    shadows = getattr(context, 'recursive_var_shadows', None)
    if shadows is None:
        shadows = context.recursive_var_shadows = WeakSet()
    return shadows


class UsingDeclaration(str):
    """A contextual `using` keyword that introduces a resource binding."""


class JavaScriptBindings:
    """Recognize defaults in binding patterns, excluding initializer expressions."""

    _possible_shadow = False
    owner = None    # the function whose name a local pattern can hide
    shadowed = False
    BRACKETS = {'(': ')', '[': ']', '{': '}', '${': '}'}

    def __init__(self, closing, function=None, parameters=None, recursive_name=''):
        self._frames = [BindingFrame(closing)]
        self._expression_brackets = []
        self.previous = ''
        self.defaults = 0
        if function:
            self._parameters = function.full_parameters
            self._add_parameter = function.add_parameter
        else:
            self._parameters = parameters
            self._add_parameter = (
                partial(FunctionInfo._append_parameter, parameters)
                if parameters is not None else None)
        self._in_parameter_type = False
        self._generic_depth = 0
        self.recursive_name = recursive_name

    @property
    def in_type_literal(self):
        """Check braces in a parameter annotation before its default value."""
        return (self._in_parameter_type and not self._frames[0].initializing
                and (any(frame.closing == '}' for frame in self._frames[1:])
                     or '}' in self._expression_brackets))

    @property
    def in_expression(self):
        return bool(self._frames) and (
            self._frames[-1].initializing or bool(self._expression_brackets))

    @property
    def at_start(self):
        return not self.previous

    @property
    def at_root(self):
        return len(self._frames) == 1 and not self._expression_brackets

    @property
    def in_object_pattern(self):
        return (self._frames[-1].closing == '}' and not self._in_parameter_type
                and not self.in_expression)

    def read_token(self, token, report=True):
        if not self._frames:
            return (BindingEvent(True, False, False, False, False)
                    if report else None)
        frame = self._frames[-1]
        expression_brackets = self._expression_brackets
        initializing = frame.initializing
        if expression_brackets or (initializing and token not in (',', frame.closing)):
            # An expression cannot introduce a binding in the surrounding pattern.
            if token in self.BRACKETS:
                expression_brackets.append(self.BRACKETS[token])
            elif expression_brackets and token == expression_brackets[-1]:
                expression_brackets.pop()
            self.previous = token
            return BindingEvent(False, True, False, False, False) if report else None
        if self.recursive_name:
            if self._possible_shadow:
                if token != ':':
                    self.shadowed = True
                self._possible_shadow = False
            elif not self._add_parameter and not initializing and token == self.recursive_name:
                self._bind_name()
        if token == 'this' and self.at_start:
            # A TypeScript receiver declaration is not a formal argument.
            self._in_parameter_type = True
        if (self._add_parameter and token in ('{', '[') and self.at_root
                and not initializing and not self._in_parameter_type):
            # Keep the formal pattern even if it contributes no binding name.
            self._add_parameter('{}' if token == '{' else '[]')
        root_separator = token == ',' and len(self._frames) == 1
        defaults = self.defaults
        if token == frame.closing:
            self._frames.pop()
        elif token == ',':
            frame.initializing = False
        elif token in ('(', '${') or (
                token == '[' and frame.closing == '}'
                and self.previous in ('', '{', ',')):
            # Computed keys, parentheses and template substitutions are expressions.
            expression_brackets.append(self.BRACKETS[token])
        elif token in ('[', '{'):
            self._frames.append(BindingFrame(']' if token == '[' else '}'))
        elif token == '=':
            self.defaults += 1
            frame.initializing = True
        ended = not self._frames
        if not ended:
            self.previous = token
            if self._add_parameter:
                self._read_parameter(token, initializing, root_separator)
        if report:
            # Only a separator or closer can reach here inside a default.
            return BindingEvent(ended, initializing, self.defaults != defaults,
                                initializing, root_separator)
        return None

    def _read_parameter(self, token, in_expression, root_separator):
        """Named and provisional signatures use the same FunctionInfo path."""
        if (in_expression and not root_separator) or token == '(':
            return
        if token == ',':
            if root_separator and not self._generic_depth:
                self._in_parameter_type = False
                if self._parameters:
                    self._add_parameter(',')
        elif token == ':' and self.at_root:
            self._in_parameter_type = True
        elif token == '<':
            self._generic_depth += 1
        elif token == '>':
            if self._generic_depth:
                self._generic_depth -= 1
        elif token not in ('*', '+', '-', '/', '%', '=', '.') and not (
                self._generic_depth or self._in_parameter_type):
            name = token.replace('?', '')
            if name.isidentifier() or (
                    '$' in name and name.replace('$', '_').isidentifier()):
                self._add_parameter(name)
                if name == self.recursive_name:
                    self._bind_name()

    def _bind_name(self):
        if self._frames[-1].closing == '}':
            # A colon makes this token a property key.
            self._possible_shadow = True
        else:
            self.shadowed = True


class JavaScriptBindingsMixin:
    """Keep provisional bindings with the function that owns their CCN."""

    recursive_local_shadows = None
    _recursive_declaration_kind = None
    _recursive_declaration_owner = None

    def __init__(self, context):
        super().__init__(context)
        self._binding_candidate = None
        self._pending_bindings = None
        self._initializer_reader = None
        self._confirmed_binding_defaults = 0

    def recursive_local_scope(self):
        shadows = self.recursive_local_shadows
        if shadows is None:
            shadows = self.recursive_local_shadows = set()
        return shadows

    def optional_call_binding(self, token):
        """Mark `?.` after the bare name of a function that can call itself."""
        functions = self.context.bare_recursive_functions
        function = self.context.current_function
        if getattr(function, 'optimistic', False) and function not in functions:
            function = self.context.stacked_functions[-1]
        if self.last_token != function.unqualified_name or function not in functions:
            return token
        scopes = [recursive_var_scope(self.context)]
        state = self
        while isinstance(state, JavaScriptBindingsMixin):
            scopes.append(state.recursive_local_scope())
            state = state._state
        return OptionalCallBinding(token, function, scopes)

    def _read_declarator(self, token):
        """Read only the first token of each declarator in a tracked function."""
        self._state = self._state_global
        self._state_global(token)
        # An arrow in an earlier initializer can still be the current function.
        self._record_recursive_local(
            token, self._recursive_declaration_kind, self._recursive_declaration_owner)

    def _record_recursive_local(self, token, kind, function):
        if token not in ('{', '[') and token not in function.name:
            return
        if function not in self.context.bare_recursive_functions:
            return
        name = function.unqualified_name
        if token == name:
            self._shadow_recursive_function(function, kind)
        elif token in ('{', '[') and isinstance(self._state, self.__class__):
            self._state.track_recursive_name(name, function)

    def track_recursive_name(self, name, owner=None):
        """Use the existing binding candidate for a local pattern or catch."""
        binding = self._binding_candidate
        if binding:
            binding.recursive_name = name
            binding.owner = owner
        return binding

    def _shadow_recursive_function(self, function, kind):
        shadows = (recursive_var_scope(self.context) if kind == 'var'
                   else self.recursive_local_scope())
        shadows.add(function)

    def _resolve_pending_bindings(self, token):
        pending = self._pending_bindings
        self._pending_bindings = None
        if not pending:
            return
        if token in ('=', 'of', 'in'):
            if self._binding_candidate:
                self._confirmed_binding_defaults += pending.defaults
            else:
                self.context.add_condition(pending.defaults)
        elif token in ('=>', ':'):
            self._pending_bindings = pending
        else:
            self.context.add_condition(pending.confirmed_defaults)

    def _read_binding_candidate(self, closing, callback=None,
                                as_object=False, track_complexity=True):
        candidate = self.__class__(self.context)
        candidate.as_object = as_object
        parameters = [] if closing == ')' else None
        binding = candidate._binding_candidate = JavaScriptBindings(closing, parameters=parameters)
        function = self.context.current_function
        complexity = function.cyclomatic_complexity

        def complete():
            if binding.shadowed and closing != ')':
                self._shadow_recursive_function(binding.owner, self._recursive_declaration_kind)
            summary = BindingSummary(
                binding.defaults,
                function.cyclomatic_complexity - complexity if track_complexity else 0,
                candidate._confirmed_binding_defaults if track_complexity else 0,
                parameters if parameters is not None else [])
            if callback:
                callback(summary)
            else:
                self._pending_bindings = summary

        self.sub_state(candidate, complete)
        return candidate

    def _push_arrow_function(self):
        pending = self._pending_bindings
        self._pending_bindings = None
        if self.started_function:
            return
        if pending:
            self.context.add_condition(-pending.expression_complexity)
        self._push_function_to_stack()
        if pending:
            self.context.current_function.full_parameters = pending.full_parameters
            self.context.add_condition(pending.defaults + pending.expression_complexity)

    def _read_parameter_binding(self, token):
        event = self._parameter_bindings.read_token(token)
        if event.initializer_started:
            self.context.add_condition()
            self._initializer_reader = self.__class__(self.context)
        elif event.in_expression:
            if event.initializer_ended:
                self._initializer_reader.statemachine_before_return()
                self._initializer_reader = None
            elif self._initializer_reader:
                self._initializer_reader(token)
        return event

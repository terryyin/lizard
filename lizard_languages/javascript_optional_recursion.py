"""Optional calls to the enclosing function, and the local bindings that hide its name."""

from weakref import WeakSet


class OptionalCallBinding(str):
    """A bare optional callee and the scopes that can bind its name."""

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


class JavaScriptOptionalRecursionMixin:
    """Know which scopes hide the name of a function that can call itself."""

    recursive_local_shadows = None
    _recursive_declaration_kind = None
    _recursive_declaration_owner = None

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
        while isinstance(state, JavaScriptOptionalRecursionMixin):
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

"""TypeScript declarations and type syntax excluded from runtime functions."""

from .typescript_type_annotation import TypeScriptTypeAnnotationStates
from .javascript_expression import OPERAND_WORDS, ends_expression
from .js_style_regex_context import _EXPRESSION_KEYWORDS


# Words that start what _handle_type_declaration handles; after `declare`
# it also handles the next token.
DECLARATION_WORDS = frozenset((
    'declare', 'type', 'interface', 'abstract', 'class', 'const', 'let', 'var',
    'as', 'satisfies', 'namespace'))
# Type-only contextual words can be identifiers in runtime operand position.
_EXPRESSION_PREFIXES = (
    _EXPRESSION_KEYWORDS | OPERAND_WORDS | {'default'}
) - {'as', 'satisfies', 'keyof'}
_AMBIENT_BLOCKS = frozenset(('class', 'namespace', 'module', 'global'))


class TypeScriptDeclarationsMixin:
    _annotating_class_field = False

    def _handle_type_declaration(self, token):
        if (self._ts_declare and not self.as_class
                and self.context.class_field_annotations and not self.context.newline):
            if token == 'abstract':
                return True
            if token in _AMBIENT_BLOCKS:
                self._skip_ambient_block(shorthand_module=token == 'module')
                return True
        if token == 'class' and self.context.fileinfo.filename.lower().endswith('.d.ts'):
            self._skip_ambient_block()
            return True
        if token in ('const', 'let', 'var'):
            self._ts_declare = False
            self._declaration_binding = True
            self.last_tokens = self._prev_token = token
            return True
        elif token == 'class' and (not self.as_object or self._in_prop_value):
            self._class_body_pending += 1
        elif (token in ('as', 'satisfies')
              and (not self.as_object or self._in_prop_value)
              and self._assertion_operand()):
            self._consume_type_annotation(runtime_assertion=True)
            return True
        if token == 'declare':
            self._ts_declare = True
            return True
        if token == 'class' and self.as_namespace and not (self._in_prop_value or self._ts_declare):
            self._class_body_pending += 1
        if token == 'namespace':
            if not self._ts_declare:
                self._maybe_read_namespace()
            self._ts_declare = False
            return False
        if token == 'function' and getattr(self, '_ts_declare', False):
            # Skip declared function
            self._ts_declare = False
            self.context.abandon_declaration(begun=False)

            def skip_declared_function(t):
                if t == ';' or self.context.newline:
                    self.next(self._state_global)
                    return True
                return False
            self.next(skip_declared_function)
            return True
        self._ts_declare = False

        # Skip type alias declarations: type Name = { ... }
        # These contain arrow signatures that are not runtime functions.
        if token == 'type' and not self.as_object:
            self._pending_type_alias = self._expression_body
            phase = [0]        # 0=expect name, 1=expect =, 2=after =
            brace_count = [0]
            generic_depth = [0]
            name = ['']

            def handle_type_alias(t):
                if phase[0] == 0:
                    self._pending_type_alias = False
                    if t and t[0].isalpha():
                        name[0] = t
                        phase[0] = 1
                    else:
                        self.last_tokens = 'type'
                        runtime = t == '=>' or (
                            t in ('(', '`') and 'type' in self.context.current_function.parameters)
                        if runtime:
                            self._prev_token = 'type'
                        self.next(self._state_global)
                        self._state_global(t)
                        return not runtime
                elif phase[0] == 1:
                    if t == '<':
                        generic_depth[0] = 1
                        phase[0] = 3
                    elif t == '=':
                        phase[0] = 2
                    elif t == ';':
                        self.next(self._state_global)
                        return True
                    else:
                        # `type` was a value, e.g. `f(type as string)`:
                        # an alias name is followed only by '<' or '='.
                        self.last_tokens = 'type'
                        self.next(self._state_global)
                        self._state_global(name[0])
                        self._state_global(t)
                        return True
                elif phase[0] == 2:
                    if t == '{':
                        brace_count[0] = 1
                        phase[0] = 4
                    elif t == ';' or self.context.newline:
                        self.next(self._state_global)
                        if t != ';':
                            self._state_global(t)
                        return True
                elif phase[0] == 3:
                    if t == '<':
                        generic_depth[0] += 1
                    elif t == '>':
                        generic_depth[0] -= 1
                        if generic_depth[0] == 0:
                            phase[0] = 1
                elif phase[0] == 4:
                    # A template literal type's '${' closes with '}' too.
                    if t in ('{', '${'):
                        brace_count[0] += 1
                    elif t == '}':
                        brace_count[0] -= 1
                        if brace_count[0] == 0:
                            self.context.abandon_declaration(begun=False)
                            self.next(self._state_global)
                            return True
                return False

            self.next(handle_type_alias)
            return True

        # Skip interface declarations — method signatures are not runtime functions
        if token == 'interface':
            brace_count = 0
            interface_started = False

            def skip_interface(t):
                nonlocal brace_count, interface_started
                # A template literal type's '${' closes with '}' too.
                if t in ('{', '${'):
                    interface_started = interface_started or t == '{'
                    brace_count += 1
                elif t == '}' and brace_count:
                    brace_count -= 1
                    if brace_count == 0 and interface_started:
                        self.context.abandon_declaration(begun=False)
                        self.next(self._state_global)
                        return True
                return False

            self.next(skip_interface)
            return True

        # Track abstract modifier inside class bodies
        if token == 'abstract' and self.as_object:
            self._in_abstract_context = True
            self.context.abandon_declaration(begun=False)
            return True
        if token == 'class' and self._class_body_pending:
            self._remember_class_role()
        return False

    def _skip_ambient_block(self, shorthand_module=False):
        self._ts_declare = False
        brackets = TypeScriptTypeAnnotationStates.BRACKETS
        closers = []

        def consume(token):
            if token == '<' and closers and closers[-1] != '>':
                # A heritage expression inside parentheses can compare values.
                return
            if token in brackets:
                closers.append(brackets[token])
            elif closers:
                if token == closers[-1]:
                    closers.pop()
                    if not closers and token == '}':
                        self.next(self._state_global)
            elif (token in (';', '}') or shorthand_module and self.context.newline
                  and self.last_token[:1] in ('"', "'")):
                self.next(self._state_global, token)

        self.next(consume)

    def _assertion_operand(self):
        """Assertions follow consumed operands, not expression/statement starts."""
        if (self.context.newline or not self._prev_token
                or self._declaration_binding is True or self._class_body_pending):
            return False
        token = self.last_token or ''
        if token == '!':
            return getattr(self, '_postfix_operand', False)
        return ((self._prev_token == '.' or token not in _EXPRESSION_PREFIXES)
                and (ends_expression(token) or token.isidentifier()))

    def _consume_generic_type_params(self, resume=None):
        """Consume <...> generic type parameters (e.g., method<T>(...))
        so the method name in last_tokens is preserved; then continue in
        resume (the global state by default)."""
        depth = 1
        braces = 0

        def consume(token):
            nonlocal depth, braces
            if token in ('{', '${'):
                braces += 1
            elif token == '}' and braces:
                braces -= 1
            elif token in ('}', ';') and not braces:
                # A comparison, not type parameters: `{i < n}`. Object
                # types inside them (`Promise<{ a: T; }>`) keep their own.
                self.next(resume or self._state_global, token)
                return
            if token == '<':
                depth += 1
            elif token == '>':
                depth -= 1
                if depth == 0:
                    self.next(resume or self._state_global)
        self.next(consume)

    def _consume_type_annotation(self, chained_assertions=False, runtime_assertion=False,
                                 property_arrow_return=False, return_annotation=False):
        typeStates = TypeScriptTypeAnnotationStates(
            self.context, chained_assertions=chained_assertions,
            runtime_assertion=runtime_assertion,
            property_arrow_return=property_arrow_return, return_annotation=return_annotation)

        if (return_annotation and self.started_function and not self._arrow_only_signature
                and not self._expression_body and self.context.class_field_annotations):
            typeStates.discard_signature = self._discard_typed_signature
            typeStates.class_member = self.as_class

        def callback():
            class_field = self._annotating_class_field
            self._annotating_class_field = False
            token = typeStates.saved_token
            if (token == 'new' and self.context.newline
                    and (class_field or self.as_class and self._in_prop_value)):
                self._read_class_new(token, after_field_type=True)
            elif token:
                self._replay_token(token)

        # The keyword counter sees the next method before the field type ends.
        if self._annotating_class_field or (self.as_class and self._in_prop_value and not return_annotation):
            typeStates.class_member = True
        typeStates.abstract_member = self._in_abstract_context
        self.sub_state(typeStates, callback)

    def _discard_typed_signature(self, annotation):
        # A declaration contributes lines and tokens, but no runtime decisions.
        function = self.context.current_function
        function.abandoned = True
        self.context.abandon_declaration()
        if annotation.forgiven and not function.defined_in_function:
            self.context.forgive = False
        self.fold_into_enclosing_function()
        # The enclosing function already counted the opening parenthesis.
        self.context.current_function.nloc -= 1
        self.context.current_function.token_count -= 1
        self.started_function = None
        self._in_prop_value = False

    def _maybe_read_namespace(self):
        if (not self.context.class_field_annotations
                or self.context.fileinfo.filename.lower().endswith('.d.ts')):
            return
        if (self.as_object or self._binding_candidate) and not self.as_namespace:
            return
        if self._call_group or self._in_condition or self._open_groups:
            return
        previous = self.last_token
        if previous in (None, ';', '}', 'export') or (
                self.context.newline and ends_expression(previous)):
            self.next(self._read_namespace_name)

    def _read_namespace_name(self, token):
        first = token[0]
        if (token in ('in', 'instanceof')
                or self.context.newline and self.last_token != '.'
                or first.isascii() and not (first.isalpha() or first in '_$\\')):
            self.next(self._state_global, token)
        else:
            self.next(lambda follower: self._read_namespace_body(token, follower))

    def _read_namespace_body(self, name, token):
        if token == '{':
            self.read_object().as_namespace = True
            self.last_tokens = self._prev_token = token
        elif token == '.':
            self.next(self._read_namespace_name)
        else:
            self.next(self._state_global, name)
            self._replay_token(token)

    def _read_runtime_colon(self):
        binding = self._binding_candidate
        if (self._declaration_binding is True or binding
                and binding._parameters is not None
                and binding.at_root and not binding.in_expression):
            self._typed_parameters = True
            self._consume_type_annotation()
        else:
            # An unclaimed runtime colon introduces a labeled statement.
            self.next(self._expecting_statement_or_block)
        self._prev_token = ':'

"""Read type alias declarations without counting their type-only syntax."""

from .javascript_expression import is_identifier, starts_statement
from .typescript_type_annotation import TypeScriptTypeAnnotationStates
from .typescript_type_arguments import packed_type_arguments


class TypeAliasName(str):
    """A name fragment recognized before the reader removes whitespace."""


class TypeScriptTypeAliasStates(TypeScriptTypeAnnotationStates):
    """An alias consumes function types and stops before runtime calls."""

    def __init__(self, context):
        super().__init__(context)
        self._after_type_parameters = False
        self._import_type = False
        self._assertion_predicate = False

    def _state_global(self, token):
        if token == '}' and self._brackets == ['}'] and self.context is not None:
            self.context.abandon_declaration(begun=False)
        if not self._brackets and not token.isspace():
            if not (self._expect_type or self._qualified_type) and self._starts_runtime_expression(token):
                self.saved_token = token
                self.statemachine_return()
                return
            self._after_type_parameters = self._expect_type and token[0] == '<'
            self._import_type = token == 'import' and not self._qualified_type
            if token == 'asserts' and self._expect_type and self.last_token == '=>':
                self._assertion_predicate = True
                return
            if token in ('as', 'is') and (self._expect_type or self._qualified_type):
                self._expect_type = self._qualified_type = self._closed_type = False
                self._line_break = False
                return
            if token == 'is':
                self._assertion_predicate = False
            if (token == 'new' and not self._qualified_type
                    and (self._expect_type or self.last_token == 'abstract')):
                # A constructor type has its own parameters and return arrow.
                self._expect_type = True
                return
            if self._qualified_type:
                self._expect_type = True
        super()._state_global(token)

    def _starts_runtime_expression(self, token):
        if token == '(':
            return not (self._after_type_parameters or self._import_type)
        # A line break ends a type before postfix brackets or type arguments.
        newline = self._line_break or self.context is not None and self.context.newline
        return newline and (
            token[0] in '[<`\\'
            or token == 'as' or token == 'is' and not self._assertion_predicate
            or token not in ('in', 'instanceof') and not starts_statement(token) and is_identifier(token))


class TypeAliasContext(TypeScriptTypeAliasStates):
    """Recognize alias names and bodies before whitespace is removed."""

    def __init__(self):
        super().__init__(None)
        self.in_body = False
        self.next(self._name)

    def read(self, token):
        if token.startswith(('//', '/*')):
            token = '\n' if '\n' in token else ' '
        return self(token)

    def _name(self, token):
        if token.isspace():
            if '\n' in token:
                self.statemachine_return()
        elif self.last_token is None:
            # Without a separator, the next token still belongs to the identifier.
            self.statemachine_return()
        elif token == '\\' or is_identifier(token):
            self.next(self._name_parts)
        else:
            self.statemachine_return()

    @property
    def in_name(self):
        return self._state == self._name_parts

    def _name_parts(self, token):
        # The lexer can split Unicode names and escapes such as F\u{61}ctory.
        # Only the name boundary matters here. The '=' confirms the alias.
        if token[0].isdigit() or token in ('\\', '{', '}') or is_identifier(token):
            return
        self.next(self._after_name)
        self._after_name(token)

    def _after_name(self, token):
        if token == '=':
            self.in_body = True
            self.next(self._state_global)
        elif token == '<':
            self.br_count = 1
            self.next(self._type_parameters)
        elif not token.isspace() and not (
                token[0] == '<' and packed_type_arguments(token)):
            self.statemachine_return()

    def _type_parameters(self, token):
        if token == '<':
            self.br_count += 1
        elif token == '>':
            self.br_count -= 1
            if not self.br_count:
                self.next(self._after_name)


class TypeAliasDeclarationsMixin:  # pylint: disable=too-few-public-methods
    """Skip `type Name = ...` in the runtime states, or replay a `type` value."""

    def _read_type_alias(self):
        self._pending_type_alias = self._expression_body
        name = []

        def handle_type_alias(t):
            self._pending_type_alias = False
            if isinstance(t, TypeAliasName):
                name.append(t)
            elif not name:
                self.last_tokens = 'type'
                runtime = t == '=>' or (
                    t in ('(', '`') and 'type' in self.context.current_function.parameters)
                if runtime:
                    self._prev_token = 'type'
                self.next(self._state_global)
                self._state_global(t)
                return not runtime
            elif t == '<':
                self._consume_generic_type_params(handle_type_alias)
            elif t.startswith('<') and t.endswith('>'):
                return False  # One packed type parameter list in TSX.
            elif t == '=':
                self.next(self._state_global)
                self._consume_type_alias_body()
            elif t == ';':
                self.next(self._state_global)
                return True
            else:
                # `type` was a value, e.g. `f(type as string)`.
                self.last_tokens = 'type'
                self.next(self._state_global)
                for part in name:
                    self._replay_token(part)
                self._state_global(t)
                return True
            return False

        self.next(handle_type_alias)

    def _consume_type_alias_body(self):
        annotation = TypeScriptTypeAliasStates(self.context)

        def resume():
            if annotation.saved_token:
                self._replay_token(annotation.saved_token)

        self.sub_state(annotation, resume)

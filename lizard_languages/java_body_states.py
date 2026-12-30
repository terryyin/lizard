'''
Java method-body and class-body nesting state machines.
'''

from lizard_languages.code_reader import CodeStateMachine, MemberName
from .java import JavaStates, JavaToken, _JAVA_BRACE_COUNT


class JavaFunctionBodyStates(JavaStates):
    def __init__(self, context, exit_with_brace_depth=True):
        super(JavaFunctionBodyStates, self).__init__(context)
        self.in_method_body = True
        self.ignore_tokens = False  # Additional flag to ignore tokens that could confuse the parser
        self._exit_with_brace_depth = exit_with_brace_depth
        # Only { } (not ( )): shared br_count + ()/{} in decorators can hit 0 inside static blocks
        # while still inside the outer { }.
        self._java_block_brace = 0

    @CodeStateMachine.read_inside_brackets_then("{}", "_state_dummy")
    @CodeStateMachine.read_inside_brackets_then("()", "_state_dummy")
    def _state_global(self, token):
        if self._consume_java_expression_tokens(token):
            return
        use_after_annotation = self._java_after_unqualified_annotation
        if token != "record":
            self._java_after_unqualified_annotation = False
        if self._try_start_a_class(token, use_after_annotation):
            return
        if self.ignore_tokens:
            self.ignore_tokens = False
            return
        if token == "new" and not isinstance(token, MemberName):
            self._start_new(token)
        else:
            if self._exit_with_brace_depth:
                d = _JAVA_BRACE_COUNT.get(token)
                if d is not None:
                    self._java_block_brace += d
                    if self._java_block_brace == 0:
                        self.statemachine_return()
            elif self.br_count == 0:
                self.statemachine_return()

    def _state_dummy(self, _):
        pass


class JavaInitializerStates(JavaStates):
    """Read a field initializer up to `;` or enum constant arguments up to `)`.

    The names in them start no methods.
    """

    def __init__(self, context):
        super().__init__(context)
        self.last_token = '='
        self._open_brackets = 0

    def _state_global(self, token):
        if self._consume_java_expression_tokens(token):
            return
        after_annotation = self._java_after_unqualified_annotation
        self._java_after_unqualified_annotation = False
        if token == '@':
            self._state = self._state_decorator
            return
        # A block or a `case 1:` can start with a local record.
        if self._try_start_a_class(token, after_annotation or self.last_token in ('{', ':')):
            return
        if token == 'new' and not isinstance(token, MemberName):
            self._start_new(token)
        elif token in ('(', '[', '{', '~('):  # The reader joins `~` and the next token.
            self._open_brackets += 1
        elif token in (')', ']', '}'):
            self._open_brackets -= 1
            if self._open_brackets < 0:
                self.statemachine_return()
        elif token == ';' and self._open_brackets == 0:
            self.statemachine_return()

    def _state_class_declaration(self, token):
        # A statement can also start with a variable, e.g. `record.close();`.
        if self.is_record and self.last_token == 'record' and not isinstance(self.last_token, MemberName) and (
                token == 'instanceof' or (token.isascii() and not token[0].isalnum() and token[0] not in '_$\\')):
            self.next(self._state_global, token)
        else:
            super()._state_class_declaration(token)


class JavaClassBodyStates(JavaStates):
    def __init__(self, class_name, is_record, context, is_enum=False):
        super(JavaClassBodyStates, self).__init__(context)
        self.class_name = self._own_class_name = class_name
        self.is_record = self._own_is_record = is_record
        self._enclosing_function = context.last_function
        self._pending_member = False
        self._pending_counts = (0, 0, 0)
        self._after_static_keyword = False
        # { } that reach this state machine, plus 1 for static/instance blocks whose
        # bodies are a sub_state (} not seen at this level, balanced in callback).
        self._class_body_brace = 0
        # An enum body starts with its constants, up to the first ';'.
        self._in_enum_constants = is_enum

    def _end_of_nested_type(self):
        # A nested class, enum or record has ended; later members belong to this class again.
        self.class_name = self._own_class_name
        self.is_record = self._own_is_record

    def try_new_function(self, name):
        if self._in_enum_constants and self._class_body_brace == 1:
            # An enum constant, e.g. GREEN(2) { ... }, is not a method; its
            # arguments and body are read like the enum body.
            return
        super().try_new_function(name)

    def _start_function(self, name):
        super()._start_function(name)
        self._pending_member = self._enclosing_function is not None

    def _state_entering_imp(self, token):
        self._pending_member = False
        self._pending_counts = (0, 0, 0)
        super()._state_entering_imp(token)

    def _state_global(self, token):
        if not self._pending_member:
            self._read_member(token)
            return

        candidate = self.context.current_function
        enclosing = self._enclosing_function
        self.context.current_function = enclosing
        self._pending_member = False
        # The name token and its line were counted before each candidate.
        tokens, lines, conditions = self._pending_counts
        tokens += candidate.token_count - 1
        lines += candidate.nloc - 1
        conditions += candidate.cyclomatic_complexity - 1
        self._pending_counts = (tokens, lines, conditions)

        self._read_member(token)
        if not self._pending_member:
            enclosing.token_count += tokens
            enclosing.nloc += lines
            enclosing.cyclomatic_complexity += conditions
            enclosing.end_line = candidate.end_line
            self._pending_counts = (0, 0, 0)

    def _read_member(self, token):
        if self._after_static_keyword:
            self._after_static_keyword = False
            if token == '{':
                self._class_body_brace += 1

                def _after_static_block():
                    self._class_body_brace -= 1
                self.sub_state(JavaFunctionBodyStates(self.context, True), _after_static_block, token)
                return
            JavaStates._state_global(self, 'static')
            JavaStates._state_global(self, token)
            if token == '}' and self._class_body_brace == 0:
                self.statemachine_return()
            return

        if token == ';' and self._class_body_brace == 1:
            self._in_enum_constants = False

        if token == 'static':
            self._after_static_keyword = True
            return

        # Instance initializer block: { ... } after '{', '}', or ';' at class body level
        if token == '{' and self.last_token in ('{', '}', ';'):
            self._class_body_brace += 1

            def _after_init_block():
                self._class_body_brace -= 1
            self.sub_state(JavaFunctionBodyStates(self.context, True), _after_init_block, token)
            return

        if (token == '=' and isinstance(token, JavaToken)) or (
                token == '(' and self._class_body_brace == 1 and isinstance(self._in_enum_constants, JavaToken)):
            self.sub_state(JavaInitializerStates(self.context))
            return
        if token == 'new' and not isinstance(token, MemberName):
            self._start_new(token)
            return

        super()._state_global(token)
        d = _JAVA_BRACE_COUNT.get(token)
        if d is not None:
            self._class_body_brace += d
        if token == '}' and self._class_body_brace == 0:
            self.statemachine_return()

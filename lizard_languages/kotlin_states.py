"""Body and global dispatch for a Kotlin function.

FunctionSignature, a GoLikeStates reader, reads the formal parameter
list, the receiver and an open type. Expression-body continuation lives
in KotlinExpressionBody.
"""

from .code_reader import CodeStateMachine
from .kotlin_function_signature import FunctionSignature


class KotlinStates(FunctionSignature):  # pylint: disable=R0902,R0903

    FUNC_KEYWORD = 'fun'
    TYPE_KEYWORD = None
    _BEFORE_ACCESSOR_IDENTIFIER = {'.', '::', '@', ':', '=', 'typealias', '(', '[', '?:'}
    _LOCAL_CLASS_HEADER_ENDERS = {
        'fun', 'class', 'interface', 'val', 'var',
    }
    _TYPE_PUNCTUATION = {'.', '?', '<', '>', ',', '(', ')', '->', '*'}

    def __init__(self, context, in_when_cases=False, accessor_declaration_scope=None,
                 expression_bodies=None):
        super().__init__(context)
        # Each `{` creates a state. Setting the signature fields here saves
        # a second constructor call.
        self._parameters = None
        self._trailing_comma = False
        self._type_depth = 0
        self._type_annotated = False
        self._accessor_name = None
        self._in_when_cases = in_when_cases
        self._accessor_declaration_scope = (
            accessor_declaration_scope or context.global_pseudo_function
        )
        self._expression_bodies = [] if expression_bodies is None else expression_bodies
        self._when_return_state = self._state_global
        self._start_header()

    def statemachine_clone(self):
        return KotlinStates(self.context, expression_bodies=self._expression_bodies)

    def _state_global(self, token):
        if (token in self._ACCESSORS and self.last_token not in self._BEFORE_ACCESSOR_IDENTIFIER
                and self.context.current_function is self._accessor_declaration_scope):
            self._start_header()
            self._accessor_name = token
            self.context.push_new_function(token)
            self._state = self._after_accessor_name
        elif (token in ('class', 'object') and self.last_token != '::'
              and self.context.current_function is not self.context.global_pseudo_function):
            self._state = self._local_class_header
        elif token == '->':
            if self._in_when_cases:
                self.context.add_condition()
            else:
                self._state = self._function_type_result
        elif token in ('val', 'var', ',', 'interface', '['):
            if token != '[':
                self._state = self._expect_declaration_name
            elif self.last_token in ('@', ':'):
                self.next(self._annotation_group, token)
        elif token == 'when':
            self._start_when(self._state_global)
        else:
            if token == self.FUNC_KEYWORD:
                self._start_header()
                self._accessor_name = None
            super(KotlinStates, self)._state_global(token)

    @CodeStateMachine.read_inside_brackets_then("[]", "_state_global")
    def _annotation_group(self, token):
        # Names in `@get:[Trace set("count")]` cannot be accessors.
        pass

    def _local_class_header(self, token):
        if token == '(':
            self.next(self._local_class_parameters, token)
        elif token == '{':
            # A local class can declare accessors while its enclosing function is active.
            self.next(self._state_global)
            self.sub_state(KotlinStates(
                self.context, accessor_declaration_scope=self.context.current_function,
                expression_bodies=self._expression_bodies,
            ))
        elif token in self._LOCAL_CLASS_HEADER_ENDERS or token in ('}', ';'):
            self.next(self._state_global, token)

    @CodeStateMachine.read_inside_brackets_then("()", "_local_class_header")
    def _local_class_parameters(self, token):
        pass

    def _expect_declaration_name(self, token):
        # A name after `val`, `var` or `,` is not a keyword: `val type`,
        # `(name, set)`. Lambda, anonymous function and `when` arguments,
        # parameters (`, val x`), and `when` branch arrows keep their role.
        if token in ('{', 'when', 'val', 'var', 'fun') or (
                token == '->' and self._in_when_cases):
            self.next(self._state_global, token)
        else:
            self._state = self._state_global

    def _function_type_result(self, token):
        # Only a function type with a lambda initializer starts a function:
        # `val f: () -> Unit = { ... }`. The arrow of a lambda parameter list
        # or of a type with no lambda does not.
        if token == '=':
            self._state = self._lambda_initializer
        elif token not in self._TYPE_PUNCTUATION and not token[0].isupper():
            self.next(self._state_global, token)

    def _lambda_initializer(self, token):
        if token == '{':
            self.context.push_new_function("(anonymous)")
            self.next(self._function_impl, token)
        else:
            self.next(self._state_global, token)

    def _after_accessor_name(self, token):
        # A custom accessor needs parentheses before its body. Without them,
        # `get { ... }` calls a function with a trailing lambda.
        if token == '{':
            self._discard_pending_declaration(token)
        elif token == '(' and self._accessor_name == 'get':
            self._track_type(token)
            self._state = self._after_getter_opening
        else:
            self.next(self._expect_function_impl, token)

    def _after_getter_opening(self, token):
        # A getter has no parameters. An argument such as `get("/")` or
        # `get(route)` calls a function.
        if token == ')':
            self.next(self._expect_function_impl, token)
        else:
            self._discard_pending_declaration(token)

    def _expect_function_impl(self, token):
        if token == '=':
            from .kotlin_expression_body import KotlinExpressionBody
            self.next(KotlinExpressionBody(self))
        elif token == '{':
            self.next(self._function_impl, token)
        elif self._ends_declaration(token):
            # `abstract fun f(): Int` or `private set` has no body.
            self._abandon_bodyless_declaration(token)

    def resume_after_expression(self):
        self.next(self._state_global)

    def _discard_pending_declaration(self, token):
        # The first line and token already count in the enclosing scope.
        self.fold_into_enclosing_function()
        self.context.current_function.nloc -= 1
        self.context.current_function.token_count -= 1
        self.next(self._state_global, token)

    def _start_when(self, return_state):
        self._when_return_state = return_state
        self._state = self._when_cases

    def _when_cases(self, token):
        def callback():
            self.context.add_condition(inc=-1)
            self.next(self._when_return_state)
        if token != '{':
            return
        self.sub_state(KotlinStates(
            self.context, in_when_cases=True,
            expression_bodies=self._expression_bodies,
        ), callback)

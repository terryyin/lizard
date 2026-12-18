'''
C++ rvalue-reference and lambda recognition for C-like readers.
'''

from .code_reader import CodeStateMachine
from .clike_lambda_header import _LambdaHeader


class CppRValueRefStates(CodeStateMachine):
    # pylint: disable=R0903

    # Shared headers can use C identifiers such as bool and wchar_t.
    _REFERENCE_TYPE_KEYWORDS = {
        "auto", "char", "short", "int", "long", "signed", "unsigned", "float", "double", "const", "volatile",
    }
    _REFERENCE_END = {">", ")", ",", ";"}
    _IDLE_TOKENS = {"&&", "typedef", "(", "["}
    _REFERENCE_SCAN_TOKENS = {"=", ";", "{", "}", ")", "&&", "[", "(", "!", "not", ".", "->"}
    _LAMBDA_BEFORE = {"=", "(", "return", "co_return", "?", "&&", "||", "!", "+", "{", ",", ":"}
    _LAMBDA_GROUP_TOKENS = set("[](){}<>;=")
    _LAMBDA_IDLE_TOKENS = _LAMBDA_GROUP_TOKENS | _IDLE_TOKENS
    _LAMBDA_SCAN_TOKENS = _LAMBDA_GROUP_TOKENS | _REFERENCE_SCAN_TOKENS
    _LABEL_ADDRESS_PREFIX = {"(", "==", "!=", "not_eq", "!", "not", "sizeof", "__extension__"}
    _LABEL_OPERAND_PREFIX = {"=", "==", "!=", "not_eq", "{", ",", "return", "?", ":", "&&", "||"}
    _PARAMETER_TYPE_KEYWORDS = _REFERENCE_TYPE_KEYWORDS | {"bool", "wchar_t", "char8_t", "char16_t", "char32_t"}
    _NON_LOGICAL_AND = "operator or label"
    _POSSIBLE_CALL = "possible logical call"
    _GROUPED_OPERAND = "grouped operand"
    _GROUPED_SUBSCRIPT = "grouped subscript"
    _TYPE_DECLARATIONS = {"class", "struct", "union", "enum"}
    _STATEMENT_BOUNDARIES = {"{", "}", ";"}

    def __init__(self, context, conditions):
        super().__init__(context)
        self._conditions = conditions
        filename = context.fileinfo.filename.lower() if context is not None else ""
        self._recognize_references = context is not None and not filename.endswith(".c")
        self._cpp_source = filename.endswith((".cpp", ".cc", ".cxx", ".hh", ".hpp"))
        self._qualified_operator = False
        self._unused_type_names = set()
        self._statement_type_name = None
        self._grouped_type = None
        # Track whether a counted && can still be deducted at an initializer.
        self._initializer_deduction = None
        self._before_last = None
        self._label_probe_fallback = None
        self._type_before_paren = False
        self._lambda = None
        self._events = self._IDLE_TOKENS

    def __call__(self, token, reader=None):
        if token == "&&":
            self._grouped_type = self._statement_type_name
        if token == "operator":
            self._qualified_operator = self.last_token == "::"
        if self._cpp_source:
            self._statement_type_name = None
            if self.last_token in self._TYPE_DECLARATIONS and token.isidentifier():
                self._unused_type_names.add(token)
            elif token in self._unused_type_names:
                # A prior use can introduce a name that shadows the class.
                self._unused_type_names.remove(token)
                if self.last_token in self._STATEMENT_BOUNDARIES:
                    self._statement_type_name = token
        events = self._events
        if events is None or token in events:
            self._state(token)
        self._before_last, self.last_token = self.last_token, token

    def _set_state(self, state, events=None):
        self._state = state
        self._events = events

    def _state_global(self, token):
        if token == "&&":
            self._initializer_deduction = None
            self._read_reference(token)
        elif token == "typedef":
            self._set_state(self._typedef)
        elif token == "(" and self._recognize_references:
            self._type_before_paren = self.last_token in self._REFERENCE_TYPE_KEYWORDS
        elif token == "[" and self.last_token in self._LAMBDA_BEFORE and self._recognize_references:
            if self._lambda is None:
                self._lambda = _LambdaHeader()
                self._track_lambda(self._lambda)
            elif self._lambda.in_group:
                self._lambda = _LambdaHeader(self._lambda)

    def _read_reference(self, token):
        self._set_state(self._r_value_ref, self._REFERENCE_SCAN_TOKENS)
        if not self._counts_and(token):
            return
        previous = self.last_token
        if previous == "operator" and (self._cpp_source or self._qualified_operator):
            self.context.add_condition(-1)
            self._end_reference_scan()
            return
        if self._initializer_deduction is None:
            self._initializer_deduction = True
            if self._before_last in ("return", "=", "(") or (previous and previous.isdecimal()):
                self._initializer_deduction = self._POSSIBLE_CALL
        if (self._initializer_deduction is not False and
                (previous in self._LABEL_ADDRESS_PREFIX or (previous == "operator" and self._recognize_references))):
            self._initializer_deduction = self._NON_LOGICAL_AND
        if previous in self._LABEL_OPERAND_PREFIX:
            self._label_probe_fallback = (self._read_reference_end
                                          if self._recognize_references and previous != ","
                                          else self._continue_reference)
            self._set_state(self._read_label_operand)
            return
        # A stand-alone && can be a macro argument. An operator name is also separate.
        if not self._recognize_references or previous in ("operator", ","):
            return
        if previous == "(":
            if self._type_before_paren:
                self._set_state(self._read_unnamed_reference_end)
        elif previous in self._REFERENCE_TYPE_KEYWORDS:
            self.context.add_condition(-1)
            self._initializer_deduction = False
        else:
            self._set_state(self._read_reference_end)

    def _read_label_operand(self, token):
        if token.isidentifier():
            self.context.add_condition(-1)
            self._end_reference_scan()
        else:
            self._label_probe_fallback(token)

    def _read_unnamed_reference_end(self, token):
        if token == ")":
            self.context.add_condition(-1)
        self._continue_reference(token)

    def _read_reference_end(self, token):
        if token == "...":
            return
        # The ellipsis before a closing parenthesis can belong to a logical fold.
        if token in self._REFERENCE_END and (self.last_token != "..." or token in (">", ",")):
            self.context.add_condition(-1)
            self._initializer_deduction = False
        elif self._lambda is not None and self._lambda.in_parameter and token.isidentifier():
            self._lambda.references += 1
        self._continue_reference(token)

    def _continue_reference(self, token):
        self._set_state(self._r_value_ref, self._REFERENCE_SCAN_TOKENS)
        if token in self._REFERENCE_SCAN_TOKENS:
            self._r_value_ref(token)

    def _r_value_ref(self, token):
        if token == "&&":
            self._read_reference(token)
            return
        if token in ("!", "not"):
            if self.last_token == "&&":
                self._end_reference_scan()
            return
        if token in (".", "->"):
            if self._initializer_deduction == self._GROUPED_SUBSCRIPT and self.last_token == "]":
                self._initializer_deduction = self._GROUPED_OPERAND
            return
        if token in ("[", "("):
            if token == "(":
                if self._initializer_deduction == self._POSSIBLE_CALL and self.last_token.isidentifier():
                    # An assignment inside the call cannot initialize the outer reference.
                    self._set_state(self._state_global, self._IDLE_TOKENS)
                elif self.last_token == "&&" and self._initializer_deduction in (True, self._POSSIBLE_CALL):
                    self._initializer_deduction = self._GROUPED_OPERAND
                elif (self._initializer_deduction == self._GROUPED_OPERAND and
                      self._recognize_references and self.last_token not in ("&&", "(")):
                    self._set_state(self._read_grouped_argument)
            elif self._initializer_deduction == self._GROUPED_OPERAND and self._recognize_references:
                self._initializer_deduction = self._GROUPED_SUBSCRIPT
            self._state_global(token)
            return
        if token == "=" and self._initializer_deduction:
            if self._initializer_deduction is not True and self._has_grouped_assignment():
                self._set_state(self._read_grouped_assignment_rhs)
                return
            self.context.add_condition(-1)
        self._set_state(self._state_global, self._IDLE_TOKENS)

    def _read_grouped_argument(self, token):
        if token == "=" and self._grouped_type == self.last_token:
            # T &&(name(T = value)) can declare a function returning T&&.
            self.context.add_condition(-1)
            self._end_reference_scan()
            return
        if self.last_token == "(" and token.isdecimal():
            self._end_reference_scan()
            return
        # A default argument includes a parameter declaration before '='.
        if self.last_token == "(" and token.isidentifier() and token not in self._PARAMETER_TYPE_KEYWORDS:
            return
        if token != "=":
            self._initializer_deduction = True
        self._continue_reference(token)

    def _has_grouped_assignment(self):
        if self._initializer_deduction == self._GROUPED_SUBSCRIPT:
            return self.last_token == "]"
        return self._initializer_deduction == self._GROUPED_OPERAND and self.last_token != "operator"

    def _read_grouped_assignment_rhs(self, token):
        self._set_state(self._state_global, self._IDLE_TOKENS)
        if token == "&&":
            # GNU C and C++ use unary && to take a label's address.
            if self._counts_and(token):
                self.context.add_condition(-1)
        elif token == "(":
            self._set_state(self._read_parenthesized_assignment_rhs)
        else:
            self._state_global(token)

    def _read_parenthesized_assignment_rhs(self, token):
        if token != "(":
            if token.isidentifier():
                self._set_state(self._read_assignment_cast)
            else:
                self._read_grouped_assignment_rhs(token)

    def _read_assignment_cast(self, token):
        if token == ")" and self.last_token == "*":
            # A parenthesized pointer type cannot be a logical left operand.
            self._set_state(self._read_grouped_assignment_rhs)
        elif token not in ("*", "::") and not token.isidentifier():
            self._end_reference_scan()
            self._state_global(token)

    def _end_reference_scan(self):
        self._set_state(self._state_global, self._IDLE_TOKENS)

    def _lambda_head(self, token):
        # A header owns delimiter tracking, while the reference scan runs once per token.
        self._state, self._events = self._lambda.resume
        self._advance_lambda(token)
        header = self._lambda
        if token == "&&" and header is not None and header.in_return_type and self._counts_and(token):
            self._scan_lambda_return_reference(header, token)
        elif self._events is None or token in self._events:
            self._state(token)
        if header is not None and self._lambda is not None:
            self._track_lambda(self._lambda)

    def _scan_lambda_return_reference(self, header, token):
        if header.has_parameter_list:
            header.return_reference_pending = True
            self._initializer_deduction = False
            self._set_state(self._r_value_ref, self._REFERENCE_SCAN_TOKENS)
        else:
            # Keep the normal scan active for a possible message receiver.
            # If it already classified &&, the lambda header need not deduct it.
            self._state(token)
            header.return_reference_pending = self._state == self._read_reference_end

    def _advance_lambda(self, token):
        while self._lambda is not None:
            header = self._lambda
            if header.in_group and not header.in_capture_prefix and token not in self._LAMBDA_GROUP_TOKENS:
                return
            adjustment = header.advance(token, self.last_token)
            if adjustment is None:
                return
            self._lambda = header.parent
            if adjustment:
                self.context.add_condition(-adjustment)

    def _track_lambda(self, header):
        header.resume = self._state, self._events
        events = None
        if header.in_group and not header.in_capture_prefix:
            if self._events is self._IDLE_TOKENS:
                events = self._LAMBDA_IDLE_TOKENS
            elif self._events is self._REFERENCE_SCAN_TOKENS:
                events = self._LAMBDA_SCAN_TOKENS
        self._set_state(self._lambda_head, events)

    @CodeStateMachine.read_until_then(';')
    def _typedef(self, _, tokens):
        if "&&" in self._conditions and "&&" in tokens:
            self.context.add_condition(-sum(self._counts_and(token) for token in tokens if token == "&&"))
        self._set_state(self._state_global, self._IDLE_TOKENS)

    def _counts_and(self, token):
        if "&&" not in self._conditions:
            return False
        # Plain tokens have no extension metadata.
        return token.__class__ is str or not (
            getattr(token, 'is_ignored_condition', False) or getattr(token, 'is_member_name', False))

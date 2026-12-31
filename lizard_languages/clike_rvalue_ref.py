'''
C++ rvalue-reference and lambda recognition for C-like readers.
'''

import re

from .code_reader import CodeStateMachine
from .clike_lambda_header import _LambdaHeader
from lizard_core.combining_marks import reading_marks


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
        # The first use of a declared type name can start a reference declaration.
        self._watched = {"&&"} | self._TYPE_DECLARATIONS if self._cpp_source else ()
        self._unused_type_names = set()
        self._statement_type_name = None
        self._after_type_name = None
        self._grouped_type = None
        # Track whether a counted && can still be deducted at an initializer.
        self._initializer_deduction = None
        self._before_last = None
        self._label_probe_fallback = None
        self._type_before_paren = False
        self._lambda = None
        self._events = self._IDLE_TOKENS
        self._macro_definitions = MacroPrefixDefinitions()
        self._prefix_macros = set()
        self._macro_candidate = False
        self._macro_prefix_depth = 0

    def read_macro_directive(self, directive, definition):
        if self._recognize_references:
            self._prefix_macros = self._macro_definitions.read(directive, definition)

    def __call__(self, token, reader=None):
        events = self._events
        if events is None or token in events:
            self._state(token)
        if token in self._watched:
            self._track_type_name(token)
        if self._prefix_macros:
            self._track_macro_prefix(token)
        self._before_last, self.last_token = self.last_token, token

    def _track_type_name(self, token):
        if token == "&&":
            self._grouped_type = None
            if self.last_token == self._statement_type_name and self._before_last in self._STATEMENT_BOUNDARIES:
                self._grouped_type = self.last_token
        elif token in self._TYPE_DECLARATIONS:
            self._after_type_name = self._state, self._events
            self._set_state(self._read_type_name)
        elif self.last_token not in self._TYPE_DECLARATIONS:
            if token in self._unused_type_names:
                # A prior use can introduce a name that shadows the class.
                self._unused_type_names.remove(token)
                self._statement_type_name = token
            else:
                self._watched.remove(token)
                if self._statement_type_name == token:
                    self._statement_type_name = None

    def _read_type_name(self, token):
        self._set_state(*self._after_type_name)
        if token.isidentifier():
            self._unused_type_names.add(token)
            self._watched.add(token)
        if self._events is None or token in self._events:
            self._state(token)

    def _track_macro_prefix(self, token):
        if self._macro_prefix_depth:
            if token == "," and self._macro_prefix_depth == 1:
                self._macro_prefix_depth = 0
            elif token == "(":
                self._macro_prefix_depth += 1
            elif token == ")":
                self._macro_prefix_depth -= 1
        elif token == "(" and self._macro_candidate:
            self._macro_prefix_depth = 1
        self._macro_candidate = token in self._prefix_macros and self.last_token in self._LAMBDA_BEFORE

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
        if previous == "operator" and (self._cpp_source or self._before_last == "::"):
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
        if token == "," and self._macro_prefix_depth == 1:
            self._set_state(self._read_macro_prefix_suffix)
            return
        # The ellipsis before a closing parenthesis can belong to a logical fold.
        if token in self._REFERENCE_END and (self.last_token != "..." or token in (">", ",")):
            self.context.add_condition(-1)
            self._initializer_deduction = False
        elif self._lambda is not None and self._lambda.in_parameter and token.isidentifier():
            self._lambda.references += 1
        self._continue_reference(token)

    def _read_macro_prefix_suffix(self, token):
        # With an empty suffix, the first argument can be a cast type.
        if token == ")":
            self.context.add_condition(-1)
        self._initializer_deduction = False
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


class MacroPrefixDefinitions:
    """Find local prefix macros whose definitions agree with the current guards."""

    _START = {"if", "ifdef", "ifndef"}
    _ALTERNATIVES = {"elif", "elifdef", "elifndef", "else"}
    DIRECTIVES = _START | _ALTERNATIVES | {"endif", "define", "undef", "include"}

    _PREFIX_MACRO = re.compile(
        r"(?P<name>\w+)\(\s*(?P<left>\w+)\s*,\s*(?P<right>\w+)\s*\)"
        r"\s*\(\s*(?P=left)\s+(?P=right)\s*\)\s*(?://[^\n]*|/\*(?:[^*]|\*(?!/))*\*/\s*)?\Z")

    _MACRO_NAME = re.compile(r"\w+")

    _DEFINED = re.compile(
        r"(?P<negated>!\s*)?defined(?:\s*\(\s*(?P<parenthesized>\w+)\s*\)|\s+(?P<name>\w+))\Z")

    def __init__(self):
        self._versions = {}
        self._include = None
        # Each open arm also keeps the negated tests of the earlier arms.
        self._guards = []
        self._arm_sizes = []
        self._definitions = {}
        self._prefix_names = set()

    def read(self, directive, definition):
        if directive in self._START:
            self._guards.append(self._guard(directive, definition))
            self._arm_sizes.append(1)
        elif self._arm_sizes and directive in self._ALTERNATIVES:
            key, sense = self._guards[-1]
            self._guards[-1] = key, not sense
            if directive != "else":
                self._guards.append(self._guard("if" + directive[4:], definition))
                self._arm_sizes[-1] += 1
        elif self._arm_sizes and directive == "endif":
            del self._guards[len(self._guards) - self._arm_sizes.pop():]
        elif directive in ("define", "undef"):
            self._record(directive, definition)
        elif directive == "include":
            self._include = object()
        return {name for name in self._prefix_names if self._is_prefix(self._definitions[name])}

    def _guard(self, directive, definition):
        definition = definition.strip()
        kind, sense = ("value", True) if directive == "if" else ("defined", directive != "ifndef")
        defined = reading_marks(self._DEFINED, definition).fullmatch(definition) if directive == "if" else None
        if defined:
            definition = defined["parenthesized"] or defined["name"]
            kind, sense = "defined", not defined["negated"]
        if not definition.isidentifier():
            # Compound conditions only exclude the other arms of their own conditional.
            return object(), True
        # A guard can change after an include, definition or undefinition.
        return (kind, definition, self._versions.get(definition), self._include), sense

    def _record(self, directive, definition):
        word = reading_marks(self._MACRO_NAME, definition).match(definition)
        if not word:
            return
        name = word[0]
        definition = definition.replace("\\\n", "")
        is_prefix = directive == "define" and bool(
            reading_marks(self._PREFIX_MACRO, definition).fullmatch(definition))
        if is_prefix:
            self._prefix_names.add(name)
        self._versions[name] = object()
        if not self._guards:
            if not is_prefix:
                self._prefix_names.discard(name)
            self._definitions[name] = [((), is_prefix)]
        elif directive == "define":
            definitions = self._definitions.setdefault(name, [])
            path = tuple(self._guards)
            # Equal definitions in opposite arms cover their common parent.
            while path and definitions:
                key, sense = path[-1]
                opposite = path[:-1] + ((key, not sense),)
                if definitions[-1] != (opposite, is_prefix):
                    break
                definitions.pop()
                path = path[:-1]
            definitions.append((path, is_prefix))

    def _is_prefix(self, definitions):
        for path, is_prefix in reversed(definitions):
            if any((key, not sense) in self._guards for key, sense in path):
                continue
            # A header or build flag can supply a different definition outside this arm.
            if not is_prefix or all(test in self._guards for test in path):
                return is_prefix
        return False

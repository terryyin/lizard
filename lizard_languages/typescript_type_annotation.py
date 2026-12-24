"""Consume type-owned brackets and return enclosing runtime delimiters."""

from .code_reader import CodeStateMachine
from .javascript_expression import JSXMarkup, OPERAND_WORDS, is_identifier, starts_statement


# These words introduce an expression. A following '<' starts an angle
# assertion or a generic arrow rather than specializing that word.
_EXPRESSION_PREFIXES = OPERAND_WORDS | frozenset((
    'return', 'throw', 'case', 'default', 'else', 'do', 'function',
    'const', 'let', 'var', 'export', 'async', 'extends'))
_NON_TYPE_OPERATORS = frozenset((
    '+', '*', '/', '%', '**', '&&', '||', '??', '++', '--', '!',
    '==', '!=', '===', '!==', '<=', '>=', '<<=', '>>=', '^'))
_TYPE_SEPARATORS = frozenset(('<', '>', ',', '|', '&'))
_TYPE_PREFIXES = frozenset(('<', ',', '.', '|', '&', 'keyof', 'readonly'))
# These tokens cannot be operands of a greater-than comparison.
_STATEMENTS_ONLY = frozenset((
    'if', 'else', 'for', 'while', 'do', 'switch', 'case', 'default', 'try',
    'catch', 'finally', 'break', 'continue', 'return', 'throw', 'debugger',
    'const', 'var', 'export', ')', ']', '}'))


def can_take_type_arguments(previous):
    """Whether '<' can specialize the value or type before it."""
    return previous and (previous in (')', ']', '!') or
                         (previous not in _EXPRESSION_PREFIXES
                          and (previous[0].isalpha() or previous[0] in '_$#')
                          and not isinstance(previous, JSXMarkup)))


def packed_type_arguments(token):
    """TSX can supply a simple '<Name>' as one token."""
    return (len(token) > 2 and token[1].isalpha() and token.endswith('>')
            and not isinstance(token, JSXMarkup))


def followed_by_new_statement(tokens, simple_type_arguments):
    """Check only the gap after '>', plus the first following code token."""
    newline = False
    for token in tokens:
        if token.isspace() or token.startswith(('//', '/*')):
            newline |= '\n' in token
        else:
            if not newline:
                return False
            # A balanced group may look like a type to the annotation
            # reader. Require a real statement boundary in that case.
            if not simple_type_arguments:
                return token in _STATEMENTS_ONLY
            return starts_statement(token)
    return False


class TypeScriptTypeAnnotationStates(CodeStateMachine):
    abstract_constructor_prefix = False
    NON_GENERIC_TYPES = frozenset((
        'any', 'unknown', 'never', 'number', 'bigint', 'boolean', 'string',
        'symbol', 'object', 'void', 'undefined', 'null', 'this', 'true', 'false'))

    @property
    def in_type_literal(self):
        return '}' in self._brackets

    BRACKETS = {'(': ')', '[': ']', '{': '}', '<': '>', '${': '}'}
    CLOSERS = frozenset(BRACKETS.values())
    END_TOKENS = frozenset(('=', ';', ')', ']', '}', ',', '=>',
                            '||', '&&', '??', '?', ':', '+', '-', '*', '/',
                            '%', '**', '==', '===', '!=', '!==', '>', '>=', '<=',
                            'instanceof', 'in', '^'))

    class_field = False
    _constructor_field = False

    def __init__(self, context, chained_assertions=False, property_arrow_return=False,
                 return_annotation=False, runtime_assertion=False):
        super().__init__(context)
        self._chained_assertions = chained_assertions
        self._property_arrow_return = property_arrow_return
        self._return_annotation = return_annotation
        self.runtime_assertion = runtime_assertion
        self.saved_token = None
        self._brackets = []
        self._expect_type = True
        self._function_arrow = False
        self._parenthesis_first = None
        self._parenthesis_parameter_type = False
        self._conditional_type = False
        self._conditional_questions = 0
        self._line_break = False
        self._closed_type = False
        self._qualified_type = False
        self._reference_parenthesis = False

    discard_signature = None
    class_member = False
    forgiven = False
    _assertion_predicate = False

    @property
    def owns_return_type_question(self):
        return self._property_arrow_return and (self._brackets or self._conditional_type)

    @property
    def owns_colon(self):
        return bool(self._brackets or self._conditional_questions)

    def statemachine_before_return(self):
        if self.discard_signature and self.saved_token not in ('{', '=>'):
            self.discard_signature(self)

    def _return_type_token(self, token, newline):
        if self._qualified_type and token.replace('$', '_').isidentifier():
            # A property in a type query can have a keyword name.
            self._qualified_type = self._expect_type = False
            return True
        if (self.last_token == 'asserts' and not newline and token != 'is'
                and (token == '\\' or token.replace('$', '_').isidentifier())):
            self._assertion_predicate = True
            self._expect_type = False
            return True
        if (newline and self.class_member and self.has_complete_type()
                and (token in ('[', 'as', 'extends', '\\')
                     or token == 'is' and not self._assertion_predicate
                     or not token[0].isascii())):
            self.saved_token = token
            self.statemachine_return()
            return True
        if token == 'is':
            self._assertion_predicate = False
            # A predicate parameter may itself be a type operator.
            self._expect_type = (not self._expect_type or self.last_token in (
                'keyof', 'infer', 'readonly', 'unique'))
            return True
        if token == 'as' and self._expect_type:
            self._expect_type = False
            return True
        return False

    def _state_global(self, token):
        if token.isspace():
            self._line_break |= '\n' in token
            return
        newline = self._line_break or self.context is not None and self.context.newline
        # A directive between a complete return type and the next member
        # belongs to that member when the signature has no semicolon.
        if (self.discard_signature and self.context.forgive
                and (self._brackets or self._expect_type or not newline or token == ';')):
            self.forgiven = True
        self._line_break = False
        brackets = self._brackets
        if (token == 'new' and not brackets and self.last_token == 'abstract'
                and self.abstract_constructor_prefix):
            self.abstract_constructor_prefix = False
            self._expect_type = True
            return
        if (token == '?' and self.context is not None
                and (getattr(token, 'is_optional', False)
                     or self._return_annotation and (brackets or self._conditional_type))
                and not getattr(token, 'is_member_name', False)):
            # Undo the charge only for type punctuation counted by condition_counter.
            self.context.add_condition(-1)
        # A field type cannot use a predicate across a line break.
        if (newline and not brackets and not self._return_annotation
                and token in ('is', 'as', 'extends', '[') and getattr(self, 'class_member', False)
                and not self._expect_type and not self._qualified_type
                and not self._conditional_type and not self._conditional_questions):
            self.saved_token = token
            self.statemachine_return()
            return
        if brackets:
            if len(brackets) == 1:
                if self._parenthesis_first is None:
                    # Literal and generic callable types cannot begin
                    # the parameter list of an ungrouped function type.
                    first = token[:1]
                    if (first in ('"', "'", '`', '<') or first.isdigit()
                            or token in ('-', 'true', 'false', 'null')):
                        self._parenthesis_first = '('
                    else:
                        self._parenthesis_first = token
                elif brackets[-1] == ')':
                    if token == ':':
                        self._parenthesis_parameter_type = True
                    elif (not self._parenthesis_parameter_type
                          and (token in ('|', '&', '[', '.', 'extends')
                               or token.startswith('<')
                               or self._parenthesis_first in (
                                   'keyof', 'typeof', 'readonly', 'unique', 'infer')
                               and token.isidentifier())):
                        # A grouped type has no parameter list for an arrow.
                        self._parenthesis_first = '('
            if token in self.BRACKETS:
                brackets.append(self.BRACKETS[token])
            elif token == brackets[-1]:
                brackets.pop()
                if not brackets:
                    self._expect_type = False
                    self._closed_type = (token != ')'
                                         or not self._reference_parenthesis)
                    self._qualified_type = False
                    self._function_arrow = (token == ')'
                                            and not self._reference_parenthesis
                                            and self._parenthesis_first != '(')
            return
        if self._return_annotation and self._return_type_token(token, newline):
            return
        if (self._qualified_type and self._chained_assertions
                and token.replace('$', '_').isidentifier()):
            # A property name after a dot can be a type keyword.
            self._qualified_type = False
            return
        if newline and self.ends_before_line(token):
            self.saved_token = token
            self.statemachine_return()
            return
        if token == 'extends':
            self._conditional_type = True
        if token == '?' and self._conditional_type:
            self._conditional_type = False
            self._conditional_questions += 1
            self._expect_type = True
        elif token == ':' and self._conditional_questions:
            self._conditional_questions -= 1
            self._expect_type = True
        elif token == '=>' and self._function_arrow:
            self._function_arrow = False
            self._expect_type = True
        elif token == '-' and self._expect_type:
            return
        elif (token == 'satisfies' and (self._chained_assertions or self.runtime_assertion)
              and not self._expect_type):
            self._expect_type = True
            self._function_arrow = False
        elif (token in self.END_TOKENS
              or token == '{' and not self._expect_type
              or token == '<' and not self.accepts_type_arguments()):
            self.saved_token = token
            self.statemachine_return()
        elif token in self.BRACKETS:
            if self.class_field and token == '(' and self.last_token == 'new':
                self._constructor_field = True
            self._reference_parenthesis = (
                token == '(' and not self._expect_type and not self._closed_type
                and (self.last_token != 'new' or self._return_annotation and not self.class_member))
            brackets.append(self.BRACKETS[token])
            self._parenthesis_first = None if token == '(' else token
            self._parenthesis_parameter_type = False
            self._function_arrow = False
        else:
            if token == 'abstract':
                self.abstract_constructor_prefix = (
                    self._expect_type and self.last_token not in ('typeof', 'keyof', 'readonly', 'unique', 'infer'))
            first = token[:1]
            self._closed_type = not self._qualified_type and (
                token in self.NON_GENERIC_TYPES
                or first in ('\"', "'", '`') or first.isdigit()
                or first == '<' and token.endswith('>'))
            self._qualified_type = token == '.'
            self._expect_type = token in (
                '|', '&', 'keyof', 'typeof', 'readonly', 'unique', 'infer',
                'extends', 'is', 'in', 'as')
            self._function_arrow = False

    def accepts_type_arguments(self):
        return not self._brackets and (self._expect_type or not self._closed_type)

    def ends_before_line(self, token):
        if self._brackets or self._expect_type or self._qualified_type:
            return False
        if token == 'extends' or not self.runtime_assertion and token in ('is', 'as'):
            return self.can_end_class_field
        if self.runtime_assertion and self.last_token == 'abstract' and token == 'new':
            return False
        return starts_statement(token)

    @property
    def can_end_class_field(self):
        return ((self._constructor_field or self.runtime_assertion)
                and not self._brackets and self.has_complete_type())

    def has_complete_type(self):
        return not (self._expect_type or self._conditional_type
                    or self._conditional_questions or self._qualified_type)

    def mismatched_closer(self, token):
        return (self._brackets and token in self.CLOSERS
                and token != self._brackets[-1])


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


class TypeArguments:  # pylint: disable=too-few-public-methods
    """Follow a possible '<...>' while its tokens pass through the reader."""

    def __init__(self, *, qualify_query_operand=False):
        self._argument = TypeScriptTypeAnnotationStates(None)
        self._previous = '<'
        self.simple = True
        self.several = False
        # Call lookahead only: `typeof this.min` stays a qualified reference.
        self._qualify_query_operand = qualify_query_operand
        self._query_operand = False

    def __call__(self, token):
        """Return the next state and whether this token closes the list."""
        if token.startswith(('//', '/*')):
            return self, False
        if token in _NON_TYPE_OPERATORS or isinstance(token, JSXMarkup):
            return None, False
        if self.simple:
            # A query operand is a qualified reference only for call lookahead.
            qualified_query = (
                self._query_operand and token == '.'
                and self._previous.replace('$', '_').isidentifier())
            if not qualified_query:
                self.simple = _simple_type_token(self._previous, token)
        self._query_operand = (
            self._qualify_query_operand and self._previous == 'typeof'
            and token not in _EXPRESSION_PREFIXES
            and token.replace('$', '_').isidentifier())
        self._previous = token
        argument = self._argument
        if argument is None:
            if token == '>':  # An optional trailing comma.
                return None, True
            if token == '...':  # `{ low: a < b, ...rest }`
                return None, False
            argument = self._argument = TypeScriptTypeAnnotationStates(None)
        if argument.mismatched_closer(token):
            return None, False
        if argument(token):
            if token == ',' and argument.has_complete_type():
                self._argument = None
                self.several = True
            else:
                return None, token == '>' and argument.has_complete_type()
        return self, False


def _simple_type_token(previous, token):
    """Recognize reference types without ambiguous expression groups."""
    if token == 'super':
        return False
    if previous == '[':
        return token == ']'  # An array suffix, but not a value subscript.
    if token in _TYPE_SEPARATORS or token == '[':
        return True
    if token == '.':
        return (previous.replace('$', '_').isidentifier()
                and previous not in TypeScriptTypeAnnotationStates.NON_GENERIC_TYPES)
    first = token[0]
    if first == '<' and packed_type_arguments(token):
        return True
    if previous == 'typeof':
        return token not in _EXPRESSION_PREFIXES and token.replace('$', '_').isidentifier()
    # TSX keeps a whole template in one token, including any expressions.
    return (previous == '-' and first.isdigit()
            or previous in _TYPE_PREFIXES
            and (first in "'\"-" or first.isdigit()
                 or first == '`' and '${' not in token
                 or token.replace('$', '_').isidentifier()))

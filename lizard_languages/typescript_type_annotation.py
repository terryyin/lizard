"""Consume type-owned brackets and return enclosing runtime delimiters."""

from .code_reader import CodeStateMachine
from .javascript_expression import starts_statement


class TypeScriptTypeAnnotationStates(CodeStateMachine):
    NON_GENERIC_TYPES = frozenset((
        'any', 'unknown', 'never', 'number', 'bigint', 'boolean', 'string',
        'symbol', 'object', 'void', 'undefined', 'null', 'this', 'true', 'false'))

    @property
    def in_type_literal(self):
        return '}' in self._brackets

    BRACKETS = {'(': ')', '[': ']', '{': '}', '<': '>', '${': '}'}
    END_TOKENS = frozenset(('=', ';', ')', ']', '}', ',', '=>',
                            '||', '&&', '??', '?', ':', '+', '-', '*', '/',
                            '%', '**', '==', '===', '!=', '!==', '>', '>=', '<=',
                            'instanceof', 'in', '^'))

    def __init__(self, context, chained_assertions=False, property_arrow_return=False,
                 return_annotation=False):
        super().__init__(context)
        self._chained_assertions = chained_assertions
        self._property_arrow_return = property_arrow_return
        self._return_annotation = return_annotation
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
        if (newline and self.class_member and not self._expect_type
                and not self._conditional_type and not self._conditional_questions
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
        if (token == '?' and self.context is not None
                and (getattr(token, 'is_optional', False)
                     or self._return_annotation and (brackets or self._conditional_type))
                and not getattr(token, 'is_member_name', False)):
            # Undo the charge only for type punctuation counted by condition_counter.
            self.context.add_condition(-1)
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
        if (newline and not self._expect_type
                and token not in ('extends', 'is', 'in', 'as')
                and starts_statement(token)):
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
        elif (token == 'satisfies' and self._chained_assertions
              and not self._expect_type):
            self._expect_type = True
            self._function_arrow = False
        elif (token in self.END_TOKENS
              or token == '{' and not self._expect_type
              or token == '<' and self._closed_type and not self._expect_type):
            self.saved_token = token
            self.statemachine_return()
        elif token in self.BRACKETS:
            self._reference_parenthesis = (
                token == '(' and not self._expect_type and not self._closed_type)
            brackets.append(self.BRACKETS[token])
            self._parenthesis_first = None if token == '(' else token
            self._parenthesis_parameter_type = False
            self._function_arrow = False
        else:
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

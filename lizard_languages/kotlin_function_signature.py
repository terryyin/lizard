"""Read a Kotlin function signature.

Formal parameters, the receiver and an open type are read here. Body
dispatch, when, local classes and an accessor's body choice stay on
KotlinStates. Expression-body continuation lives in KotlinExpressionBody.
A formal parameter comma is not an expression boundary.
"""

from .code_reader import CodeStateMachine
from .swift_states import SwiftLikeStates, SwiftParameterList, is_identifier


class ParameterList(SwiftParameterList):
    """Name a Kotlin parameter from its declaration, not from an annotation."""

    def _read_name(self, token, previous):
        if token == ':':
            # Skip annotation targets, object supertypes and anonymous return types.
            if len(self.tokens) > 1 and self.tokens[-2] == '@':
                return
            if previous != 'object' and is_identifier(previous):
                self._start_parameter(previous)
        elif self.comma is not None and not self.angles and not self.context.current_function.name:
            # Anonymous functions may omit the type after a parameter name.
            self._start_parameter(None)


class FunctionSignature(SwiftLikeStates):
    """Track a function receiver and whether its type is still open."""

    parameter_list = ParameterList
    _ACCESSORS = {'get', 'set'}
    _ACCESSOR_MODIFIERS = {'public', 'protected', 'internal', 'private', 'inline', 'external'}
    _HEADER_OPERATORS = {':', 'where', '.', '->', ',', '<', '(', '&', 'suspend'}
    # Words that start a declaration when they begin a line.
    _DECLARATION_STARTS = {
        '@', 'fun', 'val', 'var', 'class', 'interface', 'object', 'typealias',
        'init', 'constructor', 'companion', 'enum', 'data', 'sealed', 'annotation',
        'inner', 'value', 'open', 'abstract', 'final', 'override', 'lateinit',
        'const', 'suspend', 'inline', 'operator', 'infix', 'tailrec', 'expect',
        'actual', 'context', 'import', 'package',
    } | _ACCESSORS | _ACCESSOR_MODIFIERS

    def __init__(self, context):
        super().__init__(context)
        self._parameters = None
        self._type_depth = 0
        self._type_annotated = False
        self._accessor_name = None

    def _start_header(self):
        self._parameters = None
        self._type_depth = 0
        self._type_annotated = False

    def _type_is_open(self):
        # The next token continues a type that has an open `<` or `(`, that
        # follows an operator, or that follows an annotation or a context
        # receiver: `List<out`, `T &`, `@A`, `context(String)`.
        return (self._type_depth > 0 or self._type_annotated
                or self.last_token in self._HEADER_OPERATORS)

    def _track_type(self, token):
        # An annotation keeps its role through a qualified name and its
        # arguments: `@a.B(1)`.
        if token in ('<', '('):
            if self._type_depth == 0 and self.last_token == 'context':
                self._type_annotated = True
            self._type_depth += 1
        elif token in ('>', ')'):
            self._type_depth = max(0, self._type_depth - 1)
        elif self._type_depth == 0:
            self._type_annotated = self.last_token == '@' or (
                self._type_annotated and '.' in (token, self.last_token))

    def _receiver_type_end(self, token):
        # In `fun String.f()` and `fun List<T>?.f()`, the name read so far
        # is the receiver type. The function name comes after the dot.
        # A type argument list with a `?`, such as `<T?>`, is one token.
        if token == '.':
            self.context.current_function.name = ''
            self.context.current_function.long_name = ''
            self._state = self._function_name
        return token in ('.', '?') or token[:1] == '<' and token[-1:] == '>' and len(token) > 1

    def _receiver_annotation(self, _):
        self._state = self._function_name

    def _function_name(self, token):
        if token == "<":
            self.next(self._template, token)
        elif token == "interface":
            self.fold_into_enclosing_function()
            self.next(self._state_global, token)
        elif token == "@":
            self._state = self._receiver_annotation
        elif not self._receiver_type_end(token):
            return super()._function_name(token)

    @CodeStateMachine.read_inside_brackets_then("<>", "_function_name")
    def _template(self, tokens):
        pass

    def _expect_function_dec(self, token):
        if not self._receiver_type_end(token):
            super()._expect_function_dec(token)

    def _ends_declaration(self, token):
        # Kotlin semicolons are optional, so a declaration without a body
        # also ends where the next declaration starts a line, or where the
        # other accessor follows it: `private set public get() { }`.
        ends = token in (';', '}') or (not self._type_is_open() and (
            (self.context.newline and token in self._DECLARATION_STARTS)
            or (token in self._ACCESSORS and token != self._accessor_name
                and (self.last_token == self._accessor_name
                     or self.last_token in self._ACCESSOR_MODIFIERS))))
        self._track_type(token)
        return ends

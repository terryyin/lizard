"""State machine for Swift declarations and function bodies."""

from .code_reader import CodeStateMachine
from .golike import GoLikeStates


def is_identifier(token):
    '''A plain or backtick-escaped Swift name.'''
    return token.isidentifier() or (
        len(token) > 2 and token[0] == token[-1] == '`')


class _PropertyHeader:  # pylint: disable=R0903
    '''A `var` or `let` declaration read up to its body or initializer.'''

    def __init__(self, keyword):
        self.keyword = keyword
        self.name = self.name_line = self.line = None
        self.nloc = self.tokens = self.depth = 0

    def named(self, name, context):
        self.name = name
        self.name_line = self.line = context.current_line
        self.nloc = context.current_function.nloc
        self.tokens = context.current_function.token_count


class SwiftParameterList:
    """Read each formal declaration once, including its annotations and default."""

    _GROUPS = {'[': 1, '{': 1, ']': -1, '}': -1}

    def __init__(self, context):
        self.context = context
        self.tokens = []
        self.name = None
        self.comma = None
        self.angles = []
        self.depth = 0

    def read(self, token, previous, outer):
        self.depth += self._GROUPS.get(token, 0)
        if outer and not self.depth:
            self._read_outer(token, previous)
        self.tokens.append(token)

    def finish(self, trailing_comma):
        self._add_parameter(self.tokens[:-1] if trailing_comma else self.tokens)
        if trailing_comma:
            self.context.add_to_long_function_name(' ,')

    def _read_outer(self, token, previous):
        # A matched <...> hides commas. A comparison in a default, like
        # limit < 3, leaves the comma before the next name visible.
        if token == '<':
            self.angles.append(self.comma)
        elif token == '>' and self.angles:
            self.comma = self.angles.pop()
        elif token == ',':
            self.comma = len(self.tokens)
        else:
            self._read_name(token, previous)

    def _read_name(self, token, previous):
        # A ternary in a default also has a colon, but no parameter separator.
        if token == ':' and (self.name is None or self.comma is not None):
            self._start_parameter(previous)

    def _start_parameter(self, name):
        # The next name confirms which comma ends the previous declaration.
        if self.comma is not None:
            self._add_parameter(self.tokens[:self.comma])
            self.tokens = self.tokens[self.comma + 1:]
            self.comma = None
        self.angles.clear()
        self.name = name

    def _add_parameter(self, tokens):
        if tokens:
            name = self.name or tokens[-1]
            self.context.parameter(' '.join(tokens), name=name.strip('`'))


class SwiftLikeStates(GoLikeStates):  # pylint: disable=R0903
    parameter_list = SwiftParameterList

    @CodeStateMachine.read_inside_brackets_then("()", "_expect_function_impl")
    def _function_dec(self, token):
        if self.br_count == 0:
            self._parameters.finish(self.last_token == ',')
            self._parameters = None
        elif token == '(' and self.br_count == 1:
            self._parameters = self.parameter_list(self.context)
        elif token not in ('(', ')'):
            self._parameters.read(token, self.last_token, self.br_count == 1)


class SwiftStates(SwiftLikeStates):  # pylint: disable=R0903

    TYPE_KEYWORD = None

    # Failable initializers stay one token so `?` is not counted as a ternary.
    _FAILABLE_INITIALIZERS = {'init?': 'init', 'init!': 'init'}
    _ACCESSORS = {'get', 'set', 'willSet', 'didSet', 'deinit'}
    _ACCESSORS_WITH_PARAMETER = {'set', 'willSet', 'didSet'}
    _GETTER_EFFECTS = {'async', 'throws'}
    _ACCESSOR_BLOCK_STARTS = _ACCESSORS | {
        'mutating', 'nonmutating', '_read', '_modify', 'init', '@', '}'}
    _TYPE_CONTINUATIONS = {'{', '=', '->', '&', '.', '?', '!'}
    # A type annotation is incomplete after these, so it continues on the
    # next line.
    _TYPE_OPERATORS = {':', '->', '&', '.', '<', '(', '[', ',', '@'}

    def __init__(self, context):
        super(SwiftStates, self).__init__(context)
        self._previous_token = None
        self._dot_line = None
        self._accessor = None
        self._accessor_step = None
        self._accessor_tokens = []
        self._property = None

    def _state_global(self, token):
        if self._previous_token == '.' and is_identifier(token) \
                and self._dot_line == self.context.current_line:
            # A member, `.init()` or `Foo.protocol`, declares nothing.
            # Swift allows no line break after the `.`.
            self._previous_token = token
            return
        name = self._introduced_function(token)
        if name is not None:
            self.context.push_new_function('')
            self.next(self._function_name, name)
        elif token in self._ACCESSORS:
            self._accessor = (token, self.context.current_line)
            self._accessor_step = 'name'
            self._accessor_tokens = []
            self._state = self._accessor_head
        elif token == 'protocol':
            self._state = self._protocol
        elif token in ('let', 'var') \
                and self.context.current_function is \
                self.context.global_pseudo_function:
            self._property = _PropertyHeader(token)
            self._state = self._property_name
        elif token in ('let', 'var', 'case', ','):
            self._state = self._expect_declaration_name
        else:
            super(SwiftStates, self)._state_global(token)
        if token != '\n':
            # As `_remember`, inline because most tokens come here.
            self._previous_token = token
            if token == '.':
                self._dot_line = self.context.current_line

    def _remember(self, token):
        self._previous_token = token
        if token == '.':
            self._dot_line = self.context.current_line

    def _introduced_function(self, token):
        if token in self._FAILABLE_INITIALIZERS:
            return self._FAILABLE_INITIALIZERS[token]
        if token in ('init', 'subscript'):
            return token
        return None

    def _accessor_head(self, token):
        # Expressions reuse the accessor words (`set.insert(x)`,
        # `Binding(get: ...)`, `private(set)`), so only a complete
        # accessor head followed by `{` starts a function.
        self._accessor_tokens.append(token)
        if token == '{' and self._accessor_step in (
                'name', 'parameter_end', 'effects'):
            self._start_accessor()
            return
        step = self._next_accessor_step(token)
        if step is None:
            self._reject_accessor()
        else:
            self._accessor_step = step

    def _next_accessor_step(self, token):  # pylint: disable=R0911
        name = self._accessor[0]
        step = self._accessor_step
        if step == 'name' and token == '(' \
                and name in self._ACCESSORS_WITH_PARAMETER:
            return 'parameter'
        if step == 'parameter' and token.isidentifier():
            return 'parameter_name'
        if step == 'parameter_name' and token == ')':
            return 'parameter_end'
        if step in ('name', 'effects') and name == 'get' \
                and token in self._GETTER_EFFECTS:
            return 'effects'
        if step == 'effects' and token == '(':
            return 'error_type'
        if step == 'error_type' and token not in ('{', '}'):
            return 'effects' if token == ')' else 'error_type'
        return None

    def _start_accessor(self):
        name, line = self._accessor
        self.context.push_new_function(name)
        self.context.current_function.start_line = line
        self.next(self._function_impl, '{')

    def _reject_accessor(self):
        tokens, self._accessor_tokens = self._accessor_tokens, []
        self._state = self._state_global
        for token in tokens:
            self._state(token)

    def _property_name(self, token):
        # A computed property or a closure-initialized property is code
        # that runs on access, so it is reported as a function named after
        # the property. Locals inside functions stay with the function.
        self._remember(token)
        if is_identifier(token):
            self._property.named(token, self.context)
            self._state = self._property_after_name
        else:
            self._state = self._state_global

    def _property_after_name(self, token):
        self._remember(token)
        if token == ':':
            self._property.line = self.context.current_line
            self._state = self._property_type
        elif token == '=':
            self._state = self._property_initializer
        else:
            self.next(self._state_global, token)

    def _property_type(self, token):
        header = self._property
        depth = header.depth
        if depth == 0 and (token in (',', ';', '}', ')', ']') or (
                self.context.current_line != header.line
                and self._previous_token not in self._TYPE_OPERATORS
                and token not in self._TYPE_CONTINUATIONS)):
            self.next(self._state_global, token)
        elif depth == 0 and token == '{':
            if header.keyword != 'var':
                self.next(self._state_global, token)
                return
            self._start_property_function()
            self._state = self._computed_property_body
        elif depth == 0 and token == '=':
            self._state = self._property_initializer
        else:
            if token in ('(', '[', '<'):
                header.depth += 1
            elif token in (')', ']', '>'):
                header.depth -= 1
            header.line = self.context.current_line
        self._remember(token)

    def _property_initializer(self, token):
        if token == '{':
            self._start_property_function()
            self.next(self._function_impl, token)
        else:
            self.next(self._state_global, token)

    def _computed_property_body(self, token):
        if token in self._ACCESSOR_BLOCK_STARTS:
            # `{ get ... }` or `{ didSet ... }`: the braces hold
            # accessors, which are functions of their own.
            self.fold_into_enclosing_function()
            # Without a function, lines and tokens stay counted once.
            self.context.current_function.nloc -= 1
            self.context.current_function.token_count -= 1
            self._state = self._state_global
            self.sub_state(self.statemachine_clone(), None, token)
        else:
            self._function_impl('{')
            self(token)

    def _start_property_function(self):
        # The function starts at the property name: lines and tokens read
        # since then move from the enclosing scope to the function.
        header = self._property
        enclosing = self.context.current_function
        nloc = enclosing.nloc - header.nloc
        tokens = enclosing.token_count - header.tokens
        enclosing.nloc -= nloc
        enclosing.token_count -= tokens
        self.context.push_new_function(header.name)
        function = self.context.current_function
        function.start_line = header.name_line
        function.nloc += nloc
        function.token_count += tokens

    def _expect_declaration_name(self, token):
        self._remember(token)
        self._state = self._state_global

    @CodeStateMachine.read_inside_brackets_then("{}")
    def _protocol(self, end_token):
        if end_token == "}":
            # Protocol requirements are bodyless declarations.
            self.context.abandon_declaration()
            self._state = self._state_global

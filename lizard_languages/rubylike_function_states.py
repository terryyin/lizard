"""States that read a function definition in a Ruby-like language.

RubylikeStateMachine adds the global dispatch, the blocks and the loops.
"""

from .code_reader import CodeStateMachine


# Ruby expects an expression after these words, so an `if` that follows
# one starts an expression: `else if c ... end`.
_EXPRESSION_KEYWORDS = frozenset((
    'and', 'or', 'not', 'then', 'else', 'elsif', 'do', 'begin', 'ensure',
    'case', 'when', 'in', 'if', 'unless', 'while', 'until', 'for'))
# A default with one of these can hold statements on lines of their own.
_STATEMENT_OPENERS = frozenset((
    '{', 'begin', 'do', 'case', 'if', 'unless', 'while', 'until', 'for', 'def', 'class', 'module'))


def _ends_value(token):
    if getattr(token, 'is_member_name', False):
        return True
    if token in _EXPRESSION_KEYWORDS:
        return False
    end = token[-1]
    return end.isalnum() or not end.isascii() or end in '_)]}"\'`' or (
        len(token) > 1 and (end in '?!/' or token in (':*', ':**'))) or (
        token[0] == '%' and len(token) > 2)


class RubylikeFunctionStates(CodeStateMachine):
    # pylint: disable=R0903
    # disabled E1101 because RubylikeStateMachine has the shared members
    # pylint: disable=E1101

    parameter_slot = ()
    default_block = parameters_state = None

    def __init__(self, context):
        super().__init__(context)
        self.name_on_def_line = True
        self.enclosing_nesting = None

    def reads_signature(self):
        """Whether parameters or the description of an RSpec example are
        open. These states take a string as one token."""
        state = self._state
        if isinstance(state, RubylikeFunctionStates):
            return state.reads_signature()
        return state in (self._def_parameters, self._parameters_with_nesting, self._it, self._it_example)

    def _start_function(self, name):
        self.context.push_new_function(name)
        self.parameter_slot = []
        if self.nesting:
            self.enclosing_nesting = self.nesting
            self.nesting = self.nesting.block(self.context.current_function, 'def')

    def _def(self, token):
        if token == '(':
            self._start_function('(anonymous)')
            self.next(self._def_parameters)
            return
        self._start_function(token)
        # An endless method has its name on the line of its `def`.  Here
        # the name was hidden, as in `def #{name}=(v)` in a heredoc.
        self.name_on_def_line = not self.is_newline()
        self.next(self._def_continue)

    def _it(self, token):
        # `it "works" do` starts an RSpec example.  Before anything else,
        # `it` is the block parameter of Ruby 3.4: `it.save`, `it * 2`.
        # A description can span lines: `it "a\n b" do`.
        if not (token in ('do', '{', '(') or token[0] in '"\':' or (
                token[0] == '%' and len(token) > 2)) or (
                self.is_newline() and '\n' not in token):
            self.next(self._state_global, token)
        else:
            self.next(self._it_example, token)

    def _it_example(self, token):
        if token in ('do', '{'):
            self._start_function(self.last_token)
            self.next(self._def_continue)
        elif token == '${':
            self.br_count += 1
        elif token == '}' and self.br_count:
            self.br_count -= 1
        elif token == '}':
            # `{ it(1) }` calls a method `it` without a block.
            self.next(self._state_global, token)

    def _def_continue(self, token):
        if token == ".":
            self.context.add_to_function_name(token)
            self.next(self._def_class_method)
        elif token == "(" and self.last_token != ")" and not (
                self.PARAMETERS_ON_DEF_LINE and self.is_newline()):
            # On the next line, `(a || b) if c` starts the body.  So does a
            # bracket after the parameters: `def next_id(id) (id + 1) end`.
            self.next(self._parameters_with_nesting if self.nesting else self._def_parameters)
        elif token == "=" and self.name_on_def_line and (
                self.last_token == ")" or not self._touches_name(token)):
            self.next(self._endless)
        else:
            self._def_body(token)

    def _parameters_with_nesting(self, token):
        # A default can contain a whole block. Keep its depth local to
        # the expression while the parameter parser reads every token.
        if not self.br_count and token in (',', ')') or self._starts_body(token):
            self.nesting = self.nesting.end_default()
        elif not getattr(token, 'is_member_name', False):
            if self.context.newline or token in self.nesting.tokens:
                self.nesting.read(self, token)
            if token == 'end':
                self.nesting = self.nesting.finish()
            elif self._opens_block(token):
                pass
            elif token in ('begin', 'case', 'do', 'for') or (
                    token in ('if', 'unless', 'while', 'until') and not self.follows_value()):
                self.nesting = self.nesting.block(self.context.current_function, token)
        self._def_parameters(token)

    def _touches_name(self, token):
        """`def x=(value)` and `def uri= uri` name a setter, while `def x = 1`
        defines an endless method.  A token keeps its offset in the source,
        so a setter has no space before the `=`."""
        name = self.last_token
        begin = getattr(name, 'begin', None)
        return begin is None or begin + len(name) == getattr(
            token, 'begin', None)

    def _def_body(self, token):
        self.sub_state(self._block('def'), self._end_def, token)

    def _end_def(self):
        if self.nesting:
            self.nesting = self.enclosing_nesting
        self.context.end_of_function()
        self.next(self._state_global)

    def _endless(self, token):
        """The body of `def f(x) = x + 1` is one expression.  It ends with
        its line, unless a bracket, a block or an operator goes on."""
        if self.nesting and (self.context.newline or token in self.nesting.tokens):
            self.nesting.read(self, token)
        if token in ("(", "["):
            self.br_count += 1
        elif token in (")", "]"):
            self.br_count -= 1
        elif (token in self.BLOCK_KEYWORDS and self.last_token != ".") or (
                token in ("if", "unless") and not self.follows_value() and
                not getattr(token, 'is_member_name', False)):
            self.context.at_line_end = None
            self.sub_state(self._block(token), self._endless_value)
            return
        elif token in self.LOOP_KEYWORDS and not self.follows_value() and \
                not getattr(token, 'is_member_name', False):
            self.context.at_line_end = None
            self.loop_keyword = token
            self.next(self._endless_loop)
            return
        elif token in ("}", ";") or (
                token == "end" and
                not getattr(token, 'is_member_name', False)):
            # `Class.new { def f = 1 }`: the block ends with the method.
            self.context.at_line_end = None
            self._end_def()
            self._state_global(token)
            return
        if _ends_value(token):
            self._endless_value()
        else:
            self.context.at_line_end = None

    def _endless_value(self):
        """A value that closes all brackets can end the method, if the
        line ends after it."""
        self.context.at_line_end = None if self.br_count else self._end_def

    def _endless_loop(self, token):
        """`def drain = while ready?` reads the loop as `_for_while` does."""
        self._loop_head(token, self._endless, self._endless_value)

    def _def_class_method(self, token):
        if self.is_newline():
            self.name_on_def_line = False
        self.context.add_to_function_name(token)
        self.next(self._def_continue)

    def _def_parameters(self, token):
        """A comma separates slots outside the brackets of a default or a
        destructured slot.  `br_count` counts those brackets."""
        if self.context.current_function.name == '(anonymous)':
            self._plain_parameters(token)
            return
        if self._starts_body(token):
            self.br_count = 0
            self._finish_parameter()
            self.next(self._def_body, token)
            return
        if self.br_count:
            self.br_count += (token in ('(', '[', '{', '${')) - (token in (')', ']', '}'))
        elif token in (',', ')'):
            self._finish_parameter()
            if token == ')':
                self._plain_parameters(token)
            return
        self.parameter_slot.append(token)
        if self._opens_block(token):
            self.default_block, self.parameters_state = self._block(token), self._state
            self.next(self._default_block)
        elif not self.br_count and token in ('(', '[', '{', '${') and self._slot_takes_an_expression():
            self.br_count = 1

    def _opens_block(self, token):
        """A block in a default can hold commas and an `end`."""
        return (token in ('do', 'begin', 'case') or token in ('if', 'unless') and not self.follows_value()) and (
            not getattr(token, 'is_member_name', False)) and (
            self.br_count or self._slot_takes_an_expression())

    def _default_block(self, token):
        """The block reads its own tokens. They are text of the slot too."""
        self.parameter_slot.append(token)
        if self.default_block(token):
            self.next(self.parameters_state)

    def _starts_body(self, token):
        """In a header, only a comma, a bracket or a call can follow a value
        on the next line.  Any other token there shows that the lexer hid the
        closing bracket, `x ||  ?()`, so the body has begun."""
        return self.context.newline and self.parameter_slot and _ends_value(self.last_token) and (
            token not in (',', '.', '&', ')', ']', '}')) and _STATEMENT_OPENERS.isdisjoint(self.parameter_slot)

    def _slot_takes_an_expression(self):
        """Only a destructured slot or a default can hold brackets."""
        slot = self.parameter_slot
        start = slot[0] if slot else ''
        return start == '(' or start[:-1].isidentifier() and start[-1] == ':' or (
            start.isidentifier() and slot[1:2] == ['='])

    def _finish_parameter(self):
        slot, self.parameter_slot = self.parameter_slot, []
        if slot:
            names = () if slot[0] == '(' else (token.rstrip(':') for token in slot)
            name = next(filter(str.isidentifier, names), '')
            self.context.parameter(' '.join(slot), name=name)

    def _plain_parameters(self, token):
        """The text of a receiver, `def (registry).fetch`, or of a header
        that was cut short declares no slot."""
        self.context.add_to_long_function_name(" " + token)
        if token == ')':
            self.next(self._def_continue)

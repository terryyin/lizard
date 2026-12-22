"""States that read a function definition in a Ruby-like language.

RubylikeStateMachine adds the global dispatch, the blocks and the loops.
"""

import re

from .code_reader import CodeStateMachine


# Ruby expects an expression after these words, so an `if` that follows
# one starts an expression: `else if c ... end`.
_EXPRESSION_KEYWORDS = frozenset((
    'and', 'or', 'not', 'then', 'else', 'elsif', 'do', 'begin', 'ensure',
    'case', 'when', 'in', 'if', 'unless', 'while', 'until', 'for'))
_PARAMETER_PARTS = re.compile(r'//|\w+:?|[^\w\s]')


def _ends_value(token):
    if getattr(token, 'is_member_name', False):
        return True
    if token in _EXPRESSION_KEYWORDS:
        return False
    end = token[-1]
    return end.isalnum() or end in '_)]}"\'`' or (
        len(token) > 1 and (end in '?!/' or token in (':*', ':**'))) or (
        token[0] == '%' and len(token) > 2)


class RubylikeFunctionStates(CodeStateMachine):
    # pylint: disable=R0903
    # disabled E1101 because RubylikeStateMachine has the shared members
    # pylint: disable=E1101
    parameter_start = None
    parameter_has_group = False
    parameter_allows_group = False

    def __init__(self, context):
        super().__init__(context)
        self.name_on_def_line = True
        self.enclosing_nesting = None

    def _start_function(self, name):
        self.context.push_new_function(name)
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
        elif token == "(" and not (
                self.PARAMETERS_ON_DEF_LINE and self.is_newline()):
            # On the next line, `(a || b) if c` starts the body.
            self.next(self._parameters_with_nesting if self.nesting else self._def_parameters)
        elif token == "=" and self.name_on_def_line and (
                self.last_token == ")" or not self._touches_name(token)):
            self.next(self._endless)
        else:
            self._def_body(token)

    def _parameters_with_nesting(self, token):
        # A default can contain a whole block. Keep its depth local to
        # the expression while the parameter parser reads every token.
        if not self.br_count and token in (',', ')'):
            self.nesting = self.nesting.end_default()
        elif not getattr(token, 'is_member_name', False):
            if self.context.newline or token in self.nesting.tokens:
                self.nesting.read(self, token)
            if token == 'end':
                self.nesting = self.nesting.finish()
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
        if token.startswith('//') and token != '//':
            self._after_empty_regexp(token)
            return
        if self.br_count:
            self._read_grouped_parameter(token)
            return
        if token in (',', ')'):
            self._finish_parameter()
        elif token == 'end' and not self.parameter_allows_group:
            # An end outside a default can come from a generated method
            # whose header was cut short by a comment.
            self._finish_parameter()
            self.next(self._plain_parameters, token)
            return
        else:
            if self.parameter_start is None:
                self.parameter_start = token
                self.parameter_allows_group = (
                    token == '(' or (token.endswith(':') and token[:-1].isidentifier()))
            elif token == '=' and self.last_token is self.parameter_start:
                self.parameter_allows_group = self.parameter_start.isidentifier()
            if self.parameter_allows_group and token in ('(', '[', '{', '${'):
                self.br_count = 1
                self.parameter_has_group = True
        self._plain_parameters(token)

    def _after_empty_regexp(self, line):
        """The lexer can read `//` and the rest of its line as one token:
        `def check(pattern=//)`.  The header ends at its own bracket."""
        for token in _PARAMETER_PARTS.findall(line.partition(' #')[0]):
            closes_header = token == ')' and not self.br_count
            self._state(token)
            if closes_header:
                break
            self.last_token = token

    def _read_grouped_parameter(self, token):
        if token in ('(', '[', '{', '${'):
            self.br_count += 1
        elif token in (')', ']', '}'):
            self.br_count -= 1

        if token == ',':
            self.context.add_to_long_function_name(' ,')
            self.context.current_function.full_parameters[-1] += ' ,'
        else:
            self.context.parameter(token)

    def _finish_parameter(self):
        function = self.context.current_function
        if self.parameter_start is not None:
            parameter = function.full_parameters[-1].strip()
            name = self.parameter_start.rstrip(':')
            required_keyword = (self.parameter_start.endswith(':')
                                and name.isidentifier()
                                and parameter == self.parameter_start)
            if self.parameter_has_group or required_keyword:
                function.mark_last_formal_parameter(name if name.isidentifier() else None)
            elif parameter in ('*', '**', '&', '...'):
                function.mark_last_formal_parameter()
        self.parameter_start = None
        self.parameter_has_group = False
        self.parameter_allows_group = False

    def _plain_parameters(self, token):
        if token == ')':
            self.next(self._def_continue)
        else:
            self.context.parameter(token)
            return
        self.context.add_to_long_function_name(" " + token)

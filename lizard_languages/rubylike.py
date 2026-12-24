'''
Language parser for Ruby-like languages
'''

from .code_reader import CodeReader
from .ruby_nesting import CONDITIONS, MODIFIER_TOKENS, STATEMENT_BOUNDARIES
from .rubylike_function_states import RubylikeFunctionStates, _ends_value
from .script_language import ScriptLanguageMixIn


def state_embedded_doc(token):
    if token == "=end":
        return True


class RubylikeStateMachine(RubylikeFunctionStates):
    # pylint: disable=R0903
    FUNC_KEYWORD = 'def'
    # Ruby needs the parameter list on the line of `def`.
    PARAMETERS_ON_DEF_LINE = True
    # Each of these opens a block that ends at its own `end` or `}`.
    BLOCK_KEYWORDS = ("begin", "do", "class", "module", "case", "{", "${")
    LOOP_KEYWORDS = ("while", "until", "for")
    _DEFAULT_KEYWORDS = (FUNC_KEYWORD, BLOCK_KEYWORDS, LOOP_KEYWORDS)
    _STATE_TOKENS = frozenset(BLOCK_KEYWORDS + LOOP_KEYWORDS + (
        FUNC_KEYWORD, "it", "end", "}", "if", "unless", "=begin"))
    nesting = None
    _filter_global = False

    def __init__(self, context):
        super(RubylikeStateMachine, self).__init__(context)
        self.loop_br_count = 0
        self.loop_keyword = None

    def track_nesting_depth(self, nesting):
        self.nesting = nesting
        # A configured parser can act on other tokens too.
        self._filter_global = type(self) is RubylikeStateMachine and (
            self.FUNC_KEYWORD, self.BLOCK_KEYWORDS, self.LOOP_KEYWORDS) == self._DEFAULT_KEYWORDS
        # Built-in and custom states go to `self._state_global` and
        # `self._if`. Replace them here, so that a parser without depth has
        # no extra step.
        starts_global = self._state == self._state_global
        self.saved_state = self._state_global = self._global_with_nesting
        if starts_global:
            self._state = self._state_global
        self._if = self._if_with_nesting

    def _global_with_nesting(self, token):
        if self.context.newline or token in self.nesting.tokens:
            self.nesting.read(self, token)
        if not self._filter_global or token in self._STATE_TOKENS:
            self.__class__._state_global(self, token)

    def _state_global(self, token):
        # A keyword that the reader marks as a method name, `m.end(0)`,
        # changes no state.
        if token in ("end", "}"):
            if not getattr(token, 'is_member_name', False):
                self.statemachine_return()
        elif token == self.FUNC_KEYWORD:
            if not getattr(token, 'is_member_name', False):
                self.next(self._def)
        elif token == 'it':
            # An RSpec example starts a line or a block: `context { it "x" do`.
            if not getattr(token, 'is_member_name', False) and (
                    self.is_newline() or self.last_token is None):
                self._state = self._it
        elif token in self.BLOCK_KEYWORDS and self.last_token != ".":
            self.sub_state(self._block(token))
        elif token in self.LOOP_KEYWORDS:
            if not getattr(token, 'is_member_name', False) and \
                    not self.follows_value():
                self.loop_keyword = token
                self.next(self._for_while)
        elif token in ("if", "unless"):
            if getattr(token, 'is_member_name', False):
                pass
            elif self.follows_value():
                self.next(self._if)
            else:
                self.sub_state(self._block(token))
        elif token == "=begin":
            self.sub_state(state_embedded_doc)

    def _block(self, opener):
        state = self.statemachine_clone()
        if self.nesting:
            state.track_nesting_depth(self.nesting.block(self.context.current_function, opener))
        return state

    def statemachine_before_return(self):
        if self.nesting:
            self.nesting.finish()

    def starts_statement(self, token):
        return token in STATEMENT_BOUNDARIES or (
            self.context.newline and self.last_token is not None
            and _ends_value(self.last_token) and token not in ('.', '&', ')', ']', '}'))

    def is_newline(self):
        return self.context.newline or self.last_token == ";"

    def follows_value(self):
        """After a value, `x if c` and `x while c` are modifiers that open
        no block.  At the start of a statement, or after an operator or a
        word such as `then`, they start a block: `x = if c`."""
        last = self.last_token
        return last is not None and not self.is_newline() and \
            _ends_value(last)

    def _if(self, token):
        # A modifier `if` waits for a `then` (Lua) until the line ends.  An
        # `end` or `}` that it did not open ends a block or a function:
        # `do |x| return x if x end`.
        is_name = getattr(token, 'is_member_name', False)
        closes = token in ("end", "}") and not is_name
        if self.is_newline() or closes and not self.br_count:
            self.br_count = 0
            self.next(self._state_global, token)
        elif is_name:
            pass
        elif token == "then":
            self.next(self._state_global)
            self.sub_state(self._block(token))
        elif token == "do" and not self.br_count:
            self.next(self._modifier_do)
        elif token in ("{", "${", "do", "begin", self.FUNC_KEYWORD):
            if token == "do" and self.nesting:
                self.nesting.block(self.context.current_function, "do").finish()
            self.br_count += 1
        elif closes:
            self.br_count -= 1

    def _modifier_do(self, token):
        # `return if jobs.any? do |job|` opens a block that goes on over
        # lines.  One without parameters can end on this line: its `end`
        # belongs to the condition.
        if self.is_newline() or token in ("|", "||", ";"):
            self.next(self._state_global)
            self.sub_state(self._block("do"), token=token)
        else:
            if self.nesting:
                self.nesting.block(self.context.current_function, "do").finish()
            self.br_count += 1
            self.next(self._if, token)

    def _if_with_nesting(self, token):
        self.__class__._if(self, token)
        # A token that ends the modifier is for the next state to read.
        # A `;` in a block of the condition only separates that block.
        if self._state == self._if and (
                token in MODIFIER_TOKENS or token == ";" and not self.br_count):
            if token in CONDITIONS and token != '?' and not self.follows_value():
                self.nesting.condition(token)
            else:
                self.nesting.read(self, token)

    def _for_while(self, token):
        self._loop_head(token, self._state_global, None)

    def _loop_head(self, token, state, callback):
        """The loop body starts after `do`, or with the first token of the
        next line.  A bracket or a block in the condition goes on over
        lines: `while jobs.any? { |job|`."""
        if not self.loop_br_count:
            if token == "do" and \
                    not getattr(token, 'is_member_name', False):
                self.next(state)
                self.sub_state(self._block(self.loop_keyword), callback)
                return
            if self.is_newline():
                self.next(state)
                self.sub_state(self._block(self.loop_keyword), callback, token)
                return
        if token in CONDITIONS and self.nesting:
            self.nesting.condition(token, self.loop_keyword)
        if token in ("(", "[", "${") or (
                token == "{" and self.last_token != ")"):
            self.loop_br_count += 1
        elif token in (")", "]", "}") and self.loop_br_count:
            self.loop_br_count -= 1


class RubylikeReader(CodeReader, ScriptLanguageMixIn):
    # pylint: disable=R0903

    # Adjacent `else if` starts a nested conditional with its own `end`.
    else_if_continues_chain = False

    # Separated condition categories
    _control_flow_keywords = {'if', 'elsif', 'elseif', 'until', 'for', 'while',
                              'rescue', 'ensure', 'when'}
    _logical_operators = {'and', 'or', '||', '&&'}  # Both word and symbol forms
    _case_keywords = set()  # Ruby uses 'when' for case expressions
    _ternary_operators = {'?'}

    def __init__(self, context):
        super(RubylikeReader, self).__init__(context)
        self.parallel_states = [RubylikeStateMachine(context)]

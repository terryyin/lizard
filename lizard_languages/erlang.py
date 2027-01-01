"""
Language parser for erlang
"""

import re
from lizard_languages.code_reader import CodeReader, CodeStateMachine
from lizard_languages.pygments_fragments import join_fragments, \
    lex_keeping_newlines


def _join_floats(tokens):
    """Pygments splits `1.5` into three tokens, but its dot ends no function."""
    joined = []
    for token in tokens:
        if len(joined) > 1 and joined[-1] == '.' and token[0].isdigit():
            joined[-2:] = [joined[-2] + '.' + token]
        else:
            joined.append(token)
    return joined


class ErlangReader(CodeReader):
    # pylint: disable=R0903

    ext = ['erl', 'hrl', 'es', 'escript']
    language_names = ['erlang']

    # Separated condition categories
    _control_flow_keywords = {'if', 'catch', 'when'}  # when is used in guards
    _logical_operators = {'and', 'or', 'not', 'andalso', 'orelse'}
    _case_keywords = {'case'}
    # Note: '?' in Erlang is a macro expansion operator (e.g., ?MODULE, ?EMPTY_NODE)
    # Unlike C-style ternary, it's for compile-time macro substitution
    # Included in ternary_operators because macro usage adds to code complexity
    _ternary_operators = {'?'}

    def __init__(self, context):
        super(ErlangReader, self).__init__(context)
        self.parallel_states = [ErlangStates(context)]

    @staticmethod
    def get_comment_from_token(token):
        if token.startswith("%"):
            return token.lstrip("%")

    @staticmethod
    def generate_tokens(source_code, addition='', token_class=None):
        return iter(_join_floats(
            join_fragments(lex_keeping_newlines(source_code, 'erlang'))))


class ErlangStates(CodeStateMachine):
    # pylint: disable=R0903

    func_name_pattern = re.compile(
        r"[a-zA-Z]+[a-zA-Z0-9_]*|'(?:\\.|[^'\\])*'")

    variable_pattern = re.compile(r"[A-Z_][A-Za-z0-9_@]*$")

    # Each of these is closed by its own `end`.
    block_keywords = frozenset(('begin', 'case', 'if', 'maybe', 'receive', 'try'))

    def __init__(self, context, in_fun=False):
        super(ErlangStates, self).__init__(context)
        self._in_fun = in_fun
        self._open_blocks = 0
        self.punctuated = False
        self._parameter = []
        self._parameter_name = ''
        self._pattern_depth = 0

    def _state_global(self, token):
        if token in self.block_keywords:
            self._open_blocks += 1
        if token == 'end':
            self._end_block()
        elif token == '-':
            self.punctuated = True
        elif self.func_name_pattern.match(token) and not self.punctuated:
            self.context.push_new_function(token)
            self._state = self._state_after_name
        elif token == '.' or token == ';' and not self._open_blocks and not self._in_fun:
            self._open_blocks = 0
            self.statemachine_return()
        else:
            self.punctuated = False

    def _end_block(self):
        self.punctuated = False
        if self._open_blocks:
            self._open_blocks -= 1
        elif self._in_fun:
            self.statemachine_return()

    def _state_after_name(self, token):
        if token == '(':
            self._state = self._state_start_of_params
            self.context.add_to_long_function_name(token)
            self.lbr = 1
            self.rbr = 0
            self._start_parameter()
        elif self.last_token == 'fun' and self.variable_pattern.match(token):
            # A named fun, or the module in `fun M:f/1`.
            self.context.add_to_long_function_name(" " + token)
        else:
            self.func_match_failed(token)

    def _state_start_of_params(self, token):
        if token == ')':
            self.rbr += 1
            if self.lbr == self.rbr:
                self._end_parameter()
                self._state = self._state_end_of_params
                self.context.add_to_long_function_name(" " + token)
                self.punctuated = False
                return
        if token == '(':
            self.lbr += 1
        if token == ',' and self._pattern_depth == 0:
            self._end_parameter()
        else:
            self._read_pattern(token)

    def _read_pattern(self, token):
        """One argument is one pattern, whatever commas its brackets hold."""
        # A map opens with the token `#{`.
        if token[-1] in '([{<' and token[0] not in '"\'$':
            self._pattern_depth += 1
        elif token in (')', ']', '}', '>'):
            self._pattern_depth -= 1
        elif (self._pattern_depth == 0 and not self._parameter_name
              and self.variable_pattern.match(token)
              and self._parameter[-1:] != ['?']):
            self._parameter_name = token
        self._parameter.append(token)

    def _start_parameter(self):
        self._parameter = []
        self._parameter_name = ''
        self._pattern_depth = 0

    def _end_parameter(self):
        if self._parameter:
            self.context.parameter(
                ' '.join(self._parameter), name=self._parameter_name)
        self._start_parameter()

    def _state_end_of_params(self, token):
        if token == 'when':
            self.punctuated = False
            self._state = self._state_guard
        elif token == '-':
            self.punctuated = True
        elif token == '>' and self.punctuated:
            if (len(self.context.stacked_functions) <= 1 or
                    self.context.current_function.name == 'fun'):
                self.next(self._state_func_first_line, token)
        else:
            self.func_match_failed(token)

    def _state_guard(self, token):
        if token == '>' and self.punctuated:
            self.next(self._state_end_of_params, token)
        else:
            self.punctuated = token == '-'

    def _state_func_first_line(self, _):
        body = ErlangStates(
            self.context, in_fun=self.context.current_function.name == 'fun')

        def callback():
            self._state = self._state_global
            self.context.end_of_function()
            if body.last_token == '.':
                # The dot ends the enclosing functions too.
                self.statemachine_return()

        self.sub_state(body, callback)
        self.punctuated = False

    def func_match_failed(self, token):
        self.punctuated = False
        self._state = self._state_global
        curr_cyc_comp = self.context.current_function.cyclomatic_complexity - 1
        if self.context.stacked_functions:
            self.context.current_function = self.context.stacked_functions.pop()
        else:
            self.context.current_function = self.context.global_pseudo_function
        self.context.add_condition(curr_cyc_comp)
        self.next(self._state_global, token)

'''
Language parser for Lua
'''

import re

from .rubylike import RubylikeReader, RubylikeStateMachine
from .token_pattern import compiled_token_pattern, tokens_in_span


_MEMBER_SEPARATORS = frozenset(('.', ':'))


class LuaReader(RubylikeReader):
    # pylint: disable=R0903

    ext = ['lua']
    language_names = ['lua']
    loops = frozenset(('if', 'for', 'while'))
    recursive_member_separators = _MEMBER_SEPARATORS

    _control_flow_keywords = {'if', 'elseif', 'until', 'for', 'while'}

    @staticmethod
    def generate_tokens(source_code, addition='', token_class=None):
        lua_patterns = r"|--(?:\[\[.*?\]\]|[^\n]+)|\[\[.*?\]\]"
        if "[=" in source_code:
            lua_patterns = _leveled_brackets(source_code, addition) + lua_patterns
        # Lua can start with a hash line for the interpreter. Elsewhere,
        # a hash is the length operator.
        if source_code.startswith(("#", "\ufeff#")):
            addition = r"|(?:\A|(?<=\A\ufeff))\#[^\n]*" + addition
        pattern = compiled_token_pattern(
            lua_patterns +
            r"|\-\-.*?$" +
            r"|//" +
            addition)
        return tokens_in_span(
            pattern, source_code, 0, len(source_code), token_class, macros=False)

    def get_comment_from_token(self, token):
        if token.startswith("--"):
            return token

    def __init__(self, context):
        super(LuaReader, self).__init__(context)
        self.parallel_states = [LuaStateMachine(context)]

    def use_reader_nesting(self, metric):
        self.parallel_states[0].nesting_metrics += (metric,)

    def is_recursive_member_call(self):
        context = self.context
        return (getattr(context, 'recursive_member_token', None)
                == context.fileinfo.token_count - 1)


class LuaStateMachine(RubylikeStateMachine):
    FUNC_KEYWORD = 'function'
    PARAMETERS_ON_DEF_LINE = False
    BLOCK_KEYWORDS = ("do", "{", "${")
    LOOP_KEYWORDS = ("while", "for")

    # Only tokens that can change scope need the shared Ruby state.
    _STATE_TOKENS = frozenset(BLOCK_KEYWORDS + LOOP_KEYWORDS + (
        FUNC_KEYWORD, "end", "}", "if", "repeat", "until", "=begin"))
    ends_at_until = False

    def __init__(self, context, nesting_metrics=()):
        super(LuaStateMachine, self).__init__(context)
        self.probable_function_name = None
        self.nesting_metrics = nesting_metrics
        self.nd_depth = self.ns_depth = 0
        self._after_member_name = None
        self._member_root_unresolved = False

    def statemachine_clone(self):
        clone = LuaStateMachine(self.context, self.nesting_metrics)
        clone.nd_depth, clone.ns_depth = self.nd_depth, self.ns_depth
        return clone

    def _state_global(self, token):
        if token == "=":
            self.next(self._assigning)
            return
        if token in _MEMBER_SEPARATORS and self._start_member_name():
            return
        self.probable_function_name = token
        self._member_root_unresolved = False
        if token in self._STATE_TOKENS:
            if token == "do":
                self._open_control_body(counts_for_nd=False)
            elif token == "if":
                self._open_control_body()
            elif token == "repeat":
                self._open_control_body(ends_at_until=True)
            elif token == "until":
                if self.ends_at_until:
                    self.statemachine_return()
            elif token in self.LOOP_KEYWORDS:
                self.next(self._for_while)
            else:
                RubylikeStateMachine._state_global(self, token)

    def _for_while(self, token):
        if token == "do":
            self.next(self._state_global)
            self._open_control_body()
        elif token == self.FUNC_KEYWORD:
            name = self.probable_function_name if self.last_token == "=" else None
            self.sub_state(LuaLoopHeaderFunction(
                self.context, name, self.nesting_metrics))
        elif token == "=":
            self.probable_function_name = self.last_token
        elif token not in _MEMBER_SEPARATORS or not self._start_member_name():
            self.probable_function_name = token
            self._member_root_unresolved = False

    def _open_control_body(self, counts_for_nd=True, ends_at_until=False):
        # A standalone do scopes statements but adds only a structure.
        body = self.statemachine_clone()
        body.ends_at_until = ends_at_until
        function = self.context.current_function
        if counts_for_nd and "max_nesting_depth" in self.nesting_metrics:
            body.nd_depth += 1
            function.max_nesting_depth = max(function.max_nesting_depth, body.nd_depth)
        if "max_nested_structures" in self.nesting_metrics:
            body.ns_depth += 1
            function.max_nested_structures = max(function.max_nested_structures, body.ns_depth)
        self.sub_state(body)

    def _def_body(self, token):
        body = LuaStateMachine(self.context, self.nesting_metrics)
        self.sub_state(body, self._end_def, token)

    def _start_member_name(self):
        previous = self.last_token
        if previous is None:
            return False
        # A call can take a string or table argument without parentheses.
        if previous in (')', ']', '}') or previous.startswith(('"', "'", '[[', '[=')):
            self.probable_function_name = None
            self._member_root_unresolved = True
        elif not previous.isidentifier():
            return False
        self._after_member_name = self._state
        self.next(self._member_name)
        return True

    def _member_name(self, token):
        after = self._after_member_name
        if token.isidentifier():
            path = self.probable_function_name
            self.probable_function_name = path + "." + token if path is not None else token
            context = self.context
            function = context.current_function
            if (not self._member_root_unresolved
                    and self.probable_function_name == function.name
                    and not getattr(function, 'lua_member_root_unresolved', False)
                    and function.name.partition('.')[0] not in function.parameters):
                # The cognitive counter checks the path at the next token.
                context.recursive_member_token = context.fileinfo.token_count
            self.next(after)
        else:
            self.next(after, token)

    def _assigning(self, token):
        if token == self.FUNC_KEYWORD:
            self._state = self._anonymous_def
            return
        # The caller records this token after the state runs.
        self._state = self._state_global
        self._state(token)

    def _def_parameters(self, token):
        if token != ")":
            self.context.parameter(token)
            return
        self.context.add_to_long_function_name(" " + token)
        self.next(self._def_body)

    def _anonymous_def(self, token):
        if token != '(':
            self.next(self._def, token)
            return
        self.context.push_new_function(self.probable_function_name)
        if self._member_root_unresolved:
            self.context.current_function.lua_member_root_unresolved = True
        self.next(self._def_parameters)


class LuaLoopHeaderFunction(LuaStateMachine):
    """Read one function and return to its loop header."""

    def __init__(self, context, name, nesting_metrics):
        super().__init__(context, nesting_metrics)
        self.probable_function_name = name
        self.next(self._anonymous_def if name is not None else self._def)

    def _end_def(self):
        self.context.end_of_function()
        self.statemachine_return()


def _leveled_brackets(source_code, addition):
    if not addition:
        return r"|(?:--\[=|\[=)(?P<lua_level>=*)\[.*?\]=(?P=lua_level)\]"
    # Use literal levels so Lua's pattern cannot renumber caller captures.
    levels = sorted(set(re.findall(r"(?=\[(=+)\[)", source_code)))
    return "".join(rf"|(?:--)?\[{level}\[.*?\]{level}\]" for level in levels)

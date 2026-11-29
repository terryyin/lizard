"""
This extension counts nested control structures within a function.

The extension is implemented with C++ and Python in mind,
but it is expected to work with other languages supported by Lizard
with its language reader implementing 'nesting_level' metric for tokens.

The code borrows heavily from implementation of Nesting Depth extension
originally written by Mehrdad Meh and Terry Yin.
"""

from lizard import FunctionInfo
from lizard_ext.lizardnd import patch_append_method
from lizard_languages.code_reader import CodeStateMachine
from .extension_base import ExtensionBase


DEFAULT_NS_THRESHOLD = 3


class LizardExtension(ExtensionBase):  # pylint: disable=R0903
    """The intent of the code is to detect control structures as entities.

    The implementation relies on nesting level metric for tokens
    provided by language readers.
    If the following contract for the nesting level metric does not hold,
    this implementation of nested structure counting is invalid.

    If a control structure has started its block (e.g., '{'),
    and its level is **less** than the next structure,
    the next structure is nested.

    If a control structure has *not* started its block,
    and its level is **no more** than the next structure,
    the next structure is nested (compound statement).

    If a control structure level is **higher** than the next structure,
    it is considered closed.

    If a control structure has started its block,
    and its level is **equal** to the next structure,
    it is considered closed.

    The level of any non-structure tokens is treated
    with the same logic as for the next structures
    for control block **starting** and **closing** purposes.
    """

    FUNCTION_INFO = {"max_nested_structures": {"caption": "  NS  "}}

    structures = set(['if', 'else', 'elif', 'for', 'foreach', 'while',
                      'do', 'try', 'catch', 'switch', 'finally',
                      'except', 'with'])
    matching_structures = set(['else', 'elif', 'catch', 'finally'])

    @staticmethod
    def set_args(parser):
        parser.add_argument(
            "--NS",
            help='''Threshold for the number of nested control structures.
            The default value is %d.
            ''' % DEFAULT_NS_THRESHOLD,
            type=int,
            dest="NS",
            default=DEFAULT_NS_THRESHOLD)

    def __init__(self):
        super(LizardExtension, self).__init__(None)
        self.structure_piles = [0]  # Invariant: must always have at least one element
        self._set_structure_keywords(self.structures)

    def __call__(self, tokens, reader=None):
        languages = getattr(reader, 'language_names', ())
        if 'python' in languages:
            return self._indented_structures(tokens, reader)
        if hasattr(reader, 'implied_semicolons'):
            return self._unterminated_statements(tokens, reader)
        if 'php' in languages:
            return _PHPNestedStructures()._read_tokens(tokens, reader)
        return super(LizardExtension, self).__call__(tokens, reader)

    def _start_file(self, reader):
        super(LizardExtension, self)._start_file(reader)
        self.structure_piles = [0]
        structures = getattr(reader, 'nested_structure_keywords', self.structures)
        if structures is not self._structure_keywords:
            self._set_structure_keywords(structures)

    def _set_structure_keywords(self, structures):
        self._structure_keywords = structures
        self._matching_structure_keywords = self.matching_structures & structures
        # The tokens that _state_global reads; it skips the others.
        self._global_tokens = frozenset(structures) | frozenset((
            '{', ';', '}', 'else', '.', '?.'))

    def _unterminated_statements(self, tokens, reader):
        """JavaScript ends a statement without a ';' too: read a ';'
        where the reader finds such an end."""
        self._start_file(reader)
        tokens, implied_semicolons = reader.implied_semicolons(tokens)
        return self._read_with_implied_semicolons(tokens, implied_semicolons)

    def _read_with_implied_semicolons(self, tokens, implied_semicolons):
        for token in tokens:
            if implied_semicolons.before_token:
                self._state(';')
            self._state(token)
            yield token

    def _indented_structures(self, tokens, reader):
        """Python has no braces: a structure is a statement that starts a
        line, and its depth comes from the indentation, which the Python
        reader keeps as the nesting level of the context.

        For each function, the levels of the structures still open are kept
        in a list: a structure closes the open ones at its level or deeper.
        Structures inside brackets (comprehensions) or after the start of a
        statement (ternary 'x if c else y') are not structures here."""
        self.context = reader.context
        open_levels = {}
        brackets = 0
        last_line = None
        statement_start = True
        for token in tokens:
            line = self.context.current_line
            if line != last_line and brackets == 0:
                statement_start = True
            last_line = line
            if not hasattr(self.context.current_function,
                           "max_nested_structures"):
                self.context.current_function.max_nested_structures = 0
            if statement_start and token == 'async':
                yield token
                continue
            if statement_start and (
                    token in self.structures or
                    (token == 'match' and
                     getattr(reader, '_keyword_match', False))):
                self._open_indented_structure(open_levels)
            if token in ('(', '[', '{'):
                brackets += 1
            elif token in (')', ']', '}'):
                brackets = max(brackets - 1, 0)
            statement_start = False
            yield token

    def _open_indented_structure(self, open_levels):
        function = self.context.current_function
        level = self.context.current_nesting_level
        levels = open_levels.setdefault(id(function), [])
        while levels and levels[-1] >= level:
            levels.pop()
        levels.append(level)
        if function.max_nested_structures < len(levels):
            function.max_nested_structures = len(levels)

    def _push_scope(self):
        """Push a new scope level. Safe to call anytime."""
        self.structure_piles.append(0)

    def _pop_scope(self):
        """Pop a scope level. Maintains invariant of at least one element."""
        if len(self.structure_piles) > 1:
            self.structure_piles.pop()

    def _increment_current_scope(self):
        """Increment structure count in current scope. Safe even if piles corrupted."""
        if not self.structure_piles:
            self.structure_piles = [0]  # Restore invariant
        self.structure_piles[-1] += 1

    def _reset_or_decrement_current_scope(self, decrement=False):
        """Reset or decrement current scope counter. Safe even if piles corrupted."""
        if not self.structure_piles:
            self.structure_piles = [0]  # Restore invariant
            return
        if decrement:
            self.structure_piles[-1] -= 1
        else:
            self.structure_piles[-1] = 0

    def pile_up_within_block(self):
        self._increment_current_scope()
        cur_level = sum(self.structure_piles)
        # Is there a path around _state_global?
        if not hasattr(self.context.current_function, "max_nested_structures"):
            self.context.current_function.max_nested_structures = 0
        if self.context.current_function.max_nested_structures < cur_level:
            self.context.current_function.max_nested_structures = cur_level

    def _state_global(self, token):
        if token not in self._global_tokens:
            return
        # Necessary to prevent functions without nested blocks to fail
        if not hasattr(self.context.current_function, "max_nested_structures"):
            self.context.current_function.max_nested_structures = 0
        if token == '{':
            self._push_scope()
        elif token in ';}':
            if token == '}':
                self._pop_scope()
            self._state = self._block_ending
        elif token in self._structure_keywords:
            if getattr(token, 'is_member_name', False):
                pass                    # member/method name like catch or if
            elif token == 'else':
                self._state = self._after_else
            else:
                self._state = self._in_structure_head
        elif token in ('.', '?.'):
            self._state = self._member_name

    def _member_name(self, token):
        """A member named like a structure, promise.catch(f), is not one."""
        self._state = self._state_global
        if token not in self._structure_keywords:
            self._state(token)

    def _after_else(self, token):
        """An `else if` continues its chain as one structure."""
        self._state = self._in_structure_head
        if token != 'if':
            self._state(token)

    @CodeStateMachine.read_inside_brackets_then("()")
    def _in_structure_head(self, token):
        self.pile_up_within_block()
        self._state = self._state_global
        self._state(token)

    def _block_ending(self, token):
        # `} finally(e) {` in a class starts a method, not a clause.
        decrement = (token in self._matching_structure_keywords
                     and not getattr(token, 'is_member_name', False))
        self._reset_or_decrement_current_scope(decrement=decrement)
        self._state = self._state_global
        self._state(token)


class _PHPNestedStructures(LizardExtension):
    """Track which PHP if owns a continuation, including colon bodies."""

    _ALTERNATIVE_HEADS = frozenset(('if', 'for', 'foreach', 'while', 'switch'))
    _ALTERNATIVE_ENDS = {
        'endif': 'if', 'endfor': 'for', 'endforeach': 'foreach',
        'endwhile': 'while', 'endswitch': 'switch',
    }
    _BRANCH_KEYWORDS = _ALTERNATIVE_HEADS | _ALTERNATIVE_ENDS.keys() | {'elseif', 'else'}
    _BRANCH_INITIALS = frozenset(
        initial for word in _BRANCH_KEYWORDS for initial in (word[0], word[0].upper()))
    _BEFORE_NAME = frozenset(('->', '?->', '::', 'function', '(', ','))

    def _read_tokens(self, tokens, reader):
        self._start_file(reader)
        branch_initials = self._BRANCH_INITIALS
        branch_keywords = self._BRANCH_KEYWORDS
        for token in tokens:
            token_for_metric = token
            if token[:1] in branch_initials:
                word = token.lower()
                if word in branch_keywords and not getattr(token, 'is_member_name', False):
                    if word in ('else', 'elseif') and self._previous in self._BEFORE_NAME:
                        token_for_metric = ''
                    else:
                        token_for_metric = word
            self._state(token_for_metric)
            self._previous = token
            yield token

    def _start_file(self, reader):
        super()._start_file(reader)
        self._php_global_tokens = self._global_tokens | self._BRANCH_KEYWORDS
        self._if_levels = [[]]
        self._alternate = [None]
        self._function = self.context.global_pseudo_function
        self._function_scopes = {self._function: 0}
        self._scope_start = 0
        self._previous = None

    def _remember_function_scope(self, function):
        # Record the first depth before it can change, or before counting.
        # A suspended function can also start at this depth.
        if function is not self._function:
            self._function = function
            depth = len(self.structure_piles)
            for enclosing in self.context.stacked_functions:
                self._function_scopes.setdefault(enclosing, depth)
            self._scope_start = self._function_scopes.setdefault(function, depth)

    def _state_global(self, token):
        if token not in self._php_global_tokens:
            return
        if token in ('else', 'elseif') and not getattr(token, 'is_member_name', False):
            if self._continue_if(token):
                return
        elif token in self._ALTERNATIVE_HEADS and not getattr(token, 'is_member_name', False):
            self._php_head_kind = token
            self._state = self._expect_php_condition
            return
        elif token in self._ALTERNATIVE_ENDS and self._alternate[-1] == self._ALTERNATIVE_ENDS[token]:
            super()._state_global('}')
            return
        super()._state_global(token)

    def _continue_if(self, token):
        if not self._if_levels[-1] and self._alternate[-1] == 'if':
            self._pop_scope()
        levels = self._if_levels[-1]
        if not levels:
            return False
        self.structure_piles[-1] = levels[-1]
        if token == 'else':
            levels.pop()
        self._php_head_kind = token
        self._state = self._php_else_body if token == 'else' else self._expect_php_condition
        return True

    def _php_else_body(self, token):
        if token == 'if':
            self._if_levels[-1].append(self.structure_piles[-1])
            self._php_head_kind = 'elseif'
            self._state = self._expect_php_condition
        else:
            self._php_body(token)

    def _expect_php_condition(self, token):
        if token == '(':
            self._state = self._php_condition
        else:
            self._state = self._state_global
        self._state(token)

    @CodeStateMachine.read_inside_brackets_then("()")
    def _php_condition(self, _):
        self._state = self._php_body

    def _php_body(self, token):
        kind = self._php_head_kind
        if kind == 'if':
            self._if_levels[-1].append(self.structure_piles[-1])
        self.pile_up_within_block()
        self._state = self._state_global
        if token == ':':
            self._push_scope()
            self._alternate[-1] = 'if' if kind in ('else', 'elseif') else kind
        else:
            self._state(token)

    def _push_scope(self):
        self._remember_function_scope(self.context.current_function)
        super()._push_scope()
        self._if_levels.append([])
        self._alternate.append(None)

    def _pop_scope(self):
        if len(self.structure_piles) > 1:
            self._remember_function_scope(self.context.current_function)
            self._if_levels.pop()
            self._alternate.pop()
        super()._pop_scope()

    def _block_ending(self, token):
        if token in ('elseif', 'else'):
            if not getattr(token, 'is_member_name', False) and self._continue_if(token):
                return
        elif token != ';' or self._previous != '}':
            # A braced expression in an unbraced body can end with '};'.
            self._if_levels[-1].clear()
        super()._block_ending(token)

    def pile_up_within_block(self):
        self._increment_current_scope()
        function = self.context.current_function
        self._remember_function_scope(function)
        level = sum(self.structure_piles[self._scope_start:])
        function.max_nested_structures = max(getattr(function, 'max_nested_structures', 0), level)


def _init_nested_structure_data(self, *_):
    self.max_nested_structures = 0


patch_append_method(_init_nested_structure_data, FunctionInfo, "__init__")

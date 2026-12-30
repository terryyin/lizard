'''
Language parser for Perl
'''

import re
from itertools import compress

from .code_reader import CodeReader, MemberName
from .perl_states import PerlStates
from .script_language import ScriptLanguageMixIn
from .perl_tokens import NAME_PREFIXES, perl_tokens


_DOCUMENTATION = (
    r"^=[A-Za-z]\w*\b.*?(?:^=cut\b[^\n]*|\Z)"
    r"|^[ \t]*__(?:DATA|END)__\b.*\Z"
)
# Control words that the nesting extensions do not know.
_BRANCH_WORDS = frozenset(('unless', 'until', 'elsif'))
_CLOSING = {'(': ')', '[': ']', '{': '}'}
_BRACKETS_AND_BRANCH_WORDS = _BRANCH_WORDS.union(_CLOSING, _CLOSING.values())
_ATTRIBUTE = 'attribute'
# A hash key or a label ends with one of these. A condition never starts with `;`.
_AFTER_NAME = frozenset(('=>', '}', ':', ';'))
_SIGILS = NAME_PREFIXES - frozenset(('->', '::')) | frozenset('*')
# The last characters of variables such as `$@` and `@*`.
_VARIABLES = tuple('$@%&*')
# These can declare `until`.
_DECLARATIONS = frozenset(('sub', 'method', 'package', 'class', 'use', 'no', 'my', 'our', 'state'))
# After one of these, `%` and `&` start a variable or a call. Elsewhere they can be operators.
_BEFORE_TERM = frozenset(('\\', '(', ',', '=', 'return'))
# No modifier follows an operator, so the tokens before the word hide a name.
_OPERATOR = re.compile(r"(?!(?:[;,:(){}\[\]]|\+\+|--|/.+/)$)[^\w$'\"`]+$")


class _UnclearWord(str):
    """A name or a control word: `$total % * until + 1` or `return % * until $ready`.
    It is a decision, but adds no nesting."""

    adds_no_nesting = True


class PerlCommentsMixin(object):
    @staticmethod
    def get_comment_from_token(token):
        if token.startswith('#'):
            return token  # Return the entire comment including #
        return None


class PerlReader(CodeReader, ScriptLanguageMixIn):
    # pylint: disable=R0903

    ext = ['pl', 'pm']
    language_names = ['perl']

    # Separated condition categories
    _control_flow_keywords = {'if', 'elsif', 'unless', 'while', 'until', 'for',
                              'foreach', 'when', 'given', 'default', 'do'}
    _logical_operators = {'&&', '||', 'and', 'or'}
    _case_keywords = set()
    _ternary_operators = {'?', ':'}  # Both parts of ternary operator
    # `$obj->and()` / `Package::and()` name a member, not a decision.
    _BEFORE_MEMBER_NAME = frozenset(('->', '::'))

    else_if_prefixes = ('}',)
    # Nesting depth: the default words and those of Perl. `is_else_if` handles `elsif`.
    loops = frozenset((
        'if', 'for', 'foreach', 'while', 'catch', 'case', 'try', '?', 'unless', 'until'))
    # Nested structures: the default words and those of Perl.
    nested_structure_keywords = _BRANCH_WORDS.union((
        'if', 'else', 'elif', 'for', 'foreach', 'while', 'do', 'try', 'catch',
        'switch', 'finally', 'except', 'with'))
    # Read a block in the condition of these words. The extension skips one in `if (..)`.
    block_head_keywords = _BRANCH_WORDS
    nested_functions_own_structures = True
    statements_outside_functions = True

    @staticmethod
    def is_else_if(word):
        return word == 'elsif'

    def __init__(self, context):
        super(PerlReader, self).__init__(context)
        self.parallel_states = [PerlStates(context)]

    def handle_nesting_boundary(self, token):
        """A `}` ends a modifier as a `;` does: `{ return unless $ready }`."""
        if getattr(token, 'adds_no_nesting', False):
            return True
        # Each function has its own modifier: `return unless any(sub { $_ > 5 }, @late)`.
        function = self.context.current_function
        if token in ('{', '}', ';'):
            if token == '{':
                self._block_parentheses(function)[len(function.block_levels)] = function.condition_depth
            elif getattr(function, 'in_modifier', False) and self._ends_modifier(function):
                self.context.end_statement()
            function.in_modifier = False
        elif token in self.nested_structure_keywords and not getattr(token, 'is_member_name', False):
            function.in_modifier = True
        return False

    def _ends_modifier(self, function):
        depth = function.condition_depth
        levels = function.block_levels
        if depth != self._block_parentheses(function).get(len(levels) - 1, 0):
            return False  # A `;` in `for (my $i = 0; ...)`.
        # The block in `for (map { $_ if $ready } @parcels)` took the level of the loop.
        return not (depth and levels and levels[-1])

    @staticmethod
    def _block_parentheses(function):
        """The number of open parentheses around each block."""
        if not hasattr(function, 'block_parentheses'):
            function.block_parentheses = {}
        return function.block_parentheses

    def preprocess(self, tokens):
        # The default tokenizer already keeps each comment together.
        tokens = list(tokens)
        if '#' in tokens:
            tokens = self._merge_split_comments(tokens)
        self._mark_branch_word_names(tokens)
        return self.mark_member_names(tokens, self._BEFORE_MEMBER_NAME)

    @classmethod
    def _mark_branch_word_names(cls, tokens):
        """`$until`, `$options{until}`, `until => 5`, `until:` and `until::next` are names."""
        if _BRANCH_WORDS.isdisjoint(tokens):
            return
        brackets = []  # What closes each open bracket.
        for index in compress(range(len(tokens)), map(_BRACKETS_AND_BRANCH_WORDS.__contains__, tokens)):
            if tokens[index] not in _BRANCH_WORDS:
                cls._track_bracket(tokens, index, brackets)
                continue
            after = cls._next_code(tokens, range(index + 1, len(tokens)))[0]
            if (after in _AFTER_NAME
                    or (after in ('[', '{')  # `${until[0]}`
                        and cls._next_code(tokens, range(index - 1, -1, -1))[0] == '{')
                    or tokens[index + 1:index + 2] == ['::']):  # `until ::next()` calls main::next.
                tokens[index] = MemberName(tokens[index])
            else:
                tokens[index] = cls._after_name_prefix(tokens, index)
                # Perl permits no modifier in `(..)` or `[..]`, except in a block.
                is_data = brackets and brackets[-1] != '}' or tokens[index] == 'elsif' and after != '('
                if is_data and not isinstance(tokens[index], MemberName):
                    tokens[index] = _UnclearWord(tokens[index])

    @classmethod
    def _track_bracket(cls, tokens, index, brackets):
        token = tokens[index]
        if brackets and brackets[-1] == _ATTRIBUTE:
            # Only parentheses count in the text of an attribute.
            if token == '(':
                brackets.append(_ATTRIBUTE)
            elif token == ')' and tokens[index - 1] != '\\':
                brackets.pop()
        elif token in _CLOSING:
            is_attribute = token == '(' and cls._is_attribute(tokens, index)
            brackets.append(_ATTRIBUTE if is_attribute else _CLOSING[token])
        else:
            while brackets and brackets.pop() != token:
                pass

    @staticmethod
    def _is_attribute(tokens, index):
        """`my $parcel :Weight(5)`, but not `$express ? 5 : pick(@parcels)`"""
        depth, has_colon = 0, False
        for position in range(index - 1, -1, -1):
            token = tokens[position]
            if token in ('(', ')'):
                depth += 1 if token == ')' else -1
                if depth < 0:
                    break
            elif depth or token.isspace() or token.startswith('#'):
                continue
            elif token == ':':
                has_colon = True
            elif has_colon and token in _DECLARATIONS and tokens[position - 1] not in _SIGILS:
                return True
            elif token not in _SIGILS and token not in ('::', "'", '\\') and not token.isidentifier():
                break
        return False

    @classmethod
    def _after_name_prefix(cls, tokens, index):
        word = tokens[index]
        before, position = cls._next_code(tokens, range(index - 1, -1, -1))
        earlier, start = cls._next_code(tokens, range(position - 1, -1, -1))
        first = cls._next_code(tokens, range(start - 1, -1, -1))[0]
        before, earlier = before or '', earlier or ''
        touches = position == index - 1
        joined = start == position - 1  # `$$` and `$my`, but not `$ $` and `$$ my`
        if before == '->' or before in _SIGILS and touches and (before == '$' or not earlier.endswith(_VARIABLES)):
            return MemberName(word)  # `@until` or `@$until`, but not `@@until`
        if word == 'elsif':
            return word if before == '}' else _UnclearWord(word)
        if before == '*':  # `$list->@* until $ready`
            is_control_word = earlier in _SIGILS and first == '->'
        elif before in _SIGILS:
            # `$$ until $ready` reads the process ID. `$$ $ until` has a variable.
            is_control_word = before == earlier == '$' and joined and first != '$'
        elif before in _DECLARATIONS:  # `$state until $ready`
            is_control_word = (joined and (earlier in ('$', '@') or earlier in _SIGILS and first in _BEFORE_TERM)
                               or earlier == '->' and first not in _SIGILS)
        else:  # `$main'until`, `$::until`, `$$@until` or `new until'next`
            is_control_word = (not _OPERATOR.match(before) and before.lstrip('*0123456789') not in _DECLARATIONS
                               and not (earlier == '$' and not re.match(r'\w', before))
                               and not (touches and before.endswith(("'", ':')))
                               and not ''.join(tokens[index + 1:index + 2]).startswith("'"))
        return word if is_control_word else _UnclearWord(word)

    @staticmethod
    def _next_code(tokens, positions):
        """The first token that is no space or comment, with its position."""
        return next(((tokens[position], position) for position in positions
                     if not tokens[position].isspace() and not tokens[position].startswith('#')), (None, -1))

    @staticmethod
    def _merge_split_comments(tokens):
        comment = None
        merged = []
        for token in tokens:
            if comment is not None:
                if token == '\n':
                    merged.append(comment)
                    comment = None
                    merged.append(token)
                else:
                    comment += token
            elif token == '#':
                comment = token
            else:
                merged.append(token)
        if comment is not None:
            merged.append(comment)
        return merged

    def _state(self, token):
        current_state = self.parallel_states[-1]
        if token == '\n':
            return
        return current_state.state(token)

    @staticmethod
    def get_comment_from_token(token):
        if token.startswith('#'):
            # For forgiveness comments, return the entire comment
            stripped = token.lstrip('#').strip()
            if stripped.startswith('lizard forgives') or stripped.startswith('#lizard forgives'):
                return '#' + stripped.lstrip('#')  # Keep the metric list
            return stripped  # Return the stripped comment for other case
        return None

    @staticmethod
    def generate_tokens(source_code, addition='', token_class=None):
        return perl_tokens(source_code, addition, token_class, _DOCUMENTATION)

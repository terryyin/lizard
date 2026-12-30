'''
Language parser for Perl
'''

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
# A hash key or a label ends with one of these. A condition never starts with `;`.
_AFTER_NAME = frozenset(('=>', '}', ':', ';'))
# In `$main'until`, the `'` is an old form of `::`.
_BEFORE_NAME = frozenset(('sub', 'package', 'use', 'no', 'my', 'our', "'"))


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
        """`$until`, `$options{until}`, `until => 5`, `until:`, `until::next` and `sub until` are names."""
        for index in compress(range(len(tokens)), map(_BRANCH_WORDS.__contains__, tokens)):
            if (cls._next_code(tokens, range(index + 1, len(tokens)))[0] in _AFTER_NAME
                    or tokens[index + 1:index + 2] == ['::']  # `until ::next()` calls main::next.
                    or cls._follows_name_prefix(tokens, index)):
                tokens[index] = MemberName(tokens[index])

    @classmethod
    def _follows_name_prefix(cls, tokens, index):
        before, position = cls._next_code(tokens, range(index - 1, -1, -1))
        if before == '*':
            return cls._is_glob(tokens, position)
        if before == ':':
            return tokens[max(index - 2, 0):index] == ['$:', ':']  # `$::until`
        if before not in _BEFORE_NAME and before not in NAME_PREFIXES:
            return False
        earlier = cls._next_code(tokens, range(position - 1, -1, -1))[0]
        if before in _BEFORE_NAME:
            return earlier not in NAME_PREFIXES
        # A space keeps the process ID in `$$ unless $ready` apart.
        return before != '$' or earlier != '$' or position == index - 1

    @classmethod
    def _is_glob(cls, tokens, star):
        """`* until` is a glob, but `%*` is a variable and `$list->@*` is a dereference."""
        sigil = tokens[star - 1] if star else None
        if sigil == '&':  # `$mask &* until` has an operator and a glob.
            return cls._next_code(tokens, range(star - 2, -1, -1))[0] != '->'
        return sigil not in NAME_PREFIXES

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

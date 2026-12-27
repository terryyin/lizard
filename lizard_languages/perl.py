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
# A hash key or a label ends with one of these.
_AFTER_NAME = frozenset(('=>', '}', ':'))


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
    nested_functions_own_structures = True
    statements_outside_functions = True
    _in_modifier = False

    @staticmethod
    def is_else_if(word):
        return word == 'elsif'

    def __init__(self, context):
        super(PerlReader, self).__init__(context)
        self.parallel_states = [PerlStates(context)]

    def handle_nesting_boundary(self, token):
        """A `}` ends a modifier as a `;` does: `{ return unless $ready }`."""
        if token in ('{', '}', ';'):
            if token == '}' and self._in_modifier and self.context.get_condition_depth() == 0:
                self.context.end_statement()
            self._in_modifier = False
        elif token in self.nested_structure_keywords and not getattr(token, 'is_member_name', False):
            self._in_modifier = True
        return False

    def preprocess(self, tokens):
        # The default tokenizer already keeps each comment together.
        tokens = list(tokens)
        if '#' in tokens:
            tokens = self._merge_split_comments(tokens)
        self._mark_branch_word_names(tokens)
        return self.mark_member_names(tokens, self._BEFORE_MEMBER_NAME)

    @classmethod
    def _mark_branch_word_names(cls, tokens):
        """`$until`, `$options{until}`, `until => 5`, `until:` and `sub until` are names."""
        for index in compress(range(len(tokens)), map(_BRANCH_WORDS.__contains__, tokens)):
            if (cls._next_code(tokens, range(index + 1, len(tokens)))[0] in _AFTER_NAME
                    or cls._follows_name_prefix(tokens, index)):
                tokens[index] = MemberName(tokens[index])

    @classmethod
    def _follows_name_prefix(cls, tokens, index):
        before, position = cls._next_code(tokens, range(index - 1, -1, -1))
        if before != 'sub' and before not in NAME_PREFIXES:
            return False
        earlier = cls._next_code(tokens, range(position - 1, -1, -1))[0]
        if before == 'sub':
            return earlier not in NAME_PREFIXES
        # A space keeps the process ID in `$$ unless $ready` apart.
        return before != '$' or earlier != '$' or position == index - 1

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

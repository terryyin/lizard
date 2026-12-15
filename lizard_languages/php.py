'''
Language parser for PHP
'''

import re
from .code_reader import CodeReader
from .clike import CCppCommentsMixin
from .php_states import MEMBER_ACCESS, PHPLanguageStates
from .token_pattern import compiled_token_pattern

_BEFORE_MEMBER_NAME = MEMBER_ACCESS | {'function'}


class PHPReader(CodeReader, CCppCommentsMixin):
    # pylint: disable=R0903

    ext = ['php']
    semicolon_terminated_branches = True
    language_names = ['php']
    nested_structure_keywords = frozenset((
        'if', 'else', 'for', 'foreach', 'while', 'do', 'try', 'catch', 'switch', 'finally'))

    # Alternative syntax uses ':' in place of '{' and a keyword in place of '}'.
    branch_initials = 'eEfFiIsSwW'
    branch_name_prefixes = _BEFORE_MEMBER_NAME | {'(', ','}
    branch_continuations = {'else': ('else',), 'elseif': ('else', 'if')}
    alternative_ends = frozenset(('endif', 'endfor', 'endforeach', 'endwhile', 'endswitch'))

    # Separated condition categories
    _control_flow_keywords = {'if', 'elseif', 'for', 'foreach', 'while', 'catch', 'match'}
    _logical_operators = {'&&', '||'}  # PHP also has 'and', 'or' with different precedence
    _case_keywords = {'case'}
    _ternary_operators = {'?'}
    # Operators that contain '?' but are not the ternary operator
    _non_ternary_question_operators = r"|(?:\?\?=)|(?:\?\?)|(?:\?->)|(?:\?:)"

    @staticmethod
    def generate_tokens(source_code, addition='', token_class=None):
        addition += r"|(?:\$\w+)"
        addition += (
            r"|<<<[ \t]*(?P<heredoc_quote>['\"]?)(?P<heredoc_label>\w+)"
            r"(?P=heredoc_quote)[ \t]*\r?\n.*?"
            r"^[ \t]*(?P=heredoc_label)(?!\w)")
        addition += PHPReader._non_ternary_question_operators
        # PHP comparisons must not use the shared generic angle-bracket rule.
        addition += r"|<<=|<=|<"
        # A closing tag ends a line comment, but not a string or block comment.
        addition += r"|(?://|\#)[^\n]*?(?=\?>|\n|\Z)|\?>"
        pattern = compiled_token_pattern(addition)
        current_pos = 0
        opening_tag = re.compile(r"\<\?(?:php)?")
        while match := opening_tag.search(source_code, current_pos):
            if source_code[current_pos:match.start()]:
                yield '"' + source_code[current_pos:match.start()] + '"'
            for token_match in pattern.finditer(source_code, match.end()):
                if token_match.group(0) == '?>':
                    current_pos = token_match.end()
                    break
                yield token_class(token_match) if token_class else token_match.group(0)
            else:
                return
        if source_code[current_pos:]:
            yield '"' + source_code[current_pos:] + '"'

    def branch_tokens(self, previous, word, continuation):
        """Translate an alternative branch for the nesting counter."""
        if word == ':':
            # All arms of a colon-delimited if share one scope.
            return (';',) if continuation else ('{', ';')
        if word in self.alternative_ends:
            return ('}',)
        # A closing tag can also end the preceding statement.
        branch = self.branch_continuations[word]
        return branch if previous in (';', '}', ':') else (';',) + branch

    def __init__(self, context):
        super(PHPReader, self).__init__(context)
        self.parallel_states = [PHPLanguageStates(context)]

    def preprocess(self, tokens):
        # `$promise->catch($f)` and `function catch()` name a member.
        return self.mark_member_names(tokens, _BEFORE_MEMBER_NAME)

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

    _before_name = _BEFORE_MEMBER_NAME | {'(', ','}
    _alternative_ends = frozenset(('endif', 'endfor', 'endforeach', 'endwhile', 'endswitch'))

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

    def read_nested_structures(self, tokens, read):
        """Present PHP branch and block spellings only to the NS counter."""
        previous = None
        after_condition = continuation = False
        for token in tokens:
            # PHP reports only functions. Ignore guards around declarations.
            if self.context.current_function is self.context.global_pseudo_function:
                yield token
                continue
            word = token
            if token[:1] in 'eEfFiIsSwW':
                if previous in self._before_name or getattr(token, 'is_member_name', False):
                    yield token
                    continue
                word = token.lower()
            if word in ('elseif', 'else'):
                # A PHP closing tag can also end the preceding statement.
                if previous not in (';', '}', ':'):
                    read(';')
                read('else')
                continuation = True
                if word == 'elseif':
                    read('if')
            elif word == ':' and (after_condition or previous == 'else'):
                # All arms of a colon-delimited if share one scope.
                if not continuation:
                    read('{')
                read(';')
            elif word in self._alternative_ends:
                read('}')
            elif word != ';' or previous != '}':
                # Keep the branch open across the end of "return match (...) {...};".
                if word in self.nested_structure_keywords:
                    continuation = False
                after_condition = read(word)
            previous = word
            yield token

    def __init__(self, context):
        super(PHPReader, self).__init__(context)
        self.parallel_states = [PHPLanguageStates(context)]

    def preprocess(self, tokens):
        # `$promise->catch($f)` and `function catch()` name a member.
        return self.mark_member_names(tokens, _BEFORE_MEMBER_NAME)

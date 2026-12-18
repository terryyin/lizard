'''
Language parser for Fortran.
'''

import re
from itertools import product
from .code_reader import CodeReader
from .fortran_states import FortranStates, FORTRAN_BLOCKS, FORTRAN_BLOCK_ENDINGS


def _spellings(*keywords):
    """Keep source spelling for identifiers, including names like Case."""
    return {''.join(letters) for word in keywords
            for letters in product(*zip(word.lower(), word.upper()))}


class FortranCommentsMixin:
    @staticmethod
    def get_comment_from_token(token):
        if token.startswith('!'):
            return token[1:]


class FortranReader(CodeReader, FortranCommentsMixin):
    '''This is the reader for Fortran.'''

    _free_form = ['f90', 'f95', 'f03', 'f08']
    ext = ['f70', *_free_form, 'f', 'for', 'ftn', 'fpp']
    language_names = ['fortran']

    # Separated condition categories (case-insensitive language)
    _control_flow_keywords = _spellings('if', 'do')
    _logical_operators = _spellings('.and.', '.or.')
    _case_keywords = _spellings('case')
    _ternary_operators = set()
    _blocks = FORTRAN_BLOCKS

    def __init__(self, context):
        super().__init__(context)
        self.macro_disabled = False
        self.parallel_states = [FortranStates(context, self)]
        if context and context.fileinfo.filename.rsplit('.', 1)[-1].lower() not in self._free_form:
            self.generate_tokens = self._fixed_form_tokens

    @staticmethod
    def _fixed_form_tokens(source_code, addition='', token_class=None):
        # Recognize column-one comments before quotes in them can start strings.
        source_code = re.sub(r'^[Cc*]', '!', source_code, flags=re.M)
        return FortranReader.generate_tokens(source_code, addition, token_class)

    @staticmethod
    def generate_tokens(source_code, addition='', token_class=None):
        _until_end = r'(?:\\\n|[^\n])*'
        # Include all patterns and the (?i) flag in addition
        addition = (
            r'(?i)|'
            r"'(?:''|[^'])*'|"
            r'"(?:""|[^"])*"|'
            r'\/\/|'
            r'\#' + _until_end + r'|'
            r'\!' + _until_end + r'|'
            r'\.OR\.|'
            r'\.AND\.|'
            r'ELSE[ \t]+IF\b|'
            r'MODULE[ \t]+PROCEDURE\b|'
            + FORTRAN_BLOCK_ENDINGS + addition
        )
        return CodeReader.generate_tokens(
            source_code, addition=addition, token_class=token_class)

    def preprocess(self, tokens):
        macro_depth = 0
        for token in tokens:
            macro_match = token.startswith('#') and re.match(r'#\s*(\w+)', token)
            if macro_match:
                macro = macro_match.group(1).lower()
                if macro in ('if', 'ifdef', 'ifndef', 'elif'):
                    self.context.add_condition()
                if macro_depth > 0:
                    if macro in ('if', 'ifdef', 'ifndef'):
                        macro_depth += 1
                    elif macro == 'endif':
                        macro_depth -= 1
                elif macro in ('else', 'elif'):
                    macro_depth += 1
                # Only the first branch of #if #elif #else is read
                self.macro_disabled = macro_depth != 0
            elif not token.isspace() or token == '\n':
                yield token

'''
Language parser for C, C++ -like languages.
'''

import re
import itertools
from .token_pattern import compiled_token_pattern, tokens_in_span
from .code_reader import CodeStateMachine, CodeReader
from .clike_states import CppStates, _CppTemplateAngles
from .clike_states import CLikeStates, CPP_CONDITIONAL_DIRECTIVES
from .clike_brackets import COLON_PUNCTUATION
from .clike_rvalue_ref import CppRValueRefStates, MacroPrefixDefinitions

_MACRO_PATTERN = re.compile(r"#\s*(\w+)\s*(.*)", re.M | re.S)

# Raw strings end only at the opening delimiter, which has at most 16 d-chars.
_CPP_RAW_STRING_TOKEN = (
    r'|(?:u8|u|U|L)?R"(?P<cpp_raw_delimiter>[^\s()\\]{0,16})'
    r'\(.*?\)(?P=cpp_raw_delimiter)"')
# In C and C++, a backslash at the end of a line continues a // comment on the next line.
_C_LINE_COMMENT = r"|\/\/(?:\\\n|[^\n])*"
_HEADER_OPERATOR_COMMA_FOLLOWERS = frozenset(('?', '==', '!='))


class CCppCommentsMixin(object):  # pylint: disable=R0903

    @staticmethod
    def get_comment_from_token(token):
        if token.startswith("/*") or token.startswith("//"):
            return token[2:]


def clike_tokens(source_code, addition='', token_class=None):
    """The tokens of a C-like language, in which a // comment ends at its line."""
    return tokens_in_span(clike_token_pattern(addition, source_code), source_code, 0, len(source_code), token_class)


def clike_token_pattern(addition='', source=''):
    addition = _CPP_RAW_STRING_TOKEN + \
        r"|(?:\d*\.\d+(?:[eE][-+]?\d+)?)" + \
        r"|(?:\d+\.(?:\d+)?(?:[eE][-+]?\d+)?)" + \
        addition
    return compiled_token_pattern(addition, source)


# pylint: disable=R0903
class CLikeReader(CodeReader, CCppCommentsMixin):
    ''' This is the reader for C, C++ and Java. '''

    has_do_while = True
    ext = ["c", "cpp", "cc", "cxx", "h", "hh", "hpp"]
    language_names = ['cpp', 'c']
    macro_pattern = _MACRO_PATTERN
    semicolon_terminated_branches = True

    def __init__(self, context):
        super(CLikeReader, self).__init__(context)
        self.parallel_states = (
                CppStates(context),
                CLikeNestingStackStates(context),
                CppRValueRefStates(context, self.conditions))

        self.parallel_states[1].starts_class_alignment = self._starts_class_alignment

    def _starts_class_alignment(self):
        # In C, alignas after struct can only be a tag.
        return not self.context.fileinfo.filename.endswith(".c") and self.parallel_states[0].expect_class_alignment()

    @property
    def cpp_operator_names(self):
        """Whether ``operator`` names a C++ operator rather than a C identifier."""
        filename = self.context.fileinfo.filename
        return filename.endswith('.C') or filename.lower().endswith(
            ('.cpp', '.cc', '.cxx', '.hpp', '.hh', '.mm'))

    @property
    def operator_comma_followers(self):
        """Tokens after ``operator,`` that make it a C++ operator name in a
        header shared by C and C++: they cannot start a C operand."""
        if self.context.fileinfo.filename.lower().endswith('.h'):
            return _HEADER_OPERATOR_COMMA_FOLLOWERS
        return frozenset()

    @staticmethod
    def generate_tokens(source_code, addition='', token_class=None):
        return clike_tokens(
            source_code, addition + _C_LINE_COMMENT + COLON_PUNCTUATION,
            token_class)

    @property
    def has_expression_blocks(self):
        return 'cpp' in self.language_names

    def _read_macro_directive(self, directive, definition):
        for state in self.parallel_states:
            if isinstance(state, CppRValueRefStates):
                state.read_macro_directive(directive, definition)
                break

    def preprocess(self, tokens):
        branches = None
        if self.has_expression_blocks and hasattr(self.context, 'save_branch_depth'):
            branches = _BranchDepth(self.context.save_branch_depth)
        return self._preprocess(tokens, branches)

    def _preprocess(self, tokens, branches):
        pattern = self.macro_pattern
        custom = pattern is not _MACRO_PATTERN
        tilde = False
        for token in tokens:
            if token == '~':
                tilde = True
            elif tilde:
                tilde = False
                yield "~" + token
            elif not token.isspace() or token == '\n':
                macro = pattern.match(token) if custom or token[:1] == '#' else None
                if macro:
                    directive = macro.group(1)
                    if branches is not None:
                        _conditional_branch(directive, branches)
                    if directive in CPP_CONDITIONAL_DIRECTIVES:
                        for state in self.parallel_states:
                            if isinstance(state, (CLikeStates, CLikeNestingStackStates)):
                                state.read_preprocessor_branch(directive)
                    if directive in ('if', 'ifdef', 'elif'):
                        self.context.add_condition()
                    elif directive == 'include':
                        yield "#include"
                        yield macro.group(2) or "\"\""
                    for _ in macro.group(2).split('\n')[1:]:
                        yield '\n'
                    if directive in MacroPrefixDefinitions.DIRECTIVES:
                        self._read_macro_directive(directive, macro.group(2))
                else:
                    yield token


# pylint: disable=R0903
class CLikeNestingStackStates(CodeStateMachine, _CppTemplateAngles):
    """Machinery to track nesting levels of tokens.

    The main indicators of nesting are braces: '{' and '}'.
    However, the code is complicated due to braceless structures,
    which are control-flow structures in C-like languages.
    Moreover, using braces as nesting level indicators leads to a big caveat;
    C++ initializer lists, uniform initialization,
    and any other constructs with braces add extra nesting level.

    Another complication comes from nested classes inside function bodies
    and control-flow declarations/bodies.
    The handling of these complex cases is unspecified and can be ignored.
    """

    __namespace_separators = ['<', ":", "final", "[", "extends", 'implements']
    _TYPE_KEYWORDS = ("struct", "class", "namespace", "union")
    _reads_cpp_templates = True

    @classmethod
    def _global_state_tokens(cls):
        """Return the tokens that can change nesting or leave _state_global."""
        tokens = {*cls._TYPE_KEYWORDS, ".", "{", "}"}
        if cls._reads_cpp_templates:
            tokens.add("template")
        return tokens

    def _state_global(self, token):
        """Dual-purpose state for global and structure bodies."""
        if token == "template" and self._reads_cpp_templates:
            self._state = self._template_declaration
        elif token == ".":
            self._state = self._dot
        elif token in self._TYPE_KEYWORDS:
            self._state = self._read_namespace
        elif token == "{":
            self.context.add_bare_nesting()
        elif token == '}':
            self.context.pop_nesting()

    def _dot(self, _):
        self._state = self._state_global

    starts_class_alignment = None

    def _read_namespace(self, token):
        """Processes declarations right after namespace/class keywords."""
        if token == "alignas" and self.starts_class_alignment is not None and self.starts_class_alignment():
            self._state = self._read_alignment_or_type_name
            return
        elif token == "[":
            self._state = self._read_attribute
        else:
            self._state = self._read_namespace_name
        self._state(token)

    def _read_alignment_or_type_name(self, token):
        if token == "(":
            self._state = self._read_alignment
        else:
            # Here alignas is a class name, so it is one in the whole file.
            self.starts_class_alignment = None
            self._state = self._read_namespace_name
            self._state("alignas")
        self._state(token)

    @CodeStateMachine.read_inside_brackets_then("()", "_read_after_alignment")
    def _read_alignment(self, _):
        """Resume the class head after the alignment specifier."""

    def _read_after_alignment(self, token):
        if token == "[":
            self._state = self._read_attribute_or_array_size
        elif token == "{":
            # Without a class name, the brace can also start a function body.
            self._state = self._state_global
        else:
            self._state = self._read_namespace
        self._state(token)

    @CodeStateMachine.read_inside_brackets_then("[]", "_read_after_alignment")
    def _read_attribute_or_array_size(self, _):
        """Skip the brackets after the alignment specifier."""

    @CodeStateMachine.read_until_then(')({;')
    def _read_namespace_name(self, token, saved):
        """Processes namespace/class/struct names from declarations."""
        self._state = self._state_global
        if token == "{":
            self.context.add_namespace(''.join(itertools.takewhile(
                lambda x: x not in self.__namespace_separators, saved)))

    def _template_declaration(self, token):
        # A template parameter list can only start outside a function.
        if token == "<" and self.context.last_function is None:
            self._state = self._read_template_parameters
        else:
            self._state = self._state_global
        self._state(token)

    def read_preprocessor_branch(self, directive):
        self._read_template_branch(directive, self._read_template_parameters)

    def _read_template_parameters(self, token):
        if self._read_template_angle(token):
            self._state = self._state_global
            self._state_global(token)
        elif not self.br_count:
            self._state = self._state_global

    @CodeStateMachine.read_inside_brackets_then("[]", "_read_namespace")
    def _read_attribute(self, _):
        """Ignores C++11 attributes inside [[ ]]."""
        pass


class TemplateIdentifierNestingStackStates(CLikeNestingStackStates):
    """Nesting for languages where `template` is an ordinary identifier."""

    _reads_cpp_templates = False


def _conditional_branch(directive, state):
    """Keep the entry depth of each open conditional for its alternatives."""
    if directive in ('if', 'ifdef', 'ifndef'):
        state.branches.append(state.save_depth())
    elif state.branches and directive in ('else', 'elif', 'elifdef', 'elifndef'):
        state.alternate_branch(state.branches[-1])
    elif state.branches and directive == 'endif':
        state.end_branch()


class _BranchDepth:
    """Restore a split condition as soon as the next alternative starts."""

    def __init__(self, save_depth):
        self.save_depth = save_depth
        self.branches = []

    @staticmethod
    def alternate_branch(restore):
        restore()

    def end_branch(self):
        self.branches.pop()

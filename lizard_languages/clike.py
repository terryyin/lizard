'''
Language parser for C, C++ -like languages.
'''

import re
import itertools
from .token_pattern import compiled_token_pattern, tokens_in_span
from .code_reader import CodeStateMachine, CodeReader
from .clike_states import CppStates
from .clike_states import CLikeStates, CPP_CONDITIONAL_DIRECTIVES, CPP_CONDITIONAL_START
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
    # Of the #if branches that leave brackets unbalanced, read only one.
    reads_one_unbalanced_branch = True

    def __init__(self, context):
        super(CLikeReader, self).__init__(context)
        self.parallel_states = (
                CppStates(context),
                CLikeNestingStackStates(context),
                CppRValueRefStates(context, self.conditions))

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
        if self.reads_one_unbalanced_branch:
            tokens = _ConditionalBranches(tokens, self.macro_pattern)
        else:
            tokens = ((token, _ConditionalBranches.READ) for token in tokens)
        for token, reading in tokens:
            if reading == _ConditionalBranches.SKIPPED:
                for _ in range(token.count('\n')):
                    yield '\n'
            elif token == '~':
                tilde = True
            elif tilde:
                tilde = False
                yield "~" + token
            elif not token.isspace() or token == '\n':
                macro = pattern.match(token) if custom or token[:1] == '#' else None
                if macro:
                    directive = macro.group(1)
                    # After an unbalanced branch, the code goes on from the
                    # brackets it left open, not from those before the #if.
                    restarts = reading == _ConditionalBranches.READ or directive == 'endif'
                    if branches is not None and restarts:
                        _conditional_branch(directive, branches)
                    if directive in CPP_CONDITIONAL_DIRECTIVES and restarts:
                        for state in self.parallel_states:
                            if isinstance(state, CLikeStates):
                                state.read_preprocessor_branch(directive)
                                break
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


class _OpenConditional:  # pylint: disable=R0903
    """The branches read so far of a conditional without its #endif."""

    def __init__(self, directive, position):
        self.branches = []
        self.start_branch(directive, position)

    def start_branch(self, directive, position):
        self.branches.append(_Branch(directive, position))


class _Branch:  # pylint: disable=R0903
    """A branch: where it starts and ends, and the brackets it leaves open."""

    _if_0 = re.compile(r"#\s*(?:el)?if\s+0(?:\s|/\*(?:[^*]|\*(?!/))*\*/)*(?://.*)?$", re.S)

    def __init__(self, directive, position):
        self.dead = self._if_0.match(directive) is not None
        self.directive = self.end = position
        self.size = 0
        self.braces = self.parentheses = 0
        self._names_namespace = False
        # For each brace open in this branch, True if it is of a namespace.
        self._open_braces = []

    @property
    def unbalance(self):
        return self.braces, self.parentheses

    def add(self, nested):
        """Add a branch that is read of a conditional inside this one."""
        self.size += nested.size
        self.parentheses += nested.parentheses
        for _ in range(nested.braces):
            self._open_brace(False)
        for _ in range(-nested.braces):
            self._close_brace()

    def _open_brace(self, of_namespace):
        self._open_braces.append(of_namespace)
        if not of_namespace:
            self.braces += 1

    def _close_brace(self):
        if not (self._open_braces and self._open_braces.pop()):
            self.braces -= 1

    def read(self, token):
        if token.isspace() or token.startswith(('//', '/*')):
            return
        self.size += 1
        if token == '{':
            self._open_brace(self._names_namespace)
        elif token == '}':
            self._close_brace()
        elif token == '(':
            self.parentheses += 1
        elif token == ')':
            self.parentheses -= 1
        if token == 'namespace':
            self._names_namespace = True
        elif token in ('{', '}', ';', '(', ')', '='):
            self._names_namespace = False


class _ConditionalBranches:  # pylint: disable=R0903
    """Follows #if, #else and #endif and tells how to read each token:
    READ, SKIPPED, or AFTER_UNBALANCED for a directive that follows a
    branch whose brackets are still open.

    When the branches of a conditional each open a brace or a parenthesis
    that is closed once after the #endif, as in

        #ifdef A
          if (x > 3) {
        #else
          if (x > 5) {
        #endif

    reading them all leaves a bracket open for the rest of the file. Of
    the branches that open brackets only the longest is read, and so for
    those that close them. The unbalanced branch of an "#if 0" is never
    read. Balanced branches are all read, as before: they cannot open or
    close anything for the code that follows. So are the branches that
    only leave a namespace open: that cannot hide the code after them, and
    each can hold most of the functions of a header.

    Whether a branch is balanced is known at its end, so a conditional is
    read up to its #endif before its tokens are passed on.
    """

    READ, AFTER_UNBALANCED, SKIPPED = range(3)

    def __init__(self, tokens, macro_pattern):
        self._tokens = iter(tokens)
        self._macro_pattern = macro_pattern

    def __iter__(self):
        for token in self._tokens:
            if self._directive(token) in CPP_CONDITIONAL_START:
                yield from self._conditional(token)
            else:
                yield token, self.READ

    def _directive(self, token):
        if token.startswith('#'):
            macro = self._macro_pattern.match(token)
            if macro:
                return macro.group(1)
        return None

    def _conditional(self, opening):
        """The tokens from "opening" to its #endif, or to the end of the file."""
        tokens = [opening]
        late = set()
        # Where a skipped part starts (1) and ends (-1). The parts can nest.
        skips = {}
        open_conditionals = [_OpenConditional(opening, 0)]
        for token in self._tokens:
            directive = self._directive(token)
            conditional = open_conditionals[-1]
            if directive in CPP_CONDITIONAL_START:
                open_conditionals.append(_OpenConditional(token, len(tokens)))
            elif directive in CPP_CONDITIONAL_DIRECTIVES:
                conditional.branches[-1].end = len(tokens)
                if directive == 'endif':
                    self._close(open_conditionals, late, skips)
                else:
                    conditional.start_branch(token, len(tokens))
            else:
                conditional.branches[-1].read(token)
            tokens.append(token)
            if not open_conditionals:
                break
        while open_conditionals:
            open_conditionals[-1].branches[-1].end = len(tokens)
            self._close(open_conditionals, late, skips)
        depth = 0
        for position, token in enumerate(tokens):
            depth += skips.get(position, 0)
            yield token, (self.SKIPPED if depth else
                          self.AFTER_UNBALANCED if position in late else self.READ)

    @staticmethod
    def _close(open_conditionals, late, skips):
        """Choose the branches to read, and add them to the branch around."""
        branches = open_conditionals.pop().branches
        longest = {}
        for branch in branches:
            if branch.unbalance != (0, 0) and not branch.dead:
                opens = branch.unbalance > (0, 0)
                if opens not in longest or branch.size > longest[opens].size:
                    longest[opens] = branch
        is_late = False
        for branch in branches:
            if is_late:
                late.add(branch.directive)
            if branch.unbalance == (0, 0) or branch in longest.values():
                is_late = is_late or branch.unbalance != (0, 0)
                if open_conditionals:
                    open_conditionals[-1].branches[-1].add(branch)
            else:
                start = branch.directive + 1
                skips[start] = skips.get(start, 0) + 1
                skips[branch.end] = skips.get(branch.end, 0) - 1
        if is_late:
            late.add(branches[-1].end)


# pylint: disable=R0903
class CLikeNestingStackStates(CodeStateMachine):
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

    def _read_namespace(self, token):
        """Processes declarations right after namespace/class keywords."""
        if token == "[":
            self._state = self._read_attribute
        else:
            self._state = self._read_namespace_name
        self._state(token)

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

    @CodeStateMachine.read_inside_brackets_then("<>", "_state_global")
    def _read_template_parameters(self, _):
        """Ignores template parameters."""
        pass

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

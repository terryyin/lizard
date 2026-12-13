'''
Language parser for C Sharp
'''

import re

from .clike import CLikeReader, CLikeStates, \
    TemplateIdentifierNestingStackStates, clike_tokens


# The reserved words of C#, and `record`, which this reader also reads as
# a type keyword. Only these need `@` to be a name.
_KEYWORDS = (
    'abstract', 'as', 'base', 'bool', 'break', 'byte', 'case', 'catch',
    'char', 'checked', 'class', 'const', 'continue', 'decimal', 'default',
    'delegate', 'do', 'double', 'else', 'enum', 'event', 'explicit',
    'extern', 'false', 'finally', 'fixed', 'float', 'for', 'foreach', 'goto',
    'if', 'implicit', 'in', 'int', 'interface', 'internal', 'is', 'lock',
    'long', 'namespace', 'new', 'null', 'object', 'operator', 'out',
    'override', 'params', 'private', 'protected', 'public', 'readonly',
    'record', 'ref', 'return', 'sbyte', 'sealed', 'short', 'sizeof',
    'stackalloc', 'static', 'string', 'struct', 'switch', 'this', 'throw',
    'true', 'try', 'typeof', 'uint', 'ulong', 'unchecked', 'unsafe',
    'ushort', 'using', 'virtual', 'void', 'volatile', 'while')
_VERBATIM_KEYWORD = r"|@(?:" + "|".join(_KEYWORDS) + r")\b"


class _UnconditionalTokens:
    """Mark a token iterator that needs no branch tracking."""

    def __init__(self, tokens):
        self.raw = tokens

    def __iter__(self):
        return self

    def __next__(self):
        return next(self.raw)


def _check_branches(tokenize):
    """Only #if can start a branch, and only => can start an expression body."""
    def generate_tokens(source_code, addition='', token_class=None):
        tokens = tokenize(source_code, addition, token_class)
        # A custom token factory can introduce arrows or directives.
        if token_class is None and not addition and (
                '=>' not in source_code or not re.search(r'#\s*if\b', source_code)):
            return _UnconditionalTokens(tokens)
        return tokens
    return generate_tokens


class CSharpReader(CLikeReader):
    # pylint: disable=R0903

    ext = ['cs']
    language_names = ['csharp']

    # Separated condition categories
    _control_flow_keywords = {'if', 'for', 'while', 'catch'}
    _logical_operators = {'&&', '||'}
    _case_keywords = {'case'}
    _ternary_operators = {'?', '??'}  # C# has both ?: and ?? (null-coalescing)

    def __init__(self, context):
        super(CSharpReader, self).__init__(context)
        self.parallel_states = [
            CSharpStates(context),
            _CSharpNestingStackStates(context)
        ]

    def preprocess(self, tokens):
        if isinstance(tokens, _UnconditionalTokens):
            return super().preprocess(tokens.raw)
        # The shared preprocessor drops directives before the reader sees them.
        declarations = self.parallel_states[0]
        return super().preprocess(declarations.expression.preprocess(tokens, self.macro_pattern))

    @staticmethod
    @_check_branches
    def generate_tokens(source_code, addition='', token_class=None):
        # A verbatim identifier, `@if`, is one name and never a keyword.
        # Verbatim strings double quotes; raw strings match their quote count.
        # // comments end on the same line (not C/C++ line continuation).
        return clike_tokens(
            source_code,
            r'|@"(?:""|[^"])*"'
            r'|(?P<csharp_quotes>"{3,})(?!").*?(?P=csharp_quotes)(?!")'
            r"|(?:\?\?)" + _VERBATIM_KEYWORD, token_class)


def _name(token):
    """The name in a verbatim identifier: `@if` names `if`."""
    if token[0] == '@' and token[1:2].isidentifier():
        return token[1:]
    return token


class _CSharpNestingStackStates(TemplateIdentifierNestingStackStates):
    # pylint: disable=too-few-public-methods

    # The shared global state only acts on type keywords, member access and braces.
    _NESTING_TOKENS = frozenset((*TemplateIdentifierNestingStackStates._TYPE_KEYWORDS, '.', '{', '}'))

    def _state_global(self, token):
        # A custom token factory can return unhashable strings.
        if token.__class__ is str and token not in self._NESTING_TOKENS:
            return
        # In "where T : class", the keyword is a constraint, not a type.
        if token not in ("class", "struct") or self.last_token != ':':
            super(_CSharpNestingStackStates, self)._state_global(token)


class _ExpressionBody:
    """Track braces shared by alternative bodies of a C# member."""

    def __init__(self, declarations):
        self.declarations = declarations
        self.method = False
        self.depth = 0
        self.branches = []
        self.pending_end = False

    def read(self, token):
        if token == '{':
            self.depth += 1
        elif token == '}' and self.depth:
            self.depth -= 1
        elif token == ';' and not self.depth:
            # A second branch can close the same block with its own "};".
            if any(self.branches):
                self.pending_end = True
            else:
                self.declarations.end_expression()
        elif token == '}' and not self.method:
            # A lambda inside a field initializer can end at its enclosing brace.
            self.declarations.end_expression(token)

    def preprocess(self, tokens, macro_pattern):
        alternate = False
        for token in tokens:
            if token[0] == '#':
                macro = macro_pattern.match(token)
                directive = macro and macro.group(1)
                if directive == 'if':
                    if alternate:
                        self._restart_branch()
                        alternate = False
                    self.branches.append(self.depth)
                elif self.branches and directive in ('else', 'elif'):
                    # Wait for code. An #error branch has no braces to read.
                    alternate = self.branches[-1] is not None
                elif self.branches and directive == 'endif':
                    self.branches.pop()
                    alternate = False
                    if self.pending_end and not any(self.branches):
                        self.declarations.end_expression()
            elif (alternate or self.pending_end) and not (
                    token.isspace() or token.startswith(('//', '/*'))):
                if alternate:
                    self._restart_branch()
                    alternate = False
                else:
                    self.declarations.end_expression()
            yield token

    def _restart_branch(self):
        entry = self.branches[-1]
        while self.depth > entry:
            self.declarations.context.pop_nesting()
            self.depth -= 1
        while self.depth < entry:
            self.declarations.context.add_bare_nesting()
            self.depth += 1
        self.pending_end = False


class CSharpStates(CLikeStates):
    def __init__(self, context):
        super(CSharpStates, self).__init__(context)
        self.in_primary_constructor = False
        self.class_name = None
        # (name to restore, brace depth when the type was declared). The
        # type's own "{" is not counted; "{" seen in the global state is.
        self._enclosing_classes = []
        self._open_braces = 0
        self.expression = _ExpressionBody(self)

    def try_new_function(self, name):
        if not self.in_primary_constructor:
            super(CSharpStates, self).try_new_function(name)
            if self.class_name and self.context.current_function:
                self.context.current_function.name = f"{self.class_name}::{name}"

    def _state_dec_to_imp(self, token):
        if token == 'where' and '<' in self.context.current_function.name:
            self._constraint_tokens = [token]
            self._state = self._state_constraints
        elif token == '=>':
            self._start_expression_body(method=True)
        else:
            super(CSharpStates, self)._state_dec_to_imp(token)

    def _state_initialization_list(self, token):
        # A constructor can have an expression body after base(...) or this(...).
        if token == '=>':
            self._state_dec_to_imp(token)
        else:
            super()._state_initialization_list(token)

    def _state_constraints(self, token):
        tokens = self._constraint_tokens
        tokens.append(token)
        # The tokenizer splits @T but keeps verbatim keywords such as @if whole.
        size = len(tokens) - (tokens[1] == '@')
        if (size == 2 and not _name(token).isidentifier()
                or size == 3 and token != ':' or token == '}'):
            # Not "where T :", e.g. a query: keep the existing parse.
            self._constraint_tokens = []
            super(CSharpStates, self)._state_dec_to_imp('where')
            for previous in tokens[1:]:
                self._state(previous)
        elif size > 3 and token in (';', '{', '=>'):
            self._constraint_tokens = []
            self.next(self._state_dec_to_imp, token)

    def _start_expression_body(self, method):
        if method:
            self.context.confirm_new_function()
            # Claim the function's nesting so no later "{" adopts it.
            self.context.add_bare_nesting()
        self.expression.method = method
        self._state = self.expression.read

    def end_expression(self, token=None):
        if self.expression.method:
            self.context.pop_nesting()
        self.expression.pending_end = False
        # An outer #if still starts at zero. Keep inner entries only to
        # match their #endif, since their braces belonged to this body.
        if self.expression.branches:
            self.expression.branches[:] = [
                0 if depth == 0 else None for depth in self.expression.branches]
        self.next(self._state_global, token)

    def _state_global(self, token):
        if token == '=>':
            self._start_expression_body(method=False)
            return
        if token == '{':
            self._open_braces += 1
        elif token == '}':
            entered_at = (
                self._enclosing_classes[-1][1]
                if self._enclosing_classes else None)
            if entered_at is not None and self._open_braces == entered_at:
                self.class_name = self._enclosing_classes.pop()[0]
            elif self._open_braces > 0:
                self._open_braces -= 1
        if token in ("class", "struct", "record"):
            self._enclosing_classes.append(
                (self.class_name, self._open_braces))
            self.class_name = None
            self._state = self._state_class_declaration
        else:
            super(CSharpStates, self)._state_global(_name(token))

    def _state_class_declaration(self, token):
        if token == '(':  # Primary constructor
            self.in_primary_constructor = True
            self._state = self._state_primary_constructor
        elif token == '{':
            self._state = self._state_global
        elif _name(token)[0].isalpha():
            if not self.class_name:  # Only set class name if not already set
                self.class_name = _name(token)

    @CLikeStates.read_inside_brackets_then("()", "_state_class_declaration")
    def _state_primary_constructor(self, _):
        """Skip primary constructor parameters without counting them as a function"""
        self.in_primary_constructor = False

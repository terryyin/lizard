'''
Language parser for C Sharp
'''

import re
from itertools import chain

from .clike import CLikeReader, CLikeStates, \
    TemplateIdentifierNestingStackStates, clike_token_pattern, clike_tokens
from .token_pattern import tokens_in_span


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
# These start a statement and take parentheses. They cannot name a method.
_STATEMENT_KEYWORDS = frozenset((
    'if', 'for', 'foreach', 'while', 'switch', 'catch', 'lock', 'using', 'fixed'))
_VERBATIM_KEYWORD = r"|@(?:" + "|".join(_KEYWORDS) + r")\b"
_PLAIN_STRINGS = (
    r'|@"(?:""|[^"])*"'
    r'|(?P<csharp_quotes>"{3,})(?!").*?(?P=csharp_quotes)(?!")')
_TOKEN_PATTERNS = _PLAIN_STRINGS + r"|(?:\?\?)" + _VERBATIM_KEYWORD


class _SwitchArm(str):
    """The `=>` of a switch expression arm, which is a branch like `case`
    unless its pattern is the discard `_`."""

    is_switch_arm = True


# A switch statement has "(" after the keyword. A comment or a directive can
# separate the keyword of a switch expression from its brace. A pattern that
# starts with a literal is searched much faster than one that starts with \b.
_SWITCH_EXPRESSION = re.compile(r'switch\b\s*[{/#]')


def _mark_switch_arms(tokens):
    """Mark each switch expression arm's `=>` as a _SwitchArm.

    A switch expression is `subject switch { pattern => result, ... }`;
    a switch statement has `switch (subject)` instead, and its `case`
    labels already count. Arms nested in another arm's result or guard
    count too, while a lambda `=>` inside an arm's result does not.
    """
    stack = []  # [brace, paren, bracket] depth of each open switch block
    pending = False
    previous = None
    for token in tokens:
        if not (stack or pending):
            pending = token == 'switch'
            yield token
            continue
        # Interpolation holes hold code tokens; the literal text between
        # them arrives as larger fragments that match none of the checks.
        if token.isspace() or token.startswith(('//', '/*')):
            yield token
            continue
        if pending:
            pending = False
            if token == '{':
                stack.append([1, 0, 0])
                previous = token
                yield token
                continue
        if token == 'switch':
            pending = True
        elif stack:
            frame = stack[-1]
            if token == '{':
                frame[0] += 1
            elif token == '}':
                frame[0] -= 1
                if not frame[0]:
                    stack.pop()
            elif token == '(':
                frame[1] += 1
            elif token == ')':
                frame[1] = max(0, frame[1] - 1)
            elif token == '[':
                frame[2] += 1
            elif token == ']':
                frame[2] = max(0, frame[2] - 1)
            elif token == '=>' and frame == [1, 0, 0] and previous != '_':
                previous = token
                yield (_InterpolationSwitchArm(token)
                       if isinstance(token, _InterpolationPart)
                       else _SwitchArm(token))
                continue
        previous = token
        yield token


# C# reads U+001A and U+FEFF as spaces, and Python does not.
_MORE_SPACES = "\x1a\ufeff"
_SPACES = r"[ \t\v\f\xa0\u1680\u2000-\u200a\u202f\u205f\u3000" + _MORE_SPACES + "]*"
_BRANCH_WORD = "[#]" + _SPACES + r"(?:if|elif|else|endif)\b"
# Where ``#if`` starts another branch, and where Lizard can hide code in a directive
# or a comment: C# ends both at more characters than ``\n``, and has no line
# continuation and no block comment in a directive.
_DIRECTIVE_BRANCH = re.compile(_BRANCH_WORD + r"|\\\n|\r(?!\n)|[\x85\u2028\u2029]|/\*")
# A branch that starts inside a comment or a string: C# reads neither in the code
# that it skips.
_BRANCH_LINE = r"[\n\r\x85\u2028\u2029]" + _SPACES + _BRANCH_WORD
_BRANCH_IN_TOKEN = re.compile(_BRANCH_LINE)
# A ``?`` before a directive or a comment, or before a string that holds a branch.
# Besides ``@``, at most one token is in between, of any kind: an extension can make it a
# name. Few files have one, and a search that starts at each ``?`` costs little.
# ``R"`` starts a C++ raw string, which can join a name and a string.
_SPLIT_QUESTION = re.compile(r"""
    \?[\s@%(spaces)s]*(?:
        (?:(?: [^\s@%(spaces)s?:;,.(){}"'/#]+     # a word or an operator
             | [;,.(){/]+ | ["']
             | \.?\d[\w.'+-]*
             | (?:\$[$@]*)?"(?:[^"\\]|\\.)*"
             | (?:\$[$@]*)?"[^"]*"
             | '(?:[^'\\]|\\.)*'
        )[\s@%(spaces)s]*)?(?:[#]|//|/\*|R")
      | [:}]                            # the text after an interpolation hole
      | <[^?;(){}"'/#]*\?               # a type argument list can be one token
      | (?:\$[$@]*)?"(?:[^"\\]|\\.)*(?:""|\\?%(branch)s)
      | (?:\$[$@]*)?"[^"]*(?:""|%(branch)s)
      | '(?:[^'\\]|\\.)*\\?%(branch)s
    )""" % {'branch': _BRANCH_LINE, 'spaces': _MORE_SPACES}, re.X | re.S)


def _can_hide_branch(token, previous):
    """Whether this directive or comment starts a branch or hides other code."""
    if token.startswith('#'):
        return _DIRECTIVE_BRANCH.search(token)
    if token.startswith('//'):
        return len(token.splitlines()) > 1
    # A comment that starts in a directive hides the code after it.
    return previous.startswith('#') or _BRANCH_IN_TOKEN.search(token)


class _CheckedTokens:
    """A token iterator with what its source can contain."""

    def __init__(self, tokens, branches, switch_expressions, split_names):
        self.raw = tokens
        self.branches = branches
        self.switch_expressions = switch_expressions
        self.split_names = split_names

    def __iter__(self):
        return self

    def __next__(self):
        return next(self.raw)


def _check_source(tokenize):
    """Only #if can start a branch, only => can start an expression body, and
    most files have no switch expression."""
    def generate_tokens(source_code, addition='', token_class=None):
        tokens = tokenize(source_code, addition, token_class)
        # A custom token factory can introduce arrows or directives.
        if token_class is None and not addition:
            arrows = '=>' in source_code
            return _CheckedTokens(
                tokens,
                branches=arrows and re.search(r'#\s*if\b', source_code),
                switch_expressions=arrows and _SWITCH_EXPRESSION.search(source_code),
                split_names=_SPLIT_QUESTION.search(source_code) is not None)
        return tokens
    return generate_tokens


class CSharpReader(CLikeReader):
    # pylint: disable=R0903

    ext = ['cs']
    language_names = ['csharp']

    # Separated condition categories
    _control_flow_keywords = {'if', 'for', 'foreach', 'while', 'catch'}
    _logical_operators = {'&&', '||'}
    _case_keywords = {'case'}
    _ternary_operators = {'?', '??'}  # C# has both ?: and ?? (null-coalescing)

    # Whether a branch started inside ``? name :`` so far in the file.
    has_split_name = False

    def __init__(self, context):
        super(CSharpReader, self).__init__(context)
        self.parallel_states = [
            CSharpStates(context),
            _CSharpNestingStackStates(context)
        ]

    def preprocess(self, tokens):
        branches = switch_expressions = split_names = True
        if isinstance(tokens, _CheckedTokens):
            branches, switch_expressions = tokens.branches, tokens.switch_expressions
            split_names = tokens.split_names
            tokens = tokens.raw
        if split_names:
            tokens = self._find_split_names(tokens)
        if branches:
            expression = self.parallel_states[0].expression
            tokens = expression.before_code(self._preprocess(tokens, expression))
        else:
            tokens = self._preprocess(tokens, None)
        return _mark_switch_arms(tokens) if switch_expressions else tokens

    def _find_split_names(self, tokens):
        """Note a ``:`` that can be in another ``#if`` branch than ``T?``.
        Later extensions can hold or copy tokens, so note it before them."""
        names, split, previous = 2, False, ''   # ``names`` counts from the last ``?``
        for token in tokens:
            if token == '?':
                names, split, previous = 0, False, ''
            elif names < 2 and not self.has_split_name:
                # A custom token can change the methods of ``str``, or only look like one.
                text = str.__str__(token) if issubclass(type(token), str) else None
                if text is None:
                    self.has_split_name = True      # it can hide a branch
                elif text.startswith(('#', '//', '/*')):
                    split = split or _can_hide_branch(text, previous)
                elif not (text.isspace() or text in _MORE_SPACES or text == '@'):
                    names += 1      # ``@size`` is one name
                    split = split or _BRANCH_IN_TOKEN.search(text)
                    if text == ':' and split:
                        self.has_split_name = True
                previous = text
            yield token

    @staticmethod
    @_check_source
    def generate_tokens(source_code, addition='', token_class=None):
        if token_class is None and '$' in source_code and ('$"' in source_code or '$@"' in source_code):
            return chain.from_iterable(_token_spans(source_code))
        return clike_tokens(source_code, _TOKEN_PATTERNS, token_class)

    def __call__(self, tokens, reader):
        consumers = tuple(state.__call__ for state in self.parallel_states)
        # Call the usual two states directly, but allow custom state lists.
        pair = len(consumers) == 2
        if pair:
            declaration, nesting = consumers
        # Interpolation code belongs to metrics, but cannot start or end
        # a function or class in the surrounding source.
        for token in tokens:
            if token.__class__ is not str:
                if getattr(token, 'is_switch_arm', False):
                    self.context.add_condition()
                if isinstance(token, _InterpolationPart):
                    yield token
                    continue
            if pair:
                declaration(token)
                nesting(token)
            else:
                for consume in consumers:
                    consume(token)
            yield token
        for state in self.parallel_states:
            state.statemachine_before_return()
        self.eof()


def _name(token):
    """The name in a verbatim identifier: `@if` names `if`."""
    if token[0] == '@' and token[1:2].isidentifier():
        return token[1:]
    return token


class _CSharpNestingStackStates(TemplateIdentifierNestingStackStates):
    # pylint: disable=too-few-public-methods

    def __init__(self, context):
        super().__init__(context)
        self._nesting_tokens = self._global_state_tokens()

    def _state_global(self, token):
        # Keep custom token classes on the shared dispatch path.
        if token.__class__ is str and token not in self._nesting_tokens:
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
        self.alternate = False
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

    def save_depth(self):
        if self.alternate:
            self._restart_branch()
        return self.depth

    def alternate_branch(self, entry):
        # Wait for code. An #error branch has no braces to read.
        self.alternate = entry is not None

    def end_branch(self):
        self.branches.pop()
        self.alternate = False
        if self.pending_end and not any(self.branches):
            self.declarations.end_expression()

    def before_code(self, tokens):
        for token in tokens:
            if (self.alternate or self.pending_end) and not (
                    token.isspace() or token.startswith(('//', '/*'))):
                if self.alternate:
                    self._restart_branch()
                else:
                    self.declarations.end_expression()
            yield token

    def _restart_branch(self):
        self.alternate = False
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
        if token in _STATEMENT_KEYWORDS or token == 'when' and self.last_token == ')':
            # A statement in an accessor or at the top level, or a catch filter.
            return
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


_CODE_UNITS = (
    r'(?P<literal>\$+"{3,}|\$@"|@\$"|\$")'
    + _PLAIN_STRINGS
    + r'|#[^\n]*|//[^\n]*|/\*.*?\*/|"[^"\\]*(?:\\.[^"\\]*)*"|\'(?:\\.|[^\'\\])*\''
)
# Skip runs of code up to a possible string, comment or directive.
_LITERAL = re.compile(r"""[^$@#/"']+|""" + _CODE_UNITS, re.S)
_HOLE = re.compile(_CODE_UNITS + r'|[()\[\]{}:]', re.S)
_REGULAR_TEXT = re.compile(r'\\.|\{\{|\}\}|["{]', re.S)
_VERBATIM_TEXT = re.compile(r'""|\{\{|\}\}|["{]')
_RAW_TEXT = re.compile(r'"+|\{+')
_FORMAT_END = re.compile(r'\\.|}', re.S)


class _InterpolationPart(str):
    """Part of a literal after its first token, visible only to metrics."""


class _InterpolationSwitchArm(_InterpolationPart):
    """A switch expression arm inside an interpolation hole."""

    is_switch_arm = True


def _token_spans(source):
    """Yield token iterators for ordinary code and interpolated strings."""
    pattern = clike_token_pattern(_TOKEN_PATTERNS, source)
    pos = 0
    last_dollar = source.rfind('$')
    while pos <= last_dollar:
        matches = _LITERAL.finditer(source, pos)
        opening = next((m for m in matches if m.lastgroup == 'literal'), None)
        if opening is None:
            break
        start = opening.start()
        parts = []
        end = _read_literal(source, opening, parts)
        if end is None:
            break
        # Keep the separate dollar token for regular interpolation.
        if opening.group() == '$"':
            start += 1
        yield tokens_in_span(pattern, source, pos, start, re.Match.group)
        yield _emit_literal(source, pattern, start, end, parts)
        pos = end
    yield tokens_in_span(pattern, source, pos, len(source), re.Match.group)


def _emit_literal(source, pattern, start, end, parts):
    first = True
    for begin, stop in (*parts, (end, end)):
        if start < begin:
            fragment = source[start:begin]
            yield fragment if first else _InterpolationPart(fragment)
            first = False
        if begin < stop:
            for token in tokens_in_span(pattern, source, begin, stop, re.Match.group):
                yield _InterpolationPart(token)
        start = stop


def _read_literal(source, opening, parts):
    """Find a literal end and collect disjoint spans inside its holes."""
    special, quotes, braces = _literal_delimiters(opening.group())
    pos = opening.end()
    parents = []
    # A nested literal suspends a hole. Resume its code after the closing quote.
    hole_start = None
    depth = 0
    while True:
        pattern = special if hole_start is None else _HOLE
        match = pattern.search(source, pos)
        if match is None:
            return None
        token = match.group()
        pos = match.end()
        if hole_start is None:
            if token[0] == '"' and len(token) == quotes:
                if not parents:
                    return pos
                special, quotes, braces, depth = parents.pop()
                hole_start = pos
            elif token[0] == '{' and (
                    len(token) >= braces if quotes >= 3 else token == '{'):
                hole_start = pos
                depth = 0
        elif match.group('literal') is not None:
            parts.append((hole_start, match.start()))
            parents.append((special, quotes, braces, depth))
            special, quotes, braces = _literal_delimiters(token)
            hole_start = None
        elif token in ('(', '[', '{'):
            depth += 1
        elif depth and token in (')', ']', '}'):
            depth -= 1
        elif not depth and token == ':':
            parts.append((hole_start, match.start()))
            pos = _read_format(source, pos, braces, special is not _REGULAR_TEXT)
            if pos is None:
                return None
            hole_start = None
        elif not depth and token == '}' and source.startswith('}' * braces, match.start()):
            parts.append((hole_start, match.start()))
            pos = match.start() + braces
            hole_start = None


def _literal_delimiters(opener):
    prefix = opener.rstrip('"')
    quotes = len(opener) - len(prefix)
    if quotes >= 3:
        return _RAW_TEXT, quotes, prefix.count('$')
    return _VERBATIM_TEXT if '@' in prefix else _REGULAR_TEXT, 1, 1


def _read_format(source, pos, braces, unescaped):
    close = '}' * braces
    if unescaped:
        end = source.find(close, pos)
        return end + braces if end != -1 else None
    for match in _FORMAT_END.finditer(source, pos):
        if match.group() == close:
            return match.end()
    return None

'''
Language parser for Scala
'''
import re
from functools import partial

from .code_reader import CodeReader
from .token_pattern import compiled_token_pattern, tokens_in_span
from .clike import CCppCommentsMixin
from . import code_reader
from .golike import GoLikeStates
__author__ = 'David Baum'

# A line break inside a body does not end it before a token that cannot
# start a statement, or after an operator that needs a right operand.
_CONTINUES_FROM_LINE_START = frozenset((
    '.', '{', 'else', 'catch', 'finally', 'match', 'with', 'yield'))
_CONTINUES_AT_LINE_END = frozenset((
    '&&', '||', '+', '-', '*', '/', '%', '++', '::', '==', '!=', '=>',
    '<=', '>=', '<', '|', '&', '^', '->', '=', '+=', '-=', ':',
    ',', '.', 'else', 'then', 'do', 'yield', 'try', 'finally', 'match',
    'catch', 'new', 'throw'))

# A type operator can contain '='. An identifier can end in an operator
# after an underscore, as in `is_<:`. Keep hash operators such as #&& whole.
_SIGNATURE_TOKENS = (
    r'|=:=|<:<|=>>|\?=>'
    r'|(?:#|[^\W\d][\w$]*_)(?:(?!/[*/])[!#%&*+\-/:<=>?@\\^|~])+')
_QUOTED_ARGUMENT = r"'[^\W\d][\w$]*(?![\w$'])"
_COMMENT_BRACKETS = re.compile(r'/\*|\*/')


_DECLARATION_ENDS = frozenset((';', '}', 'def', 'val', 'var', 'class', 'object', 'trait', 'import'))
_CONDITION_KEYWORDS = frozenset(('if', 'while', 'for'))
_COMMENT_STARTS = ('//', '/*')


_STRING_OPENERS = frozenset(('"', '"""'))
_STRING_DELIMITERS = r'|"""|(?<=[\w$`])"'
_RAW_END = re.compile(r'"""+')
_RAW_INTERPOLATION = re.compile(r'\$\$|\$"|\$\{|"""+')
# In source text, `re` finds these faster than `in` does.
_SUBSTITUTION = re.compile(r'\$[{"]')
_RAW_QUOTES = re.compile('"""')
_INTERPOLATION = re.compile(r'\\[\\"]|\$\$|\$"|\$\{|"|\n')


class _InterpolationBrace(str):
    pass


_INTERPOLATION_OPEN = _InterpolationBrace('{')
_INTERPOLATION_CLOSE = _InterpolationBrace('}')


def _scala_tokens(pattern, source):
    """Suspend each string at a substitution and resume it at the matching brace."""
    strings = []
    depth = pos = 0
    comments_nest = True
    while pos < len(source):
        for match in pattern.finditer(source, pos):
            token = match[0]
            if token[0] not in '"/{}':
                yield token
                continue
            if comments_nest and token.startswith('/*') and token.find('/*', 2) != -1:
                end = _nested_comment_end(source, match.start())
                if end is None:
                    # As in _tokens_with_nested_comments, scan the rest only once.
                    comments_nest = False
                    yield token
                    continue
                pos = end
                yield source[match.start():pos]
                break
            if token in _STRING_OPENERS:
                special = _string_pattern(source, match.start(), token)
            elif token == '}' and strings and depth == strings[-1][0]:
                yield _INTERPOLATION_CLOSE
                _, special = strings.pop()
            else:
                if token == '{':
                    depth += 1
                elif token == '}':
                    depth -= 1
                yield token
                continue
            text, pos, substitution = _string_part(source, match, special)
            yield text
            if substitution:
                strings.append((depth, special))
                yield _INTERPOLATION_OPEN
            break
        else:
            return


def _string_pattern(source, start, opener):
    if opener == '"':
        return _INTERPOLATION
    if start and (source[start - 1].isalnum() or source[start - 1] in '_$`'):
        return _RAW_INTERPOLATION
    return _RAW_END


def _string_part(source, delimiter, special):
    """Return literal text, the next offset and whether Scala code follows."""
    resumed = delimiter[0] == '}'
    start = delimiter.end() if resumed else delimiter.start()
    prefix = '"' if resumed else ''
    for match in special.finditer(source, delimiter.end()):
        marker = match[0]
        if marker == '${':
            return prefix + source[start:match.start()] + '$', match.end(), True
        if marker[0] == '"' or marker == '\n':
            end = match.start() if marker == '\n' else match.end()
            return prefix + source[start:end], end, False
    return '"' + source[start:] + '"', len(source), False


class ScalaReader(CodeReader, CCppCommentsMixin):
    # pylint: disable=R0903

    ext = ['scala']
    language_names = ['scala']
    interpolation_braces = _INTERPOLATION_OPEN, _INTERPOLATION_CLOSE
    reuse_if_for_plain_else = True

    # Separated condition categories
    _control_flow_keywords = {'if', 'for', 'while', 'catch', 'do'}
    _logical_operators = {'&&', '||'}
    _case_keywords = {'case'}  # Pattern matching
    _ternary_operators = set()
    # Keep the operator or wildcard as an expression token.
    _question_mark = code_reader.MemberName('?')

    branch_headers = _CONDITION_KEYWORDS

    @staticmethod
    def ends_branch(previous, token):
        return (previous not in _CONTINUES_AT_LINE_END and previous not in _CONDITION_KEYWORDS
                and token not in _CONTINUES_FROM_LINE_START)

    def __init__(self, context):
        super(ScalaReader, self).__init__(context)
        self.parallel_states = [ScalaStates(context)]
        # Select extension hooks before analysis without changing custom tokenizers.
        if self.generate_tokens is ScalaReader.generate_tokens:
            self.generate_tokens = partial(self.generate_tokens, reader=self)

    @staticmethod
    def generate_tokens(source_code, addition='', token_class=None, *, reader=None):
        if reader is not None:
            reader.interpolation_braces = None
        custom = token_class is not None or addition
        # Quoted macro arguments such as `'input` do not start character literals.
        substitution = _SUBSTITUTION.search(source_code)
        if substitution and '${' in source_code and re.search(_QUOTED_ARGUMENT, source_code):
            addition = '|' + _QUOTED_ARGUMENT + r"|'(?=[{\[][^'])" + addition
        addition = _SIGNATURE_TOKENS + r'|`[^`\r\n]+`' + addition
        if not custom:
            # Match common separators before trying the signature patterns.
            # A name ending in an underscore or followed by a dollar sign
            # can still be part of an operator definition.
            addition = (r'|[^\S\n]+|[\n(){}\[\],;]|:(?![:=])|=>(?!>)|=(?![=:>])|\.(?!\.\.)'
                        r'|[^\W\d]\w*(?<!_)(?![\w$])' + addition)
            if substitution or _RAW_QUOTES.search(source_code):
                if reader is not None:
                    reader.interpolation_braces = _INTERPOLATION_OPEN, _INTERPOLATION_CLOSE
                return _scala_tokens(compiled_token_pattern(addition + _STRING_DELIMITERS), source_code)
        pattern = compiled_token_pattern(r'|""".*?"""(?!")' + addition)
        if not custom and source_code.count('/*') > 1:
            return _tokens_with_nested_comments(pattern, source_code)
        # Scala has no preprocessor: '#' is a type projection or an operator.
        return tokens_in_span(pattern, source_code, 0, len(source_code),
                              token_class, macros=False)

    def preprocess(self, tokens):
        """Drop spaces, and offer each line's first code token to the
        function body that it may end, before any counter charges it.
        A '\n' is consumed by line_counter before the states see it."""
        open_bodies = self.parallel_states[0].open_bodies
        # 0: inside a line, 1: at a line start, 2: at a line start after a
        # blank line, 3: after a comment at a line start, which is no blank.
        after_line_break = (1, 2, 2, 1)
        line_start = 0
        keywords = self._member_name_keywords()
        # After def, wait for the first name part across spaces and comments.
        # Subsequent parts of apply$default$3 must be adjacent.
        name_part = None
        for token in tokens:
            if name_part is not None:
                if name_part == '':
                    if not token.isspace() and not token.startswith(_COMMENT_STARTS):
                        name_part = token
                        if token in keywords:
                            token = code_reader.MemberName(token)
                elif token == '$' or (name_part == '$' and re.fullmatch(r'\w+', token)):
                    name_part = token
                    yield _NameContinuation(token)
                    continue
                else:
                    name_part = None
            if not token.isspace():
                if token == 'def' and name_part is None:
                    name_part = ''
                elif token == '?' and type(token) is str:
                    token = self._question_mark
                if line_start:
                    if not token.startswith(_COMMENT_STARTS):
                        if open_bodies:
                            open_bodies[-1].end_body_before_line(
                                token, line_start == 2)
                        line_start = 0
                    elif line_start == 1:
                        line_start = 3
                elif '\n' in token and token.startswith('/*'):
                    # A block comment that ends on a later line.
                    line_start = 3
                yield token
            elif token == '\n':
                line_start = after_line_break[line_start]
                yield token


def _tokens_with_nested_comments(pattern, source):
    """The shared pattern stops at the first closing delimiter."""
    pos = 0
    while True:
        for match in pattern.finditer(source, pos):
            text = match[0]
            if text.startswith('/*') and text.find('/*', 2) != -1:
                pos = _nested_comment_end(source, match.start())
                if pos is None:
                    # No outer close. Keep the original boundary and scan the rest only once.
                    yield text
                    yield from tokens_in_span(pattern, source, match.end(), len(source), macros=False)
                    return
                yield source[match.start():pos]
                break
            yield text
        else:
            return


def _nested_comment_end(source, start):
    depth = 1
    for marker in _COMMENT_BRACKETS.finditer(source, start + 2):
        depth += 1 if marker.group() == '/*' else -1
        if not depth:
            return marker.end()
    return None


class ScalaStates(GoLikeStates):  # pylint: disable=R0903

    FUNC_KEYWORD = 'def'
    TYPE_KEYWORD = None  # Scala's Settings.type is not a Go type declaration.

    def __init__(self, context, open_bodies=None):
        super().__init__(context)
        self._interpolations = 0
        self._brackets = 0
        self._parameter_name = ''
        self._type_complete = False
        self._parameter = []
        # (bracket depth, keyword) of each open `if (`, `while (`, `for (`.
        self._conditions = []
        # The keyword whose condition the last ')' closed, or None.
        self._after_condition = None
        self._open_dos = 0
        # The token before the last one in the body: `counter.+` selects a
        # member named `+`, which needs no right operand.
        self._previous = None
        # Nested states share the stack of result types and expression
        # bodies that may end at a line break.
        self.open_bodies = [] if open_bodies is None else open_bodies

    def statemachine_clone(self):
        return ScalaStates(self.context, self.open_bodies)

    def _state_global(self, token):
        if token != self.FUNC_KEYWORD and token not in '{}':
            return
        # Nested substitutions need no new parser while already inside a block.
        if token is _INTERPOLATION_OPEN:
            self._interpolations += 1
        elif token is _INTERPOLATION_CLOSE and self._interpolations:
            self._interpolations -= 1
        else:
            super()._state_global(token)

    def _function_name(self, token):
        if token.startswith('`') and len(token) > 2:
            self.context.add_to_function_name(token[1:-1])
            self._state = self._expect_function_dec
        else:
            super()._function_name(token)

    def _expect_function_dec(self, token):
        if token == '(':
            self._brackets = 1
            self._state = self._function_parameters
        elif token == '[':
            super()._expect_function_dec(token)
        elif isinstance(token, _NameContinuation):
            self.context.add_to_function_name(token)
        else:
            # A definition without parameters, such as `def size = 1`, is
            # not a function. Its tokens count in the enclosing function.
            self._abandon_bodyless_declaration(token)

    def _function_parameters(self, token):
        if self._brackets == 1 and token in (',', ')'):
            if self._parameter:
                self._finish_parameter()
            if token == ')':
                self._brackets = 0
                self._state = self._expect_function_impl
            return
        if token == ':' and self._brackets == 1 and not self._parameter_name:
            self._parameter_name = self.last_token.strip('`')
        elif token in ('(', '[', '{'):
            self._brackets += 1
        elif token in (')', ']', '}'):
            self._brackets -= 1
        self._parameter.append(token)

    def _finish_parameter(self):
        # An anonymous context parameter has no outer colon or name.
        self.context.parameter(' '.join(self._parameter), name=self._parameter_name)
        self._parameter_name = ''
        self._parameter = []

    def _expect_function_impl(self, token):
        if token == '(':
            self._expect_function_dec(token)
        elif token == '{':
            # Scala 2 procedure syntax omits '='.
            self.next(self._function_impl, token)
        else:
            self.open_bodies.append(self)
            self._type_complete = False
            self.next(self._read_result_type, token)

    def _read_result_type(self, token):
        """Only a top-level '=' starts the body. A refinement can contain
        braces, declarations and type aliases of its own."""
        if token in ('(', '[', '{'):
            self._brackets += 1
        elif self._brackets:
            if token in (')', ']', '}'):
                self._brackets -= 1
                self._type_complete = True
        elif token == '=':
            self._state = self._expect_function_body
        elif token in _DECLARATION_ENDS or (token == 'type' and self.last_token != '.'):
            self._end_signature(token)
        else:
            # In `Int Assoc String`, the infix name needs a right operand.
            self._type_complete = not self._type_complete and (
                token.isidentifier() or token.startswith('`') or token.isdecimal())

    def _end_signature(self, token):
        self.open_bodies.pop()
        self._abandon_bodyless_declaration(token)

    def _expect_function_body(self, token):
        """The body starts after '=', on the same line or the next."""
        self._brackets = 0
        self._conditions = []
        self._open_dos = 0
        self.next(self._function_body, token)

    def _function_body(self, token):
        self._previous = self.last_token
        if token == '{':
            # A line break inside the braces cannot end this body, so the
            # body leaves the open list until its braces close.
            self.open_bodies.pop()
            self.sub_state(self.statemachine_clone(), self._reopen_body)
        elif token in ('(', '['):
            self._open_bracket()
        elif token in (')', ']'):
            self._close_bracket()
        elif token == 'do':
            # Not the `do` of Scala 3 `while (cond) do` or `for (...) do`.
            if not (self.last_token == ')' and
                    self._after_condition in ('while', 'for')):
                self._open_dos += 1
        elif token == '}':
            # The brace closes the enclosing block, which ends on this line
            # and owns the brace.
            self.context.current_function.token_count -= 1
            self._end_function_body()
            self.context.current_function.token_count += 1
            self.context.current_function.end_line = self.context.current_line
            self.next(self._state_global, token)
        elif token == ';' and self._brackets <= 0 and not self._open_dos:
            self._end_function_body()
        elif token == 'def' and self.last_token[0] not in '"`':
            # No expression goes on into a definition. After a quote, the
            # word is text in a multi-line string, which the tokenizer
            # splits, or a name in backticks.
            self._end_function_body()
            self.next(self._state_global, token)

    def _open_bracket(self):
        if self.last_token in _CONDITION_KEYWORDS:
            if self.last_token == 'while' and self._open_dos:
                # The `while` that ends `do ... while (cond)`.
                self._open_dos -= 1
            else:
                self._conditions.append((self._brackets, self.last_token))
        self._brackets += 1

    def _close_bracket(self):
        self._brackets -= 1
        self._after_condition = None
        if self._conditions and self._brackets == self._conditions[-1][0]:
            self._after_condition = self._conditions.pop()[1]

    def _reopen_body(self):
        self.open_bodies.append(self)
        # `for { ... }` is a loop header, like `for (...)`.
        self._after_condition = 'for' if self._previous == 'for' else None

    def end_body_before_line(self, token, after_blank_line):
        """A line break can end a result type or an expression body."""
        if self._brackets > 0:
            return
        if self._state in (self._read_result_type,):
            if (self._type_complete and token.isidentifier()
                    and token not in ('with', 'match', 'forSome')):
                self._end_signature(None)
        elif (self._state in (self._function_body,)
              and not self._continues_on(token, after_blank_line)):
            self._end_function_body()

    def _continues_on(self, token, after_blank_line):
        """Whether `token`, the first on a new line, continues the body."""
        last = self.last_token
        if token in _CONTINUES_FROM_LINE_START:
            # Only one line break may come before a `{` argument, and a
            # `{` after a block starts a block of its own.
            return not (token == '{' and (after_blank_line or last == '}'))
        if self._previous != '.' and (last in _CONTINUES_AT_LINE_END or last.startswith('#')):
            return True
        if last == '>' and self._previous == '>':
            # A shift. One `>` can end an XML literal.
            return True
        if last in (')', '}') and self._after_condition:
            # After `if (cond)` or `for { ... }`, the body comes next.
            return True
        # The `while (cond)` of `do ... while (cond)`.
        return token == 'while' and self._open_dos > 0

    def _end_function_body(self):
        self.open_bodies.pop()
        self.context.end_of_function()
        self._state = self._state_global

    def statemachine_before_return(self):
        if self._state in (self._expect_function_body, self._function_body):
            self.context.end_of_function()


class _NameContinuation(code_reader.MemberName):
    """An adjacent part of a method name split at a dollar sign."""

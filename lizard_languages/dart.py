'''
Language parser for Dart
'''

from collections import deque
from operator import itemgetter
import re

from .code_reader import CodeReader
from .clike import CLikeReader, CLikeStates, \
    TemplateIdentifierNestingStackStates, clike_token_pattern, clike_tokens


class _NullableQuestionMark(str):
    """Dart type punctuation that adds no nesting or decision."""

    is_optional = True


class _NullableOperandQuestionMark(_NullableQuestionMark):
    """The `?` in the type of a cast, a type test or a loop variable.

    The condition counter skips it.
    """

    is_member_name = True


_NULLABLE_QUESTION = _NullableQuestionMark('?')
_NULLABLE_OPERAND_QUESTION = _NullableOperandQuestionMark('?')
_AFTER_DECLARATION_NAME = frozenset((',', ')', ']', '}', ';', '='))
# None of these can start the first branch of a ternary.
_AFTER_NULLABLE_OPERAND = frozenset((')', ']', '}', '>', ',', ';', ':', '?', '??', '&&', '||'))
_QUESTION_AFTER_TYPE_OR_BLOCK = re.compile(r'(?:>|\*/)\s*\?(?![?.])')
_LINE_COMMENT = re.compile(r'//[^\n]*')
_QUESTION_AFTER_SPACE = re.compile(r'\s*\?(?![?.])')
# A name with `$` is more than one token and does not match.
# In `get is async`, `get as async` and `get when async`, `get` is a variable.
_ENDS_IN_GETTER = re.compile(r'(?:^|[^$] )get (?!(?:is|as|when) async$)[^\W\d]\w*(?: async)?$')


class DartReader(CLikeReader):
    # pylint: disable=R0903

    ext = ['dart']
    language_names = ['dart']

    _control_flow_keywords = CodeReader._control_flow_keywords | {'on'}
    _logical_operators = {'&&', '||', '??', '??='}

    def __init__(self, context):
        super(DartReader, self).__init__(context)
        self.parallel_states = [
            DartStates(context),
            DartNestingStackStates(context)
        ]
        self._prev_token = None
        self._suppress_next_catch = False
        self._switch_subject_paren = None
        self._switch_stack = []

    def process_token(self, token):
        # A nullable type keeps its source spelling for the signature.
        if token is _NULLABLE_QUESTION:
            self.context.add_condition(-1)
        # `on T catch` is one clause: undo the automatic catch decision.
        elif token == 'on':
            self._suppress_next_catch = True
        elif token == 'catch' and self._suppress_next_catch:
            self.context.add_condition(-1)
            self._suppress_next_catch = False
        elif token == '{' and self._suppress_next_catch:
            self._suppress_next_catch = False

        self._track_switch_expression(token)

        if not token.isspace():
            self._prev_token = token
        return False

    def _track_switch_expression(self, token):
        # After `switch`, wait for the subject's braces to open.
        if self._switch_subject_paren is not None:
            if token == '(':
                self._switch_subject_paren += 1
            elif token == ')':
                if self._switch_subject_paren > 0:
                    self._switch_subject_paren -= 1
            elif token == '{' and self._switch_subject_paren == 0:
                self._switch_stack.append({'brace': 1, 'paren': 0})
                self._switch_subject_paren = None
            return

        if token == 'switch' and self._prev_token != '.':
            self._switch_subject_paren = 0
            return

        if not self._switch_stack:
            return

        sw = self._switch_stack[-1]
        if token == '{':
            sw['brace'] += 1
        elif token == '}':
            sw['brace'] -= 1
            if sw['brace'] == 0:
                self._switch_stack.pop()
        elif token in '([':
            sw['paren'] += 1
        elif token in ')]':
            if sw['paren'] > 0:
                sw['paren'] -= 1
        elif (token == '=>' and sw['brace'] == 1 and sw['paren'] == 0
              and self._prev_token != '_'):
            self.context.add_condition()

    @staticmethod
    def generate_tokens(source_code, addition='', token_class=None):
        # Longest first, subgroup-free: triple/raw strings ahead of base
        # quotes; then nullable names, ??=, ??, ?.., ?.
        # `(?!\.)` keeps int?/T? from swallowing the ? of ?. and ?..
        # Closing ?> generics stay the existing <…?> token.
        # Match common separators before testing literal and operator patterns.
        separators = '' if addition else r'|[^\S\n]+|[\n(){}\[\],;]'
        patterns = (
            separators +
            r"|r'''[\s\S]*?'''" +
            r'|r"""[\s\S]*?"""' +
            r"|'''(?:\\.|(?!''')[^\\])*'''" +
            r'|"""(?:\\.|(?!""")[^\\])*"""' +
            r"|r'[^'\r\n]*'" +
            r'|r"[^"\r\n]*"' +
            r"|\w+\?(?!\.)" +
            r"|\?\?=" +
            r"|\?\?" +
            r"|\?\.\." +
            r"|\?\." +
            addition
        )
        # A hash can start a directive. Keep caller patterns and token
        # factories on the shared path as well.
        if token_class is None and not addition and '#' not in source_code:
            tokens = map(itemgetter(0), clike_token_pattern(patterns, source_code).finditer(source_code))
        else:
            tokens = clike_tokens(source_code, patterns, token_class)
        # Nullable metric markers belong to the default string token stream.
        if token_class is None and _may_have_nullable_generic(source_code):
            # A caller's pattern can split a comment or a name, so the token
            # after a `?` tells less there.
            return _mark_nullable_questions(tokens, mark_operands=not addition)
        return tokens


def _may_have_nullable_generic(source):
    if '?' not in source or '>' not in source:
        return False
    if _QUESTION_AFTER_TYPE_OR_BLOCK.search(source):
        return True
    # All possible line-comment starts on one line share its end.
    return any(_QUESTION_AFTER_SPACE.match(source, comment.end())
               for comment in _LINE_COMMENT.finditer(source))


def _mark_nullable_questions(tokens, mark_operands):
    pending = deque()
    previous = ''
    # Count open '<' tokens only in a comparison operand or tear-off.
    # None means a declaration is possible. Zero means the operand can end.
    expression_depth = None
    for token in tokens:
        while True:
            if not (token.isspace() or token[:2] in ('//', '/*')):
                # The shared tokenizer can keep a group such as `<int?>` whole.
                if token == '?' and (previous == '>' or _is_packed_type_arguments(previous)):
                    name = _peek_code_token(tokens, pending)
                    after_name = _peek_code_token(tokens, pending) if name.isidentifier() else ''
                    if expression_depth != 0 and after_name in _AFTER_DECLARATION_NAME:
                        token = _NULLABLE_QUESTION
                    elif mark_operands and _ends_nullable_operand(name, after_name, tokens, pending):
                        token = _NULLABLE_OPERAND_QUESTION
                # A type literal or a generic tear-off can end a comparison.
                # Only at the outermost '>' does '? name =' start a branch.
                if previous in {'is', 'as', '==', '!=', '<=', '>=', '?.'} or (
                        previous in {'<', '>'} and expression_depth is None) or (
                        previous in {')', ']', '!'} and (
                            token in ('.', '<') or _is_packed_type_arguments(token))):
                    expression_depth = 0
                if expression_depth is not None:
                    if token == '<':
                        expression_depth += 1
                    elif token == '>' and expression_depth:
                        expression_depth -= 1
                    elif token in (';', '=', '=>', 'return') or (token == '{' and previous == ')'):
                        # A relational '<' has no matching '>'.
                        expression_depth = None
                    elif not expression_depth and not (
                            token in ('.', '!', '$') or token.isidentifier() or _is_packed_type_arguments(token)):
                        expression_depth = None
                previous = token
            yield token
            if not pending:
                break
            token = pending.popleft()


def _is_packed_type_arguments(token):
    return token[:1] == '<' and token.endswith('>')


def _peek_code_token(tokens, pending):
    for token in tokens:
        pending.append(token)
        if not _is_trivia(token):
            return token
    return ''


def _ends_nullable_operand(name, after_name, tokens, pending):
    if name not in _AFTER_NULLABLE_OPERAND and (after_name != 'in' or (
            # `in$x` is one name.
            _peek_code_token(tokens, pending) == '$' and pending[-2] == 'in')):
        return False
    return not any(map(_hides_code, pending))


def _hides_code(token):
    # The tokenizer ends a nested comment too early, and a line comment
    # at `\r` too late.
    return (token.startswith('/*') and '/*' in token[2:]
            or token.startswith('//') and '\r' in token[:-1])


def _is_trivia(token):
    return token.isspace() or token.startswith(('//', '/*'))


class DartStates(CLikeStates):  # pylint: disable=R0903
    """Dart declarations: => bodies, accessors, constructors, async/generators."""

    def __init__(self, context):
        super(DartStates, self).__init__(context)
        self._expr_nesting = 0
        self._init_list_depth = 0
        self._accessor_kind = None

    def _state_global(self, token):
        # factory/const are modifiers; they do not name a function.
        if token in ('factory', 'const'):
            return
        if token in ('get', 'set'):
            self._accessor_kind = token
            self._state = self._state_accessor_name
            return
        super(DartStates, self)._state_global(token)

    def _state_accessor_name(self, token):
        # get/set as ordinary identifiers (map.get, set.add) fall through.
        if token in ('.', '('):
            self._resume_get_or_set_as_name(token)
            return
        if token[0].isalpha() or token[0] == '_':
            is_setter = self._accessor_kind == 'set'
            self._accessor_kind = None
            name = token + ('=' if is_setter else '')
            self.context.try_new_function(name)
            if is_setter:
                self._state = self._state_function
            else:
                # Getters have no parameter list; body follows immediately.
                self._state = self._state_dec_to_imp
            return
        self._state = self._state_global
        self._resume_get_or_set_as_name(token)

    def _resume_get_or_set_as_name(self, token):
        kind = self._accessor_kind
        self._accessor_kind = None
        self.try_new_function(kind)
        self._state_function(token)

    def _current_type_name(self):
        prefix = self.context.with_namespace('')
        if prefix.endswith('::'):
            return prefix[:-2].split('::')[-1]
        return None

    def _state_function(self, token):
        # Point.named( — join when '.' follows a name matching the class.
        if token == '.' and self.context.current_function:
            type_name = self._current_type_name()
            if (type_name and
                    self.context.current_function.unqualified_name == type_name):
                self._state = self._state_named_constructor
                return
        super(DartStates, self)._state_function(token)

    def _state_named_constructor(self, token):
        if token[0].isalpha() or token[0] == '_':
            self.try_new_function(token)
            return
        self.next(self._state_global, token)

    def _enter_expression_body(self):
        self.context.confirm_new_function()
        # Claim function nesting now so a later switch/map `{` is bare,
        # not treated as the function's brace boundary.
        self.context.add_bare_nesting()
        self._expr_nesting = 0
        self._state = self._expression_body

    def _end_expression_body(self):
        self.context.pop_nesting()
        self._state = self._state_global

    def _state_dec_to_imp(self, token):
        # async / sync / async* / sync* sit between ) and { or =>.
        if token in ('async', 'sync', '*'):
            return
        if token == '=>':
            self._enter_expression_body()
            return
        if token == ':':
            self._init_list_depth = 0
            self._state = self._state_initialization_list
            return
        super(DartStates, self)._state_dec_to_imp(token)

    def _state_old_c_params(self, token):
        if token == '=>' and _ENDS_IN_GETTER.search(' '.join(self._saved_tokens[-3:])):
            # `@Deprecated('') int get size => 1;`: the words were a declaration.
            self._state = self._state_global
            for saved in self._saved_tokens + [token]:
                self._state(saved)
            return
        super(DartStates, self)._state_old_c_params(token)

    def _state_initialization_list(self, token):
        # Replace C++ init-list: at depth zero until '{', '=>', or ';'.
        if self._init_list_depth == 0:
            if token == '{':
                self.next(self._state_entering_imp, "{")
                return
            if token == '=>':
                self._enter_expression_body()
                return
            if token == ';':
                # Body-less declaration — not a function.
                self._state = self._state_global
                return
        if token in '{([':
            self._init_list_depth += 1
            return
        if token in ')]}':
            if self._init_list_depth > 0:
                self._init_list_depth -= 1

    def _expression_body(self, token):
        # Depth-tracked so nested (e) => … and containers do not end early.
        if token in '{([':
            self._expr_nesting += 1
            return
        if token in ')]}':
            if self._expr_nesting > 0:
                self._expr_nesting -= 1
            return
        if self._expr_nesting == 0 and token == ';':
            self._end_expression_body()

    def statemachine_before_return(self):
        if self._state == self._expression_body:
            self._end_expression_body()


class DartNestingStackStates(
        TemplateIdentifierNestingStackStates):  # pylint: disable=R0903
    """Nesting for Dart types, including mixin and enum (not extension)."""

    _TYPE_KEYWORDS = TemplateIdentifierNestingStackStates._TYPE_KEYWORDS + (
        "mixin", "enum")

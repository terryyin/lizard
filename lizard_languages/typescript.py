'''
Language parser for TypeScript
'''

from .code_reader import CodeReader, CodeStateMachine
from .clike import CCppCommentsMixin
from .javascript_functions import starts_statement
from .js_style_regex_expression import js_style_regex_expression
from .javascript_expression import TypeArgumentEnd, active_js_state
from .javascript_statements import ImpliedSemicolons, starts_statement_after_operand
from .javascript_templates import LINE_COMMENT, interpolation_code, template_tokens
from .typescript_preprocess import TypeScriptPreprocessMixin
from .typescript_states import TypeScriptStates
from .typescript_tokens import (
    JS_IDENTIFIER, JSTokenizer, NULLISH_COALESCING, OPTIONAL_ACCESS,
    OPTIONAL_NAME, Tokenizer, _COMMENT_STARTS, _MEMBER_ACCESS,
    _SIMPLE_TOKENS, _ends_a_number)


class TypeScriptReader(TypeScriptPreprocessMixin, CodeReader, CCppCommentsMixin):
    # pylint: disable=R0903

    has_do_while = True
    ext = ['ts']
    language_names = ['typescript', 'ts']
    semicolon_terminated_branches = True  # Includes implied semicolons.
    nested_functions_own_structures = True
    statements_outside_functions = True
    template_opening = '${'  # Opens one token of code and a '}'.
    # JS/TS split templates into '${' + expression tokens; only TSX/JSX keep
    # atomic templates that need a backtick scan on the fast path.
    _scan_atomic_templates = False
    _class_field_annotations = True
    _interpolation_observer = None

    # Separated condition categories
    _control_flow_keywords = {'if', 'for', 'while', 'catch'}
    _logical_operators = {'&&', '||', '??'}
    _case_keywords = {'case'}
    _ternary_operators = {'?'}
    reserved_operators = frozenset(('new',))

    _infix_continuations = frozenset((
        '&&', '||', '??', '==', '!=', '===', '!==', '<=', '>=', '<', '>',
        '+', '-', '*', '/', '%', '**', '&', '|', '^', '<<', '>>', '>>>'))

    @classmethod
    def continues_conditional(cls, previous, token, in_ternary):
        """A comparison needs its operand. A type argument list can end a statement."""
        if token in ('?', ':') or previous in ('?', ':'):
            return True
        return in_ternary and (
            token in cls._infix_continuations or
            previous in cls._infix_continuations and not isinstance(previous, TypeArgumentEnd))

    def __init__(self, context):
        super().__init__(context)
        self.context.class_field_annotations = self._class_field_annotations
        self.context.surely_typescript = True
        self.context.bare_recursive_functions = None
        self.parallel_states = [TypeScriptStates(context)]
        self._previous_token = None
        self._implied_semicolons = None

    def implied_semicolons(self, tokens):
        """For the extensions: the tokens, and the finder of the places
        where a statement ends without a ';'.  The first extension that
        asks starts the finder, and the next ones read the same finder.
        An extension asks when it gets the tokens, before it reads one,
        and reads the tokens that it gets back."""
        if self._implied_semicolons is None:
            self._implied_semicolons = ImpliedSemicolons()
            tokens = self._implied_semicolons.read(tokens, self.context)
        return tokens, self._implied_semicolons

    starts_statement_after_operand = staticmethod(starts_statement_after_operand)

    def grouped_logical_object_owner(self):
        """Return the enclosing function when this brace ends a provisional signature."""
        context = self.context
        if not getattr(context.current_function, 'optimistic', False):
            return None
        states = self.parallel_states
        if not states or not isinstance(states[0], TypeScriptStates):
            return None
        state = active_js_state(states[0])
        if (context.stacked_functions and state._state == state._dec
                and state._expression_operand('{')):
            return context.stacked_functions[-1]
        return None

    def script_tokens(self, code):
        """Tokens of a piece of code; Vue tokenizes its files as markup."""
        return self.generate_tokens(code)

    def observe_interpolations(self, observer):
        """Share the CCN scan without exposing the inner tokens to other metrics."""
        self._interpolation_observer = observer

    @staticmethod
    def starts_new_logical_sequence(previous, token):
        return previous and previous.endswith('`') and starts_statement(token)

    def _count_interpolation_conditions(self, token, in_expression):
        if getattr(token, 'is_type_argument', False):
            return  # A template literal type has no runtime conditions.
        # Re-tokenize opaque interpolation spans; keyword members stay non-
        # conditions the same way as on the outer token stream (#546).
        conditions = self.conditions
        earlier = previous = None
        observe = self._interpolation_observer
        emit = observe is not None and ('?' in token or '&&' in token or '||' in token)
        expression = [] if emit else None
        for part in interpolation_code(token, in_expression, delimiters=emit):
            if isinstance(part, str):
                expression.append(part)
                continue
            start, end = part
            for inner in self.script_tokens(token[start:end]):
                # A word after a dot names a member; `1. ? a : b` is a ternary.
                if (inner in conditions and (previous not in _MEMBER_ACCESS
                                             or not inner[0].isalpha())):
                    self.context.add_condition()
                if (inner == '\n' and previous == '.'
                        and _ends_a_number(earlier)):
                    previous = inner    # the same rule as in preprocess
                elif not (inner.isspace()
                          or inner.startswith(_COMMENT_STARTS)):
                    earlier, previous = previous, inner
                    if emit:
                        expression.append(inner)
        if emit:
            observe(TypeScriptStates.interpolation_tokens(self.context, expression))

    def _count_conditions_from_token(self, previous, token):
        # Split JS/TS exposes '${' then the expression; atomic TSX/JSX
        # templates keep the whole backtick token.
        if previous == '${':
            self._count_interpolation_conditions(token, True)
        elif (type(self)._scan_atomic_templates
                and token[:1] == '`' and '${' in token):
            self._count_interpolation_conditions(token, False)

    def process_token(self, token):
        # Count conditions written inside template interpolations (opaque
        # to the outer stream).
        previous = self._previous_token
        self._previous_token = token
        self._count_conditions_from_token(previous, token)
        return False

    def __call__(self, tokens, reader):
        # Custom hooks and state configurations retain the generic protocol.
        # TypeScriptReader.process_token only adds interpolation conditions
        # and always returns False, so the fast path may keep calling it.
        # Instance or subclass hooks still fall back to CodeReader.__call__.
        states = self.parallel_states
        allowed_process = (
            CodeReader.process_token, TypeScriptReader.process_token)
        if (type(states) not in (list, tuple) or len(states) != 1
                or type(states[0]) is not TypeScriptStates
                or getattr(states[0], '_binding_candidate', False) is not None
                or type(self).process_token not in allowed_process
                or getattr(self.process_token, '__func__', None)
                not in allowed_process):
            yield from CodeReader.__call__(self, tokens, reader)
            return
        self.context = reader.context
        state = states[0]
        # Binding candidates are children and retain their own wrapper.
        consume = CodeStateMachine.__call__.__get__(state)
        previous = self._previous_token
        # Bind once on this hot path: ordinary JS/TS tokens pay only the
        # after_interpolation / '${' checks (no per-token helper call).
        # TSX/JSX keep the atomic backtick scan on the rare path.
        after_interpolation = previous == '${'
        scan_atomic = type(self)._scan_atomic_templates
        for token in tokens:
            # A template can start an arrow body. Enter the callback
            # before charging it for conditions in the template.
            consume(token)
            if after_interpolation:
                self._count_interpolation_conditions(token, True)
                after_interpolation = False
            elif token == '${':
                after_interpolation = True
            elif scan_atomic and token[:1] == '`' and '${' in token:
                self._count_interpolation_conditions(token, False)
            previous = token
            yield token
        self._previous_token = previous
        state.statemachine_before_return()
        self.eof()

    @staticmethod
    def code_tokens(tokens):
        """The tokens that are code; embedding readers (Vue) narrow them."""
        return tokens

    @staticmethod
    @js_style_regex_expression
    def generate_tokens(source_code, addition='', token_class=None):
        # Line comment, private method (#), optional name (?), dollar
        # identifiers, nullish (??).
        addition = (addition + _SIMPLE_TOKENS + "|" + LINE_COMMENT + r"|(?:#\w+)"
                    + OPTIONAL_NAME + JS_IDENTIFIER + NULLISH_COALESCING
                    + OPTIONAL_ACCESS)
        return template_tokens(source_code, addition, token_class)

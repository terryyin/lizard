'''
Language parser for TypeScript
'''

from itertools import islice, tee

from .code_reader import CodeReader, CodeStateMachine, MemberName
from .clike import CCppCommentsMixin
from .javascript_functions import starts_statement
from .js_style_regex_expression import js_style_regex_expression
from .javascript_bindings import (
    JavaScriptBindings, OptionalCallBinding, UsingDeclaration, recursive_var_scope)
from .typescript_type_annotation import (
    TypeAliasContext, TypeAliasName, TypeArguments, TypeScriptTypeAnnotationStates,
    followed_by_new_statement, packed_type_arguments)
from .typescript_states import TypeScriptStates
from .typescript_signatures import (
    is_generator_method,
    ArrowParameterOpen, ArrowTypeParameter, ReturnTypeColon,
    arrow_type_parameter_bounds, constructor_has_function_type, is_arrow_parameter_group,
    is_grouped_property_value, return_type_colon)
from .javascript_templates import LINE_COMMENT, interpolation_code, template_tokens
from .javascript_expression import (
    TypeArgumentEnd, active_js_state, awaiting_function_body, end_before_line_token)
from .javascript_statements import ImpliedSemicolons, starts_statement_after_operand

# Match whitespace and single delimiters before trying names and operators.
# Custom patterns and regex literals can include spaces, so they go first.
_SIMPLE_TOKENS = r"|[(){}\[\],;\n]|[^\S\n]+"
# One token, so each ? in ?? is not its own ternary decision.
NULLISH_COALESCING = r"|(?:\?\?)"
OPTIONAL_ACCESS = r"|(?:\?\.(?!\d))"
# An optional member or parameter, "name?: T", "'a-b'?: T" or "f(a?)"; in
# "x?y:0" the "?" opens a ternary.
OPTIONAL_NAME = (r"|(?:(?:\w+|\"(?:\\.|[^\"\\])*\"|\'(?:\\.|[^\'\\])*\')"
                 r"\?(?=\s*(?:[:,)]|\Z)))")
# JavaScript identifiers can contain dollar signs as well as word characters.
# Keep the braces of a Unicode escape out of block and JSX tag detection.
# The preceding backslash still marks the start of an escaped member.
JS_IDENTIFIER = r"|(?:(?<=\\)u\{[0-9a-fA-F]+\}|[\w$]+)"


class Tokenizer(object):
    def __init__(self):
        self.sub_tokenizer = None
        self._ended = False
        self._aborted = False

    def __call__(self, token):
        if self.sub_tokenizer:
            yield from self._sub_tokens(token)
            if self.sub_tokenizer._ended:
                self.sub_tokenizer = None
            return
        for tok in self.process_token(token):
            yield tok

    def _sub_tokens(self, token):
        yield from self.sub_tokenizer(token)

    def stop(self):
        self._ended = True

    def process_token(self, token):
        pass


class JSTokenizer(Tokenizer):
    def __init__(self):
        super().__init__()
        self.depth = 1

    def _sub_tokens(self, token):
        for tok in self.sub_tokenizer(token):
            if self.sub_tokenizer._aborted:
                # An aborted JSX candidate is ordinary JavaScript. Its
                # emitted braces still belong to this tokenizer.
                yield from JSTokenizer.process_token(self, tok)
            else:
                yield tok

    def process_token(self, token):
        if token == "{":
            self.depth += 1
        elif token == "}":
            self.depth -= 1
            if self.depth == 0:
                self.stop()
                return
        yield token


class _ConstructorTypeOpen(str):
    """The opening angle of constructor arguments containing a function type."""

    is_constructor_type = True


class _NonRuntimeQuestion(str):
    """A type question mark excluded by optional-aware metric consumers."""

    is_optional = True


class _MappedTypeQuestion(_NonRuntimeQuestion):
    """A mapped type modifier that also stays out of the CCN counter."""

    is_member_name = True


_NON_RUNTIME_QUESTION = _NonRuntimeQuestion('?')
_MAPPED_TYPE_QUESTION = _MappedTypeQuestion('?')
_ANNOTATION_PUNCTUATION = frozenset(('?', ':'))


class _MemberName(str):
    """A keyword that names a member, `promise.catch(f)`, `{ if: a }` or
    `catch(e) {}` in a class, which no metric counts as a structure."""

    is_member_name = True


_MEMBER_ACCESS = ('.', '?.')
_COMMENT_STARTS = ('//', '/*')
# The tokens that preprocess looks at, in one set for the hot loop.
_MARKED_PUNCTUATION = _ANNOTATION_PUNCTUATION | frozenset(_MEMBER_ACCESS)
# With the reader's conditions: the keywords that a metric counts as a
# structure or a jump.
_STRUCTURE_KEYWORDS = frozenset((
    'else', 'do', 'switch', 'try', 'finally', 'break', 'continue', 'with'))


_GENERIC_ARROW_PREFIXES = frozenset((
    None, '(', '[', ',', '=', 'async', 'return', 'default', '?', ':'))
_NAMED_KEYWORDS = frozenset(('function',))
# After a keyword, these show that it names a member: `{ if: a }`,
# `catch = (e) => e`.  The start of a method's parameters, `catch(e)` or
# `catch<T>(e: T)`, shows it only at the start of a member.  TSX reads
# `<T>` as one token.
_NAME_FOLLOWERS = frozenset((':', '='))
_PARAMETER_STARTS = frozenset(('(', '<'))


def _ends_a_number(token):
    """Whether a '.' after this token is a decimal point, `1_000.`."""
    return bool(token) and token[0].isdigit() and token.replace(
        '_', '').isdigit()


def _read_type_arguments(arguments, token, state):
    if arguments is not None:
        remaining, closed = arguments(token)
        return remaining, closed, arguments.simple
    if token == '<':
        return (TypeArguments() if state.type_argument_context() else None), False, False
    return None, packed_type_arguments(token) and state.type_argument_context(), True


class TypeScriptReader(CodeReader, CCppCommentsMixin):
    # pylint: disable=R0903

    has_do_while = True
    ext = ['ts']
    language_names = ['typescript', 'ts']
    semicolon_terminated_branches = True  # Includes implied semicolons.
    # JS/TS split templates into '${' + expression tokens; only TSX/JSX keep
    # atomic templates that need a backtick scan on the fast path.
    _scan_atomic_templates = False
    _class_field_annotations = True
    _interpolation_observer = None

    # Separated condition categories
    _control_flow_keywords = {'if', 'elseif', 'for', 'while', 'catch'}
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

    def _type_member_name(self, state, keyword):
        if self.context.class_field_annotations and state.type_literal_context():
            return _MemberName(keyword)
        return keyword

    def preprocess(self, tokens):
        """Drop spaces, and offer each line's first code token to the
        innermost open expression arrow (or optimistic signature) before
        any counter charges it.  Offer the code token after a signature to
        its state in the same way.  Mark a keyword after '.' or '?.' as the
        name of a member, and a keyword that the next token shows to be one.

        A '\n' is consumed by line_counter, and comments by comment_counter,
        before the state machine sees them, so expression_arrows cannot
        change between a newline and the next code token."""
        arrows = self.context.expression_arrows = []
        signatures = self.context.ended_signatures = []
        line_start = False
        state = self.parallel_states[0]
        marked_punctuation = _MARKED_PUNCTUATION
        member_access_tokens = _MEMBER_ACCESS
        structure_keywords = (_STRUCTURE_KEYWORDS | self.control_flow_keywords
                              | self.case_keywords)
        # `{ function: f }` also needs the mark: the state reads `function`.
        name_keywords = structure_keywords | _NAMED_KEYWORDS
        member_access = False
        before_dot = ''
        # Mark operators after . or ?. without delaying a bare `new` for lookahead.
        structure_keywords |= self.reserved_operators
        keyword = None      # waits for the next token: `{ if: a }`
        tokens = iter(self.code_tokens(tokens))
        type_alias = None
        type_arguments = None
        special_tokens = marked_punctuation | name_keywords | {'(', 'type', 'export', 'using'}
        # A processor can read ahead before the cognitive counter starts.
        while True:
            for token in tokens:
                if type_alias is not None:
                    # Keep type-only angles out of statement detection even
                    # when the runtime reader has left a multiline alias.
                    if type_alias.read(token):
                        type_alias = None
                    elif type_alias.in_name and not token.startswith(_COMMENT_STARTS):
                        token = TypeAliasName(token)
                if not token.isspace():
                    if keyword is not None:
                        # `{ if: a }`, `catch = f`, `catch(e) {}` in a class
                        if token in _NAME_FOLLOWERS or (
                                token[0] in _PARAMETER_STARTS
                                and state.member_name_context(token)):
                            keyword = _MemberName(keyword)
                        yield self._type_member_name(state, keyword)
                        keyword = None
                    if token == 'new' and state.last_token == '*':
                        active = active_js_state(state)
                        if active.as_class:
                            # Neither a generator nor a product ends at the star.
                            line_start = False
                            tokens, lookahead = tee(tokens)
                            if is_generator_method(lookahead, active._ternary_depth):
                                token = _MemberName(token)
                            del lookahead
                            yield token
                            break
                    if line_start and not token.startswith(_COMMENT_STARTS):
                        line_start = False
                        end_before_line_token(state, arrows, token)
                    if signatures and not token.startswith(('//', '/*')):
                        if token == '?' and self.context.class_field_annotations:
                            signature = state.pending_async_parameter()
                            if signature is not None:
                                signatures.pop()
                                member_access = False
                                tokens, lookahead = tee(tokens)
                                follower = next((item for item in lookahead if not (
                                    item.isspace() or item.startswith(_COMMENT_STARTS))), None)
                                del lookahead
                                if follower in (':', ',', ')'):
                                    token = _NON_RUNTIME_QUESTION
                                else:
                                    signature._begin_grouped_async_expression()
                                yield token
                                break
                        signatures.pop().end_signature_before(token)
                    # Only TSX can pack '<Name>' into a single token.
                    # Ordinary tokens need neither type nor member dispatch.
                    if (type_arguments is None and not member_access
                            and token not in special_tokens and token[0] != '<'):
                        yield token
                        continue
                    if type_alias is not None and type_alias.in_body:
                        type_arguments = None
                    elif self.context.class_field_annotations:
                        if token == 'type' and type_alias is None:
                            type_alias = TypeAliasContext()
                        if type_arguments is not None or token[0] == '<':
                            type_arguments, closes_arguments, simple_arguments = _read_type_arguments(
                                type_arguments, token, state)
                            if closes_arguments:
                                tokens, lookahead = tee(tokens)
                                line_start = followed_by_new_statement(lookahead, simple_arguments)
                                del lookahead
                                member_access = False
                                yield TypeArgumentEnd(token) if line_start else token
                                break
                    if member_access and token in structure_keywords:
                        token = _MemberName(token)
                        member_access = False
                    elif token in marked_punctuation:
                        if token == ':':
                            token = state.conditional_colon(token)
                        # `1..catch`: the number and each dot are tokens.
                        member_access = token in member_access_tokens
                        if token == '?' and self.context.class_field_annotations:
                            if state.optional_member_context() or state.return_type_question():
                                token = _NON_RUNTIME_QUESTION
                            elif state.last_token in (']', '+', '-'):
                                tokens, lookahead = tee(tokens)
                                if _mapped_type_modifier(lookahead):
                                    token = _MAPPED_TYPE_QUESTION
                                del lookahead
                                yield token
                                break
                        elif token == ':' and state.last_token == ')':
                            annotation = state.return_annotation_context()
                            if annotation is not None:
                                depth, unambiguous_signature = annotation
                                if unambiguous_signature and not depth:
                                    token = ReturnTypeColon(token)
                                else:
                                    tokens, lookahead = tee(tokens)
                                    if return_type_colon(lookahead, depth):
                                        token = ReturnTypeColon(token)
                                    del lookahead
                                    yield token
                                    # Resume with the buffered iterator.
                                    break
                        elif member_access:
                            before_dot = token == '.' and state.last_token
                            if token == '?.' and self.context.bare_recursive_functions:
                                token = self._mark_optional_call_binding(token, state)
                                if (self.context.class_field_annotations
                                        and isinstance(token, OptionalCallBinding)):
                                    tokens, lookahead = tee(tokens)
                                    token.has_type_arguments = self._optional_type_argument_call(lookahead)
                                    del lookahead
                                    yield token
                                    break
                    elif (token == 'using' and not member_access
                          and self.context.bare_recursive_functions is not None):
                        tokens, lookahead = tee(tokens)
                        if self._starts_using_declaration(lookahead, state):
                            token = UsingDeclaration(token)
                        del lookahead
                        yield token
                        break
                    elif (token == '<' and self.context.class_field_annotations
                          and active_js_state(state)._prev_token == 'new'):
                        tokens, lookahead = tee(tokens)
                        if constructor_has_function_type(lookahead):
                            token = _ConstructorTypeOpen(token)
                        del lookahead
                        yield token
                        break
                    elif (token == '<' and state.last_token == 'async'
                          and self.context.class_field_annotations):
                        arrow_state = state.generic_async_arrow()
                        if arrow_state is not None:
                            tokens, lookahead = tee(tokens)
                            bounds = arrow_type_parameter_bounds(
                                lookahead, arrow_state._ternary_depth)
                            del lookahead
                            if bounds is None:
                                yield token
                            else:
                                yield ArrowTypeParameter(token)
                                _, formal_open = bounds
                                for item in islice(tokens, formal_open):
                                    if item == '\n' or item.startswith(_COMMENT_STARTS):
                                        yield item
                                    elif not item.isspace():
                                        yield ArrowTypeParameter(item)
                                yield ArrowParameterOpen(next(tokens))
                            break
                    elif token == '(' and state.last_token in (':', '=', 'async', '>'):
                        previous = state.last_token
                        property_state = (state.pending_property_arrow()
                                          if previous in (':', 'async') else None)
                        arrow_state = property_state
                        if arrow_state is None and previous != ':':
                            arrow_state = state.parameter_initializer_arrow(previous)
                        if arrow_state is not None:
                            tokens, lookahead = tee(tokens)
                            if previous == ':':
                                if is_grouped_property_value(lookahead):
                                    property_state.function_name = ''
                            elif is_arrow_parameter_group(
                                    lookahead, self.context.class_field_annotations,
                                    arrow_state._ternary_depth):
                                token = ArrowParameterOpen(token)
                            elif property_state is not None:
                                # Here async names the callee, not a modifier.
                                property_state.function_name = ''
                            del lookahead
                            yield token
                            break
                    else:
                        if member_access and not token.startswith(
                                _COMMENT_STARTS):   # `p./* note */catch`
                            member_access = False
                        if token in name_keywords:
                            keyword = token
                            continue
                    if (token == '<' and self.context.class_field_annotations
                            and state.last_token in _GENERIC_ARROW_PREFIXES):
                        # The async signature path above gets first choice.
                        active = active_js_state(state)
                        initializer = (state.parameter_initializer_arrow('=')
                                       if state.last_token == '=' else None)
                        if initializer is not None or active._state == active._state_global:
                            tokens, lookahead = tee(tokens)
                            bounds = arrow_type_parameter_bounds(
                                lookahead, (initializer or active)._ternary_depth,
                                require_type_syntax=True)
                            del lookahead
                            if bounds is None:
                                yield token
                            else:
                                yield ArrowTypeParameter(token)
                                yield from self._arrow_type_parameters(tokens, bounds, initializer)
                            break
                    yield token
                elif token == '\n':
                    if keyword is not None:
                        yield self._type_member_name(state, keyword)
                        keyword = None
                    if member_access and _ends_a_number(before_dot):
                        # `1.` before a line break ends a number. On one
                        # line, `1 .if` and `1.5.if` name a member.
                        member_access = False
                    if arrows or awaiting_function_body(state):
                        line_start = True
                    yield token
            else:
                if keyword is not None:
                    yield self._type_member_name(state, keyword)
                return

    @staticmethod
    def _arrow_type_parameters(tokens, bounds, initializer):
        type_close, formal_open = bounds
        for index, item in enumerate(islice(tokens, formal_open)):
            if item == '\n' or item.startswith(_COMMENT_STARTS):
                yield item
            elif not item.isspace():
                yield ArrowTypeParameter(item) if index < type_close else item
        # Only parameter initializers need an explicit formal-list marker.
        if initializer is not None:
            yield ArrowParameterOpen(next(tokens))

    @staticmethod
    def _optional_type_argument_call(tokens):
        """After `?.`, check that the type arguments end at a call."""
        code = (token for token in tokens
                if not token.isspace() and not token.startswith(('//', '/*')))
        first = next(code, '')
        if first != '<':
            # TSX can tokenize a simple type argument as a single token.
            return first.startswith('<') and first.endswith('>') and next(code, '') == '('

        pairs = TypeScriptTypeAnnotationStates.BRACKETS
        closing = ['>']
        for token in code:
            if token in pairs:
                closing.append(pairs[token])
            elif token == closing[-1]:
                closing.pop()
                if not closing:
                    return next(code, '') == '('
            elif token in (')', ']', '}', '>') or (token == ';' and len(closing) == 1):
                break
        return False

    @staticmethod
    def _starts_using_declaration(tokens, state):
        for binding in tokens:
            if any(line_break in binding for line_break in ('\n', '\r', '\u2028', '\u2029')):
                return False
            if not binding.isspace() and not binding.startswith(_COMMENT_STARTS):
                break
        else:
            return False
        if not binding.replace('$', '_').isidentifier():
            return False
        follower = next((token for token in tokens
                         if not token.isspace() and not token.startswith(_COMMENT_STARTS)), '')
        if follower != 'of' or binding == 'of':
            return follower in ('=', ':')
        return state.starts_for_binding()

    def _mark_optional_call_binding(self, token, state):
        functions = self.context.bare_recursive_functions
        name = state.last_token
        function = self.context.current_function
        if getattr(function, 'optimistic', False) and function not in functions:
            function = self.context.stacked_functions[-1]
        if name != function.unqualified_name or function not in functions:
            return token
        scopes = [recursive_var_scope(self.context)]
        while isinstance(state, TypeScriptStates):
            scopes.append(state.recursive_local_scope())
            if state.recursive_statement_scope:
                scopes.append(state.recursive_statement_scope.functions)
            state = state._state
        return OptionalCallBinding(token, function, scopes)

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


def _mapped_type_modifier(tokens):
    # A ternary must have an operand before its colon or closing delimiter.
    for token in tokens:
        if not token.isspace() and not token.startswith(_COMMENT_STARTS):
            return token in (':', ';', '}')
    return False

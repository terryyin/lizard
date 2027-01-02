"""State machine for Rust functions, match arms and conditions."""

from .code_reader import MemberName
from .golike import GoLikeStates


class RustStates(GoLikeStates):  # pylint: disable=R0903
    # Rust has no Go type declarations. In macros, `$type` can precede a body.
    TYPE_KEYWORD = None
    FUNC_KEYWORD = 'fn'
    # In a match subject, a `{` after one of these opens a block.
    _SUBJECT_BLOCK_KEYWORDS = frozenset((
        'unsafe', 'else', 'loop', 'async', 'move', 'const', '!'))
    # In a match subject, each of these takes an expression, then a block.
    _SUBJECT_KEYWORDS_BEFORE_BLOCK = frozenset(('if', 'while', 'for', 'match'))
    # In a match arm, an `if` after one of these is not a guard.
    _OPERAND_KEYWORDS = frozenset((
        'return', 'break', 'yield', 'become', 'match', 'while', 'if', 'in', 'else', 'mut'))
    # In a pattern, one of these comes before the last name or number.
    # The first arm has no token before it.
    _BEFORE_PATTERN_NAME = frozenset((
        '', ',', '}', '|', '::', '&', '&&', '@', '-', '..', '...', '..=', 'ref', 'mut'))
    # Whether an `if` outside parentheses came after the last such `=>`.
    _guarded = False
    # In match arms, the token before the last one.
    _token_before_last = ''
    # Whether a macro variable came after the last `,` or `}`. It can be
    # an operator: 1 $plus if a { 1 } else { 2 }. The `if` or `=>` can also separate
    # repetitions: 1 $($part)if+ { 1 } else { 2 }.
    _after_macro_variable = False

    def __init__(self, context, in_match_arms=False):
        super().__init__(context)
        self._forgive_enclosing = (context.forgive
                                   and context.current_function is not context.global_pseudo_function)
        self._in_match_arms = in_match_arms
        self._seen_match_arm = False
        self._match_subject_nesting = 0
        self._match_subject_blocks = 0
        # Paren depth of each `if` still waiting for its body, innermost last.
        self._if_body_depths = []
        self._else_pending = False
        self._paren_depth = 0

    def starts_match_arm(self, token):
        """Whether this "if" or "=>" is the first one of a match arm.

        The state has not read the token yet.
        """
        state = self
        while isinstance(state._state, RustStates):
            state = state._state
        if (not state._in_match_arms or state._paren_depth or state._after_macro_variable
                or state._state != state._state_global):
            return False
        if token == '=>':
            return not state._guarded
        # The "if" of a guard follows a pattern. Any other "if" starts an operand.
        # It can end the range `0..if a { 1 } else { 2 }`, so a `..` does not tell.
        last = state.last_token
        if last is None:
            return False
        if not (last[-1].isalnum() or last[-1] == '_'):
            return last[-1] in ')]}"\'#'
        # A label can also come before an operand: break 'label if a { 1 } else { 2 }.
        return (last[0] != "'" and last not in self._OPERAND_KEYWORDS
                and state._token_before_last in self._BEFORE_PATTERN_NAME)

    def _state_global(self, token):
        if self._in_match_arms and not self._paren_depth:
            self._token_before_last = self.last_token or ''
            # `quote!` uses `#` for its variables.
            if token[0] in '$#':
                self._after_macro_variable = True
            elif self.last_token in (',', '}') and token[0] not in '*+':
                self._after_macro_variable = False
        if token == '=>':
            if self._in_match_arms:
                if self._seen_match_arm:
                    self.context.add_condition()
                self._seen_match_arm = True
                if not (self._paren_depth or self._after_macro_variable):
                    self._guarded = False
            return
        if token == 'fn' and isinstance(token, MemberName):
            return  # Token![fn] declares no function.
        if token == 'match':
            self._match_subject_nesting = 0
            self._match_subject_blocks = 0
            self._state = self._match_subject
            return
        if self._count_let_else(token):
            return
        super()._state_global(token)

    def _function_name(self, token):
        if token == '(':
            # A bare function type has no name between `fn` and `(`.
            self._fold_signature()
            self.next(self._state_global, token)
        else:
            super()._function_name(token)

    _SIGNATURE_CLOSERS = {'(': ')', '[': ']', '{': '}', '<': '>'}

    def _skip_type_parameters(self, token):
        self._open_signature_group(token, in_type_parameters=True)

    def _expect_function_impl(self, token):
        if token == '{':
            super()._expect_function_impl(token)
        elif token in ('[', '(', '<'):
            self._open_signature_group(token)
        elif token == '!' and (self.last_token.isidentifier() or self.last_token.startswith('r#')):
            self.next(self._after_type_macro_bang)
        elif token in (';', ')', ']', '}'):
            # A macro can end after a signature without a semicolon.
            # Its closing delimiter still belongs to the enclosing scope.
            self._fold_signature()
            if not self._forgive_enclosing:
                self.context.forgive = False
            self.next(self._state_global, token)

    def _after_type_macro_bang(self, token):
        if token == '{':
            self._open_signature_group(token)
        else:
            self.next(self._expect_function_impl, token)

    def _open_signature_group(self, token, in_type_parameters=False):
        after_group = (self._expect_function_dec if in_type_parameters
                       else self._expect_function_impl)
        ends = [self._SIGNATURE_CLOSERS[token]]

        def read_group(token):
            expected = ends[-1]
            if token == expected:
                ends.pop()
                if not ends:
                    self.next(after_group)
            elif expected == '>' and token in (')', ']', '}'):
                # Macro input can end with a partial type like `Vec<`.
                # The closing delimiter belongs to the enclosing scope.
                self._fold_signature()
                self.next(self._state_global, token)
            elif token in ('[', '(', '{') or (token == '<' and expected == '>'):
                # Angles can be operators inside a const block or macro.
                ends.append(self._SIGNATURE_CLOSERS[token])

        self.next(read_group)

    def _fold_signature(self):
        self.fold_into_enclosing_function()
        # The enclosing scope already counted the opening `fn` token.
        self.context.current_function.nloc -= 1
        self.context.current_function.token_count -= 1

    def _function_impl(self, token):
        # A full function body consumes the pending forgiveness.
        self._forgive_enclosing = False
        super()._function_impl(token)

    # Brackets that group the type or pattern of one parameter.
    _PARAMETER_OPENERS = frozenset(('(', '[', '{', '<'))
    _PARAMETER_CLOSERS = frozenset((')', ']', '}', '>'))
    _parameter_nesting = 0

    @GoLikeStates.read_inside_brackets_then("()", '_expect_function_impl')
    def _function_dec(self, token):
        if token == '(' and self.br_count == 1:
            self._parameter_nesting = 0
            return
        if token in self._PARAMETER_OPENERS and (
                # Generic arguments follow a name: Vec<T>, for<'a>.
                # Otherwise `<` compares, as in [u8; (1 < 2) as usize].
                token != '<' or self.last_token.isidentifier()):
            self._parameter_nesting += 1
        elif token in self._PARAMETER_CLOSERS and self._parameter_nesting:
            self._parameter_nesting -= 1
        function = self.context.current_function
        if token in ('(', ')'):
            return
        if token == ',' and self._parameter_nesting and function.full_parameters:
            # A comma inside one parameter, as in HashMap<K, V>,
            # Fn(i32, i32) or (a, b): (u8, u8), does not start another.
            function.full_parameters[-1] += " ,"
            self.context.add_to_long_function_name(" ,")
        else:
            self.context.parameter(token)

    def _count_let_else(self, token):
        """Count `let ... else`. The `else` of an `if` is not another condition.

        Brace bodies are separate state machines, so an `if` and its `else`
        are both seen here with the body omitted. The body is the `{` that
        returns to the parenthesis depth where that `if` began.
        """
        if token != 'else':
            self._else_pending = False
        if token in '([':
            self._paren_depth += 1
        elif token in ')]' and self._paren_depth:
            self._paren_depth -= 1
        if token == 'else' and not isinstance(token, MemberName):
            if not self._else_pending:
                self.context.add_condition()
            self._else_pending = False
            return True
        if token == 'if' and not isinstance(token, MemberName):
            self._if_body_depths.append(self._paren_depth)
            if not self._paren_depth:
                self._guarded = True
            return False
        if (token == '{' and self._if_body_depths
                and self._paren_depth == self._if_body_depths[-1]):
            self._if_body_depths.pop()
            self.sub_state(self.statemachine_clone(), self._if_body_closed)
            return True
        return False

    def _if_body_closed(self):
        self._else_pending = True

    def _match_subject(self, token):
        if token in ('(', '['):
            self._match_subject_nesting += 1
        elif token in (')', ']', '}', ';') and not self._match_subject_nesting:
            # No arms: a `match` among the tokens of a macro,
            # as in quote! { match #value #arms; }
            self.next(self._state_global, token)
        elif token in (')', ']', '}'):
            self._match_subject_nesting -= 1
        elif token == '{':
            if (self._match_subject_nesting
                    or self.last_token in self._SUBJECT_BLOCK_KEYWORDS):
                # A block inside the subject: match unsafe { f() } { .. }
                self._match_subject_nesting += 1
            elif self._match_subject_blocks:
                # The block of an `if` in the subject:
                # match if a { 1 } else { 2 } { .. }
                self._match_subject_blocks -= 1
                self._match_subject_nesting += 1
            else:
                self.sub_state(
                    RustStates(self.context, in_match_arms=True),
                    self._end_match)
        elif (token in self._SUBJECT_KEYWORDS_BEFORE_BLOCK
              and not self._match_subject_nesting
              and not getattr(token, 'is_member_name', False)):
            self._match_subject_blocks += 1

    def _end_match(self):
        self.next(self._state_global)

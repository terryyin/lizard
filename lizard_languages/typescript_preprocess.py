"""Preprocess TypeScript tokens before the state machine counts them."""

from itertools import tee

from .javascript_expression import (
    TypeArgumentEnd, active_js_state, awaiting_line_token,
    end_before_line_token, mark_class_field_semicolon, mark_class_field_start)
from .typescript_signatures import (
    ArrowParameterOpen, ReturnTypeColon, constructor_has_function_type,
    is_arrow_parameter_group, is_generator_method,
    is_grouped_property_value, return_type_colon)
from .typescript_tokens import (
    _COMMENT_STARTS, _ConstructorTypeOpen, _EXPORT_FOLLOWERS, _MAPPED_TYPE_QUESTION,
    _MARKED_PUNCTUATION, _MEMBER_ACCESS, _MemberName, _NAMED_KEYWORDS,
    _NAME_FOLLOWERS, _NON_RUNTIME_QUESTION, _PARAMETER_STARTS,
    _STRUCTURE_KEYWORDS, _TYPE_ARGUMENT_COMMA, _ends_a_number)
from .typescript_type_alias import TypeAliasContext, TypeAliasName
from .typescript_type_arguments import followed_by_new_statement
from .typescript_type_lookahead import (
    _mapped_type_modifier, _read_type_arguments, confirmed_call_type_list,
    generic_arrow_markup, read_call_angle)


class TypeScriptPreprocessMixin:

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
        export_prefix = ''
        member_access = False
        before_dot = ''
        # Mark operators after . or ?. without delaying a bare `new` for lookahead.
        structure_keywords |= self.reserved_operators
        keyword = None      # waits for the next token: `{ if: a }`
        tokens = iter(self.code_tokens(tokens))
        type_alias = None
        type_arguments, mark_call_commas = None, False
        special_tokens = marked_punctuation | name_keywords | {'(', 'type', 'export'}
        if not self.context.class_field_annotations:
            special_tokens |= {'class'}
        while True:
            for token in tokens:
                call_type_open = False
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
                        token = mark_class_field_start(state, token)
                        line_start = False
                        end_before_line_token(state, arrows, token)
                    if export_prefix and not token.startswith(_COMMENT_STARTS):
                        if export_prefix in ('{', 'as') and token in structure_keywords:
                            token = _MemberName(token)
                        if export_prefix != '{' or token == '}':
                            export_prefix = (
                                token if token in _EXPORT_FOLLOWERS.get(export_prefix, ()) else '')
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
                    alias_body = (type_alias is not None and type_alias.in_body
                                  and not mark_call_commas)
                    if alias_body:
                        type_arguments = None
                        call_type_open = token == '<'
                    elif self.context.class_field_annotations:
                        if token == 'type' and type_alias is None:
                            type_alias = TypeAliasContext()
                        if type_arguments is not None or token[0] == '<':
                            call_type_open = token == '<'
                            type_arguments, closes_arguments, simple_arguments = _read_type_arguments(
                                type_arguments, token, state)
                            if not type_arguments or closes_arguments:
                                mark_call_commas = call_type_open = False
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
                                    break
                        elif member_access:
                            before_dot = token == '.' and state.last_token
                    elif (token == '<' and self.context.class_field_annotations
                          and active_js_state(state)._prev_token == 'new'):
                        if call_type_open and state.property_value_context():
                            tokens, _, marked = confirmed_call_type_list(tokens, state)
                            if marked is not None:
                                type_arguments = None
                                yield from marked
                                break
                        tokens, lookahead = tee(tokens)
                        if constructor_has_function_type(lookahead):
                            token = _ConstructorTypeOpen(token)
                        del lookahead
                        yield token
                        break
                    elif (call_type_open and not member_access
                          or token == '<' and state.last_token == 'async'
                          and self.context.class_field_annotations):
                        tokens, type_arguments, confirmed, marked = read_call_angle(
                            tokens, state, type_arguments, member_access)
                        mark_call_commas = mark_call_commas or confirmed
                        yield from marked or (token,)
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
                                property_state.function_name = ''
                            del lookahead
                            yield token
                            break
                    else:
                        if token == 'class':
                            special_tokens |= {';'}     # It can end a field.
                        elif token == ';':
                            token = mark_class_field_semicolon(state, token)
                        if member_access and not token.startswith(
                                _COMMENT_STARTS):   # `p./* note */catch`
                            if token == 'return':
                                token = _MemberName(token)
                            member_access = False
                        elif (not export_prefix and token == 'export'
                              and not getattr(token, 'is_jsx_markup', False)):
                            export_prefix = token
                        if token in name_keywords and not isinstance(token, _MemberName):
                            keyword = token
                            continue
                        if token == '<' and self.context.class_field_annotations:
                            generic = generic_arrow_markup(tokens, state)
                            if generic is not None:
                                tokens, marked = generic
                                yield from marked
                                break
                    if (mark_call_commas and token == ','
                            and type_arguments is not None):
                        token = _TYPE_ARGUMENT_COMMA
                    yield token
                elif token == '\n':
                    if keyword is not None:
                        yield self._type_member_name(state, keyword)
                        keyword = None
                    if member_access and _ends_a_number(before_dot):
                        member_access = False
                    if arrows or awaiting_line_token(state):
                        line_start = True
                    yield token
            else:
                if keyword is not None:
                    yield self._type_member_name(state, keyword)
                return

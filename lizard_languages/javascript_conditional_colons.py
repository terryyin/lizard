"""JavaScript conditional and case label colons, and the runtime tokens of an
interpolation that can own them."""

from lizard_core.file_info_builder import FileInfoBuilder

from .javascript_expression import active_js_state
from .typescript_type_annotation import TypeScriptTypeAnnotationStates


class _ConditionalColon(str):
    """The separator between a conditional expression's two arms."""

    is_conditional_colon = True


class _ArrowEndingColon(_ConditionalColon):
    """A conditional separator that also ends the preceding arrow body."""

    ends_arrow_body = True


class _CaseLabelColon(str):
    """The separator between a switch case label and its body."""

    is_case_label_colon = True


class _ArrowEndingCaseLabelColon(_CaseLabelColon):
    ends_arrow_body = True


_CONDITIONAL_COLON = _ConditionalColon(':')
_ARROW_ENDING_COLON = _ArrowEndingColon(':')
_CASE_LABEL_COLON = _CaseLabelColon(':')
_ARROW_ENDING_CASE_LABEL_COLON = _ArrowEndingCaseLabelColon(':')


class JavaScriptConditionalColonsMixin:
    @classmethod
    def interpolation_tokens(cls, source, tokens):
        """A callback in an interpolation owns its own decisions. Keep its
        functions out of the source file and use the normal expression states
        to distinguish conditional colons from property colons."""
        typed = source.class_field_annotations
        if typed and 'extends' in tokens:
            tokens = list(_without_conditional_types(tokens))
        if not ('=>' in tokens or 'function' in tokens or '{' in tokens):
            # No function or object can own a colon. Keep nested templates
            # on the iterative path even when they contain many ternaries.
            for token in tokens:
                yield _CONDITIONAL_COLON if token == ':' else token
            return
        context = FileInfoBuilder(source.fileinfo.filename)
        context.class_field_annotations = typed
        context.newline = False
        context.expression_arrows = []
        context.ended_signatures = []
        yield from _outer_tokens(cls(context), tokens)

    def conditional_colon(self, token):
        """Mark a switch label or ternary separator in runtime code."""
        state = active_js_state(self)
        if not state._ternary_depth or state.last_tokens == 'default':
            return token
        case_label = state._ternary_depth == state._case_colon_depth
        owner = state._state
        if owner != state._state_global and not (
                case_label and isinstance(owner, TypeScriptTypeAnnotationStates)
                and not owner.owns_colon):
            return token
        if (state._expression_body and
                state._ternary_depth == state._expression_ternary_depth):
            return _ARROW_ENDING_CASE_LABEL_COLON if case_label else _ARROW_ENDING_COLON
        return _CASE_LABEL_COLON if case_label else _CONDITIONAL_COLON


def _without_conditional_types(tokens):
    """An extends clause inside a substitution can own a type question
    mark, regardless of where the template literal type appears."""
    annotation = previous = None
    for token in tokens:
        if token == 'extends' and previous not in ('.', '?.'):
            annotation = TypeScriptTypeAnnotationStates(None)
        previous = token
        if annotation is not None:
            if not annotation(token):
                continue
            annotation = None
        yield token


def _outer_tokens(state, tokens):
    context = state.context
    for token in tokens:
        if token == ':':
            token = state.conditional_colon(token)
        state(token)
        if context.current_function is context.global_pseudo_function:
            yield token

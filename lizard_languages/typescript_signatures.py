"""Distinguish possible signatures and return annotations from expressions."""

from itertools import tee

from .code_reader import MemberName
from .javascript_bindings import JavaScriptBindings
from .javascript_expression import ends_expression, starts_statement
from .typescript_tokens import _COMMENT_STARTS, _NON_RUNTIME_QUESTION
from .typescript_type_annotation import TypeScriptTypeAnnotationStates
from .typescript_type_arguments import TypeArguments, can_take_type_arguments


class ReturnTypeColon(str):
    """A colon confirmed to belong to an arrow's return annotation."""


class ArrowParameterOpen(str):
    """The opening parenthesis of a confirmed arrow signature."""


class ArrowTypeParameter(MemberName):
    """Type parameter tokens cannot act as runtime keywords."""


def constructor_has_function_type(tokens):
    """Leave comparisons such as new Date < (() => now)() to the value reader."""
    code = _signature_tokens(tokens)
    annotation = TypeScriptTypeAnnotationStates(None)
    has_arrow = direct_arrow = False
    for token in code:
        if token == '(' and ends_expression(annotation.last_token or ''):
            return False  # A call inside a comparison.
        if token == '=>':
            has_arrow = True
            direct_arrow |= not annotation._brackets
        if annotation(token):
            if token == ',':
                annotation = TypeScriptTypeAnnotationStates(None)
            else:
                # A nested arrow can also be a grouped runtime expression.
                return (token == '>' and has_arrow
                        and (direct_arrow or next(code, None) in ('(', ';', ',', ')', ']', '}', None)))
    return False


def is_grouped_property_value(tokens):
    """Distinguish a grouped expression from the formals of a property arrow."""
    code = _signature_tokens(tokens)
    first = next(code, None)
    if first in ('(', 'async', 'function'):
        # The signature reader already recognizes these groups and keeps
        # the property name for a function created directly inside one.
        return False
    return _parenthesis_follower(first, code) not in (None, '=>', ':')


def is_generator_method(tokens, ternary_depth):
    """Distinguish *new(params) {} from multiplication by new (Ctor)."""
    code = _signature_tokens(tokens)
    opening = next(code, '')
    if opening != '(':
        return opening.startswith('<')
    follower = _parenthesis_follower(next(code, None), code)
    return follower == '{' or follower == ':' and not ternary_depth


def is_arrow_parameter_group(tokens, has_annotations, ternary_depth):
    """Check the token after a possible arrow's parameters."""
    code = _signature_tokens(tokens)
    follower = _parenthesis_follower(next(code, None), code)
    return follower == '=>' or (
        follower == ':' and has_annotations
        and (not ternary_depth or return_type_colon(tokens, ternary_depth)))


def arrow_type_parameter_bounds(tokens, ternary_depth, require_type_syntax=False):
    """Find the type close and formal open of a confirmed generic arrow."""
    def type_tokens():
        for offset, token in enumerate(tokens):
            if getattr(token, 'is_jsx_markup', False):
                return
            if not token.isspace() and not token.startswith(('//', '/*')):
                yield offset, token

    code = type_tokens()
    has_type_syntax = False
    for offset, token in code:
        if token == '>':  # The closing bracket can follow a trailing comma.
            break
        if token == 'const':
            _, token = next(code, (0, ''))
        if not token.replace('$', '_').isidentifier():
            return None
        offset, token = next(code, (0, ''))
        has_type_syntax |= token in (',', 'extends', '=')
        if token == 'extends':
            offset, token = _type_parameter_annotation_end(code)
        if token == '=':
            offset, token = _type_parameter_annotation_end(code)
        if token == '>':
            break
        if token != ',':
            return None
    else:
        return None
    if require_type_syntax and not has_type_syntax:
        return None
    formal_open, opening = next(code, (0, ''))
    if opening == '(' and is_arrow_parameter_group(tokens, True, ternary_depth):
        return offset, formal_open
    return None


def _type_parameter_annotation_end(code):
    annotation = TypeScriptTypeAnnotationStates(None)
    for offset, token in code:
        if annotation(token):
            if annotation._conditional_questions:
                # An unfinished branch cannot end at a type parameter separator.
                break
            return offset, token
    return 0, ''


def _signature_tokens(tokens):
    return (token for token in tokens
            if not (token.isspace() or token.startswith(('//', '/*'))
                    or getattr(token, 'is_jsx_markup', False)))


def _branch_punctuation(tokens):
    """Yield top-level questions and colons up to the expression boundary."""
    closing = JavaScriptBindings.BRACKETS
    stack = []
    arguments = None
    type_comma = False
    previous = ''
    line_start = False
    for token in tokens:
        if token.isspace() or token.startswith(('//', '/*')):
            line_start |= '\n' in token
            continue
        if arguments is not None:
            arguments, closed = arguments(token)
            if arguments is None and not closed and type_comma:
                # A comparison followed by a declarator comma, not map<A, B>.
                return
        elif not stack and token == '<' and can_take_type_arguments(previous):
            arguments = TypeArguments()
            type_comma = False
        if not stack:
            if line_start and ends_expression(previous) and starts_statement(token):
                return
            if token in (';', ')', ']', '}') or token == ',' and arguments is None:
                return
            if token == ',':
                type_comma = True
            elif token in ('?', ':'):
                yield token
        if token in closing:
            stack.append(closing[token])
        elif stack and token == stack[-1]:
            stack.pop()
        previous = token
        line_start = False


def _parenthesis_follower(first, code):
    if first == ')':
        return next(code, None)
    depth = 1 + (first == '(')
    for token in code:
        if token == '(':
            depth += 1
        elif token == ')':
            depth -= 1
            if not depth:
                return next(code, None)
    return None


def return_type_colon(tokens, depth):
    """Use the existing type reader; a conditional must keep its separator."""
    annotation = TypeScriptTypeAnnotationStates(None)
    for token in tokens:
        if token.isspace() or token.startswith(('//', '/*')):
            continue
        if annotation(token):
            token = annotation.saved_token
            if token != '=>':
                return False
            return not depth or _has_branch_separators(tokens, depth)
    return False


def _has_branch_separators(tokens, required):
    questions = 0
    for token in _branch_punctuation(tokens):
        if token == '?':
            questions += 1
        elif questions:
            questions -= 1
        else:
            required -= 1
            if not required:
                return True
    return False


def read_parameter_group(tokens, token, state, property_state, arrow_state):
    """Look ahead from '(' for an arrow. Any other value has no function name."""
    tokens, lookahead = tee(tokens)
    if state.last_token == ':':
        unnamed = is_grouped_property_value(lookahead)
    elif is_arrow_parameter_group(
            lookahead, state.context.class_field_annotations, arrow_state._ternary_depth):
        token = ArrowParameterOpen(token)
        unnamed = False
    else:
        unnamed = property_state is not None
    if unnamed:
        property_state.function_name = ''
    return tokens, token


def read_async_question(tokens, token, state):
    """Look ahead from the '?' after a parameter named async."""
    tokens, lookahead = tee(tokens)
    follower = next((item for item in lookahead if not (
        item.isspace() or item.startswith(_COMMENT_STARTS))), None)
    if follower in (':', ',', ')'):
        return tokens, _NON_RUNTIME_QUESTION
    state._begin_grouped_async_expression()
    return tokens, token

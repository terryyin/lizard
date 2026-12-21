"""Distinguish possible signatures and return annotations from expressions."""

from .code_reader import MemberName
from .javascript_bindings import JavaScriptBindings
from .javascript_expression import ends_expression, starts_statement
from .typescript_type_annotation import TypeScriptTypeAnnotationStates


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
    closing = JavaScriptBindings.BRACKETS
    stack = []
    questions = 0
    previous = ''
    line_start = False
    for token in tokens:
        if token.isspace() or token.startswith(('//', '/*')):
            line_start |= '\n' in token
            continue
        if not stack:
            if (line_start and ends_expression(previous)
                    and starts_statement(token)):
                return False
            if token in (';', ',', ')', ']', '}'):
                return False
            if token == '?':
                questions += 1
            elif token == ':':
                if not questions:
                    required -= 1
                    if not required:
                        return True
                else:
                    questions -= 1
        if token in closing:
            stack.append(closing[token])
        elif stack and token == stack[-1]:
            stack.pop()
        previous = token
        line_start = False
    return False


class TypeArgumentComma(str):
    """A comma within a TypeScript call's type arguments."""

    is_type_argument_comma = True


# A dot after these words never continues a type reference. Their value forms
# can still have members in comparisons, such as `score < this.min`.
_UNQUALIFIED_TYPE_ATOMS = frozenset((
    'this', 'true', 'false', 'null', 'void', 'super', 'import'))


def can_start_call_type_arguments(previous):
    """The callee before a possible '<'."""
    return previous and (previous in (')', ']', '?.', '!') or
                         previous[0].isalpha() or previous[0] in '_$#')


def call_type_argument_span(tokens):
    """Return the span of comma-delimited reference types before a call."""
    depth = 1
    expects_type = True
    reference_name = False
    previous = '<'
    comma = False
    code = (token for token in tokens if not token.isspace())
    for offset, token in enumerate(code, 1):
        if token.startswith(('//', '/*')):
            continue
        if previous == '[':
            if token != ']':
                return 0
        elif token == '>' and (not expects_type or previous == ','):
            depth -= 1
            if not depth:
                return offset if comma and _next_code_token(code) == '(' else 0
            expects_type = False
            reference_name = False
        elif expects_type:
            if previous not in ('.', 'typeof') and token in ('keyof', 'readonly', 'typeof'):
                previous = token
                continue
            identifier = token.replace('$', '_').isidentifier()
            qualified = previous == '.' or previous == 'typeof' and token != 'import'
            if not identifier and (qualified or token[0] not in "'\""):
                return 0
            expects_type = False
            reference_name = identifier and (qualified or token not in _UNQUALIFIED_TYPE_ATOMS)
        elif token in ('.', '<') or _packed_type_reference(token):
            if not reference_name:
                return 0
            depth += token == '<'
            expects_type = token in ('.', '<')
            reference_name = False
        elif token in (',', '|', '&'):
            comma |= token == ','
            expects_type = True
        elif token == '[':
            reference_name = False
        else:
            return 0
        previous = token
    return 0


def _packed_type_reference(token):
    # The TSX lexer emits a simple '<Name>' as one token.
    return token[0] == '<' and token.endswith('>') and (
        token[1:-1].replace('.', '_').isidentifier()
        and not getattr(token, 'is_jsx_markup', False))


def _next_code_token(tokens):
    return next((token for token in tokens
                 if not token.startswith(('//', '/*'))), None)

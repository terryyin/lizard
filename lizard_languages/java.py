'''
Language parser for Java
'''

import re
from bisect import bisect_right

from lizard_core.function_info import FunctionInfo, Namespace
from lizard_languages.code_reader import CodeStateMachine
from .clike import CLikeReader, CLikeStates, \
    TemplateIdentifierNestingStackStates, clike_tokens, clike_token_pattern
from .token_pattern import tokens_from_matches

# A backslash escapes the next character. An unescaped triple quote ends the block.
_JAVA_TEXT_BLOCK = r'|"""[ \t\f]*(?:\r\n?|\n)[^"\\]*(?:(?:\\.|"(?!""))[^"\\]*)*"""'
_JAVA_LEXICAL_BOUNDARIES = re.compile(
    r'/\*.*?\*/|//[^\r\n]*' + _JAVA_TEXT_BLOCK +
    r'''|"(?:\\.|[^"\\\r\n])*"|'(?:\\.|[^'\\\r\n])*'|[ \t\f\r\n]''', re.S)
_JAVA_BACKSLASH = re.compile(r'\\(?:u+[0-9a-fA-F]{4})?')
_JAVA_COMMENT_START = re.compile(r'(?:/|\\u+002[fF])(?:[/*]|\\u+002[aAfF])')
# An escaped line end, single quote, comment mark or backslash can move a lexical boundary.
_JAVA_BOUNDARY_ESCAPE = re.compile(r'u00(?:0[aAdD]|2[7aAfF]|5[cC])')
_JAVA_LONE_CARRIAGE_RETURN = re.compile(r'\r(?!\n)')
_NO_ADDITION = ''
_JAVA_ESCAPED_SPACE = re.compile(r'\\u+(?:000[9aAdDcC]|0020)')


class _UnicodeSpace(str):
    def isspace(self):
        return True


def _unicode_token(match):
    token = match.group()
    if token.startswith(r'\u') and _JAVA_ESCAPED_SPACE.fullmatch(token):
        return _UnicodeSpace(token)
    return token


def _unicode_matches(source, addition):
    pattern = clike_token_pattern(_JAVA_TEXT_BLOCK + addition, source)
    baseline = clike_token_pattern(_JAVA_TEXT_BLOCK, source) if addition else pattern
    # Match corrected spans on the original string with the caller's capture groups.
    whole_span = clike_token_pattern(r'|.+' + addition, source)
    matches = pattern.finditer(source)
    match = next(matches, None)
    for start, end in _unicode_spans(source):
        # Keep ordinary C-like matches and custom patterns where Java agrees on the span.
        if baseline.match(source, start).end() == end:
            continue
        while match is not None and match.end() <= start:
            yield match
            match = next(matches, None)
        if match is not None and match.start() < start:
            continue
        if match is not None and match.span() == (start, end):
            yield match
            match = next(matches, None)
            continue
        yield whole_span.match(source, start, end)
        matches = pattern.finditer(source, end)
        match = next(matches, None)
    if match is not None:
        yield match
    yield from matches


def _unicode_spans(source):
    view, escape_ends, offsets = _unicode_view(source)
    for match in _JAVA_LEXICAL_BOUNDARIES.finditer(view):
        start, end = match.span()
        raw_start = start + offsets[bisect_right(escape_ends, start)]
        raw_end = end + offsets[bisect_right(escape_ends, end)]
        # Leave physical whitespace to the shared tokenizer and line counter.
        if end - start > 1 or raw_end - raw_start > 1:
            yield raw_start, raw_end


def _unicode_view(source):
    # Java translates eligible escapes before recognizing comments or literals.
    # Keep the raw source for tokens and record only the offsets changed by escapes.
    chunks, escape_ends, offsets = [], [], [0]
    pos = backslashes = 0
    previous_escape = False
    for match in _JAVA_BACKSLASH.finditer(source):
        start, end = match.span()
        if pos < start:
            chunks.append(source[pos:start])
            backslashes = 0
            previous_escape = False
        raw = match.group()
        # JLS 3.3 uses the translated backslash run unless the last character was escaped.
        previous_escape = len(raw) > 1 and (previous_escape or backslashes % 2 == 0)
        if previous_escape:
            char = chr(int(raw[-4:], 16))
            offsets.append(offsets[-1] + len(raw) - 1)
            escape_ends.append(end - offsets[-1])
        else:
            char = raw
        chunks.append(char)
        backslashes = backslashes + 1 if char == '\\' else 0
        pos = end
    chunks.append(source[pos:])
    return ''.join(chunks), escape_ends, offsets


# "record" is a keyword for type declarations, but a valid method/field name.
# Treat as keyword only when it cannot be the name in "Type name" (field/method/parameter).
_JAVA_CLASS_MODIFIERS = frozenset({
    'public', 'private', 'protected', 'static', 'final', 'strictfp', 'abstract',
    'synchronized', 'native', 'default', 'transient', 'volatile', 'sealed', 'non-sealed',
})
_JAVA_TYPE_KEYWORDS = frozenset({
    'void', 'boolean', 'byte', 'char', 'short', 'int', 'long', 'float', 'double', 'var',
})
_JAVA_BRACE_COUNT = {'{': 1, '}': -1}
# Reserved words that cannot be method names (JLS 3.9); skip so statements are not
# reported as methods. "synchronized" is also a modifier — that form still works
# because a later type/name token starts the method.
_JAVA_STATEMENT_KEYWORDS = frozenset({
    'if', 'else', 'for', 'while', 'do', 'switch', 'catch', 'try', 'finally',
    'synchronized', 'return', 'throw', 'assert', 'break', 'continue', 'instanceof',
})


def _java_record_begins_type_declaration(last_token, after_unqualified_annotation):
    if after_unqualified_annotation:
        return True
    if last_token is None:
        return True
    if last_token in _JAVA_TYPE_KEYWORDS:
        return False
    if last_token in (']', '>'):
        return False
    if last_token[0] in '_{$':
        return False
    if last_token[0].isalpha():
        if last_token[0].islower() and last_token in _JAVA_CLASS_MODIFIERS:
            return True
        if last_token[0].isupper():
            return False
    if last_token in ('{', '}', ';', ')', '@'):
        return True
    return False


class JavaReader(CLikeReader):
    # pylint: disable=R0903

    ext = ['java']
    language_names = ['java']
    has_expression_blocks = True
    nested_structure_keywords = frozenset((
        'if', 'else', 'for', 'while', 'do', 'try', 'catch', 'switch', 'finally'))

    def __init__(self, context):
        super(JavaReader, self).__init__(context)
        self.parallel_states = [
                JavaStates(context),
                TemplateIdentifierNestingStackStates(context)]

    @staticmethod
    def generate_tokens(source_code, addition=_NO_ADDITION, token_class=None):
        # A custom pattern or token class keeps its matches in the original source.
        is_custom = addition is not _NO_ADDITION or token_class is not None
        if '\r' in source_code and not is_custom:
            source_code = _JAVA_LONE_CARRIAGE_RETURN.sub('\n', source_code)
        has_raw_delimiter = '"""' in source_code
        if r'\u' in source_code and (
                has_raw_delimiter or 'u0022' in source_code
                or not is_custom and _JAVA_BOUNDARY_ESCAPE.search(source_code)):
            if token_class is None:
                token_class = _unicode_token
            return tokens_from_matches(_unicode_matches(source_code, addition), token_class)
        if has_raw_delimiter:
            addition = _JAVA_TEXT_BLOCK + addition
        return clike_tokens(source_code, addition, token_class)

    @staticmethod
    def get_comment_from_token(token):
        if token.startswith(('/', r'\u')):
            start = _JAVA_COMMENT_START.match(token)
            if start:
                return token[start.end():]
        return None


class JavaStates(CLikeStates):  # pylint: disable=R0903
    _template_tokens = None
    _is_comparison = False

    def __init__(self, context):
        super(JavaStates, self).__init__(context)
        self.class_name = None
        self.is_record = False
        self.is_enum = False
        self.in_record_constructor = False
        self.in_method_body = False
        self.handling_dot_class = False
        self.handling_method_ref = False
        self._java_after_unqualified_annotation = False
        self._new_generic_depth = 0

    def _consume_java_expression_tokens(self, token):
        """Skip tokens that are not class declarations: Foo.class, Type::meth."""
        if token == "::":
            self.handling_method_ref = True
            return True
        if self.handling_method_ref:
            self.handling_method_ref = False
            return True
        if token == "." and not self.handling_dot_class:
            self.handling_dot_class = True
            return True
        if self.handling_dot_class:
            self.handling_dot_class = False
            if token == "class":
                return True
        return False

    def _state_old_c_params(self, token):
        if token == '{':
            self._state_dec_to_imp(token)
        elif token == ';':
            self.next(self._state_global, token)

    def _state_dec_to_imp(self, token):
        if token == 'default':
            # Annotation type element, e.g. `String value() default "m";`, has no body
            self._state = self._state_element_default
            return
        if token == ':':
            # Java has no constructor initializer list.
            self.next(self._state_global, token)
            return
        super()._state_dec_to_imp(token)

    @CodeStateMachine.read_until_then(';')
    def _state_element_default(self, _token, _tokens):
        self._state = self._state_global

    def _state_imp(self, token):
        function = self.context.current_function
        if "." in function.long_name:
            self._qualify_nested_signature(function)
        # When entering a function implementation, set the flag
        self.in_method_body = True

        def callback():
            # When exiting the function implementation, clear the flag
            self.in_method_body = False
            self.next(self._state_global)
        self.sub_state(JavaFunctionBodyStates(self.context, True), callback, token)

    def _qualify_nested_signature(self, function):
        # An enclosing method's name includes its class. That class may
        # already have its own entry on the nesting stack.
        names = []
        namespace = ''
        prefix_length = len(self.context.with_namespace(''))
        for scope in self.context.nesting_stack:
            name = scope.name_in_space
            if not name:
                continue
            if namespace and isinstance(scope, FunctionInfo) and name.startswith(namespace):
                name = name[len(namespace):]
            names.append(name)
            namespace = name if isinstance(scope, Namespace) else ''
        prefix = ''.join(names)
        if prefix != function.long_name[:prefix_length]:
            function.long_name = prefix + function.long_name[prefix_length:]

    def try_new_function(self, name):
        # Don't create a function for record compact constructor
        if self.is_record and name == self.class_name:
            self.in_record_constructor = True
            self._state = self._state_record_compact_constructor
            return
        self._start_function(name)

    def _start_function(self, name):
        self.context.try_new_function(name)
        self._state = self._state_function
        if self.class_name and self.context.current_function:
            self.context.current_function.name = f"{self.class_name}::{name}"

    def _state_template_in_name(self, token):
        if self._is_comparison:
            self.next(self._state_global, token)
            return
        if token in ('@', '\\') or (self.br_count and self._template_tokens is None):
            # An annotation, also with an escaped `@`, can put a `(` in type arguments, e.g. List<@Size(1) String>.
            # An earlier call can leave a bracket open, e.g. min(COLOR >> 8, 255).
            self._template_tokens = None
            self.next(super()._state_template_in_name, token)
            return
        if self._template_tokens is None:
            self._template_tokens = []
        self._template_tokens.append(token)
        if token in (';', '('):
            self._read_as_comparison()
            return
        super()._state_template_in_name(token)
        if not self.br_count:
            self._template_tokens = None

    def _read_as_comparison(self):
        """The `<` was a comparison or a shift, e.g. `WIDTH < 18;`. Read the tokens after it again."""
        tokens, self._template_tokens = self._template_tokens, None
        self.br_count = 0
        self._state = self._state_global
        comparisons = []  # A `<` with no matching `>`. The others can start type arguments.
        for index, token in enumerate(tokens):
            if token == '<':
                comparisons.append(index)
            elif token == '>':
                comparisons.pop()
        comparisons = set(comparisons)
        for index, token in enumerate(tokens):
            self._is_comparison = index in comparisons
            if token:  # A custom token pattern can match an empty string.
                self(token)
        self._is_comparison = False

    def _try_start_a_class(self, token, after_unqualified_annotation=False):
        if token in ("class", "enum", "interface"):
            self._java_after_unqualified_annotation = False
            self.class_name = None
            self.is_record = False
            self.is_enum = token == "enum"
            self.in_record_constructor = False
            self._state = self._state_class_declaration
            return True
        if token == "record":
            if self.in_method_body:
                self._state = self._state_local_record_name
                return True
            if not _java_record_begins_type_declaration(
                    self.last_token, after_unqualified_annotation):
                self._java_after_unqualified_annotation = False
                return False
            self._java_after_unqualified_annotation = False
            self.class_name = None
            self.is_record = True
            self.is_enum = False
            self.in_record_constructor = False
            self._state = self._state_class_declaration
            return True
        return False

    def _state_local_record_name(self, token):
        """In a method body, `record` declares a local record only when a name follows."""
        if token != 'instanceof' and (token[0].isalpha() or token[0] == '_'):
            self.class_name = None
            self.is_record = True
            self.is_enum = False
            self.in_record_constructor = False
            self._state = self._state_class_declaration
        else:
            self._state = self._state_global
        self._state(token)

    def _state_global(self, token):
        if self._consume_java_expression_tokens(token):
            return
        use_after_annotation = self._java_after_unqualified_annotation
        if token != "record":
            self._java_after_unqualified_annotation = False
        if token == '@':
            self._state = self._state_decorator
            return
        if self._try_start_a_class(token, use_after_annotation):
            return
        if token in _JAVA_STATEMENT_KEYWORDS:
            return
        if not self.in_record_constructor:  # Only process as potential function if not in record constructor
            super(JavaStates, self)._state_global(token)

    def _state_decorator(self, _):
        self._state = self._state_post_decorator

    @CodeStateMachine.read_inside_brackets_then("()", "_state_global")
    def _state_annotation_arguments(self, token):
        """Skip (...) after @Name so inner tokens are not parsed as methods."""
        pass

    def _state_post_decorator(self, token):
        if token == '.':
            self._state = self._state_decorator
        elif token == '(':
            self.next(self._state_annotation_arguments, token)
        else:
            # @SimpleName without (...) — the name is not a method/class, e.g. @Deprecated before record/void
            self._java_after_unqualified_annotation = True
            self._state = self._state_global
            self._state(token)

    def _state_class_declaration(self, token):
        if token == '{':
            def callback():
                self._end_of_nested_type()
                self._state = self._state_global
            body = JavaClassBodyStates(self.class_name, self.is_record, self.context, self.is_enum)
            self.sub_state(body, callback, token)
        elif token == '(':  # Record parameters
            self._state = self._state_record_parameters
        elif token[0].isalpha():
            if not self.class_name:  # Only set class name if not already set
                self.class_name = token

    def _end_of_nested_type(self):
        pass

    def _state_record_parameters(self, token):
        if token == ')':
            self._state = self._state_class_declaration

    def _state_record_compact_constructor(self, token):
        if token == '{':
            self._state = self._state_record_constructor_body
            return
        self.in_record_constructor = False
        if token == '(':
            # Name(...) is an explicit constructor, reported like a class constructor
            self._start_function(self.class_name)
        else:
            self._state = self._state_global
        self._state(token)

    def _state_record_constructor_body(self, token):
        if token == '}':
            self.in_record_constructor = False
            self._state = self._state_global

    def _state_new(self, token):
        self._new_generic_depth = 0
        self.next(self._state_new_parameters)

    def _state_new_parameters(self, token):
        if self._new_generic_depth > 0 or token.startswith("<"):
            # Skip the instantiated type's generic arguments, e.g. the <Long> in
            # new ThreadLocal<Long>() or the <? super T> wildcard token, so they
            # don't end the search for '(' / '{'.
            self._new_generic_depth += token.count("<") - token.count(">")
            return
        if token == "(":
            self.sub_state(JavaFunctionBodyStates(self.context, False), None, token)
            return
        if token == "{":
            def callback():
                self.next(self._state_global)
            self.sub_state(JavaClassBodyStates("(anonymous)", False, self.context), callback, token)
            return
        if token == "." or token[0].isalpha() or token[0] == '_':
            # Unqualified or qualified type name segment before '(' / '{'.
            return
        self.next(self._state_global, token)


# Nested body states subclass JavaStates; import after the class is defined.
from .java_body_states import JavaClassBodyStates, JavaFunctionBodyStates  # noqa: E402  pylint: disable=wrong-import-position

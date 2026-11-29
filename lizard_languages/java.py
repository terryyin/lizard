'''
Language parser for Java
'''

from lizard_core.function_info import FunctionInfo, Namespace
from lizard_languages.code_reader import CodeStateMachine
from .clike import CLikeReader, CLikeStates, CLikeNestingStackStates, clike_tokens

# A backslash escapes the next character. An unescaped triple quote ends the block.
_JAVA_TEXT_BLOCK = r'|"""[ \t\f]*(?:\r\n?|\n)[^"\\]*(?:(?:\\.|"(?!""))[^"\\]*)*"""'


def _unicode_text_block_pattern():
    """Match escaped delimiters in the raw source to keep physical line counts."""
    hex_digit = '[0-9a-fA-F]'
    unicode_escape = rf'\\u+{hex_digit}{{4}}'
    quote = r'(?:"|\\u+0022)'
    delimiter = rf'{quote}{{3}}'
    whitespace = r'(?:[ \t\f]|\\u+(?:000[9cC]|0020))*'
    line_break = r'(?:\r\n?|\n|\\u+000[aAdD])'
    backslash = rf'(?:\\u+005[cC]|\\(?!u+{hex_digit}{{4}}))'
    escaped_char = rf'{backslash}(?:{unicode_escape}|(?!{unicode_escape}).)'
    other_unicode = rf'\\u+(?!(?:0022|005[cC])){hex_digit}{{4}}'
    body_char = rf'(?:{escaped_char}|{other_unicode}|{quote}(?!{quote}{{2}}))'
    plain_text = r'[^"\\]*'
    return rf'|{delimiter}{whitespace}{line_break}{plain_text}(?:{body_char}{plain_text})*{delimiter}'


_JAVA_UNICODE_TEXT_BLOCK = _unicode_text_block_pattern()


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
    nested_structure_keywords = frozenset((
        'if', 'else', 'for', 'while', 'do', 'try', 'catch', 'switch', 'finally'))

    def __init__(self, context):
        super(JavaReader, self).__init__(context)
        self.parallel_states = [
                JavaStates(context),
                CLikeNestingStackStates(context)]

    @staticmethod
    def generate_tokens(source_code, addition='', token_class=None):
        has_raw_delimiter = '"""' in source_code
        if r'\u' in source_code and (has_raw_delimiter or 'u0022' in source_code):
            addition = _JAVA_UNICODE_TEXT_BLOCK + addition
        elif has_raw_delimiter:
            addition = _JAVA_TEXT_BLOCK + addition
        return clike_tokens(source_code, addition, token_class)


class JavaStates(CLikeStates):  # pylint: disable=R0903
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
        self._in_ternary_branch = False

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
        if token == ':' and self._in_ternary_branch:
            self._in_ternary_branch = False
            self._state = self._state_ternary_fallback
            return
        super()._state_dec_to_imp(token)

    @CodeStateMachine.read_until_then(';')
    def _state_element_default(self, _token, _tokens):
        self._state = self._state_global

    def _state_ternary_fallback(self, token):
        if token == '-':
            self._state = self._state_negative_ternary_fallback
            return
        # An escaped text block is one token that keeps its raw opener.
        if token[0].isalnum() or token.startswith(('_', '$', "'", '"', r'\u')):
            self._state = self._state_after_ternary_value
        else:
            self.next(self._state_initialization_list, token)

    def _state_negative_ternary_fallback(self, token):
        if token[0].isdigit() or (token[0] == '.' and token[1:2].isdigit()):
            self._state = self._state_after_ternary_value
        else:
            self.next(self._state_one_initialization, token)

    def _state_after_ternary_value(self, token):
        if token == ';':
            self.next(self._state_global, token)
        else:
            self.next(self._state_one_initialization, token)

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
        if token == '?':
            self._in_ternary_branch = True
        elif self._in_ternary_branch and token in (';', '{', '}', ':'):
            self._in_ternary_branch = False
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

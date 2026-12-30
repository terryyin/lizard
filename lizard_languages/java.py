'''
Language parser for Java
'''

import re
from bisect import bisect_left, bisect_right

from lizard_core.function_info import FunctionInfo, Namespace
from lizard_languages.code_reader import CodeStateMachine, MemberName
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
_JAVA_ESCAPED_SPACE = re.compile(r'\\u+(?:000[9aAdDcC]|0020)')
_JAVA_WORD_START, _JAVA_WORD_END = re.compile(r'\w'), re.compile(r'\w\Z')
# Java ignores these characters in a name: Character.isIdentifierIgnorable in Java 21.
_JAVA_IGNORED_ASCII = bytes((*range(0x00, 0x09), *range(0x0e, 0x1c), 0x7f))
_JAVA_IGNORED = re.compile(
    '[\x00-\x08\x0e-\x1b\x7f-\x9f\xad\u0600-\u0605\u061c\u06dd\u070f\u0890\u0891\u08e2\u180e'
    '\u200b-\u200f\u202a-\u202e\u2060-\u2064\u2066-\u206f\ufeff\ufff9-\ufffb\U000110bd\U000110cd'
    '\U00013430-\U0001343f\U0001bca0-\U0001bca3\U0001d173-\U0001d17a\U000e0001\U000e0020-\U000e007f]')
# The tokenizer splits a name at $ and other currency signs: $new and class$ are names.
_JAVA_SPLIT_KEYWORDS = ('new', 'class', 'enum', 'interface', 'record')
# A name with ignored characters. A final one belongs to it if it was an escape (\x00 in the view), after a
# keyword, or before the next name or parenthesis.
_JAVA_NAME = re.compile(
    rf'(?:{"|".join(_JAVA_SPLIT_KEYWORDS)}){_JAVA_IGNORED.pattern}+(?!\w)'
    rf'|(?![0-9])\w(?:\w|{_JAVA_IGNORED.pattern})*(?:(?<=[\w\x00])|(?=\s*[\w(]))')
# Starts at the split, because a search for one character is faster than for the words.
_JAVA_SPLIT_NEXT_TO_KEYWORD = re.compile(
    r'[^\x00-#%-\x7f\w](?:(?:' + '|'.join(_JAVA_SPLIT_KEYWORDS) + r')\b|' +
    '|'.join(f'(?<={keyword}.)' for keyword in _JAVA_SPLIT_KEYWORDS) + ')')


class _UnicodeSpace(str):
    def isspace(self):
        return True


def _unicode_token(match):
    token = match.group()
    if token.startswith(r'\u') and _JAVA_ESCAPED_SPACE.fullmatch(token):
        return _UnicodeSpace(token)
    return token


def _java_tokens(source, by_start=None):
    # Java replaces the escapes first, so an escaped character makes the same tokens as the character.
    addition, token_class, escape_ends, offsets = '', None, [], [0]
    if r'\u' in source:
        raw_source = source
        source, escape_ends, offsets = _unicode_view(source)
        addition = r'|//[^\r\n]*'
        token_class = _raw_text_class(raw_source, escape_ends, offsets)
    if _has_split_name(source):
        addition += '|' + _JAVA_NAME.pattern
        token_class = _name_class(token_class)
    if '"""' in source:
        addition = _JAVA_TEXT_BLOCK + addition
    if by_start is not None:
        token_class = _by_start_class(token_class, by_start, escape_ends, offsets)
    return clike_tokens(source, addition, token_class)


def _raw_text_class(raw_source, escape_ends, offsets):
    def token_class(match):
        token = match.group()
        # Comments, literals and spaces keep their text, because it sets the line numbers.
        if token[0] not in '/"\'' and not token.isspace() or token in ('/', '/='):
            return token
        start, end = match.span()
        escape = bisect_right(escape_ends, start)
        if escape == len(escape_ends) or escape_ends[escape] > end:
            return token
        raw = raw_source[start + offsets[escape]:end + offsets[bisect_right(escape_ends, end)]]
        return _UnicodeSpace(raw) if token.isspace() else raw
    return token_class


def _name_class(token_class):
    def name_class(match):
        token = token_class(match) if token_class else match.group()
        if token[0] == '_' or token[0].isalpha():
            token = _JAVA_IGNORED.sub('', token)
        if token in _JAVA_SPLIT_KEYWORDS:
            start, end = match.span()
            if _is_split(match.string[max(0, start - 1):start]) or _is_split(match.string[end:end + 1]):
                return MemberName(token)
        return token
    return name_class


def _is_split(char):
    # Outside comments and literals, non-ASCII characters belong to names.
    return char == '$' or (char > '\x7f' and not char.isspace()) or _JAVA_IGNORED.match(char)


def _by_start_class(token_class, by_start, escape_ends, offsets):
    # Adds the code tokens to `by_start` with their offsets in the raw source.
    def by_start_class(match):
        token = token_class(match) if token_class else match.group()
        if not token.isspace() and JavaReader.get_comment_from_token(token) is None:
            by_start.append((match.start() + offsets[bisect_right(escape_ends, match.start())], token))
        return token
    return by_start_class


class _DefaultTokens:  # pylint: disable=R0903
    """The tokens of the default tokenizer, which are Java tokens already."""

    def __init__(self, tokens):
        self._tokens = tokens

    def __iter__(self):
        return self._tokens

    def __next__(self):
        return next(self._tokens)


def _source_of_tokens(tokens):
    # A reader can drop the spaces, so this puts back the ones that end a word or a comment.
    parts, ends = [], []
    end, last = 0, ''
    for token in tokens:
        if last.startswith('//') and token[:1] not in ('\r', '\n'):
            parts.append('\n')
            end += 1
        elif _JAVA_WORD_END.search(last) and _JAVA_WORD_START.match(token):
            parts.append(' ')
            end += 1
        parts.append(token)
        end += len(token)
        ends.append(end)
        last = token
    return ''.join(parts), ends


class _JavaTokenStates:  # pylint: disable=R0903
    """Gives the Java tokens of custom tokens to the states. The custom tokens stay as they are."""

    def __init__(self, states):
        self._states = states
        self._java_tokens = []

    def preprocess(self, tokens, source, ends):
        by_start = []
        for _ in _java_tokens(source, by_start):
            pass
        first = 0
        for token, end in zip(tokens, ends):
            last = bisect_left(by_start, (end,), first)
            java_tokens = [java_token for _, java_token in by_start[first:last]]
            # A custom token can join Java tokens, so it stays if Java reads the same text.
            if java_tokens and ''.join(java_tokens) == ''.join(token.split()) and (
                    MemberName not in map(type, java_tokens)):
                java_tokens = [token]
            self._java_tokens += java_tokens
            first = last
            yield token

    def __call__(self, _=None):
        java_tokens, self._java_tokens = self._java_tokens, []
        for token in java_tokens:
            if token[0] != '#':
                for state in self._states:
                    state(token)

    def statemachine_before_return(self):
        self()
        for state in self._states:
            state.statemachine_before_return()


def _has_split_name(source):
    # Most sources have none of these characters, and the first checks are faster than the patterns.
    is_ascii = source.isascii()
    can_ignore = not is_ascii or len(source.encode().translate(None, _JAVA_IGNORED_ASCII)) < len(source)
    return (can_ignore and _JAVA_IGNORED.search(source)) or (
        (not is_ascii or '$' in source) and _JAVA_SPLIT_NEXT_TO_KEYWORD.search(source))


def _unicode_matches(source, addition):
    pattern = clike_token_pattern(_JAVA_TEXT_BLOCK + addition)
    baseline = clike_token_pattern(_JAVA_TEXT_BLOCK) if addition else pattern
    # Match corrected spans on the original string with the caller's capture groups.
    whole_span = clike_token_pattern(r'|.+' + addition)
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
            is_pair = '\udc00' <= char <= '\udfff' and chunks and '\ud800' <= chunks[-1] <= '\udbff'
            if is_pair:  # Two escapes make one character.
                char = (chunks.pop() + char).encode('utf-16', 'surrogatepass').decode('utf-16')
            if char == '\n':
                char = '\r'  # Ends a comment, but adds no line to the source.
            elif _JAVA_IGNORED.match(char):
                char = '\x00'
            offsets.append(offsets[-1] + len(raw) - (0 if is_pair else 1))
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

    def preprocess(self, tokens):
        if not isinstance(tokens, _DefaultTokens):
            tokens = list(tokens)
            source, ends = _source_of_tokens(tokens)
            if r'\u' in source or _has_split_name(source):
                states = _JavaTokenStates(self.parallel_states)
                self.parallel_states = [states]
                tokens = states.preprocess(tokens, source, ends)
        return super().preprocess(tokens)

    @staticmethod
    def generate_tokens(source_code, addition='', token_class=None):
        if not addition and token_class is None:
            return _DefaultTokens(_java_tokens(source_code))
        has_raw_delimiter = '"""' in source_code
        if r'\u' in source_code and (has_raw_delimiter or 'u0022' in source_code):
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
        self._type_argument_depth = 0
        self._annotation_depth = 0

    def _consume_java_expression_tokens(self, token):
        """Skip tokens that are not class declarations: Foo.class, Type::meth."""
        if token == "::":
            self.handling_method_ref = True
            return True
        if self.handling_method_ref:
            # Type arguments may come first, e.g. Type::<String>new
            self.handling_method_ref = self._read_type_arguments(token)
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

    def _try_start_a_class(self, token, after_unqualified_annotation=False):
        if token in ("class", "enum", "interface"):
            if isinstance(token, MemberName):
                return False
            self._java_after_unqualified_annotation = False
            self.class_name = None
            self.is_record = False
            self.is_enum = token == "enum"
            self.in_record_constructor = False
            self._state = self._state_class_declaration
            return True
        if token == "record" and not isinstance(token, MemberName):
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

    def _read_type_arguments(self, token):
        """Whether the token belongs to type arguments, e.g. <@Size(1 << 8) String>."""
        if self._type_argument_depth == 0 and not token.startswith("<"):
            return False
        if token.endswith("("):
            self._annotation_depth += 1
        elif token == ")":
            self._annotation_depth -= 1
        elif self._annotation_depth == 0:
            self._type_argument_depth += token.count("<") - token.count(">")
        return True

    def _state_new(self, token):
        self._type_argument_depth = self._annotation_depth = 0
        self.next(self._state_new_parameters, token)

    def _state_new_parameters(self, token):
        if self._read_type_arguments(token):
            return
        if token == "@":
            self.next(self._state_new_annotation)
            return
        if token == "(":
            self.next(self._state_new_body)
            self.sub_state(JavaFunctionBodyStates(self.context, False), None, token)
            return
        if token in ("[", "{", ")", "}", ",", ";"):
            self._state_new_body(token)
        # Other tokens belong to the type name before '(' or '{', e.g. a.View$Row.

    def _state_new_annotation(self, token):
        if token == "(":
            self.next(self._state_new_parameters)
            self.sub_state(JavaFunctionBodyStates(self.context, False), None, token)
        elif token != "." and self.last_token not in ("@", "."):
            self.next(self._state_new_parameters, token)

    def _state_new_body(self, token):
        if token == "{":
            def callback():
                self.next(self._state_global)
            self.sub_state(JavaClassBodyStates("(anonymous)", False, self.context), callback, token)
            return
        self.next(self._state_global, token)


# Nested body states subclass JavaStates; import after the class is defined.
from .java_body_states import JavaClassBodyStates, JavaFunctionBodyStates  # noqa: E402  pylint: disable=wrong-import-position

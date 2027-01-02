"""R function declaration name recovery and parameter header consumption."""

_LEFT_ASSIGNMENT_OPS = ('<-', '<<-', '=')
# Enough for the pieces and spaces of a chain of assigned names.
MAX_RECENT_TOKENS = 64


def is_r_identifier_token(token):
    """Return True if token consists of valid R identifier characters or dots."""
    return ('a' + token.replace('.', 'a')).isidentifier()


def _is_name_piece(token):
    return token != 'function' and is_r_identifier_token(token)


def _recent_words(recent_tokens):
    """Read the words back from the last one.

    The tokenizer splits `my.func` into pieces. Only adjacent pieces make
    one name, so the end of the previous statement stays out of it. It also
    splits `<<-` into `<` and `<-`.
    """
    word = name_line = None
    for token, line in reversed(recent_tokens):
        is_piece = _is_name_piece(token)
        if is_piece and name_line == line or (token, word) == ('<', '<-'):
            word = token + word
            continue
        if word is not None:
            yield word
        word = None if token.isspace() else token
        name_line = line if is_piece else None
    if word is not None:
        yield word


def extract_left_assignment_names(recent_tokens):
    """Recover the names assigned to the last token, `function`, left to right.

    None means that nothing assigns it.
    """
    # For multiple assignment like: a <- b <- c <- function(...)
    words = _recent_words(recent_tokens)
    next(words)
    if next(words, None) not in _LEFT_ASSIGNMENT_OPS:
        return None
    function_names = []
    for name in words:
        if not _is_name_piece(name):
            break
        function_names.insert(0, name)
        if next(words, None) not in _LEFT_ASSIGNMENT_OPS:
            break
    return function_names or ["(anonymous)"]


def extract_formal_name(tokens):
    """Return the authoritative R formal parameter name for one declaration."""
    head = []
    for token in tokens:
        if token == '=':
            break
        head.append(token)
    if not head:
        return ''
    if len(head) == 1 and len(head[0]) >= 2 and head[0][0] == '`' and head[0][-1] == '`':
        return head[0][1:-1]
    return ''.join(head)


class RDeclarationMixin:
    """Mixin handling R function declarations from `function` through body handoff."""

    def _record_recent_token(self, token):
        """Keep the token and its line. Line breaks do not reach the state machine."""
        self.recent_tokens.append((token, self.context.current_line))

    def _starts_with_digit(self, token):
        """Whether the word that ends with the next token is a number."""
        word = next(_recent_words([*self.recent_tokens, (token, self.context.current_line)]))
        # A number has one dot at most. A long name may have lost its start.
        return word.count('.') <= 1 and word.lstrip('.')[:1].isdigit()

    def _start_declaration(self, allow_anonymous=True):
        """Start a function declaration when `function` is encountered."""
        func_names = extract_left_assignment_names(self.recent_tokens)
        if func_names is None:
            if not allow_anonymous:
                return
            func_names = ["(anonymous)"]
        self._begin_declaration(func_names)

    def _begin_declaration(self, func_names):
        """Open the primary function, queue chained names, and consume params."""
        self.context.push_new_function(func_names[0])
        self._open_body(func_names[1:])
        self._state = self._function_params

    def _function_params(self, token):
        """Expecting function parameters."""
        if token.isspace():
            return
        if token == '(':
            self.context.add_to_long_function_name("(")
            self._parameter_depth = 0
            self._parameter_tokens = []
            self._state = self._read_params
        else:
            # Single expression function without parentheses - rare in R
            self._state = self._start_body
            self._start_body(token)

    def _read_params(self, token):
        """Read function parameters until closing parenthesis."""
        if token.isspace() or token.startswith('#'):
            return
        if token == ')' and self._parameter_depth == 0:
            self._finish_parameter()
            self.context.add_to_long_function_name(")")
            self._record_recent_token(token)
            self._closed_header = True
            self._state = self._start_body
        elif token == ',' and self._parameter_depth == 0:
            self._finish_parameter()
        else:
            self._parameter_tokens.append(token)
            if token in ('(', '[', '{'):
                self._parameter_depth += 1
            elif token in (')', ']', '}'):
                self._parameter_depth = max(0, self._parameter_depth - 1)

    def _finish_parameter(self):
        """Commit one completed R formal declaration and its parameter name."""
        if self._parameter_tokens:
            declaration = ' '.join(self._parameter_tokens)
            name = extract_formal_name(self._parameter_tokens)
            self.context.parameter(declaration, name=name)
            self._parameter_tokens = []

'''
Scanner for a C++ lambda header: capture, parameters and suffix sections.
'''


class _LambdaHeader:
    _GROUPS = {"[": "]", "(": ")", "{": "}", "<": ">"}
    _MODIFIERS = {"mutable", "consteval", "constexpr", "noexcept", "static"}
    _SUFFIX_SECTIONS = {"->", "requires", "requires-expression"}
    _SUFFIX_TOKENS = {"::", "*", "&", "&&", "||", "!", "..."}

    def __init__(self, parent=None):
        self.parent = parent
        self.resume = None
        self.references = 0
        self.return_reference_pending = False
        self.has_parameter_list = False
        self._capture_has_initializer = False
        self._section = "["
        # The parent already opened the child's capture group. Share the delimiter
        # stack so the parent can resume even if the child rejects its capture.
        self._groups = ["]"] if parent is None else parent._groups
        self._outer_depth = len(self._groups) - 1

    @property
    def in_parameter(self):
        return self._section == "(" and len(self._groups) == self._outer_depth + 1

    @property
    def in_return_type(self):
        return self._section == "->" and not self.in_group

    @property
    def in_capture_prefix(self):
        return (self._section == "[" and len(self._groups) == self._outer_depth + 1
                and not self._capture_has_initializer)

    @property
    def in_group(self):
        return len(self._groups) > self._outer_depth

    def advance(self, token, previous):
        """Return None while tracking, or the deduction when tracking ends."""
        section = self._section
        groups = self._groups
        if not self.in_group:
            return self._after_group(token, previous)
        if token == groups[-1]:
            groups.pop()
            if section == "(" and not self.in_group:
                self._section = ")"
            return None
        at_outer_group = len(groups) == self._outer_depth + 1
        if self.in_capture_prefix:
            if token == "=":
                self._capture_has_initializer = True
            elif token == "@" or (
                    token.isidentifier() and (previous.isidentifier() or previous in (")", "]", "}"))):
                # Reject Objective-C literal receivers and adjacent selectors.
                return 0
        if token in (")", "]", "}") or (section == "(" and token == "="):
            return 0
        if at_outer_group and token == ";" and groups[-1] != "}":
            return 0
        if section == "[" and token == "[" and previous == "[" and at_outer_group:
            return 0
        if token in self._GROUPS:
            if token != "<" or groups[-1] == ">" or (section == "(" and at_outer_group):
                groups.append(self._GROUPS[token])
        return None

    def _after_group(self, token, previous):
        if self._section not in ("[", "<"):
            return self._after_parameters(token, previous)
        if token == "(" or (token == "<" and self._section == "["):
            self.has_parameter_list = token == "("
            self._section = token
            self._groups.append(self._GROUPS[token])
            return None
        if token == "->" or token in self._MODIFIERS:
            # C++23 permits these specifiers without a parameter list.
            self._section = ")"
            return self._after_parameters(token, previous)
        return 0

    def _after_parameters(self, token, previous):
        # C++23 permits a trailing requires-clause only after a parameter list.
        if token == "requires" and not self.has_parameter_list:
            return 0
        if self.return_reference_pending:
            self.return_reference_pending = False
            if token in ("{", "requires"):
                self.references += 1
            elif not self.has_parameter_list:
                return 0
        if token == "{":
            if self._section == "requires" and previous == "requires":
                return 0  # A trailing requires clause needs a constraint before the body.
            if self._section != "requires-expression":
                return self.references
            self._section = "requires"
            self._groups.append("}")
        elif token == "(" and previous == "noexcept":
            self._groups.append(")")
        elif token == "->" and self._section == ")":
            self._section = "->"
        elif token == "requires":
            self._section = "requires-expression" if self._section == "requires" else "requires"
        elif self._section in self._SUFFIX_SECTIONS:
            if token in self._GROUPS:
                self._groups.append(self._GROUPS[token])
            elif token not in self._SUFFIX_TOKENS and not token.isidentifier():
                return 0
        elif token not in self._MODIFIERS:
            return 0
        return None

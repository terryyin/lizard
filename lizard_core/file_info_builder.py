"""
The file information builder (the "context" language readers drive) and the
nesting stack it uses to track namespaces and functions while reading.
"""
from lizard_core.function_info import BARE_NESTING, Namespace, FunctionInfo, \
    FileInformation


class NestingStack(object):

    def __init__(self):
        self.nesting_stack = []
        self.pending_function = None

    def with_namespace(self, name):
        # A function's name already includes everything enclosing it.
        names = [name]
        for nesting in reversed(self.nesting_stack):
            names.append(nesting.name_in_space)
            if isinstance(nesting, FunctionInfo):
                break
        return ''.join(reversed(names))

    def add_bare_nesting(self):
        self.nesting_stack.append(self._create_nesting())

    def add_namespace(self, token, start_token=0):
        self.pending_function = None
        self.nesting_stack.append(Namespace(token, start_token))

    @property
    def namespace_start_token(self):
        for scope in reversed(self.nesting_stack):
            if isinstance(scope, Namespace):
                return scope.start_token
        return 0

    def start_new_function_nesting(self, function):
        self.pending_function = function

    def _create_nesting(self):
        tmp = self.pending_function
        self.pending_function = None
        if tmp:
            return tmp
        return BARE_NESTING

    def pop_nesting(self):
        self.pending_function = None
        if self.nesting_stack:
            return self.nesting_stack.pop()

    @property
    def current_nesting_level(self):
        return len(self.nesting_stack)

    @property
    def last_function(self):
        funs = [f for f in self.nesting_stack if isinstance(f, FunctionInfo)]
        return funs[-1] if funs else None


class FileInfoBuilder(object):
    '''
    The builder is also referred as "context" in the code,
    because each language readers use this builder to build
    source file and function information and the builder keep
    the context information that's needed for the building.
    '''

    def __init__(self, filename):
        self.fileinfo = FileInformation(filename, 0)
        self.current_line = 0
        self._forgiveness = None
        self.forgive_global = False
        self.newline = True
        self.global_pseudo_function = FunctionInfo('*global*', filename, 0)
        self.current_function = self.global_pseudo_function
        self.stacked_functions = []
        self._nesting_stack = NestingStack()

    def __getattr__(self, attr):
        # delegating to _nesting_stack
        return getattr(self._nesting_stack, attr)

    def decorate_nesting_stack(self, decorate_class):
        self._nesting_stack = decorate_class(self._nesting_stack)
        return self._nesting_stack

    def pop_nesting(self):
        nest = self._nesting_stack.pop_nesting()
        if isinstance(nest, FunctionInfo):
            endline = self.current_function.end_line
            self.end_of_function()
            self.current_function = (
                    self._nesting_stack.last_function or
                    self.global_pseudo_function)
            self.current_function.end_line = endline

    def add_nloc(self, count):
        self.fileinfo.nloc += count
        self.current_function.nloc += count
        self.current_function.end_line = self.current_line
        self.newline = count > 0

    def try_new_function(self, name):
        self.current_function = FunctionInfo(
            self.with_namespace(name),
            self.fileinfo.filename,
            self.current_line)
        self.current_function.top_nesting_level = self.current_nesting_level

    def confirm_new_function(self):
        self.start_new_function_nesting(self.current_function)
        self.current_function.cyclomatic_complexity = 1

    def restart_new_function(self, name):
        self.try_new_function(name)
        self.confirm_new_function()

    def push_new_function(self, name):
        enclosing = self.current_function
        self.stacked_functions.append(enclosing)
        self.restart_new_function(name)
        self.current_function.defined_in_function = (
            enclosing is not self.global_pseudo_function)

    def add_condition(self, inc=1):
        self.current_function.cyclomatic_complexity += inc

    def add_to_long_function_name(self, app):
        self.current_function.add_to_long_name(app)

    def add_to_function_name(self, app):
        self.current_function.add_to_function_name(app)

    def parameter(self, token, name=None):
        self.current_function.add_parameter(token, name=name)

    def add_parameter_declaration(self, name, declaration):
        self.current_function.add_parameter_declaration(name, declaration)

    @property
    def forgive(self):
        return self._forgiveness is not None

    @forgive.setter
    def forgive(self, value):
        if value:
            self.forgive_function(self.current_line)
        else:
            self._forgiveness = None

    def forgive_function(self, line):
        if self._forgiveness is None:
            self._forgiveness = []
        self._forgiveness.append((
            self.fileinfo.token_count, self.current_function.end_line != line,
            self.current_function,
        ))

    def bind_forgiveness(self):
        """A confirmed body owns its directive even while nested code is read."""
        if self._take_forgiveness():
            self.current_function.forgiven = True

    def abandon_declaration(self, *, next_token=None, scope_start=None, inline_next=False):
        """Consume directives within the bounds of a bodyless declaration.

        Readers pass the index of an opening scope token or the index of the
        first token of the next declaration when they share either boundary.
        """
        self._take_forgiveness(next_token, scope_start, inline_next)

    def isolate_forgiveness(self):
        """Give a declaration scope its own pending directive."""
        saved = self._forgiveness
        self._forgiveness = None

        def restore():
            self._forgiveness = saved

        return restore

    def abandon_provisional_function(self, *, next_token=None):
        """Drop a speculative function and keep directives for the next declaration."""
        function = self.current_function
        function.abandoned = True  # for the extensions
        self._take_forgiveness(next_token, source=function)
        self._resume_enclosing_function()

    def end_of_function(self, *, next_token=None, inline_next=False):
        forgiven = self._take_forgiveness(next_token, inline_next=inline_next)
        if not (forgiven or self.current_function.forgiven):
            if self.current_function.name != '*global*' or not self.forgive_global:
                self.fileinfo.function_list.append(self.current_function)
        self._resume_enclosing_function()

    def _take_forgiveness(
            self, next_token=None, scope_start=None, inline_next=False, source=None):
        directives = self._forgiveness
        if directives is None:
            return False
        if next_token is not None or scope_start is not None or source is not None:
            remaining = [
                directive for directive in directives
                if self._outside_declaration(directive, next_token, scope_start, inline_next, source)
            ]
            self._forgiveness = remaining or None
            return len(remaining) < len(directives)
        self._forgiveness = None
        return True

    @staticmethod
    def _outside_declaration(directive, next_token, scope_start, inline_next, source):
        position, own_line, owner = directive
        # The reader can find a boundary only upon seeing the next token.
        return ((scope_start is not None and position < scope_start)
                or (source is not None and owner is not source)
                or (next_token is not None and position >= next_token - 1
                    and (own_line or inline_next)))

    def _resume_enclosing_function(self):
        if self.stacked_functions:
            self.current_function = self.stacked_functions.pop()
        else:
            self.current_function = self.global_pseudo_function

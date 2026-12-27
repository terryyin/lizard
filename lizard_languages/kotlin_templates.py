"""States for the code inside Kotlin string templates."""

from .interpolation_braces import INTERPOLATION_CLOSE, INTERPOLATION_OPEN
from .kotlin_literals import TemplateText


class TemplateStates:
    """Read each interpolation in its own state. Pass the whole string to its owner."""

    def __init__(self, state, expression_bodies):
        self.state = state
        self.enclosing = []
        self.expression_bodies = expression_bodies

    def read(self, tokens, reader):
        states = reader.parallel_states
        for token in tokens:
            if type(token) is str:
                self.state(token)
            else:
                self._read_marked(token)
            if len(states) > 1:  # An extension can add its own.
                for state in states[1:]:
                    state(token)
            yield token
        for state in (self.state, *states[1:], *(outer[0] for outer in reversed(self.enclosing))):
            state.statemachine_before_return()
        reader.eof()

    def _read_marked(self, token):
        state = self.state
        if token is INTERPOLATION_OPEN:
            scope = _InterpolationScope(self.expression_bodies)
            self.enclosing.append((state, state.context.current_function, scope))
            self.state = state.statemachine_clone()
        elif token is INTERPOLATION_CLOSE:
            self.state, owner, scope = self.enclosing.pop()
            while self.expression_bodies[-1] is not scope:
                self.expression_bodies[-1].end()
            self.expression_bodies.pop()
            state.statemachine_before_return()
            context = state.context
            if owner in context.stacked_functions:
                while context.current_function is not owner:
                    state.fold_into_enclosing_function()
        elif isinstance(token, TemplateText):
            if token.literal is not None:
                state(token.literal)
        else:
            state(token)


class _InterpolationScope:
    """Keep the expression bodies around a template open while its code is read."""

    def __init__(self, expression_bodies):
        self._expression_bodies = expression_bodies
        expression_bodies.append(self)

    @staticmethod
    def end_body_before(*_):
        return False

    starts_declaration = end_body_before

    def end(self):
        self._expression_bodies.pop()

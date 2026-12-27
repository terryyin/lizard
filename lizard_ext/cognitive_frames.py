"""Control frames and the phases a structure passes through."""

(HEAD, PAREN_HEAD, BRACE_HEAD, BODY_PENDING, BODY_PREFIX, BODY_ATTRIBUTE,
 BODY) = range(7)

_IF_LIKE = ('if', 'else if')
_EXPRESSION_FRAMES = ('ternary', 'lambda')


class _Frame(object):  # pylint: disable=R0903
    """An open control structure (or lambda / ternary) nesting its body."""

    __slots__ = ('kind', 'phase', 'braced', 'depth', 'pdepth', 'level',
                 'closing', 'conditional_alternate', 'follows_keyword')

    def __init__(self, kind, phase, depth=0, pdepth=0, level=0):
        self.kind = kind
        self.phase = phase
        self.braced = False
        self.depth = depth      # brace depth of the body tokens
        self.pdepth = pdepth    # bracket depth where the frame was opened
        self.level = level      # lizard nesting level (indentation engine)
        self.closing = False    # body finished; waiting for else/catch/...
        self.conditional_alternate = False

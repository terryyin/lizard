"""Marks for the braces around code in an interpolated string."""


class _InterpolationBrace(str):
    pass


INTERPOLATION_OPEN = _InterpolationBrace('{')
INTERPOLATION_CLOSE = _InterpolationBrace('}')

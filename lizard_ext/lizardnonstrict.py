'''
This is an extension of lizard. It use a non strict standard to count
the cyclomatic complexity number, where the boolean operators (
&&, ||, and, or, not, !) would be counted.
'''


class LizardExtension(object):  # pylint: disable=R0903

    _keeps_token_marks = True

    # pylint: disable=W0221
    def __call__(self, tokens, reader):
        # Remove logical operators from conditions (non-strict mode)
        reader.conditions -= reader.logical_operators
        return tokens

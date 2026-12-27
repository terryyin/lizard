'''
This is an extension of lizard, that counts the complexity outside functions
'''


class LizardExtension(object):  # pylint: disable=R0903

    # Run last: it ends the current function after the last token. A later
    # extension that reads ahead would still hold tokens of that function.
    ordering_index = None

    def __call__(self, tokens, reader):
        for token in tokens:
            yield token
        # adding the global pseudo function to the result
        reader.context.end_of_function()

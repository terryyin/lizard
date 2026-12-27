"""
Names that hold combining marks, such as the vowel signs of Hindi and Thai.

Languages allow a combining mark inside a name, but `\\w` does not match one.
The reader sees a letter in place of each mark, so its patterns read the whole
name. The letters keep the length of the source. The tokens get the marks back.
"""
import re
import unicodedata

_JOINERS = '\u200c\u200d'  # They also join the letters of a name.
_LETTERS = range(0x3400, 0x4DC0)  # Letters without a case.


def hide_marks(source):
    """Return the source for the reader, and the mark behind each new letter."""
    if source.isascii():
        return source, {}
    characters = set(source)
    marks = [c for c in characters if c in _JOINERS or unicodedata.category(c)[0] == 'M']
    if not marks:
        return source, {}
    letters = (letter for letter in map(chr, _LETTERS) if letter not in characters)
    hidden = str.maketrans(dict(zip(marks, letters)))
    source = re.sub(r'(?<=\w)[' + ''.join(marks) + ']+',
                    lambda match: match.group().translate(hidden), source)
    return source, {ord(letter): chr(mark) for mark, letter in hidden.items()}


def restore_marks(tokens, marks):
    for token in tokens:
        # A reader can keep more text on its own kind of token.
        attributes = getattr(token, '__dict__', {})
        text = token.translate(marks)
        texts = {name: value.translate(marks) for name, value in attributes.items() if isinstance(value, str)}
        if text == token and all(attributes[name] == value for name, value in texts.items()):
            yield token  # Some tokens are compared by identity.
        else:
            restored = str.__new__(type(token), text)
            if attributes:
                vars(restored).update(attributes, **texts)
            yield restored

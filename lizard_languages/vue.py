'''
Language parser for Vue.js files
'''

import re
from itertools import repeat

from .js_style_regex_context import REGEX_TOKEN
from .javascript_templates import LINE_COMMENT, _template_end
from .typescript import TypeScriptReader
from .tsx import TSXReader

# The markup around the script blocks: a comment, an interpolation (up to
# the first '}}', as in Vue) or a tag. A quoted attribute value, or a
# Svelte one in braces, can hold a '>'; a '<' ends a tag.
_MARKUP_COMMENT = r'<!--.*?(?:-->|\Z)'
_MARKUP_INTERPOLATION = r'\{\{.*?\}\}'
_MARKUP_TAG = r"""<(/?)([A-Za-z][^\s/<>]*)(?:=\s*(?:"[^"]*"|'[^']*'|\{[^}]*\})|[^<>])*>?"""
_MARKUP = re.compile('|'.join((_MARKUP_COMMENT, _MARKUP_INTERPOLATION, _MARKUP_TAG)), re.S)
_CDATA = r'<!\[CDATA\[.*?(?:\]\]>|\Z)'
_V_PRE_MARKUP = re.compile('|'.join((_MARKUP_COMMENT, _CDATA, _MARKUP_TAG)), re.S)
_ATTRIBUTE = re.compile(
    r'''([^\s"'<>/=]+)(?:\s*=\s*(?:"([^"]*)"|'([^']*)'|([^\s>]*)))?''')
_SCRIPT_END_LOWERCASE = re.compile(r'</script(?=[\s/>]|\Z)')
_SCRIPT_END = re.compile(r'</(?ai:script)(?=[\t\n\f\r >])')
# The tags whose code Vue surely compiles as TypeScript. It ignores `LANG`.
_TAG_OPTIONS = r'(?:[\t\n\f\r ]+(?:setup|generic="[^"]*"))*'
_TYPESCRIPT_TAG = re.compile(
    '<script' + _TAG_OPTIONS + r'[\t\n\f\r ]+lang="tsx?"' + _TAG_OPTIONS + r'[\t\n\f\r ]*>')
# In a script, a closing tag in a string, a comment or a template is text.
_SCRIPT_TEXT_OR_END = re.compile(
    r'/\*.*?\*/|' + LINE_COMMENT
    + r'''|"(?:\\.|[^"\\\n])*"|'(?:\\.|[^'\\\n])*'|''' + REGEX_TOKEN
    + r'|`|' + _SCRIPT_END_LOWERCASE.pattern, re.S)
# Elements of a template that hold only text, as in an HTML parser.
_TEXT_ELEMENTS = frozenset(('script', 'style', 'textarea', 'title'))
_SCRIPT_END_TAIL = re.compile(r'[\t\n\f\r ]*>')
# The blocks of reused source objects (warmed analyzer batches): the same
# code strings keep their memoized regex marks.
_BLOCK_CACHE = {}

_VOID_TAGS = frozenset((
    'area', 'base', 'br', 'col', 'embed', 'hr', 'img', 'input', 'link',
    'meta', 'param', 'source', 'track', 'wbr',
))


def _attributes(tag):
    """The name and the value of each attribute of a start tag."""
    for match in _ATTRIBUTE.finditer(tag, 1):
        yield match.group(1), next(
            (v for v in match.group(2, 3, 4) if v is not None), '')


def _attribute(tag, name):
    """The value of an attribute of a start tag, or None without it."""
    return next((value for key, value in _attributes(tag)
                 if key.lower() == name), None)


class _ScriptTag(str):
    """The opening tag of a script block; it gives the lang of the code."""

    @property
    def lang(self):
        return (_attribute(self, 'lang') or 'js').lower()


def _script_blocks(source, end_pattern, find_blocks=None):
    """(tag start, tag, code, code end) of each top-level script block."""
    key = (id(source), end_pattern)
    if find_blocks is None:
        find_blocks = _find_script_blocks
    else:
        key += (find_blocks,)
    cached = _BLOCK_CACHE.get(key)
    if cached is not None and cached[0] is source:
        return cached[1]
    blocks = [
        (tag_start, _ScriptTag(source[tag_start:code_start]),
         source[code_start:code_end], code_end)
        for tag_start, code_start, code_end in find_blocks(source, end_pattern)]
    _BLOCK_CACHE[key] = (source, blocks)
    return blocks


def _find_script_blocks(source, end_pattern):
    """(tag start, code start, code end) of each top-level script block.

    As in the Vue compiler, a top-level HTML <template> holds nested markup,
    and the other top-level blocks hold text up to their closing tag."""
    pos = 0
    while True:
        match = _MARKUP.search(source, pos)
        if match is None:
            return
        pos = match.end()
        name = match.group(2)
        if name is None or match.group(1) or match.group().endswith('/>'):
            continue
        if name == 'template' and _attribute(
                match.group(), 'lang') in (None, 'html'):
            # Svelte shares the block finder but has no v-pre directive.
            template_v_pre = end_pattern is _SCRIPT_END
            literal = name if template_v_pre and _has_v_pre(match.group(), name) else None
            # Recover after the opening tag if the template did not close.
            pos = _markup_end(source, pos, template_v_pre, literal) or pos
        elif name == 'script':
            end = _script_end(source, pos, end_pattern)
            yield match.start(), pos, end
            pos = end
        else:
            end = source.find('</' + name, pos)
            if end >= 0:
                pos = end


def _script_end(source, pos, end_pattern):
    """Where the code ends: at the first closing tag, as in Vue. When another
    closing tag follows before the next script, the first one was text in
    the code, and the first closing tag outside strings, comments and
    templates ends it."""
    end = end_pattern.search(source, pos)
    if end is None:
        return len(source)
    # Keep the recovery scan on its original lowercase boundaries.
    if not source.startswith('</script', end.start()):
        return end.start()
    stray = _SCRIPT_END_LOWERCASE.search(source, end.end())
    if stray is None or source.find('<script', end.end(), stray.start()) >= 0:
        return end.start()
    while True:
        match = _SCRIPT_TEXT_OR_END.search(source, pos)
        if match is None:
            return end.start()
        token = match.group()
        if token.startswith('</'):
            return match.start()
        if token.startswith('//') and '</script' in token:
            # The markup end tag can close the script on the comment line.
            for tag in re.finditer(r'</script', token):
                if _SCRIPT_END_TAIL.match(source, match.start() + tag.end()):
                    return match.start() + tag.start()
        if token == '`':
            pos, expressions = _template_end(source, match.start())
            if expressions is None:
                return end.start()
        else:
            pos = match.end()


def _markup_end(source, pos, template_v_pre, literal=None):
    """Count nested tags of the same name. Only v-pre makes braces literal."""
    markup = _V_PRE_MARKUP if literal else _MARKUP
    target = literal or 'template'
    depth = 1
    while True:
        match = markup.search(source, pos)
        if match is None:
            return None
        pos = match.end()
        name, tag = match.group(2), match.group()
        if name is None or tag.endswith('/>'):
            continue
        if template_v_pre and not literal and not match.group(1) and _has_v_pre(tag, name):
            # One level suffices because the whole subtree inherits v-pre.
            pos = _markup_end(source, pos, template_v_pre, name.lower()) or pos
        elif (name.lower() if literal else name) == target:
            depth += -1 if match.group(1) else 1
            if depth == 0:
                return pos
        elif not match.group(1) and (
                name.lower() in _TEXT_ELEMENTS
                or (not template_v_pre and 'v-pre' in tag and _attribute(tag, 'v-pre') is not None)):
            end = source.find('</' + name, pos)
            if end >= 0:
                pos = end


def _has_v_pre(tag, name):
    """Only an attribute can start v-pre, never the element name or a value."""
    if 'v-pre' not in tag or name in _VOID_TAGS or name.lower() in _TEXT_ELEMENTS:
        return False
    return any(attr.group(1) == 'v-pre'
               for attr in _ATTRIBUTE.finditer(tag, 1 + len(name)))


class VueReader(TypeScriptReader):
    # pylint: disable=R0903

    ext = ['vue']
    language_names = ['vue', 'vuejs']
    # A lang="tsx" block keeps whole templates, as in a .tsx file.
    _scan_atomic_templates = True
    script_tokens = staticmethod(TypeScriptReader.generate_tokens)
    _script_end_pattern = _SCRIPT_END

    def __init__(self, context):
        super(VueReader, self).__init__(context)
        self.context.surely_typescript = False

    @classmethod
    def generate_tokens(cls, source_code, addition='', token_class=None):
        """The code of the script blocks, tokenized by their lang, and the
        tokens of the markup around them."""
        pos = 0
        blocks = cls._read_script_blocks(source_code)
        for tag_start, tag, code, code_end in blocks:
            yield from cls.markup_tokens(source_code, pos, tag_start)
            yield from cls.tag_tokens(tag)
            tokenizer = (TSXReader.generate_tokens if tag.lang in ('tsx', 'jsx')
                         else TypeScriptReader.generate_tokens)
            yield from tokenizer(code, addition, token_class)
            pos = code_end
        yield from cls.markup_tokens(source_code, pos, len(source_code))

    @classmethod
    def _read_script_blocks(cls, source):
        return _script_blocks(source, cls._script_end_pattern)

    @staticmethod
    def markup_tokens(source_code, start, end):
        """The markup keeps only its newlines, so the lines are those of
        the file."""
        return repeat('\n', source_code.count('\n', start, end))

    @staticmethod
    def tag_tokens(tag):
        """The tokens of a script tag: the tag, for code_tokens."""
        return (tag,)

    def code_tokens(self, tokens):
        """Code tokens; a script tag sets the lang of the code after it."""
        for token in tokens:
            if token.__class__ is _ScriptTag:
                self.context.class_field_annotations = token.lang in (
                    'ts', 'tsx', 'typescript')
                self.context.surely_typescript = bool(_TYPESCRIPT_TAG.fullmatch(token))
                yield from repeat('\n', token.count('\n'))
            else:
                yield token

"""
Per-file analysis: the token processors every analysis runs and the file
analyzer that reads one source file and drives its language reader.
"""
import re
import sys
from lizard_languages import get_reader_for, CLikeReader
from lizard_languages.token_pattern import is_grouped_type_argument_token
from lizard_ext import auto_read
from lizard_core.function_info import FileInformation
from lizard_core.file_info_builder import FileInfoBuilder

GO_GENERATED_CODE_MARKER = re.compile(r'^// Code generated .* DO NOT EDIT\.$')


def _fold_wrapped_type_argument(token):
    lines = [line for line in map(str.strip, token.split('\n')) if line]
    parts = [lines[0]]
    for previous, line in zip(lines, lines[1:]):
        if not (previous.endswith('<') or line.startswith('>')):
            parts.append(' ')
        parts.append(line)
    return ''.join(parts), len(lines) - 1


def preprocessing(tokens, reader):
    if hasattr(reader, "preprocess"):
        return reader.preprocess(tokens)
    return (t for t in tokens if not t.isspace() or t == '\n')


def comment_counter(tokens, reader):
    for token in tokens:
        comment = reader.get_comment_from_token(token)
        if comment is not None:
            extra_lines = comment.splitlines()[1:]
            if extra_lines and hasattr(reader, 'multiline_comment'):
                reader.multiline_comment(len(extra_lines))
            for _ in extra_lines:
                yield '\n'
            stripped = comment.strip()
            if stripped.startswith("#lizard forgive global"):
                reader.context.forgive_global = True
            elif stripped.startswith("#lizard forgives("):
                match = re.search(r'#lizard forgives?\(([^)]*)\)', stripped)
                if match:
                    metrics = {m.strip() for m in match.group(1).split(',') if m.strip()}
                    reader.context.forgive_metrics(metrics)
            elif stripped.startswith("#lizard forgive"):
                reader.context.forgive = True
            if ("GENERATED CODE" in comment or
                    GO_GENERATED_CODE_MARKER.match(token.rstrip('\r'))):
                return
        else:
            yield token


def line_counter(tokens, reader):
    context = reader.context
    keeps_spaces = reader.keeps_spaces
    context.current_line = 1
    newline = 1
    for token in tokens:
        if keeps_spaces and token != "\n" and token.isspace():
            yield token
        elif token != "\n":
            count = token.count('\n')
            context.current_line += count
            nloc = count + newline
            if count and is_grouped_type_argument_token(token):
                token, continuation_lines = _fold_wrapped_type_argument(token)
                nloc = continuation_lines + newline
            context.add_nloc(nloc)
            newline = 0
            yield token
        else:
            context.current_line += 1
            newline = 1


def token_counter(tokens, reader):
    context = reader.context
    keeps_spaces = reader.keeps_spaces
    for token in tokens:
        if not (keeps_spaces and token.isspace()):
            context.fileinfo.token_count += 1
            context.current_function.token_count += 1
        yield token


def condition_counter(tokens, reader):
    conditions = reader.conditions
    for token in tokens:
        if token in conditions and not getattr(token, 'is_member_name', False):
            reader.context.add_condition()
        yield token


_DEFAULT_PROCESSORS = (
    preprocessing, comment_counter, line_counter, token_counter, condition_counter)


class FileAnalyzer(object):  # pylint: disable=R0903

    def __init__(self, extensions):
        self.processors = extensions

    def __call__(self, filename):
        try:
            return self.analyze_source_code(
                filename, auto_read(filename))
        except UnicodeDecodeError:
            sys.stderr.write("Error: doesn't support none utf encoding '%s'\n"
                             % filename)
        except IOError:
            sys.stderr.write("Error: Fail to read source file '%s'\n"
                             % filename)
        except IndexError:
            sys.stderr.write("Error: Fail to parse file '%s'\n"
                             % filename)
            raise
        return FileInformation(filename, 0, [])

    def analyze_source_code(self, filename, code):
        context = FileInfoBuilder(filename)
        make_reader = get_reader_for(filename) or CLikeReader
        reader = make_reader(context)
        generate_tokens = reader.generate_tokens
        tokens = generate_tokens(code)
        defaults = []
        try:
            processors = self.processors
            if _declares(make_reader, '_token_marks'):
                plain_tokens, marked_tokens = make_reader._token_marks
                if generate_tokens is plain_tokens and _all_shipped(processors):
                    tokens = marked_tokens(code, tokens)
            for processor in processors:
                tokens = processor(tokens, reader)
                defaults.extend(_default_values(processor))
            for _ in reader(tokens, reader):
                pass
        except RecursionError as e:
            sys.stderr.write(
                "[skip] fail to process '%s' with RecursionError - %s\n" %
                (filename, e))
        _add_default_values(context.fileinfo.function_list, defaults)
        return context.fileinfo


def _all_shipped(processors):
    """Whether all processors come with Lizard. A token that another processor
    copies loses its mark, so such a run keeps the plain tokens."""
    return ((type(processors) is list or type(processors) is tuple)
            and all(map(_is_shipped, processors)))


def _is_shipped(processor):
    """Whether Lizard's own code runs. An object with its own metadata, or that
    replaces a part of its class, is a custom one. A flag cannot change tokens."""
    cls = type(processor)
    if not (any(processor is step for step in _DEFAULT_PROCESSORS)
            or _declares(cls, '_keeps_token_marks')):
        return False
    state = vars(processor)
    return type(state) is dict and all(
        type(name) is str and name != 'FUNCTION_INFO'
        and (type(value) is bool or not hasattr(cls, name))
        for name, value in state.items())


def _declares(cls, name):
    """Whether the class itself sets the name. A subclass can differ, so it does not."""
    return type(cls) is type and name in vars(cls)


def _default_values(processor):
    return [(name, info["default"])
            for name, info in getattr(processor, "FUNCTION_INFO", {}).items()
            if "default" in info]


def _add_default_values(functions, defaults):
    """An extension sets its value on the function that is current when
    a token passes. A reader can start and end a function between two
    tokens, such as a last arrow function argument before a line break,
    and the extension never sees that function.  A class-level fallback,
    such as the cognitive complexity one, is not a value of the function."""
    for name, value in defaults:
        for function in functions:
            if name not in vars(function):
                setattr(function, name, value)

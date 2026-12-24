"""Count nested control structures delimited by indentation."""


def count_indented_structures(tokens, reader, context, structures):
    """Count structures at statement starts using the reader's indentation.

    The reader distinguishes statement starts from continued lines. An open
    bracket also carries the current statement across physical lines.
    """
    open_levels = {}
    brackets = 0
    last_line = None
    statement_start = True
    for token in tokens:
        line = context.current_line
        if line != last_line and brackets == 0:
            statement_start = getattr(reader, 'is_statement_line', True)
        last_line = line
        if not hasattr(context.current_function, "max_nested_structures"):
            context.current_function.max_nested_structures = 0
        if statement_start and token == 'async':
            yield token
            continue
        if statement_start and (
                token in structures or
                (token == 'match' and getattr(reader, '_keyword_match', False))):
            _open_indented_structure(open_levels, context)
        if token in ('(', '[', '{'):
            brackets += 1
        elif token in (')', ']', '}'):
            brackets = max(brackets - 1, 0)
        statement_start = False
        yield token


def _open_indented_structure(open_levels, context):
    function = context.current_function
    level = context.current_nesting_level
    levels = open_levels.setdefault(id(function), [])
    # The new structure closes earlier structures at its level or deeper.
    while levels and levels[-1] >= level:
        levels.pop()
    levels.append(level)
    if function.max_nested_structures < len(levels):
        function.max_nested_structures = len(levels)

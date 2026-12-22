from lizard import analyze_file


def get_kotlin_function_list(source_code):
    return analyze_file.analyze_source_code(
        "a.kt", source_code
    ).function_list


def function_range_and_ccn(functions):
    return [
        (function.name, function.start_line, function.end_line,
         function.cyclomatic_complexity)
        for function in functions
    ]

from lizard import FileAnalyzer, analyze_file, get_extensions


def get_scala_function_list(source_code):
    return analyze_file.analyze_source_code(
        "a.scala", source_code).function_list


def status_metrics(expression):
    analyzer = FileAnalyzer(get_extensions(['ND', 'NS', 'cognitive']))
    source = (
        'object Status {\n'
        'def status(ok: Boolean, verbose: Boolean, id: Int): String = ' + expression + '\n}')
    function, = analyzer.analyze_source_code('status.scala', source).function_list
    return (function.cyclomatic_complexity, function.max_nesting_depth,
            function.max_nested_structures, function.cognitive_complexity)


def nested_structures(source_code):
    analyzer = FileAnalyzer(get_extensions(['NS']))
    functions = analyzer.analyze_source_code('a.scala', source_code).function_list
    return [function.max_nested_structures for function in functions]

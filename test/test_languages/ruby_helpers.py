from lizard import FileAnalyzer, get_extensions


def createTestContext():
    return FileAnalyzer(get_extensions(['nd']))


def nesting_depth(source):
    function, = createTestContext().analyze_source_code('jobs.rb', source).function_list
    return function.max_nesting_depth

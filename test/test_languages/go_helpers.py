from lizard import FileAnalyzer, get_extensions


def functions_with_nesting_depth(code, *extensions):
    analyzer = FileAnalyzer(get_extensions([*extensions, 'nd']))
    return analyzer.analyze_source_code('work.go', 'package work\n' + code).function_list


def nesting_depths(code):
    return {f.name: f.max_nesting_depth for f in functions_with_nesting_depth(code)}

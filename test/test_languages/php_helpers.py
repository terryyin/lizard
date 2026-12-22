from lizard import analyze_file, FileAnalyzer, get_extensions
from lizard_ext.lizardcomplextags import LizardExtension as ComplexTags
from lizard_ext.lizardnd import LizardExtension as NestDepth


def get_php_function_list(source_code):
    return analyze_file.analyze_source_code("a.php", source_code).function_list


def get_php_function_list_with_nesting_depth(source_code):
    return FileAnalyzer(get_extensions([NestDepth()])).analyze_source_code(
        "a.php", source_code).function_list


def php_metrics(source_code):
    analyzer = FileAnalyzer(get_extensions(
        ['cognitive', 'nd', 'ns', ComplexTags()]))
    return [(f.name, f.cyclomatic_complexity, f.cognitive_complexity,
             f.max_nesting_depth, f.max_nested_structures, f.complex_tags)
            for f in analyzer.analyze_source_code(
                "a.php", source_code).function_list]

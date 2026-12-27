import unittest
from lizard import analyze_file, FileAnalyzer, get_extensions

def get_gdscript_function_list(source_code):
    return analyze_file.analyze_source_code(
        "a.gd", source_code).function_list

class TestGDScript(unittest.TestCase):
    def test_match_preserves_subject_token(self):
        source = """func classify(value):
    match value:
        1:
            return 1
        _:
            return 0
"""

        function, = get_gdscript_function_list(source)

        self.assertEqual(16, function.token_count)

    def test_empty(self):
        functions = get_gdscript_function_list("")
        self.assertEqual(0, len(functions))

    def test_top_level_function(self):
        functions = get_gdscript_function_list(
            "func a():\n" +
            "    pass")
        self.assertEqual(1, len(functions))

    def test_elif_keyword(self):
        """
        Test that GDScript correctly counts elif keyword.
        GDScript uses Python-like syntax with if/elif/else.
        """
        code = '''
func test_if_else(x, y):
    if x > 0:
        print("positive")
    else:
        print("not positive")
    
    if y > 10:
        return "high"
    elif y > 5:
        return "medium"
    else:
        return "low"
        '''
        functions = get_gdscript_function_list(code)
        self.assertEqual(1, len(functions))
        
        # Expected: 4 = base(1) + if(1) + if(1) + elif(1)
        self.assertEqual(4, functions[0].cyclomatic_complexity, 
                        "GDScript should count elif keyword")

    def test_nested_named_lambdas_use_each_enclosing_name_once(self):
        functions = get_gdscript_function_list("""
extends Node

func build_formatter(prefix):
    var with_suffix = func apply_suffix(suffix):
        var formatter = func combine(value):
            return prefix + value + suffix
        return formatter
    return with_suffix
""")
        self.assertEqual(
            ['build_formatter.apply_suffix.combine',
             'build_formatter.apply_suffix', 'build_formatter'],
            [function.name for function in functions])
        self.assertEqual('build_formatter.apply_suffix.combine( value )',
                         functions[0].long_name)

    def test_one_line_functions(self):
        functions = get_gdscript_function_list(
            "func a(): return 1\n"
            "func b() -> int: return 2\n"
            "func c():\n"
            "    return 3\n")
        self.assertEqual(
            [('a', 1, 1), ('b', 2, 2), ('c', 3, 4)],
            [(f.name, f.start_line, f.end_line) for f in functions])

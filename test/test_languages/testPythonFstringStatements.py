import unittest

from .testPython import get_python_function_list


class Test_Python_fstring_statements(unittest.TestCase):
    def test_case_in_a_multiline_field_is_a_variable(self):
        source = (
            'def render(case):\n'
            '    return f"{# a comment can contain }\n'
            '        case}"\n'
            'def next_step():\n'
            '    return 1\n')

        functions = get_python_function_list(source)

        self.assertEqual(
            [('render', 1, 1, 3), ('next_step', 1, 4, 5)],
            [(f.name, f.cyclomatic_complexity, f.start_line, f.end_line) for f in functions])

    def test_unindented_field_does_not_end_a_case_guard_function(self):
        source = '''def render(subject, case):
    match subject:
        case (0, _) if f"{# }
case}" == "enabled":
            if case:
                return 1
    return 0

def next_step():
    return 1
'''

        functions = get_python_function_list(source)

        self.assertEqual(
            [('render', 4, 1, 7), ('next_step', 1, 9, 10)],
            [(f.name, f.cyclomatic_complexity, f.start_line, f.end_line) for f in functions])

    def test_field_closer_does_not_start_a_new_statement(self):
        source = '''def render(value):
    result = f"{value  # }
}" + ("yes" if value else "no")
    return result

def next_step():
    return 1
'''

        functions = get_python_function_list(source)

        self.assertEqual(
            [('render', 2, 1, 4), ('next_step', 1, 6, 7)],
            [(f.name, f.cyclomatic_complexity, f.start_line, f.end_line) for f in functions])

    def test_fstring_continuations_do_not_open_nested_suites(self):
        from lizard import FileAnalyzer, get_extensions

        for expression in (
                'f"{value\n    if flag else 0}"',
                'f"{value # Closing brace }\n    }" if flag else ""',
                'f"{value["name"]\n    }" if flag else ""'):
            with self.subTest(expression=expression):
                source = f'''def render(value, flag):
    if value:
        return {expression}
    return ""

def next_step(value, flag):
    if value:
        if flag:
            return 1
    return 0
'''
                analyzer = FileAnalyzer(get_extensions(['ns']))

                functions = analyzer.analyze_source_code('render.py', source).function_list

                self.assertEqual(
                    [('render', 3, 1), ('next_step', 3, 2)],
                    [(f.name, f.cyclomatic_complexity, f.max_nested_structures) for f in functions])

    def test_comment_ends_at_each_python_newline_in_a_field(self):
        for newline in ('\n', '\r\n', '\r'):
            with self.subTest(newline=newline):
                source = (
                    'def render(padded):\n'
                    '    return f"{(1 if padded else 2) # a comment can contain }'
                    + newline
                    + '        + 0}"\n'
                    'def next_step():\n'
                    '    return 1\n')

                functions = get_python_function_list(source)

                self.assertEqual(
                    [('render', 2, 1, 3), ('next_step', 1, 4, 5)],
                    [(f.name, f.cyclomatic_complexity, f.start_line, f.end_line)
                     for f in functions])

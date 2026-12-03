import unittest


class Test_Python_case_captures(unittest.TestCase):
    def _get_funcs(self, code, *extensions):
        from lizard import FileAnalyzer, get_extensions
        return FileAnalyzer(get_extensions(list(extensions))).analyze_source_code(
            "a.py", code).function_list

    def test_case_capture_uses_the_same_metrics_as_other_capture_names(self):
        code = """\
def find_open_case(search):
    match search:
        case ("open", item) if item.is_open:
            if item.is_ready:
                return item
        case _:
            return None
"""
        for extensions, expected_ccn in ((("ND",), 5), (("ND", "modified"), 4)):
            with self.subTest(extensions=extensions):
                control = self._get_funcs(code, *extensions)[0]
                capture = self._get_funcs(code.replace("item", "case"), *extensions)[0]
                self.assertEqual(expected_ccn, capture.cyclomatic_complexity)
                self.assertEqual(control.max_nesting_depth, capture.max_nesting_depth)

    def test_case_call_keeps_the_next_match_and_case_statements(self):
        code = """\
def classify(value, case):
    match value:
        case 1:
            case(value)
            match value:
                case 2:
                    return True
        case _:
            return False
"""
        for extensions, expected_ccn in (((), 4), (('modified',), 3)):
            with self.subTest(extensions=extensions):
                function, = self._get_funcs(code, *extensions)
                self.assertEqual(expected_ccn, function.cyclomatic_complexity)

    def test_wrapped_fstring_guard_keeps_case_operand_roles(self):
        code = """\
def classify(value):
    match value:
        case (1, item) if (
            f"{item}" and item
        ):
            return item
        case _:
            return None
"""
        control, = self._get_funcs(code, 'ND')
        function, = self._get_funcs(code.replace('item', 'case'), 'ND')
        self.assertEqual(5, function.cyclomatic_complexity)
        self.assertEqual(control.max_nesting_depth, function.max_nesting_depth)

    def test_bare_case_expression_before_semicolon_is_an_identifier(self):
        code = """\
def keep_value(case):
    case; return case
"""
        function, = self._get_funcs(code)
        self.assertEqual(1, function.cyclomatic_complexity)

    def test_case_guard_keeps_explicit_crlf_continuation(self):
        source = (
            'def dispatch(value):\r\n'
            '    match value:\r\n'
            '        case 1 \\\r\n'
            '            if value:\r\n'
            '            return True\r\n'
            '        case _:\r\n'
            '            return False\r\n')
        function, = self._get_funcs(source)
        self.assertEqual(4, function.cyclomatic_complexity)

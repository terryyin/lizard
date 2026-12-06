import unittest


class Test_Python_match_case_with_modified_ccn(unittest.TestCase):
    """Tests for match/case interaction with the --modified CCN extension."""

    def _get_funcs(self, code, *extensions):
        from lizard import FileAnalyzer, get_extensions
        return FileAnalyzer(get_extensions(list(extensions))).analyze_source_code(
            "a.py", code).function_list

    def test_match_case_not_cancelled_by_modified_extension(self):
        """lizardmodified treats Python match/case like switch/case:
        the whole block counts as 1 (not 1 per arm)."""
        from lizard_ext.lizardnd import LizardExtension as NestDepth
        from lizard_ext.lizardmodified import LizardExtension as Modified
        code = '''
def f(x):
    match x:
        case 1:
            return "one"
        case 2:
            return "two"
        case _:
            return "other"
'''
        normal = self._get_funcs(code, NestDepth())
        modified = self._get_funcs(code, NestDepth(), Modified())
        # Regular CCN: 1 base + 3 case arms
        self.assertEqual(4, normal[0].cyclomatic_complexity)
        # Modified CCN: 1 base + 1 for the whole match block (like switch/case)
        self.assertEqual(2, modified[0].cyclomatic_complexity)

    def test_match_subject_name_does_not_add_a_modified_branch(self):
        from lizard_ext.lizardmodified import LizardExtension as Modified
        code = '''
def summarize_match(match):
    match match:
        case {"score": score} if score > 0:
            return score
        case _:
            return 0
'''
        functions = self._get_funcs(code, Modified())
        self.assertEqual(3, functions[0].cyclomatic_complexity)

    def test_match_capture_name_does_not_add_a_modified_branch(self):
        from lizard_ext.lizardmodified import LizardExtension as Modified
        code = '''
def read_result(result):
    match result:
        case ("ok", match):
            return match
        case _:
            return None
'''
        functions = self._get_funcs(code, Modified())
        self.assertEqual(2, functions[0].cyclomatic_complexity)

    def test_wrapped_match_subject_does_not_add_a_modified_branch(self):
        from lizard_ext.lizardmodified import LizardExtension as Modified
        from lizard_ext.lizardnd import LizardExtension as NestDepth
        code = '''
def classify(match):
    match (
        match,
    ):
        case (value,):
            return value
'''
        function, = self._get_funcs(code, Modified(), NestDepth())
        self.assertEqual((2, 1), (function.cyclomatic_complexity, function.max_nesting_depth))

    def test_wrapped_match_capture_does_not_add_a_modified_branch(self):
        from lizard_ext.lizardmodified import LizardExtension as Modified
        from lizard_ext.lizardnd import LizardExtension as NestDepth
        code = '''
def read_result(result):
    match result:
        case (
            "ok",
            match,
        ):
            return match
'''
        function, = self._get_funcs(code, Modified(), NestDepth())
        self.assertEqual((2, 1), (function.cyclomatic_complexity, function.max_nesting_depth))

    def test_nested_match_after_fstring_parenthesis_fills(self):
        from lizard_ext.lizardmodified import LizardExtension as Modified
        code = '''
def classify(value):
    match (f"{value:(>2}"):
        case _:
            match (f"{value:)>2}"):
                case _:
                    return True
'''
        function, = self._get_funcs(code, Modified())
        self.assertEqual(3, function.cyclomatic_complexity)

    def test_nested_match_after_bare_carriage_return(self):
        from lizard_ext.lizardmodified import LizardExtension as Modified
        code = '''
def classify(case, value):
    match value:
        case _:
            case
            match value:
                case _:
                    return True
'''
        code = code.replace('            case\n', '            case\r')
        functions = self._get_funcs(code, Modified())
        self.assertEqual(3, functions[0].cyclomatic_complexity)

    def test_interpolated_case_guard_keeps_one_arm(self):
        for guard in ('f"{record["mode"]}:{case}"',
                      'f"{# }\n            case}"',
                      'f"{# }\r            case}"'):
            with self.subTest(guard=guard):
                code = f'''def select(subject, record, case):
    match subject:
        case (0, _) if {guard} == "enabled":
            return 1
    return 0

def next_step():
    return 1
'''

                functions = self._get_funcs(code)

                self.assertEqual(
                    [('select', 3), ('next_step', 1)],
                    [(f.name, f.cyclomatic_complexity) for f in functions])

    def test_interpolated_match_subject_counts_only_the_statement(self):
        from lizard_ext.lizardmodified import LizardExtension as Modified
        for newline in ('\n', '\r'):
            with self.subTest(newline=newline):
                code = f'''def select(match):
    match (
        f"{{# }}{newline}            match}}"
    ):
        case "enabled":
            return True
    return False

def next_step():
    return 1
'''

                functions = self._get_funcs(code, Modified())

                self.assertEqual(
                    [('select', 2, 1, 8), ('next_step', 1, 10, 11)],
                    [(f.name, f.cyclomatic_complexity, f.start_line, f.end_line)
                     for f in functions])

    def test_case_variable_not_penalised_by_modified_extension(self):
        """'case = 5' must not drive complexity negative under lizardmodified."""
        from lizard_ext.lizardnd import LizardExtension as NestDepth
        from lizard_ext.lizardmodified import LizardExtension as Modified
        code = '''
def f():
    case = 5
    return case
'''
        modified = self._get_funcs(code, NestDepth(), Modified())
        self.assertEqual(1, modified[0].cyclomatic_complexity)

    def test_match_function_call_not_penalised_by_modified_extension(self):
        """'match(x)' as a function call must not add a block bonus under lizardmodified."""
        from lizard_ext.lizardnd import LizardExtension as NestDepth
        from lizard_ext.lizardmodified import LizardExtension as Modified
        code = '''
def f(x):
    match(x)
    return x
'''
        modified = self._get_funcs(code, NestDepth(), Modified())
        self.assertEqual(1, modified[0].cyclomatic_complexity)

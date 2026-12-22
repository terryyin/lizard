import unittest

from lizard import analyze_file


def _class_member_metrics(filename, source):
    """Name, start line, parameters, CCN, and token count from the language reader."""
    return [
        (function.name, function.start_line, function.parameters,
         function.cyclomatic_complexity, function.token_count)
        for function in analyze_file.analyze_source_code(filename, source).function_list
    ]


def _handler_with_keyword_method(value, name='catch'):
    """A semicolonless generic field, a keyword-named method, then `next`."""
    return f"""class Handler {{
  retries = {value}
  {name}(e: boolean) {{ if (e) return 1; return 0 }}
  next() {{ return 1 }}
}}"""


class Test_keyword_method_after_a_completed_class_field(unittest.TestCase):
    """A field that has already ended leaves the next keyword-named method."""

    def test_semicolon_field_keeps_the_method_in_typescript(self):
        source = "class K { n = 1;\n catch(e) { if (e) {} } }"
        for filename in ("member.ts", "member.tsx"):
            with self.subTest(filename=filename):
                self.assertEqual(
                    [("catch", 2, ["e"], 2, 11)],
                    _class_member_metrics(filename, source))

    def test_generic_constructor_field_keeps_the_method_in_typescript(self):
        source = "class K { n = new Map<string, number>();\n catch(e) { if (e) {} } }"
        for filename in ("member.ts", "member.tsx"):
            with self.subTest(filename=filename):
                self.assertEqual(
                    [("catch", 2, ["e"], 2, 11)],
                    _class_member_metrics(filename, source))

    def test_semicolon_field_keeps_the_method_in_javascript(self):
        source = "class K { n = 1;\n catch(e) { if (e) {} } }"
        self.assertEqual(
            [("catch", 2, ["e"], 2, 11)],
            _class_member_metrics("a.js", source))

    def test_semicolonless_number_field_keeps_the_method_in_typescript(self):
        source = "class K { n = 1\n catch(e) { if (e) {} } }"
        for filename in ("member.ts", "member.tsx"):
            with self.subTest(filename=filename):
                self.assertEqual(
                    [("catch", 2, ["e"], 2, 11)],
                    _class_member_metrics(filename, source))

    def test_semicolonless_call_field_keeps_the_method_in_typescript(self):
        source = "class K { n = fn()\n catch(e) { if (e) {} } }"
        for filename in ("member.ts", "member.tsx"):
            with self.subTest(filename=filename):
                self.assertEqual(
                    [("catch", 2, ["e"], 2, 11)],
                    _class_member_metrics(filename, source))

    def test_semicolonless_number_field_keeps_the_method_in_javascript(self):
        source = "class K { n = 1\n catch(e) { if (e) {} } }"
        self.assertEqual(
            [("catch", 2, ["e"], 2, 11)],
            _class_member_metrics("a.js", source))

    def test_member_access_across_a_newline_is_not_a_method(self):
        source = "class K { n = obj.\n catch(e) { if (e) {} } }"
        for filename in ("a.js", "member.ts", "member.tsx"):
            with self.subTest(filename=filename):
                self.assertEqual([], _class_member_metrics(filename, source))

    def test_keyword_method_after_a_generic_field_value_without_semicolon(self):
        values = (
            'load<string, number>().of',
            'load<string, number>()?.of',
            'read<string, number>() ?? /abc/',
        )
        expected = [("catch", 3, ["e"], 2, 16), ("next", 4, [], 1, 6)]
        for suffix in ('ts', 'tsx'):
            for value in values:
                with self.subTest(suffix=suffix, value=value):
                    self.assertEqual(
                        expected,
                        _class_member_metrics(
                            'handler.' + suffix,
                            _handler_with_keyword_method(value)))

    def test_statement_keyword_method_after_a_generic_field_without_semicolon(self):
        expected_next = ("next", 4, [], 1, 6)
        for suffix in ('ts', 'tsx'):
            for name in ('do', 'try', 'else'):
                with self.subTest(suffix=suffix, name=name):
                    self.assertEqual(
                        [(name, 3, ["e"], 2, 16), expected_next],
                        _class_member_metrics(
                            'handler.' + suffix,
                            _handler_with_keyword_method(
                                'load<string, number>().of', name)))

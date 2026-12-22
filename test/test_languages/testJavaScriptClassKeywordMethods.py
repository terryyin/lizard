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
            'new Map<string, number>()',
            'new Map<string, number>().get("retries")!',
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

    def test_keyword_member_after_a_generic_constructor_field_without_semicolon(self):
        names = ('do', 'else', 'try', 'const', 'let', 'var', 'final')
        members = [(name, name) for name in names]
        members += [(name, name + '?') for name in names + ('catch', 'if')]
        expected_next = ("next", 4, [], 1, 6)
        for suffix in ('ts', 'tsx'):
            for name, member in members:
                with self.subTest(suffix=suffix, member=member):
                    functions = _class_member_metrics(
                        'handler.' + suffix,
                        _handler_with_keyword_method('new Map<string, number>()', member))
                    self.assertEqual((name, 3, ["e"], 2), functions[0][:4])
                    self.assertEqual([expected_next], functions[1:])

    def test_arrow_field_named_class_after_a_generic_constructor_field(self):
        source = """class Handler {
  retries = new Map<string, number>()
  class = (e: boolean) => e ? 1 : 0
  next() { return 1 }
}"""
        for suffix in ('ts', 'tsx'):
            with self.subTest(suffix=suffix):
                functions = _class_member_metrics('handler.' + suffix, source)
                self.assertEqual(("class", 3, ["e"], 2), functions[0][:4])
                self.assertEqual([("next", 4, [], 1, 6)], functions[1:])

    def test_keyword_member_after_a_field_value_without_semicolon(self):
        members = ('const', 'let', 'var', 'final', 'catch?', 'do?', 'if?')
        for suffix in ('ts', 'tsx'):
            for value in ('load<string, number>()', 'new Map()', '1'):
                for member in members:
                    with self.subTest(suffix=suffix, value=value, member=member):
                        self.assertEqual(
                            [(member.rstrip('?'), 3, ["e"], 2), ("next", 4, [], 1)],
                            [metrics[:4] for metrics in _class_member_metrics(
                                'handler.' + suffix,
                                _handler_with_keyword_method(value, member))])

    def test_declaration_word_method_after_a_field_value_in_javascript(self):
        for name in ('const', 'let', 'var', 'final'):
            with self.subTest(name=name):
                source = f"class Handler {{\n retries = 1\n {name}(e) {{ if (e) {{}} }}\n next() {{}} }}"
                self.assertEqual(
                    [(name, 3, ["e"], 2), ("next", 4, [], 1)],
                    [metrics[:4] for metrics in _class_member_metrics('handler.js', source)])

    def test_type_operator_continues_a_field_value_on_the_next_line(self):
        source = """class Handler {
  retries = load()
    as Map<string, number>
  next(e: boolean) { return e ? 1 : 0 }
}"""
        for suffix in ('ts', 'tsx'):
            with self.subTest(suffix=suffix):
                self.assertEqual(
                    [("next", 4, ["e"], 2)],
                    [metrics[:4] for metrics in _class_member_metrics('handler.' + suffix, source)])

    def test_method_named_like_a_modifier_after_an_arrow_field_without_semicolon(self):
        for name in ('static', 'async'):
            for value in ('ready ? new Map<string, number>() : null', 'null'):
                source = f"""class Registry {{
  create = (ready: boolean) => {value}
  {name}() {{}}
  next() {{ return 1 }}
}}"""
                for suffix in ('ts', 'tsx'):
                    with self.subTest(suffix=suffix, name=name, value=value):
                        self.assertEqual(
                            [("create", 2), (name, 3), ("next", 4)],
                            [metrics[:2] for metrics in _class_member_metrics('registry.' + suffix, source)])

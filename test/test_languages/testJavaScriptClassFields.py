import unittest

from lizard import analyze_file

from .testJavaScript import get_js_function_list


class Test_JavaScript_class_field_calls(unittest.TestCase):
    def test_conditional_field_calls_function_with_the_same_name(self):
        code = '''function build(ready) {
  return new class {
    load = ready ? load() : 0
    get result() { return this.load; }
  }().result;
}
function load() { return 2; }
'''
        functions = get_js_function_list(code)
        self.assertEqual([
            ('get result', 4, 4, [], 1),
            ('build', 1, 6, ['ready'], 2),
            ('load', 7, 7, [], 1),
        ], [(f.name, f.start_line, f.end_line, f.parameters, f.cyclomatic_complexity)
            for f in functions])

    def test_same_name_field_call_keeps_its_callback_and_the_next_field_arrow(self):
        code = '''function map(transform) { return transform(''); }
class Batch {
  map = map(value => value || 'fallback');
  decorate = (value) => value || 'default';
}
'''
        functions = get_js_function_list(code)
        self.assertEqual([
            ('map', 1, ['transform'], 1),
            ('(anonymous)', 3, ['value'], 2),
            ('decorate', 4, ['value'], 2),
        ], [(f.name, f.start_line, f.parameters, f.cyclomatic_complexity)
            for f in functions])


class Test_JavaScript_member_modifier_after_a_field(unittest.TestCase):
    """A field without ';' ends at the line of the next member's modifier."""

    def test_methods_with_modifiers_after_fields_without_semicolons(self):
        code = (
            "class A {\n"
            "  count = 0\n"
            "  async load(x) {\n"
            "    return x;\n"
            "  }\n"
            "  total = count + 1\n"
            "  static create() {\n"
            "    return new A();\n"
            "  }\n"
            "  name = 'a'\n"
            "  get value() {\n"
            "    return this.count;\n"
            "  }\n"
            "}\n"
        )
        self.assertEqual(
            [('load', 3, 5, 1), ('create', 7, 9, 0), ('get value', 11, 13, 0)],
            [(f.name, f.start_line, f.end_line, f.parameter_count)
             for f in get_js_function_list(code)])

    def test_escaped_method_starts_after_a_field_without_a_semicolon(self):
        for suffix in ('js', 'jsx', 'ts', 'tsx'):
            with self.subTest(suffix=suffix):
                code = r"""class C {
  a = 0
  \u0072ead(x) { if (x) return 1; return 0; }
  after(q) { return q; }
}"""
                functions = analyze_file.analyze_source_code('example.' + suffix, code).function_list

                self.assertEqual([(3, 3, ['x'], 2), (4, 4, ['q'], 1)], [
                    (f.start_line, f.end_line, f.parameters, f.cyclomatic_complexity)
                    for f in functions])

    def test_escaped_method_starts_after_an_arrow_field_without_a_semicolon(self):
        for suffix in ('js', 'jsx', 'ts', 'tsx'):
            with self.subTest(suffix=suffix):
                code = r"""class C {
  a = (v) => v || 1
  \u0072ead(x) { if (x) return 1; return 0; }
  after(q) { return q; }
}"""
                functions = analyze_file.analyze_source_code('example.' + suffix, code).function_list

                self.assertEqual([(2, 2, ['v'], 2), (3, 3, ['x'], 2), (4, 4, ['q'], 1)], [
                    (f.start_line, f.end_line, f.parameters, f.cyclomatic_complexity)
                    for f in functions])

    def test_field_keeps_fallback_callback_after_line_break(self):
        code = '''class Button {
  handler = this.onClick
    || (event => event && event.preventDefault())
  read(enabled) { return enabled && this.handler; }
}
'''
        functions = get_js_function_list(code)
        self.assertEqual(
            [('(anonymous)', 3, 3, ['event'], 2), ('read', 4, 4, ['enabled'], 2)],
            [(f.name, f.start_line, f.end_line, f.parameters, f.cyclomatic_complexity)
             for f in functions])

    def test_continued_field_keeps_nested_generic_constructor_callback(self):
        source = '''class Chart {
  series = 1
    + Number(new (Metric)<number>(value => value || 2).normalize(0))
  read() { return this.series; }
}
'''
        functions = analyze_file.analyze_source_code('sample.ts', source).function_list
        self.assertEqual(
            [('(anonymous)', 3, 3, ['value'], 2), ('read', 4, 4, [], 1)],
            [(f.name, f.start_line, f.end_line, f.parameters, f.cyclomatic_complexity)
             for f in functions])

    def test_async_value_on_the_next_line_is_still_the_field_value(self):
        code = (
            "class A {\n"
            "  handler =\n"
            "    async () => { return 1; }\n"
            "}\n"
        )
        self.assertEqual(['handler'],
                         [f.name for f in get_js_function_list(code)])

    def test_class_field_ternary_keeps_the_call_in_the_enclosing_function(self):
        code = '''function run(remaining) {
  if (remaining === 0) return 7;
  return new class {
    value = remaining > 0
      ? run(remaining - 1)
      : 1
  }().value;
}
'''
        functions = get_js_function_list(code)
        self.assertEqual([('run', 1, 8, 3, ['remaining'])], [
            (f.name, f.start_line, f.end_line, f.cyclomatic_complexity, f.parameters)
            for f in functions
        ])

    def test_modifier_after_a_regex_property_or_non_null_assertion(self):
        for filename, field in [('feed.js', 'pattern = /news/'),
                                ('feed.ts', 'pattern = /news/'),
                                ('feed.js', 'factory = this.options?.new'),
                                ('feed.ts', 'root = document.body!')]:
            for modifier in ('static', 'async'):
                with self.subTest(filename=filename, field=field, modifier=modifier):
                    code = f"""class Feed {{
  {field}
  {modifier} load(item) {{
    if (item) return item;
  }}
  clear() {{}}
}}
"""
                    functions = analyze_file.analyze_source_code(filename, code).function_list

                    self.assertEqual([('load', 3, 5, 2), ('clear', 6, 6, 1)], [
                        (f.name, f.start_line, f.end_line, f.cyclomatic_complexity)
                        for f in functions])

    def test_prefix_negation_keeps_the_call_in_the_field_value(self):
        code = """class Feed {
  empty = !
    async(item => item || 1);
  clear() {}
}
"""
        functions = get_js_function_list(code)

        self.assertEqual([('(anonymous)', 3, 2), ('clear', 4, 1)], [
            (f.name, f.start_line, f.cyclomatic_complexity) for f in functions])


def _class_member_metrics(filename, source):
    """Name, start line, parameters, CCN, and token count from the language reader."""
    return [
        (function.name, function.start_line, function.parameters,
         function.cyclomatic_complexity, function.token_count)
        for function in analyze_file.analyze_source_code(filename, source).function_list
    ]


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

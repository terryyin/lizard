import unittest

import pytest

from lizard import FileAnalyzer, get_extensions

from .testTypeScript import get_ts_function_list


class Test_ts_param_type_filtering(unittest.TestCase):
    """Type keywords should be filtered from parameter counts."""

    def test_simple_typed_params(self):
        """fn(x: string, y: number) should have 2 params"""
        code = 'function fn(x: string, y: number, z: boolean) {}'
        functions = get_ts_function_list(code)
        self.assertEqual(3, functions[0].parameter_count)

    def test_generic_type_in_params(self):
        """fn(x: Map<string, number>, y: boolean) — generic comma not counted"""
        code = 'function fn(x: Map<string, number>, y: boolean) {}'
        functions = get_ts_function_list(code)
        self.assertEqual(2, functions[0].parameter_count)

    def test_nested_generic_in_params(self):
        """fn(x: Promise<Array<string>>, y: number) — nested generics"""
        code = 'function fn(x: Promise<Array<string>>, y: number) {}'
        functions = get_ts_function_list(code)
        self.assertEqual(2, functions[0].parameter_count)

    def test_multiple_generic_params(self):
        """fn(a: Map<K, V>, b: Set<T>, c: number) — multiple generics"""
        code = 'function fn(a: Map<K, V>, b: Set<T>, c: number) {}'
        functions = get_ts_function_list(code)
        self.assertEqual(3, functions[0].parameter_count)

    def test_parameters_named_as_a_type_keyword(self):
        code = (
            "function round(number: number, precision: number) { return 1; }\n"
            "function widest(string: string): number { return 1; }\n"
            "function json(object: any, _: unknown): T { return 1; }\n"
        )
        functions = get_ts_function_list(code)
        self.assertEqual([('round', 2), ('widest', 1), ('json', 2)],
                         [(f.name, f.parameter_count) for f in functions])

    def test_this_parameter_is_not_a_parameter(self):
        code = (
            "function a(this: Window, x: number) { return x; }\n"
            "const b = async function* (this: Reader) { yield 1; }\n"
            "function c(this: Map<string, number>, x: number) { return x; }\n"
        )
        functions = get_ts_function_list(code)
        self.assertEqual([('a', 1), ('b', 0), ('c', 1)],
                         [(f.name, f.parameter_count) for f in functions])

    def test_parameter_count_with_union_return_type_and_following_function(self):
        """Issue #476: union return type must not swallow the body opening brace."""
        code = '''
        export function function1 (
          parameter1: Param1,
          parameter2: Param2,
          parameter3: Param3,
          parameter4: Param4
        ): something | undefined {
          const newVariable = parameter1.newExample?.trim();
          if (!newVariable) {
            return undefined;
          }

          return something;
        }

        function function2(param1: Param1, param2: Param2): boolean {
          return anotherFunction(param1.thing, param2.anotherThing);
        }
        '''
        functions = get_ts_function_list(code)
        self.assertEqual('function1', functions[0].name)
        self.assertEqual(4, functions[0].parameter_count)



class Test_ts_function_end_after_literals(unittest.TestCase):
    # https://github.com/terryyin/lizard/issues/497

    def spans(self, code):
        return [(f.name, f.start_line, f.end_line)
                for f in get_ts_function_list(code)]

    def test_regex_literal_as_call_argument(self):
        code = (
            "function a(s: string) {\n"
            "  const m = s.match(/x/);\n"
            "  return m;\n"
            "}\n"
            "function b() { return 1; }\n"
            "function c() { return 2; }\n"
        )
        self.assertEqual([('a', 1, 4), ('b', 5, 5), ('c', 6, 6)],
                         self.spans(code))

    def test_backtick_in_string_inside_template_expression(self):
        code = (
            "function a(k: string, e: boolean) {\n"
            "  return `${k}${e ? \" and `x` is empty\" : \"\"}`;\n"
            "}\n"
            "function b() { return 1; }\n"
            "function c() { return 2; }\n"
        )
        self.assertEqual([('a', 1, 3), ('b', 4, 4), ('c', 5, 5)],
                         self.spans(code))


class Test_ts_ternary_between_comparisons(unittest.TestCase):
    """`a < b ? c > d : e` is a comparison and a ternary, not a type argument list."""

    def test_ternary_counts(self):
        code = 'function f(a: number, b: number, c: number, d: number) { return a < b ? c > d : false; }'
        self.assertEqual(2, get_ts_function_list(code)[0].cyclomatic_complexity)

    def test_nullable_type_argument_is_no_branch(self):
        code = 'function f(m: Map<string, number?>) { return m.size; }'
        self.assertEqual(1, get_ts_function_list(code)[0].cyclomatic_complexity)


@pytest.mark.parametrize('suffix', ['ts', 'tsx'])
@pytest.mark.parametrize('modifier', ['?', '+?', '-?'])
def test_mapped_type_optional_modifier_does_not_add_a_decision(suffix, modifier):
    source = """function copyOptions<T>(options: {
  [Key in keyof T]%s /* modifier */ : T[Key]
}) {
  return { ...options }
}
function display(options: { compact?: boolean }) {
  return options["compact"] ? "short" : "full"
}
""" % modifier
    analyzer = FileAnalyzer(get_extensions(['nd', 'ns', 'cognitive']))
    functions = analyzer.analyze_source_code('options.' + suffix, source).function_list
    assert [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity,
             f.max_nesting_depth, f.max_nested_structures, f.cognitive_complexity) for f in functions] == [
                 ('copyOptions', 1, 5, 1, 0, 0, 0), ('display', 6, 8, 2, 1, 0, 1)]


@pytest.mark.parametrize('suffix', ['ts', 'tsx'])
@pytest.mark.parametrize('modifier', ['?', '+?', '-?'])
def test_mapped_type_assertion_preserves_cyclomatic_complexity(suffix, modifier):
    source = """function flags(value: unknown) {
  return value as { [Key in "enabled"]%s: boolean };
}
function after(ok: boolean) { return ok ? 1 : 0; }
""" % modifier
    analyzer = FileAnalyzer(get_extensions([]))

    functions = analyzer.analyze_source_code('flags.' + suffix, source).function_list

    assert [(function.name, function.cyclomatic_complexity) for function in functions] == [
        ('flags', 1), ('after', 2)]


@pytest.mark.parametrize('suffix', ['ts', 'tsx'])
@pytest.mark.parametrize('modifier', ['?', '+?', '-?'])
def test_mapped_conditional_return_type_keeps_runtime_decision(suffix, modifier):
    source = """function flags(ok: boolean):
  true extends boolean ? { [Key in "enabled"]%s: boolean } : never {
  return ok ? { enabled: true } : { enabled: false };
}
""" % modifier
    analyzer = FileAnalyzer(get_extensions([]))

    function, = analyzer.analyze_source_code('flags.' + suffix, source).function_list

    assert function.cyclomatic_complexity == 2


@pytest.mark.parametrize('suffix', ['ts', 'tsx'])
@pytest.mark.parametrize('assertion', ['as', 'satisfies'])
def test_array_assignment_after_type_assertion_keeps_runtime_decision(suffix, assertion):
    source = f"""function pick(values: number[], ok: boolean) {{
  const target = [0, 0]
  const source = values {assertion} number[]
  [target[ok ? 0 : 1]] = source
  return target
}}
"""
    analyzer = FileAnalyzer(get_extensions([]))

    function, = analyzer.analyze_source_code('pick.' + suffix, source).function_list

    assert function.cyclomatic_complexity == 2

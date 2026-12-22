"""Type arguments of a call in a property value add nothing to the metrics."""
import pytest

from lizard import FileAnalyzer, get_extensions


@pytest.mark.parametrize('suffix', ['ts', 'tsx', 'vue'])
@pytest.mark.parametrize('key_type, key', [
    ('number', '0'),
    ('ReadonlyArray<number>', '[0]'),
])
def test_generic_call_in_property_keeps_argument_decisions(suffix, key_type, key):
    source = f"""function label(title: string, fallback: string) {{
  return {{ text: title || lookup<{key_type}, string>({key}, fallback || "Untitled") }};
}}
function after(flag: boolean) {{ return flag ? 1 : 0; }}"""
    analyzer, filename, code = createTestContext(source, suffix)

    result = analyzer.analyze_source_code(filename, code)

    assert [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity,
             f.cognitive_complexity, f.max_nesting_depth, f.max_nested_structures)
            for f in result.function_list] == [
        ('label', 1, 3, 3, 2, 0, 0), ('after', 4, 4, 2, 1, 1, 0)]


@pytest.mark.parametrize('suffix', ['ts', 'tsx'])
def test_multiline_call_types_keep_the_property_ternary_open(suffix):
    source = """declare function load<K, V>(key: K): V;
function report(ready: boolean, cached: boolean) {
  return { value: ready ? load<string,
    number>("key") : cached ? 1 : 2, next: cached ? 3 : 4 };
}
function after(flag: boolean) { return flag ? 1 : 0; }"""
    analyzer, filename, code = createTestContext(source, suffix)

    result = analyzer.analyze_source_code(filename, code)

    assert [(f.name, f.start_line, f.end_line, f.cognitive_complexity)
            for f in result.function_list] == [('report', 2, 5, 4), ('after', 6, 6, 1)]


@pytest.mark.parametrize('order', [('cognitive', 'nd'), ('nd', 'cognitive')])
def test_type_commas_keep_the_outer_fallback_sequence(order):
    source = """function label(title: string, fallback: string) {
  return { text: title || lookup<number, string>(0, fallback || "New")
                       || lookup<number, /* default */ string>(1, title || "Untitled") };
}"""
    analyzer, filename, code = createTestContext(source, 'ts', order)

    result = analyzer.analyze_source_code(filename, code)

    assert [(f.name, f.cognitive_complexity, f.cyclomatic_complexity)
            for f in result.function_list] == [('label', 3, 5)]


def test_comparison_before_a_sibling_property_keeps_both_values():
    source = """function limits(value: number, min: number, max: number) {
  return { low: value < min, high: value > (max || 100) };
}"""
    analyzer, filename, code = createTestContext(source, 'ts')

    result = analyzer.analyze_source_code(filename, code)

    assert [(f.name, f.cognitive_complexity, f.cyclomatic_complexity)
            for f in result.function_list] == [('limits', 1, 2)]


@pytest.mark.parametrize('suffix', ['ts', 'tsx'])
def test_comparison_before_a_spread_keeps_the_spread_expression(suffix):
    source = """function limits(value: number, min: number, max: number) {
  return { low: value < min, ...Math.abs(value || min) > (max || 100) ? { high: true } : {} };
}"""
    analyzer, filename, code = createTestContext(source, suffix)

    result = analyzer.analyze_source_code(filename, code)

    assert [(f.name, f.cognitive_complexity, f.cyclomatic_complexity)
            for f in result.function_list] == [('limits', 3, 4)]


def createTestContext(source, suffix, order=('nd', 'ns', 'cognitive')):
    if suffix == 'vue':
        source = '<script lang="ts">' + source + '</script>'
    return FileAnalyzer(get_extensions(order)), 'labels.' + suffix, source


@pytest.mark.parametrize('suffix', ('ts', 'tsx'))
@pytest.mark.parametrize('member', ('case', 'switch'))
def test_modified_ccn_ignores_call_type_members(suffix, member):
    source = f"""declare function lookup<K,V>(x: K, y: V): V;
function foo(x: any, y: string) {{
  return {{ text: lookup<{{ {member}: boolean }}, string>(x, y) }};
}}
function next(n: number) {{ switch (n) {{ case 1: return 1; case 2: return 2; }} }}
"""
    analyzer = FileAnalyzer(get_extensions(['modified']))
    result = analyzer.analyze_source_code('sample.' + suffix, source)

    assert [(f.name, f.cyclomatic_complexity) for f in result.function_list] == [
        ('foo', 1), ('next', 2)]

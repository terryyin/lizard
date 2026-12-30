"""Type arguments of a call in a property value add nothing to the metrics."""
import pytest

from lizard import FileAnalyzer, get_extensions


@pytest.mark.parametrize('suffix', ['ts', 'tsx', 'vue'])
@pytest.mark.parametrize('key_type, key', [
    ('number', '0'),
    ('number extends string ? never : number', '0'),
    ('`id${number extends string ? never : number}`', '"id1"'),
    ('{ focus: () => void; if: boolean; for: number }', 'options'),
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


@pytest.mark.parametrize('suffix', ['ts', 'tsx'])
@pytest.mark.parametrize('result_type', [
    '{ label: string }',
    '{\n    label: string\n    value: string\n  }',
])
def test_function_type_keeps_the_outer_conditional_open(suffix, result_type):
    source = f"""function label(active: boolean, fallback: boolean, load: any) {{
  return {{ text: active ? lookup<() => {result_type}, string>(load, fallback ? "Yes" : "No") : "" }}
}}
function after(flag: boolean) {{ return flag ? 1 : 0 }}"""
    analyzer, filename, code = createTestContext(source, suffix)

    result = analyzer.analyze_source_code(filename, code)

    assert [(f.name, f.cyclomatic_complexity, f.cognitive_complexity, f.max_nesting_depth)
            for f in result.function_list] == [('label', 3, 3, 2), ('after', 2, 1, 1)]


@pytest.mark.parametrize('suffix', ['ts', 'tsx'])
def test_type_literal_keeps_the_outer_fallback_sequence(suffix):
    source = """function label(title: string, options: any) {
  return { text: title || lookup<{ id: number }, string>(options) || "Untitled" };
}"""
    analyzer, filename, code = createTestContext(source, suffix)

    result = analyzer.analyze_source_code(filename, code)

    assert [(f.name, f.cyclomatic_complexity, f.cognitive_complexity)
            for f in result.function_list] == [('label', 3, 1)]


@pytest.mark.parametrize('suffix', ['ts', 'tsx'])
@pytest.mark.parametrize('key_type', [
    '{ if: boolean }',
    'number extends string ? never : number',
    '() => number extends string ? never : number',
])
def test_constructor_types_in_a_property_add_no_decision(suffix, key_type):
    source = f"""function label(cache: any, entries: any) {{
  return {{ cache: cache || new Map<{key_type}, string>(entries || []) }};
}}"""
    analyzer, filename, code = createTestContext(source, suffix)

    result = analyzer.analyze_source_code(filename, code)

    assert [(f.name, f.cyclomatic_complexity, f.cognitive_complexity, f.max_nested_structures)
            for f in result.function_list] == [('label', 3, 2, 0)]


@pytest.mark.parametrize('suffix', ['ts', 'tsx'])
def test_type_literal_does_not_end_the_statement_around_the_call(suffix):
    source = """function load(ready: boolean, options: any) {
  if (ready) use({ value: lookup<{ id: number }, string>(options, () => {
    if (options) run();
  }) });
  else stop();
}"""
    analyzer, filename, code = createTestContext(source, suffix)

    result = analyzer.analyze_source_code(filename, code)

    assert [(f.name, f.cyclomatic_complexity, f.max_nesting_depth, f.max_nested_structures)
            for f in result.function_list] == [('(anonymous)', 2, 1, 2), ('load', 2, 1, 1)]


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


@pytest.mark.parametrize('suffix', ['ts', 'tsx', 'vue'])
@pytest.mark.parametrize('key_type', ['string', 'number extends string ? never : number', '{ focus: () => void }'])
def test_member_named_default_takes_call_types(suffix, key_type):
    source = f"""function make(ready: boolean) {{
  return {{ text: api.default<{key_type}, string>("id", () => ready ? "1" : "0") }};
}}
function after(flag: boolean) {{ return flag ? 1 : 0; }}"""
    analyzer, filename, code = createTestContext(source, suffix)

    result = analyzer.analyze_source_code(filename, code)

    assert [(f.name, f.start_line, f.cyclomatic_complexity, f.cognitive_complexity)
            for f in result.function_list] == [
        ('(anonymous)', 2, 2, 1), ('make', 1, 1, 0), ('after', 4, 2, 1)]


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


@pytest.mark.parametrize('suffix', ('ts', 'tsx', 'vue'))
@pytest.mark.parametrize('call', [
    'useRef<() => void>(null)',
    'useState<(() => void) | null>(null)',
    'createContext<undefined | (() => QueryClient)>(undefined)',
    'definePropType<\n  (value: number, type: "year" | "month") => string | number\n>(Function)',
    'defineProps<{ format(value: Date): string; range: (value: Date) => boolean }>()',
    'wrap<Map<string, Array<(size: number) => void>>>(sizes)',
    'load<new (size: number) => Panel>(Panel)',
    'sort<readonly (() => void)[]>(sizes)',
    'filter<(value: Panel) => value is (Panel & Closed)>(isClosed)',
    'load<() => import("./panel").Panel>(Panel)',
    'read?.<(key: string) => void>(key)',
    'sizes.function<(key: string) => void>(key)',
    'vi.fn<(key: string) => void>()',
    'mergeProps<(size: number) => Panel, () => void, Panel>(sizes)',
    'mergeProps<Array<(size: number) => Panel>, Panel>(sizes)',
    'mergeProps<Panel, (size: number) => Panel>(sizes)',
    'load<(sizes: Set<number>) => (() => void)>(sizes)',
    'styled.div<{ onClose: () => void }>`color: red`',
    'run<<T>(value: T) => T>(sizes)',
    'run<<T extends Array<number>>(value: T) => T>(sizes)',
    'run<{ new <T>(value: T): T; close: () => void }>(sizes)',
    'run<( // (value) => void\n  value: string, /* next */\n) => void>(sizes)',
    'load<{ readonly [Name in keyof Sizes as Exclude<Name, "auto">]?: () => Sizes[Name] }>(sizes)',
    'load<{\n  1: () => void\n  "open": () => void\n  [name: string]: () => void\n  resize(size: number): void\n}>(sizes)',
    'load<[open: () => void, close?: () => void, ...rest: (() => void)[]]>(sizes)',
    'load<({ size, limit: [first] }: Sizes, ...rest: unknown[]) => symbol>(sizes)',
    'load<(this: Panel, size: 1 | 2n | "auto") => typeof this.size>(sizes)',
    'load<() => typeof of<number>, Panel>(sizes)',
])
def test_function_type_in_call_type_arguments_is_not_a_function(suffix, call):
    source = f"""const setting = {call}
const open = (flag: boolean) => {{ return flag ? {call} : null }}
function after(flag: boolean) {{ return flag ? 1 : 0; }}"""
    analyzer, filename, code = createTestContext(source, suffix)

    result = analyzer.analyze_source_code(filename, code)

    lines = call.count('\n')
    assert [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity, f.cognitive_complexity)
            for f in result.function_list] == [
        ('open', 2 + lines, 2 + 2 * lines, 2, 1), ('after', 3 + 2 * lines, 3 + 2 * lines, 2, 1)]


@pytest.mark.parametrize('suffix', ('ts', 'tsx'))
def test_function_type_keeps_the_callback_of_its_call(suffix):
    source = """createRenderEffect<() => void>((unmount) => {
  if (unmount) unmount();
});
class Panel {
  private close = signal<(event: Event) => void>((event) => event.stop());
  open(ready: boolean) { return ready ? 1 : 0; }
}"""
    analyzer, filename, code = createTestContext(source, suffix)

    result = analyzer.analyze_source_code(filename, code)

    assert [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity, f.parameters)
            for f in result.function_list] == [
        ('(anonymous)', 1, 3, 2, ['unmount']), ('(anonymous)', 5, 5, 1, ['event']),
        ('open', 6, 6, 2, ['ready'])]


@pytest.mark.parametrize('suffix', ('ts', 'tsx'))
def test_function_type_in_a_call_of_static_keeps_the_next_function(suffix):
    analyzer, filename, code = createTestContext("""const sizes = { width: static<new () => Panel>(1) }
function after(flag: boolean) { return flag ? 1 : 0; }""", suffix)

    result = analyzer.analyze_source_code(filename, code)

    assert result.function_list[-1].name == 'after'


@pytest.mark.parametrize('suffix', ('ts', 'tsx'))
@pytest.mark.parametrize('call', (
    'flow.async<() => void, number>(0)', 'async<() => void, number>(0)'))
def test_function_type_in_a_call_of_async_leaves_the_decision_after_it(suffix, call):
    analyzer, filename, code = createTestContext(
        f'function measure() {{ return {{ size: {call} || 1 }}; }}', suffix)

    result = analyzer.analyze_source_code(filename, code)

    assert [(f.cyclomatic_complexity, f.cognitive_complexity)
            for f in result.function_list if f.name == 'measure'] == [(2, 1)]


@pytest.mark.parametrize('suffix', ('ts', 'tsx'))
def test_template_type_in_a_tagged_template_is_not_a_recursion(suffix):
    source = """function label(label: <T>(text: TemplateStringsArray) => number) {
  return label<() => `${string}`>`size`
}"""
    analyzer, filename, code = createTestContext(source, suffix)

    result = analyzer.analyze_source_code(filename, code)

    assert [f.cognitive_complexity for f in result.function_list if f.name == 'label'] == [0]


@pytest.mark.parametrize('suffix', ('ts', 'tsx'))
@pytest.mark.parametrize('comparison', [
    'check(size < sizes.filter((item) => item.ok).length, limit > (size))',
    'check(size < (sizes.filter((item) => item.ok).length), limit > (size))',
    'check(size < sizes.findIndex(item => item.ok), limit > (size))',
    'check(size < sizes.findIndex?.((item) => item.ok), limit > (size))',
    'check(size < count<Item>((item) => item.ok), limit > (size))',
    'check(size < Array.of(() => 1).length, limit > (size))',
    'check(size < limit, () => { if (size) return limit; }, size > (limit))',
    'check(size < limit, () => { sizes.sort(); }, size > (limit))',
    'check(size < limit, () => ({ ...sizes, size }), size > (limit))',
    'check(this.size < this.limit, () => size, this.size > (limit))',
    'size < sizes.findIndex?.((item) => item.ok) > (limit)',
    'size < count<Item>((item) => item.ok) > (limit)',
    'size < Array.of(() => 1).length > (limit)',
    'size < sizes[item => item.ok] > (limit)',
    'size < (import("./sizes").then(() => limit)) > (limit)',
    'check(size < [() => limit ? 1 : 0].length, limit > (size))',
    'check(size < [() => limit].length, limit > (size))',
    'check(size < [() => { return limit; }], limit > (size))',
    'check(size < [(item = limit) => item].length, limit > (size))',
    'check(size < limit < 1, (item) => item ? 1 : 2, limit >> (size))',
    'check(size < await [() => limit], limit > (size))',
    'check(size < [() => { -limit; }], limit > (size))',
    'check(size < [() => { limit -\n size; }], limit > (size))',
    'check(size < [() => { sort([limit as const]); }], limit > (size))',
    'check(size < limit, () => { sort([true]); }, limit > (size))',
    'check(size < limit, () => { sort([this]); }, limit > (size))',
    'check(size < limit, () => { sort<void>(); }, limit > (size))',
    'check(size < limit, () => infer[size], limit > (size))',
    'check(size < limit, () => void is[size], limit > (size))',
    'check(size < limit, () => `${size || limit}`, limit > (size))',
    'check(size < limit, () => `${size && limit}`, limit > (size))',
    'check(size < limit, () => `${void size}`, limit > (size))',
    'check(size < limit, () => `${size as string}`, limit > (size))',
    'check(size < [() => `${this.size}`], limit > (size))',
    'size < [() => limit ? 1 : 0].length > (limit)',
    'size < (() => limit)() > (limit)',
])
def test_callback_between_two_comparisons_is_a_function(suffix, comparison):
    source = f"""async function measure(size: number, limit: number) {{ return {comparison}; }}
function after(flag: boolean) {{ return flag ? 1 : 0; }}"""
    analyzer, filename, code = createTestContext(source, suffix)

    result = analyzer.analyze_source_code(filename, code)

    assert [(f.name, f.start_line) for f in result.function_list] == [
        ('(anonymous)', 1), ('measure', 1), ('after', 2 + comparison.count('\n'))]


@pytest.mark.parametrize('suffix', ('ts', 'tsx'))
@pytest.mark.parametrize('line_break', [
    '\n', '\r', '\u2028', '\u2029', '/*\n*/', '/*\r*/', '/*\u2028*/', '/*\u2029*/'])
def test_index_on_a_new_line_after_a_callback_is_not_an_array_type(suffix, line_break):
    source = f"check(size < limit, () => sizes{line_break}[size] > (limit));"
    analyzer, filename, code = createTestContext(source, suffix)

    result = analyzer.analyze_source_code(filename, code)

    assert [f.name for f in result.function_list] == ['(anonymous)']


@pytest.mark.parametrize('suffix', ('ts', 'tsx'))
@pytest.mark.parametrize('statement', [
    'return [type as number < size, () => size, size > (0)];',
    'return [type as Size[] < size, () => size, size > (0)];',
    'return [type as (Size) < size, () => size, size > (0)];',
    'for (const item of [size as number < size, () => size, size > (0)]) {}',
    *(f'return [type as Size{line_break}< size, () => size, size > (0)];' for line_break in (
        '\n', '\r', ' \u2028 ', '\u2029', '/*\n*/', '/*\r*/', '/*\u2028*/', '/*\u2029*/',
        ' // size\n', ' // size\u2028')),
    *(f'return [type as typeof sizes.function{line_break}< size, () => size, size > (0)];'
      for line_break in ('\n', '\r', '\u2028', '\u2029', '/*\u2028*/')),
])
def test_callback_after_a_compared_assertion_is_a_function(suffix, statement):
    source = f"""function measure(type: unknown, size: number) {{ {statement} }}
function after(flag: boolean) {{ return flag ? 1 : 0; }}"""
    analyzer, filename, code = createTestContext(source, suffix)

    result = analyzer.analyze_source_code(filename, code)

    assert [f.name for f in result.function_list] == ['(anonymous)', 'measure', 'after']


@pytest.mark.parametrize('suffix', ('ts', 'tsx'))
@pytest.mark.parametrize('literal', [
    '{ open: () => { return limit; } }.size', '{ ...sizes, open: () => limit }',
    '{ size: sizes.at(0), open: () => limit }.size', '{ open() { return limit; } }',
    '{ [limit in size as any]: 1, open: () => limit }',
])
def test_function_in_a_compared_object_literal_is_a_function(suffix, literal):
    source = f"""function measure(size: any, limit: number) {{ return check(size < {literal}, limit > (size)); }}
function after(flag: boolean) {{ return flag ? 1 : 0; }}"""
    analyzer, filename, code = createTestContext(source, suffix)

    result = analyzer.analyze_source_code(filename, code)

    assert [(f.name, f.start_line) for f in result.function_list] == [
        ('open', 1), ('measure', 1), ('after', 2)]


@pytest.mark.parametrize('suffix', ('ts', 'tsx'))
@pytest.mark.parametrize('sizes', ('unique', 'asserts'))
def test_function_under_a_computed_key_that_looks_mapped_is_a_function(suffix, sizes):
    source = f"""function measure(size: any, {sizes}: object) {{
  return [size < 0, {{ [size in {sizes} as any]: () => 1 }}, size > (0)]; }}
function after(flag: boolean) {{ return flag ? 1 : 0; }}"""
    analyzer, filename, code = createTestContext(source, suffix)

    result = analyzer.analyze_source_code(filename, code)

    assert [(f.name, f.start_line) for f in result.function_list] == [
        (f'sizein{sizes}asany', 2), ('measure', 1), ('after', 3)]


@pytest.mark.parametrize('suffix', ('ts', 'tsx'))
@pytest.mark.parametrize('call', [
    'create<() => typeof of<number>, string>()', 'create<string, () => typeof of<number>>()',
    'create<() => void, string>()', 'create<string, () => void>()',
])
def test_function_type_in_a_property_value_is_not_a_function(suffix, call):
    source = f"""const setting = {{ handler: {call} }}
function after(flag: boolean) {{ return flag ? 1 : 0; }}"""
    analyzer, filename, code = createTestContext(source, suffix)

    result = analyzer.analyze_source_code(filename, code)

    assert [(f.name, f.start_line) for f in result.function_list] == [('after', 2)]


@pytest.mark.parametrize('suffix', ('ts', 'tsx'))
@pytest.mark.parametrize('statement', [
    'sizes.sort((item) => item.ok)', '$emit((item) => item.ok)',
    'notify?.((item) => item.ok)', 'count<Item>((item) => item.ok)',
    'is((item) => item.ok)', 'readonly((item) => item.ok)', 'yield ((item) => item.ok)',
    'yield (() => limit)', '[() => limit].length', 'asserts(() => limit)',
])
def test_callback_in_a_statement_between_two_comparisons_is_a_function(suffix, statement):
    source = f"""async function* measure(size: number, limit: number) {{
  inside = size < limit
  {statement}
  return size > (limit)
}}
function after(flag: boolean) {{ return flag ? 1 : 0; }}"""
    analyzer, filename, code = createTestContext(source, suffix)

    result = analyzer.analyze_source_code(filename, code)

    assert [(f.name, f.start_line) for f in result.function_list] == [
        ('(anonymous)', 3), ('measure', 1), ('after', 6)]


@pytest.mark.parametrize('suffix', ('ts', 'tsx'))
@pytest.mark.parametrize('end', ('', ';'))
@pytest.mark.parametrize('callback', [
    'const round = (item: number) => item ? high : 0', 'sizes.map<number>((item) => item ? high : 0)',
    'const round = (item: number) => item < 0 ? 0 : high >>> (item)'])
def test_callback_between_two_shifts_keeps_its_decision(suffix, callback, end):
    source = f"""function hash(size: number, sizes: number[]) {{
  const high = size << 1{end}
  {callback}{end}
  return size >> (high)
}}
function after(flag: boolean) {{ return flag ? 1 : 0; }}"""
    analyzer, filename, code = createTestContext(source, suffix)

    result = analyzer.analyze_source_code(filename, code)

    assert [(f.start_line, f.cyclomatic_complexity, f.cognitive_complexity, f.max_nesting_depth)
            for f in result.function_list] == [(3, 2, 1, 1), (1, 1, 0, 0), (6, 2, 1, 1)]


@pytest.mark.parametrize('suffix', ('ts', 'tsx'))
@pytest.mark.parametrize('end', ('', ';'))
def test_comparison_callback_after_a_shift_is_a_function(suffix, end):
    source = f"""function measure(size: number, limit: number) {{
  const high = size << limit{end}
  const above = () => limit > (0){end}
  return limit > (size){end}
}}
function after(flag: boolean) {{ return flag ? 1 : 0; }}"""
    analyzer, filename, code = createTestContext(source, suffix)

    result = analyzer.analyze_source_code(filename, code)

    assert [(f.name, f.start_line) for f in result.function_list] == [
        ('above', 3), ('measure', 1), ('after', 6)]


COMPARISON = '[Math.PI < 0, () => 1, Math.PI > (0)].length'


@pytest.mark.parametrize('before, after', [
    ('', ''),
    ('', '<script>let limit = 1;</script>'),
    ('<script lang="js"></script><script module lang="ts"></script>', ''),
    ('<script lang="typescript"></script>', ''),
])
def test_callback_in_svelte_javascript_markup_is_a_function(before, after):
    analyzer, filename, code = createTestContext(
        f'{before}\n{{{COMPARISON}}}\n{after}', 'svelte')

    result = analyzer.analyze_source_code(filename, code)

    assert [f.name for f in result.function_list] == ['(anonymous)', '(component)']


@pytest.mark.parametrize('tag', (
    '<script>', '<script LANG="ts">', '<script lang="TS">', '<script lang="typescript">',
    '<script setup\u00a0lang="ts">', '<script LANG="ts" lang="js">', '<script title=\' lang="ts" \' LANG="ts">'))
def test_callback_in_a_vue_javascript_block_is_a_function(tag):
    analyzer, _, _ = createTestContext('', 'vue')

    result = analyzer.analyze_source_code(
        'labels.vue', f'{tag}\nconst count = {COMPARISON}\n</script>')

    assert [f.name for f in result.function_list] == ['(anonymous)']


@pytest.mark.parametrize('tag', (
    '<script lang="ts" setup>', '<script setup lang="tsx">',
    '<script\n  lang="ts"\n  setup\n  generic="Item extends Array<number>"\n>'))
def test_function_type_in_a_vue_typescript_block_is_not_a_function(tag):
    analyzer, _, _ = createTestContext('', 'vue')

    result = analyzer.analyze_source_code('labels.vue', f"""{tag}
const props = defineProps<{{ close: () => void }}>()
const open = (flag: boolean) => flag
</script>""")

    assert [f.name for f in result.function_list] == ['open']

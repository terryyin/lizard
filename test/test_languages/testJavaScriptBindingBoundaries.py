"""Binding brackets keep callbacks, expression arrows and their successors apart."""
import csv
import io
import subprocess
import sys

import pytest

from lizard import FileAnalyzer, analyze_file, get_extensions


SUFFIXES = ('js', 'ts', 'jsx', 'tsx', 'mjs', 'cjs', 'vue')
ANONYMOUS = ('(anonymous)', 1, 1, 1, [])
AUTHORED = [
    ('map', "it('t', () => {\n  const m = new Map([\n"
     "    ['a', () => f(), { id: 1 }],\n  ]);\n  g(r);\n});\n",
     [('(anonymous)', 1, 3, 3, []), ('(anonymous)', 1, 1, 6, [])]),
    ('call', 'h(() => f(), { id: 1 });\ng(r);\n', [ANONYMOUS]),
    ('nested-array', 'h([[() => f(), { id: 1 }]]);\ng(r);\n', [ANONYMOUS]),
    ('array-object', 'const a = [() => f(), { id: 1 }];\ng(r);\n',
     [ANONYMOUS]),
    ('array-name', 'const a = [() => f(), x];\ng(r);\n', [ANONYMOUS]),
    ('block-control', 'const a = [() => { f(); }, { id: 1 }];\ng(r);\n',
     [ANONYMOUS]),
    ('default', 'h((a = 1) => f(), { id: 1 });\ng(r);\n',
     [('(anonymous)', 2, 1, 1, ['a'])]),
    ('object-arrow', 'h(() => f(), { id: () => g() });\ng(r);\n',
     [ANONYMOUS, ('id', 1, 1, 1, [])]),
    ('subscript', "it('t', () => {\n  e(r[0]);\n  g(x);\n});\n",
     [('(anonymous)', 1, 1, 4, [])]),
    ('subscript-chain', "it('t', () => {\n  e(r[0]).t([{}]);\n});\n",
     [('(anonymous)', 1, 1, 3, [])]),
    ('object-array', 'function f() {\n  return { w: [m[n - 1]] };\n}\n'
     'function g() {}\n', [('f', 1, 1, 3, []), ('g', 1, 4, 4, [])]),
]


def functions(source, suffix, extension=None):
    if suffix == 'vue':
        source = '<script lang="ts">' + source + '</script>'
    analyzer = (FileAnalyzer(get_extensions([extension]))
                if extension else analyze_file)
    return analyzer.analyze_source_code('bindings.' + suffix, source).function_list


def summaries(result):
    # These cases have named formals, with no empty destructuring slots.
    assert all(f.parameter_count == len(f.parameters) for f in result)
    return [(f.name, f.cyclomatic_complexity, f.start_line, f.end_line,
             f.parameters) for f in result]


@pytest.mark.parametrize('suffix', SUFFIXES)
@pytest.mark.parametrize('name,source,expected', AUTHORED,
                         ids=[case[0] for case in AUTHORED])
def test_authored_binding_boundaries(suffix, name, source, expected):
    assert summaries(functions(source, suffix)) == expected


@pytest.mark.parametrize('suffix', SUFFIXES)
@pytest.mark.parametrize('call', ['e(r[0]);', 'e(r[0]).t([{}]);',
                                  'e?.(r?.[0]).t([{}]);'])
def test_callback_keeps_decisions_and_following_formals(suffix, call):
    source = ("it('t', () => {\n " + call + '\n if(x) g(x);\n});\n'
              'function after(y) { return y ? 1 : 0; }\n')
    assert summaries(functions(source, suffix)) == [
        ('(anonymous)', 2, 1, 4, []), ('after', 2, 5, 5, ['y'])]


@pytest.mark.parametrize('suffix', ('js', 'ts'))
def test_first_keyword_method_in_grouped_object_keeps_its_role(suffix):
    source = """function makeFakePromise() {
  const handle = ({
    catch(error) { return error; },
    then() { return this; },
  });
  return handle;
}
"""
    result = functions(source, suffix, 'NS')

    assert [(f.name, f.parameters, f.cyclomatic_complexity,
             f.max_nested_structures) for f in result] == [
        ('catch', ['error'], 1, 0), ('then', [], 1, 0),
        ('makeFakePromise', [], 1, 0),
    ]


@pytest.mark.parametrize('suffix', SUFFIXES)
def test_object_array_keeps_decisions_and_following_formals(suffix):
    source = ('function f(x) {\n return {w: [m[x ? 1 : 0]]};\n}\n'
              'function after(y) { return y ? 1 : 0; }\n')
    assert summaries(functions(source, suffix)) == [
        ('f', 2, 1, 3, ['x']), ('after', 2, 4, 4, ['y'])]


@pytest.mark.parametrize('suffix', ('js', 'ts'))
@pytest.mark.parametrize('separator', (' ', '\n    '), ids=('single-line', 'multiline'))
def test_object_property_comparison_preserves_function_boundaries(suffix, separator):
    source = ('function a(xs) {\n'
              '  return { ok:' + separator + 'xs.length < 3 };\n'
              '}\n'
              'function b(x) {\n'
              '  if (x) return 1;\n'
              '  return 2;\n'
              '}\n')
    extra_line = separator.count('\n')
    assert summaries(functions(source, suffix)) == [
        ('a', 1, 1, 3 + extra_line, ['xs']),
        ('b', 2, 4 + extra_line, 7 + extra_line, ['x'])]


@pytest.mark.parametrize('separator', (' ', '\n    '), ids=('single-line', 'multiline'))
def test_typescript_generic_arrow_property_keeps_parameters(separator):
    source = 'const obj = { f:' + separator + '<T>(x: T) => x };\n'
    line = 1 + separator.count('\n')
    assert summaries(functions(source, 'ts')) == [('f', 1, line, line, ['x'])]


@pytest.mark.parametrize('suffix', ('ts', 'tsx', 'vue'))
def test_quoted_arrow_property_keeps_parameters(suffix):
    source = '''const listeners = {
  'onUpdate:modelValue': (value: boolean) => {
    console.log(value)
  },
  "onUpdate:enabled": <T,>(enabled: T) => enabled,
  'show:dialog': (Math.random() > 0.5),
};
'''
    assert summaries(functions(source, suffix)) == [
        ('(anonymous)', 1, 2, 4, ['value']),
        ('(anonymous)', 1, 5, 5, ['enabled']),
    ]


@pytest.mark.parametrize('suffix', ('ts', 'tsx'))
@pytest.mark.parametrize('return_type', ('string', '(string | null)'))
def test_quoted_arrow_return_type_keeps_body_and_formals(suffix, return_type):
    source = '''const hooks = {
  'format:label': (text: string, fallback: string): RETURN => {
    if (!text) return fallback;
    return text.trim();
  },
};
'''.replace('RETURN', return_type)
    assert summaries(functions(source, suffix)) == [
        ('(anonymous)', 2, 2, 5, ['text', 'fallback']),
    ]


@pytest.mark.parametrize('suffix', ('ts', 'tsx'))
def test_quoted_arrows_keep_grouped_types_and_function_return_types(suffix):
    source = '''type Entry = { id: string; count: number };
const callbacks = {
  'entry:list': (entry: Entry): (string[]) => {
    if (entry.id) return [entry.id];
    return [];
  },
  'entry:value': (entry: Entry): (Entry['id']) => entry.id,
  'entry:key': (entry: Entry): (keyof Entry) => 'count',
  'entry:render': (entry: Entry): (id: string | null) => string => {
    return (id) => id || entry.id;
  },
  getId(entry: Entry) { return entry.id; },
};
'''
    assert summaries(functions(source, suffix)) == [
        ('(anonymous)', 2, 3, 6, ['entry']),
        ('(anonymous)', 1, 7, 7, ['entry']),
        ('(anonymous)', 1, 8, 8, ['entry']),
        ('(anonymous)', 2, 10, 10, ['id']),
        ('(anonymous)', 1, 9, 11, ['entry']),
        ('getId', 1, 12, 12, ['entry']),
    ]


@pytest.mark.parametrize('literal', ("'hit'", '200', '-1', 'true'))
def test_quoted_arrow_keeps_grouped_literal_return_type(literal):
    source = (
        "const responses = {\n"
        f"  'cache:hit': (cached: boolean): ({literal}) => {{\n"
        f"    if (cached) return {literal};\n"
        "    throw new Error('Cache miss');\n"
        "  },\n"
        "};\n"
    )

    assert summaries(functions(source, 'ts')) == [
        ('(anonymous)', 2, 2, 5, ['cached']),
    ]


@pytest.mark.parametrize('key,name', [("'callback:generic'", '(anonymous)'), ('plain', 'plain')])
def test_property_arrow_keeps_a_grouped_generic_callable_return(key, name):
    source = """export const handlers = {
  CALLBACK: (enabled: boolean): (<T>(value: T) => T) => {
    return <T>(value: T) => {
      if (!enabled) throw new Error('disabled');
      return value;
    };
  },
};
""".replace('CALLBACK', key)

    assert summaries(functions(source, 'ts')) == [
        ('(anonymous)', 2, 3, 6, ['value']),
        (name, 1, 2, 7, ['enabled']),
    ]


@pytest.mark.parametrize('suffix', ('js', 'ts'))
def test_quoted_arrow_default_ccn_belongs_to_the_arrow(suffix):
    source = '''function configure(ready) {
  return {
    'cache:set': (ttl = ready ? 10 : 20) => ttl,
    set: (ttl = ready ? 10 : 20) => ttl,
    'cache:reset': ({ttl = ready ? 10 : 20} = {}) => ttl,
    reset: ({ttl = ready ? 10 : 20} = {}) => ttl,
  };
}
function response(text) {
  return {'length': (text || '').length};
}
'''
    result = functions(source, suffix, 'ND')

    assert [(f.name, f.parameters, f.cyclomatic_complexity) for f in result] == [
        ('(anonymous)', ['ttl'], 3), ('set', ['ttl'], 3),
        ('(anonymous)', ['ttl'], 4), ('reset', ['ttl'], 4),
        ('configure', ['ready'], 1), ('response', ['text'], 2),
    ]
    assert result[-1].max_nesting_depth == 0


@pytest.mark.parametrize('suffix', ('js', 'ts'))
def test_property_arrow_defaults_keep_logical_cognitive_complexity(suffix):
    source = """function configure(primary, backup) {
  return {
    'cache:read': (value = primary || backup, limit) => value,
    read: (value = primary || backup, limit) => value,
  };
}
"""

    result = functions(source, suffix, 'cognitive')

    assert [(f.name, f.parameters, f.cognitive_complexity) for f in result] == [
        ('(anonymous)', ['value', 'limit'], 1),
        ('read', ['value', 'limit'], 1),
        ('configure', ['primary', 'backup'], 0),
    ]


@pytest.mark.parametrize('suffix', ('js', 'ts'))
@pytest.mark.parametrize('callee', ('(keep)', '((keep))'))
def test_call_through_grouped_property_value_keeps_callback(suffix, callee):
    source = """function keep(value) { return value; }
function makeConfig() {
  return {
    'cache:run': CALLEE(item => item ? 1 : 0),
    run: CALLEE(item => item ? 1 : 0),
  };
}
function after() {}
""".replace('CALLEE', callee)

    result = functions(source, suffix, 'cognitive')

    assert cognitive_summaries(result) == [
        ('keep', 1, 0, 1, 1, ['value']),
        ('(anonymous)', 2, 1, 4, 4, ['item']),
        ('(anonymous)', 2, 1, 5, 5, ['item']),
        ('makeConfig', 1, 0, 2, 7, []),
        ('after', 1, 0, 8, 8, []),
    ]


@pytest.mark.parametrize('suffix', ('js', 'ts'))
def test_grouped_async_property_arrow_owns_its_logical_default(suffix):
    source = """function makeConfig(primary, backup) {
  return {
    'cache:run': (async (value = primary || backup) => value ? 1 : 0),
    run: (async (value = primary || backup) => value ? 1 : 0),
  };
}
"""

    result = functions(source, suffix, 'cognitive')

    assert cognitive_summaries(result) == [
        ('(anonymous)', 4, 2, 3, 3, ['value']),
        ('run', 4, 2, 4, 4, ['value']),
        ('makeConfig', 1, 0, 1, 6, ['primary', 'backup']),
    ]


@pytest.mark.parametrize('suffix', ('js', 'ts'))
@pytest.mark.parametrize('value', ('async(item => item ? 1 : 0)',
                                   '(async(item => item ? 1 : 0))'))
def test_property_call_to_async_keeps_callback(suffix, value):
    source = """function async(value) { return value; }
function makeConfig() {
  return {
    'cache:run': VALUE,
    run: VALUE,
  };
}
function after() {}
""".replace('VALUE', value)

    result = functions(source, suffix, 'cognitive')

    assert cognitive_summaries(result) == [
        ('async', 1, 0, 1, 1, ['value']),
        ('(anonymous)', 2, 1, 4, 4, ['item']),
        ('(anonymous)', 2, 1, 5, 5, ['item']),
        ('makeConfig', 1, 0, 2, 7, []),
        ('after', 1, 0, 8, 8, []),
    ]


@pytest.mark.parametrize(('suffix', 'initializer', 'body'), (
    ('js', 'CALLBACK', 'inner()'),
    ('ts', 'CALLBACK', 'inner()'),
    ('js', 'async CALLBACK', 'inner()'),
    ('ts', 'async CALLBACK', 'inner()'),
    ('ts', 'async (value = primary || backup): Promise<number> => value ? 1 : 0', 'inner()'),
    ('js', '(async CALLBACK)', 'inner()'),
    ('ts', '(async CALLBACK)', 'inner()'),
    ('js', '{ read: async CALLBACK }', 'inner.read()'),
    ('ts', '{ read: async CALLBACK }', 'inner.read()'),
))
def test_callback_in_property_arrow_default_owns_its_logical_default(suffix, initializer, body):
    initializer = initializer.replace('CALLBACK', '(value = primary || backup) => value ? 1 : 0')
    source = f"""function makeConfig(primary, backup) {{
  return {{
    'cache:run': (inner = {initializer}) => {body},
    run: (inner = {initializer}) => {body}
  }};
}}
function after() {{}}
"""

    result = functions(source, suffix, 'cognitive')

    assert cognitive_summaries(result) == [
        ('(anonymous)', 4, 2, 3, 3, ['value']),
        ('(anonymous)', 2, 0, 3, 3, ['inner']),
        ('(anonymous)', 4, 2, 4, 4, ['value']),
        ('run', 2, 0, 4, 4, ['inner']),
        ('makeConfig', 1, 0, 1, 6, ['primary', 'backup']),
        ('after', 1, 0, 7, 7, []),
    ]


@pytest.mark.parametrize(('suffix', 'type_parameters'), (
    ('ts', '<T>'),
    ('ts', '<T,>'),
    ('tsx', '<T,>'),
))
def test_generic_async_arrow_in_property_default_keeps_formals(suffix, type_parameters):
    source = """const hooks = {
  'cache:run': (inner = async GENERIC(value: T): Promise<T> => value ? value : value) => inner(1),
  run: (inner = async GENERIC(value: T): Promise<T> => value ? value : value) => inner(1),
};
function after() {}
""".replace('GENERIC', type_parameters)

    result = functions(source, suffix, 'cognitive')

    assert cognitive_summaries(result) == [
        ('(anonymous)', 2, 1, 2, 2, ['value']),
        ('(anonymous)', 2, 0, 2, 2, ['inner']),
        ('(anonymous)', 2, 1, 3, 3, ['value']),
        ('run', 2, 0, 3, 3, ['inner']),
        ('after', 1, 0, 5, 5, []),
    ]


@pytest.mark.parametrize('suffix', ('ts', 'tsx'))
def test_generic_async_constraint_members_do_not_count_as_conditions(suffix):
    source = """function run(read = (async <T extends { if: number; case: number },>(value: T) => value.if)) {
  return read;
}
function after(flag: boolean) { return flag ? 1 : 0; }
"""

    result = functions(source, suffix, 'cognitive')

    assert cognitive_summaries(result) == [
        ('(anonymous)', 1, 0, 1, 1, ['value']),
        ('run', 2, 0, 1, 3, ['read']),
        ('after', 2, 1, 4, 4, ['flag']),
    ]


def test_property_arrow_conditional_return_type_has_no_runtime_decision():
    source = """type Result = number;
const hooks = {
  'cache:run': (enabled: number): (Result extends number ? number : string) => enabled,
  run: (enabled: number): (Result extends number ? number : string) => enabled,
};
"""

    result = functions(source, 'ts', 'cognitive')

    assert cognitive_summaries(result) == [
        ('(anonymous)', 1, 0, 3, 3, ['enabled']),
        ('run', 1, 0, 4, 4, ['enabled']),
    ]


def cognitive_summaries(result):
    return [(name, ccn, function.cognitive_complexity, start, end, parameters)
            for function, (name, ccn, start, end, parameters)
            in zip(result, summaries(result))]


@pytest.mark.parametrize('suffix', ('ts', 'tsx', 'vue'))
def test_quoted_property_group_keeps_arrow_in_an_assignment(suffix):
    source = '''let cached: (text: string) => string | null;
const hooks = {
  'format:label': (cached = (text: string): (string | null) => {
    if (!text) return null;
    return text.trim();
  }),
  ready() { return true; },
};
'''
    assert summaries(functions(source, suffix)) == [
        ('cached', 2, 3, 6, ['text']),
        ('ready', 1, 7, 7, []),
    ]


@pytest.mark.parametrize('suffix', SUFFIXES)
def test_template_substitutions_keep_members_and_enclosing_callback(suffix):
    source = ("it('t', () => {\n"
              ' h(() => f(), {value: `${`${r[0]}`}`, id: x => x || 0});\n'
              ' if(x) g(x);\n});\n'
              'function after(y) { return y ? 1 : 0; }\n')
    assert summaries(functions(source, suffix)) == [
        ('(anonymous)', 1, 2, 2, []), ('id', 2, 2, 2, ['x']),
        ('(anonymous)', 2, 1, 4, []), ('after', 2, 5, 5, ['y'])]


@pytest.mark.parametrize('suffix', ('ts', 'tsx', 'vue'))
def test_typed_generic_and_ternary_arrows_keep_signature_owners(suffix):
    source = ('h(<T,>(x: T, tail: T): T => x, {id: (y: number): number => y});\n'
              'const f = ok ? (x): number => x : (y): number => y;\n'
              'function after(z: number) { return z ? 1 : 0; }\n')
    assert summaries(functions(source, suffix)) == [
        ('(anonymous)', 1, 1, 1, ['x', 'tail']), ('id', 1, 1, 1, ['y']),
        ('(anonymous)', 1, 2, 2, ['x']), ('(anonymous)', 1, 2, 2, ['y']),
        ('after', 2, 3, 3, ['z'])]


@pytest.mark.parametrize('suffix', SUFFIXES)
def test_default_initializer_and_comma_keep_expression_arrow_owners(suffix):
    source = ('h((x = flag ? 1 : 2, y = make(1, 2)) => x || y, '
              '{id: z => z && 1});\n'
              'function after(tail) { return tail ? 1 : 0; }\n')
    assert summaries(functions(source, suffix)) == [
        ('(anonymous)', 5, 1, 1, ['x', 'y']), ('id', 2, 1, 1, ['z']),
        ('after', 2, 2, 2, ['tail'])]


@pytest.mark.parametrize('suffix', SUFFIXES)
@pytest.mark.parametrize('callee', ['h', 'api.h', 'new Factory', 'api?.h', 'api?.'])
@pytest.mark.parametrize('in_object', [False, True])
def test_argument_readers_finish_arrow_before_next_object(suffix, callee, in_object):
    call = callee + '(() => f(), {id: (x = 1) => x || 0})'
    source = (('const o = {value: ' + call + '}' if in_object else call) + ';\n'
              'function after(tail) { return tail ? 1 : 0; }\n')
    assert summaries(functions(source, suffix)) == [
        ANONYMOUS, ('id', 3, 1, 1, ['x']), ('after', 2, 2, 2, ['tail'])]


@pytest.mark.parametrize('suffix', ('ts', 'tsx', 'vue'))
def test_global_arrow_generic_call_keeps_continued_expression(suffix):
    source = ('const f = (x) => foo<A,\n B>(x)\n'
              'function after(y) { return y ? 1 : 0; }\n')
    assert summaries(functions(source, suffix)) == [
        ('f', 1, 1, 2, ['x']), ('after', 2, 3, 3, ['y'])]


@pytest.mark.parametrize('suffix', SUFFIXES)
@pytest.mark.parametrize('extension,ccn', [('NS', 3), ('nonstrict', 2)])
def test_metric_extensions_keep_callback_decisions(suffix, extension, ccn):
    source = ("it('t', () => {\n e(r[0]);\n if(x && y) g(x);\n});\n"
              'function after(y) { return y ? 1 : 0; }\n')
    result = functions(source, suffix, extension)
    assert summaries(result) == [
        ('(anonymous)', ccn, 1, 4, []), ('after', 2, 5, 5, ['y'])]
    if extension == 'NS':
        assert [f.max_nested_structures for f in result] == [1, 0]


def test_cli_reports_complete_callback_and_following_metrics(tmp_path):
    path = tmp_path / 'bindings.tsx'
    path.write_text("it('t', () => {\n e(r[0]);\n if(x) g(x);\n});\n"
                    'function after(y) { return y ? 1 : 0; }\n')
    result = subprocess.run([sys.executable, '-m', 'lizard', '--csv', str(path)],
                            capture_output=True, text=True)
    assert result.returncode == 0, result.stderr
    rows = list(csv.reader(io.StringIO(result.stdout)))
    assert [(row[7], int(row[1]), int(row[3]), int(row[9]), int(row[10]))
            for row in rows] == [('(anonymous)', 2, 0, 1, 4),
                                 ('after', 2, 1, 5, 5)]


@pytest.mark.parametrize('suffix', SUFFIXES)
def test_http_api_exposes_complete_callback_and_following_metrics(suffix):
    from index import app

    source = ("it('t', () => {\n e(r[0]);\n if(x) g(x);\n});\n"
              'function after(y) { return y ? 1 : 0; }\n')
    if suffix == 'vue':
        source = '<script lang="ts">' + source + '</script>'
    response = app.test_client().post('/analyze', json={
        'filename': 'bindings.' + suffix, 'code': source})
    assert response.status_code == 200
    assert [(f['name'], f['cyclomatic_complexity'], f['parameter_count'],
             f['start_line'], f['end_line'])
            for f in response.get_json()['function_list']] == [
                ('(anonymous)', 2, 0, 1, 4), ('after', 2, 1, 5, 5)]


@pytest.mark.parametrize('suffix', ('js', 'ts'))
def test_destructuring_default_array_keeps_contained_functions(suffix):
    source = """const {
  transforms = [function trim(value) { return value.trim(); }],
  filters = [value => value || ''],
  handlers = [{ reset(state) { state.clear(); } }],
} = options;
function prepare(input) { return transforms[0](input); }
"""

    result = functions(source, suffix)

    assert summaries(result) == [
        ('trim', 1, 2, 2, ['value']),
        ('(anonymous)', 2, 3, 3, ['value']),
        ('reset', 1, 4, 4, ['state']),
        ('prepare', 1, 6, 6, ['input']),
    ]

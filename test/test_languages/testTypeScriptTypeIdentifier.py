"""`type` starts a type alias only when a name and then '<' or '=' follow.
Used as a value, e.g. `f(type as string)`, it must not swallow the code
up to the next ';'."""

import unittest

from lizard import analyze_file


def summary(filename, code):
    return [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity)
            for f in analyze_file.analyze_source_code(
                filename, code).function_list]


class Test_TypeScript_type_identifier(unittest.TestCase):

    def test_type_prefix_in_a_runtime_identifier(self):
        for name in (r'type\u0046oo', 'type\u0301'):
            code = 'const ' + name + ' = (x: number) => { if (x) return 1; return 2 }\nfunction after() {}'
            for filename in ('a.ts', 'a.tsx'):
                with self.subTest(filename=filename, name=name):
                    functions = summary(filename, code)

                    self.assertEqual([(1, 1, 2), (2, 2, 1)], [row[1:] for row in functions])
                    self.assertEqual('after', functions[-1][0])

    def test_comment_separates_type_from_the_alias_name(self):
        code = 'type/**/Factory = { create: () => void }\nfunction after() {}'

        for filename in ('a.ts', 'a.tsx'):
            with self.subTest(filename=filename):
                self.assertEqual([('after', 2, 2, 1)], summary(filename, code))

    def test_template_after_alias_keeps_both_functions(self):
        code = """function label(value: boolean) {
  type Label = string
  `${value ? 'yes' : 'no'}`
  return value
}
function plain() {}
"""
        for filename in ('labels.ts', 'labels.tsx'):
            with self.subTest(filename=filename):
                self.assertEqual(
                    [('label', 1, 5, 2), ('plain', 6, 6, 1)],
                    summary(filename, code))

    def test_type_is_the_only_arrow_parameter(self):
        code = """const describe = type => {
  if (type === 'text') return 'text field'
  return 'other field'
}
function visibleTypes(types) {
  return types.filter(type => type !== 'hidden')
}
"""
        for filename in ("a.js", "a.ts", "a.jsx", "a.tsx"):
            with self.subTest(filename=filename):
                self.assertEqual(
                    [('describe', 1, 4, 2), ('(anonymous)', 6, 6, 1),
                     ('visibleTypes', 5, 7, 1)],
                    summary(filename, code))

    def test_type_at_the_end_of_an_arrow_body(self):
        code = """const typeKey = type => type
const itemKey = item => item.id
"""
        for filename in ("a.js", "a.ts", "a.jsx", "a.tsx"):
            with self.subTest(filename=filename):
                functions = analyze_file.analyze_source_code(
                    filename, code).function_list
                self.assertEqual(
                    [('typeKey', 1, 1, ['type']), ('itemKey', 2, 2, ['item'])],
                    [(f.name, f.start_line, f.end_line, f.parameters)
                     for f in functions])

    def test_arrow_parameter_named_type_can_be_a_callee_or_tag(self):
        for expression in ("type('label')", 'type`label`'):
            with self.subTest(expression=expression):
                code = (
                    "function render(types) {\n"
                    "  const labels = types.map(type => {\n"
                    f"    return {expression};\n"
                    "  });\n"
                    "  return labels.length ? labels : ['untitled'];\n"
                    "}\n"
                    "const getLabel = item => item.label;\n"
                )
                self.assertEqual(
                    [('(anonymous)', 2, 4, 1), ('render', 1, 6, 2),
                     ('getLabel', 7, 7, 1)],
                    summary('a.js', code))

    def test_callback_inside_schema_factory_call(self):
        code = """import { type } from 'arktype';
const person = type({
  name: type('string').pipe(value => value.trim()),
  age: 'number',
});
function parse(input: unknown) {
  return person(input);
}
"""
        functions = analyze_file.analyze_source_code('a.ts', code).function_list
        self.assertIn(('(anonymous)', 3, ['value']),
                      [(f.name, f.start_line, f.parameters) for f in functions])

    def test_typed_arrow_inside_type_call_keeps_its_parameter(self):
        code = """function type(arg: unknown) { return arg; }
const schema = type({
  parse: (value: string) => value || 'empty',
});
export function after() { return schema; }
"""
        functions = analyze_file.analyze_source_code('a.ts', code).function_list
        self.assertIn((3, ['value'], 2),
                      [(f.start_line, f.parameters, f.cyclomatic_complexity) for f in functions])
        self.assertEqual('after', functions[-1].name)

    def test_schema_factory_arrows_in_an_array_stay_separate(self):
        code = """function type<T>(value: T): T { return value; }

export const factories = [
  () =>
    (
      type([1])
        .map(value => value) as number[]
    ).slice(0),
  () => type('text').trim(),
  () => type({ key: 'number' }),
  () => type({ key: 'string' }),
];
"""
        functions = analyze_file.analyze_source_code('a.ts', code).function_list
        self.assertEqual([(9, 9, []), (10, 10, []), (11, 11, [])], [
            (f.start_line, f.end_line, f.parameters)
            for f in functions if f.start_line >= 9
        ])

    def test_type_cast_at_the_end_of_an_arrow_body(self):
        for ext in ('ts', 'tsx'):
            for alias in ('', 'type Tag = { run: (type: string) => string }\n'):
                with self.subTest(ext=ext, alias=bool(alias)):
                    code = (
                        'const first = (type: string) => type as string\n'
                        + alias
                        + 'const next = (item?: {id: string}) => item ? item.id : null\n'
                    )
                    line = 3 if alias else 2
                    self.assertEqual(
                        [('first', 1, 1, 1), ('next', line, line, 2)],
                        summary('a.' + ext, code))

    def test_qualified_cast_continues_after_the_dot(self):
        code = """const format = (value: unknown) => value as Intl.
  DateTimeFormat
"""
        for filename in ('a.ts', 'a.tsx'):
            with self.subTest(filename=filename):
                self.assertEqual([('format', 1, 2, 1)], summary(filename, code))

    def test_qualified_cast_leaves_the_next_class_method(self):
        code = """class Parser {
  format = (value: unknown) => value as Intl.
    DateTimeFormat
  is(value: unknown) {
    return value instanceof Intl.DateTimeFormat
  }
}
"""
        for filename in ('a.ts', 'a.tsx'):
            with self.subTest(filename=filename):
                self.assertEqual(
                    [('format', 2, 3, 1), ('is', 4, 6, 1)],
                    summary(filename, code))

    def test_type_used_as_value_with_cast(self):
        code = (
            "function a() {\n"
            "  if (k.includes(type as string)) {\n"
            "  }\n"
            "}\n"
            "function z(x) { if (x) {} }\n"
        )
        for filename in ("a.ts", "a.tsx"):
            with self.subTest(filename=filename):
                self.assertEqual([('a', 1, 4, 2), ('z', 5, 5, 2)],
                                 summary(filename, code))

    def test_type_alias_still_skipped(self):
        code = (
            "type Fn = (a: number) => void;\n"
            "export type G<T> = { f: () => T };\n"
            "function z(x) { if (x) {} }\n"
        )
        self.assertEqual([('z', 3, 3, 2)], summary("a.ts", code))

    def test_type_alias_with_a_non_ascii_or_prefixed_name(self):
        for name in ('$$Props', '_Props', 'Fa\u0301ctory', 'F\u200dactory',
                     'Fa\u203fctory', r'\u0046actory', r'F\u{61}ctory',
                     '\u309bFactory', 'Fa\u309bctory', r'as\u0046actory'):
            with self.subTest(name=name):
                code = f"""\
type {name} = BaseProps & {{ onClose: () => void }};
function close() {{ dialog.close(); }}
"""
                self.assertEqual([('close', 2, 2, 1)], summary('a.ts', code))

    def test_type_value_before_a_prefixed_assignment(self):
        code = """\
type
$onClose = () => { dialog.close(); };
"""
        self.assertEqual([('$onClose', 2, 2, 1)], summary('a.ts', code))

    def test_multiline_function_type_alias_keeps_following_arrow(self):
        for filename, params in (('types.ts', '<T>'), ('types.tsx', '<T,>')):
            with self.subTest(filename=filename):
                code = f"""type $Parse = {params}(
  value: T,
) => T
const parse: $Parse = (value) => value
"""
                self.assertEqual([('parse', 4, 4, 1)], summary(filename, code))

    def test_alias_intersection_keeps_following_function_expression(self):
        code = """type Matcher = { description: string } & (
  (label: string) => boolean
)
(function initialize() { return true })()
"""
        for filename in ('types.ts', 'types.tsx'):
            with self.subTest(filename=filename):
                self.assertEqual([('initialize', 4, 4, 1)], summary(filename, code))

    def test_alias_keeps_following_new_and_array_expressions(self):
        cases = [
            ('{ enabled: boolean }', 'new (class Queue { run() { return true } })()', ['run']),
            ('boolean', '[() => 1].map(run => run())', ['(anonymous)', '(anonymous)']),
        ]
        for alias_type, expression, expected_names in cases:
            for filename in ('types.ts', 'types.tsx'):
                with self.subTest(filename=filename, expression=expression):
                    code = 'type Flag = ' + alias_type + '\n' + expression
                    self.assertEqual([(name, 2, 2, 1) for name in expected_names], summary(filename, code))

    def test_type_value_with_an_escaped_type_keeps_its_arrow_boundary(self):
        for assertion in (r'as \u0046oo', r'satisfies F\u{6f}o', r'as /* type */ \u0046oo'):
            for filename in ('types.ts', 'types.tsx'):
                with self.subTest(assertion=assertion, filename=filename):
                    code = """type Foo = { ready: boolean };
function build(type: Foo) {
  const value = () => type %s;
  if (type.ready) return value;
  return value
}
""" % assertion
                    self.assertEqual([('value', 3, 3, 1), ('build', 2, 6, 2)], summary(filename, code))

    def test_contextual_type_name_keeps_following_iife(self):
        for name in ('as', 'is'):
            for filename in ('types.ts', 'types.tsx'):
                with self.subTest(name=name, filename=filename):
                    code = f"""type {name} = string;
type Result = {name}
(() => true)();
function close() {{ return 'closed'; }}
"""
                    self.assertEqual([('(anonymous)', 3, 3, 1), ('close', 4, 4, 1)], summary(filename, code))

    def test_identifier_after_alias_keeps_runtime_arrow_name(self):
        for name, reference, expected in [('fn', r'\u0066n', 'u0066n'), ('\u309bfn', '\u309bfn', 'fn')]:
            for filename in ('types.ts', 'types.tsx'):
                with self.subTest(name=reference, filename=filename):
                    code = f"""function run({name}: () => boolean) {{
  type Options = {{ id: string }}
  {reference} = () => true
  return {name}()
}}
"""
                    self.assertEqual([(expected, 3, 3, 1), ('run', 1, 5, 1)], summary(filename, code))

    def test_generic_tsx_alias_after_an_alias_without_a_semicolon(self):
        code = """type Label = string
type Format = <U>(v: U) => U
const widget = () => <span />
function after(x: boolean) { if (x) { return 1 } return 2 }
"""
        self.assertEqual([('widget', 3, 3, 1), ('after', 4, 4, 2)],
                         summary('panel.tsx', code))

    def test_single_generic_parameter_in_tsx_type_alias_keeps_later_jsx(self):
        code = """type Parse = <T>(value: T) => T
const parse: Parse = (value) => value
const widget = () => <span />
"""
        self.assertEqual([('parse', 2, 2, 1), ('widget', 3, 3, 1)], summary('panel.tsx', code))

    def test_escaped_value_named_with_type_prefix_keeps_jsx(self):
        code = r'''const type\u0046oo = <span onClick={() => true} />'''
        self.assertEqual([('(anonymous)', 1, 1, 1)], summary('panel.tsx', code))

    def test_generic_function_in_an_alias_return_type_keeps_later_jsx(self):
        code = """type BuildParser = () => <T>(value: T) => T
const parse = (value: number) => value
const widget = () => <span />
"""
        self.assertEqual([('parse', 2, 2, 1), ('widget', 3, 3, 1)], summary('panel.tsx', code))

    def test_contextual_function_after_type_alias_keeps_jsx(self):
        for name in ('as', 'is'):
            with self.subTest(name=name):
                code = f"""const {name} = (widget: object) => widget;
type Flag = boolean
{name}(<span onClick={{() => true}} />)
"""
                self.assertEqual([(name, 1, 1, 1), ('(anonymous)', 3, 3, 1)], summary('panel.tsx', code))

    def test_contextual_call_after_type_alias_keeps_its_callback(self):
        for name in ('as', 'is'):
            for filename in ('types.ts', 'types.tsx'):
                with self.subTest(name=name, filename=filename):
                    code = f"""function {name}(callback: () => boolean) {{ return callback() }}
type Result = string
{name}(() => true)
function close() {{}}
"""
                    self.assertEqual([(name, 1, 1, 1), ('(anonymous)', 3, 3, 1), ('close', 4, 4, 1)],
                                     summary(filename, code))

    def test_contextual_assignment_after_type_alias_keeps_its_name(self):
        for name in ('as', 'is'):
            for filename in ('types.ts', 'types.tsx'):
                with self.subTest(name=name, filename=filename):
                    code = f"""let {name} = () => false
type Result = string
{name} = () => true
function close() {{}}
"""
                    self.assertEqual([(name, 1, 1, 1), (name, 3, 3, 1), ('close', 4, 4, 1)], summary(filename, code))

    def test_wrapped_assertion_type_in_alias_ends_before_runtime_call(self):
        code = """function is(callback: () => boolean) { return callback() }
type Assert = (value: unknown) => asserts value
  is string
is(() => true)
"""
        self.assertEqual([('is', 1, 1, 1), ('(anonymous)', 4, 4, 1)], summary('types.ts', code))

    def test_type_alias_between_typed_arrows_preserves_both_functions(self):
        code = """type Box<T> = { value: T }
const fromGroup = <T extends string>(
  value: T,
  map: (value: T) => unknown
): Box<T> =>
  map(value) as Box<T>
type Chain<T> = ReadonlyArray<
  Box<T>
>
const middlewareChain = <T extends string>(value: T): Chain<T> => [{ value }]
"""
        for filename in ('types.ts', 'types.tsx'):
            with self.subTest(filename=filename):
                self.assertEqual([('fromGroup', 5, 6, 1), ('middlewareChain', 10, 10, 1)],
                                 summary(filename, code))

    def test_contextual_type_name_before_another_alias(self):
        code = """type is = (value: unknown) => boolean;
type Guard = is
type Props = { validate: () => void }
function close() {}
"""
        for filename in ('types.ts', 'types.tsx'):
            with self.subTest(filename=filename):
                self.assertEqual([('close', 4, 4, 1)], summary(filename, code))

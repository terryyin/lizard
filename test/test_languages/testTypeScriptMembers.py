import unittest

from lizard import analyze_file

from .testTypeScript import get_ts_function_list


class Test_TypeScript_members(unittest.TestCase):
    def test_generic_and_optional_methods_named_interface(self):
        functions = get_ts_function_list('''
            const adapter = {
                interface<T>(request: T) { return request; },
            };
            class Device {
                interface?(port: number) { return port; }
                connect(host: string) { return host; }
            }
        ''')
        self.assertEqual(
            [('interface', ['request']), ('interface', ['port']),
             ('connect', ['host'])],
            [(f.name, f.parameters) for f in functions])

    def test_object_method(self):
        functions = get_ts_function_list("""
        const x = {
            test(): number {
                return 1;
            }
        }
        """)
        self.assertEqual(["test"], [f.name for f in functions])
        self.assertEqual(1, functions[0].cyclomatic_complexity)

    def test_nested_object_method(self):
        functions = get_ts_function_list("""
        export default {
            methods: {
                test(): number {
                    return 1;
                }
            }
        }
        """)
        self.assertEqual(1, len(functions))
        self.assertEqual(1, functions[0].cyclomatic_complexity)
        self.assertEqual("test", functions[0].name)

    def test_nested_object_with_not_type_method(self):
        functions = get_ts_function_list("""
        export default {
            methods: {
                test() {
                    return 1;
                }
            }
        }
        """)
        self.assertEqual(["test"], [f.name for f in functions])
        self.assertEqual(1, functions[0].cyclomatic_complexity)

    def test_multiple_classes_with_methods(self):
        functions = get_ts_function_list("""
            class FirstClass {
                doSomething() {
                    return "first";
                }
            }

            class SecondClass {
                doAnotherThing() {
                    return "second";
                }
            }
        """)
        self.assertEqual(["doSomething", "doAnotherThing"], [f.name for f in functions])
        self.assertEqual(1, functions[0].cyclomatic_complexity)
        self.assertEqual(1, functions[1].cyclomatic_complexity)

    def test_multiple_objects_with_methods(self):
        functions = get_ts_function_list("""
            const firstObject = {
                doSomething() {
                    return "first";
                }
            }

            const secondObject = {
                doAnotherThing() {
                    return "second";
                }
            }
        """)
        self.assertEqual(["doSomething", "doAnotherThing"], [f.name for f in functions])
        self.assertEqual(1, functions[0].cyclomatic_complexity)
        self.assertEqual(1, functions[1].cyclomatic_complexity)

    def test_type_annotation_with_generic(self):
        code = '''
             class BaseType {
                required(): RequiredType<this> {
                    return result;
                }
            }
        '''
        functions = get_ts_function_list(code)
        self.assertEqual(
            ["required"],
            [f.name for f in functions]
        )
        for f in functions:
            self.assertEqual(1, f.cyclomatic_complexity)

    def test_structural_parameter_does_not_report_a_runtime_method(self):
        code = """const dispatch = (worker: { run(input: string): void }) => worker.run('job');"""
        functions = get_ts_function_list(code)
        self.assertEqual([('dispatch', ['worker'])],
                         [(f.name, f.parameters) for f in functions])

    def test_abstract_class_methods(self):
        code = '''
             export abstract class BaseType {
                required(): RequiredType<this> {
                    return result;
                }

                forbidden(): never {
                    return this as any as never;
                }

                options(options: Joi.ValidationOptions) {
                    return this;
                }

                strict(isStrict?: boolean) {
                    return this;
                }

                default(value: any) {
                    return this;
                }

                error(err: Error | Joi.ValidationErrorFunction) {
                    return this;
                }

                nullable(): UnionType<this, ConstType<null>> {
                    return this as any;
                }
            }
        '''
        functions = get_ts_function_list(code)
        self.assertEqual(
            ["required", "forbidden", "options", "strict", "default", "error", "nullable"],
            [f.name for f in functions]
        )
        for f in functions:
            self.assertEqual(1, f.cyclomatic_complexity)

    def test_escaped_return_type_accepts_generic_arguments(self):
        for suffix in ('ts', 'tsx'):
            with self.subTest(suffix=suffix):
                code = r"""type Value<T> = T;
function test(x: number): Valu\u{65}<number> {
  if (x) return x;
  return 0;
}
function after(q: number) { return q; }"""
                functions = analyze_file.analyze_source_code('example.' + suffix, code).function_list

                self.assertEqual([('test', 2, 5, 2), ('after', 6, 6, 1)], [
                    (f.name, f.start_line, f.end_line, f.cyclomatic_complexity)
                    for f in functions])

    def test_braced_escape_in_return_type_keeps_the_method_body(self):
        code = r"""type Score = number;
class Rating {
  score(value: number): Scor\u{65} {
    if (value < 0) return 0;
    return value;
  }
  next() { return 1; }
}
"""
        functions = get_ts_function_list(code)

        self.assertEqual([('score', 3, 6, 2), ('next', 7, 7, 1)], [
            (f.name, f.start_line, f.end_line, f.cyclomatic_complexity)
            for f in functions])

    def test_escaped_type_name_after_a_dot_continues_the_return_type(self):
        code = r"""namespace Types { export type Count = number }
function clamp(n: number): Types.
  \u{43}ount {
  if (n < 0) return 0;
  return n;
}
"""
        functions = get_ts_function_list(code)

        self.assertEqual([('clamp', 2, 6, 2)], [
            (f.name, f.start_line, f.end_line, f.cyclomatic_complexity)
            for f in functions])

    def test_member_type_name_continues_after_a_line_ending_dot(self):
        code = """class Chart {
  scale(n: number): Types.
    %s { if (n < 0) return 0; return n; }
  format: Types.
    %s = (value) => value || 1
  next() { return 1; }
}
"""
        for name in ('Count', r'\u0043ount', r'\u{43}ount'):
            for suffix in ('ts', 'tsx'):
                with self.subTest(name=name, suffix=suffix):
                    functions = analyze_file.analyze_source_code(
                        'chart.' + suffix, code % (name, name)).function_list

                    self.assertEqual(
                        [('scale', 2, 3, 2), ('format', 5, 5, 2), ('next', 6, 6, 1)],
                        [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity)
                         for f in functions])

    def test_escaped_method_after_property_without_semicolon(self):
        code = r"""class Counter {
  count: number
  \u{61}dd(n: number) { if (n > 0) this.count += n; }
  constructor() { this.count = 0; }
}
"""
        functions = get_ts_function_list(code)

        self.assertEqual([(3, 3, 2), (4, 4, 1)], [
            (f.start_line, f.end_line, f.cyclomatic_complexity)
            for f in functions])
        self.assertEqual('constructor', functions[1].name)

    def test_braced_escape_in_assertion_subject_keeps_the_method_body(self):
        code = """class Validator {
  check(value: unknown): asserts %s
    is string {
      if (typeof value !== "string") throw new TypeError();
    }
  next() { return 1; }
}
"""
        for name in ('value', r'\u0076alue', r'\u{76}alue', r'v\u{61}lue',
                     r'\u{76}\u{61}lue', r'valu\u{65}'):
            for suffix in ('ts', 'tsx'):
                with self.subTest(name=name, suffix=suffix):
                    functions = analyze_file.analyze_source_code(
                        'validator.' + suffix, code % name).function_list
                    self.assertEqual([('check', 2, 5, 2), ('next', 6, 6, 1)], [
                        (f.name, f.start_line, f.end_line, f.cyclomatic_complexity)
                        for f in functions])

    def test_grouped_method_assertion_does_not_report_the_type_signature(self):
        for extension in ('ts', 'tsx'):
            for operator in (
                    'as', 'satisfies', 'as const satisfies',
                    'satisfies { run(ready: boolean): boolean } satisfies'):
                with self.subTest(extension=extension, operator=operator):
                    code = f"""const handler = ({{
  run(ready: boolean): boolean {{
    return ready ? true : false;
  }},
}} {operator} {{
  run(ready: boolean): boolean;
}});

function next() {{
  return handler.run(true);
}}
"""
                    functions = analyze_file.analyze_source_code(
                        'handler.' + extension, code).function_list

                    self.assertEqual(
                        [('run', 2, 4, ['ready'], 2), ('next', 9, 11, [], 1)],
                        [(f.name, f.start_line, f.end_line, f.parameters,
                          f.cyclomatic_complexity) for f in functions])

    def test_grouped_assertions_keep_qualified_keywords_in_the_type(self):
        for extension in ('ts', 'tsx'):
            for member in ('as', 'in', 'readonly'):
                with self.subTest(extension=extension, member=member):
                    code = f"""declare const validators: {{
  {member}: {{ run(ready: boolean): boolean; }}
}};
const handler = ({{
  run(ready: boolean): boolean {{
    return ready ? true : false;
  }},
}} satisfies typeof validators.{member} satisfies {{
  run(ready: boolean): boolean;
}});
export function next(ready: boolean) {{
  return handler.run(ready);
}}
"""
                    functions = analyze_file.analyze_source_code(
                        'handler.' + extension, code).function_list

                    self.assertEqual(
                        [('run', 5, 7, ['ready'], 2), ('next', 11, 13, ['ready'], 1)],
                        [(f.name, f.start_line, f.end_line, f.parameters,
                          f.cyclomatic_complexity) for f in functions])


class Test_TypeScript_class_members(unittest.TestCase):
    def test_decorators_on_methods(self):
        code = '''
        class Api {
            @Get("/users")
            getUsers() { return []; }
            @Post("/users")
            createUser() { return {}; }
        }
        '''
        functions = get_ts_function_list(code)
        names = [f.name for f in functions]
        self.assertIn("getUsers", names)
        self.assertIn("createUser", names)

    def test_callbacks_in_member_decorators(self):
        self.check_functions('''
            class Menu {
                @Input({transform: (value) => (value == null ? null : toBoolean(value))})
                hasBackdrop;
                @Column({ default: () => now() }) @Validate(size => size || 1) size = 2
                @HostListener('click', ['$event'])
                close(event) { return event ? 1 : 2; }
                open() { return 1; }
            }
        ''', [('transform', 3, 2), ('default', 5, 1), ('(anonymous)', 5, 2),
              ('close', 7, 2), ('open', 8, 1)])

    def test_members_after_decorators_with_callbacks(self):
        self.check_functions('''
            class Photos {
                @Get(r => r.id) static async load(r) { return r ? 1 : 2; }
                @Cache() get first() { return 1; }
                @Cache get last() { return 1; }
                @Cache static clear() { return 1; }
                @Cache async async() { return 1; }
                @Cache catch(error) { return error || 1; }
                @Get(r => r.id) ['computed']() { return 1; }
                @Map(r => r.id) toId = (r) => r ? 1 : 2;
                end() { return 1; }
            }
        ''', [('(anonymous)', 3, 1), ('load', 3, 2), ('get first', 4, 1),
              ('get last', 5, 1), ('clear', 6, 1), ('async', 7, 1),
              ('catch', 8, 2), ('(anonymous)', 9, 1), ('computed', 9, 1),
              ('(anonymous)', 10, 1), ('toId', 10, 2), ('end', 11, 1)])

    def test_type_arguments_of_a_member_decorator(self):
        code = '''
            class Menu {
                @Input<boolean>({ transform: (value: string) => value || 1 })
                open(): void { }
            }
        '''
        self.check_functions(
            code, [('transform', 3, 2), ('open', 4, 1)], ('a.ts', 'a.tsx'))

    def test_members_of_an_object_type_in_a_member_decorator(self):
        self.check_functions('''
            function outer(k) {
                class Menu {
                    @Output<(a: { if(): void }) => void>() changed;
                    open() { return 1; }
                }
                return k ? Menu : 1;
            }
        ''', [('open', 5, 1), ('outer', 2, 2)], ('a.ts', 'a.tsx'))

    def test_forgiven_method_after_a_decorator_call(self):
        self.check_functions('''
            class Menu {
                // #lizard forgives
                @HostListener('click') close(event) { return event ? 1 : 2; }
                open() { return 1; }
            }
        ''', [('open', 5, 1)])

    def test_at_sign_in_jsx_text(self):
        self.check_functions('''
            const o = {
                address: (r) => <b>{r.user}@{r.host}</b>,
                next(r) { return r ? 1 : 2; }
            };
        ''', [('address', 3, 1), ('next', 4, 2)], ('a.tsx', 'a.jsx', 'a.js'))

    def test_element_after_an_at_sign_in_jsx_text(self):
        self.check_functions('''
            const o = {
                address: (r) => <b>{r.user}@<Host on={() => { if (r) { f(); } }}/></b>,
                next(r) { return r ? 1 : 2; }
            };
        ''', [('(anonymous)', 3, 2), ('address', 3, 1), ('next', 4, 2)], ('a.js',))

    def check_functions(self, code, expected,
                        filenames=('a.ts', 'a.tsx', 'a.js', 'a.jsx')):
        for filename in filenames:
            with self.subTest(filename=filename):
                functions = analyze_file.analyze_source_code(
                    filename, code).function_list
                self.assertEqual(expected, [
                    (f.name, f.start_line, f.cyclomatic_complexity)
                    for f in functions])

    def test_class_inheritance(self):
        code = '''
        class Base {
            constructor() { this.x = 1; }
            baseMethod() { return this.x; }
        }
        class Child extends Base {
            constructor() { super(); this.y = 2; }
            childMethod() { return this.y; }
        }
        '''
        functions = get_ts_function_list(code)
        names = [f.name for f in functions]
        self.assertIn("baseMethod", names)
        self.assertIn("childMethod", names)
        self.assertEqual(names.count("constructor"), 2)

    def test_access_modifiers(self):
        """private/protected/public methods should be detected"""
        code = '''
        class Svc {
            private helper() { return 1; }
            protected internal() { return 2; }
            public exposed() { return 3; }
        }
        '''
        functions = get_ts_function_list(code)
        names = [f.name for f in functions]
        self.assertIn("helper", names)
        self.assertIn("internal", names)
        self.assertIn("exposed", names)


class Test_ts_abstract_method_detection(unittest.TestCase):
    """Abstract methods should not be detected as functions."""

    def test_abstract_method_skipped(self):
        """abstract doWork(): void should not be detected"""
        code = '''
        abstract class Base {
            abstract doWork(): void;
            concrete() { return 1; }
        }
        '''
        functions = get_ts_function_list(code)
        self.assertEqual(["concrete"], [f.name for f in functions])

    def test_abstract_with_params_skipped(self):
        """abstract method with params should not be detected"""
        code = '''
        abstract class Service {
            abstract fetch(url: string, options: object): Promise<Response>;
            abstract parse(data: string): object;
            process() { return this.fetch("").then(r => this.parse(r)); }
        }
        '''
        functions = get_ts_function_list(code)
        names = [f.name for f in functions]
        self.assertIn("process", names)
        self.assertNotIn("fetch", names)
        self.assertNotIn("parse", names)

    def test_abstract_class_not_abstract_function(self):
        """abstract class declaration should not affect non-abstract methods"""
        code = '''
        abstract class Widget {
            render() { return null; }
            update() { this.render(); }
        }
        '''
        functions = get_ts_function_list(code)
        self.assertEqual(["render", "update"], [f.name for f in functions])

import unittest

from lizard import FileAnalyzer, analyze_file, get_extensions

from .testTypeScript import get_ts_function_list


class Test_TypeScript_functions(unittest.TestCase):
    def test_simple_function(self):
        functions = get_ts_function_list("""
            function warnUser(): void {
                console.log("This is my warning message");
            }
        """)
        self.assertEqual(["warnUser"], [f.name for f in functions])

    def test_simple_function_with_no_return_type(self):
        functions = get_ts_function_list("""
            function warnUser() {
                console.log("This is my warning message");
            }
        """)
        self.assertEqual(1, len(functions))
        self.assertEqual("warnUser", functions[0].name)

    def test_function_with_default(self):
        functions = get_ts_function_list("""
        function x(config: X): {color: string; area: number} {
            if (config.color) {
                newSquare.color = config.color;
            }
        }
        """)
        self.assertEqual(["x"], [f.name for f in functions])
        self.assertEqual(2, functions[0].cyclomatic_complexity)

    def test_multiple_functions(self):
        code = '''
            function helper1() {
                return 1;
            }
            export default {
                methods: {
                    method1() {
                        return helper1();
                    },
                    method2() {
                        if (true) {
                            return 2;
                        }
                        return 3;
                    }
                }
            }
        '''
        functions = get_ts_function_list(code)
        self.assertEqual(["helper1", "method1", "method2"], [f.name for f in functions])
        self.assertEqual(2, functions[2].cyclomatic_complexity)

    def test_anonymous_arrow_function_with_type_annotation(self):
        code = 'fun((x: number) => x * 2)'
        functions = get_ts_function_list(code)
        expected_methods = [ '(anonymous)' ]
        self.assertEqual(sorted(expected_methods), sorted([f.name for f in functions]))

    def test_arrow_function_with_type_annotation(self):
        code = '''
        fun((x: number) => x * 2);
        const jsfun = (x) => x * 2;
        const tsfun = (x: number) => x * 2;
'''
        functions = get_ts_function_list(code)
        expected_methods = [
            '(anonymous)',
            'jsfun',
            'tsfun',
        ]
        self.assertEqual(sorted(expected_methods), sorted([f.name for f in functions]))

    def test_plain_type_annotation(self):
        code = '''
          const MyComponent: React.FC = () => {
            return "hello";
          }
        '''
        functions = get_ts_function_list(code)
        self.assertEqual("MyComponent", functions[0].name)
        self.assertEqual(1, functions[0].cyclomatic_complexity)


class Test_TypeScript_abandoned_arrow_forgive(unittest.TestCase):
    """Tests that abandoned arrow function attempts are cleaned up (Fix 5)."""

    def test_call_then_real_arrow(self):
        """Function call followed by real arrow should detect only the real arrow"""
        code = '''
        const x = someFunc(a, b);
        const y = otherFunc(c);
        const realFn = (p: string) => p.toUpperCase();
        '''
        functions = get_ts_function_list(code)
        self.assertEqual(["realFn"], [f.name for f in functions])

    def test_multiple_calls_then_function(self):
        """Multiple calls should not corrupt the function stack"""
        code = '''
        queryClient.invalidateQueries(["key"]);
        const data = fetchData(url);
        function processResult(data: any) {
            return data.items;
        }
        '''
        functions = get_ts_function_list(code)
        self.assertEqual(["processResult"], [f.name for f in functions])



class Test_TypeScript_generic_arrow_functions(unittest.TestCase):
    """Tests that generic arrow functions are correctly detected."""

    def test_generic_arrow_extends(self):
        """const fn = <T extends Foo>(x: T) => x should detect fn"""
        code = "const fn = <T extends Foo>(x: T) => x;"
        functions = get_ts_function_list(code)
        self.assertEqual(["fn"], [f.name for f in functions])

    def test_generic_arrow_simple(self):
        """const identity = <T>(x: T): T => x should detect identity"""
        code = "const identity = <T>(x: T): T => x;"
        functions = get_ts_function_list(code)
        self.assertEqual(["identity"], [f.name for f in functions])

    def test_mapped_constraint_can_end_its_member_with_a_semicolon(self):
        code = """function dual<F>(callback: F): F { return callback }
const handlers = dual(
  <E extends { tag: string }, Cases extends {
    [K in E["tag"]]?: (error: E) => string;
  }>(error: E, cases: Cases) => {
    return cases[error.tag as E["tag"]]?.(error) ?? "missing"
  },
)
if (handlers({ tag: "ready" }, { ready: () => "ok" }) !== "ok") throw new Error("mapped control")
"""

        for suffix in ('ts', 'tsx'):
            with self.subTest(suffix=suffix):
                functions = analyze_file.analyze_source_code('example.' + suffix, code).function_list
                self.assertEqual([
                    ('dual', 1, 1, 1, 1), ('(anonymous)', 5, 7, 2, 2), ('ready', 9, 9, 0, 1),
                ], [
                    (f.name, f.start_line, f.end_line, f.parameter_count, f.cyclomatic_complexity)
                    for f in functions])

    def test_mapped_constraint_does_not_create_a_function(self):
        code = """declare function dual<F>(_arity: number, callback: F): F
const handlers = dual(
  2,
  <
    E extends { _tag: string },
    Cases extends
      & {
        [K in E["_tag"]]+?: (
          error: Extract<E, { _tag: K }>
        ) => string
      }
  >(error: E, cases: Cases) => {
    const lookup = () => Object.keys(cases).includes(error._tag)
    return lookup()
  },
)
function close() { return handlers }
"""
        for suffix in ('ts', 'tsx'):
            with self.subTest(suffix=suffix):
                functions = analyze_file.analyze_source_code('handlers.' + suffix, code).function_list
                self.assertEqual([('lookup', 13, 13, 0), ('(anonymous)', 12, 15, 2), ('close', 17, 17, 0)], [
                    (f.name, f.start_line, f.end_line, f.parameter_count) for f in functions])

    def test_function_and_method_constraints_only_describe_types(self):
        code = """declare function dual<F>(arity: number, callback: F): F
const handle = dual(2, async <E, C extends {
  [K in keyof E]: (error: E) => string
}>(error: E, cases: C) => { if (cases) return error });
const serialize = <T extends { format: () => string }>(item: T) => item.format();
const invoke = <T extends (value: number) => void>(callback: T) => callback(1);
const display = dual(1, <T extends { toString(): string }>(item: T) => item.toString());
function after() {}
"""
        for suffix in ('ts', 'tsx'):
            with self.subTest(suffix=suffix):
                functions = analyze_file.analyze_source_code('example.' + suffix, code).function_list

                self.assertEqual([
                    ('(anonymous)', 4, 4, ['error', 'cases'], 2),
                    ('serialize', 5, 5, ['item'], 1),
                    ('invoke', 6, 6, ['callback'], 1),
                    ('(anonymous)', 7, 7, ['item'], 1),
                    ('after', 8, 8, [], 1),
                ], [(f.name, f.start_line, f.end_line, f.parameters, f.cyclomatic_complexity)
                    for f in functions])

    def test_generic_arrow_constraints_do_not_create_method_rows(self):
        code = """const items = [<T extends { f(): void }>(x: T) => x];
function make() { return <T extends { f(): void }>(x: T) => x; }
const left = flag ? <T extends { f(): void }>(x: T) => x : null;
const right = flag ? null : <T extends { f(): void }>(x: T) => x;
use(<T = { m(): void }>(x: T) => x);
"""
        functions = get_ts_function_list(code)

        self.assertEqual([1, 2, 3, 4, 5],
                         [f.start_line for f in functions if f.parameters == ['x']])
        self.assertEqual(['make'], [f.name for f in functions if not f.parameters])

    def test_generic_arrows_in_defaults_and_conditionals_stay_anonymous(self):
        code = """declare const enabled: boolean;
const read = enabled ? <T,>(value: T) => value : undefined;
function run(log = <T extends { print(): void }>(item: T) => item.print()) {
  return log;
}
export default <T extends { label: () => string }>(item: T) => item.label();
"""
        functions = get_ts_function_list(code)

        self.assertEqual([('(anonymous)', 2, ['value']), ('(anonymous)', 3, ['item']),
                          ('run', 3, ['log']), ('(anonymous)', 6, ['item'])],
                         [(f.name, f.start_line, f.parameters) for f in functions])

    def test_template_constraint_keeps_callback_and_next_function(self):
        code = """declare function dual<F>(arity: number, callback: F): F
const parseValue = dual(2, <T extends `${number}`, F extends () => void>(text: T, done: F) => {
  if (text) done()
});
function after() {}
"""
        functions = get_ts_function_list(code)

        self.assertEqual([('(anonymous)', 2, 4, ['text', 'done']), ('after', 5, 5, [])],
                         [(f.name, f.start_line, f.end_line, f.parameters) for f in functions])

    def test_template_constraint_keeps_method_and_next_function(self):
        code = """class Route {
  match<T extends `a${string}b`>(path: T) { if (path) return path }
}
function after() {}
"""
        functions = get_ts_function_list(code)

        self.assertEqual([('match', 2, 2, ['path']), ('after', 4, 4, [])],
                         [(f.name, f.start_line, f.end_line, f.parameters) for f in functions])

    def test_template_constraint_and_comparison_keep_runtime_arrows(self):
        code = """const format = <T extends `${number}`>(value: T) => value;
function below(value: number, limit: number) {
  return value
    < (() => limit)();
}
function preserve(ready: boolean) {
  return ready ? (value: number) => value : (value: number) => -value;
}
"""
        expected = [
            ('format', 1, 1, 1), ('(anonymous)', 4, 4, 0), ('below', 2, 5, 2),
            ('(anonymous)', 7, 7, 1), ('(anonymous)', 7, 7, 1), ('preserve', 6, 8, 1)]
        self.assertEqual(expected, [(f.name, f.start_line, f.end_line, f.parameter_count)
                                    for f in get_ts_function_list(code)])

    def test_generic_function_declaration(self):
        """function first<T>(list: T[]) {} keeps its parameters after <T>"""
        code = '''
            export function first<T>(list: T[]) {
                return list[0];
            }
            function pair<T, U extends object>(a: T, b: U): T {
                return a;
            }
        '''
        functions = get_ts_function_list(code)
        self.assertEqual([("first", 2, 4, ["list"]), ("pair", 5, 7, ["a", "b"])],
                         [(f.name, f.start_line, f.end_line, f.parameters)
                          for f in functions])

    def test_return_annotation_before_a_generic_call_in_a_conditional(self):
        for signature, parameters in (('(value: string)', ['value']),
                                      ('<T extends Readonly<Array<string>>>()', [])):
            with self.subTest(signature=signature):
                code = """function create(ready: boolean) {
                    return ready
                      ? %s: number => map<string, number>("1", Number)
                      : () => 0;
                }
                function after() {}""" % signature

                functions = get_ts_function_list(code)

                self.assertEqual([
                    ('(anonymous)', 3, parameters), ('(anonymous)', 4, []),
                    ('create', 1, ['ready']), ('after', 6, [])],
                    [(f.name, f.start_line, f.parameters) for f in functions])

    def test_comparison_before_a_declarator_comma_ends_the_arrow(self):
        code = """function choose(ready: boolean, limit: number) {
            const predicate: Predicate = ready ? load<Predicate>() : x => x < limit,
                  next: number = 1;
            return predicate(next);
        }"""

        functions = get_ts_function_list(code)

        self.assertEqual([('(anonymous)', ['x']), ('choose', ['ready', 'limit'])],
                         [(f.name, f.parameters) for f in functions])

    def test_generic_call_is_not_a_generic_arrow(self):
        # `f<S>(...)` after a callee is a call, not `= <S>(...) =>`.
        # Misreading it as a generic arrow dropped the callback and later fn.
        code = (
            "const r = f<S>(i, (b) => { if (b) {} });\n"
            "function g() { return 1; }\n"
        )
        self.assertEqual(
            [('(anonymous)', 1, 1, 2), ('g', 2, 2, 1)],
            [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity)
             for f in get_ts_function_list(code)])



class Test_TypeScript_export_patterns(unittest.TestCase):
    """Tests export function/const/default patterns."""

    def test_export_function(self):
        functions = get_ts_function_list("export function foo() { return 1; }")
        self.assertEqual(["foo"], [f.name for f in functions])

    def test_export_const_arrow(self):
        functions = get_ts_function_list("export const bar = () => 2;")
        self.assertEqual(["bar"], [f.name for f in functions])

    def test_export_default_function(self):
        functions = get_ts_function_list("export default function baz() { return 3; }")
        self.assertEqual(["baz"], [f.name for f in functions])

    def test_multiple_exports(self):
        code = '''
        export function foo() { return 1; }
        export const bar = () => 2;
        export default function baz() { return 3; }
        '''
        functions = get_ts_function_list(code)
        self.assertEqual(["foo", "bar", "baz"], [f.name for f in functions])



class Test_TypeScript_async_patterns(unittest.TestCase):
    """Tests async function/arrow patterns."""

    def test_async_arrow_with_types(self):
        code = '''
        const fetchData = async (url: string): Promise<Response> => {
            const res = await fetch(url);
            if (!res.ok) throw new Error("fail");
            return res;
        };
        '''
        functions = get_ts_function_list(code)
        self.assertEqual(["fetchData"], [f.name for f in functions])
        self.assertGreater(functions[0].cyclomatic_complexity, 1)

    def test_async_function_declaration(self):
        code = '''
        async function loadUser(id: string): Promise<User> {
            const user = await db.findOne(id);
            if (!user) throw new Error("not found");
            return user;
        }
        '''
        functions = get_ts_function_list(code)
        self.assertEqual(["loadUser"], [f.name for f in functions])



class Test_TypeScript_function_scopes(unittest.TestCase):
    def test_namespace_functions(self):
        code = '''
        namespace Utils {
            export function helper() { return 1; }
            export const calc = (x: number) => x * 2;
        }
        '''
        functions = get_ts_function_list(code)
        names = [f.name for f in functions]
        self.assertIn("helper", names)

    def test_namespace_class_methods_named_like_keywords(self):
        code = '''
namespace Network {
  export class Retry {
    catch(error: Error) {
      if (error.name === "TimeoutError") return null;
      return error;
    }
  }
}

function retry() { return new Network.Retry(); }
'''
        functions = get_ts_function_list(code)
        self.assertEqual(
            [('catch', 2), ('retry', 1)],
            [(f.name, f.cyclomatic_complexity) for f in functions])

    def test_abstract_namespace_keyword_method_leaves_global_parameters_empty(self):
        code = '''
namespace Network {
  export abstract class Retry {
    abstract catch(error: Error): void;
  }
}
'''
        analyzer = FileAnalyzer(get_extensions(['outside']))

        for filename in ('retry.ts', 'retry.tsx'):
            with self.subTest(filename=filename):
                functions = analyzer.analyze_source_code(filename, code).function_list

                self.assertEqual([('*global*', 1, [])], [
                    (f.name, f.cyclomatic_complexity, f.parameters) for f in functions
                ])

    def test_abstract_namespace_keyword_method_retains_qualified_parameter_type(self):
        code = '''namespace Network {
  export namespace Protocol {
    export interface Failure { code: number }
  }
  export abstract class Retry {
    abstract catch(error: Protocol.Failure): void;
    close(): boolean { return true; }
  }
}
'''
        analyzer = FileAnalyzer(get_extensions(['outside']))

        functions = analyzer.analyze_source_code('retry.ts', code).function_list

        self.assertEqual([('close', 1), ('*global*', 10)],
                         [(f.name, f.nloc) for f in functions])

    def test_namespace_identifier_in_expression_keeps_the_object_method(self):
        code = '''
const namespace = "name";
namespace in {
  name: "listen",
  catch(error: Error) { return error; }
};
'''
        functions = get_ts_function_list(code)
        self.assertEqual([('catch', 1)], [(f.name, f.cyclomatic_complexity) for f in functions])

    def test_nested_namespaces_keep_class_methods(self):
        code = '''
namespace Network.Retry {
  export namespace Transports {
    export class Http {
      catch(error: Error) { return error; }
    }
  }
}
'''
        functions = get_ts_function_list(code)
        self.assertEqual([('catch', 1)], [(f.name, f.cyclomatic_complexity) for f in functions])

    def test_namespace_keyword_methods_require_an_implementation(self):
        code = '''
namespace Network {
  export declare class Deferred {
    catch(error: Error): void;
  }

  export class Retry {
    catch(error: Error): void;
    catch(error: Error, reset = false): void {
      if (reset) console.log(error.message);
    }
  }
}
'''
        functions = get_ts_function_list(code)
        self.assertEqual(
            [('catch', 9, 3)],
            [(f.name, f.start_line, f.cyclomatic_complexity) for f in functions])

    def test_semicolonless_namespace_keyword_method_overloads(self):
        code = '''namespace Network {
  export class Retry {
    catch(error: Error): Error
    catch(error: string): Error
    catch(error: string | Error): Error {
      if (typeof error === "string") return new Error(error);
      return error;
    }
  }
}
'''
        functions = get_ts_function_list(code)
        self.assertEqual([('catch', 5, 8, 1, 2)], [
            (f.name, f.start_line, f.end_line, f.parameter_count, f.cyclomatic_complexity)
            for f in functions])

    def test_iife(self):
        """Immediately invoked function expressions should be detected"""
        code = '''
        (function() { console.log("init"); })();
        (() => { console.log("init2"); })();
        '''
        functions = get_ts_function_list(code)
        self.assertEqual(2, len(functions))
        for f in functions:
            self.assertEqual("(anonymous)", f.name)

    def test_try_catch_async(self):
        code = '''
        async function safeFetch(url: string) {
            try {
                const res = await fetch(url);
                return await res.json();
            } catch (err) {
                console.error(err);
                return null;
            }
        }
        '''
        functions = get_ts_function_list(code)
        self.assertEqual(["safeFetch"], [f.name for f in functions])


class Test_ts_expression_bodied_arrows(unittest.TestCase):

    def spans(self, code):
        return [(f.name, f.start_line, f.end_line)
                for f in get_ts_function_list(code)]

    def test_arrow_starts_at_its_arrow_when_the_body_is_on_the_next_line(self):
        code = (
            "function h(xs) {\n"
            "  return xs.map((x) =>\n"
            "    x + 1);\n"
            "}\n"
        )
        self.assertEqual([('(anonymous)', 2, 3), ('h', 1, 4)], self.spans(code))

    def test_parenthesized_function_expression_is_not_a_parameter_list(self):
        code = (
            "const m = (function () {\n"
            "  function inner() { return 1; }\n"
            "  return inner;\n"
            "})();\n"
            "function after() {}\n"
        )
        # The IIFE keeps the binding name `m`, matching other grouped
        # function expressions; `after` must still be a separate function.
        self.assertEqual(['inner', 'm', 'after'],
                         [name for name, _, _ in self.spans(code)])

    def test_expression_body_keeps_internal_commas_and_ternaries(self):
        code = "const f = () => [1, x ? 2 : 3];\n"
        functions = get_ts_function_list(code)
        self.assertEqual([('f', 1, 1)],
                         [(f.name, f.start_line, f.end_line) for f in functions])
        self.assertEqual(2, functions[0].cyclomatic_complexity)

    def test_return_type_arrow_does_not_end_the_function_early(self):
        code = (
            "function f(): () => [number, number] {\n"
            "  return () => [1, 2];\n"
            "}\n"
        )
        self.assertEqual([('(anonymous)', 2, 2), ('f', 1, 3)], self.spans(code))

    def test_optional_index_keeps_nested_callback(self):
        code = (
            "class C {\n"
            "  value = callbacks?.[items.findIndex(item => item.ok)];\n"
            "  method() {}\n"
            "}\n"
        )
        self.assertEqual(['(anonymous)', 'method'],
                         [name for name, _, _ in self.spans(code)])

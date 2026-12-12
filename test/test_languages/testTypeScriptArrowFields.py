import unittest

from lizard import FileAnalyzer, get_extensions

from .testTypeScript import get_ts_function_list


class Test_TypeScript_arrow_field_members(unittest.TestCase):
    def test_class_arrow_field(self):
        """Class arrow field should use the field name, not (anonymous)"""
        code = '''
        class Btn {
            handleClick = () => { console.log("click"); };
            render() { return null; }
        }
        '''
        functions = get_ts_function_list(code)
        names = [f.name for f in functions]
        self.assertIn("handleClick", names)
        self.assertIn("render", names)


class Test_ts_async_unparenthesized_arrow(unittest.TestCase):
    """async field = async x => {} must not corrupt parser state."""

    def test_async_unparenthesized_arrow_in_class(self):
        """field = async x => {} should not break subsequent methods"""
        code = '''
        class Foo {
            before() { return 1; }
            handler = async x => { return x; };
            after() { return 2; }
        }
        '''
        functions = get_ts_function_list(code)
        names = [f.name for f in functions]
        self.assertIn("before", names)
        self.assertIn("after", names)

    def test_large_class_methods_after_async_arrow(self):
        """LWC pattern: methods after async unparenthesized arrow must all be detected"""
        code = '''
        class ItemConfiguration {
            extractRules() { return {}; }
            runExternalDelete = async recordIdsInserted => {
                if (typeof this.externalDelete === "function" && recordIdsInserted.length > 0) {
                    await this.externalDelete(recordIdsInserted);
                }
                return true;
            };
            runExternalReset(record) {
                if (typeof this.externalReset === "function") { this.externalReset(record); }
            }
            get tableClass() { return this.loading ? "slds-hide" : "slds-show"; }
            deleteRecord(isDeleted, itemIndex) {
                try { this.records.splice(itemIndex, 1); } catch (err) { console.error(err); }
            }
            bulkDeleteRecords(recordIds) {
                recordIds.forEach(id => { this.deleteRecord(true, id); });
            }
            copyRecord(index) { return JSON.parse(JSON.stringify(this.records[index])); }
        }
        '''
        functions = get_ts_function_list(code)
        names = [f.name for f in functions]
        self.assertIn("extractRules", names)
        self.assertIn("runExternalReset", names)
        self.assertIn("get tableClass", names)
        self.assertIn("deleteRecord", names)
        self.assertIn("bulkDeleteRecords", names)
        self.assertIn("copyRecord", names)
        self.assertNotIn("if", names)



class Test_ts_class_field_arrow_naming(unittest.TestCase):
    """Class field arrows (field = () => {}) should be named by the field."""

    def test_basic_class_field_arrow(self):
        """handleClick = () => {} should be named handleClick"""
        code = '''
        class Btn {
            handleClick = () => { console.log("click"); };
        }
        '''
        functions = get_ts_function_list(code)
        self.assertEqual(["handleClick"], [f.name for f in functions])

    def test_multiple_class_field_arrows(self):
        """Multiple field arrows should each get their field name"""
        code = '''
        class Form {
            handleSubmit = () => { this.submit(); };
            handleReset = () => { this.reset(); };
            validate = (value: string) => { return value.length > 0; };
        }
        '''
        functions = get_ts_function_list(code)
        self.assertEqual(
            ["handleSubmit", "handleReset", "validate"],
            [f.name for f in functions])

    def test_field_arrows_mixed_with_methods(self):
        """Field arrows and regular methods should all be correctly named"""
        code = '''
        class UserDashboard {
            handleLogin = () => { this.login(); };
            handleLogout = () => { this.logout(); };
            render() { return null; }
            componentDidMount() { this.fetchData(); }
        }
        '''
        functions = get_ts_function_list(code)
        self.assertEqual(
            ["handleLogin", "handleLogout", "render", "componentDidMount"],
            [f.name for f in functions])

    def test_typed_field_arrow(self):
        """Field arrow with type annotation should use field name"""
        code = '''
        class Api {
            fetchData = async (url: string): Promise<Response> => {
                return fetch(url);
            };
        }
        '''
        functions = get_ts_function_list(code)
        self.assertEqual(["fetchData"], [f.name for f in functions])

    def test_field_arrow_after_typed_property(self):
        """Field arrow after a typed property (not arrow) should be named"""
        code = '''
        class Counter {
            count: number;
            increment = () => { this.count++; };
            decrement = () => { this.count--; };
            getCount() { return this.count; }
        }
        '''
        functions = get_ts_function_list(code)
        self.assertEqual(
            ["increment", "decrement", "getCount"],
            [f.name for f in functions])

    def test_static_field_arrow(self):
        """Static field arrows should be detected (name may vary)"""
        code = '''
        class Logger {
            static instance = () => { return new Logger(); };
            log() { console.log("msg"); }
        }
        '''
        functions = get_ts_function_list(code)
        names = [f.name for f in functions]
        self.assertIn("log", names)
        self.assertEqual(2, len(functions))

    def test_inline_callbacks_remain_anonymous(self):
        """Inline callbacks (.map, .filter) should stay (anonymous)"""
        code = '''
        class Processor {
            process(items: string[]) {
                return items
                    .map(x => x.trim())
                    .filter(x => x.length > 0);
            }
        }
        '''
        functions = get_ts_function_list(code)
        names = [f.name for f in functions]
        self.assertIn("process", names)
        anon_count = sum(1 for n in names if n == "(anonymous)")
        self.assertGreaterEqual(anon_count, 2)


class Test_GenericAsyncAwait(unittest.TestCase):
    def test_generic_async_arrow_reports_awaited_keyword_methods(self):
        source = '''export const generic = async <T,>(value: T) => {
  await
  { catch() {}, done() {} };
  return value;
};
'''
        for filename in ('sample.ts', 'sample.tsx'):
            with self.subTest(filename=filename):
                analyzer = FileAnalyzer(get_extensions(['cognitive', 'nd', 'ns']))
                functions = analyzer.analyze_source_code(filename, source).function_list
                self.assertEqual(
                    [('catch', 3, [], 1, 0, 0, 0),
                     ('done', 3, [], 1, 0, 0, 0),
                     ('generic', 1, ['value'], 1, 0, 0, 0)],
                    [(f.name, f.start_line, f.parameters, f.cyclomatic_complexity,
                      f.cognitive_complexity, f.max_nesting_depth, f.max_nested_structures)
                     for f in functions])

    def test_generic_async_property_arrow_preserves_member_access(self):
        source = '''const routes = {
  load: async <T>(value: T) => {
    const state = { await: true };
    state.await
    { if (state.await) { consume(value); } }
    return await
    { catch() { return value; } };
  },
};
'''
        functions = FileAnalyzer(get_extensions(['nd', 'ns'])).analyze_source_code(
            'sample.ts', source).function_list
        self.assertEqual(
            [('catch', 7, [], 1), ('load', 2, ['value'], 2)],
            [(f.name, f.start_line, f.parameters, f.cyclomatic_complexity)
             for f in functions])

    def test_return_annotation_keeps_the_async_signature(self):
        source = '''const read = async (value: number): Promise<{ value: number }> => {
  await
  { catch() {} };
  return { value };
};
function after() {}
'''
        functions = get_ts_function_list(source)

        self.assertEqual(
            [('catch', 3, 3, 1), ('read', 1, 5, 1), ('after', 6, 6, 1)],
            [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity)
             for f in functions])

    def test_async_member_arrows_keep_their_name_and_return_type(self):
        source = '''class Store {
  load = async <T,>(value: T): Promise<T> => {
    await
    { catch() {} };
    return value;
  };
  next() {}
}
const hooks = {
  save: async <T>(item: T): Promise<T> => {
    await
    { catch() {} };
    return item;
  },
  done() {}
};
'''
        functions = get_ts_function_list(source)

        self.assertEqual(
            [('catch', 4, 4, [], 1), ('load', 2, 6, ['value'], 1),
             ('next', 7, 7, [], 1), ('catch', 12, 12, [], 1),
             ('save', 10, 14, ['item'], 1), ('done', 15, 15, [], 1)],
            [(f.name, f.start_line, f.end_line, f.parameters, f.cyclomatic_complexity)
             for f in functions])

    def test_bare_arrows_do_not_inherit_async_from_a_call_or_outer_arrow(self):
        source = '''declare const await: boolean;
declare function async<T>(value: T): T;
const result = async<number>(1);
const check = value => {
  await
  { if (value) return result; }
};
const make = async <T,>(value: T) => ready => {
  await
  { if (ready) return value; }
};
'''
        functions = get_ts_function_list(source)

        self.assertEqual(
            [('check', 4, 7, 2), ('make', 8, 11, 2)],
            [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity)
             for f in functions])

    def test_type_constraints_stay_inside_the_async_signature(self):
        source = '''const read = async <T extends Array<string>>(items: T) => {
  await
  { catch() {} };
  return items;
};
const hooks = {
  load: async <T extends `id:${string}`>(key: T) => {
    await
    { catch() {} };
    return key;
  },
  next() {}
};
'''
        functions = get_ts_function_list(source)

        self.assertEqual(
            [('catch', 3, 3, [], 1), ('read', 1, 5, ['items'], 1),
             ('catch', 9, 9, [], 1), ('load', 7, 11, ['key'], 1),
             ('next', 12, 12, [], 1)],
            [(f.name, f.start_line, f.end_line, f.parameters, f.cyclomatic_complexity)
             for f in functions])

import unittest

from .testJavaScript import get_js_function_list


class Test_JavaScript_members(unittest.TestCase):
    def test_object_method_shorthand(self):
        functions = get_js_function_list("var obj = {method() {}}")
        self.assertEqual('method', functions[0].name)

    def test_object_method_with_computed_name(self):
        functions = get_js_function_list("var obj = {['computed' + 'Name']() {}}")
        self.assertEqual('computedName', functions[0].name)

    def test_object_getter_method(self):
        functions = get_js_function_list("var obj = {get prop() {}}")
        self.assertEqual('get prop', functions[0].name)

    def test_object_setter_method(self):
        functions = get_js_function_list("var obj = {set prop(val) {}}")
        self.assertEqual('set prop', functions[0].name)

    def test_keyword_method_in_division_operand(self):
        functions = get_js_function_list("""
function ratio() {
    return 1 / { valueOf() { return 1; }, catch(error) { return error; } };
}
function next(ready) {
    "" + /a/
    { if (ready) { run(); } }
}
""")
        self.assertEqual(
            [('valueOf', 1, []), ('catch', 1, ['error']),
             ('ratio', 1, []), ('next', 2, ['ready'])],
            [(f.name, f.cyclomatic_complexity, f.parameters) for f in functions])

    def test_keyword_method_in_division_operand_on_next_line(self):
        functions = get_js_function_list("""
function newlineDivision() {
    return 4 /
        { valueOf() { return 2; }, catch() {} };
}
function portion(total, scale, enabled) {
    return total / scale /
        { valueOf() { return enabled ? 2 : 1; }, catch() {} };
}
function afterRegex(ready) {
    "" + /1/
    { if (ready) run(); }
}
function afterHead(ready) {
    if (ready) /1/
    { if (ready) run(); }
}
""")
        self.assertEqual(
            [('valueOf', 1), ('catch', 1), ('newlineDivision', 1),
             ('valueOf', 2), ('catch', 1), ('portion', 1),
             ('afterRegex', 2), ('afterHead', 3)],
            [(f.name, f.cyclomatic_complexity) for f in functions])

    def test_class_method_decorators(self):
        code = '''
            class Example {
                @decorator
                method() {}
            }
        '''
        functions = get_js_function_list(code)
        self.assertEqual('method', functions[0].name)

    def test_nested_object_methods(self):
        code = '''
            const obj = {
                outer: {
                    inner() {}
                }
            }
        '''
        functions = get_js_function_list(code)
        self.assertEqual('inner', functions[0].name)

    def test_nested_members_named_interface_keep_following_functions(self):
        functions = get_js_function_list('''
            function connect(host) {
                return {
                    network: { interface: host },
                    adapter: { interface(name) { return name || host; } },
                };
            }
            function retry(target) { return connect(target); }
        ''')
        self.assertEqual(
            [('interface', 2, ['name']), ('connect', 1, ['host']),
             ('retry', 1, ['target'])],
            [(f.name, f.cyclomatic_complexity, f.parameters) for f in functions])

    def test_accessors_named_interface_keep_the_accessor_prefix(self):
        functions = get_js_function_list('''
            const network = {
                _port: 'eth0',
                get interface() { return this._port; },
                set interface(value) { this._port = value; },
                get port() { return this._port; },
                set port(value) { this._port = value; },
            };
            function after() { return network.interface; }
        ''')
        self.assertEqual(
            [('get interface', []), ('set interface', ['value']),
             ('get port', []), ('set port', ['value']), ('after', [])],
            [(f.name, f.parameters) for f in functions])

    def test_simple_class_two_methods_WORKS(self):
        # This simpler case works fine
        code = '''
        class SimpleClass {
            constructor() {
                this.value = 0;
            }

            getValue() {
                return this.value;
            }
        }
        '''
        functions = get_js_function_list(code)
        found_methods = [f.name for f in functions]
        expected_methods = ['constructor', 'getValue']
        self.assertEqual(sorted(expected_methods), sorted(found_methods))

    def test_keyword_methods_in_await_operands(self):
        cases = [
            ("async function load() { return await\n{ catch() {} }; }", "load"),
            ("const load = async () => { return await\n{ catch() {} }; };", "load"),
            ("const load = async item => (await\n{ catch() {} });", "load"),
            ("const service = { async load() { return await\n{ catch() {} }; } };",
             "load"),
        ]
        for code, name in cases:
            with self.subTest(code=code):
                functions = get_js_function_list(code)
                self.assertEqual([('catch', 1), (name, 1)], [
                    (f.name, f.cyclomatic_complexity) for f in functions])

    def test_blocks_after_a_value_named_await_keep_conditions(self):
        functions = get_js_function_list("""
async function load(service) {
    function inner(await) {
        return await
        { if (await) { run(); } }
    }
    service.await
    { if (service) { inner(false); } }
}
const next = async => {
    const await = async;
    return await
    { if (await) { run(); } }
};
class Service {
    async
    start(await) {
        return await
        { if (await) { run(); } }
    }
}
""")
        self.assertEqual([('inner', 2), ('load', 2), ('next', 2), ('start', 2)], [
            (f.name, f.cyclomatic_complexity) for f in functions])

    def test_class_with_complex_constructor_and_methods(self):
        # This reproduces the failing pattern from the original issue
        code = '''
        class TestWidget {
            constructor(id) {
                this.container = document.getElementById(id);
                this.state = {
                    clicks: 0,
                    items: []
                };
                this.init();
            }

            init() {
                this.render();
            }

            render() {
                this.container.innerHTML = '';
                this.updateUI();
            }

            updateUI() {
                document.getElementById('count').textContent = this.state.clicks;
            }
        }
        '''
        functions = get_js_function_list(code)
        found_methods = [f.name for f in functions]
        expected_methods = ['constructor', 'init', 'render', 'updateUI']

        # Check each expected method individually to see which ones are missing
        for method in expected_methods:
            self.assertIn(method, found_methods, f"Method '{method}' should be detected. Found: {found_methods}")

    def test_method_in_grouped_object_keeps_its_own_function(self):
        functions = get_js_function_list('''function run() {
  const result = ({ run(ready) { if (ready) return startTask(); } });
  return result;
}
const active = ({ ready = true }) => ready;
''')
        self.assertEqual(
            [('run', 2, 2, ['ready']), ('run', 1, 1, []),
             ('active', 5, 2, ['ready'])],
            [(f.name, f.start_line, f.cyclomatic_complexity, f.parameters)
             for f in functions])

    def test_class_with_template_literal_bug(self):
        # Template literals with ${} interpolation seem to break class method detection
        code = '''
        class BuggyClass {
            constructor(id) {
                throw new Error(`Element with ID ${id} not found`);
            }

            init() {
                return "should be detected";
            }

            render() {
                return "should also be detected";
            }
        }
        '''
        functions = get_js_function_list(code)
        found_methods = [f.name for f in functions]
        expected_methods = ['constructor', 'init', 'render']

        # This should fail - only constructor will be detected, init and render will be missing
        for method in expected_methods:
            self.assertIn(method, found_methods, f"Method '{method}' should be detected. Found: {found_methods}")


class Test_JavaScript_prototype_methods(unittest.TestCase):
    """Tests prototype-based patterns."""

    def test_prototype_methods(self):
        code = '''
        function Greeter(name) { this.name = name; }
        Greeter.prototype.greet = function() { return "Hello " + this.name; };
        Greeter.prototype.farewell = function() { return "Bye " + this.name; };
        '''
        functions = get_js_function_list(code)
        names = [f.name for f in functions]
        self.assertIn("Greeter", names)
        self.assertIn("Greeter.prototype.greet", names)
        self.assertIn("Greeter.prototype.farewell", names)

    def test_prototype_arrow(self):
        """Prototype assignment with arrow function"""
        code = '''
        function Counter() { this.count = 0; }
        Counter.prototype.increment = function() { this.count++; };
        Counter.prototype.getCount = function() { return this.count; };
        '''
        functions = get_js_function_list(code)
        names = [f.name for f in functions]
        self.assertIn("Counter", names)
        self.assertIn("Counter.prototype.increment", names)
        self.assertIn("Counter.prototype.getCount", names)


class Test_JavaScript_class_inheritance(unittest.TestCase):
    """Tests class inheritance patterns."""

    def test_extends_with_methods(self):
        code = '''
        class Animal {
            constructor(name) { this.name = name; }
            speak() { return this.name + " makes a noise"; }
        }
        class Dog extends Animal {
            constructor(name) { super(name); }
            speak() { return this.name + " barks"; }
            fetch(item) { return "fetched " + item; }
        }
        '''
        functions = get_js_function_list(code)
        names = [f.name for f in functions]
        self.assertEqual(names.count("constructor"), 2)
        self.assertEqual(names.count("speak"), 2)
        self.assertIn("fetch", names)

    def test_simple_class_methods(self):
        """Simple class with no complexity should detect all methods"""
        code = '''
        class Calculator {
            add(a, b) { return a + b; }
            subtract(a, b) { return a - b; }
            multiply(a, b) { return a * b; }
            divide(a, b) {
                if (b === 0) throw new Error("div by zero");
                return a / b;
            }
        }
        '''
        functions = get_js_function_list(code)
        names = [f.name for f in functions]
        self.assertIn("add", names)
        self.assertIn("subtract", names)
        self.assertIn("multiply", names)
        self.assertIn("divide", names)
        div = next(f for f in functions if f.name == "divide")
        self.assertGreater(div.cyclomatic_complexity, 1)


class Test_JavaScript_members_named_get_or_set(unittest.TestCase):

    def summary(self, code):
        return [(f.name, f.start_line, f.end_line, f.parameter_count)
                for f in get_js_function_list(code)]

    def test_methods_named_get_and_set(self):
        code = (
            "class A {\n"
            "  get(key) { return this.map[key]; }\n"
            "  set(key, value) { this.map[key] = value; }\n"
            "  get size() { return 1; }\n"
            "}\n"
            "function after() { return 1; }\n"
        )
        self.assertEqual([('get', 2, 2, 1), ('set', 3, 3, 2),
                          ('get size', 4, 4, 0), ('after', 6, 6, 0)],
                         self.summary(code))

    def test_properties_named_get_and_set(self):
        code = (
            "function g(set) {\n"
            "  const o = { get: () => { return 1; }, set };\n"
            "  return o;\n"
            "}\n"
            "function f(base, get, set) {\n"
            "  return { base, get, set };\n"
            "}\n"
            "function after() { return 1; }\n"
        )
        self.assertEqual([('get', 2, 2, 0), ('g', 1, 4, 1), ('f', 5, 7, 3),
                          ('after', 8, 8, 0)],
                         self.summary(code))


class Test_JavaScript_array_as_a_property_value(unittest.TestCase):

    def check_end(self, value):
        code = ("function a() {\n  const o = {\n    q: 1,\n"
                "    p: %s,\n  };\n  return o;\n}\n"
                "function b() { return 1; }\n" % value)
        self.assertEqual(
            [('a', 1, 7), ('b', 8, 8)],
            [(f.name, f.start_line, f.end_line)
             for f in get_js_function_list(code)], value)

    def test_arrays_with_brackets_inside_as_a_property_value(self):
        for value in ("['image/png', from([1, 2])]", "[[1], 2]",
                      "[{ id: 1, tags: ['a', 'b'] }, { id: 2 }]"):
            self.check_end(value)

    def test_computed_key_is_still_a_name(self):
        functions = get_js_function_list(
            "const o = { [a[0]]: 1, ['b' + 'c']() { return 1; } };")
        self.assertEqual(['bc'], [f.name for f in functions])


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

    def test_async_value_on_the_next_line_is_still_the_field_value(self):
        code = (
            "class A {\n"
            "  handler =\n"
            "    async () => { return 1; }\n"
            "}\n"
        )
        self.assertEqual(['handler'],
                         [f.name for f in get_js_function_list(code)])

import unittest
from lizard import FileAnalyzer, get_extensions
from lizard_ext.lizardnd import LizardExtension as NestDepth


class TestJavaScriptNestingDepth(unittest.TestCase):

    def test_arrow_block_keeps_its_own_nesting_scope(self):
        code = """
        function refresh(authorized, stale, done) {
          if (authorized) { load(() => { if (done) done(); }); }
          if (stale) invalidate();
        }
        function schedule(authorized, stale) {
          if (authorized) load(() => refreshCache());
          if (stale) load(() => { refreshCache(); });
          if (stale) invalidate();
        }
        """
        for filename in ('cache.js', 'cache.ts'):
            with self.subTest(filename=filename):
                functions = FileAnalyzer(get_extensions([NestDepth()])).analyze_source_code(
                    filename, code).function_list
                self.assertEqual(
                    [('(anonymous)', 1), ('refresh', 1), ('(anonymous)', 0),
                     ('(anonymous)', 0), ('schedule', 1)],
                    [(f.name, f.max_nesting_depth) for f in functions])

    def test_arrow_block_before_an_alternate_branch(self):
        for filename in ('cache.js', 'cache.ts'):
            for branch, depth in (('else if (stale) refresh(); else if (ready) load();', 1),
                                  ('else if (stale) { if (ready) refresh(); }', 2),
                                  ('else { if (ready) refresh(); }', 1)):
                with self.subTest(filename=filename, branch=branch):
                    code = f"""
                    function update(active, stale, ready) {{
                        if (active) {{ load(() => {{}}); }}
                        {branch}
                    }}
                    """
                    self.assertEqual(depth, self.nesting_depth(code, 'update', filename))

    def test_sibling_braceless_ifs_do_not_nest(self):
        """Issue #573: consecutive braceless ifs are siblings, not nested"""
        result = FileAnalyzer(get_extensions([NestDepth()])).analyze_source_code(
            "a.js", """
        function braceless(a, b, c, d) {
          if (a) console.log(1);
          if (b) console.log(2);
          if (c) console.log(3);
          if (d) console.log(4);
          return 0;
        }
        """).function_list
        self.assertEqual(1, result[0].max_nesting_depth)

    def test_sibling_if_after_a_braceless_function_declaration(self):
        for separator in ('\n', ' ', ';\n'):
            with self.subTest(separator=separator):
                code = f"""
                function configure(useDefault, ready, jobs) {{
                  if (useDefault) function run() {{}}{separator}if (ready) jobs.run()
                }}
                """
                analyzer = FileAnalyzer(get_extensions([NestDepth()]))
                items = analyzer.analyze_source_code("scheduler.cjs", code).function_list

                depth = next(item.max_nesting_depth for item in items if item.name == 'configure')
                self.assertEqual(1, depth)

    def test_keyword_after_a_dot_names_a_member(self):
        code = """
        function on(event, callback) {
          if (event === 'error') {
            this.$initialConnection.catch(() => {});
          }
          return EventEmitter.prototype.on.call(this, event, callback);
        }
        function drain(cursor, list, options) {
          if (cursor) {
            list?.finally(done).catch(fail);
            options.if = options.for + options.while + options.case;
            Promise.try(options.try);
          }
        }
        """
        for filename, source in (('a.js', code), ('a.ts', code),
                                 ('a.jsx', code), ('a.tsx', code),
                                 ('a.vue', '<script>' + code + '</script>')):
            with self.subTest(filename=filename):
                functions = FileAnalyzer(get_extensions(
                    [NestDepth()])).analyze_source_code(
                        filename, source).function_list
                self.assertEqual(
                    [('(anonymous)', 0), ('on', 1), ('drain', 1)],
                    [(f.name, f.max_nesting_depth) for f in functions])

    def test_keyword_after_a_dot_and_a_comment_names_a_member(self):
        code = """
        function load(p) {
          if (p) p./* retry */catch(fail);
        }
        function pick(o) {
          if (o.else) if (o.ready) run(o);
        }
        """
        functions = FileAnalyzer(get_extensions(
            [NestDepth()])).analyze_source_code("a.js", code).function_list
        self.assertEqual([('load', 1), ('pick', 2)],
                         [(f.name, f.max_nesting_depth) for f in functions])

    def test_block_arrows_keep_their_own_and_the_enclosing_depth(self):
        callback = "{ save(value => { return value; }); }"
        assigned = "{ const callback = value => { return value; }; save(callback); }"
        nested = "{ save(value => { if (value) { if (value.ready) return value; } }); if (a) save(a); }"
        sibling = "if (b) { if (a) save(b); }"
        cases = (
            (callback, "else if (b) { save(b); }", "(anonymous)", 0, 1),
            ("save((value) => { return value; });", "if (b) { save(b); }", "(anonymous)", 0, 1),
            (callback, sibling, "(anonymous)", 0, 2),
            (assigned, sibling, "callback", 0, 2),
            (nested, "else if (b) { save(b); }", "(anonymous)", 2, 2),
        )
        for filename in ("a.js", "a.ts"):
            for body, following, name, arrow_depth, enclosing_depth in cases:
                with self.subTest(filename=filename, body=body, following=following):
                    code = f"function configure(a, b, save) {{ if (a) {body} {following} }}"
                    analyzer = FileAnalyzer(get_extensions([NestDepth()]))

                    functions = analyzer.analyze_source_code(filename, code).function_list

                    self.assertEqual([(name, arrow_depth), ("configure", enclosing_depth)],
                                     [(f.name, f.max_nesting_depth) for f in functions])

    def test_braceless_ifs_after_a_nested_function(self):
        self.assertEqual(1, self.nesting_depth("""
        function render(items, empty) {
          function label(item) { return item.name; }
          if (empty) return '';
          if (!items.length) return '';
          return items.map(label).join(', ');
        }
        """, "render"))

    def test_braceless_ifs_after_an_arrow_function(self):
        self.assertEqual(1, self.nesting_depth("""
        function total(orders, strict) {
          const amount = (order) => { return order.amount; };
          if (strict) check(orders);
          if (!orders.length) return 0;
          return orders.map(amount).reduce(add);
        }
        """, "total"))

    def test_braceless_ifs_after_an_expression_in_parentheses(self):
        self.assertEqual(1, self.nesting_depth("""
        function limit(value, max) {
          const over = (value > max);
          if (over) warn(value);
          if (value < 0) return 0;
          return over ? max : value;
        }
        """, "limit"))

    def test_braceless_ifs_after_an_arrow_function_argument(self):
        self.assertEqual(1, self.nesting_depth("""
        function names(users, strict) {
          const ids = users.map(user => user.id);
          if (strict) check(ids);
          if (!ids.length) return [];
          return ids;
        }
        """, "names"))

    def test_braceless_ifs_after_an_arrow_function_argument_with_an_object(self):
        self.assertEqual(1, self.nesting_depth("""
        function rows(users, strict) {
          const entries = users.map(user => ({ id: user.id }));
          if (strict) check(entries);
          if (!entries.length) return [];
          return entries;
        }
        """, "rows"))

    def test_grouped_object_operand_keeps_enclosing_if_open(self):
        code = '''function selectNested(enabled, value, fallback) {
          if (enabled) {
            const selected = (value || {value: fallback});
            if (selected) return selected;
          }
          return null;
        }'''
        for extension in ('js', 'ts'):
            with self.subTest(extension=extension):
                analyzer = FileAnalyzer(get_extensions([NestDepth()]))

                functions = analyzer.analyze_source_code('select.' + extension, code).function_list

                self.assertEqual([('selectNested', 2)], [
                    (f.name, f.max_nesting_depth) for f in functions
                ])

    def test_grouped_object_operand_stays_in_unbraced_if_body(self):
        code = '''function chooseStatus(enabled, cached, fallback) {
          let label = "disabled";
          if (enabled)
            label = (cached || { host: fallback }.host) ? "ready" : "unavailable";
          return label;
        }'''

        self.assert_grouped_assignment_depth(code, 'chooseStatus')

    def test_grouped_object_with_template_fallback_keeps_enclosing_if_open(self):
        code = '''function selectEndpoint(enabled, cached, fallback, port) {
          if (enabled) {
            const endpoint = (cached || { host: fallback }.host || `localhost:${port}`);
            if (endpoint) return endpoint;
          }
          return null;
        }'''

        self.assert_grouped_assignment_depth(code, 'selectEndpoint')

    def test_grouped_object_ends_its_ternary_before_a_sibling_decision(self):
        code = '''function endpointWithPort(enabled = true, cached = '', secure = true, port = 443) {
          let endpoint = '';
          if (enabled)
            endpoint = (cached || { host: secure ? 'https' : 'http' }.host)
              + (port ? ':' + port : '');
          return endpoint;
        }'''
        control = '''function endpointWithPort(enabled = true, cached = '', secure = true, port = 443) {
          let endpoint = '';
          if (enabled) {
            const protocol = cached || (secure ? 'https' : 'http');
            const suffix = port ? ':' + port : '';
            endpoint = protocol + suffix;
          }
          return endpoint;
        }'''

        self.assert_grouped_assignment_depth(code, 'endpointWithPort', control)

    def test_logical_operators_in_parentheses_after_a_member(self):
        self.assertEqual(0, self.nesting_depth("""
        function ready(config, user, flag) {
          const enabled = (config.on && user && flag);
          return enabled;
        }
        """, "ready"))

    def test_arrow_body_with_an_expression_in_parentheses(self):
        result = FileAnalyzer(get_extensions([NestDepth()])).analyze_source_code(
            "a.js", """
        function bind(model, ready) {
          const set = value => model.value = (value) ? ready(value) : null;
          return set;
        }
        """).function_list
        self.assertEqual([('set', 1), ('bind', 0)],
                         [(f.name, f.max_nesting_depth) for f in result])

    def assert_grouped_assignment_depth(self, code, name, scalar_control=None):
        if scalar_control is None:
            scalar_control = code.replace('{ host: fallback }.host', 'fallback')
        for extension in ('js', 'ts'):
            for extensions in (['ND'], ['cognitive', 'ND', 'NS'], ['NS', 'ND', 'cognitive']):
                with self.subTest(extension=extension, extensions=extensions):
                    analyzer = FileAnalyzer(get_extensions(extensions))

                    functions = analyzer.analyze_source_code(name + '.' + extension, code).function_list
                    control = analyzer.analyze_source_code(
                        name + '.' + extension, scalar_control).function_list

                    self.assertEqual([(name, 2)], [(f.name, f.max_nesting_depth) for f in control])
                    self.assertEqual([(name, 2)], [(f.name, f.max_nesting_depth) for f in functions])

    def nesting_depth(self, code, name, filename="a.js"):
        result = FileAnalyzer(get_extensions([NestDepth()])).analyze_source_code(
            filename, code).function_list
        return next(f.max_nesting_depth for f in result if f.name == name)

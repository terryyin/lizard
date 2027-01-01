import unittest

from lizard import FileAnalyzer, get_extensions
from lizard_ext.lizardns import LizardExtension as NestedStructure
from .testReaderNestedStructures import NestedStructuresTest


class TestJavaScriptNestedStructures(unittest.TestCase):

    REGEX = """
    function withRegex(text) {
      if (/#/.test(text)) {
        return 1;
      }
      return 0;
    }
    """

    NESTED = """
    function nested(list) {
      for (const x of list) {
        if (x) {
          while (x) {
            x--;
          }
        }
      }
    }
    """

    def setUp(self):
        self.analyzer = FileAnalyzer(get_extensions([NestedStructure()]))

    def nested_structures(self, filename, code):
        functions = self.analyzer.analyze_source_code(filename, code).function_list
        return [(f.name, f.max_nested_structures) for f in functions]

    def test_function_with_a_regular_expression(self):
        self.assertEqual(
            [('withRegex', 1), ('nested', 3)],
            self.nested_structures("a.js", self.REGEX + self.NESTED))

    def test_file_after_a_file_with_a_regular_expression(self):
        self.nested_structures("a.js", self.REGEX)
        self.assertEqual(
            [('nested', 3)], self.nested_structures("b.js", self.NESTED))
        self.assertEqual(
            [('nested', 3)], self.nested_structures("b.ts", self.NESTED))

    def test_return_regex_then_nested_on_same_analyzer(self):
        first = (
            'function a(s) { return /#/.test(s) || s === 1; }\n'
            'function nested(list) {\n'
            '  for (const x of list) { if (x) { while (x) { x--; } } }\n'
            '}\n'
        )
        self.assertEqual(
            [('a', 0), ('nested', 3)],
            self.nested_structures("a.js", first))
        self.assertEqual(
            [('nested', 3)], self.nested_structures("b.jsx", self.NESTED))

    def test_member_named_like_a_structure_is_not_a_structure(self):
        code = (
            'function load(p) {\n'
            '  return p.then(() => 1).catch(() => null);\n'
            '}\n'
            'function retry(p) {\n'
            '  p?.catch((e) => { if (e) { return 1; } });\n'
            '  try { p.finally(); } catch (e) { return 2; }\n'
            '}\n'
        )
        self.assertEqual(
            [('(anonymous)', 0), ('(anonymous)', 0), ('load', 0),
             ('(anonymous)', 1), ('retry', 1)],
            self.nested_structures("a.js", code))

    def test_else_if_chain_is_one_structure(self):
        """Issue #574: an `else if` chain does not add nesting"""
        code = (
            'function chain(a) {\n'
            '  if (a === 1) { return 1; } else if (a === 2) { return 2; }'
            ' else if (a === 3) { return 3; } else { return 4; }\n'
            '}\n'
        )
        self.assertEqual(
            [('chain', 1)], self.nested_structures("a.js", code))

    def test_callback_in_a_braceless_if_keeps_the_else_at_the_same_depth(self):
        for filename in ('jobs.js', 'jobs.ts'):
            for call in ('forEach(job => { job() })',
                         'forEach(function (job) { job() })',
                         'forEach(function (job) { job() }, this)',
                         'map(job => { return job() }).reverse()'):
                for end in ('', ';'):
                    with self.subTest(filename=filename, call=call, end=end):
                        code = f"""
                        function run(ready, jobs) {{
                          if (ready) jobs.{call}{end}
                          else for (const job of jobs) job()
                        }}
                        function next() {{}}
                        """
                        result = self.nested_structures(filename, code)

                        self.assertEqual([('(anonymous)', 0), ('run', 2), ('next', 0)], result)

    def test_function_declaration_as_a_braceless_if_body(self):
        code = """
        function configure(custom, jobs) {
          if (custom) function handle() {}
          else for (const job of jobs) run(job)
        }
        """
        self.assertEqual(
            [('handle', 0), ('configure', 2)],
            self.nested_structures("a.cjs", code))


class TestJavaScriptCallbackNestedStructures(NestedStructuresTest):
    """A function counts its own structures, and not those around it."""

    NEXT = "\nfunction next(a) { if (a) {} }"

    def assert_structures(self, expected, body, filenames=('a.js', 'a.ts', 'a.jsx', 'a.tsx')):
        """The enclosing function keeps its count after the nested one."""
        for filename in filenames:
            with self.subTest(filename=filename, body=body):
                code = "function outer(a, b) {" + body + "}" + self.NEXT
                self.assertEqual(expected + [('next', 1)],
                                 self.nested_structures(filename, code))

    def test_callback_in_a_structure(self):
        for callback in ("function (x) { if (x) {} }", "x => { if (x) {} }",
                         "({ x }, { y } = {}) => { if (x) {} }",
                         "async function ({ x }) { if (x) {} }"):
            for structure in ("if (a)", "for (const c of b)", "while (a)", "try"):
                end = " finally {}" if structure == "try" else ""
                self.assert_structures(
                    [('(anonymous)', 1), ('outer', 2)],
                    f"{structure} {{ a.map({callback}); if (b) {{}} }}{end}")

    def test_callbacks_in_a_promise_chain(self):
        self.assert_structures(
            [('(anonymous)', 1), ('(anonymous)', 2), ('(anonymous)', 1), ('outer', 2)], """
            if (a) {
              b.then(x => { if (x) {} })
                .catch(e => { if (e) { while (e.next()) {} } })
                .finally(() => { if (a) {} });
              if (b) {}
            }""")

    def test_callback_in_an_arrow_with_an_expression_body(self):
        self.assert_structures(
            [('(anonymous)', 1), ('(anonymous)', 0), ('outer', 2)],
            "if (a) { a.map(x => b.map({ x }, y => { if (y) {} })); if (b) {} }")

    def test_callback_in_a_callback(self):
        self.assert_structures(
            [('(anonymous)', 1), ('(anonymous)', 2), ('outer', 2)], """
            if (a) {
              a.map(x => {
                for (const y of x) { b.map(z => { if (z) {} }); if (y) {} }
              });
              if (b) {}
            }""")

    def test_callback_as_a_braceless_body(self):
        self.assert_structures(
            [('(anonymous)', 1), ('outer', 2)],
            "for (const c of b) if (a) c.map(x => { if (x) {} }); if (b) {}")

    def test_immediately_invoked_functions(self):
        self.assert_structures(
            [('(anonymous)', 1), ('(anonymous)', 1), ('outer', 2)], """
            if (a) {
              (function () { if (b) {} })();
              (() => { if (b) {} })();
              if (b) {}
            }""")

    def test_methods_of_an_object_and_a_class(self):
        self.assert_structures(
            [('run', 1), ('stop', 1), ('get', 1), ('done', 1), ('outer', 2)], """
            if (a) {
              use({ run({ x }) { if (x) {} }, stop: () => { if (b) {} } });
              class Job { get(x) { if (x) {} } done = () => { if (b) {} } }
              if (b) {}
            }""")

    def test_function_with_object_patterns_and_defaults(self):
        self.assert_structures(
            [('inner', 2), ('outer', 2)], """
            if (a) {
              function inner({ x } = {}, y = {}) { if (x) { if (y) {} } }
              if (b) {}
            }""")

    def test_callback_with_object_types(self):
        self.assert_structures(
            [('(anonymous)', 1), ('outer', 2)], """
            if (a) {
              b.map((x: { y: string }): { z: string } => { if (x.y) {} return { z: x.y }; });
              if (b) {}
            }""", ('a.ts', 'a.tsx'))

    def test_callback_in_a_jsx_attribute(self):
        self.assert_structures(
            [('(anonymous)', 1), ('outer', 2)],
            "if (a) { b = <p onClick={() => { if (b) {} }}>{a}</p>; if (b) {} }",
            ('a.jsx', 'a.tsx'))

    def test_callback_outside_a_function(self):
        for filename in ('a.js', 'a.ts', 'a.jsx', 'a.tsx'):
            with self.subTest(filename=filename):
                self.assertEqual(
                    [('(anonymous)', 1), ('next', 1)], self.nested_structures(
                        filename, "if (a) { a.map(x => { if (x) {} }); }" + self.NEXT))

    def test_code_outside_functions_keeps_every_structure(self):
        analyzer = FileAnalyzer(get_extensions([NestedStructure(), 'outside']))
        for filename in ('a.js', 'a.ts', 'a.jsx', 'a.tsx'):
            with self.subTest(filename=filename):
                functions = analyzer.analyze_source_code(
                    filename, "if (a) { a.map(x => { if (x) {} }); if (b) {} }").function_list
                self.assertEqual([1, 2], [f.max_nested_structures for f in functions])

    def test_callback_in_a_vue_component(self):
        self.assertEqual(
            [('(anonymous)', 1), ('load', 2)], self.nested_structures('a.vue', """
            <script>
            export default { methods: {
              load(a) { if (a) { a.map(x => { if (x) {} }); if (a.b) {} } }
            } }
            </script>
            """))

    def test_svelte_component_keeps_the_structures_outside_its_functions(self):
        self.assertEqual(
            [('(anonymous)', 1), ('(anonymous)', 1), ('(component)', 3)],
            self.nested_structures('a.svelte', """
            <script>
              const sizes = { small: 1 };
              if (a) { a.map(x => { if (x) {} }); }
            </script>
            {#if a}{#each b as c}
              <p on:click={() => { if (c) {} }}>x</p>{#if c}y{/if}
            {/each}{/if}
            """))

    def test_template_expression_keeps_the_structures_around_it(self):
        for template in ("`${a}`", "`<${a}> ${b}</${a}>`", "`${{ a }.a}`", "`${`${a}`}`",
                         "`${except}`", "`${b.map(x => { if (x) {} })}`"):
            code = f"""
            function outer(a, b) {{
              if (a) {{
                b.map(x => {{ if (x) {{ log({template}); if (b) {{}} }} }});
                log({template});
                if (b) {{}}
              }}
            }}
            function other(a) {{ if (a) log({template}); else for (const b of a) {{}} }}
            """
            for filename in ('a.js', 'a.ts', 'a.jsx', 'a.tsx'):
                with self.subTest(filename=filename, template=template):
                    self.assertEqual(
                        [('(anonymous)', 2), ('outer', 2), ('other', 2)],
                        self.nested_structures(filename, code))


class TestJavaScriptNestedStructuresWithoutSemicolons(unittest.TestCase):
    """A statement that ends at a line break closes its structures,
    as a statement that ends with ';' does."""

    def test_sibling_braceless_ifs_do_not_nest(self):
        self.assertEqual(1, self.nested_structures("""
        function role(user) {
          if (user.banned) return 'banned'
          if (user.admin) return 'admin'
          if (user.staff) return 'staff'
          return 'user'
        }
        """))

    def test_braceless_body_on_the_next_line(self):
        self.assertEqual(1, self.nested_structures("""
        function role(user) {
          if (user.banned)
            return 'banned'
          if (user.admin)
            return 'admin'
          if (user.staff)
            return 'staff'
          return 'user'
        }
        """))

    def test_nested_braceless_structures_still_nest(self):
        self.assertEqual(3, self.nested_structures("""
        function notify(user, devices) {
          if (user.active)
            for (const device of devices)
              if (device.online) device.push(user)
          if (user.email) send(user.email)
        }
        """))

    def test_braceless_else_on_the_next_line(self):
        self.assertEqual(1, self.nested_structures("""
        function notify(user) {
          if (user.email) send(user.email)
          else log(user)
          if (user.phone)
            call(user.phone)
          else
            log(user)
          if (user.admin) audit(user)
        }
        """))

    def test_else_uses_the_depth_of_its_matching_if(self):
        code = """
        function nestedElse(ready, cached, job, queue) {
          if (ready)
            if (cached) job.run()
            else job.options = null
          else
            for (const next of queue) next.run()
        }
        function deeperElse(retry, queue) {
          if (retry)
            for (const job of queue) job.options = null
          else
            for (const job of queue)
              while (job.ready) job.run()
        }
        function configure(custom, handlers) {
          if (custom) handlers.run = function () {};
          else for (const handler of handlers) handler();
        }
        """
        for filename in ('queue.js', 'queue.ts'):
            with self.subTest(filename=filename):
                functions = FileAnalyzer(get_extensions([NestedStructure()])).analyze_source_code(
                    filename, code).function_list
                self.assertEqual([('nestedElse', 2), ('deeperElse', 3),
                                  ('handlers.run', 0), ('configure', 2)],
                                 [(f.name, f.max_nested_structures) for f in functions])

    def test_braceless_else_if_chain(self):
        self.assertEqual(1, self.nested_structures("""
        function role(user) {
          if (user.banned) return 'banned'
          else if (user.admin) return 'admin'
          else if (user.staff) return 'staff'
          else return 'user'
        }
        """))

    def test_do_while_loop(self):
        self.assertEqual(1, self.nested_structures("""
        function drain(queue, log) {
          do {
            queue.pop()
          } while (queue.length)
          if (log) log.flush()
          if (queue.closed) return 1
          return 0
        }
        """))

    def test_braces_on_their_own_line(self):
        self.assertEqual(2, self.nested_structures("""
        function notify(user, devices)
        {
          if (user.active)
          {
            for (const device of devices)
            {
              device.push(user)
            }
          }
          try
          {
            send(user.email)
          }
          catch (error)
          {
            report(error)
          }
        }
        """))

    def test_catch_without_a_binding_before_its_block(self):
        self.assertEqual(2, self.nested_structures("""
        function load(file) {
          try {
            open(file);
          } catch
          {
            if (file.optional) skip();
          }
        }
        """))

    def test_line_break_before_the_await_of_a_for_loop(self):
        self.assertEqual(3, self.nested_structures("""
        async function send(batch, rows) {
          if (batch.open) for
            await (const row of rows) if (row.ready) batch.add(row);
        }
        """))

    def test_while_loop_as_the_body_of_a_do_loop(self):
        self.assertEqual(3, self.nested_structures("""
        function drain(queue, log) {
          do while (queue.busy) if (log) log.wait(); while (queue.length);
        }
        """))

    def test_property_with_the_name_of_an_operator(self):
        self.assertEqual(1, self.nested_structures("""
        function scope(token, list) {
          if (token) return token.in
          if (list) return list.of
          return null
        }
        """))

    def test_typescript_non_null_assertion_at_a_line_end(self):
        self.assertEqual(1, self.nested_structures("""
        function owner(first: Item | null, second: Item | null) {
          if (first) return first.owner!
          if (second) return second.owner!
          return null
        }
        """, "a.ts"))

    def test_semicolon_on_the_line_after_return(self):
        self.assertEqual(2, self.nested_structures("""
        function next(queue, retry) {
          if (queue.empty) return
          ; else if (retry) if (queue.failed) queue.restart();
        }
        """))

    def test_label_before_the_body_of_a_do_loop(self):
        self.assertEqual(3, self.nested_structures("""
        function drain(queue, log) {
          do retry: while (queue.busy) if (log) log.wait(); while (queue.length);
        }
        """))

    def test_yield_ends_its_statement_at_a_line_break(self):
        self.assertEqual(1, self.nested_structures("""
        function* pages(book, cover) {
          if (cover) yield
          if (book.open) yield book.page
        }
        """))

    def test_typescript_non_null_assertion_after_a_property(self):
        self.assertEqual(1, self.nested_structures("""
        function scope(first: Token | null, second: Token | null) {
          if (second) return second.of!!
          if (first) return first.in!
          return null
        }
        """, "a.ts"))

    def test_typescript_const_assertion_at_a_line_end(self):
        self.assertEqual(1, self.nested_structures("""
        function side(left: Side | null, right: Side | null) {
          if (left) return [left, 'left'] as const
          if (right) return [right, 'right'] as const
          return null
        }
        """, "a.ts"))

    def test_typescript_void_return_type(self):
        self.assertEqual(1, self.nested_structures("""
        function close(file: File | null, force: boolean): void {
          if (!file) return
          if (force) file.destroy()
        }
        """, "a.ts"))

    def test_tsx_generic_return_type(self):
        self.assertEqual(1, self.nested_structures("""
        async function refresh(cached: boolean, offline: boolean): Promise<void> {
          if (cached) return
          if (offline) return
        }
        """, "a.tsx"))

    def test_typescript_return_type_that_ends_in_a_keyword_property(self):
        self.assertEqual(1, self.nested_structures("""
        function theme(dark: boolean, saved: Theme | null): typeof themes.default {
          if (saved) return saved
          if (dark) return themes.dark
        }
        """, "a.ts"))

    def nested_structures(self, code, filename="a.js"):
        analyzer = FileAnalyzer(get_extensions([NestedStructure()]))
        functions = analyzer.analyze_source_code(filename, code).function_list
        return functions[0].max_nested_structures

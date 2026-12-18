import unittest
from lizard import FileAnalyzer, get_extensions
from .testNestingDepth import get_cpp_with_nestdepth
from lizard_ext.lizardnd import LizardExtension as NestDepth


class TestBraceNestingDepth(unittest.TestCase):

    def test_nested_if_in_later_branch(self):
        branch = "if (a) { return; } else if (b) { if (a) { return; } }"
        for filename, signature in (
                ("a.kt", "fun configure(a: Boolean, b: Boolean)"),
                ("a.js", "function configure(a, b)"),
                ("a.ts", "function configure(a: boolean, b: boolean)"),
                ("a.scala", "def configure(a: Boolean, b: Boolean): Unit ="),
                ("a.groovy", "void configure(boolean a, boolean b)")):
            with self.subTest(filename=filename):
                source = f"{signature} {{ {branch} }}"
                analyzer = FileAnalyzer(get_extensions([NestDepth()]))
                functions = analyzer.analyze_source_code(filename, source).function_list

                self.assertEqual([("configure", 2)], [(f.name, f.max_nesting_depth) for f in functions])

    def test_braceless_else_if_chain_stays_flat(self):
        branch = (
            "if (ready) return(1) else if (cached) return(2) "
            "else if (valid) return(3) else return(0)"
        )
        for filename, signature in (
                ("a.kt", "fun resolve(ready: Boolean, cached: Boolean, valid: Boolean): Int"),
                ("a.scala", "def resolve(ready: Boolean, cached: Boolean, valid: Boolean): Int ="),
                ("a.R", "resolve <- function(ready, cached, valid)")):
            with self.subTest(filename=filename):
                analyzer = FileAnalyzer(get_extensions([NestDepth()]))
                source = f"{signature} {{ {branch} }}"

                functions = analyzer.analyze_source_code(filename, source).function_list

                self.assertEqual([("resolve", 1)], [(f.name, f.max_nesting_depth) for f in functions])

    def test_line_break_after_a_braceless_else_if_body(self):
        for filename, signature in (
                ("a.scala", "def update(a: Boolean, b: Boolean): Unit ="),
                ("a.R", "update <- function(a, b)")):
            call = "ifelse(a, 2, 3)" if filename == "a.R" else "save()"
            for body, depth in ((call, 1), ("\n  if (a) save()", 2)):
                with self.subTest(filename=filename, body=body):
                    source = f"""{signature} {{
                        if (a) {{ load() }} else if (check(b)) {body}
                        if (b) refresh()
                    }}
                    {signature.replace('update', 'nextItem')} {{ load() }}"""
                    analyzer = FileAnalyzer(get_extensions([NestDepth()]))

                    functions = analyzer.analyze_source_code(filename, source).function_list

                    self.assertEqual([("update", depth), ("nextItem", 0)],
                                     [(f.name, f.max_nesting_depth) for f in functions])

    def test_plain_else_ends_the_braceless_else_if_level(self):
        for filename, signature in (
                ("a.scala", "def update(a: Boolean, b: Boolean): Unit ="),
                ("a.R", "update <- function(a, b)")):
            for arm, depth in (("save() else { if (a) { refresh() } }", 1),
                               ("save() else if (a) { if (b) refresh() }", 2),
                               ("\n if (a) refresh()", 2)):
                with self.subTest(filename=filename, arm=arm):
                    source = f"{signature} {{ if (a) {{ load() }} else if (b) {arm} }}"
                    analyzer = FileAnalyzer(get_extensions([NestDepth()]))

                    functions = analyzer.analyze_source_code(filename, source).function_list

                    self.assertEqual([("update", depth)], [(f.name, f.max_nesting_depth) for f in functions])

    def test_r_raw_string_ends_a_braceless_branch(self):
        for value in ('r"(path)"', 'R"[path]"'):
            with self.subTest(value=value):
                source = f"""update <- function(a, b) {{
                    if (a) {{ load() }} else if (b) path <- {value}
                    if (b) refresh()
                }}"""
                analyzer = FileAnalyzer(get_extensions([NestDepth()]))

                functions = analyzer.analyze_source_code("a.R", source).function_list

                self.assertEqual([("update", 1)], [(f.name, f.max_nesting_depth) for f in functions])

    def test_closing_brace_ends_a_branch_before_the_next_expression(self):
        source = """def update(xs: List[Int]): Unit = {
            xs.map { x => if (x > 1) { load() } else if (x > 0) save() }.map { _ => if (ready) refresh() }
        }"""
        analyzer = FileAnalyzer(get_extensions([NestDepth()]))

        functions = analyzer.analyze_source_code("a.scala", source).function_list

        self.assertEqual([("update", 1)], [(f.name, f.max_nesting_depth) for f in functions])

    def test_else_if_body_has_the_same_depth_as_the_if_body(self):
        functions = get_cpp_with_nestdepth("""
        bool allowed(bool blocked, bool cached, bool enabled) {
            if (blocked) { return false; }
            else if (cached) { if (enabled) { return true; } }
            return false;
        }
        """)
        self.assertEqual(2, functions[0].max_nesting_depth)

    def test_r_else_if_ignores_whitespace_between_keywords(self):
        for body, expected in (("if (valid) return(cached)", 2), ("return(cached)", 1)):
            with self.subTest(body=body):
                source = f"""resolve <- function(ready, cached, valid) {{
                    if (ready) {{
                        return(TRUE)
                    }} else
                        if (cached) {{
                            {body}
                        }}
                }}"""
                analyzer = FileAnalyzer(get_extensions([NestDepth()]))

                functions = analyzer.analyze_source_code("a.R", source).function_list

                self.assertEqual([("resolve", expected)], [(f.name, f.max_nesting_depth) for f in functions])


class TestKeywordNestingDepth(unittest.TestCase):

    def test_if_in_else_after_collection_does_not_raise_later_depth(self):
        lua = """function resolve(ready, cached)
            if ready then
                local data = {labels = {}}
            else
                if cached then return cached end
            end
            if ready then
                if cached then return cached end
            end
        end"""
        ruby = """def resolve(ready, cached)
            if ready
                data = {labels: {}}
            else
                if cached
                    return cached
                end
            end
            if ready
                if cached
                    return cached
                end
            end
        end"""
        for filename, source in (("a.lua", lua), ("a.rb", ruby)):
            with self.subTest(filename=filename):
                analyzer = FileAnalyzer(get_extensions([NestDepth()]))

                functions = analyzer.analyze_source_code(filename, source).function_list

                self.assertEqual([("resolve", 2)], [(f.name, f.max_nesting_depth) for f in functions])

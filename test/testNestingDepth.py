import unittest
from lizard import FileAnalyzer, get_extensions
from .testHelpers import get_cpp_function_list_with_extension
from lizard_ext.lizardnd import LizardExtension as NestDepth


def get_cpp_with_nestdepth(source):
    return get_cpp_function_list_with_extension(source, NestDepth())


def get_js_nesting_depth(code, filename="a.js", function_index=0):
    result = FileAnalyzer(get_extensions([NestDepth()])).analyze_source_code(
        filename, code).function_list
    return result[function_index].max_nesting_depth


class TestKotlinBranchNestingDepth(unittest.TestCase):

    def test_else_if_after_semicolon_ends_before_do_while_condition(self):
        self.check_depth(2, """do if (ready) send(); else if (cached) reuse() while (retry)
            if (ready) { if (cached) log() }""")

    def test_member_catch_in_a_lambda_ends_before_a_sibling_if(self):
        self.check_depth(1, """if (ready) run { flow.catch(handler) }
            if (cached) publish(encode(load()))""")

    def test_try_after_a_labeled_return_keeps_its_body(self):
        self.check_depth(2, """run {
                return@run try
                { if (cached) 1 else 0 } finally { println("done") }
            }""")

    def test_else_if_keeps_its_level_for_a_nested_if(self):
        for first in ("return 1", "{ return 1 }"):
            for branch in ("if (stale) return 2", "if (stale) { return 2 }", "{ if (stale) return 2 }"):
                with self.subTest(first=first, branch=branch):
                    self.check_depth(2, f"""if (offline) {first}
                    else if (cached)
                        {branch}""")

    def test_plain_else_releases_its_if_with_or_without_braces(self):
        for first in ("return 1", "{ return 1 }"):
            for last in ("{ if (cached) { return 2 } }", "println(if (cached) 2 else 0)"):
                with self.subTest(first=first, last=last):
                    self.check_depth(1, f"if (offline) {first} else {last}")

    def test_plain_else_ends_the_chain_inside_nested_loops(self):
        self.check_depth(4, """for (attempt in 1..3) while (ready)
            if (offline) { return 1 }
            else if (cached) return 2
            else { if (stale) if (retry) return 3 }""")

    def test_plain_else_keeps_the_enclosing_loop(self):
        self.check_depth(3, """while (ready) if (offline) { return 1 }
            else { if (cached) if (stale) return 2 }""")

    def test_type_argument_comma_keeps_the_if_body_open(self):
        for body, depth in (("", 2), ("while (retry) ", 3)):
            with self.subTest(body=body):
                self.check_depth(depth, f"""var counts = emptyMap<String, Int>()
                    if (ready) {body}counts = mapOf<String, Int>("hits" to if (cached) 1 else 0)
                    println(counts)""")

    def test_line_break_before_a_type_argument_comma_continues_the_call(self):
        self.check_depth(2, """if (ready) return mapOf<String
            , Int>("hits" to if (cached) 1 else 0).size""")

    def test_sibling_starts_at_its_own_depth(self):
        for branch in ("if (stale) return 2", "{ if (stale) return 2 }"):
            with self.subTest(branch=branch):
                self.check_depth(2, f"""if (offline) {{ return 1 }}
                else if (cached) {branch}
                if (stale) {{ if (retry) return 3 }}""")

    def test_inner_else_if_belongs_to_the_nearest_if(self):
        for body in ("return 2", "{ return 2 }"):
            with self.subTest(body=body):
                self.check_depth(3, f"""if (offline) {{ return 1 }}
                else if (cached)
                    if (stale) {body}
                    else if (retry) if (ready) return 3""")

    def test_outer_else_if_follows_the_complete_inner_if(self):
        self.check_depth(2, """if (offline) { return 1 }
            else if (cached)
                if (stale) return 2 else return 3
            else if (retry) if (ready) return 4""")

    def test_flat_chain_ends_before_next_if(self):
        self.check_depth(1, """if (offline) return 1
            else if (cached) return 2
            else if (stale) return 3
            if (retry) return 4""")

    def test_braceless_else_if_ends_before_a_braced_sibling(self):
        self.check_depth(1, """if (offline) { return 1 }
            else if (cached) return 2
            if (stale) { return 3 }""")

    def test_do_while_ends_before_a_sibling_if(self):
        for body in ("{ println(1) }", "println(1)"):
            for loop in (f"do {body} while (retry)\n", f"do {body}\nwhile (retry); "):
                with self.subTest(loop=loop):
                    self.check_depth(2, f"if (ready) {loop}if (cached) return 1")

    def test_do_while_counts_the_if_inside_its_body(self):
        for body in ("{ if (cached) return 1 }", "if (cached) return 1"):
            with self.subTest(body=body):
                self.check_depth(3, f"""if (ready) do {body} while (retry)
                    if (offline) if (stale) return 2""")

    def test_while_condition_still_needs_a_body(self):
        self.check_depth(3, """if (ready) while (retry)
            if (cached) return 1""")

    def test_compound_assignment_continues_on_the_next_line(self):
        for operator in ("+=", "-=", "*=", "/=", "%="):
            with self.subTest(operator=operator):
                self.check_depth(2, f"""var total = 10
                    if (ready) total {operator}
                        if (cached) 2 else 1
                    println(total)""")

    def test_infix_call_continues_on_the_next_line(self):
        for call in ("readln().toInt() and", "mask or", "1 shl"):
            with self.subTest(call=call):
                self.check_depth(2, f"""val mask = 7
                    if (ready) return {call}
                        if (cached) 3 else 1""")

    def test_returned_name_ends_before_a_sibling_if(self):
        self.check_depth(1, """val and = 1
            if (ready) return and
            if (cached) return 2""")

    def test_else_entry_in_when_starts_at_the_same_depth(self):
        for branch, depth in (
                ("if (cached) return 1", 1),
                ("if (cached) return 1 else if (stale) return 2", 1),
                ("if (cached) { return 1 } else if (stale) return 2", 1),
                ("if (cached) { return 1 } else if (stale) if (retry) return 2", 2)):
            with self.subTest(branch=branch):
                self.check_depth(depth, f"""when {{
                    offline -> {branch}
                    else -> if (ready) return 3
                }}""")

    def test_safe_cast_continues_the_branch_across_a_line_break(self):
        for cast in ("value\n as? Int", "value as?\n Int"):
            with self.subTest(cast=cast):
                self.check_depth(2, f"""val value: Any = 1
                    if (ready) return {cast} ?: if (cached) 1 else 2""")

    def check_depth(self, depth, branch):
        source = f"""fun refresh(offline: Boolean, cached: Boolean, stale: Boolean,
                       retry: Boolean, ready: Boolean): Int {{
            {branch}
            return 0
        }}
        fun after(ready: Boolean) {{ if (ready) println("done") }}
        """
        analyzer = FileAnalyzer(get_extensions(['nd']))

        functions = analyzer.analyze_source_code('cache.kt', source).function_list

        self.assertEqual([('refresh', depth), ('after', 1)],
                         [(f.name, f.max_nesting_depth) for f in functions])


class TestCppNestingDepth(unittest.TestCase):

    def test_braceless_loops_in_php_and_solidity(self):
        php = "<?php function adjust($x) { if ($x > 0) do $x++; while ($x < 3); }"
        sol = """contract Meter {
            function adjust(int x) public { if (x > 0) do x++; while (x < 3); }
        }"""
        for filename, code in (('meter.php', php), ('meter.sol', sol)):
            with self.subTest(filename=filename):
                analyzer = FileAnalyzer(get_extensions([NestDepth()]))

                functions = analyzer.analyze_source_code(filename, code).function_list

                self.assertEqual([2], [f.max_nesting_depth for f in functions])

    def test_do_while_keeps_the_depth_of_a_braceless_if(self):
        for suffix in ('c', 'cpp', 'java', 'cs', 'dart'):
            for body in ('value++;', '{ value++; }'):
                with self.subTest(suffix=suffix, body=body):
                    source = f"""
                    void advance(int value, int limit) {{
                        if (limit > 0) do {body} while (value < limit);
                    }}
                    void done() {{}}
                    """
                    if suffix in ('java', 'cs'):
                        source = 'class Meter {' + source + '}'
                    analyzer = FileAnalyzer(get_extensions([NestDepth()]))

                    functions = analyzer.analyze_source_code('Meter.' + suffix, source).function_list

                    self.assertEqual([(2, 2, 4), (0, 5, 5)],
                                     [(f.max_nesting_depth, f.start_line, f.end_line) for f in functions])

    def test_do_while_keeps_the_if_depth_with_lookahead_after_nd(self):
        def lookahead(tokens, reader):
            held = None
            for token in tokens:
                if held is not None:
                    yield held
                held = token
            if held is not None:
                yield held

        analyzer = FileAnalyzer(get_extensions([NestDepth(), lookahead]))
        source = """
        void advance(int value, int limit) {
            if (limit > 0) do value++; while (value < limit);
        }
        void done(void) {}
        """

        functions = analyzer.analyze_source_code('meter.c', source).function_list

        self.assertEqual([('advance', 2), ('done', 0)],
                         [(f.name, f.max_nesting_depth) for f in functions])

    def test_while_as_an_if_body_does_not_close_the_do(self):
        functions = get_cpp_with_nestdepth("""
        void advance(int value, int limit) {
            do
                if (limit > 0) while (value < 0) value++;
            while (++value < limit);
        }
        """)
        self.assertEqual(2, functions[0].max_nesting_depth)

    def test_while_after_a_statement_in_a_nested_block_does_not_close_the_do(self):
        functions = get_cpp_with_nestdepth("""
        void advance(int value, int limit) {
            do
                if (value < limit) {
                    value++;
                    while (value < 0) value++;
                }
            while (value < limit);
        }
        """)
        self.assertEqual(2, functions[0].max_nesting_depth)

    def test_while_inside_a_do_block_does_not_close_the_do(self):
        functions = get_cpp_with_nestdepth("""
        void advance(int value, int limit) {
            if (limit > 0) do {
                while (value < 0) value++;
                value++;
            } while (value < (limit > 10 ? 10 : limit));
        }
        """)
        self.assertEqual(3, functions[0].max_nesting_depth)

    def test_one_function_with_no_nd_condition(self):
        result = get_cpp_with_nestdepth("int fun(){}")
        self.assertEqual(0, result[0].max_nesting_depth)

    def test_one_function_with_one_nd_condition(self):
        result = get_cpp_with_nestdepth("int fun(){if(a){xx;}}")
        self.assertEqual(1, result[0].max_nesting_depth)

    def test_one_function_with_one_nd_condition_no_curly_bracket(self):
        result = get_cpp_with_nestdepth("int fun(){if(a) xx;}")
        self.assertEqual(1, result[0].max_nesting_depth)

    def test_one_function_nd_with_else(self):
        result = get_cpp_with_nestdepth("int fun(){if(a)xx;else b;}")
        self.assertEqual(1, result[0].max_nesting_depth)

    def test_one_function_nd_with_else_and_curly_bracket(self):
        result = get_cpp_with_nestdepth("int fun(){if(a){xx;}else b;}")
        self.assertEqual(1, result[0].max_nesting_depth)

    def test_one_function_nd_with_question_mark(self):
        result = get_cpp_with_nestdepth("int fun(){return (a)?b:c;}")
        self.assertEqual(1, result[0].max_nesting_depth)

    def test_default_parameter_short_name_is_not_a_structure(self):
        functions = get_cpp_with_nestdepth("""
        int resolvePort(int supplied, int def) {
            return supplied > 0 ? supplied : def;
        }
        """)
        self.assertEqual(1, functions[0].max_nesting_depth)

    def test_one_function_nd_with_forever_loop(self):
        result = get_cpp_with_nestdepth("int fun(){for(;;){dosomething();}}")
        self.assertEqual(1, result[0].max_nesting_depth)

    def test_one_function_nd_with_else_if(self):
        result = get_cpp_with_nestdepth("int fun(){if(a)b;else if (c) d;}")
        self.assertEqual(1, result[0].max_nesting_depth)

    def test_one_function_nd_with_else_if_chain(self):
        """Issue #418: else if chains should not increase nesting depth"""
        result = get_cpp_with_nestdepth(
            "int fun(){if(a){}else if(b){}else if(c){}}")
        self.assertEqual(1, result[0].max_nesting_depth)

    def test_two_function_nd_with_non_r_value_ref_in_body(self):
        result = get_cpp_with_nestdepth("""
        x c() {
          if (a && b) {
          }
        }
        x a() {
          inputs = c;
        }
        """)
        self.assertEqual(0, result[1].max_nesting_depth)

    def test_one_function_nd_with_nested_loop_statement_plus_curly_brackets(self):
        result = get_cpp_with_nestdepth("""
        x c() {
          if (a ? b : c) {
            if( a != 0 ){
                a = b;
            }
          }
        }
        x a() {
          if (a ? b : c){
            if( a != 0 )
                a = b;
          }
        }
        """)
        self.assertEqual(3, result[0].max_nesting_depth)

    def test_one_function_nd_with_nested_loop_statement_minus_curly_brackets(self):
        result = get_cpp_with_nestdepth("""
        x c() {
          if (a ? b : c) {
            if( a != 0 ){
                a = b;
            }
          }
        }
        x a() {
          if (a ? b : c){
            if( a != 0 )
                a = b;
          }
        }
        """)
        self.assertEqual(3, result[0].max_nesting_depth)

    def test_one_function_nd_with_nested_loop_statement_mixed_curly_brackets(self):
        result = get_cpp_with_nestdepth("""
        x c() {
          if (a ? b : c) {
            if(a != 0){
                a = b;
            }
          }
          if (a ? b : c){
            if(a != 0)
                a = b;
          }
        }
        """)
        self.assertEqual(3, result[0].max_nesting_depth)

    def test_one_function_nd_ignoring_explicit_forever_loop(self):
        result = get_cpp_with_nestdepth("""
        x a() {
          for(;;) {  // <-- explicit forever loop
            if(a != 0){
                a = b;
            }
          }
        }
        x b() {
          while(1) {
            if(a != 0){
                a = b;
            }
          }
        }
        x c() {
          while(true) {
            if(a != 0){
                a = b;
            }
          }
        }
        """)
        self.assertEqual(2, result[0].max_nesting_depth)
        self.assertEqual(2, result[1].max_nesting_depth)
        self.assertEqual(2, result[2].max_nesting_depth)

    def test_one_function_nd_with_addl_statement_in_if(self):
        result = get_cpp_with_nestdepth("""
        int fun() {
            if(a) {
                b;
                if (c) {
                    d;
                }
            }
        }""")
        self.assertEqual(2, result[0].max_nesting_depth)

    def test_sibling_braceless_ifs_do_not_nest(self):
        """Issue #573: consecutive braceless ifs are siblings, not nested"""
        result = get_cpp_with_nestdepth("""
        int braceless(int a, int b, int c, int d) {
          if (a) f(1);
          if (b) f(2);
          if (c) f(3);
          if (d) f(4);
          return 0;
        }
        """)
        self.assertEqual(1, result[0].max_nesting_depth)

    def test_sibling_braceless_ifs_inside_a_loop(self):
        result = get_cpp_with_nestdepth("""
        void f(int b) {
          for (;;) { if (b) g(); if (b) g(); if (b) g(); }
        }
        """)
        self.assertEqual(2, result[0].max_nesting_depth)


class TestPHPNestingDepth(unittest.TestCase):

    def test_alternate_branch_keeps_its_level(self):
        for first_body in ("{ return 0; }", "return 0;"):
            with self.subTest(first_body=first_body):
                source = f"""<?php
                function deliveryFee($trial, $discount, $active) {{
                    if ($trial) {first_body}
                    elseif ($discount) {{
                        if ($active) {{ return 2; }}
                    }}
                    return 1;
                }}
                """
                analyzer = FileAnalyzer(get_extensions(['nd']))
                function, = analyzer.analyze_source_code('delivery.php', source).function_list
                self.assertEqual(2, function.max_nesting_depth)

    def test_elseif_branch_accepts_php_keyword_casing(self):
        for keyword in ("ELSEIF", "eLsEiF"):
            with self.subTest(keyword=keyword):
                source = f"""<?php
                function deliveryFee($trial, $discount, $active) {{
                    if ($trial) {{ return 0; }}
                    {keyword} ($discount) {{
                        if ($active) {{ return 2; }}
                    }}
                    return 1;
                }}
                """
                analyzer = FileAnalyzer(get_extensions(['nd']))
                function, = analyzer.analyze_source_code('delivery.php', source).function_list
                self.assertEqual(2, function.max_nesting_depth)

    def test_cased_elseif_member_and_named_argument(self):
        source = """<?php
        function choose($pricing) {
            return $pricing->ELSEIF(discount(eLsEiF: true));
        }
        """
        analyzer = FileAnalyzer(get_extensions(['nd']))
        function, = analyzer.analyze_source_code('delivery.php', source).function_list
        self.assertEqual(0, function.max_nesting_depth)


class TestPerlNestingDepth(unittest.TestCase):

    def test_nested_if_in_elsif_branch(self):
        source = """sub delivery_fee {
            my ($trial, $discount, $active) = @_;
            if ($trial) { return 0; }
            elsif ($discount) {
                if ($active) { return 2; }
            }
            return 1;
        }
        sub fallback { return $_[0]->elsif(); }
        """
        analyzer = FileAnalyzer(get_extensions(['nd']))

        functions = analyzer.analyze_source_code('delivery.pl', source).function_list

        self.assertEqual([('delivery_fee', 2), ('fallback', 0)],
                         [(f.name, f.max_nesting_depth) for f in functions])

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

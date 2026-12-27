import contextlib
import io
import os
from tempfile import TemporaryDirectory

import lizard
from .testReaderNestedStructures import NestedStructuresTest


class TestRustNestedStructures(NestedStructuresTest):

    def test_rust_match_is_a_structure_and_its_arms_are_not(self):
        result = self.nested_structures('a.rs', """
        fn name(x: i32) -> &'static str {
            match x {
                1 => "one",
                2 | 3 => "few",
                _ => "many",
            }
        }
        """)
        self.assertEqual([('name', 1)], result)

    def test_rust_loop_is_a_structure(self):
        result = self.nested_structures('a.rs', """
        fn count(n: i32) -> i32 {
            let mut total = 0;
            'outer: loop {
                for i in 0..n {
                    if total > 100 {
                        break 'outer;
                    }
                    total += i + 1;
                }
            }
            total
        }
        """)
        self.assertEqual([('count', 3)], result)

    def test_rust_structure_inside_a_match_arm(self):
        result = self.nested_structures('a.rs', """
        fn pick(x: Option<i32>) -> i32 {
            match x {
                Some(v) => {
                    if v > 0 { v } else { 0 }
                }
                None => 0,
            }
        }
        """)
        self.assertEqual([('pick', 2)], result)

    def test_rust_with_call_is_not_a_structure(self):
        result = self.nested_structures('a.rs', """
        fn scoped(path: &str) -> usize {
            with(path, |file| file.len())
        }
        """)
        self.assertEqual([('scoped', 0)], result)

    def test_for_in_a_trait_implementation_header_is_not_in_its_methods(self):
        result = self.nested_structures('a.rs', """
        impl Shape for Tile { fn area(&self, x: bool) { if x {} } }
        """)
        self.assertEqual([('area', 1)], result)

    def test_for_in_a_lifetime_bound_is_not_in_the_function_body(self):
        result = self.nested_structures('a.rs', """
        fn visit<F>(f: F, x: bool) where F: for<'a> Fn(&'a str) { if x {} }
        """)
        self.assertEqual([('visit', 1)], result)


class TestRustLocalFunctionNestedStructures(NestedStructuresTest):
    """A local function and its enclosing function count their own structures."""

    LOOP = """
    pub fn outer() {
        loop {
            fn inner(x: bool) { if x {} }
            inner(true);
            break;
        }
    }
    """
    NEXT = "pub fn next(x: bool) { if x {} }"

    def test_function_declared_in_a_loop(self):
        self.assertEqual([('inner', 1), ('outer', 1), ('next', 1)],
                         self.nested_structures('a.rs', self.LOOP + self.NEXT))

    def test_function_declared_above_a_loop(self):
        self.assertEqual([('inner', 1), ('outer', 1), ('next', 1)],
                         self.nested_structures('a.rs', """
        pub fn outer() {
            fn inner(x: bool) { if x {} }
            loop {
                inner(true);
                break;
            }
        }
        """ + self.NEXT))

    def test_function_declared_in_a_match_arm(self):
        self.assertEqual([('inner', 1), ('outer', 1), ('next', 1)],
                         self.nested_structures('a.rs', """
        pub fn outer() {
            match true { _ => { fn inner(x: bool) { if x {} } inner(true); } }
        }
        """ + self.NEXT))

    def test_enclosing_loop_is_still_active_after_a_local_function(self):
        source = self.LOOP.replace("inner(true);", "if true { inner(true); }")
        self.assertEqual([('inner', 1), ('outer', 2), ('next', 1)],
                         self.nested_structures('a.rs', source + self.NEXT))

    def test_method_of_a_local_type(self):
        self.assertEqual([('area', 1), ('outer', 2)],
                         self.nested_structures('a.rs', """
        fn outer() {
            loop {
                struct Tile;
                impl Tile { fn area(&self, x: bool) { if x {} } }
                if true { break; }
            }
        }
        """))

    def test_block_in_the_signature_of_a_local_function(self):
        self.assertEqual([('inner', 1), ('outer', 2)],
                         self.nested_structures('a.rs', """
        fn outer() {
            loop {
                fn inner(x: [bool; { 1 }]) -> [u8; { 2 }] { if x[0] {} [0; 2] }
                if true { break; }
            }
        }
        """))

    def test_function_type_is_not_a_local_function(self):
        self.assertEqual([('outer', 2)], self.nested_structures('a.rs', """
        fn outer(x: bool) {
            loop {
                let check: fn(bool) -> bool = negate;
                if check(x) { break; }
            }
        }
        """))

    def test_files_after_a_file_that_ends_after_a_local_function(self):
        cut = self.LOOP[:self.LOOP.index("inner(true);")]
        self.assertEqual([('inner', 1)], self.nested_structures('cut.rs', cut))
        self.assertEqual([('next', 1)], self.nested_structures('b.rs', self.NEXT))
        self.assertEqual([('pick', 1)], self.nested_structures(
            'c.cpp', "int pick(int a) { switch (a) { case 1: return 1; } }"))

    def test_impl_for_outside_a_function_is_not_a_structure(self):
        analyzer = lizard.FileAnalyzer(lizard.get_extensions(['ns', 'outside']))
        functions = analyzer.analyze_source_code(
            'a.rs', "struct A; trait B {} impl B for A {}").function_list
        self.assertEqual([0], [f.max_nested_structures for f in functions])

    def test_warnings_on_the_command_line(self):
        nested = self.LOOP.replace("inner(true);", "if true { inner(true); }")
        self.assertEqual((0, []), self.warnings(self.LOOP + self.NEXT))
        self.assertEqual((1, ['outer']), self.warnings(nested + self.NEXT))

    @staticmethod
    def warnings(source):
        """The exit code and the names of the functions with a warning."""
        output = io.StringIO()
        with TemporaryDirectory() as directory:
            path = os.path.join(directory, 'local.rs')
            with open(path, 'w') as rust_file:
                rust_file.write(source)
            with contextlib.redirect_stdout(output):
                code = lizard.main(['lizard', '-ENS', '--NS', '1', '-w', path])
        return code, [line.split(' warning: ')[1].split()[0]
                      for line in output.getvalue().splitlines()]

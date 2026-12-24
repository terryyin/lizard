import unittest

from lizard import FileAnalyzer, get_extensions


def nested_structures_and_depth(code):
    return [(f.max_nested_structures, f.max_nesting_depth)
            for f in FileAnalyzer(get_extensions(["ns", "nd"])).analyze_source_code(
                "a.kt", code).function_list]


class TestKotlinExpressionNesting(unittest.TestCase):

    def test_nested_structures_and_depth_end_with_the_expression_body(self):
        expression = nested_structures_and_depth('''
fun a(ready: Boolean) = if (ready) 1 else 2
fun b(ready: Boolean) = if (ready) 1 else 2
fun c(ready: Boolean) = if (ready) 1 else 2
        ''')
        block = nested_structures_and_depth('''
fun a(ready: Boolean): Int { return if (ready) 1 else 2 }
fun b(ready: Boolean): Int { return if (ready) 1 else 2 }
fun c(ready: Boolean): Int { return if (ready) 1 else 2 }
        ''')
        self.assertEqual(block, expression)

    def test_expression_body_that_ends_in_brackets_does_not_end_the_statement(self):
        expression = nested_structures_and_depth('''
fun f(x: Boolean, xs: Map<() -> Int, Int>) {
    if (x) xs[fun() = 1] ?: if (x) 2 else 3
}
        ''')
        value = nested_structures_and_depth('''
fun f(x: Boolean, xs: Map<() -> Int, Int>) {
    if (x) xs[one] ?: if (x) 2 else 3
}
        ''')
        self.assertEqual([(0, 0)] + value, expression)

    def test_expression_body_that_ends_at_a_bracket_on_the_next_line_does_not_end_the_statement(self):
        expression = nested_structures_and_depth('''
fun select(ready: Boolean, cache: Cache, key: Int): Int {
    return if (ready) cache[
        fun() = key
    ] ?: if (key < 0) 0 else 1
    else 2
}
        ''')
        value = nested_structures_and_depth('''
fun select(ready: Boolean, cache: Cache, key: Int): Int {
    return if (ready) cache[
        key
    ] ?: if (key < 0) 0 else 1
    else 2
}
        ''')
        self.assertEqual([(0, 0)] + value, expression)

    def test_when_arm_does_not_inherit_the_anonymous_condition_depth(self):
        for separator in (" ", "\n            "):
            with self.subTest(separator=separator):
                code = """
fun classify(candidate: Any, n: Int): Int {
    return when (candidate) {
        fun(k: Int) = if (k < n) 1 else 2BREAK-> if (n > 0) { if (n > 1) 1 else 2 } else 0
        else -> 0
    }
}
""".replace("BREAK", separator)
                functions = FileAnalyzer(get_extensions(["ns"])).analyze_source_code(
                    "case.kt", code).function_list
                self.assertEqual([("", 1), ("classify", 2)],
                                 [(f.name, f.max_nested_structures) for f in functions])

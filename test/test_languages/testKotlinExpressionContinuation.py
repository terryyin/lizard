import unittest

from .kotlin_helpers import function_range_and_ccn, get_kotlin_function_list


class TestKotlinExpressionContinuation(unittest.TestCase):

    def test_expression_continues_on_the_next_line(self):
        result = get_kotlin_function_list('''
fun elvis(x: String?) = x
    ?.trim()
    ?: ""
fun both(a: Boolean, b: Boolean) = a &&
    b
fun either(a: Boolean, b: Boolean) = a
    || b
fun cast(x: Any) = x
    as String
fun choose(c: Boolean) = if (c)
    1
else
    2
fun attempt() = try {
    parse()
} catch (e: Exception) {
    null
} finally {
    close()
}
fun mapped(xs: List<Int>) = xs
    .map { it * 2 }
fun after() { }
        ''')
        self.assertEqual(
            [("elvis", 2, 4, 2), ("both", 5, 6, 2), ("either", 7, 8, 2),
             ("cast", 9, 10, 1), ("choose", 11, 14, 2), ("attempt", 15, 21, 2),
             ("mapped", 22, 23, 1), ("after", 24, 24, 1)],
            [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity)
             for f in result],
        )

    def test_line_break_inside_expression_headers(self):
        result = get_kotlin_function_list('''\
fun conditional(ready: Boolean) = if
    (ready) 1 else 0

fun mapping(ready: Boolean) = when
    (ready) {
        true -> 1
        else -> 0
    }

fun read(enabled: Boolean) = try { error("disabled") } catch
    (error: IllegalStateException) { if (enabled) 1 else 0 }

fun job(): Runnable = object
    : Runnable { override fun run() { println("ready") } }
        ''')
        self.assertEqual(
            [("conditional", 1, 2, 2), ("mapping", 4, 8, 2), ("read", 10, 11, 3),
             ("run", 14, 14, 1), ("job", 13, 14, 1)],
            function_range_and_ccn(result),
        )

    def test_expression_continues_after_an_infix_function_at_the_end_of_a_line(self):
        result = get_kotlin_function_list('''
private fun flags(isFinal: Boolean): Int =
    ACC_PUBLIC or
            (if (isFinal) ACC_FINAL else 0) or
            ACC_SUPER
fun upTo(n: Int) = 0 until
    n
fun touch(ready: Boolean) = if (ready) counter
fun pair(a: Int) = a.let { it } to
    a
fun after() {}
        ''')
        self.assertEqual(
            [("flags", 2, 5, 2), ("upTo", 6, 7, 1), ("touch", 8, 8, 2),
             ("pair", 9, 10, 1), ("after", 11, 11, 1)],
            [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity)
             for f in result],
        )

    def test_greater_than_at_the_end_of_a_line(self):
        result = get_kotlin_function_list('''
fun bigger(a: Int, b: Int) = a >
    b && b > 0
fun cast(x: Any) = x as Map<String, List<Int>>
fun empty() = emptyList<
    String
>()
fun after() {}
        ''')
        self.assertEqual(
            [("bigger", 2, 3, 2), ("cast", 4, 4, 1), ("empty", 5, 7, 1),
             ("after", 8, 8, 1)],
            [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity)
             for f in result],
        )

    def test_expression_continues_after_an_infix_call_after_a_not_null_assertion(self):
        result = get_kotlin_function_list('''
fun f(xs: List<String?>) = xs[0]!! to
    (if (true) "a" else "b")
fun after() {}
        ''')
        self.assertEqual([("f", 2, 3, 2), ("after", 4, 4, 1)], function_range_and_ccn(result))

    def test_a_comparison_is_not_a_type_argument_list(self):
        result = get_kotlin_function_list('''
fun f(a: Int, b: Int) = a < b || b >
    a && a != 0
fun after() {}
        ''')
        self.assertEqual([("f", 2, 3, 3), ("after", 4, 4, 1)], function_range_and_ccn(result))

    def test_lambda_on_the_line_after_a_call_is_part_of_the_expression_body(self):
        result = get_kotlin_function_list('''
fun total(xs: List<Int>) = xs.fold(0)
{ sum, x -> if (x > 0) sum + x else sum }
        ''')
        self.assertEqual([("total", 2, 3, 2)], function_range_and_ccn(result))

    def test_cast_does_not_take_a_lambda_on_the_next_line(self):
        result = get_kotlin_function_list('''\
fun register(values: Any) {
    fun snapshot() = values as List<String?>
    { println(snapshot()) }
}
        ''')
        self.assertEqual([("snapshot", 2, 2, 1), ("register", 1, 4, 1)], function_range_and_ccn(result))

    def test_cast_to_parenthesized_type_does_not_take_next_lambda(self):
        result = get_kotlin_function_list('''\
fun handler(enabled: Boolean, callback: Any): () -> Unit = run {
    @Suppress("UNCHECKED_CAST")
    fun snapshot() = callback as (() -> Unit)
    { if (enabled) snapshot()() }
}
        ''')
        self.assertEqual(
            [("snapshot", 3, 3, 1), ("handler", 1, 5, 2)],
            function_range_and_ccn(result),
        )

    def test_lambda_on_the_line_after_a_complete_expression_body_is_not_part_of_it(self):
        result = get_kotlin_function_list('''
fun makeCounter(enabled: Boolean): () -> Int = run {
    var count = 0
    fun next() = ++count
    { if (enabled) next() else count }
}
        ''')
        self.assertEqual([("next", 4, 4, 1), ("makeCounter", 2, 6, 2)], function_range_and_ccn(result))

    def test_generic_call_with_trailing_lambda_on_the_next_line(self):
        result = get_kotlin_function_list('''\
fun items(size: Int) = run<List<Int>>
    {
        fun capacity() = if (size < 0) 0 else size
        List(capacity()) { it }
    }
val empty = items(0)
        ''')
        self.assertEqual([("capacity", 3, 3, 2), ("items", 1, 5, 1)], function_range_and_ccn(result))

    def test_nullable_generic_call_with_trailing_lambda_on_the_next_line(self):
        result = get_kotlin_function_list('''\
fun firstOrNull(names: List<String>, enabled: Boolean) = run<String?>
    {
        fun sorted() = names.sorted()
        if (enabled) sorted().firstOrNull() else null
    }
        ''')
        self.assertEqual([("sorted", 3, 3, 1), ("firstOrNull", 1, 5, 2)], function_range_and_ccn(result))

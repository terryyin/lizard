import unittest

from .kotlin_helpers import function_range_and_ccn, get_kotlin_function_list


class TestKotlinExpressionDelimiters(unittest.TestCase):

    def test_expression_body_ends_before_a_closing_bracket_or_a_semicolon(self):
        result = get_kotlin_function_list('''
class Point(val x: Int) { fun double() = x * 2 }
fun register(bus: Bus) {
    bus.listen(fun(event: Event) = event.id > 0)
}
fun first() = 1; fun second() = 2
        ''')
        self.assertEqual(
            [("double", 2, 2, 1, 8), ("", 4, 4, 1, 12), ("register", 3, 5, 1, 15),
             ("first", 6, 6, 1, 6), ("second", 6, 6, 1, 6)],
            [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity, f.token_count)
             for f in result],
        )

    def test_expression_body_ends_before_a_comma_that_it_did_not_open(self):
        result = get_kotlin_function_list('''
fun handlers() = register(
    fun(x: Int) = x > 0 && x != 10,
    Priority.HIGH
)
fun typed() = mapOf<String, Int>()
fun after() {}
        ''')
        self.assertEqual(
            [("", 3, 3, 2), ("handlers", 2, 5, 1), ("typed", 6, 6, 1),
             ("after", 7, 7, 1)],
            [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity)
             for f in result],
        )

    def test_expression_body_of_a_named_function_goes_on_after_a_comma_in_a_string_template(self):
        result = get_kotlin_function_list('''
fun label() = "${if (a) ", b" else ""}" + (if (c) "x" else "y")
fun after() {}
        ''')
        self.assertEqual(
            [("label", 2, 2, 2), ("after", 3, 3, 1)],
            [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity) for f in result],
        )

    def test_anonymous_function_body_ends_before_the_else_of_an_if_around_it(self):
        result = get_kotlin_function_list('''
fun select(strict: Boolean): (Int) -> Boolean =
    if (strict) fun(n: Int) = n > 0 else
        fun(n: Int) = n >= 0
        ''')
        self.assertEqual([("", 3, 3, 1), ("", 4, 4, 1), ("select", 2, 4, 2)], function_range_and_ccn(result))

    def test_expression_body_ends_after_a_not_null_assertion(self):
        result = get_kotlin_function_list('''
class MatchGroups(private val match: Match) {
    val first: String get() = match[0]!!
    fun next(): Match? = match.next()
}
        ''')
        self.assertEqual(
            [("get", 3, 3), ("next", 4, 4)],
            [(f.name, f.start_line, f.end_line) for f in result],
        )

    def test_expression_body_ends_after_nested_type_arguments_with_a_nullable_type(self):
        result = get_kotlin_function_list('''
fun decode(value: Any) = value as? List<Pair<String, Int?>>
fun fallback() {}
        ''')
        self.assertEqual([("decode", 2, 2, 1), ("fallback", 3, 3, 1)], function_range_and_ccn(result))

    def test_expression_body_ends_after_type_arguments_with_a_package_name(self):
        result = get_kotlin_function_list('''
class Decoder {
    fun decode(value: Any) = value as? List<java.time.Instant>
    val batchSize = if (System.getenv("CI") != null) 10 else 100
}
        ''')
        self.assertEqual([("decode", 3, 3, 1)], function_range_and_ccn(result))

    def test_anonymous_when_case_counts_the_arm_in_the_caller(self):
        result = get_kotlin_function_list("""
fun classify(candidate: (Int) -> Boolean): Boolean {
    return when (candidate) {
        fun(n: Int) = n < 0 -> true
        else -> false
    }
}
""")
        self.assertEqual([("", 4, 4, 1), ("classify", 2, 7, 2)], function_range_and_ccn(result))

    def test_function_type_arrows_stay_inside_anonymous_when_cases(self):
        return_types = (
            "(Int) -> Boolean", "List<(Int) -> Boolean>",
            "(Int) -> (Long) -> Boolean", "suspend (Int) -> Boolean",
        )
        for return_type in return_types:
            with self.subTest(return_type=return_type):
                result = get_kotlin_function_list(f"""
fun classify(candidate: () -> ({return_type}), value: Any): Boolean {{
    return when (candidate) {{
        fun() = value as {return_type} -> true
        else -> false
    }}
}}
""")
                self.assertEqual([("", 4, 4, 1), ("classify", 2, 7, 2)], function_range_and_ccn(result))

    def test_annotated_function_type_arrow_stays_inside_an_anonymous_argument(self):
        result = get_kotlin_function_list("""
fun register(screens: List<Any>, ready: Boolean) {
    screens.map(fun(screen: Any) = screen as? @Composable () -> Unit ?: Empty)
    if (ready) screens.clear()
}
""")
        self.assertEqual([("", 3, 3, 2), ("register", 2, 5, 2)], function_range_and_ccn(result))

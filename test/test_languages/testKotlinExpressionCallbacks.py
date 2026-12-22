import unittest

from .kotlin_helpers import function_range_and_ccn, get_kotlin_function_list


class TestKotlinExpressionCallbacks(unittest.TestCase):

    def test_anonymous_function_body_with_a_comparison_ends_at_a_comma(self):
        result = get_kotlin_function_list('''
fun f() {
    consume(fun(a: Int) = a < 0,
        if (true) 1 else 0)
}
        ''')
        self.assertEqual([("", 3, 3, 1), ("f", 2, 5, 2)], function_range_and_ccn(result))

    def test_anonymous_function_body_with_a_comparison_to_a_name_ends_at_a_comma(self):
        result = get_kotlin_function_list('''
fun choose(limit: Int, strict: Boolean): Pair<(Int) -> Boolean, Int> {
    return Pair(fun(value: Int) = value < limit, if (strict) limit else 0)
}
        ''')
        self.assertEqual([("", 3, 3, 1), ("choose", 2, 4, 2)], function_range_and_ccn(result))

    def test_uppercase_comparison_keeps_the_following_argument_in_the_caller(self):
        for next_argument in ("if (flag) 1 else 0", "run { if (flag) 1 else 0 }"):
            with self.subTest(next_argument=next_argument):
                result = get_kotlin_function_list(f'''\
private const val LIMIT = 4
fun classify(flag: Boolean) = Pair(fun(n: Int) = n < LIMIT, {next_argument})
                ''')
                self.assertEqual([("", 2, 2, 1), ("classify", 2, 2, 2)], function_range_and_ccn(result))

    def test_call_or_index_in_the_next_argument_is_not_a_type(self):
        for operand in ("kotlin.math.abs(value)", "(listOf(value)[0])"):
            with self.subTest(operand=operand):
                result = get_kotlin_function_list(f'''\
private const val LIMIT = 4
fun classify(flag: Boolean, value: Int) = Pair(
    fun(n: Int) = n < LIMIT,
    {operand} > (if (flag) 1 else 0),
)
                ''')
                self.assertEqual([("", 3, 3, 1), ("classify", 2, 5, 2)], function_range_and_ccn(result))

    def test_function_type_in_a_generic_call_keeps_the_next_argument_in_the_caller(self):
        result = get_kotlin_function_list('''\
fun handlers(flag: Boolean) = Pair(
    fun() = emptyMap<String, (Int) -> Int>(),
    if (flag) 1 else 0,
)
        ''')
        self.assertEqual([("", 2, 2, 1), ("handlers", 1, 4, 2)], function_range_and_ccn(result))
        self.assertEqual([16, 21], [function.token_count for function in result])

    def test_callback_returns_a_map_with_function_keys(self):
        result = get_kotlin_function_list('''\
fun handlers(flag: Boolean) = Pair(
    fun() = emptyMap<(Int) -> Int, String>(),
    if (flag) 1 else 0,
)
        ''')
        self.assertEqual([("", 2, 2, 1), ("handlers", 1, 4, 2)], function_range_and_ccn(result))
        self.assertEqual([16, 21], [function.token_count for function in result])

    def test_split_generic_call_keeps_the_callback_open_after_the_inner_comma(self):
        result = get_kotlin_function_list('''\
fun handlers(flag: Boolean) = Pair(
    fun() = emptyMap<String,
        (Int) -> Int>(),
    if (flag) 1 else 0,
)
        ''')
        self.assertEqual([("", 2, 3, 1), ("handlers", 1, 5, 2)], function_range_and_ccn(result))

import unittest

from .kotlin_helpers import function_range_and_ccn, get_kotlin_function_list


class TestKotlinExpressionAnnotations(unittest.TestCase):

    def test_labelled_trailing_lambda_on_the_next_line(self):
        result = get_kotlin_function_list('''\
fun total(values: List<Int>) = values.fold(0)
    add@{ sum, item ->
        if (item < 0) return@add sum
        sum + item
    }
        ''')
        self.assertEqual([("total", 1, 5, 2)], function_range_and_ccn(result))

    def test_annotation_before_a_trailing_lambda_or_a_new_function(self):
        result = get_kotlin_function_list('''\
fun accumulate(values: List<Int>) = values.fold(0)
    @kotlin.Suppress("UNUSED_PARAMETER") { sum, value ->
        if (value < 0) sum else sum + value
    }

fun count(values: List<Int>) = values.count()

@Deprecated("Use count")
fun countLegacy(values: List<Int>) {
    println(values.count())
}
        ''')
        self.assertEqual(
            [("accumulate", 1, 4, 2), ("count", 6, 6, 1), ("countLegacy", 9, 11, 1)],
            function_range_and_ccn(result),
        )

    def test_grouped_annotations_before_a_labelled_trailing_lambda(self):
        result = get_kotlin_function_list('''\
fun total(values: List<Int>) = values.fold(0)
    @[Suppress("NAME_SHADOWING") OptIn(ExperimentalStdlibApi::class)]
    add@{ sum, item ->
        if (item < 0) return@add sum
        sum + item
    }
        ''')
        self.assertEqual([("total", 1, 6, 2)], function_range_and_ccn(result))

    def test_expression_continues_after_a_line_of_annotations(self):
        result = get_kotlin_function_list('''
inline fun <reified T> emptyArray(): Array<T> =
    @Suppress("UNCHECKED_CAST")
    (arrayOfNulls<T>(0) as Array<T>)
fun <E> get(key: Key<E>): E? =
    @Suppress("UNCHECKED_CAST") @kotlin.Deprecated("x")
    if (key == this.key) this as E else null
fun clamp(value: Int) =
    @[Suppress("UNUSED_PARAMETER")]
    if (value < 0) 0 else value
fun after() {}
        ''')
        self.assertEqual(
            [("emptyArray", 2, 4, 1), ("get", 5, 7, 2), ("clamp", 8, 10, 2), ("after", 11, 11, 1)],
            [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity)
             for f in result],
        )

    def test_expression_continues_after_an_annotation_on_the_line_of_the_equals_sign(self):
        result = get_kotlin_function_list('''
fun <T> unchecked(x: Any): T = @Suppress("UNCHECKED_CAST")
    (x as T)
fun after() {}
        ''')
        self.assertEqual(
            [("unchecked", 2, 3), ("after", 4, 4)],
            [(f.name, f.start_line, f.end_line) for f in result],
        )

    def test_expression_body_ends_after_an_annotated_expression_in_brackets(self):
        result = get_kotlin_function_list('''
fun <T> natural(): Comparator<T> = @Suppress("UNCHECKED_CAST") (Natural as Comparator<T>)
fun after() {}
        ''')
        self.assertEqual(
            [("natural", 2, 2), ("after", 3, 3)],
            [(f.name, f.start_line, f.end_line) for f in result],
        )

    def test_expression_continues_after_annotation_arguments_on_more_than_one_line(self):
        result = get_kotlin_function_list('''
fun f() = @Suppress(
    "X")
    1
fun after() {}
        ''')
        self.assertEqual([("f", 2, 4, 1), ("after", 5, 5, 1)], function_range_and_ccn(result))

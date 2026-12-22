import unittest

from lizard import FileAnalyzer, analyze_file, get_extensions
from lizard_ext.lizardcognitive import LizardExtension as Cognitive

from .kotlin_helpers import function_range_and_ccn, get_kotlin_function_list


CALL_FIXTURE = '''\
class Call {
    fun receive(input: CharSequence): String = input.toString()
    var limit: Int = 0
}

fun Call.tryReceive(type: CharSequence): String? = try {
    receive(type)
} catch (_: IllegalArgumentException) {
    null
}

var Call.visibleLimit: Int
    get() { return limit }
    set(value) { limit = value }
'''


class Test_parser_for_Kotlin_expression_body(unittest.TestCase):

    def test_braced_and_expression_body_functions_are_both_reported(self):
        result = get_kotlin_function_list('''
            fun braced(x: Int): Int {
                if (x > 0) {
                    return x
                }
                return -x
            }
            fun exprBody(x: Int) = if (x > 0) x else -x
            fun exprBodyTyped(x: Int): Int = x + 1
        ''')
        self.assertEqual(["braced", "exprBody", "exprBodyTyped"],
                         [f.name for f in result])
        self.assertEqual([1, 1, 1], [f.parameter_count for f in result])
        self.assertEqual([2, 2, 1],
                         [f.cyclomatic_complexity for f in result])

    def test_expression_body_then_braced_function(self):
        result = get_kotlin_function_list('''
            fun exprBody(x: Int) = x + 1
            fun braced() { }
        ''')
        self.assertEqual(["exprBody", "braced"], [f.name for f in result])

    def test_expression_body_when_complexity(self):
        result = get_kotlin_function_list('''
            fun exprBody(x: Int) = when (x) {
                0, 1 -> 1
                else -> 2
            }
        ''')
        self.assertEqual(1, len(result))
        self.assertEqual("exprBody", result[0].name)
        self.assertEqual(2, result[0].cyclomatic_complexity)

    def test_expression_body_class_reference_is_not_a_new_function(self):
        result = get_kotlin_function_list('''
            fun exprBody() = Foo::class
            fun after() { }
        ''')
        self.assertEqual(["exprBody", "after"], [f.name for f in result])

    def test_expression_body_ends_at_the_end_of_its_line(self):
        result = get_kotlin_function_list('''
class FieldRemapper {
    open val newLambdaInternalName: String
        get() = originalLambdaInternalName!!

    open fun getFieldForInline(node: FieldInsnNode, prefix: StackValue?): StackValue? =
        MethodInliner.findCapturedField(node, this).remapValue

    companion object {
        fun foldName(fieldName: String) =
            CAPTURED_FIELD_FOLD_PREFIX + fieldName
    }
}
        ''')
        self.assertEqual(
            [("get", 4, 4, 1, 5), ("getFieldForInline", 6, 7, 2, 24),
             ("foldName", 10, 11, 2, 11)],
            [(f.name, f.start_line, f.end_line, f.nloc, f.token_count)
             for f in result],
        )

    def test_call_fixture_ends_each_expression_before_the_next_statement(self):
        result = analyze_file.analyze_source_code("a.kt", CALL_FIXTURE).function_list
        self.assertEqual(
            [("receive", 2, 2, 1, 1, 15, ["input"]),
             ("tryReceive", 6, 10, 2, 5, 28, ["type"]),
             ("get", 13, 13, 1, 1, 7, []),
             ("set", 14, 14, 1, 1, 9, [])],
            [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity,
              f.nloc, f.token_count, f.parameters) for f in result],
        )

    def test_when_fixture_followed_by_a_property_ends_at_the_closing_brace(self):
        result = get_kotlin_function_list('''
                fun cases(x: Int) {
                    when (x) {
                        0, 1 -> print("x == 0 or x == 1")
                        else -> print("otherwise")
                    }
                }
                val after = 1
                ''')
        self.assertEqual(
            [("cases", 2, 7, 2)],
            function_range_and_ccn(result),
        )

    def test_expression_body_at_the_end_of_the_file(self):
        result = get_kotlin_function_list('fun last() = 1')
        self.assertEqual([("last", 1, 1)],
                         [(f.name, f.start_line, f.end_line) for f in result])

    def test_local_score_example_keeps_the_if_with_outer(self):
        code = '''\
fun outer() {
    fun score() = 1
    if (ok) return
}
'''
        result = FileAnalyzer(get_extensions([Cognitive()])).analyze_source_code(
            "a.kt", code).function_list
        self.assertEqual(
            [("score", 2, 2, 1, 0), ("outer", 1, 4, 2, 1)],
            [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity,
              f.cognitive_complexity) for f in result],
        )

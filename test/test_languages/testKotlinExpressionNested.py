import unittest

from .kotlin_helpers import function_range_and_ccn, get_kotlin_function_list


class TestKotlinExpressionNested(unittest.TestCase):

    def test_local_function_with_expression_body(self):
        result = get_kotlin_function_list('''
fun outer(xs: List<String>): Int {
    fun score(s: String) = s.length * 2
    if (xs.isEmpty()) return 0
    return xs.sumOf { score(it) }
}
fun after() { }
        ''')
        self.assertEqual(
            [("score", 3, 3, 1), ("outer", 2, 6, 2), ("after", 7, 7, 1)],
            function_range_and_ccn(result),
        )

    def test_functions_in_an_object_expression(self):
        result = get_kotlin_function_list('''
fun analyzeLiveness(method: MethodNode): List<Frame> =
    analyze(method, object : BackwardAnalysisInterpreter<Frame> {
        override fun newFrame(maxLocals: Int) = Frame(maxLocals)
        override fun def(frame: Frame, insn: Node) = defVar(frame, insn)
        override fun use(frame: Frame, insn: Node) =
            useVar(frame, insn)
    })

private fun defVar(frame: Frame, insn: Node) {
    if (insn is VarInsnNode) frame.markDead(insn.index)
}
        ''')
        self.assertEqual(
            [("newFrame", 4, 4), ("def", 5, 5), ("use", 6, 7),
             ("analyzeLiveness", 2, 8), ("defVar", 10, 12)],
            [(f.name, f.start_line, f.end_line) for f in result],
        )

    def test_same_functions_and_complexity_as_a_block_body(self):
        nested = '''suspendCancellableCoroutine { cont ->
        fun finish() { cont.resume(Unit) }
        source.subscribe(object : Observer {
            override fun onComplete() = finish()
            override fun onError(e: Throwable) {
                if (e is CancellationException) cont.cancel() else cont.resumeWithException(e)
            }
        })
        source.onValue(fun(value: Int) = value > 0 && cont.isActive)
    }'''
        block = get_kotlin_function_list(
            "fun await(source: Source): Unit {\n    return " + nested + "\n}\n")
        expression = get_kotlin_function_list(
            "fun await(source: Source): Unit =\n    " + nested + "\n")
        self.assertEqual(
            [("finish", 1), ("onComplete", 1), ("onError", 2), ("", 2), ("await", 1)],
            [(f.name, f.cyclomatic_complexity) for f in block],
        )
        self.assertEqual(
            [(f.name, f.cyclomatic_complexity) for f in block],
            [(f.name, f.cyclomatic_complexity) for f in expression],
        )

    def test_object_expression_with_constructor_arguments_in_an_expression_body(self):
        result = get_kotlin_function_list('''
fun codePoints(text: String): CodePointSequence =
    object : CodePointSequence {
        override fun iterator(): CodePointIterator = object : AbstractIterator(0, text.length) {
            override fun codePointAt(index: Int) = this@codePoints.codePointAt(index)
        }
    }

fun after() {}
        ''')
        self.assertEqual(
            [("codePointAt", 5, 5), ("iterator", 4, 6), ("codePoints", 2, 7), ("after", 9, 9)],
            [(f.name, f.start_line, f.end_line) for f in result],
        )

    def test_object_expression_with_more_than_one_supertype_in_an_expression_body(self):
        result = get_kotlin_function_list('''
fun handler() = object : Base(1), Listener {
    override fun onEvent(e: Int) = e > 0
}
fun after() {}
        ''')
        self.assertEqual(
            [("onEvent", 3, 3, 1), ("handler", 2, 4, 1), ("after", 5, 5, 1)],
            [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity) for f in result],
        )

    def test_expression_body_that_is_an_anonymous_function(self):
        result = get_kotlin_function_list('''
fun f() = fun() =
    1
fun after() {}
        ''')
        self.assertEqual([("", 2, 3, 1), ("f", 2, 3, 1), ("after", 4, 4, 1)], function_range_and_ccn(result))

    def test_anonymous_functions_in_when_branches(self):
        result = get_kotlin_function_list('''
fun f(b: Boolean) = when (b) {
    true -> fun() = 1
    else -> fun() = 2
}
        ''')
        self.assertEqual([("", 3, 3, 1), ("", 4, 4, 1), ("f", 2, 5, 2)], function_range_and_ccn(result))

    def test_object_body_on_the_line_after_its_supertypes_is_part_of_the_expression_body(self):
        result = get_kotlin_function_list('''
fun task(enabled: Boolean) = object : Runnable
{
    override fun run() { if (enabled) println() }
}
        ''')
        self.assertEqual([("run", 4, 4, 2), ("task", 2, 5, 1)], function_range_and_ccn(result))

    def test_infix_call_named_like_an_accessor_in_a_getter(self):
        result = get_kotlin_function_list('''
class A { infix fun set(n: Int) = n }
val n: Int get() = A() set (if (true) 1 else 2)
        ''')
        self.assertEqual([("set", 2, 2, 1), ("get", 3, 3, 2)], function_range_and_ccn(result))

import unittest

from lizard import FileAnalyzer, get_extensions

from .kotlin_helpers import function_range_and_ccn, get_kotlin_function_list


class TestKotlinForgiveness(unittest.TestCase):

    def test_forgiven_abstract_method_does_not_forgive_the_next_function(self):
        result = get_kotlin_function_list('''\
abstract class Process {
    // #lizard forgives
    abstract fun read(): Int
}

fun samplePid(): Int {
    return 1
}
        ''')
        self.assertEqual([("samplePid", 6, 8)],
                         [(f.name, f.start_line, f.end_line) for f in result])

    def test_forgiveness_after_an_abstract_method_applies_to_the_next_method(self):
        result = get_kotlin_function_list('''\
abstract class Process {
    abstract fun read(
        key: String
    )
    // #lizard forgives
    fun cachedPid(): Int { return 1 }
    fun livePid(): Int { return 2 }
}
        ''')
        self.assertEqual(["livePid"], [f.name for f in result])

    def test_abstract_method_preserves_enclosing_function_forgiveness(self):
        for before, inside in (("// #lizard forgives", ""), ("", "// #lizard forgives")):
            with self.subTest(before=before):
                result = get_kotlin_function_list(f'''\
{before}
fun samplePid(): Int {{
    {inside}
    abstract class Process {{
        abstract fun read(): Int
    }}
    return 1
}}
fun livePid(): Int {{ return 2 }}
                ''')
                self.assertEqual(["livePid"], [f.name for f in result])

    def test_directive_between_accessors_forgives_the_following_getter(self):
        result = get_kotlin_function_list('''\
class Process {
    var cachedPid: Int = 1
        private set /* #lizard forgives */ get() = field
    fun samplePid(): Int { return 2 }
}
        ''')
        self.assertEqual([("samplePid", 4, 4)],
                         [(f.name, f.start_line, f.end_line) for f in result])

    def test_leading_forgiveness_after_an_expression_body(self):
        directives = ("// #lizard forgives\n// Review folded this route.",
                      "/* #lizard forgives\n   The route has its own check. */")
        control = FileAnalyzer(get_extensions(["ns"])).analyze_source_code(
            "control.kt", "fun ready(flag: Boolean) = if (flag) 1 else 0"
        ).function_list[0]
        for directive in directives:
            with self.subTest(directive=directive):
                result = FileAnalyzer(get_extensions(["nd", "ns"])).analyze_source_code("a.kt", f'''\
fun ready(flag: Boolean) = if (flag) 1 else 0
{directive}
fun following(flag: Boolean): Int {{ return if (flag) 1 else 0 }}
fun ordinary(flag: Boolean): Int {{ return if (flag) 1 else 0 }}
                ''').function_list
                self.assertEqual(
                    [("ready", 2, 1, control.max_nested_structures),
                     ("ordinary", 2, 1, control.max_nested_structures)],
                    [(f.name, f.cyclomatic_complexity, f.max_nesting_depth,
                      f.max_nested_structures) for f in result],
                )
                self.assertEqual((1, 1), (result[0].start_line, result[0].end_line))

    def test_leading_directive_keeps_the_next_loop_outside_the_first_loop(self):
        result = FileAnalyzer(get_extensions(["nd"])).analyze_source_code("a.kt", """
fun outer(x: Int): Int {
    var sink: (Int) -> Int = { it }
    for (i in 0..x) sink = fun(y: Int) = y
    // #lizard forgives
    fun b(y: Int): Int { return y }
    while (x > 0) { if (x > 1) { return sink(1) } }
    return 0
}
        """).function_list
        self.assertEqual("outer", result[-1].name)
        self.assertEqual(2, result[-1].max_nesting_depth)

    def test_generated_code_stops_analysis_before_the_body_ends(self):
        result = get_kotlin_function_list("""
            fun ready() = 1
            // #lizard forgives GENERATED CODE
            fun following() = 2
        """)
        self.assertEqual([], result)

    def test_leading_forgiveness_respects_the_comment_hook(self):
        def keep_directive_token(tokens, reader):
            normal_comment = reader.get_comment_from_token

            def classify(token):
                if token.startswith("// #lizard"):
                    return None
                return normal_comment(token)

            reader.get_comment_from_token = classify
            yield from tokens

        result = FileAnalyzer(get_extensions([keep_directive_token])).analyze_source_code("a.kt", '''\
fun ready() = 1
// #lizard forgives
fun following() {}
        ''').function_list
        self.assertEqual(["ready", "following"], [f.name for f in result])

    def test_forgiveness_inside_a_continued_expression_body(self):
        result = get_kotlin_function_list('''\
fun component(): Any =
    // #lizard forgives
    object {}
fun ready() = true
        ''')
        self.assertEqual([("ready", 4, 4, 1)], function_range_and_ccn(result))

    def test_trailing_forgiveness_in_an_expression_body(self):
        result = get_kotlin_function_list('''\
fun fallback() = 0 /* #lizard forgives */
fun ready() = true
        ''')
        self.assertEqual([("ready", 2, 2, 1)], function_range_and_ccn(result))

    def test_leading_directive_ends_the_loop_around_an_expression_body(self):
        result = FileAnalyzer(get_extensions(["ns"])).analyze_source_code("a.kt", """
fun outer(x: Int): Int {
    var sink: (Int) -> Int = { it }
    for (i in 0..x) sink = fun(y: Int) = y
    // #lizard forgives
    class Limits {
        fun low() = 1
        fun high(y: Int): Int { return if (y > 0) y else 1 }
    }
    return sink(x)
}
        """).function_list
        self.assertEqual([1], [f.max_nested_structures for f in result if f.name == "high"])

    def test_directive_before_a_statement_stays_with_the_expression_body(self):
        result = get_kotlin_function_list('''\
fun outer(): Int {
    fun ready() = 1
    // #lizard forgives
    return ready()
}
        ''')
        self.assertEqual([("outer", 1, 5, 1)], function_range_and_ccn(result))

    def test_directive_before_a_call_with_a_keyword_name_stays_with_the_expression_body(self):
        for statement in ('get(2)', 'get(route)', 'get("/") { 1 }', 'get()', 'set("a", 1)', 'open(file)',
                          'data.push(1)', 'value = 3', 'init()', 'constructor.call()',
                          'get() { ready() }', 'set(key) { ready() }', 'init { ready() }', 'constructor("key")'):
            with self.subTest(statement=statement):
                result = get_kotlin_function_list(f'''\
fun outer() {{
    fun ready() = 1
    // #lizard forgives
    {statement}
    fun next() = 3
}}
                ''')
                self.assertEqual(["next", "outer"], [f.name for f in result])

    def test_directive_before_a_declaration_with_a_prefix_ends_the_expression_body(self):
        for declaration in ('private fun hidden() = 2', '@Test internal fun hidden() = 2',
                            '@Suppress("A") @Test\n    fun hidden() = 2', 'constructor(x: Int) { }',
                            'init { load() }', 'override suspend fun hidden() { }'):
            with self.subTest(declaration=declaration):
                result = get_kotlin_function_list(f'''\
class Service {{
    fun ready() = 1
    // #lizard forgives
    {declaration}
}}
                ''')
                self.assertEqual(["ready"], [f.name for f in result])

    def test_directive_before_an_accessor_ends_the_expression_body(self):
        for first, second, kept in (("get() = 1", "set(v) { save(v) }", "get"),
                                    ("set(v) = save(v)", "get() = 1", "set"),
                                    ("get() = 1", "private set(v) { save(v) }", "get"),
                                    ("get() = 1", "set(v: Int) { save(v) }", "get"),
                                    ("get() = 1", "private @Inject set(v) { save(v) }", "get")):
            with self.subTest(second=second):
                result = get_kotlin_function_list(f'''\
class Service {{
    var count: Int
        {first}
        // #lizard forgives
        {second}
}}
                ''')
                self.assertEqual([kept], [f.name for f in result])

    def test_directive_before_an_accessor_of_a_local_class_ends_the_expression_body(self):
        result = get_kotlin_function_list('''\
fun build(): Counter {
    class Local : Counter {
        var count: Int
            get() = 1
            // #lizard forgives
            set(v) { save(v) }
        fun next() = 3
    }
    return Local()
}
        ''')
        self.assertEqual(["get", "next", "build"], [f.name for f in result])

    def test_directive_before_a_getter_like_call_in_an_initializer_stays_with_the_expression_body(self):
        for call in ('get("/health") { ready() }', 'get(route) { ready() }', 'get(2)',
                     'get<Audit>("audit").log(ready())', 'get()', 'get { ready() }'):
            with self.subTest(call=call):
                result = get_kotlin_function_list(f'''\
class Router {{
    init {{
        fun ready() = "ok"
        // #lizard forgives
        {call}
        fun next() = "next"
    }}
    fun after() = 1
}}
                ''')
                self.assertEqual(["next", "after"], [f.name for f in result])

    def test_directive_inside_a_string_template_belongs_to_the_code_after_it(self):
        for statement, expected in (
                ('fun grade(score: Int) = if (score >= 60) "pass" else "fail"', [("report", 1, 5), ("after", 6, 6)]),
                ('println(it)', [("after", 6, 6)])):
            with self.subTest(statement=statement):
                result = get_kotlin_function_list(f'''\
fun report(scores: List<Int>) = "Scores: ${{scores.joinToString {{
    // #lizard forgives
    {statement}
    grade(it)
}}}}"
fun after() = 1
                ''')
                self.assertEqual(expected, [(f.name, f.start_line, f.end_line) for f in result])

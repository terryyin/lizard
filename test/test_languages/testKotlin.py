import unittest

from lizard_languages import KotlinReader
from .kotlin_helpers import get_kotlin_function_list


class Test_tokenizing_Kotlin(unittest.TestCase):

    def check_tokens(self, expect, source):
        tokens = list(KotlinReader.generate_tokens(source))
        self.assertEqual(expect, tokens)

    def test_dollar_var(self):
        self.check_tokens(['`a`'], '`a`')

    def test_member_access_keeps_word_suffixes(self):
        self.check_tokens(
            ['send', '(', 'user!!', '.', 'id', ',', ' ', 'item?', '.', 'name', ' ', '?:', ' ', '"none"', ')', '\n'],
            'send(user!!.id, item?.name ?: "none")\n')

    def test_digits_keep_word_suffixes(self):
        self.check_tokens(['1?', '.', 'plus', '(', '2!!', ')'], '1?.plus(2!!)')

    def test_script_shebang_is_one_token(self):
        self.check_tokens(
            ['#!/usr/bin/env kotlin', '\n', 'println', '(', '"Hello"', ')', '\n'],
            '#!/usr/bin/env kotlin\nprintln("Hello")\n')

    def test_custom_pattern_takes_priority_over_parentheses(self):
        tokens = KotlinReader.generate_tokens('load()', r'|\(\)')
        self.assertEqual(['load', '()'], list(tokens))


class TestKotlinParameters(unittest.TestCase):

    def test_callable_reference_after_comment_keeps_expression_token_count(self):
        function, = get_kotlin_function_list('''\
fun bound(): () -> Int {
    val `message label` = """ready
set"""
    return (`message label`
        /* Bind /* the property */ on this value. */ ::length)
}
''')
        self.assertEqual(21, function.token_count)

    def test_multiline_default_keeps_escaped_parameter_names(self):
        functions = get_kotlin_function_list('''\
fun notice(
    `subject  line`: String,
    `retry-count (max), !` /* Maximum attempts. */ : Int,
    message: String = """Try
later""".trimIndent(),
): String {
    return "$message!"
}
''')
        self.assertEqual(
            [("notice", ["subject  line", "retry-count (max), !", "message"], 3)],
            [(f.name, f.parameters, f.parameter_count) for f in functions],
        )

    def test_multiline_annotation_argument_keeps_the_formal_parameter_name(self):
        functions = get_kotlin_function_list('''\
annotation class Note(val text: String)

fun readNotice(
    @Note(text = """First line
second line""") value: Int,
    last: Int,
): Int {
    return value + last
}
''')
        self.assertEqual(
            [("readNotice", ["value", "last"], 2)],
            [(f.name, f.parameters, f.parameter_count) for f in functions],
        )

    def test_named_call_argument_is_not_a_formal_parameter(self):
        functions = get_kotlin_function_list('''\
fun render(title: String, detail: String): String { return "$title: $detail" }

fun readNotice(
    label: String = render(
        title = "Service unavailable",
        detail = """Try again
later.""",
    ),
    retries: Int = 2,
): String {
    return "$label ($retries)"
}
''')
        self.assertEqual(
            [("render", ["title", "detail"], 2), ("readNotice", ["label", "retries"], 2)],
            [(f.name, f.parameters, f.parameter_count) for f in functions],
        )

    def test_multiline_default_keeps_the_name_after_an_annotation(self):
        functions = get_kotlin_function_list('''\
annotation class Description(val text: String)

fun readNotice(
    @Description(text = "Public status") status: String = """Service unavailable
Try again later.""",
    retries: Int = 2,
): String {
    return "$status ($retries)"
}
''')
        self.assertEqual(
            [("readNotice", ["status", "retries"], 2)],
            [(f.name, f.parameters, f.parameter_count) for f in functions],
        )

    def test_multiline_defaults_count_each_declared_parameter_once(self):
        functions = get_kotlin_function_list('''\
annotation class NotePair(val title: String, val detail: String)

fun formatNotice(title: String, detail: String): String { return "$title $detail" }

fun fromCall(
    message: String = formatNotice(
        title = """Connection
failed""",
        detail = "Try later",
    ),
    retries: Int = 2,
): String {
    return "$message ($retries)"
}

fun fromAnnotation(
    @NotePair(title = "Public", detail = "Warning") message: String = """Connection
failed""",
    retries: Int = 2,
): String {
    return "$message ($retries)"
}
''')
        self.assertEqual(
            [("formatNotice", ["title", "detail"], 2),
             ("fromCall", ["message", "retries"], 2),
             ("fromAnnotation", ["message", "retries"], 2)],
            [(f.name, f.parameters, f.parameter_count) for f in functions],
        )

    def test_generic_type_before_multiline_default_keeps_the_formal_name(self):
        functions = get_kotlin_function_list('''\
fun notice(
    messages: Map<String, String> = mapOf("error" to """Connection
failed"""),
    retries: Int = 2,
): String {
    return messages.getValue("error").repeat(retries)
}
''')
        self.assertEqual(
            [("notice", ["messages", "retries"], 2)],
            [(f.name, f.parameters, f.parameter_count) for f in functions],
        )

    def test_parameters_ignore_commas_inside_parentheses(self):
        functions = get_kotlin_function_list('''\
fun applyOffset(
    calculate: (left: Int, right: Int) -> Int,
    offset: Int = maxOf(1, 2),
): Int {
    return calculate(1, 2) + offset
}
''')
        self.assertEqual(
            [("applyOffset", ["calculate", "offset"], 2)],
            [(f.name, f.parameters, f.parameter_count) for f in functions],
        )

    def test_raw_defaults_do_not_change_parameter_depth(self):
        functions = get_kotlin_function_list('''\
fun delimiters(
    prefix: String = """" ( " """,
    suffix: String = """" ) " """,
    count: Int = 0,
): Int {
    return prefix.length + suffix.length + count
}

fun fallback(): Int { return 1 }
''')
        self.assertEqual(
            [("delimiters", ["prefix", "suffix", "count"], 3), ("fallback", [], 0)],
            [(f.name, f.parameters, f.parameter_count) for f in functions],
        )

    def test_nested_comments_do_not_change_parameter_depth(self):
        functions = get_kotlin_function_list('''\
fun retry(
    delay: Int = 2 /* Previous expression /* fallback */ maxOf( */,
    limit: Int = 3 /* Previous expression /* fallback */ 100) */,
    count: Int = 1,
): Int {
    return delay + limit + count
}
''')
        self.assertEqual(
            [("retry", ["delay", "limit", "count"], 3)],
            [(f.name, f.parameters, f.parameter_count) for f in functions],
        )

    def test_escaped_parameter_name_survives_next_line_block_comment(self):
        for comment in ('/* Public label. */', '/* Public /* older label */ label. */'):
            with self.subTest(comment=comment):
                functions = get_kotlin_function_list(f'''\
fun follow(
    `subject line`
    {comment} : String,
    `max attempts`
    // The service allows retries.
    : Int,
    message: String = """Try
later""".trimIndent(),
): String {{
    return "${{`subject line`}}: ${{`max attempts`}}: $message"
}}
''')
                self.assertEqual(
                    [("follow", ["subject line", "max attempts", "message"], 3)],
                    [(f.name, f.parameters, f.parameter_count) for f in functions],
                )

    def test_typed_lambda_default_keeps_its_own_commas(self):
        functions = get_kotlin_function_list('''\
fun applyOffset(
    calculate: (Int, Int) -> Int = { left: Int, right: Int -> left + right },
    offset: Int = 0,
): Int {
    return calculate(1, 2) + offset
}
''')
        self.assertEqual(
            [("applyOffset", ["calculate", "offset"], 2)],
            [(f.name, f.parameters, f.parameter_count) for f in functions],
        )

    def test_generic_arguments_keep_their_commas_and_comparisons_end_the_default(self):
        functions = get_kotlin_function_list('''\
fun format(
    pair: Pair<Int, String> = Pair<Int, String>(1, "active"),
    retry: Boolean = 1 < 2,
    count: Int = maxOf(1, 2),
): String {
    return pair.second.repeat(if (retry) count else 1)
}
''')
        self.assertEqual(
            [("format", ["pair", "retry", "count"], 3)],
            [(f.name, f.parameters, f.parameter_count) for f in functions],
        )

    def test_comparison_default_before_multiline_parameter_annotation(self):
        functions = get_kotlin_function_list('''\
annotation class Tuning(val description: String)

fun retryDelay(
    backoff: Boolean = 3 < 4,
    @Tuning(description = """Request
timeout""") timeout: Int = 1,
): Int {
    return if (backoff) timeout else 0
}
''')
        self.assertEqual(
            [("retryDelay", ["backoff", "timeout"], 2)],
            [(f.name, f.parameters, f.parameter_count) for f in functions],
        )


class Test_parser_for_Kotlin(unittest.TestCase):

    def test_empty(self):
        functions = get_kotlin_function_list("")
        self.assertEqual(0, len(functions))

    def test_no_function(self):
        result = get_kotlin_function_list('''
            for name in names {
                println("Hello, \\(name)!")
            }
                ''')
        self.assertEqual(0, len(result))

    def test_one_function(self):
        result = get_kotlin_function_list('''
            fun sayGoodbye() { }
                ''')
        self.assertEqual(1, len(result))
        self.assertEqual("sayGoodbye", result[0].name)
        self.assertEqual(0, result[0].parameter_count)
        self.assertEqual(1, result[0].cyclomatic_complexity)

    def test_one_with_parameter(self):
        result = get_kotlin_function_list('''
            fun sayGoodbye(personName: String, alreadyGreeted: Bool) { }
                ''')
        self.assertEqual(1, len(result))
        self.assertEqual("sayGoodbye", result[0].name)
        self.assertEqual(2, result[0].parameter_count)

    def test_multiline_default_keeps_its_parameter_name(self):
        functions = get_kotlin_function_list('''\
fun readNotice(locale: String, notice: String = """
    Service is unavailable.
    Try again later.
"""): String {
    return "$locale: $notice"
}
''')
        self.assertEqual(
            [("readNotice", ["locale", "notice"], 2)],
            [(f.name, f.parameters, f.parameter_count) for f in functions],
        )

    def test_one_function_with_return_value(self):
        result = get_kotlin_function_list('''
            fun sayGoodbye(): String {return "bye"}
                ''')
        self.assertEqual(1, len(result))
        self.assertEqual("sayGoodbye", result[0].name)

    def test_one_lambda_with_return_value(self):
        result = get_kotlin_function_list('''
            val sayGoodbye: () -> String = {"bye"}
                ''')
        self.assertEqual(1, len(result))
        self.assertEqual("(anonymous)", result[0].name)

    def test_one_function_with_complexity(self):
        result = get_kotlin_function_list('''
            fun sayGoodbye() { if ++diceRoll == 7 { diceRoll = 1 }}
                ''')
        self.assertEqual(2, result[0].cyclomatic_complexity)

    def test_interface(self):
        result = get_kotlin_function_list('''
            interface p {
                fun f1(): String
                fun f2()
            }
            fun sayGoodbye() { }
                ''')
        self.assertEqual(1, len(result))
        self.assertEqual("sayGoodbye", result[0].name)

    def test_interface_followed_by_a_class(self):
        result = get_kotlin_function_list('''
            interface p {
                fun f1(): String
                fun f2()
            }
            class c { }
                ''')
        self.assertEqual(0, len(result))

    def test_interface_with_vars(self):
        result = get_kotlin_function_list('''
            interface p {
                fun f1(): String
                fun f2()
                val p1: String
                val p2: String
                    get() = "p2"
            }
            class c { }
                ''')
        self.assertEqual(["get"], [f.name for f in result])

    def test_when_cases(self):
        result = get_kotlin_function_list('''
                fun cases(x: Int) {
                    when (x) {
                        0, 1 -> print("x == 0 or x == 1")
                        else -> print("otherwise")
                    }
                }
                ''')
        self.assertEqual("cases", result[0].name)
        self.assertEqual(2, result[0].cyclomatic_complexity)

    def test_keyword_declarations(self):
        result = get_kotlin_function_list('''
            enum class Func {
                static var `class`: Bool? = false
                static val `interface` = 0
                fun `get`() {}
            }
                ''')
        self.assertEqual("`get`", result[0].name)

    def test_generic_function(self):
        result = get_kotlin_function_list('''
            fun <T> f() {}
                ''')
        self.assertEqual("f", result[0].name)

    def test_complex_generic_function(self):
        result = get_kotlin_function_list('''
        fun <C1, C2> f (c1: C1, c: C2): Boolean where C2 : Container {return C2.isEmpty()}
                ''')
        self.assertEqual("f", result[0].name)
        self.assertEqual(2, result[0].parameter_count)

    def test_elvis_operator(self):
        result = get_kotlin_function_list(''' fun f() {
                val keep = filteredList?.contains(ingredient) ?: true
            }
        ''')
        self.assertEqual("f", result[0].name)
        self.assertEqual(2, result[0].cyclomatic_complexity)

    def test_for_label(self):
        result = get_kotlin_function_list('''
            fun f0() { something(for: .something) }
            fun f1() { something(for :.something) }
            fun f2() { something(for : .something) }
            fun f3() { something(for: if (isValid) true else false) }
            fun f4() { something(label1: .something, label2: .something, for: .something) }
        ''')
        self.assertEqual(1, result[0].cyclomatic_complexity)
        self.assertEqual(1, result[1].cyclomatic_complexity)
        self.assertEqual(1, result[2].cyclomatic_complexity)
        self.assertEqual(2, result[3].cyclomatic_complexity)
        self.assertEqual(1, result[4].cyclomatic_complexity)

    def test_nested(self):
        result = get_kotlin_function_list('''
        fun bar() : Int {
            fun a() : Int {
                // Do a load of stuff
                return 1
            }
            fun b() : Int {
                // Do a load of stuff
                return 1
            }
            return a() + b()
        }
        ''')
        self.assertEqual(3, len(result))
        self.assertEqual("a", result[0].name)
        self.assertEqual("b", result[1].name)
        self.assertEqual("bar", result[2].name)

    def test_named_annotation_arguments_do_not_replace_parameter_names(self):
        for description in ('"Delay"', '"""Delay\nin seconds"""'):
            with self.subTest(description=description):
                functions = get_kotlin_function_list('''\
annotation class Tuning(val description: String, val unit: String = "")

fun retry(
    @Tuning(description = %s) timeout: Int,
    @Tuning(description = "Count", unit = "tries") attempts: Int = 2,
): Int {
    return timeout * attempts
}
''' % description)
                self.assertEqual(["timeout", "attempts"], functions[0].parameters)
                self.assertEqual(2, functions[0].parameter_count)

    def test_nested_arguments_in_defaults_keep_the_declared_names(self):
        for detail in ('"Try later"', '"""Try\nlater"""'):
            with self.subTest(detail=detail):
                functions = get_kotlin_function_list('''\
fun format(title: String, detail: String): String { return "$title $detail" }

fun notice(
    `subject  line`: String,
    `retry-count (max), !` /* Maximum attempts. */ : Int,
    message: String = format(title = "Unavailable", detail = %s),
): String { return message }
fun after() {}
''' % detail)
                self.assertEqual(
                    [("format", ["title", "detail"], 2),
                     ("notice", ["subject  line", "retry-count (max), !", "message"], 3),
                     ("after", [], 0)],
                    [(f.name, f.parameters, f.parameter_count) for f in functions],
                )

    def test_generic_annotation_arguments_stay_with_their_parameter(self):
        functions = get_kotlin_function_list('''\
annotation class Mark<T, U>(val description: String)
fun read(@Mark<Int, Long>(description = "Name") name: String, @Mark<Int, Long>("Id") id: Int) {}
''')
        self.assertEqual(["name", "id"], functions[0].parameters)
        self.assertEqual(2, functions[0].parameter_count)
        self.assertEqual(
            ['@ Mark < Int , Long > description = "Name" name : String', '@ Mark < Int , Long > "Id" id : Int'],
            functions[0].full_parameters,
        )

    def test_commas_and_colons_in_types_and_defaults(self):
        functions = get_kotlin_function_list('''\
fun build(
    labels: Map<String, String> = mapOf<String, String>("a" to "b"),
    limit: Int = 1,
    enabled: Boolean = limit < 3,
    sum: (left: Int, right: Int) -> Int = { x: Int, y: Int -> x + y },
    listener: Runnable = object : Runnable { override fun run() {} },
    ids: List<Int> = listOf(1, 2,)
) {}
''')
        self.assertEqual(["labels", "limit", "enabled", "sum", "listener", "ids"], functions[0].parameters)
        self.assertEqual(6, functions[0].parameter_count)
        self.assertEqual("ids : List < Int > = listOf 1 , 2 ,", functions[0].full_parameters[-1])

    def test_named_annotation_on_an_inferred_anonymous_parameter(self):
        functions = get_kotlin_function_list('''\
annotation class Tuning(val description: String)

fun render(): String {
    val convert: (Int, String) -> String = fun(
        @Tuning(description = "value") number,
        label: String,
    ): String {
        return "$label: $number"
    }
    return convert(1, "x")
}
''')
        self.assertEqual([["number", "label"], []], [f.parameters for f in functions])
        self.assertEqual([2, 0], [f.parameter_count for f in functions])
        self.assertEqual(' @ Tuning description = "value" number , label : String ,', functions[0].long_name)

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


class TestKotlinBlockComments(unittest.TestCase):

    def test_raw_string_after_a_nested_comment_keeps_function_boundaries(self):
        functions = get_kotlin_function_list('''\
fun render(): String {
    /*
    if (debug) { /* Log old text. */ println("""Missing "quote""") }
    */
    return """Result "ok"""
}
fun afterRender() = "next"
''')
        self.assertEqual(
            [("render", 1, 6), ("afterRender", 7, 7)],
            [(f.name, f.start_line, f.end_line) for f in functions],
        )

    def test_nested_comment_does_not_count_disabled_code(self):
        functions = get_kotlin_function_list('''\
fun statusCode(active: Boolean): Int {
    /*
    /** Old policy. */
    if (!active) return 204
    */
    return if (active) 200 else 503
}

fun healthCode(): Int { return 200 }
''')
        self.assertEqual(
            [("statusCode", 1, 7, 2, 3, 19), ("healthCode", 9, 9, 1, 1, 10)],
            [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity, f.nloc, f.token_count)
             for f in functions],
        )

    def test_nested_kdoc_does_not_expose_a_commented_out_function(self):
        functions = get_kotlin_function_list('''\
/*
/** Checks the old broker. /* Retry once. */ */
fun legacyHealthCode(): Int { return 504 }
*/

fun healthCode(): Int { return 200 }
''')
        self.assertEqual(
            [("healthCode", 6, 6)],
            [(f.name, f.start_line, f.end_line) for f in functions],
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

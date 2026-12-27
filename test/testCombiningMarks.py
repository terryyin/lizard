import unittest

from lizard import FileAnalyzer, analyze_file, get_extensions

# Each name holds vowel signs or accents that are combining marks.
NAMES = ('नमस्ते', 'สวัสดี', 'cafe\u0301While')

FUNCTIONS = {
    'a.c': 'int {name}(int {parameter}) {{ return {parameter}; }}\nint after(int b) {{ return b; }}\n',
    'a.cpp': 'int {name}(int {parameter}) {{ return {parameter}; }}\nint after(int b) {{ return b; }}\n',
    'a.cs': 'class A {{\n int {name}(int {parameter}) {{ return {parameter}; }}\n int after(int b) {{ return b; }}\n}}\n',
    'a.go': 'package a\nfunc {name}({parameter} int) int {{ return {parameter} }}\nfunc after(b int) int {{ return b }}\n',
    'A.java': 'class A {{\n int {name}(int {parameter}) {{ return {parameter}; }}\n int after(int b) {{ return b; }}\n}}\n',
    'a.js': 'function {name}({parameter}) {{ return {parameter}; }}\nfunction after(b) {{ return b; }}\n',
    'a.jsx': 'function {name}({parameter}) {{ return <p>{{{parameter}}}</p>; }}\nfunction after(b) {{ return b; }}\n',
    'a.kt': 'fun {name}({parameter}: Int): Int {{ return {parameter} }}\nfun after(b: Int): Int {{ return b }}\n',
    'a.php': '<?php\nfunction {name}(${parameter}) {{ return ${parameter}; }}\nfunction after($b) {{ return $b; }}\n',
    'a.py': 'def {name}({parameter}):\n    return {parameter}\n\ndef after(b):\n    return b\n',
    'a.r': '{name} <- function({parameter}) {{\n  {parameter}\n}}\nafter <- function(b) {{\n  b\n}}\n',
    'a.rb': 'def {name}({parameter})\n  {parameter}\nend\ndef after(b)\n  b\nend\n',
    'a.rs': 'fn {name}({parameter}: i32) -> i32 {{ {parameter} }}\nfn after(b: i32) -> i32 {{ b }}\n',
    'a.scala': 'object A {{\n def {name}({parameter}: Int): Int = {{ {parameter} }}\n def after(b: Int): Int = {{ b }}\n}}\n',
    'a.swift': 'func {name}({parameter}: Int) -> Int {{ return {parameter} }}\nfunc after(b: Int) -> Int {{ return b }}\n',
    'a.ts': 'function {name}({parameter}: number) {{ return {parameter}; }}\nfunction after(b: number) {{ return b; }}\n',
    'a.tsx': 'function {name}({parameter}: number) {{ return <p>{{{parameter}}}</p>; }}\nfunction after(b: number) {{ return b; }}\n',
}


def analyze(filename, code):
    return analyze_file.analyze_source_code(filename, code)


def metrics(filename, name, parameter):
    code = FUNCTIONS[filename].format(name=name, parameter=parameter)
    return [(function.unqualified_name, ' '.join(function.parameters), function.parameter_count,
             function.cyclomatic_complexity, function.token_count,
             function.start_line, function.end_line)
            for function in analyze(filename, code).function_list]


class TestCombiningMarks(unittest.TestCase):

    def test_a_name_with_combining_marks_is_one_word_in_every_language(self):
        for filename in FUNCTIONS:
            (_, parameters, *values), after = metrics(filename, 'name', 'parameter')
            for name in NAMES:
                with self.subTest(filename=filename, name=name):
                    expected = [(name, parameters.replace('parameter', 'ค่า'), *values), after]

                    self.assertEqual(expected, metrics(filename, name, 'ค่า'))

    def test_a_keyword_after_a_mark_belongs_to_the_name(self):
        functions = analyze('a.py', 'def check(a):\n    cafe\u0301if = a\n    return cafe\u0301if\n').function_list

        self.assertEqual([('check', 1)], [(f.name, f.cyclomatic_complexity) for f in functions])

    def test_a_postfix_operator_stays_with_a_name_that_ends_in_a_mark(self):
        code = 'func check(a: A?) -> Int? {\n  let สวัสดี = a\n  return สวัสดี?.size\n}\n'
        functions = analyze('a.swift', code).function_list

        self.assertEqual([('check', 1)], [(f.name, f.cyclomatic_complexity) for f in functions])

    def test_a_regex_does_not_start_after_a_name_that_ends_in_a_mark(self):
        code = 'function check(a) {\n  return สวัสดี / 2 + (a ? 1 : 2) / 3;\n}\nfunction after() {}\n'
        functions = analyze('a.js', code).function_list

        self.assertEqual([('check', 2), ('after', 1)],
                         [(f.name, f.cyclomatic_complexity) for f in functions])

    def test_a_modifier_condition_follows_a_name_that_ends_in_a_mark(self):
        code = 'def check(a)\n  return สวัสดี if a\nend\ndef after\nend\n'
        functions = analyze('a.rb', code).function_list

        self.assertEqual([('check', 2), ('after', 1)],
                         [(f.name, f.cyclomatic_complexity) for f in functions])

    def test_a_go_function_value_takes_the_name_of_its_variable(self):
        code = 'package a\nvar สวัสดี = func(a int) int { return a }\nvar b, c = 1, 2\nfunc after() {}\n'
        functions = analyze('a.go', code).function_list

        self.assertEqual(['สวัสดี', 'after'], [f.name for f in functions])

    def test_a_space_follows_a_receiver_that_ends_in_a_mark(self):
        code = 'package a\nfunc (สวัสดี Server) stop() {}\nfunc (server Server) stop() {}\n'
        marked, plain = analyze('a.go', code).function_list

        self.assertEqual(plain.long_name.replace('server', 'สวัสดี'), marked.long_name)

    def test_a_kotlin_template_keeps_its_structure(self):
        code = ('fun check(a: Int): Int {\n    if (a == 1) error("${NAME.toString(16)}")\n'
                '    if (a == 2) error("two")\n    return a\n}\n')
        nested = [FileAnalyzer(get_extensions(['ns'])).analyze_source_code('a.kt', code.replace('NAME', name))
                  .function_list[0].max_nested_structures for name in ('name', 'สวัสดี')]

        self.assertEqual(nested[0], nested[1])

    def test_a_kotlin_default_value_keeps_the_text_of_its_template(self):
        code = 'fun check(a: String = "${สวัสดี}") = a\n'
        function, = analyze('a.kt', code).function_list

        self.assertIn('"${สวัสดี}"', function.full_parameters[0])

    def test_a_joiner_belongs_to_the_name(self):
        for joiner in '\u200c\u200d':
            name = 'क्' + joiner + 'ष'
            with self.subTest(joiner=ascii(joiner)):
                functions = analyze('a.js', FUNCTIONS['a.js'].format(name=name, parameter='a')).function_list

                self.assertEqual([name, 'after'], [f.name for f in functions])

    def test_a_mark_outside_a_name_changes_nothing(self):
        code = 'def check(a):\n    # ❤️ if\n    return "❤️ if" if a else "é"\n'
        functions = analyze('a.py', code).function_list

        self.assertEqual([('check', 2)], [(f.name, f.cyclomatic_complexity) for f in functions])

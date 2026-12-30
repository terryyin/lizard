import unittest

from lizard import FileAnalyzer, analyze_file, get_extensions
from lizard_languages.code_reader import CodeReader

# Each name holds vowel signs or accents that are combining marks.
NAMES = ('नमस्ते', 'สวัสดี', 'cafe\u0301While')

FUNCTIONS = {
    'a.c': 'int {name}(int {parameter}) {{ return {parameter}; }}\nint after(int b) {{ return b; }}\n',
    'a.cpp': 'int {name}(int {parameter}) {{ return {parameter}; }}\nint after(int b) {{ return b; }}\n',
    'a.cs': 'class A {{\n int {name}(int {parameter}) {{ return {parameter}; }}\n int after(int b) {{ return b; }}\n}}\n',
    'A.java': 'class A {{\n int {name}(int {parameter}) {{ return {parameter}; }}\n int after(int b) {{ return b; }}\n}}\n',
    'a.js': 'function {name}({parameter}) {{ return {parameter}; }}\nfunction after(b) {{ return b; }}\n',
    'a.jsx': 'function {name}({parameter}) {{ return <p>{{{parameter}}}</p>; }}\nfunction after(b) {{ return b; }}\n',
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

    def test_a_name_with_combining_marks_is_one_word_in_many_languages(self):
        for filename in FUNCTIONS:
            (_, parameters, *values), after = metrics(filename, 'name', 'parameter')
            for name in NAMES:
                with self.subTest(filename=filename, name=name):
                    expected = [(name, parameters.replace('parameter', 'ค่า'), *values), after]

                    self.assertEqual(expected, metrics(filename, name, 'ค่า'))

    def test_punctuation_between_two_scripts_with_marks_is_not_part_of_a_name(self):
        # The danda lies between the marks of Devanagari and those of Bengali.
        def token_count(code):
            return [function.token_count for function in analyze('a.py', code).function_list]

        self.assertEqual(token_count('def check(a।b):\n    return 1\n'),
                         token_count('def check(कु।কঁ):\n    return 1\n'))

    def test_names_of_two_scripts_in_one_file_are_each_one_word(self):
        code = 'def नमस्ते(a):\n    return a\n\ndef สวัสดี(b):\n    return b\n\ndef café(c):\n    return c\n'

        self.assertEqual(['नमस्ते', 'สวัสดี', 'café'], [f.name for f in analyze('a.py', code).function_list])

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

    def test_a_name_with_a_keyword_after_its_mark_is_a_dividend(self):
        code = 'async function check(cafe\u0301in, a) {\n  return cafe\u0301in / 2 + (a ? 1 : 2) / 3;\n}\n'
        functions = analyze('a.js', code).function_list

        self.assertEqual([('check', 2)], [(f.name, f.cyclomatic_complexity) for f in functions])

    def test_a_symbol_is_no_parameter_name(self):
        for ending in ('\u20ac', '\u200d'):
            with self.subTest(ending=ending):
                code = 'class A { int f(int cost%s) { return 1; } }' % ending

                function, = analyze('A.java', code).function_list

                self.assertEqual([], function.parameters)

    def test_a_custom_pattern_with_its_own_rules_is_kept(self):
        for addition, source, expected in (
                (r'|(?# [)(?<=\w|:):1', 'a:1 "e\u0301"', ['a', ':1', ' ', '"e\u0301"']),
                ('|(?x)(?<=\\w|:):1 # [\n', 'a:1"e\u0301"', ['a', ':1', '"e\u0301"']),
                (r'|(?a:@\w+)', '@x\u0301', ['@x', '\u0301']),
                (r'|@x\w+', '@x\u0301', ['@x\u0301']),
                (r'|@x\w{1,}', '@x\u0301', ['@x\u0301'])):
            with self.subTest(addition=addition):
                self.assertEqual(expected, list(CodeReader.generate_tokens(source, addition)))

    def test_a_modifier_condition_follows_a_name_that_ends_in_a_mark(self):
        code = 'def check(a)\n  return สวัสดี if a\nend\ndef after\nend\n'
        functions = analyze('a.rb', code).function_list

        self.assertEqual([('check', 2), ('after', 1)],
                         [(f.name, f.cyclomatic_complexity) for f in functions])

    def test_a_mark_outside_a_name_changes_nothing(self):
        code = 'def check(a):\n    # ❤️ if\n    return "❤️ if" if a else "é"\n'
        functions = analyze('a.py', code).function_list

        self.assertEqual([('check', 2)], [(f.name, f.cyclomatic_complexity) for f in functions])

    def test_a_scenario_keeps_the_marks_of_its_title(self):
        code = 'Feature: orders\n  Scenario: cafe\u0301 ❤️\n    Given a cup\n'
        function, = analyze('a.feature', code).function_list

        self.assertEqual(('Scenario: cafe\u0301 ❤️',) * 2, (function.name, function.long_name))

    def test_an_extension_reads_the_source_text(self):
        code = '// cafe\u0301\nint cafe\u0301() { return 1; }\n'
        seen = []

        def collect(tokens, _):
            for token in tokens:
                seen.append(token)
                yield token

        FileAnalyzer([collect]).analyze_source_code('a.c', code)

        self.assertEqual(code, ''.join(seen))

    def test_a_wrapped_java_wildcard_ignores_blank_lines(self):
        code = 'class A {\n void f(java.util.List<\n\n   ? extends NAME> items) {}\n}\n'
        plain, marked = (analyze('A.java', code.replace('NAME', name)).function_list[0]
                         for name in ('Cafe', 'Cafe\u0301'))

        self.assertEqual((plain.nloc, plain.long_name.replace('Cafe', 'Cafe\u0301')),
                         (marked.nloc, marked.long_name))

    def test_a_cpp_macro_that_takes_an_operator(self):
        code = '#define NAME(a,b) (a b)\nbool f(bool x, bool y) { return NAME(x &&, y); }\n'
        plain, marked = (analyze('a.cpp', code.replace('NAME', name)).function_list[0]
                         for name in ('JOIN', 'जोड़'))

        self.assertEqual((2, 2), (plain.cyclomatic_complexity, marked.cyclomatic_complexity))

    def test_a_mark_after_a_dollar_sign_belongs_to_the_name(self):
        code = 'function $\u0301if() { return $\u0301if; }\n'
        functions = analyze('a.js', code).function_list

        self.assertEqual([('$\u0301if', 1)], [(f.name, f.cyclomatic_complexity) for f in functions])

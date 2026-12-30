import unittest
from lizard import analyze_file


def ranges(code):
    functions = analyze_file.analyze_source_code('sample.erl', code).function_list
    return [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity) for f in functions]


class TestErlangFunctionEnd(unittest.TestCase):

    def check(self, expected, *lines):
        self.assertEqual(expected, ranges('\n'.join(lines) + '\n'))

    def test_semicolon_between_case_clauses(self):
        self.check(
            [('f', 1, 7, 3), ('g', 8, 8, 1)],
            'f(X) ->',
            '    case X of',
            '        1 -> a;',
            '        _ ->',
            '            if X > 2 -> b;',
            '               true -> c end',
            '    end.',
            'g() -> ok.')

    def test_semicolon_in_other_blocks(self):
        for block in ('receive a -> 1; b -> 2 end',
                      'try X of 1 -> 2; _ -> 3 catch _:_ -> 4 end',
                      'maybe ok ?= X else 1 -> 2; _ -> 3 end',
                      'begin case X of 1 -> 2; _ -> 3 end end'):
            with self.subTest(block=block):
                functions = ranges('f(X) ->\n  ' + block + ',\n  X.\ng() -> ok.\n')
                self.assertEqual([('f', 1, 3), ('g', 4, 4)], [f[:3] for f in functions])

    def test_semicolon_between_function_clauses(self):
        self.check(
            [('f', 1, 1, 1), ('f', 2, 2, 1)],
            'f(1) -> a;',
            'f(_) -> b.')

    def test_fun_ends_at_its_end(self):
        self.check(
            [('fun', 2, 4, 1), ('f', 1, 6, 2), ('g', 7, 7, 1)],
            'f(L) ->',
            '    F = fun(X) ->',
            '        X + 1',
            '    end,',
            '    if L == [] -> [];',
            '       true -> lists:map(F, L) end.',
            'g() -> ok.')

    def test_fun_as_the_last_expression(self):
        for body in ('fun(X) -> X end', '[fun(X) -> X end]', '{ok, fun() -> ok end}',
                     'fun Loop(X) -> Loop(X) end', 'fun(1) -> a; (_) -> b end'):
            with self.subTest(body=body):
                self.assertEqual(
                    [('fun', 2, 2, 1), ('f', 1, 2, 1), ('g', 3, 3, 1)],
                    ranges('f() ->\n  ' + body + '.\ng() -> ok.\n'))

    def test_nested_funs(self):
        self.check(
            [('fun', 1, 1, 1), ('fun', 1, 1, 1), ('f', 1, 1, 1), ('g', 2, 2, 1)],
            'f() -> fun(X) -> fun(Y) -> X + Y end end.',
            'g() -> ok.')

    def test_fun_reference_has_no_end(self):
        for reference in ('fun g/0', 'fun lists:map/2', 'fun M:F/1', 'fun ?MODULE:g/0'):
            with self.subTest(reference=reference):
                functions = ranges('f(M, F) ->\n  X = ' + reference + ',\n  X.\ng() -> ok.\n')
                self.assertEqual([('f', 1, 3), ('g', 4, 4)], [f[:3] for f in functions])

    def test_decimal_point_ends_no_function(self):
        self.check(
            [('fun', 2, 2, 1), ('f', 1, 4, 2), ('g', 5, 5, 1)],
            'f(X) ->',
            '    F = fun(Y) -> Y * 1.5 end,',
            '    Z = 2.0e3,',
            '    case X of Z -> F(X) end.',
            'g() -> 1.')

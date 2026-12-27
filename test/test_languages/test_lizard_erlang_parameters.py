import unittest
from lizard import analyze_file


def parse(code):
    return analyze_file.analyze_source_code('sample.erl', code).function_list


class TestErlangParameters(unittest.TestCase):
    def check_count(self, expected, *heads):
        for head in heads:
            with self.subTest(head=head):
                functions = parse(head + ' -> ok.\nplain(Y) -> Y.\n')
                self.assertEqual(
                    [('f', expected), ('plain', 1)],
                    [(f.name, f.parameter_count) for f in functions])

    def test_commas_inside_a_pattern(self):
        self.check_count(
            2,
            'f(#{a := X, b := Y}, Z)',
            'f(#state{a = X, b = Y}, Z)',
            "f(#'my state'{a = X, b = Y}, Z)",
            'f({a, {B, C}}, [D, E | T])',
            'f({ok, #{a := #{b := X, c := Y}, d := W}}, Z)',
            'f(<<A:8, B/binary>>, Z)',
            'f(?PAIR(A, B), Z)')

    def test_patterns_without_a_name(self):
        self.check_count(
            2,
            'f({}, [])',
            'f(#{}, <<>>)',
            'f(#state{}, Z)',
            'f("a,{", Z)',
            'f($,, Z)',
            'f($(, Z)',
            "f('a,(', Z)")

    def test_no_parameters(self):
        self.check_count(0, 'f()')

    def test_names_are_the_variables_bound_to_whole_arguments(self):
        function, = parse(
            'f(X, {A, B} = Pair, State = #state{a = C}, #{k := V}, ?MAX) -> X.\n')
        self.assertEqual(['X', 'Pair', 'State'], function.parameters)
        self.assertEqual(5, function.parameter_count)

    def test_parameter_text(self):
        function, = parse('f({A, B},\n  Z) -> A.\n')
        self.assertEqual(['{ A , B }', 'Z'], function.full_parameters)
        self.assertEqual('f( { A , B } , Z )', function.long_name)

    def test_fun_in_a_body(self):
        functions = parse('f(X) -> G = fun({A, B}, []) -> A end, G(X).\n')
        self.assertEqual(('fun', 2),
                         (functions[0].name, functions[0].parameter_count))


if __name__ == '__main__':
    unittest.main()

import unittest

from lizard import FileAnalyzer, analyze_file, get_extensions


def get_scala_functions(source):
    """Analyze plain, then with the extensions that read statement structure."""
    plain = analyze_file.analyze_source_code('a.scala', source).function_list
    analyzer = FileAnalyzer(get_extensions(['cognitive', 'nd', 'ns']))
    extended = analyzer.analyze_source_code('a.scala', source).function_list
    return {f.name: f for f in plain}, {f.name: f for f in extended}


def structure_metrics(function):
    return (function.cognitive_complexity, function.max_nesting_depth,
            function.max_nested_structures)


class TestScalaInterpolation(unittest.TestCase):

    def test_substitution_counts_in_the_method_that_holds_the_string(self):
        plain, extended = get_scala_functions('''
object Status {
  def label(ok: Boolean): String = s"status: ${if (ok) "ready" else "failed"}"
  def next() = 1
}
''')

        self.assertEqual(['label', 'next'], list(plain))
        self.assertEqual(2, plain['label'].cyclomatic_complexity)
        self.assertEqual(22, plain['label'].token_count)
        self.assertEqual((2, 1, 1), structure_metrics(extended['label']))
        self.assertEqual(1, plain['next'].cyclomatic_complexity)
        self.assertEqual((0, 0, 0), structure_metrics(extended['next']))

    def test_raw_and_nested_strings_count(self):
        plain, extended = get_scala_functions('''
def raw(ok: Boolean, n: Int) = s"""a ${if (ok && n > 0) "x" else "y"} b"""
def nested(a: Boolean, b: Boolean) = s"${if (a) s"${if (b) 1 else 2}" else "z"}"
''')

        self.assertEqual(['raw', 'nested'], list(plain))
        self.assertEqual(3, plain['raw'].cyclomatic_complexity)
        self.assertEqual(3, plain['nested'].cyclomatic_complexity)
        self.assertEqual((5, 2, 2), structure_metrics(extended['nested']))

    def test_text_and_simple_references_add_no_decision(self):
        plain, _ = get_scala_functions('''
def plain(n: Int): String = "a ${if (n) 1 else 2}"
def simple(n: Int) = s"n=$n and ${n + 1}"
''')

        self.assertEqual({'plain': 1, 'simple': 1},
                         {name: f.cyclomatic_complexity for name, f in plain.items()})

    def test_else_if_arm_continues_after_its_string(self):
        plain, extended = get_scala_functions('''
def arms(a: Boolean, b: Boolean, n: Int): String =
  if (a) s"first ${n}"
  else if (b) s"second ${if (n > 0) n else 0}"
  else s"third $n"
def after() = 1
''')

        self.assertEqual(['arms', 'after'], list(plain))
        self.assertEqual(4, plain['arms'].cyclomatic_complexity)
        self.assertEqual((6, 2), structure_metrics(extended['arms'])[:2])
        self.assertEqual(1, plain['after'].cyclomatic_complexity)
        self.assertEqual((0, 0), structure_metrics(extended['after'])[:2])

    def test_unclosed_triple_quote_keeps_the_following_methods(self):
        cases = (
            ('plain', '"""open'),
            ('XML text', '<a>"""</a>'),
            ('escaped quote', 'raw"""a$"""'),
            ('after a substitution', 's"""open ${n}'),
            ('after a closed string in a substitution', 's"""open ${"""x"""}'),
        )
        for name, body in cases:
            with self.subTest(name):
                plain, _ = get_scala_functions(f'''
object Status {{
  def open(n: Int) = {body}
  def next(n: Int) = s"${{if (n > 0) n else 0}}"
  def last() = 1
}}
''')

                self.assertEqual(
                    [('open', 3, 1), ('next', 4, 2), ('last', 5, 1)],
                    [(f.name, f.end_line, f.cyclomatic_complexity) for f in plain.values()])

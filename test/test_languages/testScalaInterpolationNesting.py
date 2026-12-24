import unittest

from lizard import FileAnalyzer, get_extensions
from lizard_core.file_info_builder import FileInfoBuilder
from lizard_languages.scala import ScalaReader
from .scala_helpers import status_metrics


class TestScalaInterpolationNesting(unittest.TestCase):

    @staticmethod
    def _custom_reader_functions(source):
        class CustomReader(ScalaReader):
            @staticmethod
            def generate_tokens(source_code, addition='', token_class=None):
                return ScalaReader.generate_tokens(source_code, addition, token_class)

        analyzer = FileAnalyzer(get_extensions(['nd', 'cognitive']))
        reader = CustomReader(FileInfoBuilder("custom.scala"))
        tokens = reader.generate_tokens(source)
        for processor in analyzer.processors:
            tokens = processor(tokens, reader)
        list(reader(tokens, reader))
        return reader.context.fileinfo.function_list

    def test_custom_reader_keeps_the_branch_across_literal_lines(self):
        source = '''def label(ok: Boolean, b: Boolean, x: Int) = {
  if (ok) s"""a ${x}
 b""" + (if (b) "1" else "2") else "c"
}'''

        function, = self._custom_reader_functions(source)

        self.assertEqual(2, function.max_nesting_depth)
        self.assertEqual(5, function.cognitive_complexity)

    def test_interpolations_keep_surrounding_and_sibling_nesting(self):
        cases = (
            ('interpolation in a branch',
             '''if (ok) s"user ${id.toString}" + (if (verbose) " selected" else "") else ""''',
             '''if (ok) "user " + id.toString + (if (verbose) " selected" else "") else ""'''),
            ('multiline interpolation in a branch',
             '''if (ok) s"""${
                id.toString
             }""" + (if (verbose) " selected" else "") else ""''',
             '''if (ok) id.toString + (if (verbose) " selected" else "") else ""'''),
            ('adjacent interpolations',
             '''s"${if (ok) 1 else 0}, ${if (ok) 2 else 3}"''',
             '''{
                val first = if (ok) 1 else 0;
                val second = if (ok) 2 else 3;
                first.toString + ", " + second.toString
             }'''),
        )
        for name, interpolation, control in cases:
            with self.subTest(name):
                result = status_metrics(interpolation)
                self.assertEqual(status_metrics(control), result)

    def test_interpolation_in_else_keeps_sibling_branches_at_the_same_depth(self):
        expression = '''{
            val name = if (ok) "guest" else s"user ${id}"
            val role = if (verbose) "admin" else s"group ${id}"
            name + role
        }'''

        _, depth, _, _ = status_metrics(expression)

        self.assertEqual(1, depth)

    def test_else_if_ends_at_the_line_break_after_an_interpolated_branch(self):
        cases = (
            ('name', 's"user ${id}"'),
            ('decision', 's"${if (verbose) id else 0}"'),
            ('nested chain', 's"${if (verbose) { 1 } else if (ok) 2 else 3}"'),
            ('nested interpolation', 's"${s"${id}"}"'),
            ('code on several lines', 's"""user ${\nid\n}"""'),
            ('call argument', 'print(s"user ${id}")'),
        )
        for name, branch in cases:
            with self.subTest(name):
                expression = ('{\nif (ok) { print(id) }\nelse if (verbose) ' + branch +
                              '\nif (id > 0) { if (ok) "a" else "b" } else "c"\n}')

                _, depth, _, _ = status_metrics(expression)

                self.assertEqual(2, depth)

    def test_else_if_branch_starts_on_the_line_after_an_interpolated_condition(self):
        expression = '''if (ok) { "guest" } else if (s"${id}".isEmpty)
            (if (verbose) "a" else "b") else "none"'''

        _, depth, _, _ = status_metrics(expression)

        self.assertEqual(2, depth)

    def test_else_if_branch_continues_after_a_line_break_in_an_interpolated_string(self):
        expression = '''if (ok) { "guest" } else if (verbose) s"""user ${id}
            active""" + (if (id > 0) "!" else "") else "none"'''

        _, depth, _, _ = status_metrics(expression)

        self.assertEqual(2, depth)

    def test_if_inside_else_interpolation_adds_depth(self):
        expression = '''if (ok) "guest" else s"user ${if (verbose) id else 0}"'''

        _, depth, _, _ = status_metrics(expression)

        self.assertEqual(2, depth)

    def test_else_in_interpolation_does_not_join_the_next_if(self):
        expression = ('if (ok) s"${if (verbose) 1 else 2}" + '
                      '(if (id > 0) (if (verbose) "a" else "b") else "c") else ""')

        _, depth, _, _ = status_metrics(expression)

        self.assertEqual(3, depth)

    def test_line_break_in_literal_after_interpolation_keeps_the_branch_open(self):
        expression = '''if (ok) s"""user ${id}
            active""" + (if (verbose) "!" else "") else "guest"'''

        _, _, _, cognitive = status_metrics(expression)

        self.assertEqual(5, cognitive)

    def test_interpolation_continues_after_a_nested_block(self):
        expression = '''s"${(1 to id).map { n => if (ok) n else -n }.mkString(if (verbose) ", " else ",")}"'''

        result = status_metrics(expression)

        self.assertEqual((3, 1, 1, 4), result)

    def test_interpolated_decisions_inherit_only_enclosing_bodies(self):
        cases = (
            ('if condition', (1, 4),
             '''if (s"${if (ok) id.toString else ""}".nonEmpty) "yes" else "no"'''),
            ('while condition', (1, 3),
             '''{
                var n = id
                while (s"${if (ok) "+" else ""}$n".length > 3) { n /= 10 }
                n.toString
             }'''),
            ('while condition inside an if body', (2, 6),
             '''{
                var n = id
                if (verbose) {
                  while (s"${if (ok) "+" else ""}$n".length > 3) { n /= 10 }
                }
                n.toString
             }'''),
            ('if body', (2, 4),
             '''{
                if (verbose) { println(s"${if (ok) "+" else ""}$id") }
                id.toString
             }'''),
            ('while body inside an if body', (3, 7),
             '''{
                var n = id
                if (verbose) {
                  while (n > 0) {
                    println(s"${if (ok) "+" else ""}$n")
                    n /= 10
                  }
                }
                n.toString
             }'''),
        )
        for name, expected, expression in cases:
            with self.subTest(name):
                _, _, structures, cognitive = status_metrics(expression)
                self.assertEqual(expected, (structures, cognitive))

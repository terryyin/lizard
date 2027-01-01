import unittest

from lizard import FileAnalyzer, get_extensions
from .scala_helpers import get_scala_function_list


class TestScalaLoops(unittest.TestCase):
    def test_do_after_a_loop_head_adds_no_decision(self):
        for body in (
                'for err <- errors do report(err)',
                'for (err <- errors) do report(err)',
                'for { err <- errors } do report(err)',
                'while queue.nonEmpty do report(queue.next())',
                'while (queue.nonEmpty) do report(queue.next())',
                'while (queue.nonEmpty) do { report(queue.next()) }',
                '{\n  for\n    file <- files\n    err <- file.errors\n  do\n    report(err)\n}',
                '{\n  while\n    val err = queue.next()\n    err.isFatal\n  do\n    report(err)\n}'):
            with self.subTest(body=body):
                self.assertEqual([('reportAll', 2), ('after', 1)], self.complexities(body))

    def test_each_nested_loop_adds_one_decision(self):
        body = ('{\n  for file <- files do\n    while file.hasNext do\n'
                '      if file.isOpen then report(file.next())\n}')

        self.assertEqual([('reportAll', 4), ('after', 1)], self.complexities(body))

    def test_do_while_adds_one_decision(self):
        for body in (
                'do { report(queue.next()) } while (queue.nonEmpty)',
                'do report(queue.next()) while (queue.nonEmpty)',
                '{\n  do {\n    report(queue.next())\n  }\n  while (queue.nonEmpty)\n}'):
            with self.subTest(body=body):
                self.assertEqual([('reportAll', 2), ('after', 1)], self.complexities(body))

    def test_do_while_inside_a_loop_adds_its_own_decision(self):
        body = 'while (isOpen) { do { report(queue.next()) } while (queue.nonEmpty) }'

        self.assertEqual([('reportAll', 3), ('after', 1)], self.complexities(body))

    def test_modified_complexity_counts_a_loop_once(self):
        for body in ('for err <- errors do report(err)',
                     'do { report(queue.next()) } while (queue.nonEmpty)'):
            with self.subTest(body=body):
                self.assertEqual([('reportAll', 2), ('after', 1)],
                                 self.complexities(body, extensions=['modified']))

    def test_do_while_still_nests_its_body(self):
        for body, nesting in (
                ('do { if (isOpen) report(queue.next()) } while (queue.nonEmpty)', (3, 3)),
                ('while (isOpen) { do { report(queue.next()) } while (queue.nonEmpty) }', (3, 3))):
            with self.subTest(body=body):
                function = self.functions(body, extensions=['cognitive'])[0]

                self.assertEqual(
                    nesting, (function.cyclomatic_complexity, function.cognitive_complexity))

    def complexities(self, body, extensions=()):
        return [(f.name, f.cyclomatic_complexity) for f in self.functions(body, extensions)]

    @staticmethod
    def functions(body, extensions=()):
        source = f'object Reporter {{\ndef reportAll(): Unit = {body}\ndef after(): Int = 1\n}}\n'
        if not extensions:
            return get_scala_function_list(source)
        analyzer = FileAnalyzer(get_extensions(list(extensions)))
        return analyzer.analyze_source_code('Reporter.scala', source).function_list

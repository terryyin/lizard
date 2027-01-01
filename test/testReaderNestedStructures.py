import unittest

from lizard import FileAnalyzer, get_extensions
from lizard_ext.lizardns import LizardExtension as NestedStructure


class NestedStructuresTest(unittest.TestCase):

    def setUp(self):
        self.analyzer = FileAnalyzer(get_extensions([NestedStructure()]))

    def nested_structures(self, filename, source):
        result = self.analyzer.analyze_source_code(filename, source)
        return [(function.name, function.max_nested_structures)
                for function in result.function_list]


class TestJavaNestedStructureScopes(unittest.TestCase):

    def test_anonymous_method_does_not_include_callers_if(self):
        source = """
        class Dispatch {
            void dispatch(boolean enabled, Runnable report) {
                if (enabled) {
                    Runnable task = new Runnable() {
                        @Override
                        public void run() {
                            if (!Thread.currentThread().isInterrupted()) {
                                report.run();
                            }
                        }
                    };
                    task.run();
                }
            }
        }
        """
        analyzer = FileAnalyzer(get_extensions([NestedStructure()]))
        functions = analyzer.analyze_source_code('Dispatch.java', source).function_list
        self.assertEqual([('(anonymous)::run', 1), ('Dispatch::dispatch', 1)],
                         [(function.name, function.max_nested_structures)
                          for function in functions])


class TestReaderNestedStructureKeywords(NestedStructuresTest):

    def test_braceless_loops_in_php_and_solidity(self):
        php = "<?php function adjust($x) { if ($x > 0) while ($x < 3) $x++; else while ($x < 0) $x--; }"
        sol = """contract Meter {
            function adjust(int x) public { if (x > 0) while (x < 3) x++; else while (x < 0) x--; }
        }"""
        for filename, code in (('meter.php', php), ('meter.sol', sol)):
            with self.subTest(filename=filename):
                result = self.nested_structures(filename, code)

                self.assertEqual([2], [count for _, count in result])

    def test_loops_in_separate_if_arms_are_siblings(self):
        body = """{
            if (target > 0) while (value < target) value++;
            else while (value > target) value--;
        }"""
        method = "void adjust(int target, int value) " + body
        for suffix in ('c', 'cpp', 'java', 'cs', 'dart'):
            with self.subTest(suffix=suffix):
                member = suffix in ('java', 'cs')
                code = 'class Meter { ' + method + ' }' if member else method

                result = self.nested_structures('Meter.' + suffix, code)

                self.assertEqual([('Meter::adjust' if member else 'adjust', 2)], result)

    def test_php_with_helper_is_a_function_call(self):
        result = self.nested_structures('billing.php', """<?php
        function setupFee($account) {
            return with($account->plan, fn ($plan) => $plan->setupFee);
        }
        """)
        self.assertEqual([('setupFee', 0)], result)

    def test_java_with_method_reference_is_an_expression(self):
        result = self.nested_structures('Schedule.java', """
        import java.time.LocalDate;
        import java.time.temporal.TemporalAdjuster;
        import java.util.function.Function;

        final class Schedule {
            static Function<TemporalAdjuster, LocalDate> adjuster(LocalDate date) {
                return date::with;
            }
        }
        """)
        self.assertEqual([('Schedule::adjuster', 0)], result)

    def test_erlang_brace_character_literal_keeps_the_next_structure(self):
        self.assertEqual([('width', 1)], self.nested_structures(
            'a.erl', "width(${, Compact) -> 10 - if Compact -> 2; true -> 0 end."))

    def test_reader_structure_words_do_not_leak_between_files(self):
        self.nested_structures('billing.php', '<?php function amount() { return 10; }')
        result = self.nested_structures('billing.py', """
        def read_receipt(path):
            with open(path) as receipt:
                return receipt.read()
        """)
        self.assertEqual([('read_receipt', 1)], result)

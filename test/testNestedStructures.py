import unittest

import pytest

from lizard import FileAnalyzer, get_extensions
from .testHelpers import get_cpp_function_list_with_extension
from lizard_ext.lizardns import LizardExtension as NestedStructure


def process_cpp(source):
    return get_cpp_function_list_with_extension(source, NestedStructure())


@pytest.mark.parametrize('branch', (
    'if ($ready) { return "Ready"; } elseif ($pending) { BODY }',
    'if ($ready) return "Ready"; elseif ($pending) BODY',
    'if ($ready): echo "Ready"; elseif ($pending): BODY endif;',
    'if ($ready) { return "Ready"; } ELSEIF ($pending) { BODY }',
))
def test_elseif_body_contributes_its_level(branch):
    source = '''<?php
    function shippingLabel($ready, $pending, $backordered) {
        BRANCH
        return "Queued";
    }
    '''.replace('BRANCH', branch.replace('BODY', 'if ($backordered) return "Backordered";'))

    assert php_nested_structures(source) == {'shippingLabel': 2}


def test_elseif_excludes_finished_loops_and_file_guard():
    source = '''<?php
    if (!function_exists('shippingLabel')):
        function shippingLabel($ready, $pending, $orders) {
            if ($ready):
                foreach ($orders as $order) {
                    echo $order;
                }
            elseif ($pending):
                if ($orders) echo 'Pending';
            endif;
        }
    endif;
    '''

    assert php_nested_structures(source) == {'shippingLabel': 2}


def test_elseif_does_not_nest_under_the_previous_unbraced_loop():
    source = """<?php
    function wrapIndex($index, $size) {
        if ($index >= $size) while ($index >= $size) $index -= $size;
        elseif ($index < 0) while ($index < 0) $index += $size;
        return $index;
    }
    """

    assert php_nested_structures(source) == {'wrapIndex': 2}


def test_elseif_after_unbraced_match_return():
    source = '''<?php
    function deliveryLabel($ready, $pending, $backordered, $method) {
        if ($ready)
            return match ($method) {
                'express' => 'Priority',
                default => 'Ready',
            };
        elseif ($pending) {
            if ($backordered) {
                return 'Backordered';
            }
        }
        return 'Queued';
    }
    '''

    assert php_nested_structures(source) == {'deliveryLabel': 2}


def test_elseif_body_ignores_method_named_if():
    source = """<?php
    function render($view, $ready, $pending) {
        if ($ready) return "Ready";
        elseif ($pending) return $view->IF($pending, "Pending");
    }
    """

    assert php_nested_structures(source) == {'render': 1}


def test_colon_if_keeps_its_level_after_the_first_statement():
    source = """<?php
    function renderRows($rows, $show) {
        if ($show):
            echo '<table>';
            foreach ($rows as $row):
                echo $row;
            endforeach;
        endif;
    }
    """

    assert php_nested_structures(source) == {'renderRows': 2}


def test_colon_foreach_inside_elseif_adds_its_own_level():
    source = """<?php
    function rows($rows, $show, $compact) {
        if ($show):
            echo '<table>';
        elseif ($compact):
            foreach ($rows as $row):
                if ($row) echo $row;
            endforeach;
        endif;
    }
    """

    assert php_nested_structures(source) == {'rows': 3}


def test_unbraced_else_keeps_its_level_inside_a_callback():
    source = """<?php
    function names($items, $strict) {
        if ($strict) return [];
        else return array_map(function ($item) {
            if ($item) return $item->name;
        }, $items);
    }
    """

    assert php_nested_structures(source) == {'names': 2}


@pytest.mark.parametrize('branch', ('elseif', 'ElseIf'))
def test_elseif_after_closing_tag_keeps_its_level_with_a_match_condition(branch):
    source = """<?php
function label($ready, $status, $show) {
    if ($ready) echo "Ready" ?>
<?php BRANCH (match ($status) { "pending" => true, default => false }) {
        if ($show) echo "Pending";
    }
}
""".replace("BRANCH", branch)

    assert php_nested_structures(source) == {'label': 2}


@pytest.mark.parametrize('first', ('{ echo "Ready"; }', 'echo "Ready";'))
@pytest.mark.parametrize('branch', ('else', 'elseif ($pending)'))
def test_closing_tag_does_not_end_the_same_branch_twice(first, branch):
    source = """<?php
function label($ready, $pending, $show) {
    if ($ready) FIRST ?>
<?php BRANCH {
        if ($show) echo "Pending";
    }
}
""".replace('FIRST', first).replace('BRANCH', branch)

    assert php_nested_structures(source) == {'label': 2}


@pytest.mark.parametrize('branch', ('else', 'elseif ($pending)'))
def test_inline_html_keeps_alternative_branches_at_the_same_level(branch):
    source = """<?php
function label($ready, $pending) {
    if ($ready) : ?><b><?php echo "Ready"; ?></b>
    <?php BRANCH : ?><i>Queued</i><?php endif;
}
""".replace('BRANCH', branch)

    assert php_nested_structures(source) == {'label': 1}


def test_closing_tag_ends_a_string_statement_before_else():
    source = """<?php
function label($ready) {
    if ($ready) : echo "Ready"; "done" ?><?php else : echo "Queued"; endif;
}
"""

    assert php_nested_structures(source) == {'label': 1}


def test_mixed_case_else_if_reuses_the_branch_level():
    source = """<?php
function label($ready, $pending, $show) {
    if ($ready) { echo "Ready"; }
    else IF ($pending) { if ($show) echo "Pending"; }
}
"""

    assert php_nested_structures(source) == {'label': 2}


def php_nested_structures(source):
    analyzer = FileAnalyzer(get_extensions(['ns']))
    functions = analyzer.analyze_source_code('shipping.php', source).function_list
    return {function.name: function.max_nested_structures for function in functions}


class TestCppNestedStructures(unittest.TestCase):

    def test_no_structures(self):
        result = process_cpp("int fun(){}")
        self.assertEqual(0, result[0].max_nested_structures)

    def test_if_structure(self):
        result = process_cpp("int fun(){if(a){xx;}}")
        self.assertEqual(1, result[0].max_nested_structures)

    def test_ternary_operator(self):
        """The ternary operator is not a structure."""
        result = process_cpp("int fun(){return (a)?b:c;}")
        self.assertEqual(0, result[0].max_nested_structures)

    def test_forever_loop(self):
        result = process_cpp("int fun(){for(;;){dosomething();}}")
        self.assertEqual(1, result[0].max_nested_structures)

    def test_terminator_in_parentheses(self):
        result = process_cpp("int fun(){for(int a;;){ if (a) return b;}}")
        self.assertEqual(2, result[0].max_nested_structures)

    def test_and_condition_in_if_structure(self):
        result = process_cpp("int fun(){if(a&&b){xx;}}")
        self.assertEqual(1, result[0].max_nested_structures)

    def test_else_if(self):
        """Issue #574: an `else if` chain does not add nesting"""
        result = process_cpp("""
        x c() {
          if (a && b)
            baz();
          else if (c)
            foo();
        }
        """)
        self.assertEqual(1, result[0].max_nested_structures)

    def test_else_if_chain_with_blocks(self):
        result = process_cpp("""
        int chain(int x) {
          if (x == 1) { f(); } else if (x == 2) { g(); } else { h(); }
          return 0;
        }
        """)
        self.assertEqual(1, result[0].max_nested_structures)

    def test_structure_nested_in_else_if_branch(self):
        result = process_cpp("""
        int chain(int x) {
          if (x == 1) { f(); } else if (x == 2) { if (y) g(); }
        }
        """)
        self.assertEqual(2, result[0].max_nested_structures)

    def test_non_r_value_ref_in_body(self):
        result = process_cpp("""
        x c() {
          if (a && b) {
            baz();
          } else {
            foo();
          }
        }
        x a() {
          c = a && b;
        }
        """)
        self.assertEqual(1, result[0].max_nested_structures)
        self.assertEqual(0, result[1].max_nested_structures)

    def test_nested_if_structures(self):
        result = process_cpp("""
        x a() {
          if (a && b)
            if (a != 0)
               a = b;
        }
        """)
        self.assertEqual(2, result[0].max_nested_structures)

    def test_nested_if_structures_in_2_functions(self):
        result = process_cpp("""
        x c() {
          if (a && b) {
            if(a != 0) {
                a = b;
            }
          }
        }
        x a() {
          if (a && b)
            if (a != 0)
               a = b;
        }
        """)
        self.assertEqual(2, result[0].max_nested_structures)
        self.assertEqual(2, result[1].max_nested_structures)

    def test_nested_loop_mixed_brackets(self):
        result = process_cpp("""
        x c() {
          if (a && b) {
            if (a != 0)
              a = b;
          }
        }
        x a() {
          if (a && b)
            if (a != 0) {
               a = b;
            }
        }
        """)
        self.assertEqual(2, result[0].max_nested_structures)
        self.assertEqual(2, result[1].max_nested_structures)

    def test_equal_metric_structures(self):
        result = process_cpp("""
        x c() {
          if (a && b) {
            if(a != 0){
                a = b;
            } else b = a;
          }
          if (a && b){
            if(a != 0)
                a = b;
            else
                b = a;
          }
        }
        """)
        self.assertEqual(2, result[0].max_nested_structures)

    def test_while(self):
        result = process_cpp("""
        x c() {
          while (a && b) {
            if(a != 0){
                a = b;
            }
            while (s) continue;
          }
        }
        """)
        self.assertEqual(2, result[0].max_nested_structures)

    def test_do(self):
        result = process_cpp("""
        x c() {
          do {
            if(a != 0){
                a = b;
            } else {
                b = a;
            }
          } while (a && b);
        }
        """)
        self.assertEqual(2, result[0].max_nested_structures)

    def test_try_catch(self):
        result = process_cpp("""
        x c() {
          try {
            if (a != 0) {
                foo();
            } else {
                bar();
            }
          } catch (auto& err) {}
        }
        x a() {
          try {
            foo();
          } catch (auto& err) {
            if (a != 0) {
                bar();
            } else {
                baz();
            }
          }
        }
        """)
        self.assertEqual(2, result[0].max_nested_structures)
        self.assertEqual(2, result[1].max_nested_structures)

    def test_braceless_nested_if_try_structures(self):
        result = process_cpp("""
        x c() {
          if (a)
            try {
              throw 42;
            } catch(...) {
              if (b) return 42;
            }
        }
        """)
        self.assertEqual(3, result[0].max_nested_structures)

    def test_non_block_if(self):
        result = process_cpp("""
        x c() {
          if (a)
            if(b) {
              {}
              if (c) { if (e) f; }
            }
        }
        """)
        self.assertEqual(4, result[0].max_nested_structures)

    def test_braceless_nested_if_and_for(self):
        result = process_cpp("""
        x c() {
          if (a)
              for (;;)
                if(b) c;
        }
        """)
        self.assertEqual(3, result[0].max_nested_structures)

    def test_braceless_nested_for_try_structures(self):
        result = process_cpp("""
        x c() {
          for (;;)
            try {
              throw 42;
            } catch(...) {
              if (b) return 42;
            }
        }
        """)
        self.assertEqual(3, result[0].max_nested_structures)

    def test_switch_case(self):
        """Switch-Case is one control structure."""
        result = process_cpp("""
        x c() {
          switch (a) {
            case 1:
              if (b && c) break;
            case 0:
            default:
              return;
          }
        }
        """)
        self.assertEqual(2, result[0].max_nested_structures)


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

class TestNestedStructuresAcrossFiles(unittest.TestCase):
    """The CLI reads all files with one extension object, and a file can
    end anywhere: inside a block, or in the condition of a structure."""

    PLAIN_JS = """
    function plainJs(x) {
      if (x) {
        return 1;
      }
      return 2;
    }
    """

    PLAIN_C = """
    int plain(int x) {
      if (x) {
        return 1;
      }
      return 2;
    }
    """

    def test_file_after_a_file_that_ends_inside_a_block(self):
        self.assertEqual([1], self.nested_structures_after(
            ("cut.js", "if (a) {\n  if (b) {\n"), ("c.js", self.PLAIN_JS)))

    def test_file_after_a_file_that_ends_in_a_condition(self):
        self.assertEqual([1], self.nested_structures_after(
            ("cut.c", "int f(int a) {\n  if (g(a"), ("c.c", self.PLAIN_C)))

    def test_file_in_another_language(self):
        self.assertEqual([1], self.nested_structures_after(
            ("cut.c", "int f(int a) {\n  if (a) {\n    while (b) {\n"),
            ("c.js", self.PLAIN_JS)))

    @staticmethod
    def nested_structures_after(first, second):
        analyzer = FileAnalyzer(get_extensions([NestedStructure()]))
        analyzer.analyze_source_code(*first)
        functions = analyzer.analyze_source_code(*second).function_list
        return [f.max_nested_structures for f in functions]


class TestReaderNestedStructureKeywords(unittest.TestCase):

    def setUp(self):
        self.analyzer = FileAnalyzer(get_extensions([NestedStructure()]))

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

    def test_reader_structure_words_do_not_leak_between_files(self):
        self.nested_structures('billing.php', '<?php function amount() { return 10; }')
        result = self.nested_structures('billing.py', """
        def read_receipt(path):
            with open(path) as receipt:
                return receipt.read()
        """)
        self.assertEqual([('read_receipt', 1)], result)

    def nested_structures(self, filename, source):
        result = self.analyzer.analyze_source_code(filename, source)
        return [(function.name, function.max_nested_structures)
                for function in result.function_list]

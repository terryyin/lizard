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


class TestGoNestedStructures(unittest.TestCase):

    def nested_structures(self, code):
        analyzer = FileAnalyzer(get_extensions([NestedStructure()]))
        functions = analyzer.analyze_source_code("a.go", code).function_list
        return [(f.name, f.max_nested_structures) for f in functions]

    def test_for_with_three_clauses(self):
        self.assertEqual([('sum', 2)], self.nested_structures("""
            func sum(n int) int {
                total := 0
                for i := 0; i < n; i++ {
                    if i%2 == 0 {
                        total += i
                    }
                }
                return total
            }
            """))

    def test_if_with_an_initial_statement(self):
        self.assertEqual([('first', 2)], self.nested_structures("""
            func first(m map[string]int) int {
                if v, ok := m["a"]; ok {
                    for v > 10 {
                        v--
                    }
                    return v
                }
                return 0
            }
            """))

    def test_switch_with_an_initial_statement(self):
        self.assertEqual([('kind', 2)], self.nested_structures("""
            func kind(a int) int {
                switch b := a * 2; {
                case b > 10:
                    if a > 7 {
                        return 2
                    }
                }
                return 0
            }
            """))

    def test_select_is_a_structure(self):
        self.assertEqual([('drain', 2)], self.nested_structures("""
            func drain(data <-chan int, done <-chan bool) int {
                total := 0
                for {
                    select {
                    case v := <-data:
                        total += v
                    case <-done:
                        return total
                    }
                }
            }
            """))

    def test_structures_after_a_for_with_three_clauses(self):
        self.assertEqual([('twice', 1)], self.nested_structures("""
            func twice(n int) int {
                total := 0
                for i := 0; i < n; i++ {
                    total += i
                }
                if total > 10 {
                    total = 10
                } else {
                    total = 0
                }
                return total
            }
            """))

    def test_for_over_a_composite_literal(self):
        self.assertEqual([('table', 2), ('sizes', 2)], self.nested_structures("""
            func table(t *testing.T) {
                for _, tt := range []struct {
                    name string
                    ok   bool
                }{
                    {"a", true},
                    {"b", false},
                } {
                    if tt.ok {
                        t.Log(tt.name)
                    }
                }
            }

            func sizes(m map[string][]pkg.Size) int {
                for _, n := range []int{1, 2} {
                    for _, s := range m[key(n)] {
                        return s.n
                    }
                }
                return 0
            }
            """))

    def test_composite_literal_inside_square_brackets_in_a_head(self):
        self.assertEqual([('dirty', 3), ('send', 2)], self.nested_structures("""
            func dirty(f *file, mod string, h string) int {
                for _, m := range f.mods {
                    if !f.status[modSum{mod, h}].dirty {
                        for mod != h {
                            return 1
                        }
                    }
                }
                return 0
            }
            func send(c chan int, a []int) {
                for ; ; c <- a[S{}.i] {
                    if len(a) > 3 {
                        return
                    }
                }
            }
            """))

    def test_do_and_try_are_names(self):
        self.assertEqual([('do', 0), ('run', 1)], self.nested_structures("""
            func do(b int) {}

            func run(c *Client) int {
                if c.try() {
                    return c.do(1)
                }
                return 0
            }
            """))

    def test_function_literal_in_a_head(self):
        self.assertEqual([('anonymous__0', 3), ('visit', 2)], self.nested_structures("""
            func visit(path string) error {
                if err := walk(path, func(done chan struct{}) {
                    for range done {
                        if ready() {
                            return
                        }
                    }
                }); err != nil {
                    for retry() {
                    }
                }
                return nil
            }
            """))

    def test_function_literal_called_in_a_head(self):
        self.assertEqual([('anonymous__0', 2), ('call', 2)], self.nested_structures("""
            func call(a int) {
                if v := func() int {
                    if a > 1 {
                        return 1
                    }
                    return 0
                }(); v > 0 {
                    for v < a {
                        v++
                    }
                }
            }
            """))

    def test_line_break_between_the_statement_and_the_condition(self):
        self.assertEqual([('f', 3), ('g', 1)], self.nested_structures("""
            func f(a []bool) {
                if v := a[0]
                v {
                    if a[1] {
                        if a[2] {
                            return
                        }
                    }
                }
            }
            func g(a []bool) {
                if v := a[0]
                v {
                    return
                }
                if a[1] {
                    return
                }
            }
            """))

    def test_literal_of_an_explicit_type_in_a_head(self):
        for literal in ('[]Set[int]{{1}, {2}}', 'map[string]pkg.Set[int]{"a": {1}}', '[]func(){f1, f2}',
                        '[]func(int) error{f1, f2}', '[]<-chan int{c1, c2}', '[]chan<- int{c1, c2}',
                        '[]struct{ n int }{{1}, {2}}', '[...]int{1, 2}', '[]*Set[int]{{1}}'):
            with self.subTest(literal=literal):
                self.assertEqual([('f', 2)], self.nested_structures("""
                    func f() {
                        for _, x := range %s {
                            if x != nil {
                                use(x)
                            }
                        }
                    }
                    """ % literal))

    def test_function_literal_that_returns_an_inline_type_in_a_head(self):
        self.assertEqual([('anonymous__0', 2), ('f', 2)], self.nested_structures("""
            func f(a, b bool) {
                switch func() interface{} {
                    if a {
                        return 1
                    }
                    return nil
                } {
                case nil:
                    if b {
                        return
                    }
                }
            }
            """))

    def test_switch_on_a_literal(self):
        for literal in ('[2]int{a, b}', 'struct{ a, b int }{a, b}', '[]int{1, 2}[a]', 'map[int]int{1: 1}[a]'):
            with self.subTest(literal=literal):
                self.assertEqual([('f', 2)], self.nested_structures("""
                    func f(a, b int, ok bool) {
                        switch %s {
                        case x:
                            if ok {
                                return
                            }
                        }
                    }
                    """ % literal))

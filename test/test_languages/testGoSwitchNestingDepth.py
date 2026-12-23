import unittest

from .go_helpers import nesting_depths


class TestGoCaseClauseNestingDepth(unittest.TestCase):

    def test_switch_case_ends_before_a_sibling_if(self):
        code = """
        func choose(x int, y bool) {
            switch x {
            case 1: println(x)
            }
            if y { println(x) }
        }
        """
        self.assertEqual({'choose': 1}, nesting_depths(code))

    def test_default_clause_ends_before_a_sibling_for(self):
        code = """
        func choose(x int, queue []string) {
            switch x {
            case 1: println(x)
            default: println(0)
            }
            for _, name := range queue { println(name) }
        }
        """
        self.assertEqual({'choose': 1}, nesting_depths(code))

    def test_select_ends_before_an_if_with_an_initializer(self):
        code = """
        func notify(events chan<- bool, active, verified, cached bool) bool {
            select {
            case events <- true:
            default:
            }
            if ready := active; ready && verified {
                if cached { return true }
            }
            return false
        }
        """
        self.assertEqual({'notify': 2}, nesting_depths(code))

    def test_switch_nested_in_an_if_ends_before_a_sibling_if(self):
        code = """
        func choose(x int, y, online bool) {
            if online {
                switch x {
                case 1: println(x)
                }
                if y { println(x) }
            }
        }
        """
        self.assertEqual({'choose': 2}, nesting_depths(code))

    def test_switch_in_a_function_literal_in_an_if_header(self):
        code = """
        func work(x int, y bool) {
            if err := do(func() {
                switch x {
                case 1: println(x)
                }
                if y { println(x) }
            }); err != nil {
                println(err)
            }
        }
        """
        self.assertEqual({'work': 1, 'anonymous__0': 1}, nesting_depths(code))

    def test_successive_case_clauses_still_stack(self):
        code = """
        func choose(x int, y bool) {
            switch x {
            case 1: println(x)
            case 2:
                if y { println(x) }
            }
        }
        """
        self.assertEqual({'choose': 3}, nesting_depths(code))

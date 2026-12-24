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

    def test_successive_case_clauses_are_siblings(self):
        code = """
        func choose(x int, y bool) {
            switch x {
            case 1: println(x)
            case 2:
                if y { println(x) }
            }
        }
        """
        self.assertEqual({'choose': 2}, nesting_depths(code))


def depth_of(body):
    code = """
    func choose(x int, y bool, c chan int, v interface{}) {
        %s
    }
    """ % body
    return nesting_depths(code)


class TestGoClauseExtent(unittest.TestCase):

    def assert_depth(self, expected, *bodies):
        for body in bodies:
            with self.subTest(body=body):
                self.assertEqual({'choose': expected}, depth_of(body))

    def assert_depth_in_switch(self, expected, *clauses):
        self.assert_depth(expected, *('switch x {\n%s\n}' % c for c in clauses))

    def test_select_clauses_are_siblings(self):
        self.assert_depth(2, """select {
            case <-c: println(x)
            case c <- 1:
                if y { println(x) }
            }""")

    def test_clauses_with_one_call_each_do_not_stack(self):
        clauses = """
            case 1: println(1)
            case 2: println(2)
            case 3: println(3)"""
        self.assert_depth(1, 'switch x {%s\n}' % clauses, 'select {%s\n}' % clauses)

    def test_clause_continues_after_a_block(self):
        self.assert_depth_in_switch(3, """case 1:
                if y { println(x) }
                if y { if y { println(x) } }""")

    def test_clause_continues_after_a_literal(self):
        self.assert_depth_in_switch(2, """case 1:
                v := T{1}
                if y { println(v) }""")

    def test_clause_continues_after_a_semicolon(self):
        self.assert_depth_in_switch(2, 'case 1: println(1); if y { println(x) }')

    def test_clause_continues_after_a_nested_switch(self):
        self.assert_depth_in_switch(2, """case 1:
                switch x {
                case 2: println(2)
                case 3: println(3)
                }
                if y { println(x) }""")

    def test_nested_case_is_inside_the_outer_case(self):
        self.assert_depth_in_switch(3, """case 1:
                switch x {
                case 2:
                    if y { println(x) }
                }""")

    def test_clause_after_a_nested_switch_is_a_sibling_of_the_outer_case(self):
        self.assert_depth_in_switch(2, """case 1:
                switch x {
                case 2: println(2)
                case 3: println(3)
                }
            case 4:
                if y { println(x) }""")

    def test_default_opens_no_level(self):
        self.assert_depth_in_switch(
            1,
            'default:\nif y { println(x) }',
            'case 1: println(1)\ndefault:\nif y { println(x) }')

    def test_case_after_default_opens_a_level(self):
        self.assert_depth_in_switch(2, 'default: println(0)\ncase 1:\nif y { println(x) }')

    def test_case_expressions_do_not_change_the_clause(self):
        self.assert_depth_in_switch(2, *(
            'case 0: println(0)\ncase %s:\nif y { println(x) }' % expression
            for expression in ('1, 2', 'T{1}.n', 'm[key{1, 2}]', 'f(T{1})')))

    def test_fallthrough_ends_with_its_clause(self):
        self.assert_depth_in_switch(2, """case 1:
                fallthrough
            case 2:
                if y { println(x) }""")

    def test_loop_and_if_with_initializers_are_inside_the_clause(self):
        self.assert_depth_in_switch(3, *(
            'case 0: println(0)\ncase 1:\n%s {\nif y { println(x) }\n}' % header
            for header in ('for i := 0; i < x; i++', 'if n := x; n > 0',
                           'for _, n := range []int{1, 2}')))

    def test_switch_headers_do_not_change_the_clauses(self):
        self.assert_depth(2, *(
            '%s {\ncase 1: println(1)\ncase 2:\nif y { println(x) }\n}' % header
            for header in ('switch', 'switch n := x; n', 'switch n := v.(type)',
                           'switch (T{1}).n', 'switch n := f(T{1}); n')))

    def test_statements_after_the_switch_are_at_its_depth(self):
        self.assert_depth(1, *(
            'switch x {%s}\nif y { println(x) }' % clauses
            for clauses in ('', '\ncase 1: println(1)\ncase 2: println(2)\n',
                            '\ncase 1: println(1)\ndefault: println(0)\n')))

    def test_function_literal_in_a_clause_has_its_own_clauses(self):
        self.assertEqual({'choose': 2, 'anonymous__0': 2}, depth_of("""
            switch x {
            case 1:
                do(func() {
                    switch x {
                    case 2: println(2)
                    case 3:
                        if y { println(x) }
                    }
                })
                if y { println(x) }
            }"""))

    def test_function_literal_in_a_case_expression_has_its_own_depth(self):
        self.assertEqual({'choose': 2, 'anonymous__0': 1}, depth_of("""
            switch {
            case g(func() { if y { println(x) } }):
                println(1)
            case y:
                if y { println(x) }
            }"""))

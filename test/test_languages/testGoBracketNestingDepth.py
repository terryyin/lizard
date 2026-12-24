from .go_helpers import HeaderDepthTestCase, functions_with_nesting_depth, nesting_depths


class TestGoBracketsInHeaderNestingDepth(HeaderDepthTestCase):

    def test_brace_inside_brackets_stays_in_the_header(self):
        self.assert_depths_under(
            {'work': 2},
            'if m[key{1, 2}] {',
            'if x := f[struct{}](); x {',
            'if f[interface{ Len() int }](q) {',
            'for i := m[key{1, 2}]; i < 3; i++ {',
            'for i := 0; i < m[key{1, 2}]; i += m[key{3, 4}] {',
            'for _, x := range m[key{1, 2}] {')

    def test_brackets_and_braces_inside_brackets(self):
        self.assert_depths_under(
            {'work': 2},
            'if m[q[key{1}.n]] {',
            'if m[q[0]+key{1}.n] {',
            'if m[key{q[0], n}] {',
            'if m[key{q[0], inner{1}}] {',
            'if m[key{inner{1}, inner{2}}] {',
            'if m[key{1}] == m[key{2}] {',
            'if m[[2]int{1, 2}] || m[key{1}] {',
            'if m[id(key{1})] {')

    def test_header_over_several_lines(self):
        self.assert_depths_under(
            {'work': 2},
            'if m[\nkey{\n1,\n2,\n},\n] {',
            'if x := m[key{1}]\nx {',
            'for i := m[key{1}];\ni < m[key{2}];\ni++ {')

    def test_index_without_a_brace_keeps_its_depth(self):
        self.assert_depths_under({'work': 2}, 'if q[0] {', 'for i := q[0]; i < q[1]; i++ {')

    def test_index_with_a_literal_outside_the_header_keeps_its_depth(self):
        code = """
        func before(m map[key]bool, y bool) {
            v := m[key{1, 2}]
            if v {
                if y { println(1) }
            }
        }
        func inBody(m map[key]bool, y bool) {
            if y {
                v := m[key{1, 2}]
                if v { println(1) }
            }
            if y { println(2) }
        }
        """
        self.assertEqual({'before': 2, 'inBody': 2}, nesting_depths(code))

    def test_body_that_indexes_with_a_literal_in_its_own_header(self):
        code = """
        func work(m map[key]bool, y bool) {
            if m[key{1}] {
                if m[key{2}] {
                    if y { println(1) }
                }
            }
            if y { println(2) }
        }
        """
        self.assertEqual({'work': 3}, nesting_depths(code))


class TestGoFunctionLiteralWithBracketsInHeader(HeaderDepthTestCase):

    def test_literal_that_indexes_with_a_brace(self):
        self.assert_depths_under(
            {'work': 2, 'anonymous__0': 0},
            'if f(func() bool { return m[key{1}] }) {',
            'if g := func() bool { return m[key{1}] }; g() {')

    def test_header_with_brackets_inside_the_literal(self):
        self.assert_depths_under(
            {'work': 2, 'anonymous__0': 2},
            'if f(func() { if m[key{1}] { if y { println(1) } } }) {',
            'if m[func() int { if m[key{1}] { if y { return 2 } }; return 1 }()] {')

    def test_literal_inside_brackets_keeps_its_own_depth(self):
        self.assert_depths_under(
            {'work': 2, 'anonymous__0': 1},
            'if m[func() int { if y { return 2 }; return 1 }()] {',
            'if m[func() int { if y { return 2 }; if a { return 3 }; return 1 }()] {',
            'if m[func() struct{} { if y { println(1) }; return struct{}{} }()] {',
            'for i := m[func() int { for y { println(1) }; return 1 }()]; i < 3; i++ {')

    def test_literal_inside_brackets_when_an_extension_reads_ahead(self):
        code = """
        func work(m map[int]bool, y bool) {
            if m[func() int { if y { if y { return 2 } }; return 1 }()] {
                if y { println(1) }
            }
        }
        """
        functions = functions_with_nesting_depth(code, lambda tokens, _reader: list(tokens))
        self.assertEqual({'work': 2, 'anonymous__0': 2},
                         {f.name: f.max_nesting_depth for f in functions})

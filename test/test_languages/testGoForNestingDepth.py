from .go_helpers import HeaderDepthTestCase, nesting_depths


class TestGoForHeaderNestingDepth(HeaderDepthTestCase):

    def test_header_without_semicolon_or_brace_keeps_its_depth(self):
        self.assert_depths_under({'work': 2}, 'for {', 'for y {', 'for _, x := range q {', 'for range q {')

    def test_semicolons_do_not_end_the_for(self):
        self.assert_depths_under(
            {'work': 2},
            'for i := 0; i < n; i++ {',
            'for ; n > 0; {',
            'for ;; {',
            'for i := 0;\n i < n;\n i++ {')

    def test_literal_with_explicit_type_stays_in_the_header(self):
        self.assert_depths_under(
            {'work': 2},
            'for _, x := range []int{1, 2} {',
            'for range []int{1, 2} {',
            'for _, x := range map[string][]int{"a": {1}, "b": {2}} {',
            'for []bool{y}[0] {',
            'for i := []int{0}[0]; i < [2]int{1, n}[1]; i = []int{n}[0] {')

    def test_conversion_to_a_type_with_braces_stays_in_the_header(self):
        self.assert_depths_under(
            {'work': 2},
            'if interface{}(n) == k {',
            'for interface{}(n) == k {',
            'if x := interface{}(n); x != nil {',
            'if interface{ Len() int }(q) == nil {',
            'for i := interface{}(n); i != nil; {',
            'if struct{ a bool }(v).a {',
            'if []interface{}(v)[0] == nil {',
            'if c := chan struct{}(v); c != nil {')

    def test_function_literal_in_a_conversion_keeps_its_own_depth(self):
        self.assert_depths_under(
            {'work': 2, 'anonymous__0': 1},
            'if v := interface{}(func() { if y { println(1) } }); y {')

    def test_literal_after_a_compound_assignment_stays_in_the_header(self):
        operators = ('+=', '-=', '*=', '/=', '%=', '&=', '|=', '^=', '<<=', '>>=', '&^=')
        for header in ('for i := 0; i < n; i %s []int{1}[0] {', 'if n %s []int{1}[0]; y {'):
            self.assert_depths_under({'work': 2}, *(header % operator for operator in operators))

    def test_braces_inside_parentheses_stay_in_the_header(self):
        self.assert_depths_under(
            {'work': 2},
            'for _, x := range list(Opts{A: 1}) {',
            'for _, x := range (Numbers{1, 2}) {',
            'for i := first(Opts{A: 1}); i < n; i++ {')

    def test_function_literal_in_the_header_keeps_its_own_depth(self):
        self.assert_depths_under(
            {'work': 2, 'anonymous__0': 1},
            'for i := g(func() { if y { println(1) } }); i < n; i++ {',
            'for i := 0; i < g(func() { if y { println(1) } }); i++ {',
            'for next := func() { if y { println(1) } }; n > 0; next() {')

    def test_header_inside_the_header_of_another_statement(self):
        self.assert_depths_under(
            {'work': 2, 'anonymous__0': 2},
            'if err := do(func() { for i := 0; i < n; i++ { if y { println(i) } } }); err != nil {',
            'for i := g(func() { if v, ok := m["a"]; ok { if y { println(v) } } }); i < n; i++ {',
            'for i := g(func() { for _, x := range []int{1} { if y { println(x) } } }); i < n; i++ {')

    def test_for_and_if_headers_nest_in_each_other(self):
        code = """
        func work(n int, m map[string]int, y bool) {
            for i := 0; i < n; i++ {
                if v, ok := m["a"]; ok {
                    for _, x := range []int{i, v} {
                        if y { println(x) }
                    }
                }
            }
        }
        """
        self.assertEqual({'work': 4}, nesting_depths(code))

    def test_level_ends_with_the_body(self):
        for header in ('for i := 0; i < n; i++ {', 'for _, x := range []int{1, 2} {'):
            with self.subTest(header=header):
                code = """
                func work(n int, y bool) {
                    %s println(n) }
                    if y {
                        if y { println(n) }
                    }
                }
                """ % header
                self.assertEqual({'work': 2}, nesting_depths(code))

import unittest

from lizard import FileAnalyzer, get_extensions


def analyze(code):
    analyzer = FileAnalyzer(get_extensions(['nd']))
    return analyzer.analyze_source_code('work.go', 'package work\n' + code).function_list


def nesting_depths(code):
    return {f.name: f.max_nesting_depth for f in analyze(code)}


def depth_under(header):
    code = """
    func work(queue []string, m map[string]bool, k string, a, online bool) {
        %s
            if online { println(k) }
        }
    }
    """ % header
    return nesting_depths(code)


class TestGoIfHeaderNestingDepth(unittest.TestCase):

    def test_plain_nested_if_keeps_its_depth(self):
        self.assertEqual({'work': 2}, depth_under('if a {'))

    def test_initializer_semicolon_does_not_end_the_if(self):
        code = """
        func send(queue []string, online bool) {
            if n := len(queue); n > 0 {
                if online { println(queue[0]) }
            }
        }
        """
        self.assertEqual({'send': 2}, nesting_depths(code))

    def test_initializer_with_two_names(self):
        self.assertEqual({'work': 2}, depth_under('if v, ok := m[k]; ok {'))

    def test_literal_with_explicit_type_in_the_initializer(self):
        self.assertEqual({'work': 2}, depth_under('if cfg := []bool{a}; cfg[0] {'))

    def test_literal_with_explicit_type_in_the_condition(self):
        self.assertEqual({'work': 2}, depth_under('if []bool{a}[0] {'))

    def test_literal_passed_to_a_call_in_the_initializer(self):
        self.assertEqual({'work': 2}, depth_under('if err := run(Opts{A: 1}); err != nil {'))

    def test_conversion_to_a_slice_type_keeps_its_depth(self):
        self.assertEqual({'work': 2}, depth_under('if []byte(k)[0] == 1 {'))

    def test_function_literal_in_a_call_keeps_its_own_depth(self):
        code = """
        func work(y, online bool) {
            if err := do(func() { if y { println(1) } }); err != nil {
                if online { println(2) }
            }
        }
        """
        self.assertEqual({'work': 2, 'anonymous__0': 1}, nesting_depths(code))

    def test_if_with_initializer_is_followed_by_a_sibling(self):
        code = """
        func work(m map[string]int, k string) {
            if v, ok := m[k]; ok { println(v) }
            if v, ok := m[k]; ok { println(v) }
        }
        """
        self.assertEqual({'work': 1}, nesting_depths(code))

    def test_statements_before_nested_ifs_keep_their_depth(self):
        code = """
        func work(y bool) {
            a := 1; b := 2
            if y { if a > b { println(a) } }
        }
        """
        self.assertEqual({'work': 2}, nesting_depths(code))

    def test_initializer_after_an_earlier_logical_expression(self):
        code = """
        func choose(active, verified, cached bool) bool {
            earlier := active && verified
            if ready := cached; ready {
                if active { return true }
            }
            return earlier
        }

        func chooseSlice(active, checked, verified, cached bool) bool {
            if cfg := []bool{active}; cfg[0] && (checked || verified) && cached {
                if checked { return true }
            }
            return false
        }
        """
        self.assertEqual({'choose': 2, 'chooseSlice': 2}, nesting_depths(code))

    def test_composite_types_and_comparison_operands_in_the_condition(self):
        code = """
        func fromMap(ready, cached, enabled, online bool, key string) {
            if map
                [string]bool{key: ready && cached}[key] && enabled {
                if online { println(key) }
            }
        }
        func fromStruct(ready, cached, enabled, online bool) {
            if struct{ active bool }{active: ready && cached}.active && enabled {
                if online { println("online") }
            }
        }
        func nestedPlans(ready, cached, online bool) {
            if [][]bool{{ready}}[0][0] && []bool{cached}[0] {
                if online { println("online") }
            }
        }
        func samePlans(ready, cached, enabled, online bool) {
            if [1]bool{true} == [1]bool{ready && cached} && enabled {
                if online { println("online") }
            }
        }
        """
        self.assertEqual({'fromMap': 2, 'fromStruct': 2, 'nestedPlans': 2, 'samePlans': 2},
                         nesting_depths(code))

    def test_literal_with_logical_operators_in_the_condition(self):
        code = """
        func allowed(a, b, c, fallback, cached bool) bool {
            if []bool{a && b, c}[0] && fallback {
                if cached { return true }
            }
            return false
        }

        func allowedAt(a, b, c, fallback, cached bool) bool {
            if slot := 0; [2]bool{a && b, c}[slot] && fallback {
                if cached { return true }
            }
            return false
        }

        func allowedBy(a, b, c, cached bool) bool {
            if a && []struct{ Ready bool }{{b && c}}[0].Ready {
                if cached { return true }
            }
            return false
        }
        """
        self.assertEqual({'allowed': 2, 'allowedAt': 2, 'allowedBy': 2}, nesting_depths(code))

    def test_logical_operators_add_no_level(self):
        code = """
        type Job struct { Active, Enabled bool }

        func schedule(jobs []Job, cached, forced bool) bool {
            if len(jobs) > 0 && (jobs[0].Active || cached) && forced {
                return true
            }
            return false
        }

        func scheduleFirst(jobs []Job, cached, forced bool) bool {
            if first := jobs[0]; (first.Active && first.Enabled) || cached && forced {
                if first.Enabled { return true }
            }
            return false
        }
        """
        self.assertEqual({'schedule': 1, 'scheduleFirst': 2}, nesting_depths(code))

    def test_sibling_if_after_a_line_break_ends_the_initializer(self):
        code = """func serve(cache map[string]bool, key string, enabled bool) {
            if ready := cache[key]
                ready && enabled {
                println(key)
            }
            if enabled { println("enabled") }
        }
        func next() {}
        """
        self.assertEqual([('serve', 1, 2, 8), ('next', 0, 9, 9)],
                         [(f.name, f.max_nesting_depth, f.start_line, f.end_line) for f in analyze(code)])

    def test_literal_after_a_line_break_ends_the_initializer(self):
        for separator in ('\n', '/* use the first\nentry */'):
            with self.subTest(separator=separator):
                code = """
                func publish(active, enabled bool) {
                    if ready := active%s []bool{ready}[0] {
                        if enabled { println("ready") }
                    }
                }
                """ % separator
                self.assertEqual({'publish': 2}, nesting_depths(code))


class TestGoFunctionLiteralInIfHeader(unittest.TestCase):

    def test_sibling_ifs_in_the_literal_stay_siblings(self):
        code = """
        func work(y, online bool) {
            if err := do(func() {
                if y { println(1) }
                if online { println(2) }
            }); err != nil {
                println(3)
            }
        }
        """
        self.assertEqual({'work': 1, 'anonymous__0': 1}, nesting_depths(code))

    def test_literal_has_the_depth_it_has_outside_a_header(self):
        literal = 'func(n int) { for i := 0; i < n; i++ { if i > 1 { println(i) } } }'
        outside = nesting_depths('func work() { err := do(%s); println(err) }' % literal)
        inside = nesting_depths('func work() { if err := do(%s); err != nil { println(err) } }' % literal)
        self.assertEqual({'work': 0, 'anonymous__0': 1}, outside)
        self.assertEqual(outside['anonymous__0'], inside['anonymous__0'])
        self.assertEqual(1, inside['work'])

    def test_literal_in_the_initializer_keeps_the_nested_if_at_two(self):
        code = """
        func work(y, online bool) {
            if g := func() bool { return y }; g() {
                if online { println(1) }
            }
        }
        """
        self.assertEqual({'work': 2, 'anonymous__0': 0}, nesting_depths(code))

import unittest
import inspect
from lizard import FileInfoBuilder, analyze_file, FileAnalyzer, get_extensions
from lizard_languages.go import GoReader


def get_go_function_list(source_code):
    return analyze_file.analyze_source_code(
        "a.go", source_code).function_list


class Test_parser_for_Go(unittest.TestCase):

    def test_custom_reader_can_override_the_tokenizer(self):
        class CustomGoReader(GoReader):
            @staticmethod
            def generate_tokens(source_code, addition='', token_class=None):
                return GoReader.generate_tokens(source_code, addition + r'|<-', token_class)

        reader = CustomGoReader(FileInfoBuilder('work.go'))

        tokens = list(reader.generate_tokens('value := <-ch'))

        self.assertIn('<-', tokens)

    def test_empty(self):
        functions = get_go_function_list("")
        self.assertEqual(0, len(functions))

    def test_no_function(self):
        result = get_go_function_list('''
        for name, ok := range names; ok {
                print("Hello, \\(name)!")
            }
                ''')
        self.assertEqual(0, len(result))

    def test_one_function(self):
        result = get_go_function_list('''
            func sayGoodbye() { }
                ''')
        self.assertEqual(1, len(result))
        self.assertEqual("sayGoodbye", result[0].name)
        self.assertEqual(0, result[0].parameter_count)
        self.assertEqual(1, result[0].cyclomatic_complexity)

    def test_one_with_parameter(self):
        result = get_go_function_list('''
            func sayGoodbye(personName string, alreadyGreeted chan bool) { }
                ''')
        self.assertEqual(1, len(result))
        self.assertEqual("sayGoodbye", result[0].name)
        self.assertEqual(2, result[0].parameter_count)

    def test_one_function_with_return_value(self):
        result = get_go_function_list('''
            func sayGoodbye() string { }
                ''')
        self.assertEqual(1, len(result))
        self.assertEqual("sayGoodbye", result[0].name)

    def test_one_function_with_two_return_values(self):
        result = get_go_function_list('''
            func sayGoodbye(p int) (string, error) { }
                ''')
        self.assertEqual(1, len(result))
        self.assertEqual("sayGoodbye", result[0].name)
        self.assertEqual(1, result[0].parameter_count)

    def test_one_function_defined_on_a_struct(self):
        result = get_go_function_list('''
            func (s Stru) sayGoodbye(){ }
                ''')
        self.assertEqual(1, len(result))
        self.assertEqual("sayGoodbye", result[0].name)
        self.assertEqual("(s Stru)sayGoodbye", result[0].long_name)

    def test_one_function_with_complexity(self):
        result = get_go_function_list('''
            func sayGoodbye() { if ++diceRoll == 7 { diceRoll = 1 }}
                ''')
        self.assertEqual(2, result[0].cyclomatic_complexity)

    def test_one_function_with_return_empty_interface(self):
        result = get_go_function_list('''
            func sayGoodbye() interface{} {
                if ++diceRoll == 7 { diceRoll = 1 }
            }
                ''')
        self.assertEqual(1, len(result))
        self.assertEqual("sayGoodbye", result[0].name)
        self.assertEqual(3, result[0].length)

    def test_nest_function(self):
        result = get_go_function_list('''
            func sayGoodbye() {
                f1 := func() {}
                f2 := func(n int) {}
                f3 := func() int {
                    return 0
                }
            }
                ''')
        self.assertEqual(4, len(result))

        self.assertEqual("anonymous__0", result[0].name)
        self.assertEqual("anonymous__0", result[0].long_name)
        self.assertEqual(1, result[0].length)

        self.assertEqual("anonymous__1", result[1].name)
        self.assertEqual("anonymous__1 n int", result[1].long_name)
        self.assertEqual(1, result[1].length)
        self.assertEqual(['n int'], result[1].full_parameters)

        self.assertEqual("anonymous__2", result[2].name)
        self.assertEqual("anonymous__2", result[2].long_name)
        self.assertEqual(3, result[2].length)

        self.assertEqual("sayGoodbye", result[3].name)
        self.assertEqual(7, result[3].length)

    def test_interface(self):
        result = get_go_function_list('''
			type geometry interface{
					 area()  float64
					 perim()  float64
			 }
            func sayGoodbye() { }
                ''')
        self.assertEqual(1, len(result))
        self.assertEqual("sayGoodbye", result[0].name)

    def test_interface_followed_by_a_class(self):
        result = get_go_function_list('''
			type geometry interface{
					 area()  float64
					 perim()  float64
			 }
            class c { }
                ''')
        self.assertEqual(0, len(result))

    def test_struct_with_func_followed_by_function_with_receiver(self):
        result = get_go_function_list('''
            type Geometry struct {
                isEqual func(float64, float64) error
            }

            func (g *Geometry) sayGoodbye() { }
                ''')

        self.assertEqual(1, len(result))
        self.assertEqual("sayGoodbye", result[0].name)

    def test_interface_with_func_followed_by_function_with_receiver(self):
        result = get_go_function_list('''
            type MyComparator struct{}

            type Comparator interface {
                Handle(func(int) string)
            }

            func (m MyComparator) Handle(f func(int) string) {}
                ''')

        self.assertEqual(1, len(result))
        self.assertEqual("Handle", result[0].name)

    def test_sql_query_with_question_marks(self):
        result = get_go_function_list('''
            func getQuery(dbIndex uint32, tbIndex uint32) string {
                query := fmt.Sprintf(`INSERT INTO online_docs_%d.online_docs_notify_%d
                (a, b, c, d, e, f, g, h, i, j)
                VALUES (?, ?, ?, ?, ?, ?, ?, FROM_UNIXTIME(?), ?, %d)`,
                dbIndex, tbIndex, notifyStatusNew)
                return query
            }
                ''')
        self.assertEqual(1, len(result))
        self.assertEqual("getQuery", result[0].name)
        self.assertEqual(1, result[0].cyclomatic_complexity)

    def test_generic_function_with_type_param(self):
        result = get_go_function_list('''
            func Map[T any](x T) T { return x }
                ''')
        self.assertEqual(1, len(result))
        self.assertEqual("Map", result[0].name)
        self.assertEqual(1, result[0].parameter_count)

    def test_generic_function_with_multiple_type_params(self):
        result = get_go_function_list('''
            func Reduce[T any, U any](xs []T, acc U) U { return acc }
                ''')
        self.assertEqual(1, len(result))
        self.assertEqual("Reduce", result[0].name)
        self.assertEqual(2, result[0].parameter_count)

    def test_generic_function_with_nested_slice_constraint(self):
        result = get_go_function_list('''
            func Clone[S ~[]E, E any](s S) S { return s }
                ''')
        self.assertEqual(1, len(result))
        self.assertEqual("Clone", result[0].name)
        self.assertEqual(1, result[0].parameter_count)

    def test_generic_method_with_receiver(self):
        result = get_go_function_list('''
            func (r *Box) Get[T any](x T) T { return x }
                ''')
        self.assertEqual(1, len(result))
        self.assertEqual("Get", result[0].name)
        self.assertEqual(1, result[0].parameter_count)


class TestGoNestingDepth(unittest.TestCase):

    def test_switch_case_ends_before_a_sibling_if(self):
        code = """
        package work
        func choose(x int, y bool) {
            switch x {
            case 1: println(x)
            }
            if y { println(x) }
        }
        """
        analyzer = self.createTestContext()

        functions = analyzer.analyze_source_code('work.go', code).function_list

        self.assertEqual([('choose', 1)], [(f.name, f.max_nesting_depth) for f in functions])

    def test_multiline_map_return_keeps_the_function_literal(self):
        code = """
        package work
        func makeMap(y bool) {
            g := func() map
            [string]int {
                if y { return nil }
                return map[string]int{}
            }
            _ = g
        }
        """
        analyzer = self.createTestContext()

        functions = analyzer.analyze_source_code('work.go', code).function_list

        self.assertEqual([('anonymous__0', 2, 1), ('makeMap', 1, 0)],
                         [(f.name, f.cyclomatic_complexity, f.max_nesting_depth) for f in functions])

    def test_if_test_keeps_composite_types_and_comparison_operands(self):
        code = """
        package work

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
        analyzer = self.createTestContext()

        functions = analyzer.analyze_source_code('work.go', code).function_list

        self.assertEqual([('fromMap', 2), ('fromStruct', 2), ('nestedPlans', 2), ('samePlans', 2)],
                         [(f.name, f.max_nesting_depth) for f in functions])

    def test_if_body_starts_after_boolean_composite_literal(self):
        code = """
        package work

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
        analyzer = self.createTestContext()

        functions = analyzer.analyze_source_code('work.go', code).function_list

        self.assertEqual([('allowed', 2), ('allowedAt', 2), ('allowedBy', 2)],
                         [(f.name, f.max_nesting_depth) for f in functions])

    def test_if_initializer_keeps_only_its_own_levels(self):
        code = """
        package work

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
        analyzer = self.createTestContext()

        functions = analyzer.analyze_source_code('work.go', code).function_list

        self.assertEqual([('notify', 2), ('choose', 2), ('chooseSlice', 2)],
                         [(f.name, f.max_nesting_depth) for f in functions])

    def test_if_condition_ignores_logical_operators(self):
        code = """
        package work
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
        analyzer = self.createTestContext()

        functions = analyzer.analyze_source_code('work.go', code).function_list

        self.assertEqual([('schedule', 1), ('scheduleFirst', 2)],
                         [(f.name, f.max_nesting_depth) for f in functions])

    def test_sibling_if_after_an_implicit_initializer_semicolon(self):
        code = """package work
        func serve(cache map[string]bool, key string, enabled bool) {
            if ready := cache[key]
                ready && enabled {
                println(key)
            }
            if enabled { println("enabled") }
        }
        func next() {}
        """
        analyzer = self.createTestContext()

        functions = analyzer.analyze_source_code('work.go', code).function_list

        self.assertEqual([('serve', 1, 2, 8), ('next', 0, 9, 9)],
                         [(f.name, f.max_nesting_depth, f.start_line, f.end_line) for f in functions])

    def test_literal_after_an_implicit_initializer_semicolon(self):
        for separator in ('\n', '/* use the first\nentry */'):
            with self.subTest(separator=separator):
                code = f"""package work
                func publish(active, enabled bool) {{
                    if ready := active{separator} []bool{{ready}}[0] {{
                        if enabled {{ println("ready") }}
                    }}
                }}
                """
                analyzer = self.createTestContext()

                functions = analyzer.analyze_source_code('work.go', code).function_list

                self.assertEqual([2], [f.max_nesting_depth for f in functions])

    def test_literal_when_an_extension_reads_ahead(self):
        def buffer_all(tokens, _reader):
            return list(tokens)

        def read_ahead(tokens, _reader):
            tokens = iter(tokens)
            previous = next(tokens)
            for token in tokens:
                yield previous
                previous = token
            yield previous

        code = '''package work
        func publish(active, enabled bool) {
            if []bool{active}[0] {
                if enabled { println("ready") }
            }
        }
        func next() {}
        '''
        for processor in (buffer_all, read_ahead):
            with self.subTest(processor=processor.__name__):
                analyzer = self.createTestContext(processor)

                functions = analyzer.analyze_source_code('work.go', code).function_list

                self.assertEqual([('publish', 2), ('next', 0)],
                                 [(f.name, f.max_nesting_depth) for f in functions])

    def createTestContext(self, *extensions):
        return FileAnalyzer(get_extensions([*extensions, 'nd']))

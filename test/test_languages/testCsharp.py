import unittest
from lizard import analyze_file, FileAnalyzer, FileInfoBuilder, get_extensions
from lizard_languages.csharp import _CSharpNestingStackStates


def get_csharp_fileinfo(source_code):
    return analyze_file.analyze_source_code("a.cs", source_code)


def get_csharp_function_list(source_code):
    return get_csharp_fileinfo(source_code).function_list


class TestCsharp(unittest.TestCase):

    def test_long_name_includes_namespace_and_enclosing_types(self):
        functions = get_csharp_function_list('''namespace Storage {
            class Cache {
                struct Entry { void Read() {} }
                void Clear() {}
            }
        }''')

        self.assertEqual(['Storage::Cache::Entry::Read()', 'Storage::Cache::Clear()'],
                         [f.long_name for f in functions])

    def test_nesting_respects_subclass_type_keywords(self):
        class InterfaceNesting(_CSharpNestingStackStates):
            _TYPE_KEYWORDS = _CSharpNestingStackStates._TYPE_KEYWORDS + ('interface',)

        context = FileInfoBuilder('cache.cs')
        nesting = InterfaceNesting(context)
        for token in ('interface', 'ICache', '{'):
            nesting(token)

        self.assertEqual('ICache::Clear', context.with_namespace('Clear'))

    def test_query_where_does_not_confirm_the_range_call(self):
        for predicate, projection in (
                ('n > 3', 'new { Number = n }'),
                ('Enumerable.Range(1, 3).Any(m => n == m)', 'n')):
            with self.subTest(predicate=predicate):
                functions = get_csharp_function_list(f'''using System.Linq;
                    class Cache {{
                        static readonly object Values =
                            from n in Enumerable.Range(1, 10)
                            where {predicate}
                            select {projection};
                        static int Live() {{ return 2; }}
                    }}''')
                self.assertEqual(['Cache::Live'], [f.name for f in functions])

    def test_constraint_does_not_turn_the_following_setter_into_a_function(self):
        functions = get_csharp_function_list('''class Cache {
            static T Read<T>(T a) where T : class => a;
            static int Default { get; set; }
            static int Live() { return 2; }
        }''')
        self.assertIn('Cache::Live', [f.name for f in functions])
        self.assertNotIn('Cache::set', [f.name for f in functions])

    def test_constrained_generic_methods_are_reported(self):
        for implementation in (
                '{ if (a == null) return a; return a; }',
                '=> a == null ? a : a;'):
            for constraint in (
                    'class', 'struct', 'IFoo', 'new()',
                    'class where U : IComparable<U>, new()'):
                with self.subTest(implementation=implementation,
                                  constraint=constraint):
                    functions = get_csharp_function_list(f'''class Cache {{
                        T Read<T, U>(T a) where T : {constraint} {implementation}
                        static int Live() {{ return 2; }}
                    }}''')
                    self.assertEqual(
                        [('Cache::Read<T,U>', 2), ('Cache::Live', 1)],
                        [(f.name, f.cyclomatic_complexity)
                         for f in functions])

    def test_expression_body_ends_only_its_own_member(self):
        for body in (
                'a;\n static int Default { get; set; }',
                'new { X = a };',
                '() => { if (a) return 1; return 2; };'):
            with self.subTest(body=body):
                functions = get_csharp_function_list(f'''class Cache {{
                    static object Read(T a) => {body}
                    static int Live() {{ return 2; }}
                }}''')
                self.assertEqual(
                    ['Cache::Read', 'Cache::Live'],
                    [f.name for f in functions])

    def test_expression_constructor_after_initializer_keeps_next_method(self):
        source = '''class Job : System.Exception
{
    public Job(string message) : base(message.Trim()) => Source = message;
    public Job() : this("unknown") => Source = "job";
    public string Read() { return Source; }
}'''

        functions = get_csharp_function_list(source)

        self.assertEqual([('Job::Job', 3, 3), ('Job::Job', 4, 4), ('Job::Read', 5, 5)],
                         [(f.name, f.start_line, f.end_line) for f in functions])

    def test_expression_property_does_not_report_object_constructor_call(self):
        source = '''class Job
{
    int count;
    Job Copy => new Job() { count = count };
    int Read() => count;
}'''

        functions = get_csharp_function_list(source)

        self.assertEqual([('Job::Read', 5, 5)],
                         [(f.name, f.start_line, f.end_line) for f in functions])

    def test_lambda_in_field_initializer_keeps_next_method(self):
        source = '''class Job
{
    public System.Func<int> Read;
    static Job Empty = new Job { Read = () => 0 };
    int Next() => 2;
}'''

        functions = get_csharp_function_list(source)

        self.assertEqual([('Job::Next', 5, 5)],
                         [(f.name, f.start_line, f.end_line) for f in functions])

    def test_expression_lambda_branches_share_a_closing_brace(self):
        source = '''using System;
class Job
{
    Func<int> Build() =>
        () =>
#if DEBUG
#if VERBOSE
        { int count = 3;
#else
        { int count = 2;
#endif
#elif TRACE
        { int count = 1;
#else
        { int count = 0;
#endif
            return count;
        };
    int Next() => 1;
}'''
        functions = get_csharp_function_list(source)
        self.assertEqual([('Job::Build', 4, 18), ('Job::Next', 19, 19)], [
            (f.name, f.start_line, f.end_line) for f in functions])

    def test_expression_property_keeps_outer_if_for_the_next_lambda(self):
        source = '''using System;
class Job
{
#if NET6
    int P => 1;
    Func<int> F => () => {
#else
    int P => 2;
    Func<int> F => () => {
#endif
        return 0;
    };
    int Next() => 1;
    int Last() { return 2; }
}'''

        functions = get_csharp_function_list(source)

        self.assertEqual([('Job::Next', 13, 13), ('Job::Last', 14, 14)],
                         [(f.name, f.start_line, f.end_line) for f in functions])

    def test_branch_from_finished_lambda_keeps_the_next_lambda_in_its_class(self):
        for parameters in ('()', ''):
            with self.subTest(parameters=parameters):
                source = f'''using System;
namespace N {{
class Job
{{
    Func<int> F{parameters} => () => {{
#if DEBUG
        return 1;
    }};
    Func<int> G{parameters} => () => {{
#elif TRACE
        return 2;
    }};
    Func<int> G{parameters} => () => {{
#else
        return 3;
    }};
    Func<int> G{parameters} => () => {{
#endif
        return 4;
    }};
    int Next() => 5;
    int Last() {{ return 6; }}
}}
class Other
{{
    int After() {{ return 7; }}
}}
}}'''
                methods = [('Job::F', 5, 8), ('Job::G', 9, 12),
                           ('Job::G', 13, 16), ('Job::G', 17, 20)] if parameters else []

                functions = get_csharp_function_list(source)

                self.assertEqual(
                    methods + [('Job::Next', 21, 21), ('Job::Last', 22, 22), ('Other::After', 26, 26)],
                    [(f.name, f.start_line, f.end_line) for f in functions])

    def test_inner_branches_end_the_lambda_before_an_alternative_method(self):
        source = '''using System;
class Job
{
#if X
    Func<int> F() => () => {
#if B
        return 1;
    };
#else
        return 3;
    };
#endif
#else
    int F() { if (true) return 0; return 1; }
#endif
    int Next() { return 3; }
    int Mid() => 4;
    int Last() { return 4; }
}'''

        functions = get_csharp_function_list(source)

        self.assertEqual(
            [('Job::F', 5, 11, 2), ('Job::F', 14, 14, 2), ('Job::Next', 16, 16, 1),
             ('Job::Mid', 17, 17, 1), ('Job::Last', 18, 18, 1)],
            [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity) for f in functions])

    def test_conditional_branches_can_supply_the_method_arrow(self):
        source = '''using System;
class Job
{
    Func<int> Build()
#if DEBUG
        => () => {
            var count = 2;
#else
        => () => {
            var count = 3;
#endif
            return count;
        };
    int Next() => 1;
}'''
        functions = get_csharp_function_list(source)
        self.assertEqual([('Job::Build', 4, 13), ('Job::Next', 14, 14)], [
            (f.name, f.start_line, f.end_line) for f in functions])

    def test_alternate_expression_terminators_keep_the_enclosing_class(self):
        source = '''using System;
class Job
{
    static Func<int> Build()
#if DEBUG
        => () => { int count = 10;
#else
        => () => { int count = 20;
#endif
#if DEBUG
            return count;
        };
#elif TRACE
            return count + 1;
        };
#else
#error Define DEBUG or TRACE
#endif
    static int Next() => 1;
    static void Main() => Console.WriteLine(Build()() + Next());
}'''
        functions = get_csharp_function_list(source)
        self.assertEqual([('Job::Build', 4, 15), ('Job::Next', 19, 19), ('Job::Main', 20, 20)], [
            (f.name, f.start_line, f.end_line) for f in functions])

    def test_expression_closes_after_an_error_only_branch(self):
        source = '''class Job
{
    System.Func<int> Build() => () => {
#if !DEBUG
#error Define DEBUG
#else
        return 1;
    };
#endif
    int Next() => 1;
}'''

        functions = get_csharp_function_list(source)

        self.assertEqual([('Job::Build', 3, 8), ('Job::Next', 10, 10)],
                         [(f.name, f.start_line, f.end_line) for f in functions])

    def test_unbraced_conditional_calls_keep_following_methods(self):
        source = '''class Job
{
    int Read() =>
#if DEBUG
        Next();
#elif TRACE
        Next() + 1;
#else
#error Define DEBUG or TRACE
#endif
    int Next() => 1;
}'''
        functions = get_csharp_function_list(source)
        self.assertEqual([('Job::Read', 3, 5), ('Job::Next', 11, 11)], [
            (f.name, f.start_line, f.end_line) for f in functions])

    def test_function_with_one(self):
        result = get_csharp_function_list('''
            public void Method()
            {
                Console.WriteLine("Hello World!");
            }
        ''')
        self.assertEqual(1, result[0].cyclomatic_complexity)

    def test_template_identifier_does_not_change_method_boundaries(self):
        source = """
class Renderer
{
    static string[] Formats(string template)
    {
        return new[] { template };
    }
    static bool NeedsPadding(int template, int width)
    {
        return template < width;
    }
    static int Count() { return 1; }
}
"""
        functions = get_csharp_function_list(source)
        self.assertEqual([
            ('Renderer::Formats', 4, 7),
            ('Renderer::NeedsPadding', 8, 11),
            ('Renderer::Count', 12, 12),
        ], [(f.name, f.start_line, f.end_line) for f in functions])

    def test_function_with_two(self):
        result = get_csharp_function_list('''
            void Method(bool condition)
            {
                if (condition)
                {
                    Console.WriteLine("Hello World!");
                }
            }
        ''')
        self.assertEqual(2, result[0].cyclomatic_complexity)

    def test_function_with_three(self):
        result = get_csharp_function_list('''
            public void Method(bool condition1, bool condition2)
            {
                if (condition1 || condition2)
                {
                    Console.WriteLine("Hello World!");
                }
            }
        ''')
        self.assertEqual(3, result[0].cyclomatic_complexity)

    def test_function_with_eight(self):
        result = get_csharp_function_list('''
            public void Method(DayOfWeek day)
            {

                    switch (day)
                    {
                        case DayOfWeek.Monday:
                            Console.WriteLine("Today is Monday!");
                            break;
                        case DayOfWeek.Tuesday:
                            Console.WriteLine("Today is Tuesday!");
                            break;
                        case DayOfWeek.Wednesday:
                            Console.WriteLine("Today is Wednesday!");
                            break;
                        case DayOfWeek.Thursday:
                            Console.WriteLine("Today is Thursday!");
                            break;
                        case DayOfWeek.Friday:
                            Console.WriteLine("Today is Friday!");
                            break;
                        case DayOfWeek.Saturday:
                            Console.WriteLine("Today is Saturday!");
                            break;
                        case DayOfWeek.Sunday:
                            Console.WriteLine("Today is Sunday!");
                            break;
                    }
                }

            }
        ''')
        self.assertEqual(8, result[0].cyclomatic_complexity)

    def test_null_coalescing_operator(self):
        result = get_csharp_function_list('''
            public void Method()
            {
                a ?? b;
            }
        ''')
        self.assertEqual(2, result[0].cyclomatic_complexity)

    def test_nullable_nested_type_argument_is_no_condition(self):
        result = get_csharp_function_list('''
            public void Method()
            {
                Dictionary<string, List<int>?> groups = new Dictionary<string, List<int>?>();
            }
        ''')
        self.assertEqual(1, result[0].cyclomatic_complexity)

    def test_primary_constructor_vs_traditional(self):
        # Test with primary constructor
        result_primary = get_csharp_function_list('''
            public class WorkspaceHeader(ILocator locator)
            {
                public void Method() { }
            }
        ''')
        
        # Test with traditional constructor
        result_traditional = get_csharp_function_list('''
            public class WorkspaceHeader
            {
                private readonly ILocator _locator;

                public WorkspaceHeader(ILocator locator)
                {
                    _locator = locator;
                }

                public void Method() { }
            }
        ''')

        # Both should have the same number of functions (just Method)
        self.assertEqual(1, len(result_primary), 
                       "Primary constructor should not be counted as a separate function")
        self.assertEqual(2, len(result_traditional), 
                       "Traditional constructor should be counted as one function")
        
        # Both Method functions should have complexity of 1
        self.assertEqual("WorkspaceHeader::Method", result_primary[0].name,
                       "Primary constructor version should only have Method function")
        self.assertEqual(1, result_primary[0].cyclomatic_complexity,
                       "Method should have complexity of 1")

        # Check traditional constructor version - first list all functions for better debugging
        function_names = [f.name for f in result_traditional]
        self.assertIn("WorkspaceHeader::Method", function_names,
                     f"Expected to find 'WorkspaceHeader::Method' function but only found these functions: {function_names}")
        self.assertIn("WorkspaceHeader::WorkspaceHeader", function_names,
                     f"Expected to find 'WorkspaceHeader::WorkspaceHeader' constructor but only found these functions: {function_names}")

        method_func = next(f for f in result_traditional if f.name == "WorkspaceHeader::Method")
        constructor_func = next(f for f in result_traditional if f.name == "WorkspaceHeader::WorkspaceHeader")
        
        self.assertEqual(1, method_func.cyclomatic_complexity,
                       "Method should have complexity of 1")
        self.assertEqual(1, constructor_func.cyclomatic_complexity,
                       "Constructor should have complexity of 1")

    def test_expression_bodied_methods(self):
        """Test that expression-bodied methods (lambda-style syntax) are detected."""
        result = get_csharp_function_list('''
            using System;

            public class SimpleCalculator
            {
                public int Add(int a, int b) => a + b;

                public int Subtract(int a, int b)
                {
                    int result = a - b;
                    return result;
                }

                public static void Main(string[] args)
                {
                    var calc = new SimpleCalculator();
                    Console.WriteLine($"Addition: {calc.Add(30, 15)}");
                    Console.WriteLine($"Subtraction: {calc.Subtract(30, 15)}");
                }
            }
        ''')
        
        function_names = [f.name for f in result]
        self.assertIn("SimpleCalculator::Add", function_names,
                     f"Expected to find 'SimpleCalculator::Add' but only found: {function_names}")
        self.assertIn("SimpleCalculator::Subtract", function_names,
                     f"Expected to find 'SimpleCalculator::Subtract' but only found: {function_names}")
        self.assertIn("SimpleCalculator::Main", function_names,
                     f"Expected to find 'SimpleCalculator::Main' but only found: {function_names}")
        
        self.assertEqual(3, len(result),
                        f"Expected 3 functions but found {len(result)}: {function_names}")
        
        add_func = next(f for f in result if f.name == "SimpleCalculator::Add")
        self.assertEqual(1, add_func.cyclomatic_complexity,
                        "Expression-bodied Add method should have complexity of 1")

    def test_expression_bodied_methods(self):
        """Test that expression-bodied methods (lambda-style syntax) are detected."""
        result = get_csharp_function_list('''
            using System;

            public class SimpleCalculator
            {
                public int Add(int a, int b) => a + b;

                public int Subtract(int a, int b)
                {
                    int result = a - b;
                    return result;
                }

                public static void Main(string[] args)
                {
                    var calc = new SimpleCalculator();
                    Console.WriteLine($"Addition: {calc.Add(30, 15)}");
                    Console.WriteLine($"Subtraction: {calc.Subtract(30, 15)}");
                }
            }
        ''')
        
        function_names = [f.name for f in result]
        self.assertIn("SimpleCalculator::Add", function_names,
                     f"Expected to find 'SimpleCalculator::Add' but only found: {function_names}")
        self.assertIn("SimpleCalculator::Subtract", function_names,
                     f"Expected to find 'SimpleCalculator::Subtract' but only found: {function_names}")
        self.assertIn("SimpleCalculator::Main", function_names,
                     f"Expected to find 'SimpleCalculator::Main' but only found: {function_names}")
        
        self.assertEqual(3, len(result),
                        f"Expected 3 functions but found {len(result)}: {function_names}")
        
        add_func = next(f for f in result if f.name == "SimpleCalculator::Add")
        self.assertEqual(1, add_func.cyclomatic_complexity,
                        "Expression-bodied Add method should have complexity of 1")

    def test_verbatim_identifier_is_not_a_keyword(self):
        result = get_csharp_function_list('''
            class Parser
            {
                int Weight(Token token) { return token.@if + token.@event; }
                int Sum(int @case, int @while) { return @case + @while; }
            }
        ''')
        self.assertEqual([1, 1], [f.cyclomatic_complexity for f in result])

    def test_verbatim_identifier_is_not_a_structure(self):
        result = FileAnalyzer(get_extensions(['nd', 'ns', 'cognitive'])).analyze_source_code("a.cs", '''
            class Parser
            {
                int Sum(int @if, int @while) { return @if + @while; }
            }
        ''').function_list
        self.assertEqual(0, result[0].max_nesting_depth)
        self.assertEqual(0, result[0].max_nested_structures)
        self.assertEqual(0, result[0].cognitive_complexity)

    def test_verbatim_identifier_is_not_a_switch_in_modified_ccn(self):
        result = FileAnalyzer(get_extensions(['modified'])).analyze_source_code("a.cs", '''
            class Router
            {
                int Pick(int @switch) { return @switch; }
            }
        ''').function_list
        self.assertEqual(1, result[0].cyclomatic_complexity)

    def test_method_with_a_verbatim_name(self):
        result = get_csharp_function_list('''
            class Parser
            {
                int @if() { return 1; }
                int Check() { return @if(); }
            }
        ''')
        self.assertEqual(["Parser::if", "Parser::Check"], [f.name for f in result])

    def test_class_with_a_verbatim_name(self):
        result = get_csharp_function_list('''
            class Node {}
            class @class : Node
            {
                void Visit() {}
            }
        ''')
        self.assertEqual(["class::Visit"], [f.name for f in result])

    def test_verbatim_name_in_a_recursive_call(self):
        result = FileAnalyzer(get_extensions(['cognitive'])).analyze_source_code("a.cs", '''
            class Walker
            {
                void Walk() { @Walk(); }
            }
        ''').function_list
        self.assertEqual(1, result[0].cognitive_complexity)

import unittest
from lizard import FileAnalyzer, analyze_file, get_extensions


class TestCsharpObjectCreation(unittest.TestCase):

    def test_field_initializer_is_not_a_function(self):
        for creation in (
                'new Hashtable() { { "name", 1 } }',
                'new() { Name = "a" }',
                'new Cache(1, size) { Name = "a" }',
                'new Dictionary<string, List<int>>() { { "a", null } }',
                'new List<(int, int)>() { (1, 2) }',
                'new System.Collections.Hashtable() { { "name", 1 } }',
                'new global::System.Collections.Hashtable() { { "name", 1 } }',
                'new Cache<int>.Entry() { Name = "a" }',
                'new @Cache() { Name = "a" }',
                'new @class() { Name = "a" }',
                'new Storage.@Cache() { Name = "a" }',
                'new Cache() { Name = "a" }.Build(2)',
                'new Cache(1) with { Name = "a" }',
                'new Cache[] { new Cache() { Name = "a" }, new() { Name = "b" } }'):
            with self.subTest(creation=creation):
                self.assertEqual(
                    [('Job::Read', 3, 2)],
                    functions_of(f'static object Shared = {creation};'))

    def test_code_in_an_initializer_declares_no_function(self):
        for value in (
                'new Cache() { Name = "b" }',
                'x => { if (x) { return 1; } return 2; }',
                'delegate(int x) { if (x > 0) return 1; return 2; }',
                'Find(1) switch { 1 => 2, _ => 3 }'):
            with self.subTest(value=value):
                self.assertEqual(
                    [('Job::Read', 3, 2)],
                    functions_of(f'Cache shared = new Cache() {{ Value = {value} }};'))

    def test_property_with_object_creation_is_not_a_function(self):
        for declaration in (
                'public Cache Shared { get; } = new Cache() { Name = "a" };',
                'public Cache Shared { get; set; } = new() { Name = "a" };',
                'public Cache Shared { get { return new Cache() { Name = "a" }; } }'):
            with self.subTest(declaration=declaration):
                self.assertEqual([('Job::Read', 3, 2)], functions_of(declaration))

    def test_query_that_creates_objects_is_not_a_function(self):
        for query in (
                'from n in Range(1, 9) where n > 3 select new Cache() { Size = n }',
                'from n in Range(1, 9) select new Cache(n) { Size = n }',
                'from n in Range(1, 9) where n > 3 select new() { Size = n }'):
            with self.subTest(query=query):
                self.assertEqual(
                    [('Job::Read', 3, 2)],
                    functions_of(f'static object Shared = {query};'))

    def test_conditional_object_creation_keeps_next_method(self):
        for creations in (
                'new Cache(1) : new Cache(2)',
                'new Cache() { Size = 1 } : new() { Size = 2 }',
                'new Cache(1) : new Cache() { Size = 2 }'):
            with self.subTest(creations=creations):
                self.assertEqual(
                    [('Job::Read', 3, 2)],
                    functions_of(f'static Cache Shared = Small ? {creations};'))

    def test_new_modifier_keeps_the_method(self):
        for declaration in (
                'new void Clear()', 'new public void Clear()', 'new static Cache Clear()',
                'new void @Clear()', 'new Storage.Cache @Clear()',
                'new Storage.Cache Clear()', 'new List<int> Clear()', 'new int[] Clear()',
                'new int? Clear()', 'new (int a, int b) Clear()', 'new (int a, int b)[] Clear()'):
            with self.subTest(declaration=declaration):
                self.assertEqual(
                    [('Job::Clear', 2, 2), ('Job::Read', 3, 2)],
                    functions_of(f'{declaration} {{ if (a) {{ b(); }} }}'))

    def test_new_modifier_keeps_methods_of_a_nested_type(self):
        for declaration in ('class Entry', 'record Entry(int Size)'):
            with self.subTest(declaration=declaration):
                self.assertEqual(
                    [('Entry::Clear', 2, 1), ('Job::Read', 3, 2)],
                    functions_of(f'public new {declaration} {{ void Clear() {{ }} }}'))

    def test_new_modifier_on_a_tuple_property_is_not_a_function(self):
        self.assertEqual(
            [('Job::Read', 3, 2)],
            functions_of('public new (int a, int b) Size { get { return size; } }'))

    def test_method_with_the_verbatim_name_new(self):
        self.assertEqual(
            [('Job::new', 2, 2), ('Job::Read', 3, 2)],
            functions_of('void @new(int a) { if (a > 0) { b(); } }'))

    def test_constructor_constraint_keeps_interface_methods(self):
        for constraint in ('new()', 'IEntry, new()', 'class, new()'):
            with self.subTest(constraint=constraint):
                functions = analyze_file.analyze_source_code('a.cs', f'''
                    interface ICache<T> where T : {constraint} {{
                        T Create(bool a) {{ if (a) return null; return new T(); }}
                        void Clear();
                    }}''').function_list
                self.assertEqual(
                    [('Create', 3, 2)],
                    [(f.name, f.start_line, f.cyclomatic_complexity) for f in functions])

    def test_code_outside_functions_includes_the_initializer(self):
        for code, decisions in (
                ('class Job { static Cache Shared = new Cache() { Size = Small ? 1 : 2 }; }', 1),
                ('class Job { static Cache Shared = new() { Size = Small ? 1 : 2 }; }', 1),
                ('public interface IMarker { }', 0),
                ('public interface ICache<T> where T : new() { }', 0)):
            with self.subTest(code=code):
                analyzer = FileAnalyzer(get_extensions(['outside']))
                functions = analyzer.analyze_source_code('a.cs', code).function_list
                self.assertEqual(
                    [('*global*', 1 + decisions)],
                    [(f.name, f.cyclomatic_complexity) for f in functions])

    def test_forgive_directive_near_an_initializer(self):
        directive = '// #lizard forgives\n'
        for initializer, expected in (
                (f'{directive} Cache shared = new Cache() {{ Size = 1 }};', ['Job::Read']),
                (f'Cache shared = new Cache() {{ {directive} Size = 1 }};', ['Job::Read']),
                (f'Cache shared = new Cache() {{ Size = 1 }};\n{directive}', [])):
            with self.subTest(initializer=initializer):
                self.assertEqual(
                    expected, [name for name, _, _ in functions_of(initializer)])


def functions_of(member):
    """The name, start line and CCN of each function in a class with this member."""
    functions = analyze_file.analyze_source_code('a.cs', f'''class Job {{
{member}
int Read(bool a) {{ if (a) return 1; return 2; }}
}}''').function_list
    return [(f.name, f.start_line, f.cyclomatic_complexity) for f in functions]


if __name__ == '__main__':
    unittest.main()

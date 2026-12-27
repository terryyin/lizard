import unittest

from lizard import FileAnalyzer, get_extensions


class TestCsharpNullableTypes(unittest.TestCase):

    def test_nullable_type_is_no_decision(self):
        for statement in (
                'int? count = null;',
                'DateTime? start;',
                'int? first = 1, second = 2;',
                'string? @event = null;',
                'int /* seats */ ? /* booked */ count = null;',
                'int? // seats = rows * columns\n count = null;',
                'System.Text.Encoding? encoding = null;',
                'List<string>? names = null;',
                'List<int?> counts = new List<int?>();',
                'Dictionary<string, Order?> orders = new();',
                'Func<(int?, string), Task<Order?>> find = Find;',
                'string[]? names = null;',
                'int?[] counts = new int?[] { 1, null };',
                'int?[] counts = new int?[size];',
                'var orders = new Shop.Order<int>?[size];',
                'int?[,] grid = null;',
                'int?[]? counts = null;',
                '(int, string)? pair = null;',
                '(int? width, int? height) = size;',
                'Show(default(int?), typeof(int?));',
                'Read(out int? width, out int? height);',
                'var count = (int?)value;',
                'var counts = (int?[])value;',
                'var count = value as int?;',
                'bool counted = value is int?;',
                'bool same = value as int? == 3;',
                'bool missing = value as int? is null;',
                'object same = value as Order? as object;',
                'Run((int? count) => count);',
                'Run(delegate (int? count) { Show(count); });',
                'int? Twice(int n) { return n * 2; }',
                'int? Twice(int n) => n * 2;',
                'T? First<T>(List<T> items) where T : class { return items[0]; }',
                'void Add<T, U>(T item) where T : Order? where U : new() { }',
                'string? Join(string a, Func<(int, int), int> f)\n{ return a; }',
                'string? Join(string a, string b = ");") { return a; }',
                'string? Join(string a, char b = \'(\') => a;',
                'string? Join(string a /* ( */, string b) => a;',
                'Log($"{(int?)value} {default(int?)}");'):
            with self.subTest(statement=statement):
                self.assertEqual((1, 0, 0, 0, []), self.metrics(statement))

    def test_question_mark_that_chooses_or_reads_a_value_is_a_decision(self):
        for statement in (
                'return ready ? 1 : 2;',
                'return ready? 1 : 2;',
                'return value is int ? 1 : 2;',
                'return ready ? Twice(1) : 2;',
                'return ready ? Twice<int>(1) : 2;',
                'return ready ? (int?)1 : null;',
                'return ready ? [] : counts;',
                'return ready ? [1] : counts;',
                'return ready ? new[] { 1 } : counts;',
                'return ready ? new { Name = 1 } : null;',
                'return ready ? count == 1 : false;',
                'return ready ? n => n : null;',
                'return ready ? async (n) => await Find(n) : null;',
                'return ready ? static (n) => n : null;',
                'return ready ? delegate { Clear(); } : null;',
                'return ready ? delegate (int n) { Show(n); } : null;',
                'return ready ? new(1) { Name = "a" } : null;',
                'return ready ? new Order(1) { Name = "a" } : null;',
                'return ready ? order with { Name = "a" } : null;',
                'return ready ? main : total;',
                'return ready ? whereabouts : total;',
                'return ready ? @is : total;',
                'return ready ? island : total;',
                'return ready ? "a" : "b";',
                'return ready ? -1 : 1;',
                'return ready ? !busy : busy;',
                'return ready /* a */ ? count /* b */ : /* c = */ 1;',
                'return ready ? count // = 3\n : 1;',
                'return ready ? count : total;',
                'return ready ? text.Replace(");", ")") : text;',
                'return ready ? Read(@"C:\\", ");") : text;',
                'return ready ? Read("""a");""") : text;',
                'return ready ? Read($"{Read(");")}") : text;',
                'return ready ? Read(text /* ); */) : text;',
                'return ready ? Read(text // );\n) : text;',
                'return ready ? is\u0301 : total;',
                'return ready ? []\n#region Other\n: counts;\n#endregion',
                'return ready ? []! : counts;',
                'return ready ? // small\u2028 1 : 0\n;',
                'return order?.Name;',
                'return orders?[0];',
                'return orders?[size];',
                'orders?.Clear();',
                'return new Shop()?[size];',
                'return $"{(ready ? 1 : 2)}";'):
            with self.subTest(statement=statement):
                ccn, depth, _, _, tags = self.metrics(statement)
                self.assertEqual((2, 1, ['?']), (ccn, depth, tags))

    def test_nullable_type_beside_a_decision(self):
        for statement, decisions in (
                ('return value as int? ?? 0;', ['??']),
                ('return value is int? ? 1 : 2;', ['?']),
                ('return value is int? && ready;', ['&&']),
                ('int? count = ready ? (int?)1 : null;', ['?']),
                ('int? count = null; count ??= 1;', ['??']),
                ('return ready ? value as int? : null;', ['?']),
                ('int? Twice(int n) => ready ? n : null;', ['?'])):
            with self.subTest(statement=statement):
                ccn, _, _, _, tags = self.metrics(statement)
                self.assertEqual((2, decisions), (ccn, tags))

    def test_nullable_loop_variable_adds_no_depth(self):
        _, depth, structures, cognitive, _ = self.metrics(
            'foreach (int? count in counts) { Show(count); }')
        self.assertEqual((1, 1, 1), (depth, structures, cognitive))

    def test_nullable_signature_keeps_its_text_and_adds_no_depth(self):
        functions = self.analyze('''
class Order
{
    string? Note { get; set; }
    int? Count(int? limit, List<int>? sizes, string? unit = null) { return limit; }
    int? IOrder.Total(int?[] sizes) => sizes[0];
    public static explicit operator int?(Order order) { return 1; }
    public static explicit operator byte[]?(Order order) { return null; }
    int Next() { return 1; }
}
''')
        self.assertEqual([
            ('Order::Count( int ? limit , List<int> ? sizes , string ? unit = null)',
             ['limit', 'sizes', 'unit'], 1, 0),
            ('Order::Total( int ? [ ] sizes)', ['sizes'], 1, 0),
            ('Order::operator int ?( Order order)', ['order'], 1, 0),
            ('Order::operator byte [ ] ?( Order order)', ['order'], 1, 0),
            ('Order::Next()', [], 1, 0),
        ], [(f.long_name, f.parameters, f.cyclomatic_complexity,
             f.max_nesting_depth) for f in functions])

    def test_nullable_type_takes_back_only_a_counted_decision(self):
        def ignore_ternaries(tokens, reader):
            reader.conditions -= reader.ternary_operators
            return tokens

        for statement in ('int? count = null;', 'Log($"{(int?)value}");'):
            with self.subTest(statement=statement):
                function = FileAnalyzer(get_extensions([ignore_ternaries])).analyze_source_code(
                    'shop.cs', 'class Shop { void Load() { %s } }' % statement).function_list[0]
                self.assertEqual(1, function.cyclomatic_complexity)

    def metrics(self, statement):
        function = self.analyze(
            'class Shop { object Load(object value) {\n%s\n} }' % statement)[-1]
        return (function.cyclomatic_complexity, function.max_nesting_depth,
                getattr(function, 'max_nested_structures', 0),
                function.cognitive_complexity,
                [tag for tag, _ in function.complex_tags])

    @staticmethod
    def analyze(source):
        extensions = get_extensions(['nd', 'ns', 'cognitive', 'complextags'])
        return FileAnalyzer(extensions).analyze_source_code(
            'shop.cs', source).function_list

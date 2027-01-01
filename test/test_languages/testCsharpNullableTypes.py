import io
import sys
import traceback
import tracemalloc
import unittest
from unittest.mock import patch

from lizard import FileAnalyzer, condition_counter, get_extensions
from lizard_ext.lizardmccabe import LizardExtension as SwitchCases
from lizard_languages import CSharpReader


def call_deep(depth, act):
    return call_deep(depth - 1, act) if depth else act()


class PlainTokens(list):
    """Processors that read plain tokens. Only a real list gets marked tokens."""


class TestCsharpNullableTypes(unittest.TestCase):

    def test_nullable_local_is_no_decision(self):
        function, = self.analyze('''
internal static partial class WebResponseHelper
{
    internal static bool IsText(HttpResponseMessage response)
    {
        // ContentType may not exist in response header.
        string? contentType = ContentHelper.GetContentType(response);
        return ContentHelper.IsText(contentType);
    }
}
''')
        self.assertEqual(('WebResponseHelper::IsText', 1, 0), (
            function.name, function.cyclomatic_complexity, function.max_nesting_depth))

    def test_nullable_type_is_no_decision(self):
        for statement in (
                'DateTime? start;',
                'int /* seats */ ? /* booked */ count = null;',
                'int? // seats = rows * columns\n count = null;',
                'Func<(int?, string), Task<Order?>> find = Find;',
                'int?[] counts = new int?[size];',
                'var orders = new Shop.Order<int>?[size];',
                'var counts = new Dictionary<A.B[], List<int?>>?[size];',
                'int?[,] grid = null;',
                'int?[]? counts = null;',
                '(int? width, int? height) = size;',
                'var count = (int?)value;',
                'bool counted = value is int?;',
                'bool same = value as int? == 3;',
                'object same = value as Order? as object;',
                'T? First<T>(List<T> items) where T : class { return items[0]; }',
                'void Add<T, U>(T item) where T : Order? where U : new() { }',
                'string? Join(string a, Func<(int, int), int> f)\n{ return a; }',
                'string? Join(string a, string b = ");") { return a; }',
                'string? Join(string a, char b = \'(\') => a;',
                'string? Join(string a /* ( */, string b) => a;',
                'Log($"{(int?)value} {default(int?)}");',
                # The value after `=` ends before a `:` that would make it a branch.
                'int? count = Find(first: 1);',
                'int? count = global::Shop.Count;',
                'int? count = new int?(1);',
                'int? count = %s;' % ' + '.join(['1'] * 100),
                'Func<int, int>? twice = n => { int? m = n; return n * 2; };',
                'string? text = $"{1:N0}: {Show(";")}";',
                'string? text = $"{{{1}}}";',
                'string? text = "a:b" /* c : d */;'):
            with self.subTest(statement=statement):
                self.assertEqual((1, 0, 0, 0, []), self.metrics(statement))

    def test_question_mark_that_chooses_or_reads_a_value_is_a_decision(self):
        for statement in (
                'return ready ? 1 : 2;',
                'return value is int ? 1 : 2;',
                'return ready ? (int?)1 : null;',
                'return ready ? [] : counts;',
                'return ready ? []! : counts;',
                'return ready ? count : total;',
                'return ready ? async (n) => await Find(n) : null;',
                'return ready ? delegate (int n) { Show(n); } : null;',
                'return ready ? new { Name = 1 } : null;',
                'return ready ? new(1) { Name = "a" } : null;',
                'return ready ? Read("""a");""") : text;',
                'return ready ? Read($"{Read(");")}") : text;',
                'return ready ? Read(text /* ); */) : text;',
                'return new List<int>[1] is List<int>[]?(1) : 2;',
                'return value is @new order?(1) : 2;',
                'return value is renew %s?(1) : 2;' % ('order' * 40)[:196],
                'return order?.Name;',
                'return orders?[size];',
                'return new Shop()?[size];',
                'return $"{(ready ? 1 : 2)}";',
                'return $@"{(ready ? 1 : 2)}";'):
            with self.subTest(statement=statement):
                ccn, depth, _, _, tags = self.metrics(statement)
                self.assertEqual((2, 1, ['?']), (ccn, depth, tags))

    def test_nullable_type_beside_a_decision(self):
        for statement, decisions in (
                ('return value as int? ?? 0;', ['??']),
                ('return value is int? ? 1 : 2;', ['?']),
                ('return ready ? value as int? : null;', ['?']),
                ('int? count = ready ? (int?)1 : null;', ['?']),
                ('double? rate = ready ? .5 : 2;', ['?']),
                ('double? rate = ready ? *first : 2;', ['?']),
                ('double? rate = ready ? * *(first) : 2;', ['?']),
                ('int?[][]? counts = ready ? new int?[][] { } : null;', ['?']),
                ('int? count = ready ? new Order().Open ? 1 : 2 : 3;', ['?', '?']),
                ('int? count = ready ? value as int? is null ? 1 : 2 : 3;', ['?', '?'])):
            with self.subTest(statement=statement):
                ccn, _, _, _, tags = self.metrics(statement)
                self.assertEqual((1 + len(decisions), decisions), (ccn, tags))

    def test_nullable_type_adds_no_depth_and_no_logical_sequence(self):
        for statement, expected in (
                ('foreach (int? count in counts) { Show(count); }', (1, 1, 1)),
                ('return ready && value is int? && open;', (0, 0, 1))):
            with self.subTest(statement=statement):
                self.assertEqual(expected, self.metrics(statement)[1:4])

    def test_nullable_signature_keeps_its_text(self):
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

    def test_branch_that_looks_like_a_declaration_is_a_decision(self):
        for branch in (
                'count = 1',
                'count = value ?? 1',
                'count = value as int? switch { _ => 3 }',
                'count = value as int? && order',
                'count = value as int? != 2',
                'count = Find(\n#if A\n1)\n#else\n2)\n#endif\n',
                'count = new // a\nint? (1)',
                'count = int? (int n) => n',
                'Order (int n) => orders[n]',
                'orders = Array.Empty<int? * /* a */ []>()',
                'names = from string? name \ufeffin names select name',
                'names = from string? n\ufeff\ufeffa\ufeffme /* a */ in names select n\ufeff\ufeffa\ufeffme',
                'names = from string? name \x1ain names select name',
                'names = from q in names where q as string? is "a" select q',
                'await in\\u0066o',
                '[] switch { _ => order }',
                'text = $"{Show(1, ";"):N0}"',
                'text = $"{1 /* }"; */}"',
                'text = $"""a;"b;"""',
                'text = @"a\\" + ";"',
                'text = @$"a\\" + ";"',
                'text = "a" // small\u2028',
                # The scan stops inside a literal that is longer than its limit.
                'text = """a; %s"""' % ('"a; ' * 5000),
                'text = "a" /* %s */' % ('"a; ' * 5000),
                *('text = %s%s' % (' ' * shift, ' + '.join(["';'"] * 2000)) for shift in range(6))):
            with self.subTest(branch=branch[:80]):
                shop, following = self.analyze(
                    'class Shop { object Load() {\nShow(ready ?\n%s : total, 1);\n}\nint Next() { return 1; } }'
                    % branch)
                self.assertIn(['?', 2], shop.complex_tags)
                self.assertEqual(1 + len(shop.complex_tags) + branch.count('#if'),
                                 shop.cyclomatic_complexity)
                self.assertEqual(('Shop::Next', 1), (
                    following.name, following.cyclomatic_complexity))

    def test_ternary_after_a_comment_with_any_line_end(self):
        for end in '\r\n\x85\u2028\u2029':
            with self.subTest(end=end):
                self.assertEqual((2, 1), self.metrics(
                    'int? count = 0;\nreturn ready ? // small%s 1 : 0\n;' % end)[:2])

    def test_nullable_type_in_an_ignored_assertion_is_no_decision(self):
        extensions = get_extensions(['ignoreassert'])
        uncounted = [step for step in extensions if step is not condition_counter]
        for processors in (extensions, uncounted):
            self.assertEqual([1, 1], self.count(processors, 'assert((int?)value == (int?)limit);'))

    def test_nullable_type_is_no_decision_with_any_shipped_extension(self):
        for name in (
                'boolcount', 'cognitive', 'complextags', 'cpre', 'dependencycount', 'dumpcomments',
                'duplicate', 'duplicated_param_list', 'exitcount', 'gotocount', 'halstead',
                'ignoreassert', 'io', 'mccabe', 'modified', 'nd', 'nonstrict', 'ns', 'outside',
                'statementcount', 'wordcount'):
            with self.subTest(extension=name):
                extensions = get_extensions([name])
                self.assertEqual([1, 1], self.count(extensions, 'Show((int?)value);'))
                self.assertEqual([1, 1], self.count(tuple(extensions), 'Show((int?)value);'))

    def test_custom_processor_gets_a_decision_for_each_question_mark(self):
        def copy(tokens, reader):
            return map(str, tokens)

        def subtract(tokens, reader):
            for token in tokens:
                if token == '?':
                    reader.context.add_condition(-1)
                yield token

        def add_subtract(tokens, reader):
            growing.append(subtract)
            return tokens

        class SubtractingCases(SwitchCases):
            def _state_global(self, token):
                if token == '?':
                    self.context.add_condition(-1)

        cast, ternary = 'assert((int?)value == (int?)limit);', 'assert(ready ? open : busy);'
        growing = get_extensions([add_subtract])
        for processors, statement, expected in (
                (get_extensions([copy, 'ignoreassert']), cast, 1),
                (get_extensions([copy, 'ignoreassert']), ternary, 1),
                (get_extensions([SubtractingCases()]), cast + ternary, 1),
                (get_extensions([subtract]), cast + ternary, 1),
                (growing, cast + ternary, 1),
                (get_extensions([copy]), cast, 3),
                (iter(get_extensions([])), cast, 3),
                (iter(get_extensions([])), ternary, 2)):
            with self.subTest(processors=processors, statement=statement):
                self.assertEqual([expected, 1], self.count(processors, statement))

    def test_customized_processor_gets_a_decision_for_each_question_mark(self):
        def subtract(token):
            if token == '?':
                own.context.add_condition(-1)

        class AddingInfo(dict):
            def items(self):
                processors.append(own)
                return super().items()

        own, extension = SwitchCases(), SwitchCases()
        own._state_global = subtract
        for changed, attributes, expected in (
                (own, {}, 1),
                (extension, {'FUNCTION_INFO': AddingInfo()}, 1),
                (condition_counter, {'FUNCTION_INFO': AddingInfo()}, 1),
                (extension, {0: None}, 3)):
            with self.subTest(changed=changed, attributes=attributes), patch.dict(vars(changed), attributes):
                processors = get_extensions([own if changed is own else extension])
                self.assertEqual([expected, 1], self.count(processors, 'Show((int?)value, ready ? 1 : 2);'))

    def test_custom_reader_gets_a_decision_for_each_question_mark(self):
        def customized(context):
            def subtract(tokens):
                for token in preprocess(tokens):
                    if token == '?':
                        context.add_condition(-1)
                    yield token

            reader = CSharpReader(context)
            preprocess, reader.preprocess = reader.preprocess, subtract
            return reader

        class Dialect(CSharpReader):
            def preprocess(self, tokens):
                return customized(self.context).preprocess(tokens)

        customized.match_filename = CSharpReader.match_filename
        for reader in (Dialect, customized):
            with self.subTest(reader=reader), patch('lizard_languages.languages', return_value=[reader]):
                self.assertEqual([1, 1], self.count(get_extensions([]), 'Show((int?)value, ready ? 1 : 2);'))

    def test_replaced_tokenizer_is_still_used(self):
        def generate_tokens(source_code, addition='', token_class=None):
            return iter(['void', ' ', 'Load', '(', ')', '{', '?', '}'])

        with patch.object(CSharpReader, 'generate_tokens', staticmethod(generate_tokens)):
            function, = self.analyze('int?')
        self.assertEqual(('Load', 2), (function.name, function.cyclomatic_complexity))

    def test_marks_need_no_more_stack_than_plain_tokens(self):
        # Each extension reads the tokens one call deeper.
        processors = get_extensions(['nd', 'cognitive', 'modified'])
        for body in '=> n;', '{ int? x = n; return x; }', '=> new int?[n];':
            with self.subTest(body=body):
                source = 'class Shop { int? Price(int n) ' + body + ' }'
                plain = self.read_near_recursion_limit(PlainTokens(processors), source)
                marked = self.read_near_recursion_limit(processors, source)
                self.assertEqual(plain, marked)
                self.assertLessEqual({'Shop::Price', 'skipped'}, set(plain))

    def test_source_with_deep_methods_is_not_skipped(self):
        class DeepSearch(str):
            def __contains__(self, text):
                return call_deep(50, lambda: str.__contains__(self, text))

        class DeepSlice(DeepSearch):
            def __getitem__(self, place):
                return call_deep(50, lambda: str.__getitem__(self, place))

        for source in (DeepSearch('class Shop { string Show(int? n) => $"{n}"; }'),
                       DeepSlice('class Shop { int? Show(int? n) => n; }')):
            with self.subTest(source=source):
                outcomes = self.read_near_recursion_limit(get_extensions([]), source)
                self.assertEqual({'Shop::Show', 'error'}, set(outcomes))

    def test_marks_need_no_more_stack_for_a_deep_source_method(self):
        class DeepFind(str):
            def rfind(self, *args):
                return call_deep(50, lambda: str.rfind(self, *args))

        source = DeepFind('class Shop { string Show(int? n) => $"{n}"; }')
        plain = self.read_near_recursion_limit(PlainTokens(get_extensions([])), source)
        marked = self.read_near_recursion_limit(get_extensions([]), source)
        self.assertEqual(plain, marked)
        self.assertLessEqual({'Shop::Show', 'skipped'}, set(plain))

    def test_marks_need_little_memory_for_a_large_source(self):
        if tracemalloc.is_tracing():
            self.skipTest('Another caller measures the memory.')

        class Source(str):
            pass

        analyzer = FileAnalyzer(get_extensions([]))
        code = 'class Shop { int? Price() => 3; }\n// GENERATED CODE\n'
        analyzer.analyze_source_code('shop.cs', code)  # Compile the patterns before the measurement.
        for name, source in (('copy', Source(code + ' ' * 2000000)),
                             ('directive', '#region /*' + 'x' * 400000 + '\n*/\n' + ' ' * 1000000 + code),
                             ('lines', code.replace('? ', '?' + '\n' * 100000)),
                             ('comment', code.replace('? ', '?/*' + '*\n' * 50000 + '*/')),
                             ('parameters', code.replace('()', '(' + 'int a,\n' * 15000 + 'int b)'))):
            with self.subTest(name=name):
                tracemalloc.start()
                try:
                    function, = analyzer.analyze_source_code('shop.cs', source).function_list
                    peak = tracemalloc.get_traced_memory()[1]
                finally:
                    tracemalloc.stop()
                self.assertEqual('Shop::Price', function.name)
                self.assertLess(peak, 1500000)

    def test_lookup_reads_whole_words_at_its_limit(self):
        for gap in range(4990, 5002):
            with self.subTest(gap=gap):
                function, = self.analyze('class Shop { bool Show(bool ready) { return ready ? []'
                                         + ' ' * gap + 'is null : true; } }')
                self.assertEqual(2, function.cyclomatic_complexity)

    @staticmethod
    def read_near_recursion_limit(processors, source):
        """The function that the analyzer finds with less and less free stack."""
        def outcome(spare):
            with patch('sys.stderr', io.StringIO()):
                try:
                    functions = call_deep(free - spare, lambda: FileAnalyzer(
                        processors).analyze_source_code('shop.cs', source).function_list)
                except RecursionError:
                    return 'error'
            return functions[0].name if functions else 'skipped'

        free = sys.getrecursionlimit() - len(traceback.extract_stack())
        # Python 3.13 adapts functions that run often, which can change their stack use.
        for _ in range(2):
            outcomes = [outcome(spare) for spare in range(100, 5, -1)]
        return outcomes

    @staticmethod
    def count(processors, statement):
        """The CCN of a method with the statement and of the method after it."""
        source = 'class Shop { void Load() { %s }\nint Next() { return 1; } }' % statement
        load, following = FileAnalyzer(processors).analyze_source_code('shop.cs', source).function_list[:2]
        return [load.cyclomatic_complexity, following.cyclomatic_complexity]

    def metrics(self, statement):
        function = self.analyze(
            'class Shop { object Load(object value) {\n%s\n} }' % statement)[-1]
        return (function.cyclomatic_complexity, function.max_nesting_depth,
                function.max_nested_structures, function.cognitive_complexity,
                [tag for tag, _ in function.complex_tags])

    @staticmethod
    def analyze(source):
        extensions = get_extensions(['nd', 'ns', 'cognitive', 'complextags'])
        return FileAnalyzer(extensions).analyze_source_code(
            'shop.cs', source).function_list

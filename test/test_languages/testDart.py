import os
import subprocess
import sys
import unittest
from pathlib import Path
from tempfile import TemporaryDirectory

import lizard
from lizard_languages.dart import DartReader

from .dart_helpers import get_dart_function_list


class TestDartFunctionRecognition(unittest.TestCase):

    def test_greet_branching_and_parameters(self):
        result = get_dart_function_list('''
String greet(String name, {required int times, bool shout = false}) {
  var s = 'Hello $name ${shout ? "!" : "."}';
  if (times > 1 && shout) {
    s = s.toUpperCase();
  }
  return s;
}
''')
        self.assertEqual(1, len(result))
        self.assertEqual('greet', result[0].name)
        self.assertEqual(3, result[0].cyclomatic_complexity)
        self.assertEqual(3, result[0].parameter_count)
        self.assertEqual(7, result[0].nloc)

    def test_template_identifier_does_not_change_method_boundaries(self):
        functions = get_dart_function_list('''
class Renderer {
  static List<String> formats(String template) {
    return [template];
  }
  static bool needsPadding(int template, int width) {
    return template < width;
  }
  static int count() { return 1; }
}
''')
        self.assertEqual([
            ('Renderer::formats', 3, 5),
            ('Renderer::needsPadding', 6, 8),
            ('Renderer::count', 9, 9),
        ], [(f.name, f.start_line, f.end_line) for f in functions])

    def test_simple_add(self):
        result = get_dart_function_list('''
int add(int a, int b) {
  return a + b;
}
''')
        self.assertEqual(1, len(result))
        self.assertEqual('add', result[0].name)
        self.assertEqual(1, result[0].cyclomatic_complexity)

    def test_widget_build_closures_counted_in_enclosing(self):
        result = get_dart_function_list('''
class MyWidget {
  Widget build(BuildContext context) {
    return ElevatedButton(onPressed: () {
      if (enabled) {
        run();
      }
    }, child: items.isEmpty ? Text('none') :
      Text('${items.length}'));
  }
}
''')
        self.assertEqual(1, len(result))
        self.assertEqual('MyWidget::build', result[0].name)
        self.assertEqual(3, result[0].cyclomatic_complexity)
        self.assertFalse(any('(anonymous)' in f.name for f in result))

    def test_mixin_method_is_qualified(self):
        result = get_dart_function_list('''
mixin M {
  int foo() {
    return 1;
  }
}
''')
        self.assertEqual(1, len(result))
        self.assertEqual('M::foo', result[0].name)

    def test_enum_method_is_qualified(self):
        result = get_dart_function_list('''
enum E {
  a,
  b;
  int bar() {
    return 2;
  }
}
''')
        self.assertEqual(1, len(result))
        self.assertEqual('E::bar', result[0].name)

    def test_declarations_after_annotation_arguments(self):
        for annotation in ("@pragma('vm:prefer-inline')", "@Deprecated('old') @pragma('a', (1, 2))"):
            with self.subTest(annotation=annotation):
                result = get_dart_function_list('''
class Option {
  @pragma
  bool get isSome => value != null;
  @pragma
  int? get value { if (a > 0) { return a; } return null; }
  @pragma
  final List<int> sizes = const [], counts = const [1, 2];
  final int a, b;
  @pragma
  const Option(this.a, this.b);
  @pragma
  set size(int a) => print(a);
  @pragma
  Future<int> get later async => 1;
  @pragma
  int find(int a, int b) { return a; }
}
int last(int a) => a;
'''.replace('@pragma', annotation))
                self.assertEqual(
                    [('Option::isSome', 1, 0, 4, 4), ('Option::value', 2, 0, 6, 6),
                     ('Option::size=', 1, 1, 13, 13), ('Option::later', 1, 0, 15, 15),
                     ('Option::find', 1, 2, 17, 17), ('last', 1, 1, 19, 19)],
                    [(f.name, f.cyclomatic_complexity, f.parameter_count, f.start_line, f.end_line) for f in result])

    def test_operator_in_a_field_after_annotation_arguments(self):
        for value in ('width < height', 'one << 2', 'a < b && c > d', '() { if (a == b) return c < d; return e; }'):
            with self.subTest(value=value):
                result = get_dart_function_list('''
class Q {
  @A(1) static final x = @value;
  int n(int a) { return a; }
}
@A(1) final z = @value;
int last(int a) => a;
'''.replace('@value', value))
                self.assertEqual(
                    [('Q::n', 1, 4, 4), ('last', 1, 7, 7)],
                    [(f.name, f.cyclomatic_complexity, f.start_line, f.end_line) for f in result])

    def test_arrow_without_a_readable_getter_keeps_the_next_functions(self):
        getter, case = '@A(1) get %s => w < h;', 'static final f = m[k] ?? switch (k) { A(b: 1) %s, _ => false };'
        names = ('$', '$small', 'small$', '$async', '$small async', '$get async')
        guards = ('when c => w < h', 'when w < h => c', 'when get! => w < h', 'when get && async => w < h',
                  'when get is async => w < h', 'when get as async => w < h', 'as B => w < h',
                  '&& final get when async => w < h')
        for member in [getter % name for name in names] + [case % guard for guard in guards]:
            with self.subTest(member=member):
                result = get_dart_function_list('''
class Q {
  %s
  int n(int a) { return a; }
}
int last(int a) { return a; }
''' % member)
                self.assertEqual(
                    [('Q::n', 1, 4, 4), ('last', 1, 6, 6)],
                    [(f.name, f.cyclomatic_complexity, f.start_line, f.end_line) for f in result])

    def test_directive_before_an_annotation_forgives_its_declaration(self):
        for declaration in ('int get size => 1;', 'int size() => 1;'):
            with self.subTest(declaration=declaration):
                result = get_dart_function_list('''
// #lizard forgives
@A(1) %s
@A(1) int get next => 2;
''' % declaration)
                self.assertEqual(['next'], [f.name for f in result])

    def test_extension_method_stays_unqualified(self):
        result = get_dart_function_list('''
extension on int {
  int twice() {
    return this * 2;
  }
}
''')
        self.assertEqual(1, len(result))
        self.assertEqual('twice', result[0].name)


class TestDartNullSafetyOperators(unittest.TestCase):

    def test_null_coalescing_counts_once(self):
        result = get_dart_function_list('''
int f(int? x) {
  return x ?? 0;
}
''')
        self.assertEqual(1, len(result))
        self.assertEqual(2, result[0].cyclomatic_complexity)

    def test_null_aware_access_and_cascade_and_bang_add_nothing(self):
        result = get_dart_function_list('''
int f(a, x) {
  var b = a?.b;
  a?..c();
  return x!;
}
''')
        self.assertEqual(1, len(result))
        self.assertEqual(1, result[0].cyclomatic_complexity)

    def test_null_aware_assignment_counts_once(self):
        result = get_dart_function_list('''
int f(a, b) {
  a ??= b;
  return a;
}
''')
        self.assertEqual(1, len(result))
        self.assertEqual(2, result[0].cyclomatic_complexity)

    def test_nullable_type_in_generic_adds_nothing(self):
        result = get_dart_function_list('''
int f() {
  List<int?> xs;
  return xs.length;
}
''')
        self.assertEqual(1, len(result))
        self.assertEqual(1, result[0].cyclomatic_complexity)

    def test_nullable_generic_parameters_add_no_decisions(self):
        result = lizard.FileAnalyzer(lizard.get_extensions(['nd', 'cognitive'])).analyze_source_code(
            'counts.dart', """
int? countItems(List<int>? items) => items?.length;

bool hasCachedRows({Map<String, List<int?>?> /* cached */ ? rows}) {
  return rows?.isNotEmpty == true;
}

bool hasDefaultItems([List<int>? items = const [1]]) {
  return items?.isNotEmpty ?? false;
}
""")
        self.assertEqual(
            [('countItems', 1, 0, 0), ('hasCachedRows', 1, 0, 0), ('hasDefaultItems', 2, 0, 0)],
            [(f.name, f.cyclomatic_complexity, f.max_nesting_depth, f.cognitive_complexity)
             for f in result.function_list])

    def test_nullable_generic_local_does_not_increase_cyclomatic_complexity(self):
        result = get_dart_function_list("""
int cachedCount(Map<String, List<int>> cache, String key) {
  final List<int>? items = cache[key];
  return items?.length ?? 0;
}
""")
        function, = result
        self.assertEqual(2, function.cyclomatic_complexity)

    def test_ternaries_after_a_generic_type_still_count(self):
        result = lizard.FileAnalyzer(lizard.get_extensions(['nd'])).analyze_source_code(
            'counts.dart', """
int chooseCount(Object value, int cached, int fallback) {
  return value is List<int>? cached : fallback;
}

int chooseAndCache(Object value, int cached, int fallback) {
  return value is! List<List<int?>?> ? cached = fallback : cached;
}
""")
        self.assertEqual(
            [('chooseCount', 2, 1), ('chooseAndCache', 2, 1)],
            [(f.name, f.cyclomatic_complexity, f.max_nesting_depth)
             for f in result.function_list])

    def test_assignment_ternaries_after_generic_comparisons(self):
        result = lizard.FileAnalyzer(lizard.get_extensions(['nd', 'cognitive'])).analyze_source_code(
            'cache.dart', """int pick(Type type, int cached, int fallback) {
  return type == List<int> ? cached = fallback : cached;
}

int refresh(Function callback, int cached, int fallback) {
  return callback != identity<int?> ? cached = fallback : cached;
}

int update(List<Codec> codecs, Function callback, int cached, int fallback) {
  return callback == codecs[0].decode<int> ? cached = fallback : cached;
}

int optional(List<Codec?> codecs, Function callback, int cached, int fallback) {
  return callback == codecs[0]?.decode<int> ? cached = fallback : cached;
}

int? itemCount(List<int>? items) => items?.length;
""")
        self.assertEqual(
            [('pick', 1, 3, 2, 1, 1), ('refresh', 5, 7, 2, 1, 1),
             ('update', 9, 11, 2, 1, 1), ('optional', 13, 15, 2, 1, 1), ('itemCount', 17, 17, 1, 0, 0)],
            [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity,
              f.max_nesting_depth, f.cognitive_complexity) for f in result.function_list])

    def test_generic_operands_after_relational_operators(self):
        for operator in ('<', '<=', '>', '>='):
            with self.subTest(operator=operator):
                source = """
int pick(Version current, int cached, int fallback) {
  return current %s revision<int> ? cached = fallback : cached;
}
int? size(List<List<int>>? items) => items?.length;
""" % operator
                result = lizard.FileAnalyzer(lizard.get_extensions(['nd', 'cognitive'])).analyze_source_code(
                    'version.dart', source)
                self.assertEqual(
                    [('pick', 2, 1, 1), ('size', 1, 0, 0)],
                    [(f.name, f.cyclomatic_complexity, f.max_nesting_depth, f.cognitive_complexity)
                     for f in result.function_list])

    def test_generic_operands_in_separate_statements(self):
        result = lizard.FileAnalyzer(lizard.get_extensions(['nd', 'cognitive'])).analyze_source_code(
            'version.dart', """
int select(Version x, int b, int c, bool expected) {
  final same = expected == b < c;
  print(x < revision<int> ? b = c : b);
  return b;
}

int guarded(Version x, int b, int c, bool expected) {
  if (expected == b < c) {
    return x < revision<int> ? b = c : b;
  }
  return 0;
}

int logged(Version x, int b, int c, bool expected) {
  if (expected == b < c) {
    print(x < revision<int> ? b = c : b);
  }
  return b;
}

int generated(Version x, int b, int c) {
  return x < $revision<int> ? b = c : b;
}
""")
        self.assertEqual(
            [('select', 2, 1, 1), ('guarded', 3, 3, 2), ('logged', 3, 3, 2), ('generated', 2, 1, 1)],
            [(f.name, f.cyclomatic_complexity, f.cognitive_complexity, f.max_nesting_depth)
             for f in result.function_list])

    def test_assignment_ternary_after_a_named_record_type(self):
        result = lizard.FileAnalyzer(lizard.get_extensions(['nd', 'cognitive'])).analyze_source_code(
            'record.dart', """
int read(Object x, int cached, int fallback) {
  return x is Map<String, ({int a})> ? cached = fallback : cached;
}
""")
        function, = result.function_list
        self.assertEqual(
            (2, 1, 1),
            (function.cyclomatic_complexity, function.cognitive_complexity, function.max_nesting_depth))

    def test_comparison_does_not_hide_later_nullable_declarations(self):
        result = lizard.FileAnalyzer(lizard.get_extensions(['nd', 'cognitive'])).analyze_source_code(
            'limits.dart', """
int? countIfSmall(bool expected, int size) {
  if (expected == size < 10) {
    List<int>? items = loadItems();
    return items?.length;
  }
  return null;
}

bool matches(bool expected, int size) => expected == size < 10;
int? itemCount(List<int>? items) => items?.length;
""")
        self.assertEqual(
            [('countIfSmall', 2, 1, 1), ('matches', 1, 0, 0), ('itemCount', 1, 0, 0)],
            [(f.name, f.cyclomatic_complexity, f.max_nesting_depth, f.cognitive_complexity)
             for f in result.function_list])

    def test_nullable_generic_casts_and_type_tests_add_no_decisions(self):
        for expression in (
                'json as List<int>?',
                'json is List<int>?',
                'json is! List<int>?',
                'json as Map<String, List<int>>?',
                'json as Map<String, List<int?>?>?',
                'json as List<(int, int)>?',
                'json as List<int> /* cached */ ?',
                '(json as List<int>?)',
                'read(json as List<int>?, 1)',
                'read(1, json as List<int>?, // cached\n)',
                '[json as List<int>?]',
                '{json as List<int>?: 1}',
                '{1: json as List<int>?, 2: json as Set<int>?}',
                'json as List<int>?..clear()'):
            with self.subTest(expression=expression):
                self.assertEqual(
                    [('decode', 1, 0, 0), ('next', 1, 0, 0)],
                    measure_expression(expression))

    def test_operators_after_a_nullable_generic_type_still_count(self):
        for expression, cognitive_complexity, nesting_depth in (
                ('json is List<int>? && ready', 1, 0),
                ('json is List<int>? || ready', 1, 0),
                ('json as List<int>? ?? cached', 0, 0),
                ('(json is List<int>?) ? cached : fallback', 1, 1),
                ('ready ? json as List<int>? : cached', 1, 1),
                ('ready ? cached : json as List<int>?', 1, 1)):
            with self.subTest(expression=expression):
                self.assertEqual(
                    [('decode', 2, cognitive_complexity, nesting_depth), ('next', 1, 0, 0)],
                    measure_expression(expression))

    def test_ternary_directly_after_a_nullable_generic_type_adds_one_decision(self):
        for type_test in ('is List<int>?', 'is! Map<int, List<int>>?'):
            with self.subTest(type_test=type_test):
                name, complexity, _, nesting_depth = measure_expression(
                    'json %s ? cached : fallback' % type_test)[0]
                self.assertEqual(('decode', 2, 1), (name, complexity, nesting_depth))

    def test_ternary_branches_after_a_generic_type_test_still_count(self):
        for branch in ('cached', '[1]', '{1: 2}', '(1)', '-1', '!ready', '"none"', 'const []',
                       'read(1)', 'Function.apply(read, [])', 'json as List<int>?'):
            with self.subTest(branch=branch):
                self.assertEqual(
                    [('decode', 2, 1, 1), ('next', 1, 0, 0)],
                    measure_expression('json is List<int> ? %s : fallback' % branch))

    def test_ternary_after_a_generic_operand_still_counts(self):
        for operand in (
                'json is /* a /* nested */ comment */ List<int>',
                'json is List<({String as})>',
                'json is List<void Function(String as)>',
                'json is $return<int>',
                'json is List<$is>',
                'rows[0].version < List<int>',
                'rows?.version < List<int>',
                'json == rows < List<int>',
                'json + List<int>',
                'json | List<int>',
                'json >> List<int>'):
            for branch in ('1', 'cached', 'read(1)', '[1]', '{1}'):
                with self.subTest(operand=operand, branch=branch):
                    self.assertEqual(
                        [('decode', 2, 1, 1), ('next', 1, 0, 0)],
                        measure_expression('%s ? %s : fallback' % (operand, branch)))

    def test_comment_that_ends_early_or_late_hides_no_ternary(self):
        for comment in ('/* a /* b */ c */', '/* a /* b */, c */', '/* a /* b */ c in d */', '// a\r'):
            with self.subTest(comment=comment):
                self.assertEqual(2, measure_expression(
                    'json is List<int> ? %s 1 : fallback\n' % comment)[0][1])

    def test_token_hooks_receive_the_source_text_with_carriage_returns(self):
        source = 'decode(json) => """a\rb""" + //\r\n read(\r json as List<int>?);'
        received = []

        def token_class(token):
            received.append(token if isinstance(token, str) else token.group(0))
            return received[-1]

        list(DartReader.generate_tokens(source, token_class=token_class))
        self.assertEqual(source, ''.join(received))
        for addition in ('', r'|\r'):
            with self.subTest(addition=addition):
                tokens = list(DartReader.generate_tokens(source, addition))
                self.assertEqual(source, ''.join(tokens))
        self.assertIn('\r', tokens)

    def test_nullable_generic_cast_in_a_script_adds_no_decision(self):
        self.assertEqual(
            [('decode', 1, 0, 0), ('next', 1, 0, 0)],
            measure('#!/usr/bin/env dart\ndecode(json) => json as List<int>?;\n'))

    def test_nullable_generic_cast_before_a_windows_line_comment_adds_no_decision(self):
        self.assertEqual(
            [('decode', 1, 0, 0), ('next', 1, 0, 0)],
            measure_expression('(json as List<int>? // rows\r\n)'))
        self.assertEqual(
            [('decode', 2, 1, 1), ('next', 1, 0, 0)],
            measure_expression('//\r\nready ? json :\r\n json as List<int>?'))

    def test_ternary_branch_with_a_name_that_starts_with_in_and_a_dollar_still_counts(self):
        for branch in ('throw in$error', 'await in$flight', 'const in$Foo()'):
            with self.subTest(branch=branch):
                source = 'decode(json, fallback) async => json is List<int> ? %s : fallback;\n' % branch
                self.assertEqual([('decode', 2, 1, 1), ('next', 1, 0, 0)], measure(source))

    def test_token_pattern_of_a_caller_hides_no_ternary(self):
        for branch, addition in (
                ('// TODO: read the cache\n cached', r'|//[ \t]*TODO\b'),
                ('// TODO, read the cache\n cached', r'|//[ \t]*TODO\b'),
                ('await inFlight', r'|[a-z]+(?=[A-Z])'),
                ('await inFlight', r'|[a-z]*(?=[A-Z])'),
                ('await in_flight', r'|[a-z]+'),
                ('login', r'|log(?=in)'),
                ('throw in$error', r'|\$\w+')):
            with self.subTest(branch=branch, addition=addition):
                tokens = list(DartReader.generate_tokens('json is List<int> ? %s : fallback;' % branch, addition))
                self.assertFalse(getattr(tokens[tokens.index('?')], 'is_optional', False))

    def test_token_pattern_of_a_caller_keeps_nullable_generic_declarations(self):
        for declaration in ('List<int>? rows;', 'List<int>? rows = json;', 'read(List<int>? rows, int page) {}',
                            'read({List<int>? rows}) {}', 'List<int>? // TODO: rename\n rows;'):
            for addition in ('', r'|//[ \t]*TODO\b[^\n]*', r'|[a-z]*(?=[A-Z])', r'|\$\w+', r'|\r'):
                with self.subTest(declaration=declaration, addition=addition):
                    tokens = list(DartReader.generate_tokens(declaration, addition))
                    self.assertTrue(getattr(tokens[tokens.index('?')], 'is_optional', False))

    def test_nullable_generic_loop_variable_counts_only_the_loop_for_each_spacing(self):
        for rows in ('row in $rows', 'row in/**/$rows', 'row/**/in/**/rows', 'row\nin\nrows',
                     'row // each\n in// row\nrows', 'row in[[1]]', 'row in(rows)',
                     'row in"ab".split("").map((s) => s.codeUnits)'):
            with self.subTest(rows=rows):
                self.assertEqual(
                    [('decode', 2, 1, 1), ('next', 1, 0, 0)],
                    measure_body('for (final List<int>? %s) { print(row); }' % rows))

    def test_nullable_generic_type_adds_no_decision_with_other_extensions(self):
        def ignore_ternaries(tokens, reader):
            reader.conditions -= {'?'}
            return tokens

        default = lizard.get_extensions([])
        for name, extensions in (
                ('no ternaries', [ignore_ternaries] + default),
                ('no counter', [e for e in default if e is not lizard.condition_counter])):
            with self.subTest(name):
                result = lizard.FileAnalyzer(extensions).analyze_source_code(
                    'decode.dart', 'decode(json) => [json as List<int>?, json as List<int>?];')
                self.assertEqual(1, result.function_list[0].cyclomatic_complexity)

    def test_ternary_after_a_generic_type_with_a_dollar_name_still_counts(self):
        for type_name in ('$0.Stream', '$12.Stream', 'Stream$1', '_$1Stream', '$Stream$'):
            with self.subTest(type_name=type_name):
                self.assertEqual(
                    [('decode', 2, 1, 1), ('next', 1, 0, 0)],
                    measure_expression('json is %s<int> ? cached : fallback' % type_name))

    def test_nullable_generic_declarations_in_a_body_add_no_decisions(self):
        for statement in (
                'final (List<int>?, int) pair = json;',
                'final (int, List<int>?) pair = json;',
                'final List<List<jni$_.JObject?>?> rows = json;'):
            with self.subTest(statement=statement):
                self.assertEqual(('decode', 1, 0, 0), measure_body(statement)[0])

    def test_nullable_generic_loop_variable_adds_only_the_loop(self):
        for loop in ('for (final List<int>? row in rows)',
                     'for (List<List<int>>? row in rows)',
                     'await for (final List<int>? row in rows)'):
            with self.subTest(loop=loop):
                self.assertEqual(
                    [('decode', 2, 1, 1), ('next', 1, 0, 0)],
                    measure_body(loop + ' { read(row); }'))

    def test_cast_pattern_to_a_nullable_generic_type_adds_only_the_case(self):
        name, complexity, _, nesting_depth = measure_body(
            'switch (json) { case var row as List<int>?: read(row); }')[0]
        self.assertEqual(('decode', 2, 1), (name, complexity, nesting_depth))

    def test_spaced_ternary_still_counts(self):
        result = get_dart_function_list('''
int f(x, y, z, w) {
  x = y ? z : w;
  return x;
}
''')
        self.assertEqual(1, len(result))
        self.assertEqual(2, result[0].cyclomatic_complexity)

    def test_optional_positional_parameter_and_null_coalesce(self):
        result = get_dart_function_list('''
int f(int? x, [int fallback = 0]) {
  return x ?? fallback;
}
''')
        self.assertEqual(1, len(result))
        self.assertEqual('f', result[0].name)
        self.assertEqual(2, result[0].cyclomatic_complexity)
        self.assertEqual(2, result[0].parameter_count)


class TestDartTokenFactory(unittest.TestCase):

    def test_hashbang_remains_one_token_before_a_nullable_declaration(self):
        source = '#!/usr/bin/env dart\nList<int>? values;'

        tokens = list(DartReader.generate_tokens(source))

        self.assertEqual('#!/usr/bin/env dart', tokens[0])
        self.assertTrue(next(token for token in tokens if token == '?').is_optional)

    def test_custom_pattern_can_group_separators(self):
        tokens = list(DartReader.generate_tokens('read();', addition=r'|\(\);'))

        self.assertEqual(['read', '();'], tokens)

    def test_nullable_question_keeps_caller_class_and_span(self):
        class LocatedToken(str):
            def __new__(cls, match):
                token = super().__new__(cls, match.group())
                token.span = match.span()
                return token

        source = 'List<int>? items;'
        tokens = list(DartReader.generate_tokens(source, token_class=LocatedToken))

        self.assertTrue(all(type(token) is LocatedToken for token in tokens))
        self.assertEqual((9, 10), next(token.span for token in tokens if token == '?'))

    def test_nullable_declaration_accepts_non_string_factory(self):
        source = 'List<int> /* cached */ ? items;'

        def located_token(match):
            return match.group(), match.span()

        tokens = list(DartReader.generate_tokens(source, token_class=located_token))

        self.assertEqual(source, ''.join(token for token, _ in tokens))
        self.assertIn(('?', (23, 24)), tokens)


class TestDartStringsAndCommentsInert(unittest.TestCase):

    def test_raw_triple_quoted_strings_and_doc_comments_are_inert(self):
        result = get_dart_function_list("""
/// if while
int f() {
  var m = '''it's ? a : b''';
  var r = r'$x ? y : z';
  var d = \"\"\" ? \"\"\";
  return 1;
}
int g() { return 2; }
""")
        self.assertEqual(2, len(result))
        self.assertEqual('f', result[0].name)
        self.assertEqual(1, result[0].cyclomatic_complexity)
        self.assertEqual(6, result[0].nloc)
        self.assertEqual('g', result[1].name)
        self.assertEqual(1, result[1].cyclomatic_complexity)


class TestDartCliDiscovery(unittest.TestCase):

    def setUp(self):
        self.lizard_dir = os.path.dirname(
            os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
        self.lizard_py = os.path.join(self.lizard_dir, 'lizard.py')

    def test_language_filter_and_help(self):
        with TemporaryDirectory() as directory:
            lib_dir = Path(directory) / 'lib'
            lib_dir.mkdir()
            (lib_dir / 'main.dart').write_text('''
int main() {
  return 0;
}
''')
            (Path(directory) / 'tool.py').write_text('''
def f():
    return 1
''')

            dart_only = subprocess.run(
                [sys.executable, self.lizard_py, '-l', 'dart', directory],
                capture_output=True,
                text=True,
                cwd=self.lizard_dir,
            )
            self.assertEqual(0, dart_only.returncode,
                             msg=dart_only.stderr or dart_only.stdout)
            self.assertIn('main', dart_only.stdout)
            self.assertNotIn(' f ', dart_only.stdout)
            self.assertNotIn('tool.py', dart_only.stdout)

            both = subprocess.run(
                [sys.executable, self.lizard_py, directory],
                capture_output=True,
                text=True,
                cwd=self.lizard_dir,
            )
            self.assertEqual(0, both.returncode,
                             msg=both.stderr or both.stdout)
            self.assertIn('main', both.stdout)
            self.assertIn('f', both.stdout)

        help_result = subprocess.run(
            [sys.executable, self.lizard_py, '-h'],
            capture_output=True,
            text=True,
            cwd=self.lizard_dir,
        )
        self.assertEqual(0, help_result.returncode,
                         msg=help_result.stderr or help_result.stdout)
        self.assertIn('dart', help_result.stdout)

    def test_analyze_api_discovers_dart(self):
        with TemporaryDirectory() as directory:
            dart_path = Path(directory) / 'lib' / 'main.dart'
            dart_path.parent.mkdir()
            dart_path.write_text('''
int main() {
  return 0;
}
''')
            results = list(lizard.analyze([directory]))
            names = [f.name for info in results for f in info.function_list]
            self.assertIn('main', names)


def measure_expression(expression):
    return measure('Object? decode(json, rows, ready, cached, fallback) => %s;\n' % expression)


def measure_body(statements):
    return measure('Future<void> decode(json, rows, ready) async {\n  %s\n}\n' % statements)


def measure(source):
    analyzer = lizard.FileAnalyzer(lizard.get_extensions(['nd', 'cognitive']))
    result = analyzer.analyze_source_code('decode.dart', source + 'int next(int page) => page;\n')
    return [(f.name, f.cyclomatic_complexity, f.cognitive_complexity, f.max_nesting_depth)
            for f in result.function_list]

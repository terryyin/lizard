import unittest
from lizard import FileAnalyzer, get_extensions
from lizard_languages import PHPReader
from .php_helpers import (
    get_php_function_list,
    get_php_function_list_with_nesting_depth,
)


class Test_tokenizing_PHP(unittest.TestCase):

    def check_tokens(self, expect, source):
        tokens = list(PHPReader.generate_tokens(source))
        self.assertEqual(expect, tokens)

    def test_empty(self):
        self.check_tokens([], '')

    def test_custom_token_factory_without_attributes(self):
        tokens = PHPReader.generate_tokens('<?php $name;', token_class=lambda match: match.group().upper())
        self.assertEqual([' ', '$NAME', ';'], list(tokens))

    def test_no_code_block(self):
        self.check_tokens(['"<html></html>"'], '<html></html>')

    def test_empty_code_block(self):
        self.check_tokens([], '<?php?>')

    def test_empty_code_block_with_html(self):
        self.check_tokens(['"<html>"', '"</html>"'], '<html><?php?></html>')

    def test_code_block_with_html(self):
        self.check_tokens(['"<html>"', 'a', '=', '1', '"</html>"'], '<html><?phpa=1?></html>')

    def test_empty_simple_code_block(self):
        self.check_tokens([], '<??>')

    def test_c_comments(self):
        self.check_tokens(['/* this is a comment\nwith two lines*/'], "<?php/* this is a comment\nwith two lines*/?>")

    def test_multiple_line_string(self):
        self.check_tokens(['"this is a string\nwith two lines"'], '<?php"this is a string\nwith two lines"?>')

    def test_heredoc_token(self):
        for opener in ('<<<NOTICE', '<<<NOTICE  ', '<<<"NOTICE"\t'):
            with self.subTest(opener=opener):
                literal = opener + '\nThis is a notice.\nNOTICE'
                self.check_tokens(['\n', 'echo', ' ', literal, ';', '\n'],
                                  '<?php\necho ' + literal + ';\n')

    def test_multiple_line_string_alternative(self):
        self.check_tokens(['<<<blah\nxxx\nblah'], '<?php<<<blah\nxxx\nblah?>')

    def test_dollar_var(self):
        self.check_tokens(['$a'], '<?$a?>')

    def test_code_block_without_closing(self):
        self.check_tokens(['token'], '<?token')


class TestPHPOperatorNestingDepth(unittest.TestCase):
    """Operators that contain '?' but are not ternary do not add nesting depth."""

    def test_question_operators_do_not_increase_nesting_depth(self):
        samples = (
            "<?php function f() { return $x ?? ''; } ?>",
            "<?php function f() { $x ??= 5; } ?>",
            "<?php function f() { return $obj?->name; } ?>",
            "<?php function f() { return $a ?: 'n'; } ?>",
        )
        for code in samples:
            with self.subTest(code=code):
                functions = get_php_function_list_with_nesting_depth(code)
                self.assertEqual(0, functions[0].max_nesting_depth)
                self.assertEqual(1, functions[0].cyclomatic_complexity)

    def test_multiple_null_coalescing_does_not_accumulate_nesting_depth(self):
        functions = get_php_function_list_with_nesting_depth("""<?php
        function f() {
            return http_build_query([
                'a' => $x['a'] ?? '',
                'b' => $x['b'] ?? '',
                'c' => $x['c'] ?? '',
            ]);
        }
        ?>""")
        self.assertEqual(0, functions[0].max_nesting_depth)

    def test_ternary_still_counts_as_nesting_depth(self):
        functions = get_php_function_list_with_nesting_depth(
            "<?php function f() { return $a ? 'y' : 'n'; } ?>")
        self.assertEqual(1, functions[0].max_nesting_depth)


class Test_parser_for_PHP(unittest.TestCase):

    def test_trailing_spaces_preserve_function_lines(self):
        source = "<?php\nfunction first() {  \n    return 1;\n}\nfunction nextPage() {}"

        functions = get_php_function_list(source)

        self.assertEqual([('first', 2, 4, 3), ('nextPage', 5, 5, 1)], [
            (f.name, f.start_line, f.end_line, f.nloc) for f in functions])

    def test_closing_tag_in_string_preserves_later_methods(self):
        for literal in ('"?>"', "'?>'", r'"escaped \" ?>"', "\"first\n?>last\""):
            with self.subTest(literal=literal):
                source = '''<?php
class Example {
    function first() {
        return 1;
    }

    function second() {
        $text = LITERAL;
        return $text;
    }

    function third() {
        return 3;
    }

    function fourth() {
        return 4;
    }
}
'''.replace('LITERAL', literal)
                functions = get_php_function_list(source)
                offset = literal.count('\n')
                self.assertEqual([
                    ('Example::first', 3, 5, 1),
                    ('Example::second', 7, 10 + offset, 1),
                    ('Example::third', 12 + offset, 14 + offset, 1),
                    ('Example::fourth', 16 + offset, 18 + offset, 1),
                ], [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity)
                    for f in functions])

    def test_inline_attributes_keep_function_signatures(self):
        functions = get_php_function_list("""<?php
class TokenStore {
    public function issue(#[SensitiveParameter] string $token): string {
        return hash('sha256', $token);
    }
}

#[Deprecated] function oldLimit(): int {
    return 10;
}
""")
        self.assertEqual([('TokenStore::issue', 3, 5), ('oldLimit', 8, 10)],
                         [(f.name, f.start_line, f.end_line) for f in functions])

    def test_parameter_attribute_closure_keeps_method_metrics(self):
        analyzer = FileAnalyzer(get_extensions(['cognitive', 'nd', 'ns']))
        info = analyzer.analyze_source_code('store.php', """<?php
class Store {
    public function set(
        #[Validate(static function (string $candidate): bool {
            if ($candidate === '') { return false; }
            return true;
        })] string $name
    ): void {}
}
""")
        method, = info.function_list
        self.assertEqual(('Store::set', 1, 0, 0, 0, ['$name']),
                         (method.name, method.cyclomatic_complexity, method.cognitive_complexity,
                          method.max_nesting_depth, method.max_nested_structures, method.parameters))
        self.assertNotIn('$candidate', method.long_name)
        self.assertEqual(6, method.nloc)

    def test_parameter_attribute_forgive_does_not_hide_method(self):
        functions = get_php_function_list("""<?php
class Store {
    public function set(
        #[Validate(static function (string $candidate): bool {
            // #lizard forgive
            return $candidate !== '';
        })] string $name
    ): void {}
}
""")
        self.assertEqual(['Store::set'], [f.name for f in functions])

    def test_attribute_in_heredoc_interpolation_stays_in_string(self):
        functions = get_php_function_list("""<?php
function renderNotice($view) {
    return <<<NOTICE
{$view->render(#[Template] fn() => "active")}
Check the status page if maintenance is active.
NOTICE;
}
""")
        self.assertEqual([('renderNotice', 2, 7, 1)], [
            (f.name, f.start_line, f.end_line, f.cyclomatic_complexity) for f in functions
        ])

    def test_attribute_markers_in_nowdoc_stay_text(self):
        functions = get_php_function_list("""<?php
function sample(): string {
    return <<<'EXAMPLE'
    #[SensitiveParameter] if this contains sensitive data.
    EXAMPLE;
}
""")
        self.assertEqual([('sample', 2, 6, 1)], [
            (f.name, f.start_line, f.end_line, f.cyclomatic_complexity) for f in functions
        ])

    def test_real_closing_tag_still_separates_php_from_html(self):
        for closing in ('?>', '// ?>', '# ?>', '/* ?> */ ?>', 'echo $x < 1 ?>'):
            with self.subTest(closing=closing):
                source = '''<p title="unclosed quote>
<?php function first() { return "?>"; } CLOSING
function ignored() {}
<?php function second() { if ($x) { return 2; } } ?>
'''.replace('CLOSING', closing)
                functions = get_php_function_list(source)
                self.assertEqual([('first', 2, 2, 1), ('second', 4, 4, 2)],
                                 [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity)
                                  for f in functions])

    def test_reference_return_names(self):
        functions = get_php_function_list("""<?php
function &findEntry(array &$entries, string $key) {
    return $entries[$key];
}

class Registry {
    private array $entries = [];

    public function &getEntry(string $key) {
        return $this->entries[$key];
    }
}

$lookup = function & (array &$entries, string $key) {
    return $entries[$key];
};
""")
        self.assertEqual(['findEntry', 'Registry::getEntry', '$lookup'],
                         [f.name for f in functions])

    def test_simple_function(self):
        functions = get_php_function_list("<?php function foo(){} ?>")
        self.assertEqual("foo", functions[0].name)

    def test_simple_function_complexity(self):
        functions = get_php_function_list("<?php function foo(){m;if(a);} ?>")
        self.assertEqual(2, functions[0].cyclomatic_complexity)

    def test_hash_comments_are_not_code(self):
        def metrics(marker):
            code = "<?php\nfunction foo(){\n  @ if while\n  @\n  return 1;\n}\n".replace("@", marker)
            function = get_php_function_list(code)[0]
            return function.nloc, function.token_count

        self.assertEqual(metrics("//"), metrics("#"))

    def test_forgive_in_hash_comment(self):
        for comment in ("# #lizard forgives", "#lizard forgives", "# lizard forgives"):
            code = "<?php\nfunction foo(){\n  %s\n  return 1;\n}\n" % comment
            self.assertEqual([], get_php_function_list(code), comment)

    def test_simple_function_complexity_elseif(self):
        functions = get_php_function_list("<?php function foo(){m;if(a);elseif(b);} ?>")
        self.assertEqual(3, functions[0].cyclomatic_complexity)

    def test_parameters_in_long_name(self):
        functions = get_php_function_list("""<?php
function cacheKey(string $prefix, string $key): string {
    return $prefix . ':' . $key;
}
""")
        self.assertEqual(['cacheKey $prefix $key'],
                         [f.long_name for f in functions])

    def test_value_and_reference_parameters_have_separate_slots(self):
        functions = get_php_function_list("""<?php
function applyUpdates(array $source, array &$entries, array $options = [1, 2], string &...$keys): void {
    foreach ($keys as $key) {
        $entries[$key] = $source[$key];
    }
}
""")
        self.assertEqual((4, ['$source', '$entries', '$options', '$keys']),
                         (functions[0].parameter_count, functions[0].parameters))

    def test_closure_parameters_exclude_nested_parameters_and_captures(self):
        functions = get_php_function_list("""<?php
$processed = 0;
$update = function (
    #[MapWith(static function ($item) { return $item; })] array &$entries,
) use (&$processed): void {
    $processed += count($entries);
};
""")
        self.assertEqual((1, ['$entries']), (functions[0].parameter_count, functions[0].parameters))

    def test_function_assigning_to_a_name(self):
        functions = get_php_function_list("<?php $a = function ($a, $b){} ?>")
        self.assertEqual('$a', functions[0].name)

    def test_unrelated_assignment_does_not_name_callback(self):
        functions = get_php_function_list("""<?php
class Cache {
    private int $limit = 10;
}
array_map(function ($item) { return $item * 2; }, [1, 2]);
$result = array_map(function ($item) { return $item + 1; }, [1, 2]);
""")
        self.assertEqual(['(anonymous)', '(anonymous)'], [f.name for f in functions])

    def test_static_closure_gets_its_assignment_name(self):
        functions = get_php_function_list("""<?php
$format = /* format a value */ STATIC
    function ($value): string { return (string) $value; };
array_map(function ($item) { return $item * 2; }, [1]);
""")
        self.assertEqual(['$format', '(anonymous)'], [f.name for f in functions])

    def test_grouped_closure_gets_its_assignment_name(self):
        functions = get_php_function_list("""<?php
$format = ((static function ($value): string {
    return (string) $value;
}));
$display = (function ($value): string { return (string) $value; })(42);
""")
        self.assertEqual(['$format', '(anonymous)'], [f.name for f in functions])

    def test_grouped_closure_expression_result_stays_anonymous(self):
        functions = get_php_function_list("""<?php
class Page {
    public int $limit = 42;
}
$result = (function () { return $this->limit; })->call(new Page());
$isClosure = ((function () {})) INSTANCEOF Closure;
$label = ((function () {})) ? 'available' : 'missing';
$format = (function ($value) { return (string) $value; }) and true;
""")
        self.assertEqual(['(anonymous)', '(anonymous)', '(anonymous)', '$format'],
                         [f.name for f in functions])

    def test_function_without_name_assign_to_field(self):
        functions = get_php_function_list("<?php a.b.c = function (a, b){} ?>")
        self.assertEqual('c', functions[0].name)

    def test_class(self):
        functions = get_php_function_list("<?php class C{function x(){}} ?>")
        self.assertEqual('C::x', functions[0].name)

    def test_class_mixed(self):
        functions = get_php_function_list("<?php function a(){}; class C{function b(){}} function c(){} ?>")
        self.assertEqual(3, len(functions))

    def test_interface(self):
        functions = get_php_function_list("""<?php
interface Cache {
    public function clear();
    public function get(string $key): ?string;
}

function normalizeKey(string $key): string {
    return strtolower($key);
}
""")
        self.assertEqual([('normalizeKey', 7, 9)],
                         [(f.name, f.start_line, f.end_line) for f in functions])

    def test_abstract_methods_with_return_types(self):
        functions = get_php_function_list("""<?php
abstract class Command {
    abstract public static function create(): static;
    abstract protected function getCode(): int|string;
    abstract protected function fail(): never;

    public function name(): string {
        return 'cache:clear';
    }
}
""")
        self.assertEqual([('Command::name', 7, 9)],
                         [(f.name, f.start_line, f.end_line) for f in functions])

    def test_attributed_method_after_abstract_declaration(self):
        functions = get_php_function_list("""<?php
abstract class Vault {
    abstract public function seal(string $name): void;

    public function rotate(#[SensitiveParameter] array $secrets): void {}
    public function getPath(): string { return 'vault'; }
}
""")
        self.assertEqual([('Vault::rotate', 5, 5), ('Vault::getPath', 6, 6)],
                         [(f.name, f.start_line, f.end_line) for f in functions])

    def test_forgive_before_bodyless_method_ends_at_semicolon(self):
        for attribute in ('', '#[SensitiveParameter] '):
            with self.subTest(attribute=attribute):
                functions = get_php_function_list(f"""<?php
interface Consumer {{
    // #lizard forgive
    public function accept({attribute}string $value): void;
}}
function normalize(string $value): string {{ return trim($value); }}
""")
                self.assertEqual(['normalize'], [f.name for f in functions])

    def test_forgive_inside_bodyless_signature_applies_to_next_function(self):
        functions = get_php_function_list("""<?php
interface Consumer {
    public function accept(
        // #lizard forgive
        string $value
    ): void;
}
function normalize(string $value): string { return trim($value); }
function encode(string $value): string { return urlencode($value); }
""")
        self.assertEqual(['encode'], [f.name for f in functions])

    def test_forgive_after_bodyless_method_applies_to_next_method(self):
        functions = get_php_function_list("""<?php
abstract class Consumer {
    abstract public function accept($value);
    // #lizard forgive
    public function normalize(string $value): string { return trim($value); }
    public function encode(string $value): string { return urlencode($value); }
}
""")
        self.assertEqual(['Consumer::encode'], [f.name for f in functions])

    def test_bodyless_method_preserves_enclosing_function_forgiveness(self):
        functions = get_php_function_list("""<?php
// #lizard forgive
function registerCacheContract(): void {
    if (!interface_exists(Cache::class)) {
        interface Cache { public function get(string $key): ?string; }
    }
}
function normalizeKey(string $key): string { return strtolower($key); }
""")
        self.assertEqual([('normalizeKey', 8, 8)],
                         [(f.name, f.start_line, f.end_line) for f in functions])

    def test_foreach_is_not_a_function(self):
        functions = get_php_function_list("<?php function test() { foreach($items as $item) { echo $item; } } ?>")
        self.assertEqual(1, len(functions))
        self.assertEqual("test", functions[0].name)
        function_names = [f.name for f in functions]
        self.assertNotIn("foreach", function_names)

    def test_modern_php_methods_with_modifiers(self):
        php_code = '''<?php
        class TestClass {
            public function publicMethod(): string {
                return "test";
            }

            private function privateMethod(): void {
                echo "test";
            }

            protected static function staticMethod(int $param): bool {
                return true;
            }
        }
        ?>'''

        functions = get_php_function_list(php_code)
        self.assertEqual(3, len(functions))
        function_names = sorted([f.name for f in functions])
        self.assertIn("TestClass::publicMethod", function_names)
        self.assertIn("TestClass::privateMethod", function_names)
        self.assertIn("TestClass::staticMethod", function_names)

    def test_use_function_statement_does_not_override_function_name(self):
        php_code = '''<?php
use function bar;
class A {
    function foo() {
        return 1;
    }
}
?>'''
        functions = get_php_function_list(php_code)
        self.assertEqual(1, len(functions))
        self.assertEqual('A::foo', functions[0].name)

    def test_multiple_use_function_statements(self):
        php_code = '''<?php
use function bar;
use function baz;

function realFunction() {
    return 1;
}

class MyClass {
    function myMethod() {
        return 2;
    }
}
?>'''
        functions = get_php_function_list(php_code)
        self.assertEqual(2, len(functions))
        function_names = sorted([f.name for f in functions])
        self.assertIn('realFunction', function_names)
        self.assertIn('MyClass::myMethod', function_names)
        self.assertNotIn('bar', function_names)
        self.assertNotIn('baz', function_names)

import unittest
from lizard import FileAnalyzer, get_extensions
from lizard_ext.lizardcomplextags import LizardExtension as ComplexTags
from lizard_ext.lizardmodified import LizardExtension as Modified
from .php_helpers import get_php_function_list


def php_metrics(source_code):
    analyzer = FileAnalyzer(get_extensions(
        ['cognitive', 'nd', 'ns', ComplexTags()]))
    return [(f.name, f.cyclomatic_complexity, f.cognitive_complexity,
             f.max_nesting_depth, f.max_nested_structures, f.complex_tags)
            for f in analyzer.analyze_source_code(
                "a.php", source_code).function_list]


class Test_PHP_keyword_as_the_name_of_a_member(unittest.TestCase):
    """Since PHP 7 a keyword can name a member: `$promise->catch($f)` calls
    a method, and `User::class` names a class."""

    def test_named_attribute_arguments_keep_function_names(self):
        for label in ('match', 'function', 'class', 'use'):
            with self.subTest(label=label):
                functions = get_php_function_list("""<?php
class Formatter {
    #[Handler(LABEL /* option name */: 'trim')]
    public function format(string $value): string { return trim($value); }
    public function fallback(): string { return 'none'; }
}
""".replace('LABEL', label))
                self.assertEqual(['Formatter::format', 'Formatter::fallback'],
                                 [f.name for f in functions])

    def test_named_attribute_argument_does_not_add_complexity(self):
        metrics = php_metrics("""<?php
function createRenderer(): object {
    return new
        #[Renderer(
            # behavior for this renderer
            if: true
        )]
        class {};
}
""")
        self.assertEqual([('createRenderer', 1, 0, 0, 0, [])], metrics)

    def test_keyword_after_a_member_access_adds_no_structure(self):
        self.assertEqual(
            [('CreateTeamsTable::up', 1, 0, 0, 0, []),
             ('CreateTeamsTable::down', 2, 1, 1, 1, [['if', 13]])],
            php_metrics("""<?php
class CreateTeamsTable {
  public function up() {
    $table->string("x")->default("y");
    $user = User::factory()->for($team)->create();
    Bus::batch($jobs)->catch(function ($b, $e) { report($e); })
        ->finally(function ($b) { done(); })->dispatch();
    $query?->match($pattern)->foreach($rows)->while($open);
    $loop->do(self::else, static::switch, $node->case, $node->try);
    $node->elseif->break->continue->goto;
  }
  public function down() {
    if ($this->exists) {
      Schema::drop($this->table)->catch($handler);
    }
  }
}
"""))

    def test_keyword_after_a_member_access_is_no_switch_or_case(self):
        result = FileAnalyzer(get_extensions([Modified()])) \
            .analyze_source_code("a.php", """<?php
function pick($list, $node) {
  return $list->switch($node->case);
}
""")
        self.assertEqual([('pick', 1)],
                         [(f.name, f.cyclomatic_complexity)
                          for f in result.function_list])

    def test_method_named_like_a_keyword(self):
        self.assertEqual(
            [('Promise::catch', 1, 0, 0, 0, []),
             ('Promise::finally', 1, 0, 0, 0, []),
             ('Promise::for', 1, 0, 0, 0, []),
             ('Promise::match', 1, 0, 0, 0, [])],
            php_metrics("""<?php
class Promise {
  public function catch(callable $onRejected) {
    return $this->then(null, $onRejected);
  }
  public function finally(callable $onFulfilledOrRejected) {
    return $this->then($onFulfilledOrRejected);
  }
  public static function for($team) {
    return new static($team);
  }
  public function match($subject) {
    return $this->pattern->matches($subject);
  }
}
"""))

    def test_comparison_after_a_member_named_function(self):
        self.assertEqual(
            [('limit', 3, 2, 0, 0, [['&&', 3], ['match', 3]])],
            php_metrics("""<?php
function limit($options, $x) {
    return $options->/* legacy */function < 1 && $x > match ($x) {
        default => 0,
    };
}
"""))

    def test_class_constant_declares_no_class(self):
        self.assertEqual(
            ['UserFactory::definition'],
            [f.name for f in get_php_function_list("""<?php
class UserFactory extends Factory {
  protected $model = User::class;
  public function definition() {
    return ['name' => $this->faker->name()];
  }
}
""")])

    def test_member_call_outside_a_function_is_no_statement(self):
        result = FileAnalyzer(get_extensions(["outside"])) \
            .analyze_source_code("a.php", """<?php
$app->use(function ($request, $next) {
  return $next($request);
});
$router->match(['GET', 'POST'], '/', $handler);
$routes = ['home' => '/', 'about' => '/about'];
$config->{'app.name'} = 'Laravel';
class Kernel {
  public function handle() {
    return 1;
  }
}
function boot() {
  return 1;
}
""")
        self.assertEqual(
            [('(anonymous)', 1), ('Kernel::handle', 1), ('boot', 1),
             ('*global*', 1)],
            [(f.name, f.cyclomatic_complexity)
             for f in result.function_list])


class Test_PHP_logical_operators(unittest.TestCase):

    def test_calls_keep_word_operators_in_the_control_condition(self):
        result = FileAnalyzer(get_extensions(['nd'])).analyze_source_code(
            'permissions.php', """<?php
class Permissions {
    public static function or($account) {
        return $account->active;
    }

    public static function canPublish($ready, $account, $override) {
        if ($ready AnD self::or($account) Or $override) {
            return true;
        }
        return false;
    }

    public static function canEdit($ready, $account, $override) {
        if ($ready && self::or($account) || $override) {
            return true;
        }
        return false;
    }

    public static function canReview($ready, $verified, $account, $override) {
        if ($ready AnD self::or(($verified AnD $account) Or $override)) {
            return true;
        }
        return false;
    }

    public static function canApprove($ready, $verified, $account) {
        if (self::or($verified && $account) && $ready) {
            return true;
        }
        return false;
    }
}
""").function_list
        self.assertEqual([('Permissions::or', 0), ('Permissions::canPublish', 1),
                          ('Permissions::canEdit', 1),
                          ('Permissions::canReview', 1), ('Permissions::canApprove', 1)],
                         [(f.name, f.max_nesting_depth) for f in result])

    def test_word_operators_count_and_keep_their_case_insensitive_sequences(self):
        self.assertEqual(
            [('canPublish', 5, 3, 1, 1,
              [['if', 3], ['&&', 3], ['&&', 3], ['||', 3]])],
            php_metrics("""<?php
function canPublish($ready, $approved, $verified, $isAdmin) {
    if ($ready and $approved AND $verified or $isAdmin) {
        return true;
    }
    return false;
}
"""))

    def test_xor_keeps_both_operands_on_the_same_path(self):
        self.assertEqual(
            [('matchesOne', 2, 1, 1, 1, [['if', 3]])],
            php_metrics("""<?php
function matchesOne($primary, $fallback) {
    if ($primary xor $fallback) {
        return true;
    }
    return false;
}
"""))

    def test_word_operator_names_count_only_when_used_as_operators(self):
        self.assertEqual(
            [('Rule::or', 1, 0, 0, 0, []),
             ('validate', 2, 1, 0, 0, [['||', 10]])],
            php_metrics("""<?php
class Rule {
    public const AND = 1, OR = 2;

    public function or($alternative) {
        return new self($this, self::OR, $alternative);
    }
}
function validate($rule, $alternative, $value) {
    return $rule->or($alternative)->matches($value) OR $value === null;
}
"""))

    def test_word_operator_next_to_a_qualified_name(self):
        self.assertEqual(
            [('isReady', 2, 1, 0, 0, [['&&', 3]])],
            php_metrics(r"""<?php
function isReady($job) {
    return Or\Rules::matches($job) and \is_readable($job->path);
}
"""))

    def test_word_from_ambiguous_template_does_not_count(self):
        metrics = php_metrics("""<?php
function render($view, $ready, $visible) {
    $show = $ready and $visible;
    return "Preview: {$view->capture(function () { ?>
<script>
    const sample = "Use '<?' to reopen PHP and then close the blocks with }}.";
</script>
<?php
})}
See the report if maintenance is active.";
}
function status() { return 'ready'; }
""")
        self.assertEqual([('render', 2, 1), ('status', 1, 0)],
                         [(name, ccn, cognitive) for name, ccn, cognitive, *_ in metrics])

    def test_words_in_interpolated_keys_and_shell_text_are_not_operators(self):
        metrics = php_metrics("""<?php
function labels($titles) {
    $label = "{$titles["bread and butter"]}";
    return $label ?: `echo bread or butter`;
}
function available($ready, $enabled) {
    return $ready and $enabled;
}
""")
        self.assertEqual([('labels', 1, 0), ('available', 2, 1)],
                         [(name, ccn, cognitive) for name, ccn, cognitive, *_ in metrics])

    def test_word_operator_inside_a_unicode_identifier_does_not_count(self):
        metrics = php_metrics("""<?php
define("RE\\u{0301}SUME\\u{0301}OR", true);
function hasFallback(): bool {
    return RÉSUMÉOR ? true : false;
}
""")
        self.assertEqual([('hasFallback', 2, 1)],
                         [(name, ccn, cognitive) for name, ccn, cognitive, *_ in metrics])

    def test_word_operators_resume_after_template_string(self):
        metrics = php_metrics("""<?php
function render(Preview $view): string {
    return "Preview: {$view->capture(function () { ?><? echo 'preview'; ?><?php })}";
}
function status(bool $left, bool $right): bool {
    return $left and $right;
}
?>
<p>and or</p>
<?php
function afterMarkup(bool $left, bool $right): bool {
    return $left or $right;
}
""")
        self.assertEqual([('render', 1, 0), ('status', 2, 1), ('afterMarkup', 2, 1)],
                         [(name, ccn, cognitive) for name, ccn, cognitive, *_ in metrics])

    def test_word_operator_after_a_short_open_tag(self):
        metrics = php_metrics("""<?php
function shortTag($ready, $visible) {
    ?><? if ($ready and $visible) { echo 1; } ?><?php
}
function after() {}
""")
        self.assertEqual([('shortTag', 3, 2, 1, 1, [['if', 3], ['&&', 3]]),
                          ('after', 1, 0, 0, 0, [])], metrics)

    def test_word_operators_skip_xml_processing_instructions(self):
        metrics = php_metrics("""<?php
function renderFilter(): void {
    ?>
    <filter><?condition enabled and visible ?></filter>
    <?php
}

function isVisible(bool $enabled, bool $visible): bool {
    return $enabled and $visible;
}
""")
        self.assertEqual([('renderFilter', 1, 0), ('isVisible', 2, 1)],
                         [(name, ccn, cognitive) for name, ccn, cognitive, *_ in metrics])

    def test_word_operator_can_touch_a_numeric_operand(self):
        for expression in ('1and', '0or', '1_000and', '.5and', '1e2and', '0x1or', '0b10and', '0o7or'):
            with self.subTest(expression=expression):
                metrics = php_metrics(f"""<?php
function isAvailable(bool $available): bool {{
    return {expression} $available;
}}
""")
                self.assertEqual([('isAvailable', 2, 1)],
                                 [(name, ccn, cognitive) for name, ccn, cognitive, *_ in metrics])

    def test_member_named_function_can_be_the_left_operand(self):
        metrics = php_metrics("""<?php
function allow($rule, $fallback) {
    return $rule->function or /* default */ $fallback;
}
""")
        self.assertEqual([('allow', 2, 1, 0, 0, [['||', 3]])], metrics)

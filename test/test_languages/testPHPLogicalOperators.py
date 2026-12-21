import unittest
from lizard import FileAnalyzer, get_extensions
from .php_helpers import php_metrics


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

    def test_member_named_function_can_be_the_left_operand(self):
        metrics = php_metrics("""<?php
function allow($rule, $fallback) {
    return $rule->function or /* default */ $fallback;
}
""")
        self.assertEqual([('allow', 2, 1, 0, 0, [['||', 3]])], metrics)

    def test_word_operators_count_like_symbol_operators(self):
        source = """<?php
function canMerge($ready, $reviewed) { return $ready and $reviewed; }
function mixedCase($a, $b, $c) { return $a AND $b Or $c; }
function exactlyOne($a, $b) { return $a xor $b; }
"""
        symbols = source.replace(' and ', ' && ').replace(' AND ', ' && ').replace(' Or ', ' || ')
        self.assertEqual(
            [('canMerge', 2, 1, 0, 0, [['&&', 2]]),
             ('mixedCase', 3, 2, 0, 0, [['&&', 3], ['||', 3]]),
             ('exactlyOne', 1, 0, 0, 0, [])],
            php_metrics(source))
        self.assertEqual(php_metrics(symbols), php_metrics(source))

    def test_enum_case_and_named_argument_are_not_word_operators(self):
        def metrics(source_code):
            result = FileAnalyzer(get_extensions(["outside"])) \
                .analyze_source_code("a.php", source_code)
            return [(f.name, f.cyclomatic_complexity)
                    for f in result.function_list]
        source = """<?php
enum Junction {
    case Or;
    const OR = 2;
}
function combine($x) {
    return h(and: $x, or: Rule::AND);
}
"""
        other_names = source.replace('Or;', 'Either;').replace('OR =', 'EITHER =') \
            .replace('and:', 'both:').replace('or:', 'either:').replace('::AND', '::BOTH')
        self.assertEqual(('combine', 1), metrics(source)[0])
        self.assertEqual(metrics(other_names), metrics(source))

    def test_reference_returning_method_and_nullsafe_call_named_like_a_word_operator(self):
        self.assertEqual(
            [('Rule::or', 1, 0, 0, 0, [])],
            php_metrics("""<?php
class Rule {
    public function &or($rule, $x) {
        return $rule?->and($x);
    }
}
"""))

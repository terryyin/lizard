"""A call through a member operator is recursion only on the current object."""

import copy
import pickle
from time import process_time

import pytest

from lizard import FileAnalyzer, get_extensions
from lizard_ext.lizardcognitive import LizardExtension as Cognitive

from lizard_languages.php import PHPReader

from .testCognitiveComplexity import cogc


def test_php_counts_only_calls_on_this():
    assert cogc("retry.php", """<?php
        class RetryPlan {
            public function refresh($fallback) { $fallback?->refresh(null); }
            public function run(int $remaining): int {
                if ($remaining > 0) return $this->run($remaining - 1);
                return 0;
            }
            function opt() { $this?->opt(); }
            function via($f) { getProvider($f)?->via(); }
        }
    """) == [0, 2, 1, 0]


def test_groovy_counts_safe_calls_on_this_but_no_spread_calls():
    assert cogc("RetryPlan.groovy", """
        class RetryPlan {
            def g(o) { o?.g() }
            def h(l) { l*.h() }
            def k() { this?.k() }
            def via(f) { getProvider(f)?.via() }
            def retry(int remaining) {
                if (remaining > 0) this.retry(remaining - 1)
            }
        }
    """) == [0, 0, 1, 0, 2]


def test_kotlin_counts_calls_on_a_nullable_this():
    assert cogc("WorkQueue.kt", """
        class WorkQueue
        fun WorkQueue?.drain(limit: Int) {
            if (limit > 0) this?.drain(limit - 1)
        }
        fun WorkQueue?.refill() { this!!.refill() }
        fun WorkQueue.next() { this.next() }
        fun j(other: WorkQueue?) { other?.j() }
    """) == [2, 1, 1, 0]


@pytest.mark.parametrize(("function", "expected"), [
    ("M.b = function(self) self:b() end", 1),
    ("M.b = function(self) self.b(self) end", 1),
    ("function M.d(self) self:d() end", 1),
    ("function M.d(self) self.d(self) end", 1),
    ("function M.sub.d(self) self:d() end", 1),
    ("M.f = function(self, o) o:f() end", 0),
    ("function M.f(self, o) o:f() end", 0),
    ("function M.find(path) path:find() end", 0),
    ("M.find = function(path) path:find() end", 0),
    ("local function drain(fallback) fallback:drain() end", 0),
    ("local function retry(n) return retry(n - 1) end", 1),
    # A dotted name is no variable: this is another function.
    ("function M.find(path) return find(path) end", 0),
])
def test_lua_counts_only_calls_on_the_self_parameter(function, expected):
    assert cogc("plan.lua", function) == [expected]


def test_lua_self_in_a_closure_belongs_to_the_enclosing_method():
    assert cogc("highlighter.lua", """
        function M.attach(self)
            listen({ on_detach = function() self:on_detach() end })
        end
    """) == [0, 0]


@pytest.mark.parametrize(("filename", "code"), [
    ("menu.js", "function hide() { var $this = $(this); $this.hide(); }"),
    ("plan.rb", "def self.run\n  self.run()\nend"),
], ids=["js-$this-variable", "ruby-dotted-name"])
def test_receiver_syntax_of_one_language_does_not_reach_another(filename, code):
    assert cogc(filename, code) == [0]


@pytest.mark.parametrize(("body", "expected"), [
    ("if ($items) { return self::flatten($items); }", 2),
    ("if ($items) { return static::flatten($items); }", 2),
    ("self::flatten($items); static::flatten($items);", 1),
    ("run(self: flatten(1)); self::flatten($items);", 1),
    ("return self::flatten(...$items);", 1),
    ("return self::flatten(array_map(trim(...), $items));", 1),
    ("return self::flatten(self::flatten(...));", 1),
    ("return $items ? self::flatten($items) : [];", 2),
    ("// The function calls itself.\n return self::flatten($items);", 1),
    ("$name = Str::class; return self::flatten($items);", 1),
    ("$name = [Str::CLASS, Str::FN, Str::FUNCTION]; return self::flatten($items);", 1),
    ("self::flatten($items); printf('<%1$s>', 'td');", 1),
    ("echo \"{$items['a b'][0]} of {$items?->count()}\"; return self::flatten($items);", 1),
    ("?> caf\u00e9 <?php self::flatten($items);", 1),
    ("$note = '#[A]'; /* #[B] */ # #[C]\n return self::flatten($items);", 1),
    ("self::collapse($items); Str\\ self::flatten($items); self::flatten($items);", 1),
    ("return Str\\ self::flatten(self::flatten($items));", 1),
    ("Str\x7fself::flatten($items); self::flatten($items);", 1),
    ("Str\x7fstatic::flatten($items); static::flatten($items);", 1),
    ("return ~self::flatten($items);", 1),
    ("return self::flatten($items / 2); #\n", 1),
    ("#\n return self::flatten($items);", 1),
    ("return $items->class ?: self::flatten($items->function);", 1),
    ("return self :: flatten ( $items );", 1),
    ("return parent::flatten($items);", 0),
    ("return Str::flatten($items);", 0),
    ("return $items::flatten();", 0),
    ("return $self::flatten($items);", 0),
    ("return self::collapse($items);", 0),
    ("return self::$flatten($items);", 0),
    ("return [self::class, 'flatten'];", 0),
    ("return 'self::flatten()'; // self::flatten()\n", 0),
    # A property or a constant with this name can hold any class.
    ("return $items->self::flatten();", 0),
    ("return $items -> /* class */ self::flatten();", 0),
    ("return Str::self::flatten();", 0),
    # Before PHP 8, a qualified name can have spaces and comments.
    ("return Str\\self::flatten($items);", 0),
    ("return Str\\ self::flatten($items);", 0),
    ("return Str\\\nself::flatten($items);", 0),
    ("return Str\\/* class */self::flatten($items);", 0),
    ("return \\Str \\ # class\n self::flatten($items);", 0),
    ("return namespace\\ self::flatten($items);", 0),
])
def test_php_counts_self_calls_of_the_own_method(body, expected):
    assert _between_self_calls(body) == [1, expected, 1]


@pytest.mark.parametrize("reference", [
    "self::flatten(...)", "static::flatten(...)", "self::flatten( /* all */ ... /* all */ )",
    # PHP 8.6 leaves arguments open with ``...`` and ``?``.
    "self::flatten([1], ...)", "self::flatten(?)", "self::flatten(depth: ?, items: [[1]])",
    "self::flatten(self::flatten(...), ...)",
    "self::flatten(function () { ?>)<?php }, ...)",
])
def test_php_callable_reference_is_no_call(reference):
    assert _between_self_calls("return %s;" % reference) == [1, 0, 1]


@pytest.mark.parametrize("scope", [
    "new class { static function flatten() { self::flatten(); } }",
    "new class { static function flatten() {} static function run() { static::flatten(); } }",
    "new CLASS EXTENDS Str { FUNCTION run() { self::flatten(); } }",
    "new class { public $all { get => self::flatten(); } }",
    "new CLASS { public $all { get => self::flatten(); } }",
    "1; TRAIT Loads { public $all { get => self::flatten(); } }",
    "new class(function () { return 1; }) { static function flatten() { self::flatten(); } }",
    "fn() => new class(function () {}) implements A, B { static function flatten() { self::flatten(); } }",
    # ``Closure::bind`` can give a closure the scope of another class.
    "Closure::bind(function () { return self::flatten(); }, null, Str::class)",
    "Closure::bind(FUNCTION () { return self::flatten(); }, null, Str::class)",
    "Closure::bind(static fn($all) => [$all, self::flatten()], null, Str::class)",
])
def test_php_self_in_another_scope_is_not_the_own_class(scope):
    assert _between_self_calls("$inner = %s;" % scope) == [1, 0, 1]


@pytest.mark.parametrize("declaration", [
    "function &flatten()", "FUNCTION flatten()", "function  flatten()", "function /* all */ flatten()",
    "function & # all\n flatten()",
    # These braces do not end the method.
    "function flatten($all = static function () { return 1; })", "function &flatten($all = 'abc'{0})",
    "function flatten(public $all { get => (1); }, $one = [(2)])"])
def test_php_anonymous_class_in_any_method_is_another_scope(declaration):
    inner = "return new class { static function flatten() { self::flatten(); } };"
    assert _between_self_calls(inner, declaration) == [1, 0, 1]


@pytest.mark.parametrize("body", [
    # A part of a name or of a statement.  Before PHP 7.1, a name can have the byte 0x7f.
    "return Str\x7fself::flatten($items);",
    "return Str\x7fstatic::flatten($items);",
    "return Str\x80self::flatten($items);",
    "return Str\u20acself::flatten($items);",
    "return Str\u00a0self::flatten($items);",
    "return self::flatten\u20ac($items);",
    "return self\u00a0::flatten($items);",
    "return self::\u00a0flatten($items);",
    "return self::flatten\u3000($items);",
    "?><?php self ?><?php ::flatten($items);",
    "?>Items<?phpself::flatten($items);",
    "echo self::flatten ?><?php (1);",
    "echo $items->function ?><?php fn() => self::flatten($items);",
    # Text in a string that the tokenizer splits
    'return "{$items["self::flatten()"]}";',
    """return "{$items[key('}', "return self::flatten()")]}";""",
    r"""return "{$items['\'}' . "self::flatten()"]}";""",
    """return "{$items[/* } */ "self::flatten()"]}";""",
    'return "{$items[`echo }`]["self::flatten()"]}";',
    """return "${items["self::flatten()"]}";""",
    'return self::flatten("{$items["("]}", ...);',
    'echo "{$items["} function flatten() { self::flatten(); }"]}";',
    # Other text
    "return self::flatten(`echo )`, ...);",
    "return self::flatten(/* 1);",
    "return self::flatten(/** 1);",
    "echo `} function flatten() { self::flatten(); }`;",
    "return <<<'\u20ac'\nself::flatten()\n\u20ac;",
    "echo <<<END\nEND\u20ac } function flatten() { self::flatten(); }\nEND;",
    "// The key\r$first = '\n} function flatten() { self::flatten(); }\n';",
    "} } __HALT_COMPILER(); function flatten() { self::flatten();",
    # Before PHP 8, ``#[`` starts a comment.
    "#[self::flatten()]\n",
    "#[ } function flatten() { self::flatten(); ]\n",
    "#[ }]\n return new class { static function flatten() { self::flatten(); } };",
    "#[Don't]\n return 'self::flatten()';",
    "#[ /* ]\n return '*/ self::flatten()';",
    "#[Route('?>')]\nself::flatten($items);\n<?php ",
    "#[A]\n#[Route('?>')]\nself::flatten($items);\n<?php ",
    "return $items->#[A]\nself::flatten();",
    "return self::flatten(... #[A]\n);",
    "return Closure::bind(#[A] Str::\nfn() => self::flatten(), null, Str::class);",
    "return Closure::bind(#[A] Str::\nfunction () { return self::flatten(); }, null, Str::class);",
    # Without short tags, PHP prints the text after these tags.
    "?><?xml } function flatten() { self::flatten(); } ?><?php",
    "?><?php/* */ self::flatten(); ?><?php",
    "?><? self::flatten(); ?><?php",
    # Before PHP 5.4, this includes ``<?=``.
    "?><?= self::flatten() ?><?php",
    "?><?= static::flatten($items) ?><?php",
    # PHP 5 has more tags.
    "</script>self::flatten();<script language='php'>",
    "</SCRIPT\n>static::flatten();<script language='php'>",
    "%>self::flatten();<%",
    "</script>self::flatten();<?php",
    "%>self::flatten();<?php",
    "?><script language='php'> echo '<?php self::flatten(); ?>'; ?>\n<?php",
    "?><script language='php'> echo \"<?php self::flatten(); ?>\"; </script><?php",
    "?><% echo '<?php static::flatten(); ?>'; %><?php",
])
def test_php_text_that_looks_like_a_call_is_no_call(body):
    _, *middle, _ = _between_self_calls(body)
    assert middle and not any(middle)


def test_php_follows_each_method_in_its_own_braces():
    assert cogc("Tree.php", """<?php
        use function Closure\\bind;
        abstract class Tree {
            abstract protected static function walk($node);
            static function map($node) { return array_map(function ($n) { return $n; }, $node); }
            static function depth($node) { return self::depth($node); }
            static function size($node) { return self::depth($node); }
        }
        trait Walks { static function eachNode($node) { self::eachNode($node); } }
        function boot() { class Kernel extends App { static function run() { self::boot(); } } }
        function load() { trait Loads { public $all { get => self::load(); } } }
    """) == [0, 1, 0, 1, 0, 0]


@pytest.mark.parametrize("name", ["fn", "class", "trait", "function"])
def test_php_method_with_the_name_of_a_scope(name):
    declaration = "static function %s()" % name
    call = "return self::%s();" % name
    assert cogc("Arr.php", "<?php class Arr { %s { %s } }" % (declaration, call)) == [1]
    assert cogc("Arr.php", "<?php class Arr { %s { return new class { %s { %s } }; } }" % (
        declaration, declaration, call)) == [0]


@pytest.mark.parametrize("default", ["['a', 'b'][0]", "'{'"])
def test_php_self_call_after_a_default_value(default):
    declaration = "static function flatten($items, $map = %s)" % default
    assert _between_self_calls("return self::flatten($items);", declaration) == [1, 1, 1]


@pytest.mark.parametrize("hooks", [
    "{ get { function __construct() { self::__construct(); } } }",
    "{ get => self::__construct(1); }",
    "{ set(array $all) { static::__construct($all); } }",
])
def test_php_call_in_a_parameter_is_no_call_of_the_method(hooks):
    """The hook is another function."""
    assert _between_self_calls("", "function __construct(public $all %s)" % hooks) == [1, 0, 1]


@pytest.mark.parametrize("statement", [
    "if ($event->function) { run(); }",
    "if ($kind === T::FUNCTION) { run(); }",
    "if (run(function: 1)) { run(); }",
    "$kind = match ($kind) { T::FUNCTION => 1, default => 2 };",
    "if ($kind) { $kind = match ($kind) { T::FUNCTION => 1, default => 2 }; }",
])
def test_php_member_named_function_starts_no_method(statement):
    inner = "return new class { static %s walk() { self::walk(); } };"
    code = "<?php %s class Tree { static function walk() { %s } }"
    assert cogc("Tree.php", code % (statement, "self::walk();"))[-1:] == [1]
    assert cogc("Tree.php", code % (statement, inner % "function"))[-1:] == [0]
    assert cogc("Tree.php", code % (statement, inner % "Function"))[-1:] == [0]


@pytest.mark.parametrize("earlier", [
    "class A { static function walk() {} }",
    "class A { static FUNCTION & /* all */ WALK() {} }",
    "echo <<<END\nEND;\n",
    "#[A] ",
    "echo 1 ?><?php",
    "$all\u00a0= 1;",
    "__HALT_COMPILER();",
    "/* all",
    "/** all",
    "echo '",
    "echo \"",
    "// The key\r$first = '\n",
])
def test_php_leaves_out_a_call_that_is_not_plain(earlier):
    """Another method can have the name, or PHP can read the code in another way."""
    assert cogc("Tree.php", """<?php %s
        class Tree { static function walk() { self::walk(); } }
    """ % earlier)[-1:] == [0]


def test_php_names_of_methods_ignore_the_case():
    code = "<?php class A { static function walk() {} } class B { static function WALK() { self::WALK(); } }"
    assert cogc("Tree.php", code) == [0, 0]


def test_php_counts_a_self_call_after_inline_text():
    assert cogc("Tree.php", "<p>\n<?php class Tree { static function walk() { self::walk(); } }") == [1]


@pytest.mark.parametrize("prefix", ["Str\\", "$items->"])
@pytest.mark.parametrize("ignored", ["", "\x00", "\x01"])
def test_php_ignored_character_does_not_end_a_longer_name(prefix, ignored):
    """PHP 7 skips such a character with a warning."""
    assert _between_self_calls("return %s%sself::flatten($items);" % (prefix, ignored))[1] == 0


@pytest.mark.parametrize("end", ["?> <?php", "?>\n<?php", "?><?php"])
def test_php_closing_tag_ends_an_abstract_method(end):
    """The body of the hook is no body of the method."""
    assert set(cogc("Tree.php", """<?php abstract class Tree {
        abstract static function walk($node) %s
        public $all { get => self::walk(1); }
    }""" % end)) == {0}


def test_php_judges_only_the_first_call_of_a_method():
    assert _between_self_calls("$all = self::flatten(...); return self::flatten($items);") == [1, 0, 1]


def test_php_reads_unfinished_calls_in_linear_time():
    methods = ["static function walk%d() { self::walk%d([(1); } " % (i, i) for i in range(2000)]
    start = process_time()

    result = cogc("Tree.php", "<?php class Tree { %s }" % "".join(methods))

    assert result == [0] * 2000
    assert process_time() - start < 2


@pytest.mark.parametrize("text", [
    "echo <<<END\nEND;\n", "$note = '\u00a0';", "?> <td>${price}</td> <?php", "?> {$items|join:\"a\"} <?php"])
def test_php_unclear_text_hides_all_calls_of_the_file(text):
    assert _between_self_calls("self::flatten($items); " + text) == [0, 0, 0]


def test_php_follows_the_methods_after_an_imported_function():
    """The first parentheses after the import are not its parameters."""
    assert cogc("Tree.php", """<?php
        use function Closure\\bind;
        run(new class { static function walk($node) { self::walk($node); } });
    """) == [1]


@pytest.mark.parametrize("duplicate", [copy.deepcopy, lambda tokens: pickle.loads(pickle.dumps(tokens))])
def test_php_self_call_survives_a_copy_of_the_tokens(duplicate):
    def extension(tokens, _):
        return duplicate(list(tokens))
    extension.ordering_index = 1
    code = "<?php class Arr { static function flatten() { self::flatten(); } }"
    result = FileAnalyzer(get_extensions([extension, Cognitive()])).analyze_source_code("Arr.php", code)
    assert [function.cognitive_complexity for function in result.function_list] == [1]


def _between_self_calls(body, declaration="public static function flatten($items, $depth = 1)"):
    return cogc("Arr.php", """<?php
        class Arr {
            static function first($items) { return self::first($items); }
            %s { %s }
            static function last($items) { return self::last($items); }
        }
    """ % (declaration, body))

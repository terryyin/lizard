"""A call through a member operator is recursion only on the current object."""

import pytest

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
    ("return self::flatten(...$items);", 1),
    ("return self::flatten(array_map(trim(...), $items));", 1),
    ("return self :: /* again */\n flatten($items);", 1),
    ("return $items ? self::flatten($items) : [];", 2),
    ("return parent::flatten($items);", 0),
    ("return Str::flatten($items);", 0),
    ("return $items::flatten();", 0),
    ("return $self::flatten($items);", 0),
    ("return self::collapse($items);", 0),
    ("return self::$flatten($items);", 0),
    ("return self::flatten;", 0),
    ("return array_map([self::class, 'flatten'], $items);", 0),
    ("return flatten($items);", 0),
    # A property or a constant with this name can hold any class.
    ("return $items->self::flatten();", 0),
    ("return Str::self::flatten();", 0),
])
def test_php_counts_static_calls_on_the_own_class(body, expected):
    assert _flatten_and_first(body) == [expected, 1]


@pytest.mark.parametrize("reference", [
    "self::flatten(...)", "static::flatten(...)", "self::flatten( /* all */ ... )",
    # PHP 8.6 leaves arguments open with ``...`` and ``?``.
    "self::flatten([1], ...)", "self::flatten(?)", "static::flatten(depth: ?, items: [[1]])",
])
def test_php_callable_reference_is_no_call(reference):
    assert _flatten_and_first("return %s;" % reference) == [0, 1]


@pytest.mark.parametrize("scope", [
    "new class { static function flatten() {} static function run() { self::flatten(); } }",
    "new class { static function flatten() {} static function run() { static::flatten(); } }",
    "new CLASS EXTENDS Str { function run() { self::flatten(); } }",
    "new class($items) implements A, B { function run() { { } self::flatten(); } }",
    "new class(fn() => [1]) { function run() { new class {}; self::flatten(); } }",
    "fn() => new class implements A, B { static function flatten() { self::flatten(); } }",
    # ``Closure::bind`` can give a closure the scope of another class.
    "Closure::bind(function () { return self::flatten(); }, null, Str::class)",
    "Closure::bind(static function &() { return self::flatten(); }, null, Str::class)",
    "Closure::bind(fn($all) => [$all, self::flatten()], null, Str::class)",
])
def test_php_self_in_another_scope_is_not_the_own_class(scope):
    assert _flatten_and_first("$inner = %s;" % scope) == [0, 1]
    assert _flatten_and_first("$inner = %s; self::flatten($items);" % scope) == [1, 1]


@pytest.mark.parametrize("body", [
    'return "{$items["self::flatten()"]}";',
    """return "{$items[key('}', "return self::flatten()")]}";""",
    """$first = "{$items['a"b']}"; return trim('self::flatten()', "x");""",
    'return self::flatten("{$items["("]}", ...);',
    "return `echo self::flatten()`;",
    'return "{$items[/* } */ "self::flatten()"]}";',
    "return <<<'\u20ac'\nself::flatten()\n\u20ac;",
    "return <<<END\nEND\u20ac self::flatten()\nEND;",
    "return <<<END\n{$items[<<<'KEY'\nEND self::flatten()\nKEY]}\nEND;",
    "return <<<END\rself::flatten()\rEND;",
    "return <<<END\n\rEND . '\nEND . self::flatten()';",
    "// The key\r$first = '\nself::flatten()\n';",
])
def test_php_text_in_a_split_string_is_no_call(body):
    assert _flatten_and_first(body)[0] == 0


@pytest.mark.parametrize("string", [
    '"{$items[0]} of ${count}"', r'''"{$items['}']}\n\""''', '"{ $items[0] }"',
    """<<<END\n{$items['a']} {$items["b"]} \\{$count\nEND""", "<<<'END'\n{$items\nEND", "'{$items' /* {$items */",
    "$caf\u00e9->men\u00fc . '\u20ac'",
])
def test_php_counts_a_call_after_a_complete_string(string):
    assert _flatten_and_first("echo %s; self::flatten($items);" % string) == [1, 1]


def test_php_counts_a_call_after_inline_text_with_accents():
    assert _flatten_and_first("?> caf\u00e9 <?php self::flatten($items);") == [1, 1]


def test_php_name_with_a_symbol_is_not_the_part_before_or_after_it():
    assert cogc("Price.php", """<?php
        class Price {
            static function sum($items) { return Price\u20acself::sum($items); }
            static function total\u20ac($items) { return self::total($items); }
            static function total($items) { return 1; }
        }
    """) == [0, 0, 0]


@pytest.mark.parametrize("call", ["Arr\u00a0self::flatten($items)", "self::flatten\u00a0($items)"])
def test_php_name_with_a_no_break_space_is_not_the_part_before_or_after_it(call):
    assert _flatten_and_first("return %s;" % call)[0] == 0


@pytest.mark.parametrize("class_name", ["phpself", "phpstatic"])
def test_php_class_name_after_a_short_tag_keeps_its_prefix(class_name):
    assert _flatten_and_first("?>Items<?%s::flatten($items);" % class_name) == [0, 1]


@pytest.mark.parametrize("body", [
    "echo self::flatten ?><?php (1);",
    "echo static::flatten // The constant ?><?php (1);",
    "echo $items->function ?><?php fn() => self::flatten($items);",
    "echo $items->function ?><?php function () { self::flatten($items); };",
])
def test_php_closing_tag_ends_the_statement_before_a_call(body):
    assert _flatten_and_first(body)[0] == 0


def test_php_tags_with_a_custom_token_hook(monkeypatch):
    generate_tokens = PHPReader.generate_tokens
    monkeypatch.setattr(PHPReader, "generate_tokens", staticmethod(
        lambda code: generate_tokens(code, token_class=lambda match: match[0].lower())))
    assert _flatten_and_first("echo self::flatten ?><?php (1);")[0] == 0
    assert _flatten_and_first("?>Items<?phpSELF::flatten($items);")[0] == 0
    assert _flatten_and_first("?>Items<?phpStatic::flatten($items);")[0] == 0
    assert _flatten_and_first("SELF::flatten($items);") == [1, 1]


def test_php_adjacent_tags_add_no_token():
    assert list(PHPReader.generate_tokens("<?php 1 ?><?php /* one */ + 1;")) == [
        " ", "1", " ", " ", "/* one */", " ", "+", " ", "1", ";"]


@pytest.mark.parametrize("directive", ["__halt_compiler", "__HALT_COMPILER"])
def test_php_data_after_the_code_is_no_call(directive):
    assert cogc("installer.php", """<?php
        class Arr { static function flatten($items) { return self::flatten($items); } }
        %s(); class Str { static function limit($text) { self::limit($text); } }
    """ % directive) == [1, 0]


def test_php_static_calls_in_a_trait_and_in_a_class_inside_a_function():
    assert cogc("Macroable.php", """<?php
        trait Macroable { static function mixin($m) { self::mixin($m); } }
        class Str { static function mixin($m) { Macroable::mixin($m); } }
        function boot() { class Kernel extends App { function run() { self::boot(); } } }
    """) == [1, 0, 0]


def test_php_method_named_like_a_keyword_calls_itself():
    assert cogc("Router.php", """<?php
        class Router {
            static function match($path) { return self::match($path); }
            static function list($path) { return static::list($path); }
        }
    """) == [1, 1]


@pytest.mark.parametrize(("filename", "code"), [
    ("modules.rs", "fn run() {} impl Job { fn run(&self) { self::run(); } }"),
    ("Job.java", "class Job { void run() { submit(this::run); } }"),
], ids=["rust-module-path", "java-method-reference"])
def test_static_receivers_of_php_do_not_reach_another_language(filename, code):
    assert set(cogc(filename, code)) == {0}


def _flatten_and_first(body):
    return cogc("Arr.php", """<?php
        class Arr {
            public static function flatten($items) { %s }
            public static function first($items) { return $items ? $items[0] : null; }
        }
    """ % body)

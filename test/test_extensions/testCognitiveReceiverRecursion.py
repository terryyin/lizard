"""A call through a member operator is recursion only on the current object."""

import pytest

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
    ("local function retry(n) return 'x' .. retry(n - 1) end", 1),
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
    ("if ($items) { return Arr::flatten($items); }", 2),
    ("self::flatten($items); static::flatten($items); Arr::flatten($items);", 1),
    ("array_map(function ($item) { return self::flatten($item); }, $items);", 1),
    # As with `$this->flatten(...)`, the method runs again for each item.
    ("return array_map(self::flatten(...), $items);", 1),
    ("return parent::flatten($items);", 0),
    ("return Str::flatten($items);", 0),
    ("return $items::flatten();", 0),
    (r"return \Illuminate\Support\Arr::flatten($items);", 0),
    ("return $this->Arr::flatten($items);", 0),
    ("return self::collapse($items);", 0),
    ("return self::$flatten($items);", 0),
    ("return self::flatten;", 0),
    ("return array_map([self::class, 'flatten'], $items);", 0),
    ("return array_map('self::flatten', $items);", 0),
    ("return flatten($items);", 0),
])
def test_php_counts_static_calls_on_the_own_class(body, expected):
    assert cogc("Arr.php", r"""<?php
        namespace App\Support;
        class Arr {
            public static function flatten($items) { %s }
        }
    """ % body) == [expected]


def test_php_static_call_in_a_trait_and_in_the_next_class():
    assert cogc("Macroable.php", """<?php
        trait Macroable { static function mixin($m) { self::mixin($m); } }
        class Str { static function mixin($m) { Macroable::mixin($m); } }
    """) == [1, 0]


@pytest.mark.parametrize(("function", "expected"), [
    ("function M:walk(t) if t then self:walk(t.next) end end", 2),
    ("function M:walk(t) self.walk(self, t) end", 1),
    ("function M:walk(t) M.walk(self, t) end", 1),
    ("function M.sub:walk(t) self:walk(t) end", 1),
    ("function M:walk(t) self:walk(t); self:walk(t) end", 1),
    ("function M:walk(t) t:walk() end", 0),
    ("function M:walk(t) self.child:walk(t) end", 0),
    ("function M:walk(t) Base.walk(self, t) end", 0),
    ("function M:walk(t) walk(t) end", 0),
    ("function M:walk(t) self:step(t) end", 0),
    ("function M:walk(t) return self.walk end", 0),
])
def test_lua_counts_calls_on_self_in_a_colon_method(function, expected):
    assert cogc("tree.lua", function) == [expected]


@pytest.mark.parametrize(("function", "expected"), [
    ("function M.copy(t) if t then return M.copy(t.next) end end", 2),
    ("function M.copy(t) return 'copy ' .. M.copy(t) end", 1),
    ("function M.copy(self) return M:copy() end", 1),
    ("function M.sub.copy(t) return M.sub.copy(t) end", 1),
    ("function copy.copy(t) return copy.copy(t) end", 1),
    ("function M.copy(t) return M.sub.copy(t) end", 0),
    ("function M.sub.copy(t) return M.copy(t) end", 0),
    ("function M.sub.copy(t) return sub.copy(t) end", 0),
    ("function M.sub.copy(t) return M.other.copy(t) end", 0),
    ("function M.copy(t) return t.M.copy(t) end", 0),
    ("function copy.copy(t) return t.copy.copy(t) end", 0),
    ("function M.copy(t) return other.copy(M) end", 0),
    ("function M.copy(t) M.log(t) return other.copy(t) end", 0),
    ("function M.copy(t) return map(t, M.copy) end", 0),
    ("function cache.get(cache, key) return cache.get(key) end", 0),
    ("function M.sub.copy(t, M) return M.sub.copy(t) end", 0),
    ("function M.copy(t) return M.copy_all(t) end", 0),
    ("function M.copy(t) return t end", 0),
])
def test_lua_counts_calls_through_the_own_table(function, expected):
    assert cogc("table.lua", function) == [expected]


def test_lua_own_table_in_a_closure_belongs_to_the_enclosing_function():
    assert cogc("retry.lua", """
        function M.retry(n)
            schedule(function() M.retry(n - 1) end)
        end
        function M.start(n) M.retry(n) end
    """) == [0, 0, 0]


@pytest.mark.parametrize(("filename", "code"), [
    ("modules.rs", "fn run() {} impl Job { fn run(&self) { self::run(); } }"),
    ("Job.java", "class Job { void run() { submit(this::run); } }"),
], ids=["rust-module-path", "java-method-reference"])
def test_static_receivers_of_php_do_not_reach_another_language(filename, code):
    assert set(cogc(filename, code)) == {0}

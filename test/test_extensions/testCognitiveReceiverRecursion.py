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

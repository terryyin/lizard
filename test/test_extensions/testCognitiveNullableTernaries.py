"""Cognitive ternaries in languages where `?` also marks a nullable type."""

import pytest

from .testCognitiveComplexity import cogc


@pytest.mark.parametrize(("body", "expected"), [
    ("return value ? True : False;", 1),
    ("return value is string ? text : fallback;", 1),
    ("return Format(text: quoted ? text : fallback, width: wide ? full : half);", 2),
    ("return new Style { Color = active ? on : off, Width = wide ? full : half };", 2),
    ("if (active ? ready : idle) { Start(); }", 2),
    ("return first ? second ? a : b : c;", 3),
    ("return first ? a : second ? b : c;", 3),
    ("switch (kind) { case 1: return active ? on : off; case Last: break; }", 3),
    # The nullable type after the ternary does not add a point.
    ("int size = wide ? full : half; int? limit = null; while (size > limit) size--;", 2),
])
def test_csharp_ternary_with_a_name_in_the_middle(body, expected):
    assert cogc("Example.cs", """
        class Example {
            object Run() { %s }
            void After() {}
        }""" % body) == [expected, 0]


@pytest.mark.parametrize("body", [
    "int? limit = null;",
    "Style? style; style = null;",
    "var style = (Style?)value;",
    "var limits = new Dictionary<string, int?>();",
    "(int? width, Style? style) = Read();",
    "Func<int?, int> size = (int? limit) => 0;",
    "style?.Reset();",
    "return style ?? fallback;",
])
def test_csharp_nullable_types_add_nothing(body):
    assert cogc("Example.cs", "class Example { object Run() { %s } }" % body) == [0]


@pytest.mark.parametrize(("body", "expected"), [
    ("return quiet ? nil : text", 1),
    ("return active ? .on : .off", 1),
    ("return active ? super.title : text", 1),
    ("return active ?\n text : fallback", 1),
    ("return format(text: quoted ? text : fallback, width: wide ? full : half)", 2),
    ("return [first: active ? on : off, second: wide ? full : half]", 2),
    ("guard active ? ready : idle else { return nil }", 2),
    ("return first ? second ? a : b : c", 3),
    ("return first ? a : second ? b : c", 3),
    ("switch kind { case let last?: return active ? on : off\n default: return nil }", 3),
    # The optional type after the ternary does not add a point.
    ("let size = wide ? full : half\n let limit: [Int]? = nil\n while size > 0 { }", 2),
])
def test_swift_ternary(body, expected):
    assert cogc("Example.swift", """
        func run() -> Any? { %s }
        func after() {}
    """ % body) == [expected, 0]


@pytest.mark.parametrize("body", [
    "let limits: [Int]? = nil",
    "let limits: [String: Array<Int>?] = [:]",
    "let style = value as? Style",
    "return items?[0]?.title ?? fallback",
    "limit ?= fallback",     # a custom operator
])
def test_swift_optionals_add_nothing(body):
    assert cogc("Example.swift", "func run() { %s }" % body) == [0]

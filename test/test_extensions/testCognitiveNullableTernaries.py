"""Cognitive ternaries in C#, where `?` also marks a nullable type."""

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
    ("return first ? second\n ? 1 : 2 : 3;", 3),
    ("return first ? a\n : second ? b\n : c;", 3),
    ("return active ? (Style?)style : value is Style ? other : null;", 3),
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
    # The line break would end the outer ternary if it started at its own `?`.
    ("return first ? second\n ? 1 : 2 : 3", 3),
    # A regex literal has no ternary.
    ("_ = /Content-Type: ?.+/", 0),
])
def test_swift_keeps_its_ternary_recognition(body, expected):
    assert cogc("Example.swift", """
        func run() { %s
        }
        func after() {}
    """ % body) == [expected, 0]

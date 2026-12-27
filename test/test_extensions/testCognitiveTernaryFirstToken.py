"""The first token after `?` decides between a ternary and other syntax."""

import pytest

from .testCognitiveComplexity import cogc

JAVA = """class Derived extends Base {
    Object run() { %s }
    void after() {}
}"""
JS = """class Derived extends Base {
    run() { %s }
    after() {}
}"""
DART = """class Derived extends Base {
    Object run() { %s }
    void after() {}
}"""
C = "int run() { %s }\nvoid after() {}"
SOURCES = {
    "a.java": JAVA, "a.groovy": JAVA, "a.cs": JAVA, "a.dart": DART,
    "a.js": JS, "a.jsx": JS, "a.ts": JS, "a.tsx": JS,
    "a.vue": "<script>\n" + JS + "\n</script>",
    "a.c": C, "a.cpp": C, "a.h": C,
    "a.m": "@implementation Derived\n- (id)run { %s }\n- (void)after {}\n@end",
    "a.php": "<?php function run() { %s }\nfunction after() {}",
    "a.pl": "sub run { %s }\nsub after { }",
    "a.sol": "contract Derived is Base { function run() public { %s }\n"
             "function after_() public {} }",
}


def run_and_after(filename, body):
    return cogc(filename, SOURCES[filename] % body)[:2]


@pytest.mark.parametrize(("filename", "body", "expected"), [
    ("a.java", "return other.matches(match) ? super.and(other) : other;", 1),
    ("a.java", "return active ? super::run : other;", 1),
    ("a.java", "return active ? super.<String>pick() : other;", 1),
    ("a.java", "return active ? Outer.super.run() : super.run();", 1),
    ("a.java", "if (active ? super.ready() : idle) { start(); }", 2),
    ("a.java", "return first ? second ? super.a() : b : super.c();", 3),
    ("a.java", "return first ? super.a() : second ? super.b() : c;", 3),
    ("a.java", "return pick(active ? super.a() : b, wide ? super.c() : d);", 2),
    ("a.java", "return active\n ? super.run()\n : other;", 1),
    ("a.java", "List<? super T> sink = active ? super.sink() : null; return sink;", 1),
    ("a.groovy", "return active ? super.run() : other", 1),
    ("a.dart", "return active ? super.run() : other;", 1),
    ("a.dart", "return active ? super[0] : other;", 1),
    ("a.dart", "return active ? .red : .blue;", 1),
    ("a.dart", "return active\n ? .symmetric(horizontal: wide ? .5 : 1)\n : .zero;", 3),
    ("a.sol", "return active ? super.run() : other;", 1),
    ("a.c", "int super = 1; return active ? super : 2;", 1),
    ("a.cpp", "int super = 1; return active ? super : 2;", 1),
    ("a.h", "int extends = 1; return active ? extends : 2;", 1),
    ("a.m", "return active ? super.title : other;", 1),
    ("a.cs", "var super = 1; return active ? super : 2;", 1),
    ("a.cs", "var extends = 1; return active ? extends.Size : 2;", 1),
    ("a.php", "return $active ? .5 : 1;", 1),
    ("a.pl", "return $active ? .5 : 1;", 1),
])
def test_ternary(filename, body, expected):
    assert run_and_after(filename, body) == [expected, 0]


@pytest.mark.parametrize("filename", ["a.js", "a.jsx", "a.ts", "a.tsx", "a.vue"])
@pytest.mark.parametrize(("body", "expected"), [
    ("return exact ? .6 : .7;", 1),
    ("return exact?.6:.7;", 1),
    ("return exact ? .6 : close ? .7 : .8;", 3),
    ("return scores.map(score => score ? .5 : 1);", 1),
    ("return scores?.first?.[0]?.(exact) ?? 1;", 0),
    ("return scores?.first ? .5 : 1;", 1),
])
def test_javascript_decimal_after_the_question_mark(filename, body, expected):
    source = SOURCES[filename] % body
    assert sum(cogc(filename, source)) == expected


@pytest.mark.parametrize("filename", ["a.java", "a.groovy"])
@pytest.mark.parametrize("body", [
    "List<? super T> sink = null;",
    "Map<? super K, ? extends V> map = null;",
    "Map<String, ? super V> map = null;",
    "Map<K, List<Set<List<? super T>>>> map = null;",
    "Map<List<List<List<? super K>>>, ? super V> map = null;",
    "List<? super T>[] sinks = null;",
    "List<? super T[]> sinks = null;",
    "List<@A ? super T> sink = null;",
    "List<@A(1) ? super T> sink = null;",
    "List<@A(1) ? extends T> source = null;",
    "Map<String, @A(1) ? super T> map = null;",
    "sink = (List<@A(1) ? super T>) other;",
    "for (Class<? super T> c : classes) { }",
    "accept((Comparator<? super T>) other);",
])
def test_wildcard_adds_nothing(filename, body):
    loops = body.startswith("for")
    assert run_and_after(filename, body) == [int(loops), 0]


@pytest.mark.parametrize("body", [
    "List<@A(1) ? super @B T> sink = null;",
    "Supplier<List<? super T>> make = ArrayList::new;",
])
def test_java_wildcard_adds_nothing(body):
    assert run_and_after("a.java", body) == [0, 0]


@pytest.mark.parametrize(("filename", "body"), [
    ("a.cs", "style?.Reset();"),
    ("a.cs", "style ?. Reset();"),
    ("a.cs", "Style? super = null;"),
    ("a.dart", "style?.reset(); style?..reset();"),
    ("a.groovy", "style?.reset()"),
    ("a.php", "$style?->reset();"),
    ("a.pl", r"$style =~ /ab?.c/;"),
])
def test_other_question_marks_add_nothing(filename, body):
    assert run_and_after(filename, body) == [0, 0]

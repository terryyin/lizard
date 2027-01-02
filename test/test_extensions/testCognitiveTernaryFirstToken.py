"""Java ternaries whose first branch starts with ``super``."""

import pytest

from .testCognitiveComplexity import cogc

CLASS = """class Derived extends Base {
    Object run() { %s }
    void after() {}
}"""


def run_and_after(body):
    return cogc("a.java", CLASS % body)


@pytest.mark.parametrize(("body", "expected"), [
    ("return other.matches(match) ? super.and(other) : other;", 1),
    ("return active ? super.<String>pick() : other;", 1),
    ("return active\n ? super.run()\n : other;", 1),
    ("if (active ? super.ready() : idle) { start(); }", 2),
    ("if (active) return ready() ? super.run() : other;", 3),
    ("return first ? second ? super.a() : b : super.c();", 3),
    ("return first ? super.a() : second ? super.b() : c;", 3),
    ("return pick(active ? super.a() : b, wide ? super.c() : d);", 2),
    ("return active ? super::run : other;", 1),
    ("List<? super T> sink = active ? super.sink() : null; return sink;", 1),
])
def test_super_branch(body, expected):
    assert run_and_after(body) == [expected, 0]


@pytest.mark.parametrize("body", [
    "List<? super T> sink = null;",
    "Map<? super K, ? extends V> map = null;",
    "List<@A ? super T> sink = null;",
    "List<@A(1) ? super T> sink = null;",
    "List<@A(1) ? super $T> sink = null;",
    "List<@A(1) ? super in> sink = null;",
    "List<@A(1) ? super @B T> sink = null;",
    "List<@A(1) ? super java.util.Date> sink = null;",
    "List<@A(1) ? super int[]> sink = null;",
    "List<@A(1) ? extends T> source = null;",
    r"List<@A(1) ?\u0020super T> u0022 = null;",
])
def test_wildcard_adds_nothing(body):
    assert run_and_after(body) == [0, 0]


@pytest.mark.parametrize("body", [
    r"/\u002a ? super.x */",
    r"/\uu002A ? super.x */",
    r'/* note *\u002f String text = "*/ ? super.x";',
    "/\\u002f ? super.x\n",
    "// note \\u000a /*\n ? super.x */",
    "// note \\u000D /*\n ? super.x */",
    r'String text = "say \u005c"a ? super.x\u005c"";',
    r'''char quote = \u0027"\u0027; String text = "? super.x";''',
    "// note\r/*\n ? super.x */",
])
def test_comment_and_literal_text_adds_nothing(body):
    assert run_and_after(body) == [0, 0]

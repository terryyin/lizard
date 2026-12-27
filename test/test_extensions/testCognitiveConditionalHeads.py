"""Cognitive complexity of `if`, `when` and `match` in a control header."""

import pytest

from .testCognitiveComplexity import cogc


@pytest.mark.parametrize(("body", "expected"), [
    # The `if` and its `else` add 2. The header adds no nesting to them.
    ("when (if (dual) first else second) { 1 -> show() }", 3),
    ("when (if (dual) { first } else { second }) { 1 -> show() }", 3),
    ("when (val mode = if (dual) first else second) { 1 -> show() }", 3),
    ("if (if (dual) first else second) show()", 3),
    ("if ((if (dual) first else second) > limit) show()", 3),
    ("while (if (dual) first else second) show()", 3),
    ("for (page in if (dual) first else second) show()", 3),
    ("if (if (dual) { first } else if (ready && open) { second } else { third } || last) show()", 6),
    ("if (if (dual && ready || open) first else second) show()", 5),
    ("if (if (if (dual) first else second) third else last) show()", 5),
    ("if (when (mode) { 1 -> first\n else -> second }) show()", 2),
    ("if (when (mode) { 1 -> { if (dual) first else second }\n else -> third }) show()", 5),
    ("if (pages.any { if (dual) it.first else it.second }) show()", 3),
    ("if (pages.any { if (dual) { if (ready) return } \n it.open }) show()", 4),
    ("if (check(if (dual) first else second) && (if (ready) third else last)) show()", 6),
])
def test_kotlin_conditional_in_a_header(body, expected):
    assert kotlin(body) == [expected, 0]


@pytest.mark.parametrize(("body", "expected"), [
    ("if (if (dual) first else second) show()", 3),
    ("if (if (dual) { first } else { second }) show()", 3),
    ("if ((if (dual) first else second) > limit) show()", 3),
    ("while (if (dual) first else second) show()", 3),
    ("for (page <- if (dual) first else second) show()", 3),
    ("for (page <- pages; other = if (dual) first else second) show()", 3),
    ("if (if (dual) { first } else if (ready && open) { second } else { third } || last) show()", 6),
    ("if (mode match { case 1 => first; case _ => second }) show()", 2),
    ("if (pages.exists { page => if (dual) page.first else page.second }) show()", 3),
])
def test_scala_conditional_in_a_header(body, expected):
    assert scala(body) == [expected, 0]


@pytest.mark.parametrize("header", [
    "if (if (dual) first else second)",
    "if (if (dual) { first } else { second })",
    "while (if (dual) first else second)",
])
@pytest.mark.parametrize(("language", "separator"), [("kotlin", "\n"), ("scala", ";")])
def test_header_conditional_adds_no_nesting_to_the_statements_after_it(
        header, language, separator):
    measure = {"kotlin": kotlin, "scala": scala}[language]

    # Header 3, the `if` in the body 2, the `if` after the structure 1.
    assert measure(header + " { if (ready) show() }" + separator + "if (last) show()") == [6, 0]


@pytest.mark.parametrize("guard", [
    "for (page <- pages if page > 0) show()",
    "for (page <- pages; if page > 0) show()",
    "for (page <- if (dual) first else second; if page > 0) show()",
])
def test_scala_generator_guard_in_parentheses_stays_uncounted(guard):
    assert scala(guard) == [3 if "else" in guard else 1, 0]


def test_scala_call_after_a_case_guard_is_no_header():
    # `match` 1, each guard 2, each `if` with its `else` 3.
    assert scala("""
        advertisement match {
          case Some(table) if table == version =>
            startUsingNextTable()
            report(
              if (gaveUp) "Gave up" else "Confirmed",
              version)
          case Some(table) if table != version =>
            report(
              if (gaveUp) "Gave up" else "Confirmed",
              version)
          case _ =>
        }
    """) == [11, 0]


def kotlin(body):
    return cogc("Viewer.kt", "fun render() {\n%s\n}\nfun close() { show() }\n" % body)


def scala(body):
    return cogc("Viewer.scala",
                "object Viewer {\ndef render() = {\n%s\n}\ndef close() = { show() }\n}\n" % body)

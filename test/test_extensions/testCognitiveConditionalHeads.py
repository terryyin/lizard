"""Cognitive complexity of an `if` expression in a Kotlin `when` subject."""

import pytest

from .testCognitiveComplexity import cogc


@pytest.mark.parametrize(("subject", "expected"), [
    # `when` 1. The `if` and its `else` add 2. The header adds no nesting.
    ("if (dual) first else second", 3),
    ("if (dual) { first } else { second }", 3),
    ("\nif (dual)\nfirst\nelse\nsecond\n", 3),
    ("if (dual) first else /* note */ second", 3),
    ("val mode = if (dual) first else second", 3),
    ("(if (dual) first else second)", 3),
    ("if (dual && ready || open) first else second", 5),
    ("if (check(dual, ready)) first else second", 3),
    # `else if` adds 1 in total.
    ("if (dual) first else if (ready) second else third", 4),
    ("if (dual) { first } else /* note */ if (ready) { second } else { third }", 4),
    # A branch nests an `if`. The parentheses of a condition do not.
    ("if (dual) if (ready) first else second else third", 6),
    ("if (dual) (if (ready) first else second) else third", 6),
    ("if (dual) first else show(if (ready) second else third)", 6),
    ("if (dual) first else second + if (ready) third else last", 6),
    ("if (if (dual) ready else open) first else second", 5),
    ("if (if (dual) ready else open) if (last) first else second else third", 8),
    ("if (dual) first else if (if (ready) open else last) second else third", 6),
    ("if (dual) first else if (ready) if (open) second else third else last", 7),
    # Each `if` ends before the next one starts.
    ("(if (dual) first else second) + (if (ready) third else last)", 5),
    ("if (dual) { first } else { second } + if (ready) { third } else { last }", 5),
    ("show(if (dual) first else second, if (ready) third else last)", 5),
    ("pages[if (dual) first else second] + if (ready) third else last", 5),
])
@pytest.mark.parametrize("template", ["", '"${mode}"'])
def test_conditional_in_a_when_subject(subject, expected, template):
    # The `if` after the `when` adds 1, so the subject leaves nothing open.
    assert kotlin("show(%s)\nwhen (%s) { 1 -> show() }\nif (last) show()"
                  % (template, subject)) == [expected + 1, 0]


def test_when_in_a_loop_nests_the_conditional_in_its_subject():
    # Loop 1, `when` 2, `if` 2, `else` 1, the `if` in the body 3.
    assert kotlin("for (page in pages) when (if (dual) first else second) { 1 -> if (ready) show() }") == [9, 0]


@pytest.mark.parametrize("operand", [
    "when (mode) { 1 -> first\n else -> second }",
    "run { do show() while (ready); first }",
    "pages.map { if (ready) return\n it.first }",
    "try { first } catch (error: Error) { second } finally { show() }",
    "pages as List<Page>? to first",
    '"page ${if (ready) first else second}"',
])
@pytest.mark.parametrize("subject", [
    "if (dual) (%s) else third",
    "if (dual) { %s } else { third }",
    "if (dual) third else (%s)",
    "show(%s, if (dual) first else third)",
])
def test_conditional_changes_no_other_value_in_the_subject(subject, operand):
    [alone, _] = kotlin("when (%s) { 1 -> show() }" % operand)
    [both, _] = kotlin("when (%s) { 1 -> show() }" % (subject % operand))

    assert both == alone + 2


@pytest.mark.parametrize("header", ["if", "while"])
def test_do_while_in_another_header_does_not_change_the_next_statement(header):
    assert kotlin(header + " (run { do show() while (ready); dual }) show()\nif (last) show()") == [2, 0]


def kotlin(body):
    return cogc("Viewer.kt", "fun render() {\n%s\n}\nfun close() { show() }\n" % body)

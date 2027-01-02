import pytest

from lizard import FileAnalyzer, get_extensions
from lizard_languages.scala import ScalaReader


@pytest.mark.parametrize("operator", [
    "|||", "&&&", "||||", "<||>", "|&&|", "||>", "||:", ":||", "=||", "==||", "+:||", "|||=", "||||>"])
def test_operator_that_contains_a_logical_operator_is_no_decision(operator):
    source = ("def join(a: Codec, b: Codec) = a " + operator + " b\n"
              "def ready(a: Boolean, b: Boolean) = a || b")

    functions = analyze(source)

    assert [(f.name, f.cyclomatic_complexity, f.cognitive_complexity, f.token_count)
            for f in functions] == [("join", 1, 0, 15), ("ready", 2, 1, 15)]


@pytest.mark.parametrize("expression", [
    "a||b", "(a)||(b)", "a||{b}", 'a||"x".isEmpty', "a/* left */||/* right */b", "a||// right\nb",
    "_||_", "a.||(b)", "a || !b", "a ||= b", "a &&= b", "a&&b",
    "a == <b/>||b", "a == <b>x</b>&&b", "a == <!-- x -->||b",
    "a == <!--x||-->||b", "a == <?p x||?>||b"])
def test_boolean_operator_stays_one_decision(expression):
    function, = analyze("def ready(a: Boolean, b: Boolean) = " + expression)

    assert (function.cyclomatic_complexity, function.cognitive_complexity) == (2, 1)


def test_operator_after_an_xml_literal_is_no_decision():
    function, = analyze("def join(b: Codec) = <b/>||> b")

    assert function.cyclomatic_complexity == 1


def test_operator_inside_an_interpolation_is_no_decision():
    function, = analyze('def show(a: Codec, b: Codec) = s"${a ||| b} ${a.ok || b.ok} a || b"')

    assert function.cyclomatic_complexity == 2


def test_operator_between_boolean_operators_keeps_one_sequence():
    function, = analyze("def check(a: Flags, b: Flags) = a || b &&& a || b")

    assert (function.cyclomatic_complexity, function.cognitive_complexity) == (3, 1)


def test_declared_operator_is_no_decision():
    function, = analyze("def |||(that: Codec): Codec = new Union(this, that)")

    assert (function.name, function.cyclomatic_complexity, function.cognitive_complexity) == ("|||", 1, 0)


def test_operator_in_an_assertion_removes_no_decision():
    function, = analyze("def check(a: Codec, b: Codec) = { assert(a ||| b); if (a.ok) 1 else 2 }",
                        ['ignoreassert'])

    assert function.cyclomatic_complexity == 2


@pytest.mark.parametrize("operator", ["|||", "&&&", "||:", ":||", "||+", "&&->", "||=>", "||>>", "||=",
                                      "||#", "||#>", "&&\\", "||--->", "||<?>>=", "||<:<?>>"])
def test_operator_at_a_line_end_continues_the_body(operator):
    source = ("def join(a: Codec, b: Codec) = a " + operator + "\n"
              "  b\n"
              "def next(size: Int) = size")

    functions = analyze(source)

    assert [(f.name, f.start_line, f.end_line) for f in functions] == [("join", 1, 2), ("next", 3, 3)]


@pytest.mark.parametrize("value", [
    '"a |||"', "`a |||`", "'|'", "a_||", "e\u0301_||", "||--", "|||=", "a.||<?>>", "<!-- a ||-->"])
def test_value_that_ends_like_an_operator_ends_the_body(value):
    source = ("def first() = " + value + "\n"
              "val limit = if (ok) 1 else 2\n"
              "def next(size: Int) = size")

    functions = analyze(source)

    assert [(f.name, f.start_line, f.end_line) for f in functions] == [("first", 1, 1), ("next", 3, 3)]


@pytest.mark.parametrize("operator", ["|||", "&&&", "||+", "||->", "||--->", "||<?>>="])
def test_operator_at_a_line_end_continues_the_branch(operator):
    source = ("def pick(c: Boolean, d: Boolean, e: Boolean, a: Codec, b: Codec) = {\n"
              "  if (c) { a }\n"
              "  else if (d) a " + operator + "\n"
              "    (if (e) b else a)\n"
              "  else b\n"
              "}")

    function, = analyze(source, ['nd'])

    assert function.max_nesting_depth == 2


@pytest.mark.parametrize("member", ["||>>", "||#", "||--", "|||=", "||#\\", "+#||\\", "e\u0301_||"])
def test_member_named_like_an_operator_ends_the_branch(member):
    source = ("def pick(c: Boolean, d: Boolean, e: Boolean, a: Codec) = {\n"
              "  if (c) { a }\n"
              "  else if (d) a." + member + "\n"
              "  if (e) { xs.map(x => if (x) 1 else 2) }\n"
              "}")

    function, = analyze(source, ['cognitive', 'nd'])

    assert (function.cognitive_complexity, function.max_nesting_depth) == (6, 2)


@pytest.mark.parametrize("operator, parts", [("|||", ["|", "|", "|"]), ("<||>", ["<", "|", "|", ">"])])
def test_custom_separator_splits_an_operator(operator, parts):
    tokens = ScalaReader.generate_tokens("a " + operator + " b", addition=r"|\|")

    assert list(tokens) == ["a", " "] + parts + [" ", "b"]


def analyze(source, extensions=('cognitive',)):
    analyzer = FileAnalyzer(get_extensions(list(extensions)))
    return analyzer.analyze_source_code("Codec.scala", source).function_list

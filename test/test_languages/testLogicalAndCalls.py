import pytest

from lizard import analyze_file


def function_ccns(filename, function):
    source = function + "\nvoid after(){}"
    result = analyze_file.analyze_source_code(filename, source)
    return [(f.name, f.cyclomatic_complexity) for f in result.function_list]


@pytest.mark.parametrize("filename", ["sample.c", "sample.cpp"])
@pytest.mark.parametrize("body, ccn", [
    ("return ok && test(y = 1);", 2),
    ("bool x = a && f(y = 1);", 2),
    ("if (ok && test(y = 1)) {}", 3),
    ("for (; height > 0 && ranked(key, lower = node->lower); --height) { node = lower; }", 3),
    ("return ok && test(y == 1);", 2),
    ("return test(y = 1);", 1),
])
def test_only_the_logical_and_adds_a_decision_to_the_call(filename, body, ccn):
    assert function_ccns(filename, f"int check(){{ {body} }}") == [("check", ccn), ("after", 1)]


@pytest.mark.parametrize("function", [
    "void take(Value&& v = fallback()){}",
    "void take(){ Value&& read(Value = fallback()); }",
    "void take(){ Value&& v = fallback(); }",
])
def test_rvalue_reference_declarations_add_no_decision(function):
    assert function_ccns("sample.cpp", function) == [("take", 1), ("after", 1)]

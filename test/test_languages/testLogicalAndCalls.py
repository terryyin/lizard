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


@pytest.mark.parametrize("filename", ["sample.c", "sample.cpp", "sample.h"])
@pytest.mark.parametrize("operand", [
    "!(value = input)",
    "(slots[index]->value = input)",
    "(ranked(1, value = input))",
])
def test_logical_and_before_nested_assignment(filename, operand):
    source = f"""struct Slot {{ int value; }};
int ranked(int key, int value);
int check(int ready, struct Slot **slots, int index, int input) {{
    int value;
    return ready && {operand};
}}"""

    assert function_ccns(filename, source) == [("check", 2), ("after", 1)]


@pytest.mark.parametrize("function", [
    "void take(Value&& v = fallback()){}",
    "void take(){ Value&& read(Value = fallback()); }",
    "void take(){ Value&& v = fallback(); }",
])
def test_rvalue_reference_declarations_add_no_decision(function):
    assert function_ccns("sample.cpp", function) == [("take", 1), ("after", 1)]

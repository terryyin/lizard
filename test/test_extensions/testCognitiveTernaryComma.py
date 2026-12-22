"""A comma inside a C-family ternary true arm keeps that arm open, so a
conditional after the comma nests inside it."""
import pytest

from lizard import analyze_file
from .testCognitiveComplexity import cogc

C_FAMILY = ("cache.c", "cache.cpp")
SELECT_VALUE = """void record_access(void);
int select_value(int allowed, int cached, int saved, int fresh) {
    return allowed ? record_access(), cached ? saved : fresh : 0;
}
int next(void) { return 7; }
"""


def body(expression):
    return f"int select_value(int a, int b, int c) {{ return {expression}; }}"


@pytest.mark.parametrize("filename", C_FAMILY)
@pytest.mark.parametrize("source, score", [
    (SELECT_VALUE, [3, 0]),
    (body("a ? b ? 1 : 2, c ? 3 : 4 : 5"), [5]),
    (body("go(a ? 1 : 2, b ? 3 : 4)"), [2]),
    (body("a ? b ? 1 : 2 : c ? 3 : 4"), [5]),
    (body("a ? b ?: 1 : c ? 2 : 3"), [3]),
])
def test_comma_keeps_the_enclosing_true_arm_open(filename, source, score):
    assert cogc(filename, source) == score


@pytest.mark.parametrize("filename", C_FAMILY)
def test_function_after_the_comma_arm_starts_at_its_own_depth(filename):
    functions = analyze_file.analyze_source_code(
        filename, SELECT_VALUE).function_list

    assert [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity)
            for f in functions] == [("select_value", 2, 4, 3), ("next", 5, 5, 1)]


@pytest.mark.parametrize("filename, signature, initializer", [
    ("record.c", "int choose(int ready, int cached)", "(void)(struct Record){0}"),
    ("record.cpp", "int choose(bool ready, bool cached, Record &record)",
     "record = {0}"),
])
def test_initializer_braces_keep_the_true_arm_open(
        filename, signature, initializer):
    source = f"""struct Record {{ int value; }};
{signature} {{
    return ready ? {initializer}, cached ? 1 : 2 : 3;
}}
"""
    assert cogc(filename, source) == [3]


def test_comma_in_a_braced_initializer_keeps_the_false_arm_open():
    assert cogc("cache.cpp", """struct Pair { int first, second; };
    Pair choose(bool low, bool high) {
        return low ? Pair{0, 0} : Pair{1, high ? 2 : 3};
    }""") == [3]


@pytest.mark.parametrize("filename", ("cache.c", "cache.m"))
def test_statement_inside_a_statement_expression_keeps_the_true_arm_open(filename):
    assert cogc(filename, """void go(void);
    int choose(int low, int high) {
        return low ? ({ go(); high ? 1 : 2; }) : 3;
    }""") == [3]


def test_control_header_keeps_the_true_arm_open_at_a_comma():
    assert cogc("cache.c", """void record_access(void);
int select_value(int allowed, int cached) {
    if (allowed ? record_access(), cached ? 1 : 2 : 0)
        return 1;
    return 0;
}
""") == [4]


def test_case_label_ternaries_do_not_nest_the_case_body():
    assert cogc("cache.cpp", """int select_value(int value, bool ready) {
    switch (value) {
        case true ? (void)0, true ? 1 : 2 : 3:
            return ready ? 4 : 5;
        default:
            return 0;
    }
}
""") == [8]


def test_objective_c_message_arguments_are_siblings():
    assert cogc("cache.m", """void record_access(void);
@interface Cache
- (int)choose:(int)value fallback:(int)fallback;
@end
int select_value(Cache *cache, int allowed, int cached, int fallback) {
    return [cache choose:allowed ? record_access(), cached ? 1 : 2 : 0
                 fallback:fallback ? 3 : 4];
}
""") == [4]


@pytest.mark.parametrize("filename", ("dispatch.c", "dispatch.cpp"))
def test_label_address_starts_a_ternary_arm(filename):
    assert cogc(filename, """int dispatch(int fast, int cached, int online) {
    void *slow_path = &&slow;
    void *remote_path = &&remote;
    void *target = fast ? cached ? &&hit : slow_path
                        : online ? remote_path : slow_path;
    goto *target;
hit:
    return 1;
remote:
    return 2;
slow:
    return 3;
}
""") == [6]

"""A comma that names a C++ operator neither ends a ternary arm nor
dismisses the following conditional; in C it remains a separator."""
import pytest

from lizard import analyze_file
from .testCognitiveComplexity import cogc

CHOOSE = """struct Cache {{}};
bool operator,(Cache, Cache);
using Compare = bool (*)(Cache, Cache);
int choose(bool ready, Compare compare) {{
    return ready ? 1 : {comparison} ? 2 : 3;
}}
int next(void) {{ return 7; }}
"""

CPP_OPERATOR_FILENAMES = pytest.mark.parametrize(
    "filename", ("cache.h", "cache.cpp", "cache.C"))
UNQUALIFIED_COMPARISONS = pytest.mark.parametrize("comparison", (
    "compare == &operator,", "&operator, == compare"))


@CPP_OPERATOR_FILENAMES
@UNQUALIFIED_COMPARISONS
def test_unqualified_operator_comma_keeps_the_nested_false_arm(
        filename, comparison):
    assert cogc(filename, CHOOSE.format(comparison=comparison)) == [3, 0]


@CPP_OPERATOR_FILENAMES
@UNQUALIFIED_COMPARISONS
def test_function_after_an_operator_comma_starts_at_its_own_line(
        filename, comparison):
    functions = analyze_file.analyze_source_code(
        filename, CHOOSE.format(comparison=comparison)).function_list

    assert [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity)
            for f in functions] == [("choose", 4, 6, 3), ("next", 7, 7, 1)]


def test_qualified_operator_comma_keeps_the_nested_false_arm():
    assert cogc("cache.cpp", """
        struct Cache { bool operator,(int) const; };
        using Compare = bool (Cache::*)(int) const;
        int select_value(bool ready, Compare compare) {
            return ready ? 1 : compare == &Cache::operator, ? 2 : 3;
        }
    """) == [3]


@pytest.mark.parametrize("filename", ("cache.c", "cache.h"))
@pytest.mark.parametrize("expression", (
    "ready ? 1 : operator", "ready ? (void)0 : (void)&operator"))
def test_c_identifier_named_operator_keeps_its_comma_separator(
        filename, expression):
    code = f"""
        int select_value(int ready, int operator, int cached) {{
            return ({expression}, cached ? 2 : 3);
        }}
    """
    assert cogc(filename, code) == [2]

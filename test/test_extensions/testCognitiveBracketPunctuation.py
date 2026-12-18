"""Bracket digraphs and scope punctuation are not ternary delimiters, and a
block inside a subscript finishes at its own depth."""
import pytest

from lizard import analyze_file
from .testCognitiveComplexity import analyze, cogc

SPLICES = ("", "\\\n", "\\\r\n", "\\ \n", "??/\n")
DIGRAPH = """
    int select_value(int allowed, int online, const int *cached) {
        return allowed ? cached<:0:> : online ? 2 : 3;
    }
"""
QUALIFIED = """
    struct Policy {};
    template<class T> int read();
    int choose(int, int);

    int select_value(bool allowed, bool online, bool cached) {
        return choose(allowed ? read<::Policy>() : online ? 1 : 2,
                      cached ? 3 : 4);
    }
"""
SUBSCRIPT_PREFIXES = ("[[likely]]", "selected:", "selected: [[likely]]",
                      "<:<:likely:>]", "<:<:likely:>:>")


def summary(filename, source):
    return [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity,
             f.cognitive_complexity)
            for f in analyze(filename, source).function_list]


@pytest.mark.parametrize('filename', ("cache.c", "cache.cpp", "cache.m", "cache.mm"))
@pytest.mark.parametrize('splice', SPLICES)
def test_bracket_digraphs_preserve_the_outer_ternary(filename, splice):
    spelling = DIGRAPH.replace("<:", "<" + splice + ":").replace(
        ":>", ":" + splice + ">")
    assert cogc(filename, spelling) == [3]


def test_comma_in_a_digraph_subscript_keeps_the_false_arm_open():
    assert cogc("cache.c", """int choose(int low, int high, const int *cached) {
        return low ? 1 : cached<:0, high ? 1 : 2:>;
    }""") == [3]


@pytest.mark.parametrize('splice', ("", "\\\n"))
def test_qualified_template_argument_is_not_a_bracket_digraph(splice):
    spelling = QUALIFIED.replace("read<::Policy>", "read<:" + splice + ":Policy>")
    assert cogc("cache.cpp", spelling) == [4]


@pytest.mark.parametrize('prefix', SUBSCRIPT_PREFIXES)
def test_subscript_lambda_if_block_after_an_attribute_or_label(prefix):
    source = f"""int choose(const int *slots, bool enabled, bool cached) {{
        return slots<:1 + [=] {{
            int index = 0;
            if (enabled) {prefix} {{ ++index; }}
            if (cached) ++index;
            return index;
        }}():>;
    }}
    int next() {{ return 7; }}
    """
    assert summary("slots.cpp", source) == [
        ("choose", 1, 8, 3, 4), ("next", 9, 9, 1, 0)]


@pytest.mark.parametrize('prefix', ("", "[[unlikely]]", "retry:"))
def test_else_if_keeps_its_depth_after_an_attribute_or_label(prefix):
    source = f"""void update(bool a, bool b, bool c, int &x) {{
        if (a) ++x;
        else {prefix} if (b) {{ if (c) --x; }}
    }}"""
    assert cogc("a.cpp", source) == [4]


def test_statement_expression_ends_an_attributed_if_before_its_sibling():
    source = """int count(bool a, bool b) {
        return ({ int x = 0; if (a) [[likely]] { ++x; } if (b) ++x; x; });
    }"""
    assert cogc("a.cpp", source) == [2]


@pytest.mark.parametrize('opening, closing', (
    ("<:", ":>"), ("[", ":>"), ("<\\\n:", ":\\\n>")))
def test_digraph_array_initializer_does_not_open_a_lambda(opening, closing):
    source = f"""int* make_values(bool use_default) {{
        return new int{opening}1{closing}{{use_default ? 1 : 0}};
    }}
    int next() {{ return 7; }}
    """
    assert [(f.name, f.cyclomatic_complexity, f.cognitive_complexity)
            for f in analyze("values.cpp", source).function_list] == [
        ("make_values", 2, 1), ("next", 1, 0)]


@pytest.mark.parametrize('opening, closing', (("<:", ":>"), ("[", "]")))
@pytest.mark.parametrize('body', (
    "if (low) return 1; if (high) return 2; return 0;",
    "int index = low ? 1 : 2; return high ? index + 1 : index;"))
def test_subscript_lambda_statements_finish_at_their_bracket_depth(
        opening, closing, body):
    source = f"""int choose(const int *slots, bool low, bool high) {{
        return slots{opening}1 + [=] {{ {body} }}(){closing};
    }}
    int next() {{ return 7; }}
    """
    assert summary("slots.cpp", source) == [
        ("choose", 1, 3, 3, 4), ("next", 4, 4, 1, 0)]


@pytest.mark.parametrize('opening, closing', (("<:", ":>"), ("[", "]")))
def test_subscript_lambda_block_finishes_the_enclosing_braceless_if(
        opening, closing):
    source = f"""int choose(const int *slots, bool first, bool second, bool fallback) {{
        return slots{opening}1 + [=] {{
            if (first)
                if (second) {{ return 1; }}
            if (fallback) return 2;
            return 0;
        }}(){closing};
    }}
    int next() {{ return 7; }}
    """
    assert cogc("slots.cpp", source) == [7, 0]


@pytest.mark.parametrize('filename', ("chooser.c", "chooser.h", "chooser.cpp"))
def test_array_digraph_keeps_the_parameter_names_and_metrics(filename):
    code = ("int choose(int array<:2:>, int count) "
            "{ return count > 0 && array<:0:>; }")
    function, = analyze_file.analyze_source_code(filename, code).function_list
    ordinary, = analyze_file.analyze_source_code(
        filename, code.replace("<:", "[").replace(":>", "]")).function_list

    assert function.parameters == ["array", "count"]
    assert function.parameter_count == 2
    assert (function.start_line, function.end_line, function.nloc,
            function.cyclomatic_complexity, function.token_count) == (1, 1, 1, 2, 23)
    assert ordinary.token_count == function.token_count

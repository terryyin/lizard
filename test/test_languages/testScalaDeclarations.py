import pytest

from lizard import analyze_file


@pytest.mark.parametrize("code", [
    pytest.param("trait A {\ndef size\ndef f(): Int = { if (a) 1 else 2 }\n}",
                 id="next-def-in-trait"),
    pytest.param("trait A { def size }\ndef f(): Int = { if (a) 1 else 2 }",
                 id="next-def-after-trait"),
])
def test_typeless_abstract_def_reports_the_next_function(code):
    functions = analyze_file.analyze_source_code("a.scala", code).function_list
    assert [function.name for function in functions] == ["f"]


@pytest.mark.parametrize("name", [
    "/%", "<<", ">>>=", "%%%", "-%", "~>", "|@|", "++:", "??", "\\\\", "&&&", "|||", "::", "||", "⊕⊕"])
def test_operator_method_keeps_its_whole_name(name):
    code = """trait Division {
      def %s(divisor: Int): (Int, Int)
      def %s[B](pair: (Int, B))(limit: Int = 0): Int =
        if (pair._1 > limit) pair._1 else limit
      def value(): Int = 1
    }""" % (name, name)
    functions = analyze_file.analyze_source_code("Division.scala", code).function_list
    assert [(f.name, f.start_line, f.end_line, f.parameters, f.cyclomatic_complexity)
            for f in functions] == [(name, 3, 4, ["pair", "limit"], 2), ("value", 5, 5, [], 1)]


def test_operator_method_name_ends_at_a_comment():
    code = "def +/* sum */(other: Int): Int = other\ndef %%// rest\n(other: Int): Int = other"
    functions = analyze_file.analyze_source_code("a.scala", code).function_list
    assert [f.name for f in functions] == ["+", "%%"]


@pytest.mark.parametrize("text", ['"""def /%(n: Int): Int = n"""', "`sample def /%(n: Int): Int = n`"])
def test_operator_method_in_quoted_text_is_no_function(text):
    code = "object Examples {\n  val sample = " + text + "\n  def after(): Int = 42\n}"
    functions = analyze_file.analyze_source_code("a.scala", code).function_list
    assert [(f.name, f.start_line) for f in functions] == [("after", 3)]

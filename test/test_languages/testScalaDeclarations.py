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

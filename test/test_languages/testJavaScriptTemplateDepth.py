import pytest

from lizard import FileAnalyzer, get_extensions


@pytest.mark.parametrize("suffix", ["js", "jsx", "ts", "tsx"])
def test_interpolation_in_a_call_keeps_the_case_open(suffix):
    analyzer = FileAnalyzer(get_extensions(["nd"]))
    result = analyzer.analyze_source_code("load." + suffix, """function load(kind, ready) {
  switch (kind) {
    case 1: {
      log(`loading ${kind}`);
      if (ready) {
        if (kind) return ready;
      }
    }
  }
}""")
    load = next(f for f in result.function_list if f.name == 'load')
    assert load.max_nesting_depth == 3

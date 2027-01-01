import pytest

from .java_helpers import get_java_function_list


@pytest.mark.parametrize("earlier", ["", "boolean small = x < 1;"])
@pytest.mark.parametrize("call", ["Math.min(p >> 8, 1)", "Math.min(p >>> 8, 1)", "check(p > 8)"])
def test_shift_or_comparison_inside_a_call_keeps_the_next_method(earlier, call):
    methods = get_java_function_list(
        f"class C {{ {earlier} int limit = {call}; void after() {{}} }}")
    assert [method.name for method in methods] == ["C::after"]

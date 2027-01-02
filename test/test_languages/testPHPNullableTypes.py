import pytest

from .php_helpers import php_metrics


@pytest.mark.parametrize("condition", ["$ok", "$items[0]", "$obj->readonly"])
@pytest.mark.parametrize("value", ["clone $obj", "new $className", "throw $error"])
def test_ternary_whose_middle_expression_starts_with_a_keyword(condition, value):
    source = f"<?php function f() {{ return {condition} ? {value} : null; }}"
    assert php_metrics(source)[0][1:4] == (2, 1, 1)


def test_attribute_before_nullable_reference_parameter():
    source = "<?php function f(#[Id([1])] ?int &$id): ?int { return $id; }"
    assert php_metrics(source)[0][1:4] == (1, 0, 0)


def test_namespaced_constant_before_a_ternary():
    source = r"<?php function f($x) { return Foo\readonly ? $x : 42; }"
    assert php_metrics(source)[0][1:4] == (2, 1, 1)


def test_promoted_property_with_asymmetric_visibility():
    source = "<?php class User { function __construct(public private(set) ?string $name) {} }"
    assert php_metrics(source)[0][1:4] == (1, 0, 0)

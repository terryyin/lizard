"""A conditional colon ends the completed ternaries of its true arm, so a
ternary in each arm nests one level under the outer ternary."""
import pytest

from .testCognitiveComplexity import analyze

DUAL_ARMS = 'a ? b ? 1 : 2 : c ? 3 : 4'


@pytest.mark.parametrize('filename, source, expected', [
    ('a.c', 'int f() { return %s; }' % DUAL_ARMS, 5),
    ('a.cpp', 'int f() { return %s; }' % DUAL_ARMS, 5),
    ('a.java', 'class A { int f() { return %s; } }' % DUAL_ARMS, 5),
    ('a.cs', 'class A { int f() { return %s; } }' % DUAL_ARMS, 5),
    ('a.swift', 'func f() -> Int {\n  return %s\n}\n' % DUAL_ARMS, 5),
    ('a.js', 'function f() { return %s; }' % DUAL_ARMS, 5),
    ('a.ts', 'function f(): number { return %s; }' % DUAL_ARMS, 5),
    ('a.php', '<?php function f() { return $a ? $b ? 1 : 2 : '
              '($c ? 3 : 4); }', 5),
    ('a.c', 'int f() { return a ? 1 : b ? 2 : c ? 3 : 4; }', 6),
    ('a.c', 'void f() { if (a ? b ? 1 : 0 : c ? 0 : 1) {} }', 6),
    ('a.c', 'int f() { return a ? b ?: c ? 1 : 2 : d ? 3 : 4; }', 5),
    ('a.cs', 'class A { int f() { return a ? g(value: b ? 1 : 2) : '
             'c ? 3 : 4; } }', 5),
])
def test_ternary_arms_cognitive_complexity(filename, source, expected):
    function, = analyze(filename, source).function_list
    assert function.name.split('::')[-1] == 'f'
    assert function.cognitive_complexity == expected

"""A statement ends at its own bracket depth, even inside a call."""
import pytest

from .testCognitiveBracketPunctuation import summary
from .testCognitiveComplexity import cogc


@pytest.mark.parametrize('filename, arrow, first_body, ccn, score', [
    ('a.java', '->', 'return 1;', 3, 4),
    ('a.cs', '=>', 'return 1;', 3, 4),
    ('a.java', '->', 'for (int x : xs) { go(x); }', 4, 7),
    ('a.cs', '=>', 'foreach (int x in xs) { go(x); }', 3, 7),
])
def test_sibling_ifs_in_lambda_argument(filename, arrow, first_body, ccn, score):
    source = """
    int f() {
        return pick(() %s { if (low) %s if (high) return 2; return 0; });
    }
    int next() { return 0; }
    """ % (arrow, first_body)
    assert summary(filename, source) == [
        ('f', 2, 4, ccn, score), ('next', 5, 5, 1, 0)]


def test_braceless_if_around_call_ends_after_lambda_argument():
    assert cogc('a.java', """class A {
        int f() {
            if (x) pick(() -> { if (low) return 1; if (high) return 2; return 0; });
            if (y) return 3;
            return 0;
        }
    }""") == [8]


def test_nested_ifs_in_lambda_argument_still_nest():
    assert cogc('a.java', """class A {
        int f() {
            return pick(() -> { if (low) if (high) return 2; return 0; });
        }
    }""") == [5]


def test_delegate_statements_do_not_end_the_enclosing_ternary():
    assert cogc('a.cs', """class A {
        int f() {
            return a ? Pick(delegate { Go(); return 0; }) : b ? 1 : 2;
        }
    }""") == [3]


@pytest.mark.parametrize('jsx, score', [
    ('<g a={x ? 1 : 2}><h b={y ? 1 : 2} /></g>', 2),
    ('<g>{x ? (<b a={y ? 1 : 2}>{y ? 1 : 2}</b>) : null}</g>', 5),
])
def test_ternaries_in_parenthesized_jsx_end_with_their_expression(jsx, score):
    assert cogc('a.tsx', 'function f() { return (%s); }' % jsx) == [score]


@pytest.mark.parametrize('filename, source', [
    ('a.js', 'function f() { return x ? 1 : y ? { a: 1 } : z ? 2 : 3; }'),
    ('a.ts', 'function f() { return x ? 1 : y ? { a: 1 } : z ? 2 : 3; }'),
    ('a.cs', 'object f() { return x ? 1 : y ? new B { P = 1 } : z ? 2 : 3; }'),
])
def test_object_braces_keep_the_following_ternary_nested(filename, source):
    assert cogc(filename, source) == [6]

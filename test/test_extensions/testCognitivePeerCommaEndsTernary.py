"""Peer ``,`` ends an open ternary so following ternaries stay siblings.

Brace languages share one counter: a comma at the ternary's bracket depth
pops that frame. Nested ternaries (deeper brackets) still nest.
"""
import unittest

import pytest

from lizard import analyze_file

from .testCognitiveComplexity import cogc, cpp


class TestPeerCommaEndsTernary(unittest.TestCase):
    """A peer ``,`` at a ternary's bracket depth ends that ternary so the
    next one in the call, list, or equivalent is a sibling (not nested)."""

    def test_javascript_peer_argument_ternaries(self):
        self.assertEqual([2], cogc("a.js",
            "function f(a, b) { go(a ? x : b, b ? 1 : 2) }"))

    def test_javascript_template_form_peer_arguments(self):
        self.assertEqual([2], cogc("a.js",
            "function f(a, b) { go(a ? `${a}` : b, b ? 1 : 2) }"))

    def test_javascript_peer_array_element_ternaries(self):
        self.assertEqual([2], cogc("a.js",
            "function f(a, b) { const xs = [a ? 1 : 2, b ? 3 : 4]; }"))

    def test_javascript_nested_ternary_still_nests(self):
        self.assertEqual([3], cogc("a.js",
            "function f(a, b) { x = a ? (b ? 1 : 2) : 3 }"))

    def test_cpp_peer_argument_ternaries_are_siblings(self):
        self.assertEqual([2], cpp(
            "void f(int a, int b) { go(a ? 1 : 2, b ? 3 : 4); }"))


@pytest.mark.parametrize("extension", ["ts", "tsx"])
@pytest.mark.parametrize("result_type", ["number", "ReadonlyArray<number>"])
def test_call_type_arguments_keep_the_conditional_open(extension, result_type):
    source = f"""
        declare function make<Key, Value>(key: Key): Value;

        function select(primary: boolean, fallback: boolean) {{
            return primary ? make<string, {result_type}>("total") : fallback ? 1 : 2;
        }}
    """
    assert cogc("report." + extension, source) == [3]


def test_comparison_keeps_the_array_separator():
    source = """
        function select(primary: boolean, score: number, low: number, high: number) {
            return [primary ? 1 : score < low + 1, high > (score) ? 2 : 3];
        }
    """
    assert cogc("report.ts", source) == [2]


def test_javascript_angle_comparisons_keep_the_array_separator():
    source = """
        function select(primary, score, low, high) {
            return [primary ? 1 : score < low, high > (score) ? 2 : 3];
        }
    """
    assert cogc("report.js", source) == [2]


@pytest.mark.parametrize("extension", ["ts", "tsx"])
@pytest.mark.parametrize("lower, upper", [
    ("this.min", "this.max"),
    ('"low".length', '"high".length'),
    ("super.min", "super.max"),
    ("import.meta.url.length", "import.meta.url.length"),
    ("typeof import.meta.url", "typeof import.meta.url"),
])
def test_comparison_members_keep_the_array_separator(extension, lower, upper):
    source = f"""
        declare class Bounds {{ get min(): number; get max(): number }}

        class Limits extends Bounds {{
            score: any = 1;

            within(preferDefault: boolean) {{
                return [preferDefault ? false : this.score < {lower},
                    {upper} > (this.score) ? 1 : 0];
            }}
        }}
    """
    assert cogc("limits." + extension, source) == [2]


def test_type_query_can_qualify_this_in_call_arguments():
    source = """
        declare function make<Key, Value>(key: Key): Value;

        class Limits {
            min = 2;

            select(primary: boolean, fallback: boolean) {
                return primary ? make<typeof this.min, number>(this.min) : fallback ? 1 : 2;
            }
        }
    """
    assert cogc("limits.ts", source) == [3]


@pytest.mark.parametrize("extension", ["ts", "tsx"])
def test_property_call_chain_counts_each_argument_condition(extension):
    source = """
        declare function lookup<K, V>(key: K, value: V): V;
        function label(a: string, b: string) {
            return { text: a || lookup<number, string>(0, b || "New")
                             || lookup<number, string>(1, a || "Untitled") };
        }
    """
    assert cogc("report." + extension, source) == [3]


@pytest.mark.parametrize("extension", ["ts", "tsx"])
def test_property_call_keeps_the_outer_conditional_open(extension):
    source = """
        declare function make<K, V>(key: K): V;
        function select(p: boolean, q: boolean) {
            return { value: p ? make<string, number>("t") : q ? 1 : 2 };
        }
    """
    assert cogc("report." + extension, source) == [3]


@pytest.mark.parametrize("extension", ["ts", "tsx"])
def test_generic_async_arrow_keeps_its_parameters(extension):
    source = """function build() {
        return { run: async <T, U>(x: T, y: U) => x || y };
    }"""
    functions = analyze_file.analyze_source_code("report." + extension, source).function_list
    arrow, build = functions
    assert (arrow.parameters, arrow.start_line, arrow.end_line, arrow.token_count) == (
        ["x", "y"], 2, 2, 14)
    assert (build.name, build.start_line, build.end_line, build.token_count) == (
        "build", 1, 3, 16)


# TSX parses async<string, number> as an arrow prefix. A literal type makes the call unambiguous.
@pytest.mark.parametrize("extension, key_type", [("ts", "string"), ("tsx", '"t"')])
def test_call_named_async_keeps_the_outer_conditional_open(extension, key_type):
    source = """
        declare function async<K, V>(key: K): V;
        function select(p: boolean, q: boolean) {
            return p ? async<KEY, number>("t") : q ? 1 : 2;
        }
    """
    assert cogc("report." + extension, source.replace("KEY", key_type)) == [3]


@pytest.mark.parametrize("extension, key_type", [("ts", "string"), ("tsx", '"t"')])
def test_call_named_async_in_parameter_default(extension, key_type):
    source = """
        declare function async<K, V>(key: K): V;
        function select(p: boolean, q: boolean, v = p ? async<KEY, number>("t") : q ? 1 : 2) {
            return v;
        }
    """
    assert cogc("report." + extension, source.replace("KEY", key_type)) == [3]


@pytest.mark.parametrize("extension, key_type", [("ts", "string"), ("tsx", '"t"')])
def test_call_named_async_in_property_value(extension, key_type):
    source = """
        declare function async<K, V>(key: K): V;
        function select(p: boolean, q: boolean) {
            return { value: p ? async<KEY, number>("t") : q ? 1 : 2 };
        }
    """
    assert cogc("report." + extension, source.replace("KEY", key_type)) == [3]


@pytest.mark.parametrize("extension", ["ts", "tsx"])
@pytest.mark.parametrize("access", [".", "?."])
def test_async_member_call_in_parameter_default(extension, access):
    source = """
        declare const client: { async<K, V>(key: K): V };
        function report(p: boolean, q: boolean, v = p ? clientACCESSasync<string, number>("k") : q ? 1 : 2) {
            return v;
        }
    """
    assert cogc("report." + extension, source.replace("ACCESS", access)) == [3]


@pytest.mark.parametrize("extension", ["ts", "tsx"])
def test_async_member_call_in_nested_parameter_default(extension):
    source = """
        declare const client: { async<K, V>(key: K): V };
        function report(p: boolean, q: boolean, v = (w = p ? client.async<string, number>("k") : q ? 1 : 2) => w) {
            return v;
        }
    """
    assert cogc("report." + extension, source) == [3, 0]


def test_call_lookahead_preserves_a_comparison_and_its_conditional():
    source = "function f(x: number, y: number) { return x < y ? 1 : 0; }"
    assert cogc("report.ts", source) == [1]


@pytest.mark.parametrize("extension", ["ts", "tsx"])
def test_returned_generic_arrow_keeps_the_array_separator(extension):
    source = """
        function select(primary: boolean, fallback: boolean) {
            return <Key, Value>() => [primary ? 1 : 2, fallback ? 3 : 4];
        }
    """
    assert cogc("report." + extension, source) == [2, 0]


@pytest.mark.parametrize("extension", ["ts", "tsx"])
def test_generic_call_after_less_than_keeps_the_conditional_open(extension):
    source = """
        function select(primary: boolean, fallback: boolean, low: number) {
            return primary ? low < read<string, number>("key") : fallback ? 1 : 2;
        }
    """
    assert cogc("report." + extension, source) == [3]


@pytest.mark.parametrize("extension", ["ts", "tsx"])
def test_generic_call_after_a_type_alias_without_a_semicolon(extension):
    source = """
        function show(primary: boolean, fallback: boolean) {
            type Score = number
            [primary ? read<string, Score>("score") : fallback ? 1 : 2].forEach(log);
        }
    """
    assert cogc("report." + extension, source) == [3]

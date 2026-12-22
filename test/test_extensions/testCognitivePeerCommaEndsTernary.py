"""Peer ``,`` ends an open ternary so following ternaries stay siblings.

Brace languages share one counter: a comma at the ternary's bracket depth
pops that frame. Nested ternaries (deeper brackets) still nest.
"""
import unittest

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

    def test_typescript_call_type_arguments_match_plain_call(self):
        plain = ("function f(primary, a, fallback) { return primary "
                 "? make(a) : fallback ? 1 : 2 }")
        generic = ("function f(primary, a, fallback) { return primary "
                   "? make<string, number>(a) : fallback ? 1 : 2 }")
        self.assertEqual([3], cogc("a.ts", plain))
        self.assertEqual([3], cogc("a.ts", generic))

    def test_typescript_comparison_conditional_list(self):
        self.assertEqual([2], cogc("a.ts",
            "function f(p, score, low, high) { return [p ? 1 : score < low + 1,"
            " high > (score) ? 2 : 3] }"))

    def test_typescript_comparison_conditional(self):
        self.assertEqual([1], cogc("a.ts",
            "function f(x, y) { return x < y ? 1 : 0 }"))


class TestCallTypeArgumentCommas(unittest.TestCase):
    """Commas inside a TypeScript call's type arguments stay in that call."""

    def test_generic_call_scores_like_the_inferred_call(self):
        inferred = """
            declare function make(key: string): number;
            function select(primary: boolean, fallback: boolean) {
                return primary ? make("total") : fallback ? 1 : 2;
            }
        """
        generic = """
            declare function make<Key, Value>(key: Key): Value;
            function select(primary: boolean, fallback: boolean) {
                return primary ? make<string, number>("total") : fallback ? 1 : 2;
            }
        """
        for filename in ("report.ts", "report.tsx"):
            with self.subTest(filename=filename):
                self.assertEqual([3], cogc(filename, inferred))
                self.assertEqual([3], cogc(filename, generic))

    def test_nested_reference_keeps_the_conditional_open(self):
        source = """
            declare function make<Key, Value>(key: Key): Value;
            function select(primary: boolean, fallback: boolean) {
                return primary ? make<string, ReadonlyArray<number>>("total") : fallback ? 1 : 2;
            }
        """
        for filename in ("report.ts", "report.tsx"):
            with self.subTest(filename=filename):
                self.assertEqual([3], cogc(filename, source))

    def test_type_query_can_qualify_this_in_call_arguments(self):
        source = """
            declare function make<Key, Value>(key: Key): Value;
            class Limits {
                min = 2;
                select(primary: boolean, fallback: boolean) {
                    return primary ? make<typeof this.min, number>(this.min) : fallback ? 1 : 2;
                }
            }
        """
        self.assertEqual([3], cogc("limits.ts", source))

    def test_property_call_keeps_the_outer_conditional_open(self):
        source = """
            declare function make<K, V>(key: K): V;
            function select(p: boolean, q: boolean) {
                return { value: p ? make<string, number>("t") : q ? 1 : 2 };
            }
        """
        for filename in ("report.ts", "report.tsx"):
            with self.subTest(filename=filename):
                self.assertEqual([3], cogc(filename, source))

    def test_property_call_chain_counts_each_argument_condition(self):
        source = """
            declare function lookup<K, V>(key: K, value: V): V;
            function label(a: string, b: string) {
                return { text: a || lookup<number, string>(0, b || "New")
                                 || lookup<number, string>(1, a || "Untitled") };
            }
        """
        for filename in ("report.ts", "report.tsx"):
            with self.subTest(filename=filename):
                self.assertEqual([3], cogc(filename, source))

    def test_comparison_keeps_the_array_separator(self):
        source = """
            function select(primary: boolean, score: number, low: number, high: number) {
                return [primary ? 1 : score < low + 1, high > (score) ? 2 : 3];
            }
        """
        self.assertEqual([2], cogc("report.ts", source))

    def test_javascript_angle_comparisons_keep_the_array_separator(self):
        source = """
            function select(primary, score, low, high) {
                return [primary ? 1 : score < low, high > (score) ? 2 : 3];
            }
        """
        self.assertEqual([2], cogc("report.js", source))

    def test_comparison_with_this_keeps_the_array_separator(self):
        source = """
            class Limits {
                score = 1;
                min = 2;
                max = 3;
                within(preferDefault: boolean) {
                    return [preferDefault ? false : this.score < this.min,
                        this.max > (this.score) ? 1 : 0];
                }
            }
        """
        for filename in ("limits.ts", "limits.tsx"):
            with self.subTest(filename=filename):
                self.assertEqual([2], cogc(filename, source))

    def test_comparison_with_import_meta_keeps_the_array_separator(self):
        source = "function order(preferCurrent: boolean, url: string) { return [preferCurrent ? false : url < import.meta.url, import.meta.url > (url) ? 1 : 0]; }"
        for filename in ("order.ts", "order.tsx"):
            with self.subTest(filename=filename):
                self.assertEqual([2], cogc(filename, source))

    def test_comparison_with_string_member_keeps_the_array_separator(self):
        source = """
            class Limits {
                score = 1;
                within(preferDefault: boolean) {
                    return [preferDefault ? false : this.score < "low".length,
                        "high".length > (this.score) ? 1 : 0];
                }
            }
        """
        for filename in ("limits.ts", "limits.tsx"):
            with self.subTest(filename=filename):
                self.assertEqual([2], cogc(filename, source))

    def test_comparison_keeps_its_conditional(self):
        source = "function f(x: number, y: number) { return x < y ? 1 : 0; }"
        self.assertEqual([1], cogc("report.ts", source))

    def test_call_named_async_keeps_the_outer_conditional_open(self):
        source = """
            declare function async<K, V>(key: K): V;
            function select(p: boolean, q: boolean) {
                return p ? async<KEY, number>("t") : q ? 1 : 2;
            }
        """
        for filename, key_type in (("report.ts", "string"), ("report.tsx", '"t"')):
            with self.subTest(filename=filename):
                self.assertEqual([3], cogc(filename, source.replace("KEY", key_type)))

    def test_call_named_async_in_property_value(self):
        source = """
            declare function async<K, V>(key: K): V;
            function select(p: boolean, q: boolean) {
                return { value: p ? async<KEY, number>("t") : q ? 1 : 2 };
            }
        """
        for filename, key_type in (("report.ts", "string"), ("report.tsx", '"t"')):
            with self.subTest(filename=filename):
                self.assertEqual([3], cogc(filename, source.replace("KEY", key_type)))

    def test_call_named_async_in_parameter_default(self):
        source = """
            declare function async<K, V>(key: K): V;
            function select(p: boolean, q: boolean, v = p ? async<KEY, number>("t") : q ? 1 : 2) {
                return v;
            }
        """
        for filename, key_type in (("report.ts", "string"), ("report.tsx", '"t"')):
            with self.subTest(filename=filename):
                self.assertEqual([3], cogc(filename, source.replace("KEY", key_type)))

    def test_async_member_call_in_parameter_default(self):
        source = """
            declare const client: { async<K, V>(key: K): V };
            function report(p: boolean, q: boolean, v = p ? clientACCESSasync<string, number>("k") : q ? 1 : 2) {
                return v;
            }
        """
        for extension in ("ts", "tsx"):
            for access in (".", "?."):
                with self.subTest(extension=extension, access=access):
                    self.assertEqual(
                        [3], cogc("report." + extension, source.replace("ACCESS", access)))

    def test_async_member_call_in_nested_parameter_default(self):
        source = """
            declare const client: { async<K, V>(key: K): V };
            function report(p: boolean, q: boolean, v = (w = p ? client.async<string, number>("k") : q ? 1 : 2) => w) {
                return v;
            }
        """
        for filename in ("report.ts", "report.tsx"):
            with self.subTest(filename=filename):
                self.assertEqual([3, 0], cogc(filename, source))

    def test_generic_async_arrow_keeps_its_parameters(self):
        source = """function build() {
        return { run: async <T, U>(x: T, y: U) => x || y };
    }"""
        for filename in ("report.ts", "report.tsx"):
            with self.subTest(filename=filename):
                functions = analyze_file.analyze_source_code(filename, source).function_list
                arrow, build = functions
                self.assertEqual(["x", "y"], arrow.parameters)
                self.assertEqual(2, arrow.start_line)
                self.assertEqual(14, arrow.token_count)
                self.assertEqual("build", build.name)
                self.assertEqual(1, build.start_line)
                self.assertEqual(3, build.end_line)
                self.assertEqual(16, build.token_count)

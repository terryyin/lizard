"""Generic calls keep cognitive complexity when comparisons or aliases
leave an earlier angle or type body open, and typeof import.meta stays a
value in a comparison.
"""
import unittest

from .testCognitiveComplexity import cogc


class TestCallTypeArgumentsAfterOpenAngles(unittest.TestCase):
    """A later generic call still matches its inferred form."""

    def test_generic_call_after_less_than_matches_inferred_call(self):
        inferred = """
            function select(primary, low, fallback) {
                return primary ? low < read("key") : fallback ? 1 : 2;
            }
        """
        generic = """
            function select(primary, low, fallback) {
                return primary ? low < read<string, number>("key") : fallback ? 1 : 2;
            }
        """
        for filename in ("report.ts", "report.tsx"):
            with self.subTest(filename=filename):
                self.assertEqual([3], cogc(filename, inferred))
                self.assertEqual([3], cogc(filename, generic))

    def test_generic_call_after_semicolonless_type_alias_matches_inferred_call(self):
        inferred = """
            function select(primary, fallback) {
                type Score = number
                [primary ? read("score") : fallback ? 1 : 2]
            }
        """
        generic = """
            function select(primary, fallback) {
                type Score = number
                [primary ? read<string, Score>("score") : fallback ? 1 : 2]
            }
        """
        for filename in ("report.ts", "report.tsx"):
            with self.subTest(filename=filename):
                self.assertEqual([3], cogc(filename, inferred))
                self.assertEqual([3], cogc(filename, generic))

    def test_returned_generic_arrow_keeps_the_array_separator(self):
        source = """
            function select(primary: boolean, fallback: boolean) {
                return <Key, Value>() => [primary ? 1 : 2, fallback ? 3 : 4];
            }
        """
        for filename in ("report.ts", "report.tsx"):
            with self.subTest(filename=filename):
                self.assertEqual([2, 0], cogc(filename, source))


class TestConstructorAndOptionalCallTypeArguments(unittest.TestCase):
    """`new Map<K, V>(x)` and `read?.<K, V>(x)` match their inferred forms."""

    def test_constructor_keeps_the_outer_conditional_open(self):
        source = """
            function select(primary: boolean, fallback: boolean, entries: any) {
                return primary ? CALL(entries) : fallback ? 1 : 2;
            }
        """
        self._assert_same_score(
            3, source, "new Map", "new Map<string, number>",
            "new Map<string, ReadonlyArray<number>>", "new cache.Map<string, number>")

    def test_optional_call_keeps_the_outer_conditional_open(self):
        source = """
            function select(primary: boolean, fallback: boolean, read: any) {
                return primary ? CALL("total") : fallback ? 1 : 2;
            }
        """
        self._assert_same_score(
            3, source, "read?.", "read?.<string, number>",
            "store.read?.<string, number>")

    def test_property_value_keeps_its_logical_sequences_apart(self):
        source = """
            function build(entries: any, fallback: any, read: any) {
                return { cache: entries || CALL(fallback || []) };
            }
        """
        self._assert_same_score(
            2, source, "new Map", "new Map<string, number>",
            "read?.", "read?.<string, number>")

    def test_constructor_comparison_keeps_the_array_separator(self):
        source = """
            function select(primary: boolean, low: number, high: number) {
                return [primary ? 1 : new Date < low + 1, high > (low) ? 2 : 3];
            }
        """
        for filename in ("report.ts", "report.tsx"):
            with self.subTest(filename=filename):
                self.assertEqual([2], cogc(filename, source))

    def _assert_same_score(self, expected, source, *calls):
        for filename in ("report.ts", "report.tsx"):
            for call in calls:
                with self.subTest(filename=filename, call=call):
                    self.assertEqual([expected], cogc(filename, source.replace("CALL", call)))


class TestTypeofImportInCallsAndComparisons(unittest.TestCase):
    """typeof import.meta is a value; typeof import(\"./m\") is a type query."""

    def test_comparison_with_typeof_import_meta_keeps_the_array_separator(self):
        source = """
            class Limits {
                score = 1;
                within(preferDefault: boolean) {
                    return [preferDefault ? false : this.score < typeof import.meta.url,
                        typeof import.meta.url > (this.score) ? 1 : 0];
                }
            }
        """
        for filename in ("limits.ts", "limits.tsx"):
            with self.subTest(filename=filename):
                self.assertEqual([2], cogc(filename, source))

    def test_comparison_with_super_members_keeps_the_array_separator(self):
        source = """
            declare class Bounds { get min(): number; get max(): number }
            class Limits extends Bounds {
                score: any = 1;
                within(preferDefault: boolean) {
                    return [preferDefault ? false : this.score < super.min,
                        super.max > (this.score) ? 1 : 0];
                }
            }
        """
        for filename in ("limits.ts", "limits.tsx"):
            with self.subTest(filename=filename):
                self.assertEqual([2], cogc(filename, source))

    def test_import_type_query_keeps_the_generic_call_open(self):
        source = """
            declare function make<Key, Value>(key: Key): Value;
            function select(primary: boolean, fallback: boolean, a: string) {
                return primary ? make<typeof import("./m"), number>(a) : fallback ? 1 : 2;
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

    def test_plain_generic_call_keeps_the_outer_conditional_open(self):
        source = """
            declare function make<Key, Value>(key: Key): Value;
            function select(primary: boolean, fallback: boolean) {
                return primary ? make<string, number>("total") : fallback ? 1 : 2;
            }
        """
        for filename in ("report.ts", "report.tsx"):
            with self.subTest(filename=filename):
                self.assertEqual([3], cogc(filename, source))

    def test_comparison_with_import_meta_keeps_the_array_separator(self):
        source = "function order(preferCurrent: boolean, url: string) { return [preferCurrent ? false : url < import.meta.url, import.meta.url > (url) ? 1 : 0]; }"
        for filename in ("order.ts", "order.tsx"):
            with self.subTest(filename=filename):
                self.assertEqual([2], cogc(filename, source))

    def test_type_arguments_after_a_member_named_default_match_inferred_forms(self):
        for call in ('new api.default{}()', 'api.default{}("total")', 'api?.default{}("total")'):
            source = "function select(p, q) { return { text: p ? " + call + " : q ? 1 : 2 }; }"
            for filename in ("report.ts", "report.tsx"):
                with self.subTest(filename=filename, call=call):
                    self.assertEqual([3], cogc(filename, source.replace("{}", "", 1)))
                    self.assertEqual([3], cogc(filename, source.replace("{}", "<string, number>", 1)))

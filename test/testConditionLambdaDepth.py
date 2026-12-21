import unittest
from lizard import FileAnalyzer, get_extensions
from lizard_ext.lizardnd import LizardExtension as NestDepth
from .testNestingDepth import get_cpp_with_nestdepth


class TestCConditionDepth(unittest.TestCase):

    def test_alternative_if_prefixes_share_one_condition(self):
        source = """
        int check(int wrap, int hold) {
        #ifdef GUNZIP
            if (!(wrap & 1) ||
        #else
            if (
        #endif
                (hold >> 8) % 31) { return 1; }
            if (wrap) { ++hold; }
            if (hold) { ++wrap; }
            return 0;
        }
        int next(void) { return 0; }
        """
        for filename in ('check.c', 'check.cpp', 'check.h'):
            with self.subTest(filename=filename):
                functions = createTestContext().analyze_source_code(filename, source).function_list
                self.assertEqual([('check', 1), ('next', 0)],
                                 [(f.name, f.max_nesting_depth) for f in functions])

    def test_else_before_alternative_if_prefixes_matches_each_branch(self):
        source = """
        int retry(int paused, int expired, int failed, int attempts) {
            if (paused) {
                return 0;
            } else
            %s
                failed) {
                if (attempts < 3) { return 1; }
            }
            return 0;
        }
        """
        alternatives = """
        #ifdef TIMEOUT
            if (expired ||
        #else
            if (
        #endif
        """

        def depth(prefix):
            functions = createTestContext().analyze_source_code('retry.c', source % prefix).function_list
            return functions[0].max_nesting_depth

        combined = depth(alternatives)
        for prefix in ('if (expired ||', 'if ('):
            with self.subTest(prefix=prefix):
                self.assertEqual(depth(prefix), combined)

    def test_alternative_if_body_leaves_the_enclosing_loop_open(self):
        source = """
        int scan(const int *values, int count, int limit) {
            while (count > 0) {
                int value = values[--count];
        #ifdef STRICT
                if (value < 0 ||
        #else
                if (
        #endif
                    value > limit) { return -1; }
                if (value) {
                    if (value == limit) { return 1; }
                }
            }
            return 0;
        }
        """
        functions = createTestContext().analyze_source_code('scan.c', source).function_list
        self.assertEqual(3, functions[0].max_nesting_depth)

    def test_nested_alternatives_keep_the_enclosing_if(self):
        source = """
        int check(int ready, int valid) {
            if (ready)
        #ifndef SKIP_CACHE
          #if FAST
                if (ready &&
          #elif STRICT
                if (valid &&
          #else
                if (
          #endif
        #else
                if (
        #endif
                    valid) { return 1; }
            if (valid) { return 2; }
            return 0;
        }
        """
        functions = createTestContext().analyze_source_code('check.c', source).function_list
        self.assertEqual(2, functions[0].max_nesting_depth)

    def test_compound_literal_keeps_the_condition_level(self):
        source = """
        struct Point { int x, y; };
        int visible(const struct Point *point);
        int draw(int x, int y, int enabled) {
            if (visible(&(struct Point){x, y})) {
                if (enabled) return 1;
            }
            return 0;
        }
        """
        for filename in ('draw.c', 'draw.h'):
            with self.subTest(filename=filename):
                functions = createTestContext().analyze_source_code(filename, source).function_list
                self.assertEqual([('draw', 2)], [(f.name, f.max_nesting_depth) for f in functions])


class TestCppNestingDepthCondition(unittest.TestCase):

    def test_condition_expression_lambda_keeps_its_own_logic(self):
        functions = FileAnalyzer(get_extensions([NestDepth()])).analyze_source_code(
            'Permissions.java', """
        import java.util.function.BooleanSupplier;
        class Permissions {
            static boolean verify(BooleanSupplier check) { return check.getAsBoolean(); }
            static <Left, Right> boolean check(boolean value) { return value; }
            static boolean allowed(boolean online, boolean ready, boolean cached) {
                if (online && verify(() -> Permissions.<java.util.List<String>, Boolean>check(ready && cached))) return true;
                return false;
            }
            static boolean allowedLater(boolean online, boolean ready, boolean cached) {
                if (verify(() -> ready && cached) && online) return true;
                return false;
            }
        }
        """).function_list
        self.assertEqual([('Permissions::verify', 0), ('Permissions::check', 0),
                          ('Permissions::allowed', 1),
                          ('Permissions::allowedLater', 1)],
                         [(f.name, f.max_nesting_depth) for f in functions])

    def test_call_continues_the_logical_condition(self):
        functions = get_cpp_with_nestdepth("""
        bool checkConnection();
        bool allowed(bool online, bool cached, bool expired) {
            if (online && checkConnection() || cached && !expired) return true;
            return false;
        }
        """)
        self.assertEqual(1, functions[0].max_nesting_depth)

    def test_lambda_constraint_accepts_alternative_operator_spellings(self):
        for operator in ('and', 'or'):
            with self.subTest(operator=operator):
                source = """
                #include <concepts>
                bool eligible(bool online, bool cached, bool fresh) {
                    if (online && [=]<class T>(T value)
                        requires std::integral<T> OP requires { bool(value); } {
                        const bool available = cached && fresh;
                        if (value > 0) return available;
                        return false;
                    }(1)) return true;
                    return false;
                }
                """.replace('OP', operator)
                functions = get_cpp_with_nestdepth(source)
                self.assertEqual([('eligible', 2)],
                                 [(f.name, f.max_nesting_depth) for f in functions])

    def test_condition_lambda_keeps_its_declarator_until_the_body(self):
        functions = get_cpp_with_nestdepth("""
        #include <concepts>
        #include <type_traits>
        #include <utility>
        bool equalPlan(bool online, bool ready, bool cached, bool fresh) {
            if (online && ready == [=] { return cached && fresh; }()) return true;
            return false;
        }
        bool choosePlan(bool online, bool cached, bool fresh) {
            if (online && [=]() -> std::pair<bool, bool> {
                return {cached && fresh, false};
            }().first) return true;
            return false;
        }
        bool constrainedPlan(bool online, bool cached, bool fresh) {
            if (online && [=]<class T>(T ready) requires requires { bool(ready); } {
                return bool(ready) && cached && fresh;
            }(true)) return true;
            return false;
        }
        bool signedPlan(bool online, bool cached, bool fresh) {
            if (online && [=]<class T> requires std::integral<T>
                (T value) requires std::is_signed_v<T> {
                const bool eligible = cached && fresh;
                if (value > 0) return eligible;
                return false;
            }(1)) return true;
            return false;
        }
        """)
        self.assertEqual([('equalPlan', 1), ('choosePlan', 1), ('constrainedPlan', 1),
                          ('signedPlan', 2)],
                         [(f.name, f.max_nesting_depth) for f in functions])

    def test_lambda_restores_the_condition_before_the_initializer_semicolon(self):
        source = """
        void step();
        void loop(int count, bool ready) {
            for (int i = [&] { return 0; }(); i < count; ++i)
                if (ready) step();
        }
        bool allowed(bool ready, bool cached) {
            if (bool ok = [&] { return ready; }(); ok)
                if (cached) return true;
            return false;
        }
        """
        for filename in ('draw.cpp', 'draw.h'):
            with self.subTest(filename=filename):
                functions = createTestContext().analyze_source_code(filename, source).function_list
                self.assertEqual([('loop', 2), ('allowed', 2)],
                                 [(f.name, f.max_nesting_depth) for f in functions])

    def test_cpp_condition_lambda_starts_a_separate_statement_scope(self):
        functions = get_cpp_with_nestdepth("""
        template<class Check> bool verify(Check check) { return check(); }
        bool allowed(bool ready, bool cached, bool fresh) {
            if (ready && [&] {
                bool valid = cached && fresh;
                return valid;
            }()) return true;
            return false;
        }
        bool allowedLater(bool ready, bool cached, bool fresh) {
            if (verify([&] {
                bool valid = cached && fresh;
                if (valid) return true;
                return false;
            }) && ready) return true;
            return false;
        }
        bool permitted(bool ready, bool warm, bool safe, bool cached) {
            return verify([&] {
                if (ready) {
                    if (warm && safe) { return true; }
                }
                if (cached) {
                    if (safe) { return true; }
                }
                return false;
            });
        }
        """)
        self.assertEqual([('verify', 0), ('allowed', 1), ('allowedLater', 2),
                          ('permitted', 2)],
                         [(f.name, f.max_nesting_depth) for f in functions])

    def test_braceless_if_ends_inside_a_lambda_argument(self):
        functions = get_cpp_with_nestdepth("""
        template<class Action> void run(Action action) { action(); }
        void send();
        void retry();
        void callback(bool ready, bool cached) {
            run([&] {
                if (ready) send();
                else { if (cached) retry(); }
            });
        }
        void plain(bool ready, bool cached) {
            if (ready) send();
            else { if (cached) retry(); }
        }
        """)
        self.assertEqual([('run', 0), ('callback', 1), ('plain', 1)],
                         [(f.name, f.max_nesting_depth) for f in functions])

    def test_initializer_braces_keep_the_logical_condition(self):
        functions = get_cpp_with_nestdepth("""
        struct Toggle { bool active; };
        bool allowed(bool enabled, bool cached, bool verified) {
            if (Toggle{enabled && cached && verified}.active) return true;
            return false;
        }
        bool permit(bool enabled, bool cached, bool verified) {
            if (Toggle toggle{enabled && cached && verified}; toggle.active) return true;
            return false;
        }
        """)
        self.assertEqual([1, 1], [f.max_nesting_depth for f in functions])

    def test_cpp_expression_block_keeps_condition_levels(self):
        functions = get_cpp_with_nestdepth("""
        bool allowed(bool enabled, bool cached, bool verified) {
            if (enabled && [](bool ready) { return ready; }(cached)) {
                if (verified) return true;
            }
            return false;
        }
        """)
        self.assertEqual(2, functions[0].max_nesting_depth)


class TestConditionBlocks(unittest.TestCase):

    def test_objective_c_block_argument_keeps_the_condition_level(self):
        source = """
        int verify(int (^predicate)(int));
        int allowed(int ready) {
            if (verify(^int(int value) { return value > 0; })) {
                if (ready) return 1;
            }
            return 0;
        }
        int next(void) { return 0; }
        """
        for filename in ('check.m', 'check.mm'):
            with self.subTest(filename=filename):
                functions = createTestContext().analyze_source_code(filename, source).function_list
                self.assertEqual([('allowed', 2), ('next', 0)],
                                 [(f.name, f.max_nesting_depth) for f in functions])

    def test_csharp_nullable_type_does_not_add_a_level_in_foreach(self):
        source = """
        class Probe {
            static int Read(int n) {
                foreach (int i in new[] {n}) {
                    int? saved = i;
                    return saved.Value;
                }
                return 0;
            }
        }
        """
        functions = createTestContext().analyze_source_code('Probe.cs', source).function_list
        self.assertEqual(1, functions[0].max_nesting_depth)


class TestJavaNestingDepth(unittest.TestCase):

    def test_java_condition_lambda_starts_a_separate_statement_scope(self):
        functions = createTestContext().analyze_source_code(
            'Permissions.java', """
        import java.util.function.BooleanSupplier;
        class Permissions {
            static boolean verify(BooleanSupplier check) { return check.getAsBoolean(); }
            static void log(boolean value) {}
            static boolean allowed(boolean ready, boolean cached, boolean fresh) {
                if (ready && verify(() -> {
                    log(cached && fresh);
                    return true;
                })) return true;
                return false;
            }
            static boolean allowedLater(boolean ready, boolean cached, boolean fresh) {
                if (verify(() -> {
                    boolean valid = cached && fresh;
                    if (valid) return true;
                    return false;
                }) && ready) return true;
                return false;
            }
            static boolean permitted(boolean ready, boolean warm, boolean safe, boolean cached) {
                return verify(() -> {
                    if (ready) {
                        if (warm && safe) { return true; }
                    }
                    if (cached) {
                        if (safe) { return true; }
                    }
                    return false;
                });
            }
        }
        """).function_list
        self.assertEqual([('Permissions::verify', 0), ('Permissions::log', 0),
                          ('Permissions::allowed', 1), ('Permissions::allowedLater', 2),
                          ('Permissions::permitted', 2)],
                         [(f.name, f.max_nesting_depth) for f in functions])

    def test_array_initializer_braces_keep_the_logical_condition(self):
        functions = createTestContext().analyze_source_code(
            'Permissions.java', """
        class Permissions {
            static boolean allowed(boolean enabled, boolean cached, boolean verified) {
                if (new boolean[]{enabled && cached && verified}[0]) return true;
                return false;
            }
        }
        """).function_list
        self.assertEqual(1, functions[0].max_nesting_depth)

    def test_java_expression_block_keeps_condition_levels(self):
        functions = createTestContext().analyze_source_code(
            'Permissions.java', """
        class Permissions {
            static boolean allowed(boolean enabled, boolean verified,
                                   java.util.function.Predicate<String> check) {
                if (enabled && java.util.stream.Stream.of("admin").anyMatch(role -> {
                    return check.test(role);
                })) {
                    if (verified) return true;
                }
                return false;
            }
        }
        """).function_list
        self.assertEqual(2, functions[0].max_nesting_depth)


def createTestContext():
    return FileAnalyzer(get_extensions([NestDepth()]))

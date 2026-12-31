import unittest
from lizard import analyze_file
from lizard_languages import CLikeReader
from ..testHelpers import get_cpp_fileinfo, get_cpp_function_list, get_cpp_function_list_with_extension

class Test_C_Token_extension(unittest.TestCase):

    def test_custom_directive_prefix(self):
        import re
        reader = CLikeReader(None)
        reader.macro_pattern = re.compile(r"%\s*(\w+)\s*(.*)")

        tokens = list(reader.preprocess(["%include <value>", "x", "#include <other>"]))

        self.assertEqual(["#include", "<value>", "x", "#include <other>"], tokens)

    def test_connecting_macro(self):
        extended = CLikeReader(None).preprocess(("a##b c", ))
        #tbd

class Test_c_cpp_lizard(unittest.TestCase):

    def test_c_template_identifier_at_end_of_initializer(self):
        source = """int pattern_length(int pattern, int template) {
    int lengths[] = {pattern, template};
    return lengths[0] + lengths[1];
}
int header_length(void) { return 2; }
"""

        for filename in ("pattern.c", "pattern.h"):
            with self.subTest(filename=filename):
                result = analyze_file.analyze_source_code(filename, source).function_list

                self.assertEqual(
                    [("pattern_length", 1, 4), ("header_length", 5, 5)],
                    [(fn.name, fn.start_line, fn.end_line) for fn in result])

    def test_cpp_template_in_c_or_objective_c_source(self):
        source = """namespace render {
template<class Value> struct Cache {
    unsigned width() { return sizeof(Value); }
};
}
"""

        for filename in ("cache.c", "cache.m"):
            with self.subTest(filename=filename):
                result = analyze_file.analyze_source_code(filename, source).function_list

                self.assertEqual(
                    [("render::Cache::width", 3, 3)],
                    [(fn.name, fn.start_line, fn.end_line) for fn in result])

    def test_empty(self):
        result = get_cpp_function_list("")
        self.assertEqual(0, len(result))

    def test_no_function(self):
        result = get_cpp_function_list("#include <stdio.h>\n")
        self.assertEqual(0, len(result))

    def test_one_function(self):
        result = get_cpp_function_list("int fun(){}")
        self.assertEqual(1, len(result))
        self.assertEqual("fun", result[0].name)

    def test_two_function(self):
        result = get_cpp_function_list("int fun(){}\nint fun1(){}\n")
        self.assertEqual(2, len(result))
        self.assertEqual("fun", result[0].name)
        self.assertEqual("fun1", result[1].name)
        self.assertEqual(1, result[0].start_line)
        self.assertEqual(1, result[0].end_line)
        self.assertEqual(2, result[1].start_line)
        self.assertEqual(2, result[1].end_line)

    def test_two_simplest_function(self):
        result = get_cpp_function_list("f(){}g(){}")
        self.assertEqual(2, len(result))
        self.assertEqual("f", result[0].name)
        self.assertEqual("g", result[1].name)

    def test_function_with_content(self):
        result = get_cpp_function_list("int fun(xx oo){int a; a= call(p1,p2);}")
        self.assertEqual(1, len(result))
        self.assertEqual("fun", result[0].name)
        self.assertEqual("fun( xx oo)", result[0].long_name)

    def test_old_style_c_function(self):
        result = get_cpp_function_list("""int fun(param) int praram; {}""")
        self.assertEqual(1, len(result))

    def test_not_old_style_c_function(self):
        result = get_cpp_function_list("m()"*1500+ "a(){}")
        self.assertEqual(1, len(result))

    def test_complicated_c_function(self):
        result = get_cpp_function_list("""int f(int(*)()){}""")
        self.assertEqual('f', result[0].name)

    def test_function_dec_with_throw(self):
        result = get_cpp_function_list("""int fun() throw();void foo(){}""")
        self.assertEqual(1, len(result))

    def test_function_dec_with_noexcept(self):
        result = get_cpp_function_list("int fun() noexcept(true);void foo(){}")
        self.assertEqual(1, len(result))

    def test_function_dec_followed_with_one_word_is_ok(self):
        result = get_cpp_function_list("""int fun() no_throw {}""")
        self.assertEqual(1, len(result))

    def test_function_declaration_is_not_counted(self):
        result = get_cpp_function_list("""int fun();class A{};""")
        self.assertEqual(0, len(result))

    def test_old_style_c_function_has_semicolon(self):
        result = get_cpp_function_list("""{(void*)a}{}""")
        self.assertEqual(0, len(result))

    def test_typedef_is_not_old_style_c_function(self):
        result = get_cpp_function_list('''typedef T() nT; foo(){}''')
        self.assertEqual("foo", result[0].name)

    def test_stupid_macro_before_function(self):
        result = get_cpp_function_list('''T() foo(){}''')
        self.assertEqual("foo", result[0].name)

    def test_only_word_can_be_function_name(self):
        result = get_cpp_function_list("""[(){}""")
        self.assertEqual(0, len(result))

    def test_double_slash_within_string(self):
        result = get_cpp_function_list("""int fun(){char *a="\\\\";}""")
        self.assertEqual(1, len(result))

    def test_range_for_rvalue_reference(self):
        result = get_cpp_function_list("""int sum(const int (&items)[4]) {
    int total = 0;
    for (auto&& item : items) total += item;
    return total;
}
""")

        self.assertEqual([("sum", 2)], [(fn.name, fn.cyclomatic_complexity) for fn in result])

    def test_rvalue_references_in_template_arguments(self):
        result = get_cpp_function_list("""#include <type_traits>
#include <utility>

template <class T>
bool same_reference(T& item, bool ready) {
    return std::is_same_v<T&&, T&&> && ready && std::forward<T&&>(item);
}
""")

        self.assertEqual([("same_reference", 3)], [(fn.name, fn.cyclomatic_complexity) for fn in result])

    def test_rvalue_references_and_logical_and_in_lambda_parameters(self):
        result = get_cpp_function_list("""#include <utility>

bool ready();
bool available();

template <class T>
bool scan(T value) {
    auto check = [](int&& number, T&&, bool enabled = ready() && available()) {
        return number != 0 && enabled;
    };
    return check(1, std::move(value));
}
""")

        self.assertEqual([("scan", 3)], [(fn.name, fn.cyclomatic_complexity) for fn in result])

    def test_rvalue_reference_pack_and_logical_fold(self):
        result = get_cpp_function_list("""#include <tuple>

template <class... Flags>
bool all_enabled(Flags... flags) {
    auto check = [](auto&&... values) { return (values && ...); };
    return check(flags...);
}

template <class... Items>
bool has_items() {
    return std::tuple_size_v<std::tuple<Items&&...>> != 0;
}
""")

        self.assertEqual(
            [("all_enabled", 2), ("has_items", 1)],
            [(fn.name, fn.cyclomatic_complexity) for fn in result])

    def test_named_rvalue_reference_in_lambda_parameters(self):
        result = get_cpp_function_list("""struct Widget { int value; };
template <class T> struct Result { T value; };

int read() {
    int factor = 2;
    auto get = [factor](Result<Widget>&& item) { return factor * item.value.value; };
    return get(Result<Widget>{{1}});
}

template <class... Flags>
bool all_enabled(Flags... flags) {
    auto check = []<class... Args>(Args&&... values) { return (values && ...); };
    return check(flags...);
}
""")

        self.assertEqual([("read", 1), ("all_enabled", 2)], [(fn.name, fn.cyclomatic_complexity) for fn in result])

    def test_logical_and_inside_and_after_lambda_parameter_types(self):
        result = get_cpp_function_list("""struct Widget {};
template <bool> struct Policy {};
bool first();
bool second();

bool read() {
    auto check = [](Policy<true && true>, Widget&&, bool enabled = first() && second()) {
        return enabled;
    };
    return check(Policy<true>{}, Widget{}) && second();
}
""")

        self.assertEqual([("read", 4)], [(fn.name, fn.cyclomatic_complexity) for fn in result])

    def test_logical_and_passed_to_a_macro(self):
        result = get_cpp_function_list("""#define APPLY_BINARY(left, op, right) ((left) op (right))
#define APPLY_LAST(left, right, op) ((left) op (right))
#define APPLY_FIRST(op, left, right) ((left) op (right))
#define APPLY_TO_FLAGS(op) (active op ready)

bool ready(bool active, bool ready) {
    return APPLY_BINARY(active, &&, ready) || APPLY_LAST(active, ready, &&) ||
           APPLY_FIRST(&&, active, ready) || APPLY_TO_FLAGS(&&);
}
""")

        self.assertEqual([("ready", 8)], [(fn.name, fn.cyclomatic_complexity) for fn in result])

    def test_logical_prefix_passed_to_a_macro(self):
        source = """#define JOIN_CONDITION(prefix, suffix) (prefix suffix)
struct Job {};
bool accepts(Job&&);
template<class, class> struct Enabled { static constexpr bool value = true; };

bool can_run(bool active, bool ready) {
    return JOIN_CONDITION(active &&, ready);
}

bool can_dispatch(bool active, bool ready) {
    return JOIN_CONDITION((active || ready) &&, ready) && Enabled<Job&&, int>::value;
}

bool can_move(Job& job) {
    return accepts(JOIN_CONDITION(Job&&,) job);
}
"""
        result = get_cpp_function_list(source)

        self.assertEqual(
            [("can_run", 2), ("can_dispatch", 4), ("can_move", 1)],
            [(fn.name, fn.cyclomatic_complexity) for fn in result],
        )

    def test_split_macro_prefix_accepts_line_splices_and_trailing_comments(self):
        for body in ("\\\n    (left right)", "(left right) /* join */"):
            with self.subTest(body=body):
                source = f"""#define JOIN(left, right) {body}
bool allowed(bool ready, bool cached) {{ return JOIN(ready &&, cached); }}
bool after() {{ return true; }}
"""

                functions = get_cpp_function_list(source)

                self.assertEqual([("allowed", 2), ("after", 1)],
                                 [(f.name, f.cyclomatic_complexity) for f in functions])

    def test_conditional_definition_does_not_override_a_possible_header_type(self):
        source = """#include "check.h"
struct Job {};
#ifdef USE_EXPR
#define CHECK(left, right) (left right)
#endif
bool same() { return CHECK(Job&&, Job); }
bool after() { return true; }
"""

        functions = get_cpp_function_list(source)

        self.assertEqual([("same", 1), ("after", 1)],
                         [(f.name, f.cyclomatic_complexity) for f in functions])

    def test_changed_guard_does_not_turn_a_type_macro_into_an_expression(self):
        source = """struct Job {};
#define TYPES
#ifdef TYPES
#define JOIN(left, right) __is_same(left, right)
#else
#define JOIN(left, right) (left right)
#endif
#undef TYPES
#ifndef TYPES
bool same() { return JOIN(Job&&, Job); }
#endif
"""

        functions = get_cpp_function_list(source)

        self.assertEqual([("same", 1)], [(f.name, f.cyclomatic_complexity) for f in functions])

    def test_split_macro_prefix_follows_the_conditional_definition(self):
        source = """template<class Left, class Right>
constexpr bool same_type = false;
template<class Type>
constexpr bool same_type<Type, Type> = true;
struct Job {};
CHECK_GUARD
#define CHECK(left, right) same_type<left, right>
#else
#define CHECK(left, right) (left right)
#endif

USE_GUARD
bool accepts_move() {
    return CHECK(Job&&, Job&&);
}
bool compares_reference() {
    return CHECK(Job&&, Job);
}
#else
bool accepts_work(bool active, bool ready) {
    return CHECK(active &&, ready);
}
#endif
"""
        for declaration, use in (
            ("#if CHECK_TYPES", "#if CHECK_TYPES"),
            ("#if defined(CHECK_TYPES)", "#if defined(CHECK_TYPES)"),
            ("#ifdef CHECK_TYPES", "#if defined ( CHECK_TYPES )"),
        ):
            with self.subTest(declaration=declaration, use=use):
                result = get_cpp_function_list(source.replace("CHECK_GUARD", declaration).replace("USE_GUARD", use))

                self.assertEqual(
                    [("accepts_move", 1), ("compares_reference", 1), ("accepts_work", 2)],
                    [(fn.name, fn.cyclomatic_complexity) for fn in result],
                )

    def test_split_macro_prefix_survives_agreeing_conditional_definitions(self):
        source = """DEFINITIONS

bool accepts_work(bool active, bool ready) {
    return CHECK(active &&, ready);
}
"""
        cases = (
            """#if SELECT_FIRST
#define CHECK(left, right) (left right)
#else
#define CHECK(prefix, suffix) (prefix suffix)
#endif""",
            """#if SELECT_FIRST
#define CHECK(left, right) (left right)
#elif SELECT_SECOND
#define CHECK(prefix, suffix) (prefix suffix)
#else
#if SELECT_THIRD
#define CHECK(prefix, suffix) (prefix suffix)
#else
#define CHECK(left, right) (left right)
#endif
#endif""",
            """#define CHECK(left, right) (left right)
#if SELECT_FIRST
#undef CHECK
#define CHECK(prefix, suffix) (prefix suffix)
#endif""",
        )
        for definitions in cases:
            with self.subTest(definitions=definitions):
                result = get_cpp_function_list(source.replace("DEFINITIONS", definitions))

                self.assertEqual([("accepts_work", 2)], [(fn.name, fn.cyclomatic_complexity) for fn in result])

    def test_unnamed_array_rvalue_reference(self):
        result = get_cpp_function_list("""#include <type_traits>

bool check_arrays() {
    return std::is_rvalue_reference_v<int (&&)[2]> && std::is_rvalue_reference_v<const int (&&)[2]>;
}
""")

        self.assertEqual([("check_arrays", 2)], [(fn.name, fn.cyclomatic_complexity) for fn in result])

    def test_logical_and_with_common_operands(self):
        result = get_cpp_function_list("""struct State { bool enabled; };
bool check(bool value);

bool scan(const State *state, bool active, bool ready) {
    bool simple = active && ready;
    bool grouped = active && (ready);
    bool called = check(active) && ready;
    bool member = state->enabled && ready;
    return simple && grouped && called && member &&
           ready;
}
""")

        self.assertEqual([("scan", 9)], [(fn.name, fn.cyclomatic_complexity) for fn in result])

    def test_rvalue_reference_with_initializer_cancels_once(self):
        result = get_cpp_function_list("""int fetch();

int scan() {
    int&& value = fetch();
    return value;
}
""")

        self.assertEqual([("scan", 1)], [(fn.name, fn.cyclomatic_complexity) for fn in result])

    def test_rvalue_reference_in_ignored_assertion(self):
        result = get_cpp_function_list_with_extension("""int checked() {
    static_assert(sizeof(int&&) == sizeof(int));
    return 0;
}
""", "ignoreassert")

        self.assertEqual([("checked", 1)], [(fn.name, fn.cyclomatic_complexity) for fn in result])

    def test_reference_and_logical_and_in_assertion(self):
        source = """int checked() {
    static_assert(sizeof(int&&) == sizeof(int) && true);
    return 0;
}
"""

        for functions, expected in (
            (get_cpp_function_list(source), 2),
            (get_cpp_function_list_with_extension(source, "ignoreassert"), 1),
        ):
            with self.subTest(expected=expected):
                self.assertEqual([("checked", expected)], [(fn.name, fn.cyclomatic_complexity) for fn in functions])

    def test_nonstrict_does_not_deduct_uncounted_references(self):
        result = get_cpp_function_list_with_extension("""int list_initialized() {
    int&& value{0};
    return value;
}

int copy_initialized() {
    int&& value = 0;
    return value;
}

int alias_size() {
    typedef int&& Ref;
    return sizeof(Ref);
}
""", "nonstrict")

        self.assertEqual(
            [("list_initialized", 1), ("copy_initialized", 1), ("alias_size", 1)],
            [(fn.name, fn.cyclomatic_complexity) for fn in result])

    def test_extension_counts_logical_and_outside_assertion(self):
        source = """bool can_run(bool active, bool ready) {
    static_assert(sizeof(int&&) == sizeof(int));
    return active && ready;
}
"""

        for extension, expected in [("ignoreassert", 2), ("nonstrict", 1)]:
            with self.subTest(extension=extension):
                result = get_cpp_function_list_with_extension(source, extension)
                self.assertEqual([("can_run", expected)], [(fn.name, fn.cyclomatic_complexity) for fn in result])

    def test_logical_and_with_identifier_in_c_header(self):
        result = analyze_file.analyze_source_code("flags.h", """static int scan(int bool, int ready) {
    return bool && ready;
}
""").function_list

        self.assertEqual([("scan", 2)], [(fn.name, fn.cyclomatic_complexity) for fn in result])

    def test_logical_and_after_array_designators_in_gnu_c_header(self):
        result = analyze_file.analyze_source_code("flags.h", """static int scan(int left, int right) {
    enum { first, second };
    int table[2] = { [first] (left && right), [second] (right && left) };
    return table[0] + table[1];
}
""").function_list

        self.assertEqual([("scan", 3)], [(fn.name, fn.cyclomatic_complexity) for fn in result])

    def test_logical_and_inside_block_call_in_objective_c_header(self):
        result = analyze_file.analyze_source_code("validation.h", """typedef int (^Validation)(int);
@protocol Validator
- (Validation)validation;
@end

static inline int check(id<Validator> validator, int active, int ready) {
    return [validator validation](active && ready);
}

typedef struct { int ready; } Result;
typedef Result * (^ResultCallback)(int);
@protocol Provider
- (ResultCallback)result;
@end

static inline int check_result(id<Provider> provider, int active, int ready) {
    return [provider result](active && ready)->ready;
}
""").function_list

        self.assertEqual(
            [("check", 2), ("check_result", 2)], [(fn.name, fn.cyclomatic_complexity) for fn in result])

    def test_logical_and_after_block_pointer_member_in_objective_cpp_header(self):
        result = analyze_file.analyze_source_code("validation.h", """struct Result { bool ready; };
typedef Result* (^ResultCallback)(int);
@protocol Provider
- (ResultCallback)result;
@end
struct Flag {
    bool ready;
    explicit operator bool() const { return ready; }
};
static inline bool check_result(id<Provider> provider, int input, bool enabled) {
    return [provider result](input)->ready && Flag{enabled};
}
template<class T>
bool has_result(id<Provider> provider, int input) {
    return [provider result](input)->ready && requires { typename T::result_type; };
}
template<class T>
bool has_result_with_parameter(id<Provider> provider, int input) {
    return [provider result](input)->ready && requires(T value) { value.result(); };
}
template<class T>
bool has_indexed_result(id<Provider>* providers, int input) {
    return [providers[0] result](input)->ready && requires(T value) { value.result(); };
}
""").function_list

        names = ("check_result", "has_result", "has_result_with_parameter", "has_indexed_result")
        self.assertEqual(
            [(name, 2) for name in names],
            [(fn.name, fn.cyclomatic_complexity) for fn in result if fn.name in names])

    def test_named_lambda_references_in_callback_argument_in_cpp_header(self):
        result = analyze_file.analyze_source_code("jobs.h", """struct Job { int weight; };

int run_jobs() {
    auto submit = [](int base, auto finish) { return finish(Job{base}, Job{base}); };
    return submit(7, [weight = 2](Job&& first, Job&& second) mutable {
        return weight * (first.weight + second.weight);
    });
}
""").function_list

        self.assertEqual([("run_jobs", 1)], [(fn.name, fn.cyclomatic_complexity) for fn in result])

    def test_lambda_reference_return_keeps_body_decisions(self):
        result = get_cpp_function_list("""struct Job {};
Job&& relay(Job& job, bool ready, bool enabled) {
    auto forward = [](Job& pending, bool ready, bool enabled) -> Job&& {
        if (ready && enabled) return static_cast<Job&&>(pending);
        return static_cast<Job&&>(pending);
    };
    return forward(job, ready, enabled);
}
""")

        self.assertEqual([("relay", 3)], [(fn.name, fn.cyclomatic_complexity) for fn in result])

    def test_compact_lambda_reference_return_keeps_body_decisions(self):
        source = """struct Job {};
void dispatch(Job& job, bool ready, bool enabled) {
    auto run = LAMBDA_HEAD -> Job&& {
        if (ready && enabled) return static_cast<Job&&>(job);
        return static_cast<Job&&>(job);
    };
    run();
}
"""
        for head in ("[&]", "[&] noexcept", "[&] mutable", "[&]<typename = void>",
                     "[&job = (&job)[0], &ready, &enabled]"):
            with self.subTest(head=head):
                result = get_cpp_function_list(source.replace("LAMBDA_HEAD", head))

                self.assertEqual(
                    [("dispatch", 2, 8, 3)],
                    [(fn.name, fn.start_line, fn.end_line, fn.cyclomatic_complexity) for fn in result],
                )

    def test_nested_lambda_references_in_lambda_headers(self):
        source = """struct Job { bool ready, enabled; };
bool dispatch(Job& job) {
    auto ready = LAMBDA;
    return CALL;
}
int next_job() { return 1; }
"""
        check = "[](Job&& value) { return value.ready && value.enabled; }"
        cases = (
            (f"[] -> decltype({check}) {{ return {{}}; }}", "ready()(static_cast<Job&&>(job))"),
            (f"[] noexcept(noexcept(({check})(Job{{}}))) {{ return true; }}", "ready()"),
            (f"[&job, check = {check}] -> bool {{ return check(static_cast<Job&&>(job)); }}", "ready()"),
            (f"[](decltype({check}) check, Job&& value) {{ return check(static_cast<Job&&>(value)); }}",
             "ready({}, static_cast<Job&&>(job))"),
        )
        for declaration, call in cases:
            with self.subTest(declaration=declaration):
                result = get_cpp_function_list(source.replace("LAMBDA", declaration).replace("CALL", call))

                self.assertEqual(
                    [("dispatch", 2, 5, 2), ("next_job", 6, 6, 1)],
                    [(fn.name, fn.start_line, fn.end_line, fn.cyclomatic_complexity) for fn in result],
                )

    def test_objective_c_receivers_before_logical_and(self):
        source = """struct Result { bool ready; };
@interface NSString
- (Result*)result;
@end
NSString *pick(NSString *const *items);
template<class T>
bool check(NSString *const *items, NSString *selected) {
    return [RECEIVER result]->ready && OPERAND;
}
int next_job() { return 1; }
"""

        constraint = "requires(T value) { value.valid(); }"
        cases = [
            ('@"ready"', constraint, 2),
            ("items[0]", constraint, 2),
            ("*items++", constraint, 2),
            ("selected = items[0]", constraint, 2),
            ("selected = *items", constraint, 2),
            ("selected = pick(items)", constraint, 2),
            ("*items++", "[](Result&& value) { return value.ready; }(Result{})", 3),
        ]
        for extension in ("h", "mm"):
            for receiver, operand, objc_ccn in cases:
                with self.subTest(extension=extension, receiver=receiver, operand=operand):
                    code = source.replace("RECEIVER", receiver).replace("OPERAND", operand)
                    result = analyze_file.analyze_source_code(f"check.{extension}", code).function_list

                    self.assertEqual(
                        [("check", 7, 9, objc_ccn if extension == "mm" else 2),
                         ("next_job", 10, 10, 1)],
                        [(fn.name, fn.start_line, fn.end_line, fn.cyclomatic_complexity) for fn in result],
                    )

    def test_named_lambda_references_with_declarator_suffixes(self):
        result = get_cpp_function_list("""#include <vector>
struct Job { int weight; };

std::vector<int> weights() {
    return [](Job&& job) -> std::vector<int> { return {job.weight}; }(Job{1});
}

int weight() {
    constexpr bool safe = true;
    return [](Job&& job) noexcept(noexcept(job.weight) && safe) { return job.weight; }(Job{1});
}

int constrained_weight() {
    return []<class T>(T&& job) requires requires { job.weight; } {
        return job.weight;
    }(Job{1});
}
""")

        self.assertEqual(
            [("weights", 1), ("weight", 2), ("constrained_weight", 1)],
            [(fn.name, fn.cyclomatic_complexity) for fn in result])

    def test_logical_and_before_parenthesized_assignment(self):
        result = get_cpp_function_list("""int read_batch(int active, int *cursor) {
    int value;
    if (active && (value = *cursor)) return value;
    return 0;
}
""")

        self.assertEqual([("read_batch", 3)], [(fn.name, fn.cyclomatic_complexity) for fn in result])

    def test_c_logical_and_chain_before_parenthesized_assignment(self):
        source = """int read_if_ready(int active, int ready, int input) {
    int value;
    if (active && ready && (value = input)) return value;
    return 0;
}

int read_if_accepted(int active, int ready, int input) {
    int value;
    int accepted = active && (value = input);
    return accepted && ready;
}
"""

        result = analyze_file.analyze_source_code("read.c", source).function_list

        self.assertEqual(
            [("read_if_ready", 4), ("read_if_accepted", 3)],
            [(fn.name, fn.cyclomatic_complexity) for fn in result])

    def test_logical_and_before_assignment_under_extensions(self):
        source = """#include <cassert>
bool accepted(bool active, int (&slots)[4], int index, int input) {
    assert(active && (slots[index] = input));
    return active && (slots[index] = input);
}
"""

        for extension, expected in [(None, 3), ("ignoreassert", 2), ("nonstrict", 1)]:
            with self.subTest(extension=extension):
                result = (get_cpp_function_list_with_extension(source, extension) if extension
                          else get_cpp_function_list(source))

                self.assertEqual([("accepted", expected)], [(fn.name, fn.cyclomatic_complexity) for fn in result])

    def test_logical_and_before_assignment_in_call_argument(self):
        result = get_cpp_function_list("""bool valid(int value);
bool read_if_ready(bool ready, int input) {
    int value;
    return ready && (valid(value = input));
}
""")

        self.assertEqual([("read_if_ready", 2)], [(fn.name, fn.cyclomatic_complexity) for fn in result])

    def test_logical_and_with_indexed_member_assignment(self):
        result = get_cpp_function_list("""struct Slot { int value; };
bool save(bool ready, Slot* slots, int index, int input) {
    return ready && (slots[index].value = input);
}
""")

        self.assertEqual([("save", 2)], [(fn.name, fn.cyclomatic_complexity) for fn in result])

    def test_gnu_label_addresses_are_not_logical_operators(self):
        source = """int choose(int code) {
    static void *destinations[] = {&&skip, &&run};
    goto *destinations[code != 0];
skip:
    return 0;
run:
    return 1;
}

int matches(void *target, int ready) {
    if (target == &&done && ready) return 1;
done:
    return 0;
}
"""

        for filename in ("dispatch.c", "dispatch.cpp"):
            with self.subTest(filename=filename):
                result = analyze_file.analyze_source_code(filename, source).function_list

                self.assertEqual(
                    [("choose", 1), ("matches", 3)],
                    [(fn.name, fn.cyclomatic_complexity) for fn in result])

    def test_logical_and_with_negated_assignment(self):
        result = get_cpp_function_list("""int find_index();
bool missing(bool normal) {
    int index;
    return normal && !((index = find_index()) >= 0 && (index & 1));
}
""")

        self.assertEqual([("missing", 3)], [(fn.name, fn.cyclomatic_complexity) for fn in result])

    def test_logical_and_before_call_with_assignment_in_later_argument(self):
        result = get_cpp_function_list("""struct Node { Node* lower; };
bool ranked(int key, Node* node);
Node* previous(Node* node, int height, int key) {
    Node* lower = nullptr;
    for (; height > 0 && ranked(key, lower = node->lower); --height) {
        node = lower;
    }
    return node;
}

bool ready_for_top(bool ready, Node* node) {
    Node* lower = nullptr;
    return ready && ranked(0, lower = node->lower);
}

bool ready_for_level(bool ready, Node* node) {
    Node* lower = nullptr;
    return ready && (ranked(1, lower = node->lower));
}
""")

        self.assertEqual(
            [("previous", 3), ("ready_for_top", 2), ("ready_for_level", 2)],
            [(fn.name, fn.cyclomatic_complexity) for fn in result])

    def test_logical_and_before_call_assignment_in_condition(self):
        result = get_cpp_function_list("""int read(int value);
int next_value(const int* cursor, bool active) {
    int value = 0;
    if (active && read(value = *cursor)) {
        return value;
    }
    return 0;
}

struct Value {};
Value fallback();
void declare_reader() {
    Value&& read(Value = fallback());
}
""")

        self.assertEqual(
            [("next_value", 3), ("declare_reader", 1)],
            [(fn.name, fn.cyclomatic_complexity) for fn in result])

    def test_operator_and_call_with_assignment_argument(self):
        result = get_cpp_function_list("""struct Flag { bool operator&&(int) const; };
int fetch();
bool direct(const Flag& flag) {
    int value;
    return flag.operator&&(value = fetch());
}
""")

        self.assertEqual([("direct", 1)], [(fn.name, fn.cyclomatic_complexity) for fn in result])

    def test_rvalue_reference_with_initializer(self):
        result = get_cpp_function_list("""int read();
int update() {
    auto&& value = read();
    return value;
}
""")

        self.assertEqual([("update", 1)], [(fn.name, fn.cyclomatic_complexity) for fn in result])

    def test_logical_and_before_parenthesized_ternary(self):
        result = get_cpp_function_list("""int read_batch(bool active, bool ready, bool valid, int *cursor) {
    int value;
    return active && (ready && valid ? value = *cursor : 0);
}
""")

        self.assertEqual([("read_batch", 4)], [(fn.name, fn.cyclomatic_complexity) for fn in result])

    def test_logical_and_with_template_reference(self):
        result = get_cpp_function_list("""#include <type_traits>
#include <utility>

int fetch();
template <typename T> int take(T&& item, bool ok);

template <typename T>
bool check_reference(int& value) {
    return std::is_rvalue_reference_v<T&&> && (value = fetch());
}

template <typename T>
bool check_when_ready(bool ready, int& value) {
    return ready && (std::is_rvalue_reference_v<T&&> && (value = fetch()));
}

template <typename T>
bool forward_and_read(T&& item, bool ok, int& value) {
    return take(std::forward<T&&>(item), ok) && (value = fetch());
}
""")

        self.assertEqual(
            [("check_reference", 2), ("check_when_ready", 3), ("forward_and_read", 2)],
            [(fn.name, fn.cyclomatic_complexity) for fn in result])

    def test_logical_and_in_range_for_with_reference(self):
        result = get_cpp_function_list("""#include <vector>

int scan(const std::vector<int>& items, bool ok) {
    int value;
    for (auto&& item : items) {
        if (ok && (value = item)) return value;
    }
    return 0;
}
""")

        self.assertEqual([("scan", 4)], [(fn.name, fn.cyclomatic_complexity) for fn in result])

    def test_logical_and_with_lambda_reference_parameter(self):
        result = get_cpp_function_list("""bool read(bool ok) {
    int value;
    auto get = [](int&& item) { return item; };
    return ok && (value = get(1));
}

bool read_first(bool ok) {
    int value = 0;
    bool accepted = ok && (value = 1);
    auto get = [](int&& item) { return item; };
    return accepted && get(int(value));
}
""")

        self.assertEqual(
            [("read", 2), ("read_first", 3)],
            [(fn.name, fn.cyclomatic_complexity) for fn in result])

    def test_logical_and_after_label_address(self):
        result = get_cpp_function_list("""int step(void *target, int ready) {
    int result;
    if (target == &&done && (result = ready)) return result;
done:
    return 0;
}

int step_when_active(int active, void *target, int ready) {
    int result;
    if (active && (target == &&done && (result = ready))) return result;
done:
    return 0;
}

int read_if_label_has_size(int active, int ready) {
    int result;
    if (active && (sizeof &&done && (result = ready))) return result;
done:
    return 0;
}
""")

        self.assertEqual(
            [("step", 3), ("step_when_active", 4), ("read_if_label_has_size", 4)],
            [(fn.name, fn.cyclomatic_complexity) for fn in result])

    def test_logical_and_with_negated_label_address(self):
        result = get_cpp_function_list("""bool step(bool active, int ready) {
    int result;
    if (active && (not &&done && (result = ready))) return result != 0;
done:
    return false;
}
""")

        self.assertEqual([("step", 4)], [(fn.name, fn.cyclomatic_complexity) for fn in result])

    def test_logical_and_before_assigning_label_address_in_c(self):
        source = """int step(int ready) {
    void *target;
    return ready && (target = &&done);
done:
    return 0;
}
"""

        result = analyze_file.analyze_source_code("step.c", source).function_list

        self.assertEqual([("step", 2)], [(fn.name, fn.cyclomatic_complexity) for fn in result])

    def test_logical_and_before_assigning_grouped_label_addresses(self):
        source = """int step(int ready) {
    void *target;
    return ready && (target = ADDRESS);
done:
    return 0;
}

int compare(int active, int ready, int input) {
    int accepted;
    return active && (accepted = (input) && ready);
}
"""
        for filename in ("step.c", "step.cpp"):
            for address in ("(&&done)", "(char *)&&done"):
                with self.subTest(filename=filename, address=address):
                    result = analyze_file.analyze_source_code(
                        filename, source.replace("ADDRESS", address)).function_list

                    self.assertEqual(
                        [("step", 2), ("compare", 3)],
                        [(fn.name, fn.cyclomatic_complexity) for fn in result],
                    )

    def test_logical_and_before_using_overloaded_operator(self):
        result = get_cpp_function_list("""struct Flag { bool operator&&(int) const; };
bool accepts(bool ready, const Flag& flag, int input) {
    bool accepted;
    return ready && (accepted = flag.operator&&(input));
}

bool binds(bool ready) {
    bool (Flag::*combine)(int) const;
    return ready && (combine = &Flag::operator&&);
}
""")

        self.assertEqual(
            [("accepts", 2), ("binds", 2)],
            [(fn.name, fn.cyclomatic_complexity) for fn in result],
        )

    def test_grouped_reference_declarator_with_default_argument(self):
        result = get_cpp_function_list("""struct Entry {};
struct ParameterEntry {};
struct LocalEntry {};
struct GlobalEntry {};
bool GlobalEntry = true;
bool read(bool);
void declare_reader() {
    Entry &&(read(Entry = {}));
}

void check_entry(bool ParameterEntry) {
    ParameterEntry && (read(ParameterEntry = {}));
}

void check_local() {
    bool LocalEntry = true;
    LocalEntry && (read(LocalEntry = {}));
}

void check_global() {
    GlobalEntry && (read(GlobalEntry = {}));
}
""")

        self.assertEqual(
            [("declare_reader", 1), ("check_entry", 2), ("check_local", 2), ("check_global", 2)],
            [(fn.name, fn.cyclomatic_complexity) for fn in result],
        )

    def test_rvalue_reference_with_parenthesized_initializer(self):
        result = get_cpp_function_list("""int read_at(int index);

int update() {
    int index = 0;
    auto&& value(read_at(index = 1));
    return value;
}

int reset() {
    int saved;
    return static_cast<int&&>(saved = read_at(1));
}
""")

        self.assertEqual(
            [("update", 1), ("reset", 1)],
            [(fn.name, fn.cyclomatic_complexity) for fn in result])

    def test_parenthesized_function_declarator_returning_rvalue_reference(self):
        result = get_cpp_function_list("""struct Entry {};
int update() {
    int &&(read_next(int index = 1));
    return read_next();
}

int process() {
    Entry &&(read_next(int index = 1));
    Entry &&(read_back(int = 1));
    return 0;
}
""")

        self.assertEqual([("update", 1), ("process", 1)], [(fn.name, fn.cyclomatic_complexity) for fn in result])

    def test_parenthesized_assignment_operator_declaration(self):
        result = get_cpp_function_list("""int process_slot() {
    struct ReadOnlySlot {
        int &&(operator=(int)) = delete;
    };
    return 0;
}
""")

        self.assertEqual([("process_slot", 1)], [(fn.name, fn.cyclomatic_complexity) for fn in result])

    def test_parenthesized_rvalue_reference_with_attribute(self):
        result = get_cpp_function_list("""int read();

int update() {
    auto&& (value [[trace::label(category = 1)]]) = read();
    return value;
}
""")

        self.assertEqual([("update", 1)], [(fn.name, fn.cyclomatic_complexity) for fn in result])

    def test_number_with_thousands_separator_since_cpp14(self):
        result = get_cpp_function_list("""int fun(){
            int a= 100'000; if(b) c; return 123'456'789;
        }""")
        self.assertEqual(1, len(result))
        self.assertEqual(2, result[0].cyclomatic_complexity)

    def test_hex_number_with_thousands_separator_since_cpp14(self):
        result = get_cpp_function_list("""int fun(){
            int a= 0x12ab'34cd; if(b) c; return 0xEF56'7890'1A2B;
        }""")
        self.assertEqual(1, len(result))
        self.assertEqual(2, result[0].cyclomatic_complexity)

    def test_bin_number_with_thousands_separator_since_cpp14(self):
        result = get_cpp_function_list("""int fun(){
            int a= 0b0101'1100; if(b) c; return 0b1111'0000'1100'1110;
        }""")
        self.assertEqual(1, len(result))
        self.assertEqual(2, result[0].cyclomatic_complexity)

    def test_function_with_no_param_omitted(self):
        result = get_cpp_function_list("int fun(){}")
        self.assertEqual(0, result[0].parameter_count)

    def test_function_with_no_param_void(self):
        result = get_cpp_function_list("int fun(void){}")
        self.assertEqual(0, result[0].parameter_count)

    def test_function_with_1_param(self):
        result = get_cpp_function_list("int fun(aa bb){}")
        self.assertEqual(1, result[0].parameter_count)
        self.assertEqual(["bb"], result[0].parameters)

    def test_function_with_1_ref_param(self):
        result = get_cpp_function_list("int fun(aa * bb){}")
        self.assertEqual(1, result[0].parameter_count)
        self.assertEqual(["bb"], result[0].parameters)

    def test_array_params_are_counted_and_named(self):
        result = get_cpp_function_list(
            "int main(int argc, char *argv[]){} int f(int a[3][4], int n){}")
        self.assertEqual([2, 2], [f.parameter_count for f in result])
        self.assertEqual([["argc", "argv"], ["a", "n"]],
                         [f.parameters for f in result])

    def test_unnamed_pointer_and_reference_params_are_counted(self):
        result = get_cpp_function_list(
            "int f(int *){} A::A(const A&){} A& A::operator=(A&&){}"
            "int main(int, char *[]){}")
        self.assertEqual([1, 1, 1, 2], [f.parameter_count for f in result])

    def test_names_of_params_with_qualified_types(self):
        result = get_cpp_function_list(
            "void f(std::string s, const std::vector<int>& v){}")
        self.assertEqual(["s", "v"], result[0].parameters)

    def test_function_with_param(self):
        result = get_cpp_function_list("int fun(aa * bb, cc dd){}")
        self.assertEqual(2, result[0].parameter_count)

    def test_function_with_strang_param(self):
        result = get_cpp_function_list("int fun(aa<mm, nn> bb){}")
        self.assertEqual(1, result[0].parameter_count)
        self.assertEqual("fun( aa<mm,nn> bb)", result[0].long_name)

    def test_function_with_strang_param2(self):
        result = get_cpp_function_list("int fun(aa<x<mm,(x, y)>, nn> bb, (cc)<xx, oo> d){}")
        self.assertEqual(2, result[0].parameter_count)

    def test_one_function_with_namespace(self):
        result = get_cpp_function_list("int abc::fun(){}")
        self.assertEqual(1, len(result))
        self.assertEqual("abc::fun", result[0].name)
        self.assertEqual("abc::fun()", result[0].long_name)

    def test_one_function_with_const(self):
        result = get_cpp_function_list("int abc::fun()const{}")
        self.assertEqual(1, len(result))
        self.assertEqual("abc::fun", result[0].name)
        self.assertEqual("abc::fun() const", result[0].long_name)

    def test_one_function_with_throw(self):
        result = get_cpp_function_list("""int fun() throw() {}""")
        self.assertEqual(1, len(result))
        self.assertEqual('fun', result[0].name)
        result = get_cpp_function_list("""int fun() throw(Exception) {}""")
        self.assertEqual(1, len(result))
        self.assertEqual('fun', result[0].name)

    def test_one_function_with_noexcept(self):
        result = get_cpp_function_list("int abc::fun()noexcept{}")
        self.assertEqual(1, len(result))
        self.assertEqual("abc::fun", result[0].name)
        result = get_cpp_function_list("int fun() noexcept(true) {}")
        self.assertEqual(1, len(result))
        self.assertEqual('fun', result[0].name)
        result = get_cpp_function_list(
                "int fun() noexcept(noexcept(foo()) && noexcept(Bar())) {}")
        self.assertEqual(1, len(result))
        self.assertEqual('fun', result[0].name)

    def test_two_functions_in_class(self):
        result = get_cpp_function_list("class c {~c(){}}; int d(){}")
        self.assertEqual(2, len(result))
        self.assertEqual("c::~c", result[0].name)
        self.assertEqual("d", result[1].name)

    def test_one_macro_in_class(self):
        result = get_cpp_function_list("class c {M()}; int d(){}")
        self.assertEqual(1, len(result))
        self.assertEqual("d", result[0].name)

    def test_pre_class(self):
        result = get_cpp_function_list("class c; int d(){}")
        self.assertEqual(1, len(result))
        self.assertEqual("d", result[0].name)

    def test_class_with_inheritance(self):
        result = get_cpp_function_list("class c final:public b {int f(){}};")
        self.assertEqual(1, len(result))
        self.assertEqual("c::f", result[0].name)

    def test_nested_class(self):
        result = get_cpp_function_list("class c {class d {int f(){}};};")
        self.assertEqual(1, len(result))
        self.assertEqual("c::d::f", result[0].name)

    def test_template_class(self):
        result = get_cpp_function_list("template<typename T> class c {};")
        self.assertEqual(0, len(result))
        result = get_cpp_function_list("template<class T> class c {};")
        self.assertEqual(0, len(result))
        result = get_cpp_function_list("template<typename T> class c {"
                                       "void f(T t) {}};")
        self.assertEqual(1, len(result))
        self.assertEqual("c::f", result[0].name)
        result = get_cpp_function_list("template<class T> class c {"
                                       "void f(T t) {}};")
        self.assertEqual(1, len(result))
        self.assertEqual("c::f", result[0].name)
        result = get_cpp_function_list("template<class T, typename S>"
                                       "class c {void f(T t) {}};")
        self.assertEqual(1, len(result))
        self.assertEqual("c::f", result[0].name)
        result = get_cpp_function_list("namespace ns { template<class T>"
                                       "class c {void f(T t) {}}; }")
        self.assertEqual(1, len(result))
        self.assertEqual("ns::c::f", result[0].name)

    def test_template_class_full_specialization(self):
        result = get_cpp_function_list("template<> class c<double> {};")
        self.assertEqual(0, len(result))
        result = get_cpp_function_list("template<> class c<double> {"
                                       "void f() {}};")
        self.assertEqual(1, len(result))
        self.assertEqual("c::f", result[0].name)
        result = get_cpp_function_list("template<>"
                                       "class c<double, int> {void f() {}};")
        self.assertEqual(1, len(result))
        self.assertEqual("c::f", result[0].name)
        result = get_cpp_function_list("namespace ns { template<>"
                                       "class c<double> {void f() {}}; }")
        self.assertEqual(1, len(result))
        self.assertEqual("ns::c::f", result[0].name)

    def test_template_class_partial_specialization(self):
        result = get_cpp_function_list(
                "template<typename T> class c<int,T> {};")
        self.assertEqual(0, len(result))
        result = get_cpp_function_list("template<class T> class c<int,T> {};")
        self.assertEqual(0, len(result))
        result = get_cpp_function_list("template<typename T> class c<int,T> {"
                                       "void f(T t) {}};")
        self.assertEqual(1, len(result))
        self.assertEqual("c::f", result[0].name)
        result = get_cpp_function_list("template<class T> class c<int,T> {"
                                       "void f(T t) {}};")
        self.assertEqual(1, len(result))
        self.assertEqual("c::f", result[0].name)
        result = get_cpp_function_list("template<class T, typename S>"
                                       "class c<int,T,S> {void f(T t) {}};")
        self.assertEqual(1, len(result))
        self.assertEqual("c::f", result[0].name)
        result = get_cpp_function_list("namespace ns { template<class T>"
                                       "class c<int,T> {void f(T t) {}}; }")
        self.assertEqual(1, len(result))
        self.assertEqual("ns::c::f", result[0].name)

    def test_template_function(self):
        result = get_cpp_function_list("template<typename T> void f(T t) {}")
        self.assertEqual(1, len(result))
        self.assertEqual("f", result[0].name)
        result = get_cpp_function_list("template<class T> void f(T t) {}")
        self.assertEqual(1, len(result))
        self.assertEqual("f", result[0].name)
        result = get_cpp_function_list("namespace ns {"
                                       "template<class T> void f(T t) {}}")
        self.assertEqual(1, len(result))
        self.assertEqual("ns::f", result[0].name)

    def test_template_function_specialization(self):
        result = get_cpp_function_list("template<> void f<double>() {}")
        self.assertEqual(1, len(result))
        self.assertEqual("f<double>", result[0].name)
        result = get_cpp_function_list("namespace ns {"
                                       "template<> void f<double>() {}}")
        self.assertEqual(1, len(result))
        self.assertEqual("ns::f<double>", result[0].name)

    def test_nested_template_function(self):
        result = get_cpp_function_list("template<typename T> class c { "
                                       "template<typename S> void f() {} };")
        self.assertEqual(1, len(result))
        self.assertEqual("c::f", result[0].name)
        result = get_cpp_function_list("template<class T> class c { "
                                       "template<class S> void f() {} };")
        self.assertEqual(1, len(result))
        self.assertEqual("c::f", result[0].name)
        result = get_cpp_function_list("namespace ns { "
                                       "template<class T> class c { "
                                       "template<class S> void f() {} }; }")
        self.assertEqual(1, len(result))
        self.assertEqual("ns::c::f", result[0].name)

    def test_templated_code_with_question_mark(self):
        result = get_cpp_function_list("void a(){Class<?>[];}")
        self.assertEqual(1, result[0].cyclomatic_complexity)

    def test_class_as_an_attribute(self):
        result = get_cpp_function_list("void a(){{String.class}}")
        self.assertEqual(1, result[0].cyclomatic_complexity)

    def test_1(self):
        result = get_cpp_function_list("class c {{}}")
        self.assertEqual(0, len(result))

    def test_bracket_that_is_not_a_namespace(self):
        result = get_cpp_function_list("class c { {};int f(){}};")
        self.assertEqual(1, len(result))
        self.assertEqual("c::f", result[0].name)

    def test_nested_class_middle(self):
        result = get_cpp_function_list("class c {class d {};int f(){}};")
        self.assertEqual(1, len(result))
        self.assertEqual("c::f", result[0].name)

    def test_template_as_reference(self):
        result = get_cpp_function_list("abc::def(a<b>& c){}")
        self.assertEqual(1, len(result))

    def test_less_then_is_not_template(self):
        result = get_cpp_function_list("def(<); foo(){}")
        self.assertEqual(1, len(result))

    def test_template_with_pointer(self):
        result = get_cpp_function_list("abc::def (a<b*> c){}")
        self.assertEqual(1, len(result))

    def test_nested_template(self):
        result = get_cpp_function_list("abc::def (a<b<c>> c){}")
        self.assertEqual(1, len(result))

    def test_double_nested_template(self):
        result = get_cpp_function_list("abc::def (a<b<c<d>>> c){}")
        self.assertEqual(1, len(result))

    def test_template_with_reference(self):
        result = get_cpp_function_list("void fun(t<int &>b){} ")
        self.assertEqual(1, len(result))

    def test_template_with_reference_as_reference(self):
        result = get_cpp_function_list("void fun(t<const int&>&b){} ")
        self.assertEqual(1, len(result))

    def test_function_after_left_shift_in_global_initializer(self):
        result = get_cpp_function_list("""namespace table {
constexpr unsigned index_bits = 4;
constexpr unsigned mask = index_bits << 3;

unsigned capacity_mask() { return mask; }
}
""")

        self.assertEqual(
            [("table::capacity_mask", 5, 5)],
            [(fn.name, fn.start_line, fn.end_line) for fn in result])

    def test_parameters_after_shift_operand_comparison(self):
        cpp = """constexpr unsigned bits = 4;
constexpr unsigned shift(bool small) { return small ? 1 : 2; }
constexpr bool fits = ((bits << shift(bits < 8)) >> 1) > 7;
int result(int yes, int no) { return fits ? yes : no; }
int later(int value) { return value; }
"""
        c = """enum { bits = 4, fits = ((bits << sizeof(bits < 8)) >> 1) > 7 };
int result(int yes, int no) { return fits ? yes : no; }
int later(int value) { return value; }
"""
        for filename, source, expected in (
                ("table.cpp", cpp, [("shift", 1), ("result", 2), ("later", 1)]),
                ("table.c", c, [("result", 2), ("later", 1)])):
            with self.subTest(filename=filename):
                result = analyze_file.analyze_source_code(filename, source)
                self.assertEqual(expected, [(fn.name, fn.parameter_count) for fn in result.function_list])

    def test_no_function_for_braced_shift_operand(self):
        cpp = """constexpr unsigned width = 4;
constexpr auto mask = (width << decltype(width){2}) >> 1;
unsigned capacity() { return mask; }
"""
        c = """enum { BASE = 2, MASK = (BASE << sizeof (char[]){ 'a', 'b' }) >> 1 };
int mask(void) { return MASK; }
"""
        for filename, source, expected in (
                ("table.cpp", cpp, [("capacity", 3, 3)]),
                ("table.c", c, [("mask", 2, 2)])):
            with self.subTest(filename=filename):
                result = analyze_file.analyze_source_code(filename, source)
                self.assertEqual(
                    expected, [(fn.name, fn.start_line, fn.end_line) for fn in result.function_list])

    def test_parameters_after_parenthesized_shift_operand(self):
        source = """constexpr unsigned width = 4;
constexpr unsigned mask = width << (1 + 2), guard = 7;
unsigned capacity(unsigned count) { return count & mask & guard; }
"""

        result = get_cpp_function_list(source)

        self.assertEqual([("capacity", 1)], [(fn.name, fn.parameter_count) for fn in result])

    def test_no_function_for_braced_initializer_after_shift(self):
        cpp = """constexpr unsigned width = 4, mask = width << 3;
constexpr unsigned count = decltype(width){2} + (16 >> 1);
unsigned capacity() { return mask + count; }
"""
        c = """enum { WIDTH = 4, MASK = WIDTH << 3 };
unsigned count = sizeof (char[]){ 'a', 'b' } + (16 >> 1);
unsigned capacity(void) { return MASK + count; }
"""
        for filename, source in (("table.cpp", cpp), ("table.c", c)):
            with self.subTest(filename=filename):
                result = analyze_file.analyze_source_code(filename, source).function_list

                self.assertEqual(
                    [("capacity", 3, 3)],
                    [(fn.name, fn.start_line, fn.end_line) for fn in result])

    def test_nested_template_return_after_leading_requires(self):
        source = """template<class T> struct ParseError {};
template<class T, class Error> struct Result {};
template<class T> requires(true)
Result<T, ParseError<T>> parse(T value) { return {}; }
"""

        result = get_cpp_function_list(source)

        self.assertEqual([("parse", 1)], [(fn.name, fn.parameter_count) for fn in result])

    def test_template_argument_starting_with_lambda_digraph(self):
        source = """template <auto F>
int compute() { return F(); }

template <>
int compute< CAPTURE { return 7; } >() { return 8; }

int after() { return 9; }
"""
        for capture in ("<: :>", "<::>"):
            with self.subTest(capture=capture):
                result = get_cpp_function_list(source.replace("CAPTURE", capture))
                self.assertEqual(
                    [("compute", 2, 2), ("compute<<::>{return7;}>", 5, 5), ("after", 7, 7)],
                    [(fn.name, fn.start_line, fn.end_line) for fn in result])

    def test_template_argument_starting_with_digraph_capture_default(self):
        result = get_cpp_function_list("""template <auto N>
constexpr unsigned value() { return N; }

struct Slot {
    unsigned capacity = value< <:=:> {
        if (sizeof(int) >= 4) { return 32; }
        return 16;
    }() >();
    unsigned get() const { return capacity; }
};

unsigned after() { return Slot{}.get(); }
""")

        self.assertEqual(
            [("value", 2, 2), ("Slot::get", 9, 9), ("after", 12, 12)],
            [(fn.name, fn.start_line, fn.end_line) for fn in result])

    def test_template_as_part_of_function_name(self):
        result = get_cpp_function_list("void fun<a,b<c>>(){} ")
        self.assertEqual('fun<a,b<c>>', result[0].name)

    def test_operator_overloading(self):
        result = get_cpp_function_list("bool operator +=(int b){}")
        self.assertEqual("operator +=", result[0].name)

    def test_operator_overloading_shift(self):
        result = get_cpp_function_list("bool operator <<(int b){}")
        self.assertEqual("operator < <", result[0].name)

    def test_operator_with_complicated_name(self):
        result = get_cpp_function_list("operator MyStruct&(){}")
        self.assertEqual("operator MyStruct &", result[0].name)

    def test_operator_overloading_with_namespace(self):
        result = get_cpp_function_list("bool TC::operator !(int b){}")
        self.assertEqual(1, len(result))
        self.assertEqual("TC::operator !", result[0].name)

    def test_function_operator(self):
        result = get_cpp_function_list("bool TC::operator ()(int b){}")
        self.assertEqual(1, len(result))
        self.assertEqual("TC::operator ( )", result[0].name)

    def test_inline_operator(self):
        result = get_cpp_function_list("class A { bool operator ()(int b) {} };")
        self.assertEqual(1, len(result))
        self.assertEqual("A::operator ( )", result[0].name)

    def test_namespace_alias(self):
        result = get_cpp_function_list(
                "namespace p;"
                "namespace real { bool foo() {} }")
        self.assertEqual(1, len(result))
        self.assertEqual("real::foo", result[0].name)

    def test_nested_unnamed_namespace(self):
        result = get_cpp_function_list(
                "namespace real { namespace { bool foo() {} } }")
        self.assertEqual(1, len(result))
        self.assertEqual("real::foo", result[0].name)

    def test_constructor_initialization_list(self):
        result = get_cpp_function_list('''A::A():a(1){}''')
        self.assertEqual(1, len(result))
        self.assertEqual("A::A", result[0].name)

    def test_constructor_initialization_list_noexcept(self):
        result = get_cpp_function_list('''A::A()noexcept:a(1){}''')

    def test_function_try_block(self):
        result = get_cpp_function_list('''void f() try {
    g();
} catch (int e) {
    h();
} catch (...) {
    k();
}
int main() { return 0; }''')
        self.assertEqual(["f", "main"], [f.name for f in result])
        self.assertEqual((1, 7), (result[0].start_line, result[0].end_line))
        self.assertEqual(7, result[0].nloc)
        self.assertEqual(3, result[0].cyclomatic_complexity)

    def test_constructor_function_try_block(self):
        result = get_cpp_function_list(
            '''A::A() try : a(1) { } catch (...) { }''')
        self.assertEqual(["A::A"], [f.name for f in result])

    def test_constructor_initializer_list(self):
        result = get_cpp_function_list('''A::A():a({1}),value(true){}''')
        self.assertEqual(1, len(result))
        self.assertEqual("A::A", result[0].name)

    def test_constructor_uniform_initialization(self):
        result = get_cpp_function_list('''A::A():a{1}{}''')
        self.assertEqual(1, len(result))
        self.assertEqual("A::A", result[0].name)

    def test_parentheses_before_function(self):
        result = get_cpp_function_list('''()''')
        self.assertEqual(0, len(result))

    def test_destructor_implementation(self):
        result = get_cpp_function_list('''A::~A(){}''')
        self.assertEqual(1, len(result))
        self.assertEqual("A::~A", result[0].name)

    def test_function_that_returns_function_pointers(self):
        result = get_cpp_function_list('''int (*fun())(){}''')
        self.assertEqual(1, len(result))
        self.assertEqual("int( * fun())", result[0].name)

    def test_struct_in_return_type(self):
        result = get_cpp_function_list(''' struct a b() { a(1>2); }''')
        self.assertEqual(1, len(result))
        self.assertEqual("b", result[0].name)

    def test_function_name_class(self):
        result = get_cpp_function_list('''int class(){}''');
        self.assertEqual(1, len(result))

    def test_underscore(self):
        from lizard_languages.code_reader import CodeReader
        generate_tokens = CodeReader.generate_tokens
        result = get_cpp_function_list(''' a() _() { }''')
        self.assertEqual(1, len(result))

    def test_global_var_constructor(self):
        result = get_cpp_function_list('''std::string s("String");''')
        self.assertEqual(0, len(result))
        result = get_cpp_function_list('''std::string s = "String";''')
        self.assertEqual(0, len(result))

    def test_non_function_initializer_list(self):
        result = get_cpp_function_list('''v={}''')
        self.assertEqual(0, len(result))
        result = get_cpp_function_list('''v = {};''')
        self.assertEqual(0, len(result))
        result = get_cpp_function_list('''std::vector<int> v = {1, 2, 3};''')
        self.assertEqual(0, len(result))
        result = get_cpp_function_list('''v = {1, 2, 3};''')
        self.assertEqual(0, len(result))
        result = get_cpp_function_list('''namespace n { v = {}; }''')
        self.assertEqual(0, len(result))
        result = get_cpp_function_list('''class n { int v = {0}; }''')
        self.assertEqual(0, len(result))

    def test_non_function_uniform_initialization(self):
        result = get_cpp_function_list('''std::vector<int> v{1, 2, 3};''')
        self.assertEqual(0, len(result))
        result = get_cpp_function_list('''std::vector<int> v{};''')
        self.assertEqual(0, len(result))
        result = get_cpp_function_list('''namespace n { int v{0}; }''')
        self.assertEqual(0, len(result))
        result = get_cpp_function_list('''class n { int v{0}; }''')
        self.assertEqual(0, len(result))

    def test_struct_in_param(self):
        result = get_cpp_function_list('''int fun(struct a){}''')
        self.assertEqual(1, len(result))

    def test_trailing_return_type(self):
        """C++11 trailing return type for functions."""
        result = get_cpp_function_list("auto foo() -> void {}")
        self.assertEqual(1, len(result))
        self.assertEqual("foo", result[0].name)
        result = get_cpp_function_list("auto foo(int a) -> decltype(a) {}")
        self.assertEqual(1, len(result))
        self.assertEqual("foo", result[0].name)

    def test_braced_expression_in_trailing_return_type(self):
        result = get_cpp_function_list("""struct Box {};
auto declare_box() -> decltype(Box{});
auto make_box(bool ready) -> decltype(Box{}) {
    if (ready) { return {}; }
    return {};
}
""")

        self.assertEqual(
            [("make_box", 3, 6, 2)],
            [(fn.name, fn.start_line, fn.end_line, fn.cyclomatic_complexity) for fn in result])

    def test_braced_template_argument_in_trailing_return_type(self):
        source = """template<class T> struct Box { T value; };
template<auto Value> struct Tag {};
template<bool, class T> struct Select {};
auto declare_tag() -> Tag<ARGUMENT>;
auto make_tag(bool ready) -> Tag<ARGUMENT> {
    if (ready) { return {}; }
    return {};
}
template<int Size>
auto compare() -> Select<Size < 4, int> { return {}; }
int neighbor() { return 0; }
"""
        for argument in ("Box{1}", "Box<int>{1}", "Box{true}", "Box{'a'}", "Box{1} /* version */"):
            with self.subTest(argument=argument):
                result = get_cpp_function_list(source.replace("ARGUMENT", argument))

                self.assertEqual(
                    [("make_tag", 5, 8, 2), ("compare", 10, 10, 1), ("neighbor", 11, 11, 1)],
                    [(fn.name, fn.start_line, fn.end_line, fn.cyclomatic_complexity) for fn in result],
                )

    def test_ref_qualifiers(self):
        """C++11 ref qualifiers for member functions."""
        result = get_cpp_function_list("struct A { void foo() & {} };")
        self.assertEqual(1, len(result))
        self.assertEqual("A::foo", result[0].name)
        result = get_cpp_function_list("struct A { void foo() const & {} };")
        self.assertEqual(1, len(result))
        self.assertEqual("A::foo", result[0].name)
        result = get_cpp_function_list("struct A { void foo() && {} };")
        self.assertEqual(1, len(result))
        self.assertEqual("A::foo", result[0].name)
        result = get_cpp_function_list("struct A { void foo() const && {} };")
        self.assertEqual(1, len(result))
        self.assertEqual("A::foo", result[0].name)

    def test_union_as_qualifier(self):
        """Union as namespace for functions."""
        result = get_cpp_function_list("union A { void foo() {} };")
        self.assertEqual(1, len(result))
        self.assertEqual("A::foo", result[0].name)

    def test_parenthesized_trailing_constraint(self):
        result = get_cpp_function_list("""template<class T> struct Cache {
    unsigned capacity() const noexcept
        requires (sizeof(T) > 1) {
        return sizeof(T);
    }
};
""")

        self.assertEqual(
            [("Cache::capacity", 2, 5)],
            [(fn.name, fn.start_line, fn.end_line) for fn in result])

    def test_aggregate_initialization_with_double(self):
        result = get_cpp_function_list('''
            struct Bar {
                double value;
            };

            void foo() {
                Bar bar = {1.};
                double x = 1.0;
                double y = .5;
                double z = 1.e-10;
            }

            void bar() {}
        ''')
        self.assertEqual(2, len(result))
        self.assertEqual("foo", result[0].name)
        self.assertEqual("bar", result[1].name)

class Test_cpp11_Attributes(unittest.TestCase):
    """C++11 extendable attributes can appear pretty much anywhere."""

    def test_namespace(self):
        result = get_cpp_function_list(
            "namespace [[visibility(hidden)]] ns { void foo() {} }")
        self.assertEqual(1, len(result))
        self.assertEqual("ns::foo", result[0].name)
        result = get_cpp_function_list(
            "namespace ns [[deprecated]] { void foo() {} }")
        self.assertEqual(1, len(result))
        self.assertEqual("ns::foo", result[0].name)

    def test_class(self):
        result = get_cpp_function_list(
            "struct [[alignas(8)]] A { void foo() {} };")
        self.assertEqual(1, len(result))
        self.assertEqual("A::foo", result[0].name)
        result = get_cpp_function_list(
            "struct A [[deprecated]] { void foo() {} };")
        self.assertEqual(1, len(result))
        self.assertEqual("A::foo", result[0].name)

    def test_function(self):
        result = get_cpp_function_list("void foo() [[noreturn]] {}")
        self.assertEqual(1, len(result))
        self.assertEqual("foo", result[0].name)

    def test_function_parameters(self):
        result = get_cpp_function_list("void foo(int a [[unused]]) {}")
        self.assertEqual(1, len(result))
        self.assertEqual("foo", result[0].name)
        result = get_cpp_function_list("void foo(int a [[unused]], int b) {}")
        self.assertEqual(1, len(result))
        self.assertEqual("foo", result[0].name)
        result = get_cpp_function_list("void foo(int b, int a [[unused]]) {}")
        self.assertEqual(1, len(result))
        self.assertEqual("foo", result[0].name)

    def test_function_return_type(self):
        result = get_cpp_function_list(
            "int [[warn_unused_result]] foo(int a) {}")
        self.assertEqual(1, len(result))
        self.assertEqual("foo", result[0].name)

    def test_control_structures(self):
        result = get_cpp_function_list(
            "int foo() { [[likely(true)]] if (a) return 1; else return 2; }")
        self.assertEqual(1, len(result))
        self.assertEqual(2, result[0].cyclomatic_complexity)
        result = get_cpp_function_list(
            """int foo() {
                 for [[omp::parallel()]] (int i{}; i < n; ++i)
                   sum += i; }""")
        self.assertEqual(1, len(result))
        self.assertEqual(2, result[0].cyclomatic_complexity)


class Test_Preprocessing(unittest.TestCase):

    def test_bracket_digraph_in_trailing_return_type(self):
        for subscript in ("[0]", "<:0:>", "[0:>"):
            with self.subTest(subscript=subscript):
                result = get_cpp_function_list(
                    "int data[3];\n"
                    "auto first() -> decltype(data" + subscript + ") { return data[0]; }\n"
                    "int neighbor() { return 7; }\n")

                self.assertEqual(
                    [("first", 2, 2), ("neighbor", 3, 3)],
                    [(fn.name, fn.start_line, fn.end_line) for fn in result])

    def test_closing_bracket_in_another_spelling_in_trailing_return_type(self):
        source = """#define END_LIST }
#define END_INDEX ]
constexpr int sizes[3]{};
template<auto...> struct Tag {};
auto make_tag() -> RETURN_TYPE {
    return {};
}
int neighbor() { return 0; }
"""
        for return_type in (
                "decltype(int{1%>)", "decltype(int{1%\\\n>)", "decltype(int{1 END_LIST)",
                "decltype(+sizes[0 END_INDEX)", "Tag<sizes[0 END_INDEX>"):
            with self.subTest(return_type=return_type):
                result = get_cpp_function_list(source.replace("RETURN_TYPE", return_type))

                end = 7 + return_type.count("\n")
                self.assertEqual(
                    [("make_tag", 5, end), ("neighbor", end + 1, end + 1)],
                    [(fn.name, fn.start_line, fn.end_line) for fn in result])

    def test_function_after_unclosed_argument_in_trailing_return_type(self):
        source = """#define END_LIST }
#define START_GROUP (
#define END_GROUP )

template<auto...> struct Tag {};
auto make_tag() -> Tag<int{1}, ARGUMENT>ENDING
int neighbor() { return 0; }
"""
        for argument in (
                "int{2%>", "int{2 END_LIST", "(2 END_GROUP", "int{(2 END_GROUP}", "START_GROUP 2), (3 END_GROUP"):
            for ending in (";", " { return {}; }"):
                with self.subTest(argument=argument, ending=ending):
                    result = get_cpp_function_list(
                        source.replace("ARGUMENT", argument).replace("ENDING", ending))

                    self.assertIn(("neighbor", 7), [(fn.name, fn.start_line) for fn in result])

    def test_declaration_with_index_closed_by_macro_in_trailing_return_type(self):
        result = get_cpp_function_list("""#define END_INDEX ]
constexpr int sizes[3]{};
template<auto> struct Tag {};
auto declare_tag() -> Tag<sizes[0 END_INDEX>;
int neighbor() { return 0; }
""")

        self.assertEqual([("neighbor", 5, 5)], [(fn.name, fn.start_line, fn.end_line) for fn in result])

    def test_empty_body_before_global_scope_after_trailing_return_type(self):
        result = get_cpp_function_list("""struct Text {};
template<bool, class T> struct Select {};
template<int Size>
auto compare() -> Select<Size < 4, int> {}
::Text read_text() { return {}; }
int neighbor() { return 0; }
""")

        self.assertEqual(
            [("compare", 4, 4), ("read_text", 5, 5), ("neighbor", 6, 6)],
            [(fn.name, fn.start_line, fn.end_line) for fn in result])

    def test_braced_arguments_around_groups_in_trailing_return_type(self):
        source = """constexpr int sizes[3]{};
template<auto...> struct Tag {};
auto make_tag() -> Tag<ARGUMENTS> {
    return {};
}
int neighbor() { return 0; }
"""
        for arguments in (
                "sizes[2 > 3], int{1}", "sizes[int{1}]", "sizes[(int{1})]",
                "int{1}, (2), int{3}", "int{1}, ([] { return 2; }())"):
            with self.subTest(arguments=arguments):
                result = get_cpp_function_list(source.replace("ARGUMENTS", arguments))

                self.assertEqual(
                    [("make_tag", 3, 5), ("neighbor", 6, 6)],
                    [(fn.name, fn.start_line, fn.end_line) for fn in result])

    def test_alternative_braced_arguments_in_trailing_return_type(self):
        source = """template<auto...> struct Tag {};
auto make_tag() -> Tag<
#if WIDE
    WIDE_ARGUMENT
#else
    NARROW_ARGUMENT
#endif
    END {
    return {};
}
int neighbor() { return 0; }
"""
        for wide, narrow, end in (
                ("int{8}", "int{4}", ">"), ("int{8}, Tag<8", "int{4}, Tag<4", ">{}>")):
            with self.subTest(wide=wide):
                result = get_cpp_function_list(
                    source.replace("WIDE_ARGUMENT", wide)
                    .replace("NARROW_ARGUMENT", narrow).replace("END", end))

                self.assertEqual(
                    [("make_tag", 2, 10), ("neighbor", 11, 11)],
                    [(fn.name, fn.start_line, fn.end_line) for fn in result])

    def test_angle_shared_by_body_and_trailing_return_type(self):
        source = """template<int> using Nothing = void;
auto reset() -> Nothing<
#if WIDE
1 < 2> { using Other = Nothing<1
#else
ARGUMENT
#endif
>;
#if WIDE
}
#endif
int neighbor() { return 0; }
"""
        for argument in ("1", "int{1}"):
            with self.subTest(argument=argument):
                result = get_cpp_function_list(source.replace("ARGUMENT", argument))

                self.assertEqual(
                    [("reset", 2, 10), ("neighbor", 12, 12)],
                    [(fn.name, fn.start_line, fn.end_line) for fn in result])

    def test_directive_in_another_spelling_in_trailing_return_type(self):
        source = """template<int> using Nothing = void;
auto reset() -> Nothing<1
IF WIDE
< 2> {}
ELSE
>;
#endif
int neighbor() { return 0; }
"""
        for start, alternative in (
                ("#/**/if", "#else"), ("%:if", "#else"), ("#\\\nif", "#else"), ("#if", "#el\\\nse"),
                ("#if", "%:else"), ("#if", "%\\\n:else")):
            with self.subTest(start=start, alternative=alternative):
                result = get_cpp_function_list(
                    source.replace("IF", start).replace("ELSE", alternative))

                end = 4 + start.count("\n")
                neighbor = 8 + (start + alternative).count("\n")
                self.assertEqual(
                    [("reset", 2, end), ("neighbor", neighbor, neighbor)],
                    [(fn.name, fn.start_line, fn.end_line) for fn in result])

    def test_macro_directives_in_trailing_return_type(self):
        result = get_cpp_function_list("""template<auto...> struct Tag {};
auto make_tag() -> Tag<int{8},
#define SIZE 6
SIZE
#undef SIZE
>;
int neighbor() { return 0; }
""")

        self.assertEqual(
            [("neighbor", 7, 7)],
            [(fn.name, fn.start_line, fn.end_line) for fn in result])

    def test_body_with_hidden_bracket_after_comparison_in_trailing_return_type(self):
        source = """#define START_LIST {
#define START_ARGUMENT Nothing<int{
#define START_CALL call<int{
#define ℘ START_CALL
#define $ START_CALL
template<int> using Nothing = void;
template<int> int call();
constexpr int size = 0;
auto reset() -> Nothing<1 < 2> BODY
int neighbor() { return 0; }
"""
        for body in (
                "{ using Other = Nothing<int<%1}>; }", "{ using Other = Nothing<int START_LIST 1}>; }",
                "{ int START_LIST 1} > size; }", "{ int<%1 > (0)} > size; }", "{ START_CALL -1}>(); }",
                "{ ℘ -1}>(); }", "{ $ -1}>(); }", "{\n#include \"start_call.h\"\n-1}>(); }",
                "{ 0.1'2 + call<int{1'000}>(); }", '{ "\\\\\n" }>;" ; }',
                "{ 0.1'2 and START_CALL 1'000}>(); }", "{ 0.1'2 and '}>;'; }",
                "{ using Other = START_ARGUMENT 1}>; }",
                "{}\n#define END /* closes\nthe list */ }>;", "{}\n#define END /\\\n*\n>;\n*/",
                "{}\n#define END // closes ??/\n>;",
                "{} // closes ??/\n>;", "{} /* *\\\n/ // */ >;", "{}\n#if 1\n#endif /\\\n*\n>;\n*/",
                '{ (void) "??/" }>; "; }'):
            with self.subTest(body=body):
                result = get_cpp_function_list(source.replace("BODY", body))

                self.assertIn(("reset", 9), [(fn.name, fn.start_line) for fn in result])

    def test_parenthesis_open_in_each_alternative_around_trailing_return_type(self):
        source = """template<auto...> struct Tag {};
int mask = VALUE;
auto make_tag() -> Tag<Tag<int{1}, VALUE>{}> {
    return {};
}
int neighbor() { return 0; }
"""
        value = "\n#if A\n(1\n#else\n(2\n#endif\n)"

        result = get_cpp_function_list(source.replace("VALUE", value))

        self.assertEqual(
            [("make_tag", 9, 17), ("neighbor", 18, 18)],
            [(fn.name, fn.start_line, fn.end_line) for fn in result])

    def test_body_in_macro_argument_after_comparison_in_trailing_return_type(self):
        source = """#define BOTH(first, second) first second
#define ℘(first, second) first second
template<bool> using Nothing = void;
CALL
BEFORE auto reset() -> Nothing<1 < 2> {},
constexpr bool ready = 2 > 1;)
int neighbor() { return 0; }
"""
        for call in ("BOTH \\", "℘"):
            for before in ("(", "(constexpr int mask = ~(1);", "(static_assert((2 > 1));",
                           "(constexpr double ratio = 0.1'2; constexpr char close = ')';"):
                with self.subTest(call=call, before=before):
                    result = get_cpp_function_list(source.replace("CALL", call).replace("BEFORE", before))

                    self.assertEqual(
                        [("reset", 5, 5), ("neighbor", 7, 7)],
                        [(fn.name, fn.start_line, fn.end_line) for fn in result])

    def test_body_with_hidden_bracket_after_open_angle_in_trailing_return_type(self):
        source = """#define END_NOTHING 2>
#define START_CALL call<int{
template<int> using Nothing = void;
template<int> int call();
auto reset() -> RETURN_TYPE { START_CALL -1}>(); }
int neighbor() { return 0; }
"""
        for return_type in (
                "Nothing<END_NOTHING", "\n#if 0\nNothing<\n#endif\nvoid",
                "\n%:if 0\nNothing<\n%:endif\nvoid", "\n#/**/if 0\nNothing<\n#/**/endif\nvoid"):
            with self.subTest(return_type=return_type):
                result = get_cpp_function_list(source.replace("RETURN_TYPE", return_type))

                self.assertEqual(["reset", "neighbor"], [fn.name for fn in result])

    def test_function_after_unclear_brace_in_trailing_return_type(self):
        source = """template<class T = int> struct Box { T value; };
template<auto...> struct Tag {};
auto make_tag() -> Tag<int{1},
    ARGUMENT, int{Box{1}.value}> {
    return {};
}
int neighbor() { return 0; }
"""
        for argument in ("\n#if WIDE\nint{8\n#else\nint{4\n#endif\n}", "Tag<int{1}>{}", "(2 > 1)"):
            with self.subTest(argument=argument):
                result = get_cpp_function_list(source.replace("ARGUMENT", argument))

                self.assertEqual(["make_tag", "neighbor"], [fn.name for fn in result])

    def test_brace_split_by_two_conditionals_in_trailing_return_type(self):
        result = get_cpp_function_list("""template<auto...> struct Tag {};
auto make_tag() -> Tag<
#if WIDE
    int{8
#else
    int{4
#endif
#if WIDE
    },
#else
    },
#endif
    2> {
    return {};
}
int neighbor() { return 0; }
""")

        self.assertEqual(
            [("make_tag", 2, 15), ("neighbor", 16, 16)],
            [(fn.name, fn.start_line, fn.end_line) for fn in result])

    def test_body_before_alternative_declaration_in_trailing_return_type(self):
        source = """template<int, int = 0> using Nothing = void;
RETURN_TYPE
#endif
int neighbor() { return 0; }
"""
        for return_type in (
                "auto reset() ->\n#if WIDE\nNothing<1 < 2> {}\n#else\nvoid;",
                "auto reset() -> Nothing<\n#if WIDE\n1 < 2> {}\n#else\n1>;",
                "auto reset() ->\n#if WIDE\nNothing<1 < 2> {}\n#else\nvoid\n#endif\n#if WIDE\n#else\n;",
                "auto reset() ->\n#if WIDE\nNothing<1 < 2> { if (true) {} }\n#elif TALL\nNothing<2>;\n#else\nvoid;"):
            with self.subTest(return_type=return_type):
                result = get_cpp_function_list(source.replace("RETURN_TYPE", return_type))

                self.assertEqual(
                    [("reset", 2, 4), ("neighbor", 4 + return_type.count("\n"), 4 + return_type.count("\n"))],
                    [(fn.name, fn.start_line, fn.end_line) for fn in result])

    def test_body_after_alternative_argument_in_trailing_return_type(self):
        result = get_cpp_function_list("""template<int> using Nothing = void;
auto reset() -> Nothing<
#if WIDE
int{1}>
#endif
#if !WIDE
int{1%>> {}
#else
;
#endif
int neighbor() { return 0; }
""")

        self.assertEqual(["reset", "neighbor"], [fn.name for fn in result])

    def test_body_before_type_split_by_two_conditionals_in_trailing_return_type(self):
        source = """template<int, int = 0> using Nothing = void;
auto reset() ->
#if WIDE
Nothing<1 < 2> FIRST_BODY
#else
Nothing<ARGUMENT
#endif
SECOND_CONDITIONAL
#endif
int neighbor() { return 0; }
"""
        for body, argument, conditional, end in (
                ("{}", "2", "#if !WIDE\n>;", 4),
                ("{}", "int{", "#if !WIDE\n2}>;", 4),
                ("{}", "2", "#if !WIDE\n, 3\n#else\nint other\n#endif\n#if !WIDE\n>;\n#else\n;", 4),
                ("{", "int{", "#if !WIDE\n2}>;\n#else\n}", 11)):
            with self.subTest(body=body, argument=argument, conditional=conditional):
                result = get_cpp_function_list(
                    source.replace("FIRST_BODY", body).replace("ARGUMENT", argument)
                    .replace("SECOND_CONDITIONAL", conditional))

                neighbor = 10 + conditional.count("\n")
                self.assertEqual(
                    [("reset", 2, end), ("neighbor", neighbor, neighbor)],
                    [(fn.name, fn.start_line, fn.end_line) for fn in result])

    def test_alternative_groups_in_trailing_return_type(self):
        source = """template<class T>
auto lookup(T& value) BEFORE_ARROW
#if THREADED
    BRANCH_ARROW decltype(value.locked_lookup(
#else
    BRANCH_ARROW decltype(value.lookup(
#endif
        1))
{
    return value.lookup(1);
}
int neighbor() { return 0; }
"""

        for before, branch in (("->", ""), ("", "->"), ("noexcept", "->")):
            with self.subTest(before=before, branch=branch):
                result = get_cpp_function_list(
                    source.replace("BEFORE_ARROW", before).replace("BRANCH_ARROW", branch))

                self.assertEqual(
                    [("lookup", 2, 11), ("neighbor", 12, 12)],
                    [(fn.name, fn.start_line, fn.end_line) for fn in result])

    def test_alternative_declarations_with_open_groups_in_trailing_return_type(self):
        result = get_cpp_function_list("""#if THREADED
auto lookup(Cache& cache, int key) -> decltype(cache.locked_lookup(
#else
auto lookup(Cache& cache, int key) -> decltype(cache.lookup(
#endif
        key)) {
    return cache.lookup(key);
}
int neighbor() { return 0; }
""")

        self.assertEqual(
            [("lookup", 2, 8), ("neighbor", 9, 9)],
            [(fn.name, fn.start_line, fn.end_line) for fn in result])

    def test_content_macro_should_be_ignored(self):
        result = get_cpp_function_list(r'''
                    #define MTP_CHEC                    \
                       int foo () {                     \
                        }
               ''')
        self.assertEqual(0, len(result))

    def test_preprocessors_should_be_ignored_outside_function_implementation(self):
        result = get_cpp_function_list('''
                      #ifdef MAGIC
                      #endif
                      void foo()
                      {}
                    ''')
        self.assertEqual(1, len(result))

    def test_preprocessor_is_not_function(self):
        result = get_cpp_function_list('''
                #ifdef A
                #elif (defined E)
                #endif
                ''')
        self.assertEqual(0, len(result))

    def test_body_with_function_like(self):
        '''in the following example 'xws' is a macro defined somewhere else'''
        result = get_cpp_function_list("""int a() { xws (a) if(){} }""")
        self.assertEqual(1, len(result))
        self.assertEqual('a', result[0].name)

    def test_body_with_macro_call_after_if(self):
        result = get_cpp_function_list("""int a() { if (a) b(){} }""")
        self.assertEqual(1, len(result))
        self.assertEqual('a', result[0].name)

    def test_body_with_macro_call_after_if_and_no_semicolon_before_the_closing_br(self):
        result = get_cpp_function_list("""int a() { if (a) b() } int c(){}""")
        self.assertEqual(2, len(result))
        self.assertEqual('c', result[1].name)

    def test_body_with_macro_call_after_if_and_no_semicolon_before_the_closing_br2(self):
        result = get_cpp_function_list("""int a() { if (a) if(x) b() } int c(){}""")
        self.assertEqual(2, len(result))
        self.assertEqual('c', result[1].name)

    def test_body_with_macro_and_class(self):
        result = get_cpp_function_list("""class A{int a() { if (a) if(x) b() } int c(){}}""")
        self.assertEqual(2, len(result))
        self.assertEqual('A::c', result[1].name)

    def test_body_with_function_like2(self):
        '''in the following example 'b' is a macro defined somewhere else'''
        result = get_cpp_function_list("""
void myFunction()
{
  IGNORE_FLAGS("w-maybe")
  if(2+2==4)
  END_IGNORE_FLAGS("w-maybe")
  {
    mySecondFunction()
  }
}

int mySecondFunction()
{
  return 2;
}
                """)
        self.assertEqual(2, len(result))
        self.assertEqual('mySecondFunction', result[1].name)

    def test_macro_continuation_with_empty_line_issue_439(self):
        """Test issue from PR #439: macro continuation followed by empty line.
        
        This test verifies that line counting is correct when a macro definition
        uses a continuation marker (\\) followed by an empty line before a function.
        """
        # Using explicit newlines to ensure an empty line exists after the macro
        code = "#define  SQ(x) ((x)*(x)) \\\n\nbool foo(status *pstat)\n{\n    return true;\n}\n"
        result = get_cpp_function_list(code)
        self.assertEqual(1, len(result))
        self.assertEqual('foo', result[0].name)
        # The function should start at line 3 (after #define line 1 and empty line 2)
        # and end at line 6 (the closing brace)
        self.assertEqual(3, result[0].start_line, 
                        "Function should start at line 3 after macro and empty line")
        self.assertEqual(6, result[0].end_line,
                        "Function should end at line 6")


class Test_Big(unittest.TestCase):

    def test_trouble(self):
        code = "foo<y () >> 5> r;"
        result = get_cpp_function_list(code)
        self.assertEqual(0, len(result))

    def test_typedef(self):
        code = """
        typedef struct tagAAA
        {
        }AAA;

        int func_a(int size)
        {
            if(ccc && eee)
            {
                return 1;
            }
        }
        """
        result = get_cpp_function_list(code)
        self.assertEqual(1, len(result))
        self.assertEqual(3, result[0].cyclomatic_complexity)


class Test_Dialects(unittest.TestCase):

    def test_cuda_kernel_launch(self):
        """Special triple < and > for Nvidia CUDA C/C++ code."""
        result = get_cpp_function_list('''void foo() {
                kernel <<< gridDim, blockDim, 0 >>> (d_data, height, width);
                }''')
        self.assertEqual(1, len(result))
        self.assertEqual("foo", result[0].name)
        self.assertEqual(1, result[0].cyclomatic_complexity)
        result = get_cpp_function_list('''void foo() {
                kernel <<< gridDim, blockDim, (bar ? 0 : 1) >>> (x, y, z);
                }''')
        self.assertEqual(1, len(result))
        self.assertEqual(2, result[0].cyclomatic_complexity)
        result = get_cpp_function_list('''void foo() {
                kernel <<< gridDim, blockDim, 0 >>> (x, y, (bar ? w : z));
                }''')
        self.assertEqual(1, len(result))
        self.assertEqual(2, result[0].cyclomatic_complexity)

    def test_lambda_expression_issue_429(self):
        """Test lambda expression parsing issue from GitHub issue #429."""
        # This is the exact code from the issue that causes problems
        code = """
auto CombPairHash = [](const CombPair &pair) {
  return pair.first ^ (pair.second<<1); };

int main() {
    return 0;
}
"""
        result = get_cpp_function_list(code)
        # Should find the main function, lambda should not be treated as a function
        self.assertEqual(1, len(result))
        self.assertEqual("main", result[0].name)

    def test_lambda_expression_with_capture(self):
        """Test lambda expression with capture list."""
        code = """
auto lambda = [&](int x) { return x * 2; };

void foo() {
    auto result = lambda(5);
}
"""
        result = get_cpp_function_list(code)
        # Should find the foo function, lambda should not be treated as a function
        self.assertEqual(1, len(result))
        self.assertEqual("foo", result[0].name)

    def test_lambda_expression_in_function(self):
        """Test lambda expression inside a function."""
        code = """
void process() {
    auto lambda = [](int x) { return x + 1; };
    int result = lambda(10);
}
"""
        result = get_cpp_function_list(code)
        # Should find the process function
        self.assertEqual(1, len(result))
        self.assertEqual("process", result[0].name)

    def test_multiple_functions_with_static_cast_issue_443(self):
        """Test multiple void functions with multiple static_cast calls (issue #443)."""
        # This reproduces a bug where lizard.analyze would freeze when iterating
        # through the result map when analyzing files with multiple void functions
        # containing multiple static_cast<...> calls
        code = """
void func1() {
    int a = static_cast<int>(1.5);
    double b = static_cast<double>(2);
    long c = static_cast<long>(3.0);
}

void func2() {
    int x = static_cast<int>(4.5);
    double y = static_cast<double>(5);
    long z = static_cast<long>(6.0);
}

void func3() {
    int p = static_cast<int>(7.5);
    double q = static_cast<double>(8);
    long r = static_cast<long>(9.0);
}
"""
        result = get_cpp_function_list(code)
        # Should find all three functions without freezing
        self.assertEqual(3, len(result))
        self.assertEqual("func1", result[0].name)
        self.assertEqual("func2", result[1].name)
        self.assertEqual("func3", result[2].name)


class Test_cpp_raw_string_literals(unittest.TestCase):
    """Issue #478: C++ raw string literals must not corrupt function boundaries."""

    _RAW_PATTERNS = (
        '    const auto r_pattern{pattern0};\n'
        '    const auto e_pattern{pattern1};\n',
        '    const auto r_pattern = pattern0;\n'
        '    const auto e_pattern = pattern1;\n',
    )
    _PATTERN0 = 'R"(\\b\\w*R\\w*\\b)"'
    _PATTERN1 = 'R"(<Blah>(\\d+)</Blah>)"'

    def _source_with_raw_strings(self, body_lines):
        return (
            'auto process()\n'
            '{\n'
            + body_lines.format(pattern0=self._PATTERN0, pattern1=self._PATTERN1)
            + '}\n'
            '\n'
            'int main()\n'
            '{\n'
            '    auto pat = "{}";\n'
            '}\n')

    def _assert_process_and_main(self, result):
        self.assertEqual(2, len(result))
        self.assertEqual("process", result[0].name)
        self.assertEqual(1, result[0].start_line)
        self.assertEqual(5, result[0].end_line)
        self.assertEqual("main", result[1].name)
        self.assertEqual(7, result[1].start_line)
        self.assertEqual(10, result[1].end_line)

    def test_raw_string_init_keeps_following_function(self):
        for name, body_lines in (
                ('brace', self._RAW_PATTERNS[0]),
                ('equals', self._RAW_PATTERNS[1]),
        ):
            with self.subTest(init=name):
                result = get_cpp_function_list(
                    self._source_with_raw_strings(body_lines))
                self._assert_process_and_main(result)

    def test_single_raw_string_in_function_keeps_following_function(self):
        result = get_cpp_function_list(
            'auto process()\n'
            '{\n'
            '    const auto r_pattern{R"(\\b\\w*R\\w*\\b)"};\n'
            '}\n'
            '\n'
            'int main() { return 0; }\n')
        self.assertEqual(2, len(result))
        self.assertEqual("process", result[0].name)
        self.assertEqual(1, result[0].start_line)
        self.assertEqual(4, result[0].end_line)
        self.assertEqual("main", result[1].name)
        self.assertEqual(6, result[1].start_line)
        self.assertEqual(6, result[1].end_line)

    def test_adjacent_raw_string_literals_tokenize_separately(self):
        src = (
            'const auto a{R"(\\b\\w*R\\w*\\b)"};\n'
            '    const auto b{R"(<Blah>(\\d+)</Blah>)"};')
        raw_tokens = [
            t for t in CLikeReader.generate_tokens(src)
            if t.startswith('R"(') and t.endswith(')"')]
        self.assertEqual(
            ['R"(\\b\\w*R\\w*\\b)"', 'R"(<Blah>(\\d+)</Blah>)"'],
            raw_tokens)

    def test_raw_string_with_encoding_prefix(self):
        result = get_cpp_function_list(
            'int a()\n'
            '{\n'
            '    auto w = LR"(wide)";\n'
            '    auto u = u8R"(utf8)";\n'
            '}\n'
            'int b()\n'
            '{\n'
            '    return 0;\n'
            '}\n')
        self.assertEqual(2, len(result))
        self.assertEqual("a", result[0].name)
        self.assertEqual(1, result[0].start_line)
        self.assertEqual(5, result[0].end_line)
        self.assertEqual("b", result[1].name)
        self.assertEqual(6, result[1].start_line)
        self.assertEqual(9, result[1].end_line)

    def test_custom_delimiter_raw_string_keeps_following_function(self):
        # Custom delimiters are not matched by the raw-string pattern; they fall
        # through to the normal string rule. That is fine as long as they carry
        # no embedded double quote, which is the overwhelmingly common case
        # (JSON/HTML bodies with balanced braces). Lock that boundary here.
        result = get_cpp_function_list(
            'int a()\n'
            '{\n'
            '    auto j = R"json({"x": [1, 2]})json";\n'
            '}\n'
            'int b()\n'
            '{\n'
            '    return 0;\n'
            '}\n')
        self.assertEqual(2, len(result))
        self.assertEqual("a", result[0].name)
        self.assertEqual(1, result[0].start_line)
        self.assertEqual(4, result[0].end_line)
        self.assertEqual("b", result[1].name)
        self.assertEqual(5, result[1].start_line)
        self.assertEqual(8, result[1].end_line)

import unittest
from collections import UserString
from functools import lru_cache, partial
from unittest.mock import patch
from lizard import FileAnalyzer, FileInfoBuilder, get_extensions
from lizard_languages.java import JavaReader, JavaStates
from .java_helpers import get_java_function_list


class TestJava(unittest.TestCase):

    def test_my_code(self):
        code = """
public String[] funcA() {
    return properties.stream().toArray(String[]::new);
}

public String funcB() {
    return "something";
}
"""
        result = get_java_function_list(code)
        self.assertEqual(2, len(result))
        self.assertEqual('funcA()', result[0].long_name)
        self.assertEqual('funcB()', result[1].long_name)

    def test_template_identifier_does_not_change_method_boundaries(self):
        functions = get_java_function_list("""
class Renderer {
    static String[] formats(String template) {
        return new String[] { template };
    }
    static boolean needsPadding(int template, int width) {
        return template < width;
    }
    static int count() { return 1; }
}
""")
        self.assertEqual([
            ('Renderer::formats', 3, 5),
            ('Renderer::needsPadding', 6, 8),
            ('Renderer::count', 9, 9),
        ], [(f.name, f.start_line, f.end_line) for f in functions])
        self.assertEqual('Renderer::count()', functions[-1].long_name)

    def test_array_brackets_after_the_parameter_name(self):
        method = get_java_function_list(
            "class A { void m(String args[], int n) {} }")[0]
        self.assertEqual(2, method.parameter_count)
        self.assertEqual(["args", "n"], method.parameters)

    def test_json_text_block_counts_as_one_token(self):
        code = '''
class DiscountSchema {
    String schema() {
        return """
            {
                "if": {"required": ["discount"]},
                "then": {"required": ["price"]}
            }
            """;
    }

    boolean enabled(int n) {
        return n > 0;
    }
}
'''
        schema, enabled = get_java_function_list(code)
        self.assertEqual(1, schema.cyclomatic_complexity)
        self.assertEqual(8, schema.token_count)
        self.assertEqual(8, schema.nloc)
        self.assertEqual(10, schema.end_line)
        self.assertEqual(12, enabled.start_line)

    def test_text_block_with_escaped_quote_keeps_the_full_literal(self):
        code = r'''
class Help {
    String example() {
        return """
            Use \""" to quote a text block.
            if (ready) run();
            """ + "\n";
    }
}
'''
        result, = get_java_function_list(code)
        self.assertEqual(1, result.cyclomatic_complexity)
        self.assertEqual(10, result.token_count)
        self.assertEqual(6, result.nloc)

    def test_unicode_escapes_in_text_block_delimiters(self):
        for opening, closing in (
                (r'\u0022\u0022\u0022' + '\n', r'\u0022\u0022\u0022'),
                (r'"""\u0020\u000a\u005c\u0022"" ', '"""')):
            with self.subTest(opening=opening, closing=closing):
                result = get_java_function_list(f'''class JavaExample {{
    String render() {{
        return {opening}" if (ready) run(); "
            {closing};
    }}
    void later() {{}}
}}
''')
                self.assertEqual(
                    [('JavaExample::render', 1, 8), ('JavaExample::later', 1, 5)],
                    [(function.name, function.cyclomatic_complexity, function.token_count)
                     for function in result])

    def test_custom_pattern_reads_the_source_text(self):
        for code, pattern, expected in (
            (r"x = 1\u003b", r"|\\u003b", ["x", " ", "=", " ", "1", r"\u003b"]),
            (r"caf\u00e9", r"|\\u00e9", ["caf", r"\u00e9"]),
            (r"class\u003b", "|(?=class)", ["", "class", "\\", "u003b"]),
            ("class $new", "|(?=class)", ["", "class", " ", "$", "new"]),
        ):
            with self.subTest(code=code):
                self.assertEqual(expected, list(JavaReader.generate_tokens(code, pattern)))

    def test_custom_pattern_keeps_an_escaped_space_as_a_space(self):
        code = r'class A { String f\u0020() { return \u0022x\u0022; } }'
        tokens = list(JavaReader.generate_tokens(code, '|CUSTOM'))
        self.assertEqual([True], [token.isspace() for token in tokens if token == r'\u0020'])

    def assert_functions_with_custom_tokens(self, expected, code):
        class Token(str):
            __slots__ = ()
        cached_token = lru_cache(None)(Token)
        hooks = ({'addition': r'|(?P<kw>void|String)'}, {'token_class': lambda match: match.group()},
                 {'token_class': lambda match: cached_token(match.group())})
        for hook in hooks:
            generate_tokens = staticmethod(partial(JavaReader.generate_tokens, **hook))
            with self.subTest(code=code, hook=hook), patch.object(JavaReader, 'generate_tokens', generate_tokens):
                self.assertEqual(expected, [function.name for function in get_java_function_list(code)])

    def test_custom_tokens_keep_the_methods_after_a_field(self):
        fields = (
            r"int size = 1\u003b", r"int size = count(1)\u003b", r"int size = (1\u0029;", r"int[] sizes = {1\u007d;",
            r"int size = new int[\u005d { 1, 2 }.length;",
            r"Runnable redraw = () -> { int a = 1\u003b draw(a); };", "int $new = 1; boolean small = $new < 2;",
            "int $record = 1; Object size = $record;", "Object size = new\u200b Box(1);",
            "int size = 1 //\\u000a;\n", "int $new; Object size = new Object() { };",
        )
        for field in fields:
            self.assert_functions_with_custom_tokens(
                ["A::f", "A::g"], f"class A {{ {field} void f() {{ }} int g() {{ return 1; }} }}")

    def test_a_reader_can_drop_spaces_from_its_tokens(self):
        generate_tokens = JavaReader.generate_tokens
        hooks = ({}, {'addition': '|CUSTOM'})
        for hook in hooks:
            def without_spaces(code, hook=hook):
                return (token for token in generate_tokens(code, **hook) if not token.isspace())
            with self.subTest(hook=hook), patch.object(JavaReader, 'generate_tokens', staticmethod(without_spaces)):
                result = get_java_function_list(
                    "class A { int $new = 1; boolean small = $new < 2; // small\n void f() { } int g() { return 1; } }")
                self.assertEqual(["A::f", "A::g"], [function.name for function in result])

    def test_custom_tokens_can_join_and_replace_names(self):
        hooks = ({'addition': r'|Outer\.f'}, {'token_class': lambda match: match.group().replace('inner', 'Outer.f')})
        for hook, name in zip(hooks, ('Outer.f', 'inner')):
            generate_tokens = staticmethod(partial(JavaReader.generate_tokens, **hook))
            with self.subTest(hook=hook), patch.object(JavaReader, 'generate_tokens', generate_tokens):
                result = get_java_function_list(rf"class A {{ int size\u003d 1; void {name}() {{ }} }}")
                self.assertEqual(["A::Outer.f"], [function.name for function in result])

    def test_custom_space_can_be_another_string_type(self):
        def token_class(match):
            return UserString(' ') if match.group() == ' ' else match.group()
        generate_tokens = staticmethod(partial(JavaReader.generate_tokens, token_class=token_class))
        with patch.object(JavaReader, 'generate_tokens', generate_tokens):
            result = get_java_function_list("class A { /* a */ void f() { } }")
        self.assertEqual(["A::f"], [function.name for function in result])

    def assert_functions_with_extension(self, expected, code, extension, ordering_index):
        extension.ordering_index = ordering_index
        for generate_tokens in (JavaReader.__dict__['generate_tokens'],
                                staticmethod(partial(JavaReader.generate_tokens, addition='|CUSTOM'))):
            with self.subTest(extension=extension.__name__, generate_tokens=generate_tokens), \
                    patch.object(JavaReader, 'generate_tokens', generate_tokens):
                result = FileAnalyzer(get_extensions([extension])).analyze_source_code("a.java", code)
                self.assertEqual(expected, [(f.name, f.token_count) for f in result.function_list])

    def test_extension_can_drop_spaces_and_comments(self):
        def without_spaces(tokens, _):
            return (token for token in tokens if not token.isspace())

        def without_comments(tokens, reader):
            return (token for token in tokens if reader.get_comment_from_token(token) is None)
        for extension, separator in ((without_spaces, " "), (without_comments, "/* a */")):
            self.assert_functions_with_extension(
                [("(anonymous)::run", 5), ("A::f", 5)],
                f"class A {{ Object x = new{separator}$X() {{ void run() {{ }} }}; void f() {{ }} }}", extension, 0)

    def test_extension_can_hide_a_method(self):
        def visible(tokens, _):
            is_visible = True
            for token in tokens:
                is_visible = token == "/*on*/" or (is_visible and token != "/*off*/")
                if is_visible:
                    yield token
        self.assert_functions_with_extension(
            [("A::f", 5)], 'class A { String s = "$new"; /*off*/ void hidden() { } /*on*/ void f() { } }', visible, 1)

    def test_extension_can_remove_the_first_tokens(self):
        def without_first_annotation(tokens, _):
            for token in tokens:
                if token == "Deprecated":
                    break
            yield from tokens
        self.assert_functions_with_extension(
            [("A::f", 5)],
            "@Deprecated class A { int $new = 1; boolean small = $new < 2; void f() { } }", without_first_annotation, 1)

    def test_extension_can_rebuild_words(self):
        def rebuilt(tokens, _):
            return (str(token) if token.isalpha() else token for token in tokens)
        self.assert_functions_with_extension(
            [("A::f", 5), ("A::g", 5)],
            "class A { int $new = 1; boolean small = $new < 2; void f() { } void g() { } }", rebuilt, 1)
        result = FileAnalyzer(get_extensions([rebuilt])).analyze_source_code(
            "a.java", "@Deprecated class A { int $new = 1; void f() { if ($new < 2) return; } void g() { } }")
        self.assertEqual(["A::f", "A::g"], [function.name for function in result.function_list])

    def test_extension_can_read_other_code_with_the_reader(self):
        def with_other_code(tokens, reader):
            list(reader.generate_tokens("int x", token_class=lambda match: match.group()))
            return tokens
        self.assert_functions_with_extension(
            [("A::f", 5)], r"class A { int size; boolean small = size \u003c 2; void f() { } }", with_other_code, 1)

    def test_caller_with_a_custom_pattern_can_read_other_code(self):
        context = FileInfoBuilder("a.java")
        reader = JavaReader(context)
        tokens = reader.generate_tokens("class A { int $new = 1; boolean small = $new < 2; void f() { } }", "|CUSTOM")
        list(reader.generate_tokens("int x"))
        for processor in get_extensions([]):
            tokens = processor(tokens, reader)
        list(reader(tokens, reader))
        self.assertEqual(["A::f"], [function.name for function in context.fileinfo.function_list])

    def test_a_state_can_read_a_part_with_a_method(self):
        class PackageStates(JavaStates):
            def _state_global(self, token):
                if token == "package":
                    self.sub_state(self.package_name)
                else:
                    super()._state_global(token)

            def package_name(self, token):
                return token == ";"

        class PackageReader(JavaReader):
            ext = []

            def __init__(self, context):
                super().__init__(context)
                self.parallel_states[0] = PackageStates(context)
        with patch("lizard_core.file_analyzer.get_reader_for", return_value=PackageReader):
            result = get_java_function_list("package p; class A { int size = WIDTH < 2; void f() { } }")
        self.assertEqual(["A::f"], [function.name for function in result])

    def test_a_reader_can_have_another_kind_of_state(self):
        class TokenCounter:
            __slots__ = ("count",)

            def __init__(self):
                self.count = 0

            def __call__(self, token):
                self.count += 1

            def statemachine_before_return(self):
                pass

        class CountingReader(JavaReader):
            ext = []

            def __init__(self, context):
                super().__init__(context)
                self.parallel_states.append(TokenCounter())
        with patch("lizard_core.file_analyzer.get_reader_for", return_value=CountingReader):
            result = get_java_function_list("class A { int size = WIDTH < 2; void f() { } }")
        self.assertEqual(["A::f"], [function.name for function in result])

    def test_extension_can_read_ahead(self):
        def one_ahead(tokens, _):
            previous = next(tokens)
            for token in tokens:
                yield previous
                previous = token
            yield previous
        self.assert_functions_with_extension(
            [("A::f", 5)], 'class A { String s = "$new"; void f() {\n } }', one_ahead, 1)

    def test_unicode_escapes_respect_comments_and_literal_boundaries(self):
        code = r'''class Comments {
    \u002f\u002f \u0022\u0022\u0022
    void later() {}
    // \u0022\u0022\u0022
    void after() {}
    /\uu002a \u0022\u0022\u0022\u000a
        void hidden() {} \u002a/
    \u002f* void alsoHidden() {} *\u002f
    // ignored \\u000a void stillHidden() {} \u000d\u000a void sameLine() {}
    String render() {
        return \uu0022"\u0022\u0009\u000C\u000D\u000A
            if (ready) run();
            \u0022"\u0022;
    }
    String quoted() {
        return "/* \u005c" if (ready) run(); //" + \u0022/* }\u0022;
    }
    String slashes() {
        return """\u000a
            \\u0022"" if (ready) run();
            \u005c\u005c\u0022"";
    }
    char quote() { return \u0027"\u0027; }
    void last() {}
}
'''

        functions = get_java_function_list(code)

        self.assertEqual(
            [('Comments::later', 3, 3, 1, 5, 1),
             ('Comments::after', 5, 5, 1, 5, 1),
             ('Comments::sameLine', 9, 9, 1, 5, 1),
             ('Comments::render', 10, 14, 1, 8, 5),
             ('Comments::quoted', 15, 17, 1, 10, 3),
             ('Comments::slashes', 18, 22, 1, 8, 5),
             ('Comments::quote', 23, 23, 1, 8, 1),
             ('Comments::last', 24, 24, 1, 5, 1)],
            [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity,
              f.token_count, f.nloc) for f in functions])

    def test_unicode_text_block_tokens_keep_custom_matches_and_raw_spans(self):
        comment = r'/\u002f \u0022\u0022\u0022'
        block = r'"\u0022"\u000a body \u0022"\u0022'
        code = comment + '\nCUSTOM@@ ' + block + ' CUSTOM@@'
        matches = []

        def token_class(match):
            matches.append(match)
            return match.group()

        tokens = list(JavaReader.generate_tokens(code, r'|(?P<custom>CUSTOM@@)', token_class))

        self.assertEqual([comment, '\n', 'CUSTOM@@', ' ', block, ' ', 'CUSTOM@@'], tokens)
        self.assertEqual([None, None, 'CUSTOM@@', None, None, None, 'CUSTOM@@'],
                         [match.group('custom') for match in matches])
        offset = 0
        for match, token in zip(matches, tokens):
            self.assertIs(code, match.string)
            self.assertEqual((offset, offset + len(token)), match.span())
            offset += len(token)

    def test_unicode_string_keeps_an_exact_custom_capture(self):
        literal = r'\u0022value\u0022'
        code = 'class Config { String label = ' + literal + '; }'
        observed = []

        def token_class(match):
            if match.group() == literal:
                observed.append((match.group('label'), match.span()))
            return match.group()

        list(JavaReader.generate_tokens(code, r'|\\u0022(?P<label>value)\\u0022', token_class))

        start = code.index(literal)
        self.assertEqual([('value', (start, start + len(literal)))], observed)

    def test_function_with_throws(self):
        result = get_java_function_list("void fun() throws e1, e2{}")
        self.assertEqual(1, len(result))

    def test_lambda_field_does_not_consume_next_constructor(self):
        code = """
import java.util.function.Predicate;

class ItemFilter {
    private final Predicate<String> allowed = value -> this.valid(value) && permitted(value);

    ItemFilter() {
        if (!allowed.test("sample")) {
            throw new IllegalStateException();
        }
    }

    private boolean valid(String value) {
        return !value.isEmpty();
    }

    private boolean permitted(String value) {
        return value.length() < 20;
    }
}
"""
        result = get_java_function_list(code)
        self.assertEqual(['ItemFilter::ItemFilter', 'ItemFilter::valid', 'ItemFilter::permitted'],
                         [function.name for function in result])
        constructor = result[0]
        self.assertEqual((7, 11), (constructor.start_line, constructor.end_line))
        self.assertEqual(2, constructor.cyclomatic_complexity)

    def test_comparison_in_lambda_field_preserves_following_members(self):
        code = """
import java.util.function.IntPredicate;

class LambdaComparison {
    final IntPredicate allowed = n -> this.check() && (n < 2);

    LambdaComparison() {}
    public boolean check() { return true; }
}
"""
        result = get_java_function_list(code)
        self.assertEqual(['LambdaComparison::LambdaComparison', 'LambdaComparison::check'],
                         [function.name for function in result])
        self.assertEqual([5, 8], [function.token_count for function in result])

    def test_instanceof_field_preserves_following_constructor(self):
        code = """
class TextValue {
    final boolean allowed = value() instanceof String;
    TextValue() {}
    Object value() { return ""; }
}
"""
        result = get_java_function_list(code)
        self.assertEqual(['TextValue::TextValue', 'TextValue::value'],
                         [function.name for function in result])

    def test_anonymous_class_in_field_initializer(self):
        code = """
class T {
    private ThreadLocal<Long> startTime = new ThreadLocal<Long>() {
        @Override protected Long initialValue() { return 0L; }
    };
    void realMethod() { System.out.println("hi"); }
}
"""
        result = get_java_function_list(code)
        names = [f.name for f in result]
        # the field declaration must not be picked up as a method
        self.assertNotIn("T::ThreadLocal<Long>", names)
        # the anonymous class's real method should be counted
        self.assertIn("(anonymous)::initialValue", names)
        self.assertIn("T::realMethod", names)

    def test_generic_anonymous_class_in_method_body(self):
        code = """
class T {
    void m() {
        ThreadLocal<Long> x = new ThreadLocal<Long>() {
            protected Long initialValue() { return 0L; }
        };
    }
}
"""
        result = get_java_function_list(code)
        names = [f.name for f in result]
        self.assertIn("T::m", names)
        self.assertIn("(anonymous)::initialValue", names)

    def test_nested_generic_anonymous_class(self):
        code = """
class T {
    private Map<String, List<Long>> m = new HashMap<String, List<Long>>() {
        public int customSize() { if (isEmpty()) return 0; return 1; }
    };
    void realOuter() {}
}
"""
        result = get_java_function_list(code)
        names = [f.name for f in result]
        self.assertEqual(2, len(result))
        self.assertIn("(anonymous)::customSize", names)
        self.assertIn("T::realOuter", names)

    def test_wildcard_generic_anonymous_class(self):
        code = """
class T {
    void m() {
        Comparator<? super String> c = new Comparator<? super String>() {
            public int compare(String a, String b) { return 0; }
        };
    }
}
"""
        result = get_java_function_list(code)
        names = [f.name for f in result]
        self.assertIn("T::m", names)
        self.assertIn("(anonymous)::compare", names)

    def test_qualified_type_anonymous_class(self):
        code = """
class T {
    private java.util.Map<String, String> m = new java.util.HashMap<String, String>() {
        public int customSize() { return size(); }
    };
    void realOuter() {}
}
"""
        result = get_java_function_list(code)
        names = [f.name for f in result]
        self.assertEqual(2, len(result))
        self.assertNotIn("T::HashMap<String,String>", names)
        self.assertIn("(anonymous)::customSize", names)
        self.assertIn("T::realOuter", names)

    def test_function_with_decorator(self):
        result = get_java_function_list("@abc() void fun() throws e1, e2{}")
        self.assertEqual(1, len(result))

    def test_transactional_rollback_for_annotation(self):
        """@Transactional(rollbackFor = Exception.class) must not parse inner names as methods."""
        code = """
public class LizardTest {
    @Transactional(rollbackFor = Exception.class)
    public void test1() {
        List<String> list = new ArrayList<>();
        if (CollectionUtils.isNotEmpty(list)) {
            list.add("test");
        }
        for (String str : list) {
            System.out.println(str);
        }
    }
}
"""
        result = get_java_function_list(code)
        self.assertEqual(1, len(result))
        self.assertEqual("LizardTest::test1", result[0].name)
        self.assertEqual(3, result[0].cyclomatic_complexity)

    def test_class_with_decorator(self):
        result = get_java_function_list("@abc() class funxx{ }")
        self.assertEqual(0, len(result))

    def test_class_with_decorator_that_has_namespace(self):
        result = get_java_function_list("@a.b() class funxx{ }")
        self.assertEqual(0, len(result))

    def test_class_with_annotation_arguments_after_another_annotation(self):
        result = get_java_function_list("@A @B(1) class X { int f() { return 1; } }")
        self.assertEqual(["X::f"], [f.name for f in result])

    def test_jpa_entity_with_table_annotation(self):
        code = """
@Entity
@Table(name = "vets")
public class Vet extends Person {
    @ManyToMany(fetch = FetchType.EAGER)
    private Set<Specialty> specialties;

    protected Set<Specialty> getSpecialtiesInternal() {
        if (this.specialties == null) {
            this.specialties = new HashSet<>();
        }
        return this.specialties;
    }

    public int getNrOfSpecialties() {
        return getSpecialtiesInternal().size();
    }
}
"""
        result = get_java_function_list(code)
        self.assertEqual(
            ["Vet::getSpecialtiesInternal", "Vet::getNrOfSpecialties"],
            [f.name for f in result])
        self.assertEqual(2, result[0].cyclomatic_complexity)

    def test_spring_controller_with_request_mapping(self):
        result = get_java_function_list("""
@RestController @RequestMapping("/x") class A {
    @GetMapping String f() { return "a"; }
}
""")
        self.assertEqual(["A::f"], [f.name for f in result])

    def test_class_annotations_that_already_worked(self):
        for annotations in ('@Table(name = "v")', '@Table', '@A @B',
                            '@A(1) @B', '@A(1) @B(2)'):
            with self.subTest(annotations=annotations):
                result = get_java_function_list(
                    annotations + " class X { int f() { return 1; } }")
                self.assertEqual(["X::f"], [f.name for f in result])

    def test_record_with_annotation_arguments(self):
        for annotations in ('@A', '@A(1)', '@A @B(1)', '@A(1) @B'):
            with self.subTest(annotations=annotations):
                result = get_java_function_list(
                    annotations + " record R(int x) { int f() { return x; } }")
                self.assertEqual(["R::f"], [f.name for f in result])

    def test_annotated_members_named_record(self):
        result = get_java_function_list("""
@A @B(1) class X {
    @Nullable String record;
    @Override public String record() { return record; }
}
""")
        self.assertEqual(["X::record"], [f.name for f in result])

    def test_annotation_with_arguments_inside_method_body(self):
        result = get_java_function_list("""
class A {
    void f() {
        @SuppressWarnings("unchecked") List<String> x = (List<String>) o;
    }
    void g() {}
}
""")
        self.assertEqual(["A::f", "A::g"], [f.name for f in result])

    def test_annotation_in_anonymous_class_is_not_counted_twice(self):
        result = get_java_function_list("""
class A {
    Object f() { return new B() { @Override public int g() { return 1; } }; }
}
""")
        self.assertEqual(["(anonymous)::g", "A::f"], [f.name for f in result])
        self.assertEqual(16, result[1].token_count)

    def test_method_call_in_ternary_field_preserves_constructor(self):
        result = get_java_function_list("""class OptionalCache {
    private final String cache = Boolean.getBoolean("cache") ? load() : null;

    OptionalCache() {}
    private String load() { return "default"; }
}
""")
        self.assertEqual([('OptionalCache::OptionalCache', 4, 4), ('OptionalCache::load', 5, 5)],
                         [(function.name, function.start_line, function.end_line)
                          for function in result])

    def test_ternary_field_expressions_preserve_constructor_range(self):
        cases = (
            ('int', 'compute()'),
            ('int', 'Value.DEFAULT'),
            ('int', 'values[0]'),
            ('int', 'left + right'),
            ('int', 'java.util.List.of(1).size()'),
            ('int', 'alternate ? 2 : 3'),
            ('Runnable', '() -> { if (alternate) run(); }'),
        )
        for field_type, fallback in cases:
            with self.subTest(fallback=fallback):
                code = f'''class Cache {{
    {field_type} value = enabled ? load() : {fallback};
    Cache() {{ if (enabled) run(); }}
}}
'''

                functions = get_java_function_list(code)

                self.assertEqual(
                    [('Cache::Cache', 3, 3, 2)],
                    [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity)
                     for f in functions])

    def test_negative_ternary_fallback_preserves_constructor(self):
        for fallback in ('-1', '-.5'):
            with self.subTest(fallback=fallback):
                result = get_java_function_list(f'''class ScreenConfig {{
    private final double scale = Boolean.getBoolean("uiScale") ? readScale() : {fallback};

    ScreenConfig() {{}}
    private double readScale() {{ return 2; }}
}}
''')
                self.assertEqual(
                    [('ScreenConfig::ScreenConfig', 4, 4), ('ScreenConfig::readScale', 5, 5)],
                    [(function.name, function.start_line, function.end_line) for function in result])

    def test_method_call_in_anonymous_ternary_field_preserves_method(self):
        result = get_java_function_list("""class EscaperFactory {
    interface Escaper { char[] escapeUnsafe(char c); }

    Escaper build(String replacement) {
        return new Escaper() {
            final char[] replacementChars =
                replacement != null ? replacement.toCharArray() : null;

            @Override
            public char[] escapeUnsafe(char c) {
                return replacementChars;
            }
        };
    }
}
""")
        self.assertEqual([('(anonymous)::escapeUnsafe', 10, 12), ('EscaperFactory::build', 4, 14)],
                         [(function.name, function.start_line, function.end_line)
                          for function in result])

    def test_ternary_field_before_closing_brace_preserves_outer_member(self):
        result = get_java_function_list("""class CacheConfig {
    class Entry {
        int limit = Boolean.getBoolean("cache") ? capacity() : 1;
    }

    int capacity() {
        return 4;
    }
}
""")
        self.assertEqual([('CacheConfig::capacity', 6, 8)],
                         [(function.name, function.start_line, function.end_line)
                          for function in result])

    def test_ternary_text_block_preserves_nested_members(self):
        result = get_java_function_list('''class TokenConfig {
    class Nested {
        String tokens = """
            " int size = ready ? capacity() : null; } void ghost() {} "
            """;

        Nested() {}
        void member() {}
    }

    void outer() {}
}
''')
        self.assertEqual(['Nested::Nested', 'Nested::member', 'TokenConfig::outer'],
                         [function.name for function in result])

    def test_record_with_explicit_constructor(self):
        result = get_java_function_list("""
record R(int x, int y) {
    R(int x) { this(x, 0); }
    int f() { return x; }
}
""")
        self.assertEqual(["R::R", "R::f"], [f.name for f in result])

    def test_annotation_type_element_default_is_not_a_method(self):
        result = get_java_function_list("""
@interface M {
    String value() default "m";
    int[] nums() default {1, 2};
}
class A { void f() {} }
""")
        self.assertEqual(["A::f"], [f.name for f in result])

    def test_enum_constants_with_arguments_and_bodies(self):
        result = get_java_function_list("""
enum Op {
    PLUS("+") { int apply(int a, int b) { return a + b; } },
    @Deprecated MINUS("-") { int apply(int a, int b) { return a - b; } },
    TIMES(new Helper() { void help() {} }) { int apply(int a, int b) { return a * b; } };
    Op(String s) {}
    Op(Helper h) {}
}
""")
        self.assertEqual(
            ["Op::apply", "Op::apply", "(anonymous)::help", "Op::apply", "Op::Op", "Op::Op"],
            [f.name for f in result])

    def test_local_class_fields_preserve_the_enclosing_method(self):
        result = get_java_function_list("""class Registry {
    void configure(boolean enabled) {
        class Target {
            Runnable action;
            void clear() { action = null; }
            int retries;
        }
        Target target = new Target();
        if (enabled) {
            target.clear();
        }
    }
    void reset() {}
}
""")
        self.assertEqual(
            [('Target::clear', 5, 5, 1), ('Registry::configure', 2, 12, 2),
             ('Registry::reset', 13, 13, 1)],
            [(function.name, function.start_line, function.end_line, function.cyclomatic_complexity)
             for function in result])

    def test_anonymous_class_field_preserves_the_enclosing_method(self):
        result = get_java_function_list("""class Registry {
    Object configure() {
        return new Object() {
            String label = "entry";
        };
    }
}
""")
        self.assertEqual([('Registry::configure', 2, 6)],
                         [(function.name, function.start_line, function.end_line)
                          for function in result])

    def test_local_record_in_method_body(self):
        result = get_java_function_list("""
class A {
    void f() {
        record P(int a) { int sum() { return a; } }
        int record = 1;
        record++;
    }
    void g() {}
}
""")
        self.assertEqual(["P::sum", "A::f", "A::g"], [f.name for f in result])

    def test_methods_after_nested_type_belong_to_outer_class(self):
        result = get_java_function_list("""
class A {
    @Nested class B { void f() {} }
    void g() {}
    record R(int x) { void r() {} }
    void R() {}
}
""")
        self.assertEqual(["B::f", "A::g", "R::r", "A::R"], [f.name for f in result])

    def test_local_method_signatures_include_each_enclosing_class_once(self):
        result = get_java_function_list("""class Report {
    Runnable printLater() {
        class Printer implements Runnable {
            public void run() {
                class Sink { void flush() {} }
                new Sink().flush();
            }
        }
        return new Printer();
    }
}
""")
        self.assertEqual(
            [('Sink::flush', 'Report::printLater.Printer::run.Sink::flush()'),
             ('Printer::run', 'Report::printLater.Printer::run()'),
             ('Report::printLater', 'Report::printLater()')],
            [(function.name, function.long_name) for function in result])

    def test_interface_methods_with_bodies(self):
        result = get_java_function_list("""
interface I {
    default int a() { return 1; }
    int b();
    static I of() { return null; }
}
""")
        self.assertEqual(["I::a", "I::of"], [f.name for f in result])

    def test_class_name_with_extends(self):
        result = get_java_function_list("class A extends B { void f(){}}")
        self.assertEqual('A::f', result[0].name)

    def test_class_name_with_interface(self):
        result = get_java_function_list("class A implements B { void f(){}}")
        self.assertEqual('A::f', result[0].name)

    def test_operator_as_an_overloaded_identifier(self):
        """it turns out you can overload the operator keyword"""
        result = get_java_function_list("""
            package operator; class A { void f(){}}
        """)
        self.assertEqual("A::f", result[0].name)

    def test_abstract_function_without_body_following_method(self):
        result = get_java_function_list("abstract void fun(); void fun1(){}")
        self.assertEqual("fun1", result[0].name)
        self.assertEqual(1, len(result))

    def test_abstract_function_without_body_with_throws_following_method(self):
        result = get_java_function_list("abstract void fun() throws e; void fun2(){}")
        self.assertEqual("fun2", result[0].name)
        self.assertEqual(1, len(result))

    def test_generic_type_with_extends(self):
        result = get_java_function_list("class B<T extends C> {void fun(T t) {}}")
        # actual "B<T::fun"
        self.assertEqual("B::fun", result[0].name)

    def test_generic_type_with_question_mark(self):
        result = get_java_function_list("void A(){ List<? extends x> list;}}")
        self.assertEqual(1, len(result))
        self.assertEqual("A", result[0].name)
        self.assertEqual(1, result[0].cyclomatic_complexity)

    def test_ternary_between_comparisons_counts(self):
        result = get_java_function_list(
            "int f(int a, int b, int c, int d) { return a < b ? c > d ? 1 : 2 : 3; }")
        self.assertEqual(3, result[0].cyclomatic_complexity)

    def test_wildcards_and_ternary_in_one_function(self):
        result = get_java_function_list(
            "int f(Map<String, ? super Integer> m, List<?> l) { return m.size() < l.size() ? 1 : 0; }")
        self.assertEqual(2, result[0].cyclomatic_complexity)
        self.assertEqual(2, result[0].parameter_count)

    def test_nested_wildcards_add_no_condition(self):
        code = """
class A {
  int f(List<? extends Class<?>> xs, Map<String, List<?>> m) {
    Map<String, ? extends List<?>> y = null;
    AtomicReference<Flow.Subscriber<? super List<ByteBuffer>>> s = null;
    return 1;
  }
}
"""
        function = FileAnalyzer(get_extensions(['nd'])).analyze_source_code(
            "a.java", code).function_list[0]
        self.assertEqual(1, function.cyclomatic_complexity)
        self.assertEqual(0, function.max_nesting_depth)
        self.assertEqual(2, function.parameter_count)

    def test_annotated_and_array_wildcards_add_no_condition(self):
        result = get_java_function_list("""
class A {
  void f(Map<String, ? extends @Nullable Object> vars, List<? extends Object[]> rows) {
    Map<Class<? extends @NonNull B>, B> copy = null;
  }
}
""")
        self.assertEqual(1, result[0].cyclomatic_complexity)

    def test_ternary_next_to_nested_wildcards_counts(self):
        result = get_java_function_list("""
class A {
  Object f(boolean c, int a, int b) {
    Map<String, ? extends List<?>> m = c ? Map.<String, List<?>>of() : null;
    return (a < b) ? List.<String>of() : new ArrayList<String>();
  }
}
""")
        self.assertEqual(3, result[0].cyclomatic_complexity)

    def test_many_annotated_type_arguments_no_freeze(self):
        """Annotated type arguments that end in a type the rule does not read must not backtrack for long."""
        for argument in ("@A X, ", "@AX.Y, "):
            code = "void test() { Box<?, " + argument * 40 + "X$Y> x = null; }"
            result = get_java_function_list(code)
            self.assertEqual(1, len(result))
            self.assertEqual("test", result[0].name)

    def test_many_question_marks_after_less_than_no_freeze(self):
        """Multiple ? after < must not cause catastrophic backtracking."""
        code = """
public void test() {
    List<String> list = new ArrayList<>();
    boolean b = list.size() < 10;
    String str = "?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?";
}
"""
        result = get_java_function_list(code)
        self.assertEqual(1, len(result))
        self.assertEqual("test", result[0].name)

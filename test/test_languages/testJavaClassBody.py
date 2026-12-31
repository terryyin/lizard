import unittest
from .java_helpers import get_java_function_list


class TestJavaClassBody(unittest.TestCase):

    def test_field_class_literal_does_not_break_catch(self):
        """Foo.class in a field initializer must not let 'catch' be parsed as a method."""
        code = """
public class A {
    private String x = A.class.getName();
    public void m() {
        try {} catch (Exception e) {}
    }
}
"""
        result = get_java_function_list(code)
        self.assertEqual(1, len(result))
        self.assertEqual("A::m", result[0].name)

    def test_static_initializer_block_control_structures(self):
        """static { ... } inside a class must not treat if/while/for/switch as methods."""
        code = """
public class A {
    static {
        if (true) {}
        while (false) {}
        for (int i = 0; i < 1; i++) {}
        switch (0) {}
    }
    void m() {}
}
"""
        result = get_java_function_list(code)
        self.assertEqual(1, len(result))
        self.assertEqual("A::m", result[0].name)

    def test_double_brace_anonymous_initializer(self):
        """new Type() {{ ... }} instance initializer must not add spurious methods."""
        code = """
import java.util.*;
public class A {
    Map<String, String> abc(String key) {
        if (key != null) {
            return new HashMap() {
                {
                    put("res_code", "1");
                }
            };
        }
        return null;
    }
}
"""
        result = get_java_function_list(code)
        self.assertEqual(1, len(result))
        self.assertEqual("A::abc", result[0].name)

    def test_static_block_after_field_with_brace_initializer(self):
        """static {...} after a field with `= {};` must not leak as a method."""
        code = """
public class LizardTest {
    private String[] unixCmd = {};
    static {
        if (true) {
        }
    }
    public void test1() {}
}
"""
        result = get_java_function_list(code)
        self.assertEqual(1, len(result))
        self.assertEqual("LizardTest::test1", result[0].name)

    def test_record_as_field_name_followed_by_annotated_method(self):
        """A field named `record` must not swallow the following method."""
        code = """
public class LizardTest {
    private String record;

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

    def test_method_named_record(self):
        """A method named `record` must be detected correctly."""
        code = """
public class LizardTest {
    private String record(String name) {
        if (name.equals("a")) {
        }
        for (int i = 0; i < 10; i++) {
        }
        return "";
    }
}
"""
        result = get_java_function_list(code)
        self.assertEqual(1, len(result))
        self.assertEqual("LizardTest::record", result[0].name)
        self.assertEqual(3, result[0].cyclomatic_complexity)

    def test_static_block_record_field_and_annotated_methods(self):
        """Static block + record field/method + annotation must report exactly two methods."""
        code = """
public class LizardTest {
    private String[] unixCmd = {};
    static {
        if (true) {
        }
    }

    private String record;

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

    private String record(String name) {
        if (name.equals("a")) {

        }
        for (int i = 0; i < 10; i++) {

        }
        return "";
    }
}
"""
        result = get_java_function_list(code)
        names = sorted(f.name for f in result)
        self.assertEqual(["LizardTest::record", "LizardTest::test1"], names)

    def test_record_as_variable_name(self):
        """'record' as a variable name should not be treated as the record keyword."""
        code = """
public class Example {
    public void process() {
        String record = "test";
        System.out.println(record);
    }
    
    public void anotherMethod() {
        System.out.println("hello");
    }
}
"""
        result = get_java_function_list(code)
        self.assertEqual(2, len(result))
        self.assertEqual("Example::process", result[0].name)
        self.assertEqual("Example::anotherMethod", result[1].name)

    def test_statement_keywords_in_static_block_are_not_methods(self):
        """Control / statement keywords in a static block must not be reported as methods."""
        for code in (
            "static { if(){}; catch(){} }",
            "static { if (x) { } }",
            "static { while (x) { } }",
            "static { for (int i = 0; i < 1; i++) { } }",
            "static { switch (x) { } }",
            "static { synchronized (lock) { } }",
            "static { try { } catch (Exception e) { } }",
        ):
            self.assertEqual([], get_java_function_list(code), code)


class TestJavaFieldInitializers(unittest.TestCase):

    def test_comparison_or_shift_in_a_field_keeps_the_next_methods(self):
        for field in (
            "static final boolean SCALE_TEXTURE = Build.VERSION.SDK_INT < 18;",
            "static final boolean SMALL = (WIDTH < LIMIT);",
            "static final boolean SMALL = WIDTH < LIMIT, FLAT = HEIGHT < LIMIT;",
            "static final int SLASH_AND_SPACE = (SLASH << 8) | SPACE;",
            "static final int MASK = READ << 3 | WRITE << 4;",
            "static final int STEP = WIDTH < LIMIT ? 1 : 2;",
            "static final int[] MASKS = { READ << 1, WRITE << 2 };",
            "Predicate<Item> cheap = item -> item.price < LIMIT;",
            "Predicate<Item> cheap = item -> { if (item.price < LIMIT) { log(item); } return item.price < MIN; };",
        ):
            with self.subTest(field=field):
                self.assertEqual(
                    [("Texture::Texture", 3, 3, 1, ["source"]),
                     ("Texture::layers", 4, 4, 2, ["byName"])],
                    self.methods_after(field))

    def test_anonymous_class_after_a_comparison_keeps_its_methods(self):
        methods = self.methods_after(
            "Runnable redraw = SDK < 18 ? new Runnable() { public void run() { draw(); } } : null;")
        self.assertEqual(
            [("(anonymous)::run", 2), ("Texture::Texture", 3), ("Texture::layers", 4)],
            [method[:2] for method in methods])

    def test_comparison_in_a_local_class_field_stays_in_the_method(self):
        result = get_java_function_list("""class Texture {
    int area(int width) {
        class Row {
            boolean small = WIDTH < LIMIT;
            int size() { return 1; }
        }
        return width;
    }
}""")
        self.assertEqual(
            [("Row::size", 5, 5), ("Texture::area", 2, 8)],
            [(f.name, f.start_line, f.end_line) for f in result])

    def test_type_arguments_keep_the_next_methods(self):
        for field in (
            "Map<String, List<Layer>> layers = new HashMap<String, List<Layer>>();",
            "List<String> names = List.<String>of();",
            "Map<@NonNull String, List<@Size(max = 3) Layer>[]> layers;",
            "Outer<String>.Inner<Layer> inner = create();",
            "Supplier<List<String>> names = ArrayList<String>::new;",
        ):
            with self.subTest(field=field):
                self.assertEqual(
                    [("Texture::Texture", 3, 3, 1, ["source"]),
                     ("Texture::layers", 4, 4, 2, ["byName"])],
                    self.methods_after(field))

    def test_call_in_a_field_keeps_the_next_methods(self):
        for field in (
            "int high = Math.min(pixel >> 8, 255);",
            "int high = pixel < 0 ? 0 : Math.min(pixel >> 8, 255);",
            "int high = Math.abs(pixel << 1) >>> 2;",
            "boolean empty = Boolean.valueOf(new File(\"log\").length() <= 0);",
            "int seed = Math.abs(new Random().nextInt() << 1);",
            "boolean empty = new Layer(1).size < LIMIT;",
            "int mask = ~(READ | WRITE);",
            "int mask = 1 + flags(~ (READ | WRITE));",
            "boolean cheap = items.stream().anyMatch(item -> item.price < LIMIT);",
        ):
            with self.subTest(field=field):
                self.assertEqual(
                    [("Texture::Texture", 3, 3, 1, ["source"]),
                     ("Texture::layers", 4, 4, 2, ["byName"])],
                    self.methods_after(field))

    def test_constructor_reference_in_a_field_keeps_the_next_methods(self):
        for field in (
            "IntFunction<String[]> names = String[]::new;",
            "Supplier<List<String>> names = ArrayList<@Size(1) String>::new;",
            "Function<Integer, Layer> layer = Objects.requireNonNull(Layer::<Integer>new);",
            "Function<Integer, Layer> layer = check(Layer::<Map<String, List<Integer>>>new);",
            "Supplier<List<String>> names = Collections::<@Size(1 << 8) String>emptyList;",
            "Layer layer = new Box<@Size(1 << 8) Layer>(1).layer;",
        ):
            with self.subTest(field=field):
                self.assertEqual(
                    [("Texture::Texture", 3, 3, 1, ["source"]),
                     ("Texture::layers", 4, 4, 2, ["byName"])],
                    self.methods_after(field))

    def test_anonymous_class_inside_a_field_expression_owns_its_methods(self):
        for field in (
            "boolean small = SIZE < new Object() { int size() { return 1; } }.size();",
            "Thread redraw = start(new Runnable() { public void run() { draw(); } });",
            "Runnable redraw = new $Redraw() { public void run() { draw(); } };",
            "Runnable redraw = new \\u0052edraw() { public void run() { draw(); } };",
            "Runnable redraw = new \u20acRedraw() { public void run() { draw(); } };",
            "Runnable redraw = new @Fast \u20acRedraw() { public void run() { draw(); } };",
            "Runnable redraw = new @Tag(1) Runnable() { public void run() { draw(); } };",
            "Runnable redraw = new view.@Tag(READ << 1) @Fast Redraw<Layer>() { public void run() { draw(); } };",
        ):
            with self.subTest(field=field):
                methods = self.methods_after(field)
                self.assertEqual([2, 3, 4], [method[1] for method in methods])
                self.assertTrue(methods[0][0].startswith("(anonymous)::"), methods[0])

    def test_comparison_after_a_constructor_call_in_a_method_keeps_the_next_methods(self):
        result = get_java_function_list("""class Texture {
    boolean empty() {
        return new File("log").length() <= 0;
    }
    int width(int scale) { return scale; }
}""")
        self.assertEqual(
            [("Texture::empty", 2, 4, []), ("Texture::width", 5, 5, ["scale"])],
            [(f.name, f.start_line, f.end_line, f.parameters) for f in result])

    def test_annotated_anonymous_class_in_a_method_owns_its_decisions(self):
        result = get_java_function_list("""class Texture {
    void redraw() {
        post(new @Tag(1) Runnable() {
            public void run() { if (visible) { draw(); } }
        });
    }
}""")
        self.assertEqual(
            [("(anonymous)::run", 4, 2), ("Texture::redraw", 2, 1)],
            [(f.name, f.start_line, f.cyclomatic_complexity) for f in result])

    def test_type_in_a_field_lambda_owns_its_methods(self):
        methods = self.methods_after(
            "Runnable redraw = () -> { class Pen { void draw() { } } new Pen().draw(); };")
        self.assertEqual(
            [("Pen::draw", 2), ("Texture::Texture", 3), ("Texture::layers", 4)],
            [method[:2] for method in methods])

    def test_expression_in_an_enum_constant_argument_keeps_the_next_methods(self):
        for argument in (
            "Flags.READ << 3",
            "SIZE < LIMIT, String[]::new",
            "sizes -> { for (int i = 0; i < sizes.length; i++) { add(sizes[i]); } }",
            "new Pen() { boolean thin = WIDTH < LIMIT; }",
        ):
            with self.subTest(argument=argument):
                result = get_java_function_list(f"""enum Channel {{
    RED({argument}) {{ int width(int scale) {{ return 2; }} }}, BLUE;
    int width(int scale) {{ return 1; }}
}}""")
                self.assertEqual(
                    [("Channel::width", 2, ["scale"]), ("Channel::width", 3, ["scale"])],
                    [(f.name, f.start_line, f.parameters) for f in result])

    def test_assignment_in_an_enum_constant_argument_keeps_the_next_methods(self):
        result = get_java_function_list("""enum Channel {
    RED(pixel -> last = pixel);
    static int last;
    int offset(int size) { return size; }
    int width() { return 1; }
}""")
        self.assertEqual(
            [("Channel::offset", 4), ("Channel::width", 5)],
            [(f.name, f.start_line) for f in result])

    def test_field_initializer_in_an_enum_constant_keeps_the_next_methods(self):
        result = get_java_function_list("""enum Channel {
    RED(1 << 3) {
        final int mask = SIZE << 2;
        int shift() { return mask; }
    },
    BLUE(Channel.SIZE << 4);
    static final int SIZE = 1;
    final int offset = SIZE < 8 ? 1 : 2;
    Channel(int bits) { }
    int shift() { return 0; }
}""")
        self.assertEqual(
            [("Channel::shift", 4), ("Channel::Channel", 9), ("Channel::shift", 10)],
            [(f.name, f.start_line) for f in result])

    def test_name_with_a_keyword_next_to_a_currency_sign_keeps_the_next_methods(self):
        for field in (
            "boolean small = $new < 2;",
            "boolean small = this.old$new < 2;",
            "boolean small = \u20acnew < 2;",
            "int size = old$class + 1;",
            "int size = old\u20acenum;",
            "Object layer = old$interface;",
            "Object layer = layers[new$];",
            "int size = -class$;",
            "Class<?> layer = class$(\"Layer\");",
            "int size = enum\u20ac + old$new$size;",
            "Runnable redraw = () -> { Layer$record layer = null; record$Row row = null; };",
            "boolean small = old\ufeffnew < 2;",
            "boolean small = old\x01new < 2;",
            "boolean small = old\x85new < 2;",
            r"Object layer = layers[new\u0078];",
            r"boolean named = record inst\u0061nceof String;",
            r"boolean named = check((Object) record inst\u0061nceof String);",
            r"boolean named = check((Object) record\u0020instanceof String);",
            r"int size = new Object[] { record\u002c 2 }.length;",
            "Consumer<String> check = record -> { int size; record.trim(); };",
            "boolean small = old" + "\u200b" * 64 + "new < 2;",
            "boolean small = $new < old" + "\u200b" * 64 + ";",
            # Python 3.8 doesn't know these characters.
            "boolean small = old\u20c0new < 2;",
            "boolean small = old\ua7c0new < 2;",
            "Runnable redraw = () -> { Layer$class layer = null; };",
        ):
            with self.subTest(field=field):
                self.assertEqual(
                    [("Texture::Texture", 3, 3, 1, ["source"]),
                     ("Texture::layers", 4, 4, 2, ["byName"])],
                    self.methods_after(field))

    def test_name_with_a_keyword_next_to_a_currency_sign_in_a_method_keeps_the_next_methods(self):
        for name in ("old$new", "new$", "old$class", "class$"):
            with self.subTest(name=name):
                result = get_java_function_list(f"""class Texture {{
    boolean small() {{ return {name} < 2; }}
    int width(int scale) {{ return scale; }}
}}""")
                self.assertEqual(
                    [("Texture::small", 2), ("Texture::width", 3)],
                    [(f.name, f.start_line) for f in result])

    def test_name_with_a_keyword_next_to_a_currency_sign_is_one_name(self):
        for name in ("$new", "old$new", "new$", "$class", "class$", "\u20acrecord", "$new$size"):
            with self.subTest(name=name):
                self.assertEqual(
                    [(f"Texture::{name}", 2, 1, ["scale"]), ("Texture::height", 3, 1, [])],
                    self.methods_in(f"int {name}(int scale) {{ return {name}; }}"))
                result = get_java_function_list(f"class {name} {{ {name}() {{ }} int size() {{ return 1; }} }}")
                self.assertEqual([f"{name}::{name}", f"{name}::size"], [f.name for f in result])

    def test_ignored_character_next_to_new_keeps_the_anonymous_class(self):
        long_escaped_space = "\\" + "u" * 60 + "0020"
        for start in ("Runnable redraw = new\u200b", "Runnable redraw = new\u00ad",
                      # Python 3.8 doesn't know this character.
                      "Runnable redraw = new\u0890",
                      r"Runnable redraw = new\u200b", r"Runnable redraw = new\ud804\udcbd",
                      r"String name = \u0022\u0022; Runnable redraw =" + long_escaped_space + "new"):
            with self.subTest(start=start):
                self.assertEqual(
                    [("(anonymous)::run", 2), ("Texture::Texture", 3), ("Texture::layers", 4)],
                    [method[:2] for method in self.methods_after(
                        f"{start} Runnable() {{ public void run() {{ draw(); }} }};")])

    def test_pattern_variable_named_record_in_a_field_keeps_the_next_methods(self):
        for label in ("case String record when !record.isEmpty()", "case String record when (record.isEmpty())",
                      "case String record when (small) && (~(size) < 2)", "case @Tag({1}) String record when true",
                      r"case String record wh\u0065n small", r"case String record w\u0068\u0065n (small)",
                      "case String record wh\u200ben small", r"case String record when\u0020small",
                      r"case String record when\u0021small",
                      r"cas\u0065 @Tag(true ? 1 : 0) String record when small"):
            with self.subTest(label=label):
                self.assertEqual(
                    [("Texture::Texture", 3, 3, 1, ["source"]),
                     ("Texture::layers", 4, 4, 2, ["byName"])],
                    self.methods_after(
                        f"int size = switch (name) {{ {label} -> 0; default -> 1; }};"))

    def test_pattern_variable_named_record_in_a_method_keeps_the_anonymous_class(self):
        result = get_java_function_list("""class A {
            Object f(Object o) {
                switch (o) {
                    case String record when record.isEmpty() -> { return new Box(1) { int g() { return 1; } }; }
                    default -> { }
                }
            }
        }""")
        self.assertEqual(["(anonymous)::g", "A::f"], [function.name for function in result])

    def test_local_type_after_a_case_in_a_field_owns_its_methods(self):
        for before in ("int old$case;", r"switch (1) { case 1 -\u003e {", "switch (1) { case 1:"):
            for local in ("class Pen", "enum Pen { RED;", "interface Pen", "record Pen()"):
                with self.subTest(before=before, local=local):
                    body = local if local.endswith(";") else local + " {"
                    closing = "}" * before.count("{")
                    self.assertEqual(
                        [("Pen::width", 2), ("Texture::Texture", 3), ("Texture::layers", 4)],
                        [method[:2] for method in self.methods_after(
                            f"Runnable redraw = () -> {{ {before} {body} "
                            f"public static int width() {{ return 1; }} }} {closing} }};")])

    def test_local_record_named_when_in_a_field_owns_its_methods(self):
        for record in ("record when(int hour)", "record when(@Tag({1}) int hour) implements Clock",
                       "record when<T>(T hour)", "record when$(int hour)", "@Tag record when(int hour)",
                       r"final record wh\u0065n$(int hour)", r"final record when\u003cT>(T hour)",
                       r"\u0040Tag record when(int hour)", r"fin\u0001al record when(int hour)",
                       r"final record when() impl\u0065ments Clock", r"final record when()\u0020"):
            with self.subTest(record=record):
                methods = self.methods_after(
                    f"Runnable redraw = () -> {{ {record} {{ int next() {{ return 1; }} }} }};")
                self.assertEqual(
                    [("when::next", 2), ("Texture::Texture", 3), ("Texture::layers", 4)],
                    [method[:2] for method in methods])

    def test_local_record_with_an_escape_in_its_name_owns_its_methods(self):
        methods = self.methods_after(
            r"Runnable redraw = () -> { record w\u00e9\u0061(int hour) { int next() { return 1; } } };")
        self.assertEqual(
            [("w\u00e9a::next", 2), ("Texture::Texture", 3), ("Texture::layers", 4)],
            [method[:2] for method in methods])

    def test_guard_of_a_pattern_variable_named_record_keeps_its_anonymous_class(self):
        methods = self.methods_after(
            "int size = switch (name) { case String record when (new Check() { "
            "boolean run() { return true; } }.run()) -> 0; default -> 1; };")
        self.assertEqual(
            [("(anonymous)::run", 2), ("Texture::Texture", 3), ("Texture::layers", 4)],
            [method[:2] for method in methods])

    def test_local_record_after_a_final_in_a_field_owns_its_methods(self):
        for before in (r"switch (1) { case 1\u003a", "{ @old$case"):
            with self.subTest(before=before):
                methods = self.methods_after(
                    f"Runnable redraw = () -> {{ {before} final record Pen() {{ int width() {{ return 1; }} }} }} }};")
                self.assertEqual(
                    [("Pen::width", 2), ("Texture::Texture", 3), ("Texture::layers", 4)],
                    [method[:2] for method in methods])

    def test_type_after_an_annotation_that_ends_in_a_currency_sign_owns_its_methods(self):
        methods = self.methods_after(
            "Runnable redraw = () -> { @Fast$ class Pen { void draw() { } } new Pen().draw(); };")
        self.assertEqual(
            [("Pen::draw", 2), ("Texture::Texture", 3), ("Texture::layers", 4)],
            [method[:2] for method in methods])

    def test_escaped_separator_in_a_field_keeps_the_next_methods(self):
        for field in (
            r"int size = 1\u003b",
            r"int size = count(1)\uu003B",
            r"int size = 1\u003bint width = 2;",
            r"Object layer = new Layer()\u003b",
            r"Object layer = new Layer(1\u0029;",
            r"int size = (1\u0029;",
            r"int[] sizes = {1, 2\u007d;",
            r"int size = sizes[0\u005d;",
            r"int size = sizes\u005bnew$];",
            r"boolean small = \u0022wide\u0022.length() < width;",
        ):
            with self.subTest(field=field):
                self.assertEqual(
                    [("Texture::Texture", 3, 3, 1, ["source"]),
                     ("Texture::layers", 4, 4, 2, ["byName"])],
                    self.methods_after(field))

    def test_escaped_separator_in_a_text_block_does_not_end_the_field(self):
        methods = self.methods_after(r'''String mark = """
        \u003b void hidden() { } """ + ";\u003b" + ';'\u003b''')
        self.assertEqual(
            [("Texture::Texture", 4), ("Texture::layers", 5)], [method[:2] for method in methods])

    def test_escaped_separator_in_a_comment_or_literal_is_not_code(self):
        for text in (r"/\u002f \u007d", r"/\u002a \u007d */", r"char close = \u0027\u007d\u0027;"):
            with self.subTest(text=text):
                result = get_java_function_list(f"""class Texture {{
    int width(int scale) {{ {text}
        return scale < 1 ? 2 : 3; }}
    char open = \\u0027\\u007b\\u0027;
    int height() {{ return 1; }}
}}""")
                self.assertEqual(
                    [("Texture::width", 2, 3, 2), ("Texture::height", 5, 5, 1)],
                    [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity) for f in result])

    def test_anonymous_class_next_to_an_escaped_separator_owns_its_methods(self):
        for field in (
            r"Runnable redraw \u003d new Runnable() { public void run() { draw(); } };",
            r"Runnable redraw = new Runnable() \u007b public void run() { draw(); } };",
            r"Runnable redraw = new Runnable() { public void run() { draw(); } \u007d;",
        ):
            with self.subTest(field=field):
                self.assertEqual(
                    [("(anonymous)::run", 2), ("Texture::Texture", 3), ("Texture::layers", 4)],
                    [method[:2] for method in self.methods_after(field)])

    def test_escaped_parenthesis_after_enum_constant_arguments_keeps_the_next_methods(self):
        result = get_java_function_list(r"""enum Channel {
    RED(1\u0029, BLUE(2);
    int width(int scale) { return scale; }
}""")
        self.assertEqual([("Channel::width", 3)], [(f.name, f.start_line) for f in result])

    def test_escape_is_read_as_its_character_before_tokens_are_grouped(self):
        for method, expected in (
            (r"int width() { Class<\u003f> type = null; return 1; }", ("Texture::width", 2, 1, [])),
            (r"int width() { Map<K, \u003f extends V> map = null; return wide \u003f 1 : 2; }",
             ("Texture::width", 2, 2, [])),
            (r"int width() { return wide \u0026\u0026 tall ? 1 : 2; }", ("Texture::width", 2, 3, [])),
            (r"int \u0024width(int scale) { return scale; }", ("Texture::width", 2, 1, ["scale"])),
            (r"int \u20acwidth(int scale) { return scale; }", ("Texture::width", 2, 1, ["scale"])),
            (r"int width(int caf\u00e9) { return 1; }", ("Texture::width", 2, 1, ["caf\u00e9"])),
            (r"int width(int \ud835\udc65) { return 1; }", ("Texture::width", 2, 1, ["\U0001d465"])),
        ):
            with self.subTest(method=method):
                self.assertEqual(
                    [expected, ("Texture::height", 3, 1, [])], self.methods_in(method))

    def test_escaped_currency_sign_keeps_the_forgiveness_of_its_method(self):
        self.assertEqual(
            [("Texture::height", 3, 1, [])],
            self.methods_in(r"/* #lizard forgives */ int \u0024width(int scale) { return scale > 1 ? 2 : 3; }"))

    def test_escaped_ignored_character_at_the_end_of_a_name_belongs_to_the_name(self):
        for method in (
            r"int width\u200b(int scale) { return scale; }",
            r"int width\u0000(int scale) { return scale; }",
            r"int width\udb40\udc01(int scale) { return scale; }",
            r"int width(int scale\u200d) { return scale; }",
            r"int width(int scale\ufeff\u200d) { return scale; }",
            r"int width(int scale) { Object old = $\u0001new; return scale; }",
            "int width(int scale) { Object old = $\u0001new; return scale; }",
            r"int width(int scale) { /* *\u200b/ { */ return scale; }",
            r"""int width(int scale) { return "\u200b{".length(); }""",
        ):
            with self.subTest(method=method):
                self.assertEqual(
                    [("Texture::width", 2, 1, ["scale"]), ("Texture::height", 3, 1, [])],
                    self.methods_in(method))

    def test_ignored_character_before_the_next_name_or_parenthesis_belongs_to_the_name(self):
        for field, method in (
            ("int size = new Box() { boolean small\u200b() { return width < 1; } }.size();", "(anonymous)::small"),
            ("Runnable draw = () -> { record Pen(int size) { int draw\u007f\u200b () { return 1; } } };", "Pen::draw"),
            ("Runnable draw = () -> { @Fast\u00ad record Pen(int size) { int draw() { return 1; } } };", "Pen::draw"),
            ("Runnable draw = () -> { final\ufeff record Pen() { int draw() { return 1; } } };", "Pen::draw"),
        ):
            with self.subTest(field=field):
                self.assertEqual(
                    [(method, 2), ("Texture::Texture", 3), ("Texture::layers", 4)],
                    [found[:2] for found in self.methods_after(field)])

    def test_split_keyword_in_a_comment_does_not_change_other_names(self):
        for comment in ("", "/* $new */"):
            for method, expected in (
                ("int width(int cost\u200d) { return 1; }", ("Texture::width", 2, 1, [])),
                (r"int \u20acwidth(int scale) { return scale; }", ("Texture::width", 2, 1, ["scale"])),
            ):
                with self.subTest(comment=comment, method=method):
                    self.assertEqual(
                        [expected, ("Texture::height", 3, 1, [])], self.methods_in(f"{comment} {method}"))

    def test_escaped_line_end_adds_no_line(self):
        for method in (
            r"int width() { // half\u000a return 1; }",
            r"int width() { // half\u000d\u000a return 1; }",
            r"int width() { Map<K,\u000a?> map = null; return 1; }",
            r"int width() {\u000a\u000a return 1; }",
        ):
            with self.subTest(method=method):
                self.assertEqual(
                    [("Texture::width", 2, 1, []), ("Texture::height", 3, 1, [])], self.methods_in(method))

    @staticmethod
    def methods_in(method):
        result = get_java_function_list(f"class Texture {{\n    {method}\n    int height() {{ return 1; }}\n}}")
        return [(f.name, f.start_line, f.cyclomatic_complexity, f.parameters) for f in result]

    @staticmethod
    def methods_after(field):
        result = get_java_function_list(f"""class Texture {{
    {field}
    <T> Texture(T source) {{ }}
    <T> List<T> layers(Map<String, List<T>> byName) {{ return width < height ? wide : tall; }}
}}""")
        return [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity, f.parameters)
                for f in result]

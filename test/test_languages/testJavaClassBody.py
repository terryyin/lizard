import unittest
from lizard import FileInfoBuilder, get_extensions
from lizard_languages import JavaReader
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


class TestJavaComparisonInAField(unittest.TestCase):

    def test_comparison_or_shift_in_a_field_keeps_the_next_methods(self):
        for field in (
            "static final boolean SCALE_TEXTURE = Build.VERSION.SDK_INT < 18;",
            "static final int SLASH_AND_SPACE = (SLASH << 8) | SPACE;",
            "static final boolean SMALL = WIDTH < LIMIT, FLAT = HEIGHT < LIMIT;",
            "static final int[] MASKS = { READ << 1, WRITE << 2 };",
            "boolean small = LIMIT < name.indexOf('@');",
            "boolean small = WIDTH < new int[] { 1, 2 }.length;",
            "boolean small = WIDTH < new int[(COUNT >> 1) << 1].length;",
            "boolean small = WIDTH < new$ && (COUNT >> 1) < LIMIT;",
            "boolean small = WIDTH < COUNT && size$new($new) > 1;",
            "boolean small = WIDTH < Math.min(1 << 4, Math.abs(COUNT >>> 1));",
            "int red = Math.min(COLOR >> 16, 255); List<String> names; int green = Math.min(COLOR >> 8, 255);",
            "boolean ready = WIDTH < LIMIT && layers instanceof ArrayList<T$class> && layers.size() > 0;",
            "Box<old$new> box; boolean small = WIDTH < LIMIT;",
            "Box<old$class @Tag []> box; boolean small = WIDTH < LIMIT;",
            "boolean small = WIDTH < new$ << (COUNT >> 1) && (HEIGHT >> 1) < LIMIT;",
            "Predicate<Item> cheap = item -> { if (item.price < LIMIT) { log(item); } return true; };",
        ):
            with self.subTest(field=field):
                self.assertEqual(["Texture::Texture", "Texture::layers"], self.methods_after(field))

    def test_anonymous_class_after_a_comparison_owns_its_methods(self):
        for field in (
            "int size = WIDTH < new Box<String>(1) { int size() { return 1; } }.size() ? 1 : 2;",
            "int size = WIDTH < new $Box() { int size() { return 1; } }.size() ? 1 : 2;",
            "int size = WIDTH < LIMIT && HEIGHT < new Box() { int size() { return 1; } }.size() ? 1 : 2;",
            "Runnable draw = () -> { if (width < 1) { stop(); } }; Box box = new Box() { int size() { return 1; } };",
        ):
            with self.subTest(field=field):
                self.assertEqual(
                    ["(anonymous)::size", "Texture::Texture", "Texture::layers"], self.methods_after(field))

    def test_many_shifts_in_a_field_keep_the_next_method(self):
        mask = " | ".join(["READ << 1"] * 1000)
        result = get_java_function_list(f"class Texture {{ int mask = {mask}; Box<old$new> draw() {{ }} }}")
        self.assertEqual(["Texture::draw"], [f.name for f in result])

    def test_empty_token_after_a_comparison_keeps_the_next_method(self):
        reader = JavaReader(FileInfoBuilder("Texture.java"))
        tokens = reader.generate_tokens(
            "class Texture { boolean small = WIDTH < 1; void draw() { } }", "|(?=1)")
        for processor in get_extensions([]):
            tokens = processor(tokens, reader)
        list(reader(tokens, reader))
        self.assertEqual(["Texture::draw"], [f.name for f in reader.context.fileinfo.function_list])

    def test_comparisons_in_a_compact_constructor_keep_the_next_methods(self):
        result = get_java_function_list("""record Partition(int epoch, int retries) {
    Partition {
        if (epoch < 0) { throw new IllegalArgumentException(); }
        if (retries < LIMIT) { throw new IllegalArgumentException(); }
    }
    boolean failed() { return true; }
}""")
        self.assertEqual([("Partition::failed", 6)], [(f.name, f.start_line) for f in result])

    def test_comparison_in_an_anonymous_class_stays_in_the_method(self):
        result = get_java_function_list("""class Texture {
    void redraw() {
        post(new Task() { Runnable draw = () -> { if (width < 1) { draw(); } stop(); }; });
    }
    void clear() { post(new Task() { int[] masks = { READ << 1 }; }); }
    void fill() { post(new Task() { boolean small = WIDTH < new Box() { int[] sizes; }.size(); }); }
    void close() { }
}""")
        self.assertEqual(
            [("Texture::redraw", 2, 4, 2, 40), ("Texture::clear", 5, 5, 1, 27),
             ("Texture::fill", 6, 6, 1, 36), ("Texture::close", 7, 7, 1, 5)],
            [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity, f.token_count) for f in result])

    def test_type_arguments_in_a_member_are_not_a_comparison(self):
        for member in (
            'List<@Tags({"a"}) String> names() { return null; }',
            'List<\\u0040Tags({"a"}) String> names() { return null; }',
            "Map<String, old$new> names() { return null; }",
            "List<new$Name> names() { return null; }",
            "public <T$new extends old$new> List<T> names() { return null; }",
            "Map<old$new @Tag [], String> names() { return null; }",
        ):
            with self.subTest(member=member):
                result = get_java_function_list(
                    f"class Texture {{ void redraw() {{ post(new Task() {{ {member} }}); }} }}")
                self.assertEqual(
                    [("(anonymous)::names", 8), ("Texture::redraw", 16)],
                    [(f.name, f.token_count) for f in result])

    @staticmethod
    def methods_after(field):
        result = get_java_function_list(f"""class Texture {{
    {field}
    <T> Texture(T source) {{ }}
    <T> List<T> layers(Map<String, List<T>> byName) {{ return null; }}
}}""")
        return [f.name for f in result]

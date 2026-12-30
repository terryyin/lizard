import unittest
import pytest
from lizard import analyze_file
from lizard_core.file_info_builder import FileInfoBuilder
from unittest.mock import Mock, patch
from .testHelpers import get_cpp_function_list, get_cpp_fileinfo

class TestCommentOptions(unittest.TestCase):

    def test_function_with_comment_option_should_be_forgiven(self):
        function_list = get_cpp_function_list("void foo(){/* #lizard forgives*/}")
        self.assertEqual(0, len(function_list))

    def test_function_with_comment_option_before_it_should_be_forgiven(self):
        function_list = get_cpp_function_list("/* #lizard forgives*/void foo(){}")
        self.assertEqual(0, len(function_list))

    def test_function_after_comment_option_should_not_be_forgiven(self):
        function_list = get_cpp_function_list("/* #lizard forgives*/void foo(){}void bar(){}")
        self.assertEqual(1, len(function_list))

    def test_generated_code_should_be_ignored(self):
        function_list = get_cpp_function_list("/* GENERATED CODE */void foo(){}")
        self.assertEqual(0, len(function_list))

    def test_function_with_single_metric_forgiveness_is_stored(self):
        fileinfo = get_cpp_fileinfo("void foo(){/* #lizard forgives(length) */}")
        self.assertEqual(1, len(fileinfo.function_list))
        self.assertEqual({'length'}, fileinfo.function_list[0].forgiven_metrics)

    def test_function_with_multiple_metrics_forgiveness(self):
        fileinfo = get_cpp_fileinfo(
            "void foo(){/* #lizard forgives(length, parameter_count) */}")
        self.assertEqual(1, len(fileinfo.function_list))
        self.assertEqual(
            {'length', 'parameter_count'},
            fileinfo.function_list[0].forgiven_metrics)

    def test_function_with_forgives_without_parentheses_still_works(self):
        function_list = get_cpp_function_list("void foo(){/* #lizard forgives */}")
        self.assertEqual(0, len(function_list))


F_BODY = "{ if(a) return 1; return 2; }\n"
BODYLESS_DIRECTIVES = [
    ("Java", "A.java", "abstract class A {\n// #lizard forgives\n"
     "abstract int read();\nint f()" + F_BODY + "}", ["A::f"]),
    ("C++", "a.cpp", "class A {\n// #lizard forgives\n"
     "virtual int read() = 0;\nint f()" + F_BODY + "};", ["A::f"]),
    ("C++ trailing specifier", "a.cpp", "class A {\n// #lizard forgives\n"
     "int read() override;\nint f()" + F_BODY + "};", ["A::f"]),
    ("C++ pure trailing specifier", "a.cpp", "class A {\n// #lizard forgives\n"
     "virtual int read() const override = 0;\nint f()" + F_BODY + "};",
     ["A::f"]),
    ("C", "a.h", "// #lizard forgives\nint read(void);\nint f()" + F_BODY,
     ["f"]),
    ("C#", "A.cs", "abstract class A {\n// #lizard forgives\n"
     "public abstract int Read();\npublic int F()" + F_BODY + "}", ["A::F"]),
    ("C# constrained generic method", "Cache.cs", "abstract class Cache {\n"
     "// #lizard forgives\npublic abstract int Read<T>() where T : class;\n"
     "public int Live() { return 2; }\n}", ["Cache::Live"]),
    ("C# verbatim type parameter", "Cache.cs", "abstract class Cache {\n"
     "// #lizard forgives\npublic abstract int Read<T>() where @T : class;\n"
     "public int Live() { return 2; }\n}", ["Cache::Live"]),
    ("TypeScript", "a.ts", "abstract class A {\n// #lizard forgives\n"
     "abstract read(): number;\nf() { if (a) return 1; return 2; }\n}",
     ["f"]),
    ("TypeScript interface", "a.ts", "interface A {\n// #lizard forgives\n"
     "read(): number;\nread2: () => number;\n}\nfunction f()" + F_BODY,
     ["f"]),
    ("TypeScript object type alias", "a.ts", "type A = {\n"
     "// #lizard forgives\nread(): number;\n}\nfunction f()" + F_BODY,
     ["f"]),
    ("TypeScript declare function", "a.ts", "// #lizard forgives\n"
     "declare function read(): number;\nfunction f()" + F_BODY, ["f"]),
    ("Kotlin", "a.kt", "abstract class A {\n// #lizard forgives\n"
     "abstract fun read(): Int\n}\nfun f(): Int { if (a) return 1; return 2 }",
     ["f"]),
    ("Swift", "a.swift", "protocol P {\n// #lizard forgives\n"
     "func read() -> Int\n}\nfunc f() -> Int { if a { return 1 }; return 2 }",
     ["f"]),
    ("Scala", "a.scala", "trait A {\n// #lizard forgives\n"
     "def read(): Int\ndef f(): Int = { if (a) 1 else 2 }\n}", ["f"]),
    ("Scala bodyless def before closing brace", "a.scala",
     "trait A {\n// #lizard forgives\ndef read(): Int\n}\n"
     "def f(): Int = { if (a) 1 else 2 }", ["f"]),
    ("Scala parameterless bodyless def", "a.scala", "trait A {\n"
     "// #lizard forgives\ndef size: Int\ndef f(): Int = { if (a) 1 else 2 }\n}",
     ["f"]),
    ("Scala typeless abstract def", "a.scala", "trait A {\n"
     "// #lizard forgives\ndef size\ndef f(): Int = { if (a) 1 else 2 }\n}",
     ["f"]),
    ("Scala parameterless def before closing brace", "a.scala",
     "trait A {\n// #lizard forgives\ndef size: Int\n}\n"
     "def f(): Int = { if (a) 1 else 2 }", ["f"]),
    ("Scala parameterless def with a nested function", "a.scala",
     "object A {\n// #lizard forgives\n"
     "def handler = { def inner(): Int = { if (a) 1 else 2 } }\n}", ["inner"]),
    ("abandoned non-function", "a.cpp",
     "// #lizard forgives\nFoo x(a);\nint f()" + F_BODY, ["f"]),
]
FUNCTION_DIRECTIVES = [
    ("directive before a function", "a.cpp",
     "// #lizard forgives\nint f()" + F_BODY + "int g()" + F_BODY, ["g"]),
    ("C++ trailing specifier before a body", "a.cpp",
     "class A {\n// #lizard forgives\nint f() override " + F_BODY +
     "int g()" + F_BODY + "};", ["A::g"]),
    ("@Override method", "A.java", "class A {\n// #lizard forgives\n"
     "@Override\npublic int f()" + F_BODY + "}", []),
    ("Swift computed property accessor", "a.swift",
     "// #lizard forgives\nvar x: Int { get { if a { return 1 }; return 2 } }\n"
     "func f() -> Int { if a { return 1 }; return 2 }", ["f"]),
    ("Kotlin directive after a bodyless declaration", "a.kt",
     "abstract class A {\nabstract fun read(): Int\n// #lizard forgives\n"
     "fun f(): Int { if (a) return 1; return 2 }\nfun g(): Int { return 2 }\n}",
     ["g"]),
    ("Scala directive after a bodyless declaration", "a.scala",
     "trait A {\ndef read(): Int\n// #lizard forgives\n"
     "def f(): Int = { if (a) 1 else 2 }\ndef g(): Int = 2\n}", ["g"]),
    ("Scala local parameterless def", "a.scala",
     "// #lizard forgives\ndef s(): Int = {\ndef size: Int = 1\nsize\n}\n"
     "def g(): Int = 2", ["g"]),
    ("Java local bodyless declaration", "A.java",
     "class B {\n// #lizard forgives\nint s() {\nabstract class P {\n"
     "abstract int read();\n}\nreturn 1;\n}\nint g()" + F_BODY + "}",
     ["B::g"]),
    ("TypeScript local bodyless declaration", "a.ts",
     "// #lizard forgives\nfunction s() {\nabstract class P {\n"
     "abstract read(): number;\n}\nreturn 1;\n}\n"
     "function g() { return 2; }", ["g"]),
    ("TypeScript local interface and type alias", "a.ts",
     "// #lizard forgives\nfunction s() {\ninterface P {\nread(): number;\n}\n"
     "type Q = {\nread(): number;\n}\nreturn 1;\n}\n"
     "function g() { return 2; }", ["g"]),
]


# {0} comes before a declaration without a body, {1} before the next function.
DIRECTIVES_AROUND_BODYLESS_DECLARATIONS = [
    ("Go", "a.go", "package p\n{0}\nfunc read() int\n{1}\nfunc f() int { return 1 }\n"
     "func g() {}\n"),
    ("Kotlin", "a.kt", "abstract class A {\n{0}\nabstract fun read(): Int\n{1}\n"
     "fun f(): Int { return 1 }\nfun g() {}\n}"),
    ("Scala", "a.scala", "trait A {\n{0}\ndef read(): Int\n{1}\n"
     "def f(): Int = { 1 }\ndef g(): Int = 2\n}"),
]


@pytest.mark.parametrize("case, filename, code", DIRECTIVES_AROUND_BODYLESS_DECLARATIONS,
                         ids=[row[0] for row in DIRECTIVES_AROUND_BODYLESS_DECLARATIONS])
@pytest.mark.parametrize("before", ["", "/* #lizard forgives */", "/* #lizard forgives(length) */"],
                         ids=["none", "all", "length"])
def test_directive_after_a_bodyless_declaration_began_forgives_the_next_function(
        case, filename, code, before):
    code = code.replace("{0}", before)
    names = [name.split("::")[-1] for name in
             reported_names(filename, code.replace("{1}", "/* #lizard forgives */"))]
    assert names == ["g"]
    functions = analyze_file.analyze_source_code(
        filename, code.replace("{1}", "/* #lizard forgives(parameter_count) */")).function_list
    assert [f.forgiven_metrics for f in functions] == [{"parameter_count"}, set()]


KOTLIN_NESTED_FUNCTION = (
    'interface I {\nfun read(x: String = "${run {\n%s\nfun local() = 1\nlocal()\n}}")\n'
    'fun next(): Int { return 1 }\n}')
GO_NESTED_FUNCTION = (
    "package p\nfunc read() [len([1]any{%s func() {}})][len((*[1]func())(nil))]byte\n"
    "func next() int { return 1 }\n")

# The directive belongs to a part of the signature, so no later function gets it.
DIRECTIVES_INSIDE_A_SIGNATURE = [
    ("TypeScript overload", "a.ts",
     "function f(/* #lizard forgives(length) */ x: string): string;\n"
     "function f(x: string) { return x; }", ["f"]),
    ("Rust foreign function", "a.rs",
     "fn f() {\nextern \"C\" { fn getpid(/* #lizard forgives(length) */) -> i32; }\n}", ["f"]),
    ("PHP parameter attribute", "a.php",
     "<?php\nfunction f(#[Hidden(/* #lizard forgives(length) */)] $x) { return 1; }", ["f"]),
    ("PHP parameter attribute after a waiting directive", "a.php",
     "<?php\ninterface I {\n/* #lizard forgives */\n"
     "function read(#[Hidden(/* #lizard forgives */)] $x);\n}\n"
     "function f() { return 1; }", ["f"]),
    ("Kotlin function in a default argument", "a.kt", KOTLIN_NESTED_FUNCTION
     % "/* #lizard forgives */", ["next"]),
    ("Kotlin function in a default argument, metric", "a.kt", KOTLIN_NESTED_FUNCTION
     % "/* #lizard forgives(length) */", ["local", "next"]),
    ("Go function literal in a result", "a.go", GO_NESTED_FUNCTION
     % "/* #lizard forgives */", ["next"]),
    ("Go function literal in a result, metric", "a.go", GO_NESTED_FUNCTION
     % "/* #lizard forgives(length) */", ["anonymous__0", "next"]),
]


@pytest.mark.parametrize("case, filename, code, expected", DIRECTIVES_INSIDE_A_SIGNATURE,
                         ids=[row[0] for row in DIRECTIVES_INSIDE_A_SIGNATURE])
def test_directive_inside_a_signature_does_not_reach_another_function(
        case, filename, code, expected):
    functions = analyze_file.analyze_source_code(filename, code).function_list
    assert [(f.name, f.forgiven_metrics) for f in functions] == [
        (name, set()) for name in expected]


def test_directive_in_nested_bodyless_declarations_is_repeated_once_for_each():
    depth = 8
    declaration = "abstract fun read(/* #lizard forgives(length) */)"
    for _ in range(depth):
        declaration = ('abstract fun read(x: String = "${run {\n'
                       'abstract class A { %s }\n1 }}")' % declaration)
    code = "abstract class A {\n%s\nfun next() {}\n}" % declaration
    with patch.object(FileInfoBuilder, "forgive_metrics", autospec=True,
                      side_effect=FileInfoBuilder.forgive_metrics) as forgive_metrics:
        functions = analyze_file.analyze_source_code("a.kt", code).function_list
    assert [f.forgiven_metrics for f in functions] == [{"length"}]
    assert forgive_metrics.call_count == depth + 2


def reported_names(filename, code):
    functions = analyze_file.analyze_source_code(filename, code).function_list
    return [f.name for f in functions]


@pytest.mark.parametrize("case, filename, code, expected", BODYLESS_DIRECTIVES,
                         ids=[row[0] for row in BODYLESS_DIRECTIVES])
def test_directive_before_bodyless_declaration_is_spent(
        case, filename, code, expected):
    assert reported_names(filename, code) == expected


@pytest.mark.parametrize("case, filename, code, expected", FUNCTION_DIRECTIVES,
                         ids=[row[0] for row in FUNCTION_DIRECTIVES])
def test_directive_before_a_function_forgives_only_it(
        case, filename, code, expected):
    assert reported_names(filename, code) == expected


# A directive before f and a directive in g.
COMMENT_SYNTAX_DIRECTIVES = [
    ("a.c", "int x = 1;\n// #lizard forgives\nint f() {\n  return 1;\n}\n"
     "int g() {\n  /* #lizard forgives */\n  return 2;\n}\nint h() {\n  return 3;\n}\n"),
    ("a.py", "# #lizard forgives\ndef f():\n    return 1\n"
     "def g():\n    # #lizard forgives\n    return 2\ndef h():\n    return 3\n"),
    ("a.gd", "# #lizard forgives\nfunc f():\n    return 1\n"
     "func g():\n    # #lizard forgives\n    return 2\nfunc h():\n    return 3\n"),
    ("a.rb", "# #lizard forgives\ndef f\n  1\nend\n"
     "def g\n  # #lizard forgives\n  2\nend\ndef h\n  3\nend\n"),
    ("a.R", "# #lizard forgives\nf <- function() {\n  1\n}\n"
     "g <- function() {\n  # #lizard forgives\n  2\n}\nh <- function() 3\n"),
    ("a.pl", "# #lizard forgives\nsub f {\n  1;\n}\n"
     "sub g {\n  # #lizard forgives\n  2;\n}\nsub h {\n  3;\n}\n"),
    ("a.lua", "-- #lizard forgives\nfunction f()\n  return 1\nend\n"
     "function g()\n  --[[ #lizard forgives ]]\n  return 2\nend\nfunction h()\n  return 3\nend\n"),
    ("a.sql", "-- #lizard forgives\nCREATE PROCEDURE f IS\nBEGIN\n  NULL;\nEND f;\n"
     "CREATE PROCEDURE g IS\nBEGIN\n  -- #lizard forgives\n  NULL;\nEND g;\n"
     "CREATE PROCEDURE h IS\nBEGIN\n  NULL;\nEND h;\n"),
]


@pytest.mark.parametrize("filename, code", COMMENT_SYNTAX_DIRECTIVES,
                         ids=[row[0] for row in COMMENT_SYNTAX_DIRECTIVES])
def test_directive_before_and_in_a_function(filename, code):
    assert reported_names(filename, code) == ["h"]


@pytest.mark.parametrize("filename, code", COMMENT_SYNTAX_DIRECTIVES,
                         ids=[row[0] for row in COMMENT_SYNTAX_DIRECTIVES])
def test_metric_list_before_and_in_a_function(filename, code):
    functions = analyze_file.analyze_source_code(
        filename, code.replace("forgives", "forgives(length)")).function_list
    assert [(f.name, f.forgiven_metrics) for f in functions] == [
        ("f", {"length"}), ("g", {"length"}), ("h", set())]


GO_FUNCTION = "func f() int { if a { return 1 }; return 2 }\n"


@pytest.mark.parametrize("header", [
    "// Code generated by protoc-gen-go. DO NOT EDIT.\n",
    "// Code generated by mockgen. DO NOT EDIT.\r\n",
], ids=["lf", "crlf"])
def test_go_generated_code_marker_ignores_following_code(header):
    source = header + "package p\n" + GO_FUNCTION
    assert analyze_file.analyze_source_code("a.go", source).function_list == []


@pytest.mark.parametrize("header", [
    "// Code generated by mockgen. DO NOT EDIT\n",
    "// Code generated by mockgen. DO NOT EDIT. Really.\n",
    "/* Code generated by mockgen. DO NOT EDIT. */\n",
    "// code generated by mockgen. DO NOT EDIT.\n",
], ids=["no-period", "trailing-text", "block-comment", "lowercase"])
def test_go_generated_code_marker_requires_exact_line_comment(header):
    source = header + "package p\n" + GO_FUNCTION
    functions = analyze_file.analyze_source_code("a.go", source).function_list
    assert [f.name for f in functions] == ["f"]

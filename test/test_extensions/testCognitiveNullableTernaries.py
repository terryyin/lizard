"""Cognitive ternaries in C#, where `?` also marks a nullable type."""

import gc
import weakref
from collections import UserString
from enum import Enum
from itertools import islice

import pytest

from lizard import FileAnalyzer, get_extensions
from lizard_languages.csharp import CSharpReader
from .testCognitiveComplexity import cogc


@pytest.mark.parametrize(("body", "expected"), [
    ("return value ? True : False;", 1),
    ("return value is string ? text : fallback;", 1),
    ("return Format(text: quoted ? text : fallback, width: wide ? full : half);", 2),
    ("return new Style { Color = active ? on : off, Width = wide ? full : half };", 2),
    ("if (active ? ready : idle) { Start(); }", 2),
    ("return first ? second ? a : b : c;", 3),
    ("return first ? a : second ? b : c;", 3),
    ("return first ? second\n ? 1 : 2 : 3;", 3),
    ("return first ? a\n : second ? b\n : c;", 3),
    ("return active ? (Style?)style : value is Style ? other : null;", 3),
    ("switch (kind) { case 1: return active ? on : off; case Last: break; }", 3),
    # The nullable type after the ternary does not add a point.
    ("int size = wide ? full : half; int? limit = null; while (size > limit) size--;", 2),
])
def test_csharp_ternary_with_a_name_in_the_middle(body, expected):
    assert cogc("Example.cs", """
        class Example {
            object Run() { %s }
            void After() {}
        }""" % body) == [expected, 0]


@pytest.mark.parametrize("body", [
    "int? limit = null;",
    "Style? style; style = null;",
    "var style = (Style?)value;",
    "var limits = new Dictionary<string, int?>();",
    "(int? width, Style? style) = Read();",
    "Func<int?, int> size = (int? limit) => 0;",
    "style?.Reset();",
    "return style ?? fallback;",
])
def test_csharp_nullable_types_add_nothing(body):
    assert cogc("Example.cs", "class Example { object Run() { %s } }" % body) == [0]


@pytest.mark.parametrize("directives", [
    "\n#else", " // old\n /* a\n */\n#else", "\n#elif NET8_0", "\n# else", "\n#endif\n#if !DEBUG",
    # The backslash joins the two directives into one token.
    "\n#warning Copy to C:\\copy\\\n#else",
    "\n#region Copy\n#endregion C:\\copy\\\n#else",
    # These also end a line in C#, but not in Lizard.
    "\u2028#else", "\u2029#else", "\u0085#else",
    "// old\u2028#else", "// old\u2029#else", "// old\u0085#else",
    "// old\u2028\n#else",
    # C# has no block comment in a directive, so this one hides code only from Lizard.
    "\n#region Copy\n#endregion src/*\n#else\n/* limit */",
    "\n#region Copy\n#endregion src/*\n, limit /* new */",
    # C# reads no comment in the branch that it skips.
    " /*\n#else\n/* new */",
    # C# also reads U+FEFF and U+001A as spaces.
    " /*\n\ufeff#\x1aelse\n/* new */"])
def test_csharp_nullable_type_before_the_colon_of_another_branch(directives):
    assert cogc("Example.cs", """
        class Example {
            object Run() {
                return Read(value
#if DEBUG
                    , out int? size%s
                    : 42
#endif
                );
            }
            void After() {}
        }""" % directives) == [0, 0]


@pytest.mark.parametrize("text", [
    '"text"',
    # Lizard reads this name and string as one C++ raw string.
    'R"(text)"',
    # Lizard reads this type argument list as one token.
    "<A\u0301?, int>",
])
def test_csharp_colon_after_a_branch_that_ends_with_a_long_token(text):
    assert cognitive_with_changed_tokens("""
        class Example {
            object Run() {
                return Read(value
#if OLD
                    ? %s
#endif
                    : 42);
            }
        }""" % text) == [0]


# C# reads no string in the branch that it skips, and U+2028 ends a line.
# Lizard ends each string at the quote before the colon.
@pytest.mark.parametrize("text", [
    '"text\u2028#else\u2028 + ": 42" /* " */',
    '"text\\\u2028#else\u2028 + ": 42" /* " */',
    '@R"+(\u2028#else\u2028)+": 42" /* " */',      # a C++ raw string after ``@``
    '@ "text\u2028#else\u2028 + ": 42" /* " */',
])
def test_csharp_colon_after_a_branch_inside_a_string(text):
    assert cognitive_with_changed_tokens("""
        class Example {
            object Run() {
                return Read(value
#if OLD
                    ? %s
#endif
                    );
            }
        }""" % text) == [0]


@pytest.mark.parametrize("hole_end", ["}", ":N2}"])
def test_csharp_colon_after_a_branch_that_ends_with_an_interpolation(hole_end):
    assert cognitive_with_changed_tokens("""
        class Example {
            object Run() {
                return Read(value
#if OLD
                    , $"{value as int?%s"
#endif
                    : 42);
            }
        }""" % hole_end) == [0]


# Python does not accept every C# name, such as the second one. C# reads U+FEFF as a space,
# and accepts all text in the branch that it skips.
@pytest.mark.parametrize("name", ["size", "\u0e33", "size\ufeff", "size @"])
def test_csharp_verbatim_name_before_the_colon_of_another_branch(name):
    assert cognitive_with_changed_tokens("""
        class Example {
            object Run() {
                return Read(value
#if DEBUG
                    , out int? @%s
#else
                    : 42
#endif
                );
            }
        }""" % name) == [0]


class Space:
    """A token that is not a string."""
    def isspace(self):
        return True


class Comment(str):
    """A string with a method that accepts less than the usual one."""
    def startswith(self, prefix):
        return self.lower().startswith(prefix.lower())


@pytest.mark.parametrize("middle, change", [
    ("@size", lambda token: "" if token == "size" else token),
    ("1", lambda token: UserString(token) if token == "1" else token),
    ("1", lambda token: Space() if token == " " else token),
    ("one /* old */", lambda token: Comment(token) if token == "/* old */" else token),
    # A proxy is an instance of ``str``, but a regex does not accept it.
    ("1 /**/", lambda token, note=Comment("/**/"): weakref.proxy(note) if token == note else token),
])
def test_csharp_ternary_with_tokens_that_an_extension_replaces(middle, change):
    class ReplaceTokens(ReadSource):
        def __call__(self, tokens, _):
            return map(change, tokens)

    analyze = FileAnalyzer(get_extensions([ReplaceTokens(), "cognitive"]))
    result = analyze.analyze_source_code(
        "Example.cs", "class A { int F(bool p) { return p ? %s : 0; } }" % middle)
    assert [f.cognitive_complexity for f in result.function_list] == [1]


def test_csharp_tokens_do_not_keep_the_source():
    class Source(str):
        """A string that can have a weak reference."""

    source = Source("int F(bool p) { return p ? 1 /* note */ : 0; }")
    reference = weakref.ref(source)
    tokens = CSharpReader.generate_tokens(source)
    list(tokens)
    del source
    gc.collect()
    assert reference() is None


def cognitive_with_changed_tokens(source):
    def change_tokens(tokens, _):
        for token in tokens:
            if token not in ("@", "\ufeff"):
                yield "NAME" if token.endswith(('"', ">")) else token

    analyze = FileAnalyzer(get_extensions([change_tokens, "cognitive"]))
    result = analyze.analyze_source_code("Example.cs", source)
    return [f.cognitive_complexity for f in result.function_list]


def read_ahead(tokens, _):
    for token in tokens:
        following = list(islice(tokens, 2)) if token == "?" else ()
        yield token
        for held in following:
            yield held


class ReadSource:
    """An extension that gets the tokens before the reader's preprocessing."""

    ordering_index = 0

    def __call__(self, tokens, _):
        for token in tokens:
            yield token


class Operator(str, Enum):
    QUESTION = "?"


class ReplaceQuestion(ReadSource):
    def __init__(self, question):
        self.question = question

    def __call__(self, tokens, _):
        for token in tokens:
            yield self.question if token == "?" else token


@pytest.mark.parametrize("extension, branches", [
    (read_ahead, "value, out int? size\n#else\n: 42"),
    (read_ahead, "value as int?\n#else\nlimit: 42"),
    (read_ahead, "value as int?\n#else\n/* new */ limit: 42"),
    (ReadSource(), "value, out int? size\n#else\n: 42"),
    (ReplaceQuestion(Operator.QUESTION), "value, out int? size\n#else\n: 42"),
    (ReplaceQuestion(UserString(Operator.QUESTION)), "value, out int? size\n#else\n: 42"),
])
def test_csharp_branches_with_another_extension(extension, branches):
    analyze = FileAnalyzer(get_extensions([extension, "cognitive"]))
    result = analyze.analyze_source_code("Example.cs", """
        class Example {
            object Run() {
                return Read(
#if DEBUG
                    %s
#endif
                );
            }
        }""" % branches)
    assert [f.cognitive_complexity for f in result.function_list] == [0]


@pytest.mark.parametrize("body", [
    "#if DEBUG\n return active ? on : off;\n#endif",
    "#if DEBUG\n#endif\n return active ? on\n : off;",
    "#if DEBUG\n#endif\n return active ? on // old\n : off;",
    "#if DEBUG\n#endif\n return active ? on /* old\n */ : off;",
    "#if DEBUG\n#endif\n return active ? on\n#pragma warning disable\n : off;",
    "#if DEBUG\n#endif\n return active ? on // not in #if DEBUG\n : off;",
    'return $"{(active ? on /* old */ : off)}";',
])
def test_csharp_ternary_near_a_directive(body):
    assert cogc("Example.cs", """
        class Example {
            object Run() {
%s
            }
            void After() {}
        }""" % body) == [1, 0]


@pytest.mark.parametrize(("body", "expected"), [
    # The line break would end the outer ternary if it started at its own `?`.
    ("return first ? second\n ? 1 : 2 : 3", 3),
    # A regex literal has no ternary.
    ("_ = /Content-Type: ?.+/", 0),
])
def test_swift_keeps_its_ternary_recognition(body, expected):
    assert cogc("Example.swift", """
        func run() { %s
        }
        func after() {}
    """ % body) == [expected, 0]

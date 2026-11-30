import unittest
from unittest.mock import Mock, patch

import pytest

from lizard import FileAnalyzer, get_extensions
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


@pytest.mark.parametrize('filename, header, signature, implementation, name', (
    ('cache.java', 'abstract class Cache {', 'abstract int read();',
     'int refresh() { return 1; }', 'Cache::refresh'),
    ('cache.cpp', 'struct Cache {', 'virtual int read() = 0;',
     'int refresh() { return 1; }', 'Cache::refresh'),
    ('cache.cpp', 'struct Cache {', 'virtual int read(const char* path) = 0;',
     'int refresh() { return 1; }', 'Cache::refresh'),
    ('cache.cpp', '#include <array>\nstruct Cache {', 'virtual int read(std::array<int, 4> values) = 0;',
     'int refresh() { return 1; }', 'Cache::refresh'),
    ('cache.cs', 'abstract class Cache {', 'public abstract int Read();',
     'int Refresh() { return 1; }', 'Cache::Refresh'),
    ('cache.ts', 'abstract class Cache {', 'abstract read(): number;',
     'refresh(): number { return 1; }', 'refresh'),
    ('cache.scala', 'trait Cache {', 'def read(): Int',
     'def refresh(): Int = { 1 }', 'refresh'),
    ('cache.swift', 'protocol Cache {', 'func read() -> Int',
     '}\nfunc refresh() -> Int { return 1', 'refresh'),
    ('cache.kt', 'abstract class Cache {', 'abstract fun read(): Int',
     'fun refresh(): Int { return 1; }', 'refresh'),
))
def test_forgiveness_stays_with_a_bodyless_declaration(
        filename, header, signature, implementation, name):
    code = f'{header}\n// #lizard forgives\n{signature}\n{implementation}\n}}'
    if filename.endswith('.cpp'):
        code += ';'
    analyzer = FileAnalyzer(get_extensions([]))

    functions = analyzer.analyze_source_code(filename, code).function_list

    assert [function.name for function in functions] == [name]


def test_forgiveness_after_scala_signature_applies_to_the_next_method():
    code = '''trait Cache {
    def read(): Int
    // #lizard forgives
    private def refresh(): Int = { 1 }
    def live(): Int = 2
}
'''
    analyzer = FileAnalyzer(get_extensions([]))

    functions = analyzer.analyze_source_code('cache.scala', code).function_list

    assert [function.name for function in functions] == ['live']


@pytest.mark.parametrize('filename, code, names', (
    pytest.param('cache.scala', '''
def same(x: AnyRef): x.type = { x }
def live(): Int = { 2 }
''', ['same', 'live'], id='scala-singleton-return-type'),
    pytest.param('cache.scala', '''
object Cache {
    type `type` = Int
    def read(): `type` = { 1 }
    def live(): Int = { 2 }
}
''', ['read', 'live'], id='scala-quoted-return-type'),
    pytest.param('cache.scala', '''
class inline
object Cache {
    def read():
        inline = { new inline }
    def live(): Int = { 2 }
}
''', ['read', 'live'], id='scala-multiline-return-type'),
    pytest.param('cache.scala', '''
object Cache {
    def read(): (Int
        @unchecked) = { 1 }
    def live(): Int = { 2 }
}
''', ['read', 'live'], id='scala-annotated-return-type'),
    pytest.param('cache.scala', '''
trait Scope { type inline = Int }
object Cache {
    def read(): Scope#
        inline = { 1 }
    def live(): Int = { 2 }
}
''', ['read', 'live'], id='scala-projected-return-type'),
    pytest.param('cache.scala', '''
class inline
object Cache {
    def read(): Int Either
        inline = { Left(1) }
    def live(): Int = { 2 }
}
''', ['read', 'live'], id='scala-infix-return-type'),
    pytest.param('cache.scala', '''
trait Cache {
    def read(): Int
    // #lizard forgives
    inline def muted(): Int = 1
    def live(): Int = 2
}
''', ['live'], id='scala-inline-next-method'),
    pytest.param('cache.scala', '''
trait Counter {
    def read(): Int
    // #lizard forgives
    infix def muted(n: Int): Int = n
    def live(): Int = 2
}
''', ['live'], id='scala-infix-next-method'),
    pytest.param('cache.scala', '''
object Types { type infix = Int }
trait Cache {
    def read(): Types.
        // #lizard forgives
        infix
    def live(): Int = 2
}
''', ['live'], id='scala-qualified-infix-type'),
    pytest.param('cache.java', '''
class Cache {
    // #lizard forgives
    int muted() {
        abstract class Local { abstract int read(); }
        return 1;
    }
    int live() { return 2; }
}
''', ['Cache::live'], id='java-enclosing-method'),
    pytest.param('cache.ts', '''
abstract class Cache {
    abstract read(): number
    // #lizard forgives
    muted() { return 1; }
    live() { return 2; }
}
''', ['live'], id='typescript-next-method'),
    pytest.param('cache.ts', '''
// #lizard forgives
function muted() {
    abstract class Cache { abstract read(): number; }
    return 1;
}
function live() { return 2; }
''', ['live'], id='typescript-enclosing-function'),
    pytest.param('cache.cpp', '''
int read();
// #lizard forgives
int n = read();
int muted() { return 1; }
int live() { return 2; }
''', ['live'], id='cpp-initializer'),
    pytest.param('cache.cpp', '''
// #lizard forgives
int size(42);
int muted() { return 1; }
int live() { return 2; }
''', ['live'], id='cpp-direct-numeric-initializer'),
    pytest.param('cache.cpp', '''
// #lizard forgives
const char *label("cache");
int muted() { return 1; }
int live() { return 2; }
''', ['live'], id='cpp-direct-string-initializer'),
    pytest.param('cache.cpp', '''
// #lizard forgives
constexpr unsigned wordSize(sizeof(int));
int muted() { return 1; }
int live() { return 2; }
''', ['live'], id='cpp-sizeof-initializer'),
    pytest.param('cache.cpp', '''
// #lizard forgives
int capacity((42));
int muted() { return 1; }
int live() { return 2; }
''', ['live'], id='cpp-parenthesized-initializer'),
    pytest.param('cache.cpp', '''
// #lizard forgives
void read(decltype(sizeof(int)) bytes);
int live() { return 2; }
''', ['live'], id='cpp-decltype-parameter'),
    pytest.param('cache.cpp', '''
// #lizard forgives
int read(int size = 42);
int live() { return 2; }
''', ['live'], id='cpp-default-argument-declaration'),
    pytest.param('cache.cpp', '''
// #lizard forgives
static_assert(true);
int muted() { return 1; }
int live() { return 2; }
''', ['live'], id='cpp-static-assert'),
    pytest.param('cache.cpp', '''
// #lizard forgives
int capacity(static_cast<int>(64u));
int muted() { return 1; }
int live() { return 2; }
''', ['live'], id='cpp-static-cast-initializer'),
    pytest.param('cache.cpp', '''
// #lizard forgives
int capacity(int(64u));
int muted() { return 1; }
int live() { return 2; }
''', ['live'], id='cpp-functional-cast-initializer'),
    pytest.param('cache.cpp', '''
constexpr int roundUp(int size) { return size + 1; }
// #lizard forgives
int capacity(roundUp(63));
int muted() { return 1; }
int live() { return 2; }
''', ['roundUp', 'live'], id='cpp-call-initializer'),
    pytest.param('cache.cpp', '''
// #lizard forgives
typedef int Callback(int);
int muted() { return 1; }
int live() { return 2; }
''', ['live'], id='cpp-function-typedef'),
    pytest.param('cache.cpp', '''
// #lizard forgives
extern "C" { int read(); }
int muted() { return 1; }
int live() { return 2; }
''', ['live'], id='cpp-before-linkage-group'),
    pytest.param('cache.cpp', '''
namespace Cache {
    // #lizard forgives
    extern "C" { int read(); }
}
int muted() { return 1; }
int live() { return 2; }
''', ['live'], id='cpp-before-nested-linkage-group'),
    pytest.param('cache.cpp', '''
extern "C" {
    // #lizard forgives
    int read();
}
int refresh() { return 1; }
int live() { return 2; }
''', ['refresh', 'live'], id='cpp-inside-linkage-group'),
    pytest.param('cache.cpp', '''
// #lizard forgives
extern "C" int read();
int refresh() { return 1; }
int live() { return 2; }
''', ['refresh', 'live'], id='cpp-direct-linkage'),
    pytest.param('cache.cpp', '''
// #lizard forgives
void read(decltype(64u) size, int scale = int(2));
int refresh() { return 1; }
int live() { return 2; }
''', ['refresh', 'live'], id='cpp-expression-in-parameter-declaration'),
    pytest.param('cache.cpp', '''
// #lizard forgives
void read(int(int));
int refresh() { return 1; }
int live() { return 2; }
''', ['refresh', 'live'], id='cpp-function-type-parameter'),
    pytest.param('cache.cpp', '''
#include <array>
// #lizard forgives
void read(std::array<int, 42> sizes);
int refresh() { return 1; }
int live() { return 2; }
''', ['refresh', 'live'], id='cpp-non-type-template-argument-in-parameter'),
    pytest.param('cache.java', '''
class Cache {
    static int read() { return 0; }
    // #lizard forgives
    static int n = read();
    int muted() { return 1; }
    int live() { return 2; }
}
''', ['Cache::read', 'Cache::live'], id='java-initializer'),
    pytest.param('cache.kt', '''
fun read(): Int = 1
// #lizard forgives
fun muted(): Int { return 2 }
fun live(): Int { return 3 }
''', ['read', 'live'], id='kotlin-after-expression-body'),
    pytest.param('cache.scala', '''
def read(): Int = 1
// #lizard forgives
def muted(): Int = { 2 }
def live(): Int = { 3 }
''', ['read', 'live'], id='scala-after-expression-body'),
    pytest.param('cache.ts', '''
declare function read(): number
// #lizard forgives
function muted() { return 1; }
function live() { return 2; }
''', ['live'], id='typescript-after-ambient-function'),
    pytest.param('cache.ts', '''
const capacity = 64
const limit = (capacity)
// #lizard forgives
function muted() { return 1; }
function live() { return 2; }
''', ['live'], id='typescript-after-grouped-initializer'),
    pytest.param('cache.ts', '''
const capacity = 64
const limit = (/* #lizard forgives */ capacity)
function refresh() { return 1; }
function live() { return 2; }
''', ['refresh', 'live'], id='typescript-directive-in-grouped-initializer'),
    pytest.param('cache.ts', '''
// #lizard forgives
declare function read(
    key: () => number
): (index: number) => string;
function live() { return 2; }
''', ['live'], id='typescript-ambient-function-types'),
    pytest.param('cache.ts', '''
// #lizard forgives
const cache = { abstract() { return 1; } };
function muted() { return 1; }
function live() { return 2; }
''', ['live'], id='typescript-contextual-abstract-name'),
    pytest.param('cache.swift', '''
// #lizard forgives
protocol Cache { func read() -> Int }
func muted() -> Int { 1 }
func live() -> Int { 2 }
''', ['live'], id='swift-directive-before-protocol'),
    pytest.param('cache.kt', '''
class Cache {
    var n: Int = 1
        private set /* #lizard forgives */ public get() = field
    fun live(): Int { return 2 }
}
''', ['live'], id='kotlin-modified-getter'),
    pytest.param('cache.scala', '''
// #lizard forgives
def muted(): Int = { trait Cache { def read(): Int; }; 1 }
def live(): Int = { 2 }
''', ['live'], id='scala-enclosing-method'),
    pytest.param('cache.java', '''
// #lizard forgives
abstract class Cache { abstract int read(); }
class Demo { int muted() { return 1; } int live() { return 2; } }
''', ['Demo::live'], id='java-directive-before-type'),
    pytest.param('cache.cpp', '''
// #lizard forgives
struct Cache { virtual int read() = 0; };
int muted() { return 1; }
int live() { return 2; }
''', ['live'], id='cpp-directive-before-type'),
    pytest.param('cache.cs', '''
// #lizard forgives
abstract class Cache { public abstract int Read(); }
class Demo { int Muted() { return 1; } int Live() { return 2; } }
''', ['Demo::Live'], id='cs-directive-before-type'),
    pytest.param('cache.ts', '''
// #lizard forgives
abstract class Cache { abstract read(): number; }
function muted() { return 1; }
function live() { return 2; }
''', ['live'], id='ts-directive-before-type'),
    pytest.param('cache.kt', '''
// #lizard forgives
abstract class Cache { abstract fun read(): Int }
fun muted(): Int { return 1; }
fun live(): Int { return 2; }
''', ['live'], id='kt-directive-before-type'),
    pytest.param('cache.scala', '''
// #lizard forgives
trait Cache { def read(): Int; }
def muted(): Int = { 1 }
def live(): Int = { 2 }
''', ['live'], id='scala-directive-before-type'),
    pytest.param('cache.java', '''
class Cache {
    int muted() {
        // #lizard forgives
        abstract class Local { abstract int read(); }
        return 1;
    }
    int live() { return 2; }
}
''', ['Cache::live'], id='java-body-directive-before-local-type'),
    pytest.param('cache.ts', '''
function muted() {
    // #lizard forgives
    abstract class Cache { abstract read(): number; }
    return 1;
}
function live() { return 2; }
''', ['live'], id='typescript-body-directive-before-local-type'),
    pytest.param('cache.scala', '''
def muted(): Int = {
    // #lizard forgives
    trait Cache { def read(): Int; }
    1
}
def live(): Int = { 2 }
''', ['live'], id='scala-body-directive-before-local-type'),
    pytest.param('cache.ts', '''
// #lizard forgives
interface Cache {
    reader: (key: string) => number;
    read(): number;
}
function muted() { return 1; }
function live() { return 2; }
''', ['live'], id='typescript-typed-interface-field-before-method'),
    pytest.param('cache.cpp', '''
// #lizard forgives
struct Cache {
    // #lizard forgives
    virtual int read() = 0;
};
int muted() { return 1; }
int live() { return 2; }
''', ['live'], id='cpp-directives-in-two-scopes'),
    pytest.param('cache.swift', '''
protocol Cache {
    func /* #lizard forgives */ read() -> Int
}
func live() -> Int { 2 }
''', ['live'], id='swift-requirement-directive-mid-signature'),
    pytest.param('cache.ts', '''
interface Cache {
    read() /* #lizard forgives */: number;
}
function live() { return 2; }
''', ['live'], id='typescript-interface-directive-mid-signature'),
))
def test_analysis_respects_declaration_boundaries(filename, code, names):
    analyzer = FileAnalyzer(get_extensions([]))

    functions = analyzer.analyze_source_code(filename, code).function_list

    assert [function.name for function in functions] == names


@pytest.mark.parametrize('declaration, expected', (
    pytest.param('int capacity(blocks * 64);', ['live'], id='binary-expression'),
    pytest.param('int capacity(roundUp(blocks * 64));', ['live'], id='nested-expression'),
    pytest.param('int capacity(int{64});', ['live'], id='braced-cast'),
    pytest.param('Unit<int> capacity(Unit<int>{64});', ['live'], id='template-braced-cast'),
    pytest.param('const int* capacity(&blocks);', ['live'], id='address-of'),
    pytest.param('int capacity(blocks < 64);', ['live'], id='comparison'),
    pytest.param('bool capacity(blocks < std::numeric_limits<int>::max());',
                 ['live'], id='comparison-with-template-call'),
    pytest.param('unsigned capacity(mask << shift<int>);',
                 ['live'], id='shift-with-template-value'),
    pytest.param('int capacity(blocks * sizeof(int));', ['live'], id='sizeof-expression'),
    pytest.param('int capacity(roundUp((int) blocks));', ['live'], id='nested-cast'),
    pytest.param('int capacity(config->size);', ['live'], id='pointer-member'),
    pytest.param('int capacity(config->load());', ['live'], id='pointer-call'),
    pytest.param('int capacity(getConfig()->size);', ['live'], id='pointer-member-after-call'),
    pytest.param('int capacity{getConfig(0)->size};', ['live'], id='brace-initializer-member-access'),
    pytest.param('int capacity{getConfig()->size};', ['live'], id='brace-initializer-empty-call'),
    pytest.param('int (*callback)(int) = nullptr;', ['live'], id='function-pointer-variable'),
    pytest.param('auto (*callback)(int) -> int = digest::final;',
                 ['live'], id='pointer-initializer-ending-in-final'),
    pytest.param('auto (*callback)(int) -> final;',
                 ['live'], id='pointer-return-type-named-final'),
    pytest.param('int capacity(~blocks);', ['live'], id='unary-complement'),
    pytest.param('int capacity(not blocks);', ['live'], id='alternative-not'),
    pytest.param('void read(Unit<char, 1 << 10> const& bytes);',
                 ['muted', 'live'], id='template-shift'),
    pytest.param('void read(Unit<char, sizeof(int) < 8> const& bytes);',
                 ['muted', 'live'], id='template-comparison'),
    pytest.param('void read(Unit<char, sizeof(int) < 8> bytes, int size = 1 > 0 ? 7 : 3);',
                 ['muted', 'live'], id='template-comparison-before-default'),
    pytest.param('void read(Unit<char, blocks < 64> bytes);',
                 ['muted', 'live'], id='template-named-constant-comparison'),
    pytest.param('int read(Unit<char, blocks < 64> bytes);',
                 ['live'], id='prototype-outside-confirmed-declaration-forms'),
    pytest.param('void read(Handler<&Formatter::operator()<int>> handle);',
                 ['muted', 'live'], id='template-call-operator'),
    pytest.param('void read(Handler<&operator< <int>> handle);',
                 ['muted', 'live'], id='template-less-than-operator'),
    pytest.param('void read(void (*callback)(decltype(0) value));',
                 ['muted', 'live'], id='nested-type-query'),
    pytest.param('int read(const char* path);', ['muted', 'live'], id='const-pointer'),
    pytest.param('int read(volatile unsigned short mask);', ['muted', 'live'], id='volatile-type'),
    pytest.param('int read(struct Config* packet);', ['muted', 'live'], id='elaborated-type'),
    pytest.param('int read(char16_t prefix);', ['muted', 'live'], id='wide-character-type'),
    pytest.param('int read(...);', ['muted', 'live'], id='variadic'),
    pytest.param('int read(Config packet);', ['muted', 'live'], id='named-class-type'),
    pytest.param('int read(int (&callback)(int) noexcept(false));',
                 ['muted', 'live'], id='non-void-function-reference'),
    pytest.param('int capacity(blocks and mask);', ['live'], id='alternative-and'),
    pytest.param('int read(int bytes[blocks * 64]);',
                 ['muted', 'live'], id='array-bound'),
    pytest.param('void read(Unit<int, blocks + 1> size);',
                 ['muted', 'live'], id='non-type-template-expression'),
    pytest.param('void read(decltype(roundUp(blocks * 64)) size);',
                 ['muted', 'live'], id='type-query'),
    pytest.param('int read(int size = roundUp(blocks * 64));',
                 ['muted', 'live'], id='default-argument'),
    pytest.param('void read([[deprecated("use count")]] int size);',
                 ['muted', 'live'], id='parameter-attribute'),
    pytest.param('void read(int (&callback)(int) noexcept(false));',
                 ['muted', 'live'], id='function-reference'),
    pytest.param('void read(auto (*callback)() -> int);',
                 ['muted', 'live'], id='function-pointer-trailing-return'),
    pytest.param('auto inline read(int value) -> int;',
                 ['muted', 'live'], id='inline-trailing-return'),
    pytest.param('#if defined(_WIN32)\n#define CACHE_CALL __stdcall\n#else\n#define CACHE_CALL\n#endif\n'
                 'auto CACHE_CALL read(int value) -> int;',
                 ['muted', 'live'], id='calling-convention-trailing-return'),
))
def test_cpp_forgiveness_uses_parameter_declaration_boundaries(declaration, expected):
    code = f"""
#include <limits>
constexpr int blocks = 8;
constexpr unsigned mask = 1;
int roundUp(int size);
template<class T, int N = 0> struct Unit {{ T size; }};
template<class T> constexpr int shift = sizeof(T);
template<auto Fn> struct Handler {{}};
struct Formatter {{ template<class T> int operator()() const; }};
template<class Key> bool operator<(Formatter, Key);
struct Config {{ int size; int load() const; }};
Config* config;
Config* getConfig();
Config* getConfig(int);
namespace digest {{ int final(int); }}
using final = int;
// #lizard forgives
{declaration}
int muted() {{ return 1; }}
int live() {{ return 2; }}
"""
    analyzer = FileAnalyzer(get_extensions([]))

    functions = analyzer.analyze_source_code('cache.cpp', code).function_list

    assert [function.name for function in functions] == expected


@pytest.mark.parametrize('filename, code, name', (
    pytest.param('cache.cpp', '''
#include <array>
struct Base { virtual int read(std::array<int, 4>) = 0; };
struct Cache : Base {
    // #lizard forgives
    int read(std::array<int, 4>) override = 0;
    int live() { return 2; }
};
''', 'Cache::live', id='cpp-pure-override'),
    pytest.param('cache.cpp', '''
#include <array>
struct Base { virtual int read(std::array<int, 4>) = 0; };
struct Cache : Base {
    // #lizard forgives
    auto read(std::array<int, 4>) -> int override = 0;
    int live() { return 2; }
};
''', 'Cache::live', id='cpp-pure-override-trailing-return'),
    pytest.param('cache.cpp', '''
struct Cache {
    // #lizard forgives
    virtual int (*read())(int) = 0;
    int live() { return 2; }
};
''', 'Cache::live', id='cpp-pure-function-pointer-return'),
    pytest.param('cache.cs', '''
abstract class Cache {
    // #lizard forgives
    public abstract int Read<T>() where T : class;
    int Live() { return 2; }
}
''', 'Cache::Live', id='csharp-type-constraint'),
    pytest.param('cache.ts', '''
abstract class Cache {
    // #lizard forgives
    abstract read(): number
}
function live() { return 2; }
''', 'live', id='typescript-final-class-member'),
    pytest.param('cache.ts', '''
abstract class Cache {
    // #lizard forgives
    abstract read();
    live() { return 2; }
}
''', 'live', id='typescript-untyped-abstract-method'),
    pytest.param('cache.ts', '''
interface Cache {
    // #lizard forgives
    read(): number;
}
function live() { return 2; }
''', 'live', id='typescript-interface-method'),
    pytest.param('cache.ts', '''
// #lizard forgives
declare function read(): number;
function live() { return 2; }
''', 'live', id='typescript-ambient-function'),
    pytest.param('cache.scala', '''
trait Cache {
    // #lizard forgives
    def read: Int
    def live(): Int = 2
}
''', 'live', id='scala-parameterless-method'),
    pytest.param('cache.scala', '''
trait Cache {
    // #lizard forgives
    def read[A]: A
    def live(): Int = 2
}
''', 'live', id='scala-parameterless-generic-method'),
    pytest.param('cache.swift', '''
protocol Cache {
    // #lizard forgives
    init?(value: Int)
}
func live() -> Int { 2 }
''', 'live', id='swift-failable-initializer'),
    pytest.param('cache.swift', '''
protocol Cache {
    // #lizard forgives
    init!(value: Int)
}
func live() -> Int { 2 }
''', 'live', id='swift-implicitly-unwrapped-initializer'),
))
def test_forgiveness_ends_with_bodyless_declaration(filename, code, name):
    analyzer = FileAnalyzer(get_extensions([]))

    functions = analyzer.analyze_source_code(filename, code).function_list

    assert [function.name for function in functions] == [name]


@pytest.mark.parametrize('filename, code, names', (
    pytest.param('cache.kt', '''
fun muted(): Int {
    class Cache {
        // #lizard forgives
        fun read(): Int { return 1; }
        fun refresh(): Int { return 2; }
    }
    return 0
}
fun live(): Int { return 3; }
''', ['refresh', 'muted', 'live'], id='kotlin-local-class'),
    pytest.param('cache.scala', '''
def muted(): Int = {
    trait Cache { /* #lizard forgives */ def read(): Int; }
    1
}
def live(): Int = { 2 }
''', ['muted', 'live'], id='scala-local-trait'),
))
def test_inner_directive_is_consumed_without_forgiving_its_enclosing_function(
        filename, code, names):
    analyzer = FileAnalyzer(get_extensions([]))

    functions = analyzer.analyze_source_code(filename, code).function_list

    assert [function.name for function in functions] == names


def test_cpp_override_keeps_the_reported_signature():
    code = '''
struct Base { virtual int read(); };
struct Cache : Base {
    int read() override { return 2; }
};
'''
    analyzer = FileAnalyzer(get_extensions([]))

    functions = analyzer.analyze_source_code('cache.cpp', code).function_list

    assert [function.long_name for function in functions] == ['Cache::read()']

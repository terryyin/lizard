import pytest
from lizard import FileAnalyzer, get_extensions
from .testGo import get_go_function_list


FOLLOWING_FUNCTIONS = '''
func d(x int) int {
	if x > 0 {
		return 1
	}
	return 0
}
func e() {}
'''


def functions(source):
    return [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity)
            for f in get_go_function_list(source)]


@pytest.mark.parametrize('declaration', [
    'func asm2()',
    'func add(a, b int) int',
    'func (t *T) m(a int) (n int, err error)',
    'func g[T any](a T) T',
    'func f() struct{ a int }',
    'func f() interface{ M() }',
    'func f() func() int',
    'func f() func(t T) (int, error)',
    'func f() [4]byte',
    'func f() map[string]chan int',
    'func f(\n\ta int,\n) int',
    '//go:linkname nanotime runtime.nanotime\nfunc nanotime() int64',
    'func asm2()\n',
    'func asm2() // in asm_amd64.s',
    'func asm2()\n/* in\nasm_amd64.s */',
    'func asm2();',
    'func a()\nfunc b(x int) int',
    'func a(); func b()',
    'func asm2()\ntype T struct { a int }',
    'func asm2()\ntype F func(int) int',
    'func asm2()\nvar x = map[string]int{"a": 1}',
    'func asm2()\nvar (\n\tx = map[string]int{"a": 1}\n)',
    'func asm2()\nconst c = 1',
])
def test_only_the_functions_after_a_bodyless_declaration_are_reported(declaration):
    line = declaration.count('\n') + 3
    assert functions('package p\n' + declaration + FOLLOWING_FUNCTIONS) == [
        ('d', line, line + 5, 2), ('e', line + 6, line + 6, 1)]


def test_bodyless_declaration_on_the_line_of_the_next_function():
    assert functions('package p\nfunc a();' + FOLLOWING_FUNCTIONS.lstrip('\n')) == [
        ('d', 2, 7, 2), ('e', 8, 8, 1)]


def test_method_after_a_bodyless_declaration():
    assert functions('''package p
func asm2()
func (t *T) m(x int) int {
	if x > 0 { return 1 }
	return 0
}
''') == [('m', 3, 6, 2)]


def test_named_function_literal_after_a_bodyless_declaration():
    assert functions('''package p
func asm2()
var handler = func(a int) { if a > 0 { } }
func e() {}
''') == [('handler', 3, 3, 2), ('e', 4, 4, 1)]


@pytest.mark.parametrize('signature', [
    'func f() struct{ a int } {',
    'func f() interface{} {',
    'func f() func() int {',
    'func f() func(t T) m {',
    'func f() (\n\tn int,\n\terr error,\n) {',
])
def test_declaration_with_a_body_is_one_function(signature):
    end = signature.count('\n') + 4
    assert functions('package p\n' + signature + '\n\tpanic(0)\n}\nfunc e() {}\n') == [
        ('f', 2, end, 1), ('e', end + 1, end + 1, 1)]


@pytest.mark.parametrize('ending', ['', '\n', ';', ' // in asm_amd64.s\n'])
def test_bodyless_declaration_at_end_of_file_is_not_reported(ending):
    assert functions('package p\nfunc e() {}\nfunc asm2()' + ending) == [('e', 2, 2, 1)]


# As in plugin/plugin_dlopen.go and internal/syscall/unix/at_solaris.go of Go.
@pytest.mark.parametrize('source', [
    'package plugin\nfunc doInit(t []*initTask)\ntype initTask struct {\n}\n',
    'package unix\nfunc rawSyscall6(trap uintptr) (r1 uintptr)\nconst (\n\tAT_EACCESS = 0x4\n)\n',
], ids=['type', 'const'])
def test_outside_extension_drops_a_bodyless_declaration_before_a_last_type_or_const(source):
    analyzer = FileAnalyzer(get_extensions(['outside']))
    result = analyzer.analyze_source_code('p.go', source).function_list
    assert [f.name for f in result] == ['*global*']

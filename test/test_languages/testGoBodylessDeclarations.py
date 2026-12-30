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


SIGN = '''func sign(x int) int {
    if x < 0 {
        return -1
    }
    return 1
}
'''


@pytest.mark.parametrize('declaration', [
    'func runtimeNow() time.Time',
    'func getg() *g',
    'func timerChannel() <-chan time.Time',
    'func wrap() func() func(int)',
    'func done() chan struct{}',
    'func head() atomic.Pointer[node]',
    'func cpuid(op uint32) (\n    eax, ebx uint32,\n    err interface{ Error() string },\n)',
])
def test_bodyless_declaration_with_another_kind_of_result_is_not_reported(declaration):
    line = declaration.count('\n') + 3
    assert functions('package p\n' + declaration + '\n' + SIGN) == [('sign', line, line + 5, 2)]
    assert functions('package p\n' + SIGN + declaration) == [('sign', 2, 7, 2)]


@pytest.mark.parametrize('following, name', [
    ('type buffer [len([1]int{})]byte\nfunc reset() { }', 'reset'),
    ('type (\n    point struct { x, y int }\n    size int\n)\nfunc reset() { }', 'reset'),
    ('const words = len([1]int{})\nfunc reset() { }', 'reset'),
    ('func clear[T any](s []T) { s = nil }', 'clear'),
    ('func next() func() int { return nil }', 'next'),
    ('var handler func(int) = func(code int) { exit(code) }', 'handler'),
])
def test_function_of_any_kind_after_a_bodyless_declaration(following, name):
    line = following.count('\n') + 3
    assert functions('package p\nfunc fastrand() uint32\n' + following) == [(name, line, line, 1)]


@pytest.mark.parametrize('signature', [
    'func source() interface{ Read(p []byte) (int, error) } {',
    'func counters() (func() int, func(int)) {',
    'func hooks() map[string]func(code int) error {',
    'func split(\n    path string,\n) (\n    dir func() string,\n    err error,\n) {',
])
def test_function_with_another_kind_of_result_keeps_its_body(signature):
    name = signature[len('func '):signature.index('(')]
    end = signature.count('\n') + 4
    assert functions('package p\n' + signature + '\n    return\n}\n' + SIGN) == [
        (name, 2, end, 1), ('sign', end + 1, end + 6, 2)]


def test_last_function_keeps_its_body_when_extensions_read_ahead():
    analyzer = FileAnalyzer(get_extensions([read_ahead, read_ahead]))
    functions = analyzer.analyze_source_code('p.go', 'package p\nfunc reset() {}').function_list
    assert [f.name for f in functions] == ['reset']


def test_bodyless_declaration_counts_outside_functions_like_a_variable():
    def lines_and_tokens(declaration):
        analyzer = FileAnalyzer(get_extensions(['outside']))
        source = 'package p\n' + declaration + '\n' + SIGN
        return [(f.name, f.nloc, f.token_count)
                for f in analyzer.analyze_source_code('p.go', source).function_list]

    # Both declarations have one line and four tokens.
    assert lines_and_tokens('func seed()') == lines_and_tokens('var seed *uint32')


def test_semicolon_ends_a_bodyless_declaration_at_the_end_of_the_file():
    analyzer = FileAnalyzer(get_extensions(['outside']))
    functions = analyzer.analyze_source_code('p.go', 'package p\nfunc fastrand() uint32;').function_list
    assert [f.name for f in functions] == ['*global*']


@pytest.mark.parametrize('extensions_that_read_ahead', [0, 1, 2, 3, 4])
@pytest.mark.parametrize('source, expected', [
    ('func fastrand() uint32;', ['*global*']),
    ('func fastrand() uint32;\n', ['*global*']),
    ('func fastrand() uint32\nvar seed int', ['*global*']),
    ('// #lizard forgives\nfunc fastrand() uint32;', ['*global*']),
    ('func fastrand() uint32; // #lizard forgives', []),
    ('// #lizard forgive global\nfunc fastrand() uint32;', []),
    (SIGN + 'func fastrand() uint32;', ['sign', '*global*']),
], ids=['semicolon', 'line_break', 'variable', 'directive_before', 'directive_after',
        'directive_for_global', 'function_before'])
def test_outside_extension_reports_no_bodyless_declaration_when_others_read_ahead(
        source, expected, extensions_that_read_ahead):
    analyzer = FileAnalyzer(get_extensions(['outside'] + [read_ahead] * extensions_that_read_ahead))
    functions = analyzer.analyze_source_code('p.go', 'package p\n' + source).function_list
    assert [f.name for f in functions] == expected


def test_reading_ahead_keeps_the_size_of_the_code_outside_functions():
    def lines_and_tokens(*extensions):
        analyzer = FileAnalyzer(get_extensions(['outside', *extensions]))
        source = 'package p\nfunc fastrand() uint32;'
        return [(f.name, f.nloc, f.token_count)
                for f in analyzer.analyze_source_code('p.go', source).function_list]

    assert lines_and_tokens(read_ahead, read_ahead) == lines_and_tokens()


@pytest.mark.parametrize('held_tokens', range(15))
def test_outside_extension_keeps_the_parameters_when_others_read_ahead(held_tokens):
    analyzer = FileAnalyzer(get_extensions(['outside'] + [read_ahead] * held_tokens))
    functions = analyzer.analyze_source_code('p.go', """package p
func fastrand() uint32
func each(visit func(int, int)) {}
func seed(visit func(int, int));
func reset() {}""").function_list
    assert [(f.name, f.full_parameters) for f in functions] == [
        ('each', ['visit func int , int']), ('reset', []), ('*global*', [])]


def read_ahead(tokens, _reader):
    tokens = iter(tokens)
    previous = next(tokens)
    for token in tokens:
        yield previous
        previous = token
    yield previous


ALL = '/* #lizard forgives */'
CCN = '/* #lizard forgives(cyclomatic_complexity) */'
LENGTH = '/* #lizard forgives(length) */'


@pytest.mark.parametrize('extensions', [[], ['outside']], ids=['default', 'outside'])
@pytest.mark.parametrize('ending', ['', ';', '\nvar seed int'], ids=['open', 'semicolon', 'variable'])
@pytest.mark.parametrize('before, inside, after', [
    (ALL, '', ''), (CCN, '', ''),
    ('', ALL, ''), ('', CCN, ''), (ALL, CCN, ''), (ALL, ALL, ''), (CCN, ALL, ''),
    ('', '', ALL), ('', '', CCN), (ALL, '', ALL), (ALL, '', CCN), (CCN, '', ALL), (CCN, '', LENGTH),
    (ALL, CCN, ALL), ('', CCN, LENGTH), (LENGTH, ALL, CCN)])
def test_directive_after_a_bodyless_declaration_began_applies_to_the_next_function(
        before, inside, after, ending, extensions):
    other = 'func reset(n int) {}\n'
    # A function with a body spends the first directive in the same way.
    expected = [f for f in forgiven(
        f'{before}\nfunc fastrand() {{}}\n{inside}{after}\n{SIGN}{other}', extensions) if f[0] != 'fastrand']
    for held_tokens in range(15):
        assert forgiven(f'{before}\nfunc fastrand({inside}) uint32{ending}\n{after}\n{SIGN}{other}',
                        extensions, held_tokens) == expected, held_tokens


@pytest.mark.parametrize('source, expected', [
    (f'{ALL}\nfunc fastrand()\nfunc nanotime()\n{SIGN}', [('sign x int', [])]),
    (f'func fastrand()\n{ALL}\nfunc nanotime()\n{SIGN}', [('sign x int', [])]),
    (f'func fastrand()\n{CCN}\nfunc nanotime()\n{SIGN}', [('sign x int', [])]),
    (f'func fastrand()\nfunc nanotime()\n{ALL}\n{SIGN}', []),
    (f'func fastrand()\n{ALL}\nfunc nanotime()\n{CCN}\n{SIGN}',
     [('sign x int', ['cyclomatic_complexity'])]),
    (f'{SIGN}{ALL}\nfunc reset() {{}}', [('sign x int', [])]),
    (f'{SIGN}func reset() {{ {ALL} }}', [('sign x int', [])]),
    (f'func reset() {{}}\n{ALL}', [('reset', [])]),
], ids=['before_two', 'between_two', 'metric_between_two', 'after_two', 'after_each',
        'between_functions', 'in_a_body', 'at_the_end'])
def test_directive_has_the_same_owner_when_extensions_read_ahead(source, expected):
    for held_tokens in range(15):
        assert forgiven(source, [], held_tokens) == expected, held_tokens


@pytest.mark.parametrize('directive, expected', [
    (ALL, []), (CCN, [('*global*', ['cyclomatic_complexity'])])])
def test_directive_at_the_end_applies_to_the_code_outside_functions(directive, expected):
    for held_tokens in range(15):
        assert forgiven(f'func fastrand();\nfunc reset() {{}}\n{directive}', ['outside'], held_tokens) == [
            ('reset', [])] + expected, held_tokens


def test_enclosing_function_keeps_its_directive():
    # The reader takes this conversion as a declaration.
    source = 'func convert(f any) {\n    f = func(x int) int(f)\n    var y int\n}\n'
    assert forgiven(f'{ALL}\n{source}{SIGN}') == [('sign x int', [])]


def test_directive_on_the_line_of_a_result_with_braces():
    assert forgiven(f'func hash() [len([1]int{{}})]byte {ALL}\n{SIGN}') == [('sign x int', [])]


def test_directive_applies_when_an_extension_changes_the_tokens():
    def copies(tokens, _reader):
        return (''.join(list(token)) for token in tokens)

    def without_logs(tokens, _reader):
        return (token for token in tokens if token != 'log')

    source = f'func reset() {{\n    log.Print()\n    log.Print()\n    {ALL}\n}}\n{SIGN}'
    for extension in (copies, without_logs):
        assert forgiven(source, [extension]) == [('sign x int', [])], extension.__name__


def forgiven(source, extensions=(), held_tokens=0):
    analyzer = FileAnalyzer(get_extensions([*extensions] + [read_ahead] * held_tokens))
    functions = analyzer.analyze_source_code('p.go', 'package p\n' + source).function_list
    return [(f.long_name, sorted(f.forgiven_metrics)) for f in functions]

import pytest

from lizard import FileAnalyzer, get_extensions
from .testGo import get_go_function_list


# A declaration that Go implements in assembly or links to another package.
BODYLESS_DECLARATIONS = {
    'no_result': 'func procyield(cycles uint32)',
    'no_parameters': 'func publicationBarrier()',
    'name': 'func fastrand() uint32',
    'qualified_name': 'func runtimeNow() time.Time',
    'pointer': 'func getg() *g',
    'slice': 'func runtime_args() []string',
    'array': 'func sum(data []byte) [32]byte',
    'map': 'func environment() map[string][]string',
    'channel': 'func timerChannel() <-chan time.Time',
    'function': 'func hook() func(code int) error',
    'function_without_result': 'func cleanup() func()',
    'function_returning_a_function': 'func wrap() func() func(int)',
    'empty_struct': 'func token() struct{}',
    'struct': 'func bounds() struct{ low, high int }',
    'channel_of_structs': 'func done() chan struct{}',
    'interface': 'func source() interface{ Read(p []byte) (int, error) }',
    'generic_result': 'func head() atomic.Pointer[node]',
    'result_list': 'func mulWW(x, y Word) (z1, z0 Word)',
    'result_list_over_lines':
        'func cpuid(op uint32) (\n    eax, ebx uint32,\n    err interface{ Error() string },\n)',
    'parameters_over_lines': 'func memmove(\n    to, from unsafe.Pointer,\n    n uintptr,\n)',
    'method': 'func (d *digest) block(p []byte) int',
    'type_parameters': 'func load[T any, P interface{ *T }](p P) T',
    'semicolon': 'func fastrand() uint32;',
    'line_comment': 'func runtime_args() []string // in package runtime',
    'block_comment': 'func fastrand() uint32 /* see\n   the assembly */',
    'pragma': '//go:noescape\nfunc memequal(a, b unsafe.Pointer) bool',
    'two_in_a_row':
        'func addVV(z, x []Word) Word\n\n//go:noescape\nfunc subVV(z, x []Word) Word',
}

SIGN = '''func sign(x int) int {
    if x < 0 {
        return -1
    }
    return 1
}
'''


@pytest.mark.parametrize(
    'declaration', BODYLESS_DECLARATIONS.values(), ids=BODYLESS_DECLARATIONS)
def test_function_after_a_bodyless_declaration_keeps_its_own_result(declaration):
    before = 'package p\n' + declaration + '\n\n'
    assert measure(before + SIGN + 'func reset() {}\n') == [
        measured('sign', start=before.count('\n') + 1, lines=6, ccn=2),
        measured('reset', start=before.count('\n') + 7, lines=1, ccn=1)]


@pytest.mark.parametrize(
    'declaration', BODYLESS_DECLARATIONS.values(), ids=BODYLESS_DECLARATIONS)
def test_bodyless_declaration_at_the_end_of_the_file_is_not_reported(declaration):
    before = 'package p\n' + SIGN
    for end in ('', '\n'):
        assert measure(before + declaration + end) == [
            measured('sign', start=2, lines=6, ccn=2)]


@pytest.mark.parametrize('following', [
    'type point struct { x, y int }',
    'type visitor func(node int) bool',
    'type buffer [len([1]int{})]byte',
    'type (\n    point struct { x, y int }\n    size int\n)',
    'var sizes = map[string]int{"word": 8}',
    'var (\n    sizes = map[string]int{"word": 8}\n    limit int\n)',
    'const pageSize = 4096',
    'const words = len([1]int{})',
    'const (\n    pageSize = 4096\n)',
])
def test_declaration_after_a_bodyless_function_does_not_hide_the_next_function(following):
    before = 'package p\nfunc fastrand() uint32\n' + following + '\n'
    assert measure(before + SIGN) == [
        measured('sign', start=before.count('\n') + 1, lines=6, ccn=2)]


@pytest.mark.parametrize('following, name', [
    ('func (d *digest) reset() { d.n = 0 }', 'reset'),
    ('func clear[T any](s []T) { s = nil }', 'clear'),
    ('func next() func() int { return nil }', 'next'),
    ('var handler = func(code int) { exit(code) }', 'handler'),
    ('var handler func(int) = func(code int) { exit(code) }', 'handler'),
])
def test_function_of_any_kind_after_a_bodyless_declaration(following, name):
    assert measure('package p\nfunc fastrand() uint32\n' + following) == [
        measured(name, start=3, lines=1, ccn=1)]


def test_functions_on_one_line_after_a_semicolon():
    assert measure('package p\nfunc fastrand() uint32; ' + SIGN) == [
        measured('sign', start=2, lines=6, ccn=2)]


@pytest.mark.parametrize('signature', [
    'func bounds() struct{ low, high int } {',
    'func source() interface{ Read(p []byte) (int, error) } {',
    'func value() interface{} {',
    'func counter() func() int {',
    'func counter() func(d digest) reset {',
    'func counters() (func() int, func(int)) {',
    'func hooks() map[string]func(code int) error {',
])
def test_function_with_a_braced_or_function_result_keeps_its_body(signature):
    name = signature[len('func '):signature.index('(')]
    assert measure('package p\n' + signature + '\n    if ready { }\n    return nil\n}\n' + SIGN) == [
        measured(name, start=2, lines=4, ccn=2),
        measured('sign', start=6, lines=6, ccn=2)]


def test_signature_over_lines_keeps_its_body():
    assert measure('''package p
func split(
    path string,
) (
    dir func() string,
    err error,
) {
    if path == "" { }
    return
}
''' + SIGN) == [measured('split', start=2, lines=9, ccn=2),
                measured('sign', start=11, lines=6, ccn=2)]


def test_forgives_directive_before_a_bodyless_declaration_applies_to_it_only():
    result = measure('package p\n// #lizard forgives\nfunc fastrand() uint32\n' + SIGN)
    assert [f['name'] for f in result] == ['sign']


def test_forgives_directive_after_a_bodyless_declaration_applies_to_the_next_function():
    result = measure('package p\nfunc fastrand() uint32\n// #lizard forgives\n'
                     + SIGN + 'func reset() {}\n')
    assert [f['name'] for f in result] == ['reset']


def test_forgives_directive_inside_the_next_function_applies_to_that_function():
    result = measure('package p\nfunc fastrand() uint32\n'
                     'func sign(x int) int {\n    // #lizard forgives\n    return x\n}\n'
                     'func reset() {}\n')
    assert [f['name'] for f in result] == ['reset']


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


def measure(source):
    return [measured(f.name, start=f.start_line, lines=f.end_line - f.start_line + 1,
                     ccn=f.cyclomatic_complexity)
            for f in get_go_function_list(source)]


def measured(name, start, lines, ccn):
    return {'name': name, 'start': start, 'lines': lines, 'ccn': ccn}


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

    source = f'func reset() {{\n    log.Print()\n    {ALL}\n    log.Print()\n}}\n{SIGN}'
    for extension in (copies, without_logs):
        assert forgiven(source, [extension]) == [('sign x int', [])], extension.__name__


def forgiven(source, extensions=(), held_tokens=0):
    analyzer = FileAnalyzer(get_extensions([*extensions] + [read_ahead] * held_tokens))
    functions = analyzer.analyze_source_code('p.go', 'package p\n' + source).function_list
    return [(f.long_name, sorted(f.forgiven_metrics)) for f in functions]

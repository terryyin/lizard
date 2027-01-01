"""Nested structures of Kotlin guards without braces."""
import pytest

from lizard import FileAnalyzer, get_extensions


def test_guards_on_consecutive_lines_are_siblings():
    source = '''
suspend fun ByteReadChannel.skipCrLf() {
    if (readByte() != CR) throw IOException("Expected CR")
    if (readByte() != LF) throw IOException("Expected LF")
}
'''

    assert nested_structures(source) == [('skipCrLf', 1)]


@pytest.mark.parametrize('guard', [
    'throw error',
    'throw errors.closed',
    'throw IllegalStateException("Port ${ports[0]} is closed")',
    'return null',
    'return `in`',
    'return -1',
    'return 1.5',
    'return "closed"',
    'return "${host}:closed"',
    'return ports[0]',
    'return order?.total',
    'return load(first, second)',
    'return ports.filter(isOpen).size',
    'return first or second(1)',
    'return first == second',
    'return total - discount',
    'return first..last',
    'return order ?: first',
    'return (names as Set<String>).first()',
    'continue',
    'break',
])
def test_a_guard_ends_before_the_next_if(guard):
    source = f'''
fun check() {{
    while (isRunning) {{
        if (isClosed) {guard}
        if (isEmpty)
            {guard}
        if (isFull) {guard} // no space
        if (isReady) start()
    }}
}}
'''

    assert nested_structures(source) == [('check', 2)]


@pytest.mark.parametrize('body', [
    'if (a) return x or\n        if (b) { 1 } else { 2 }',
    'if (a) return 1or\n        if (b) { 1 } else { 2 }',
    'if (a) return 0x1For\n        if (b) { 1 } else { 2 }',
    'if (a) return 1fL\n        if (b) { 1 } else { 2 }',
    'if (a) return 1e-2L\n        if (b) { 1 } else { 2 }',
    'if (a) return f() or\n        if (b) { 1 } else { 2 }',
    'if (a) return x!! or\n        if (b) { 1 } else { 2 }',
    'if (a) return f()!! or\n        if (b) { 1 } else { 2 }',
    'if (a) return x as Set<Int> union\n        if (b) { c } else { d }',
    'if (a) return x +\n        if (b) { 1 } else { 2 }',
    'if (a) return x ?:\n        if (b) { 1 } else { 2 }',
    'if (a) return if (b) { 1 } else { 2 }',
    'if (a) return /* note */ if (b) { 1 } else { 2 }',
    'if (a) return /* note\n */ if (b) { 1 } else { 2 }',
    'if (a) return x == y or\n        if (b) { 1 } else { 2 }',
    'if (a) return throw if (b) { c } else { d }',
    'if (a) throw\n        if (b) { c } else { d }',
    'if (a) return in\n        if (b) { c } else { d }',
    'if (a) return is\n        if (b) { c } else { d }',
    'if (a) return as\n        if (b) { c } else { d }',
    'if (a) return f(if (b) { 1 } else { 2 })',
    'if (a) return f(x, if (b) { 1 } else { 2 })',
    'if (a) return "${if (b) { 1 } else { 2 }}"',
    'if (a) return listOf if (b) { 1 } else { 2 }, 3)',
    'if (a) return x) + f(0\n        if (b) { 1 } else { 2 })',
    'return (if (a) return\n        if (b) { 1 } else { 2 } else { 3 })',
    'if (a) throw @Suppress("X")\n        if (b) { c } else { d }',
])
def test_an_if_inside_a_guard_is_nested(body):
    source = f'fun check() {{\n    {body}\n}}\n'

    assert nested_structures(source) == [('check', 2)]


def test_a_guard_ends_before_an_if_after_an_assignment():
    source = '''
fun check() {
    if (isClosed) return port
    val first = ports
    if (isEmpty) return first
}
'''

    assert nested_structures(source) == [('check', 1)]


def test_a_loop_with_a_guard_does_not_contain_the_next_if():
    source = '''
fun check() {
    for (order in orders) if (order.isPaid) return order
    if (isEmpty) return null
}
'''

    assert nested_structures(source) == [('check', 2)]


def test_a_guard_in_a_template_keeps_the_guard_around_it():
    source = '''
fun check() {
    if (a) throw Closed("${run { if (b) return c }}")
    if (d) return e
}
'''

    assert nested_structures(source) == [('check', 2)]


@pytest.mark.parametrize('dots', ['..', '.'])
def test_an_if_after_a_range_does_not_end_the_guard(dots):
    source = f'''
fun check(): IntRange {{
    if (a) return 1{dots}if (b)
        if (c) {{ 2 }} else 3 else 4
    return 0..0
}}
'''

    assert nested_structures(source) == [('check', 3)]


def test_a_lambda_after_a_range_keeps_the_structure_around_the_guard():
    source = '''
fun check(): IntRange {
    if (a) {
        if (b) return 1..{ 2 }()
        if (c) { if (d) return 3..4 }
    }
    return 0..0
}
'''

    assert nested_structures(source) == [('check', 3)]


@pytest.mark.parametrize('guard', [
    'throw Closed(',
    'return order.',
    'return order?.',
    'return 1..',
])
def test_an_unfinished_guard_does_not_reach_the_next_function(guard):
    source = f'''
fun check() {{
    if (a) {guard}
}}
fun next() {{
    if (b) return c
    if (d) return e
}}
'''

    assert nested_structures(source) == [('check', 1), ('next', 1)]


def test_an_unfinished_template_after_a_guard_keeps_the_function_before_it():
    source = 'fun check() { if (a) f() }\nfun last() { "${ if (b) return c /* note */'

    assert nested_structures(source)[0] == ('check', 1)


def nested_structures(source):
    analyzer = FileAnalyzer(get_extensions(['ns']))
    functions = analyzer.analyze_source_code('Order.kt', source).function_list
    return [(function.name, function.max_nested_structures) for function in functions]

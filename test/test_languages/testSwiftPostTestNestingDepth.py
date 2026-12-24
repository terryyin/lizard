import pytest

from lizard import FileAnalyzer, get_extensions


def test_repeat_while_owns_its_body():
    source = """\
func plain(_ retry: () -> Bool, _ online: Bool, _ enabled: Bool, _ pending: Bool) {
    repeat { if retry() { break } } while online && enabled && pending
}

func grouped(_ retry: () -> Bool, _ online: Bool, _ enabled: Bool, _ pending: Bool) {
    repeat { if retry() { break } } while (online && enabled && pending)
}

func repeatBody(_ retry: () -> Bool, _ online: Bool, _ pending: Bool) {
    repeat { if retry() { if online { break } } } while pending
}

func whileBody(_ retry: () -> Bool, _ online: Bool, _ pending: Bool) {
    while pending { if retry() { if online { break } } }
}

func afterRepeat(_ retry: () -> Bool, _ online: Bool, _ enabled: Bool, _ pending: Bool) {
    repeat { if retry() { break } } while online &&
        enabled && pending
    if enabled { if online { _ = retry() } }
}

func afterTypeTest(_ run: () -> Void, _ status: Any, _ online: Bool) {
    repeat { run() } while status is Optional<Bool>
    if online { if online { run() } }
}

func withTrailingCallback(_ run: () -> Void, _ online: Bool, _ entries: [Bool]) {
    repeat { run() } while entries.contains { $0 && online } && online
    if online { if online { run() } }
}

func siblings(_ poll: () -> Void, _ online: Bool, _ enabled: Bool) {
    repeat { poll() } while online
    if enabled { poll() }
    repeat { poll() }
    while online
    while enabled { poll() }
}

func memberCall(_ job: Job, _ online: Bool) {
    job.repeat { online }
    while online { break }
}
"""
    functions = FileAnalyzer(get_extensions(['nd'])).analyze_source_code('Retry.swift', source).function_list
    assert [(function.name, function.max_nesting_depth) for function in functions] == [
        ('plain', 2), ('grouped', 2), ('repeatBody', 3), ('whileBody', 3), ('afterRepeat', 2),
        ('afterTypeTest', 2), ('withTrailingCallback', 2), ('siblings', 1), ('memberCall', 1),
    ]


def test_repeat_tail_keeps_generic_commas_and_trailing_closure_operators():
    source = """\
func typeAndFlags(_ poll: () -> Void, _ value: Any, _ connected: Bool, _ enabled: Bool, _ pending: Bool) {
    repeat { poll() } while value is Result<Bool, any Error> && connected && enabled && pending
}

func groupedTypeAndFlags(_ poll: () -> Void, _ value: Any, _ connected: Bool, _ enabled: Bool, _ pending: Bool) {
    repeat { poll() } while (value is Result<Bool, any Error> && connected && enabled && pending)
}

func closureAndFlags(_ poll: () -> Void, _ values: [Bool], _ ready: Bool, _ enabled: Bool, _ pending: Bool) {
    repeat { poll() } while ready && values.contains {
        $0
    } && enabled && pending
}

func trailingOperator(_ poll: () -> Void, _ first: Bool, _ ready: Bool, _ active: Bool) {
    repeat { poll() } while first &&
        ready && active
    if ready { if active { poll() } }
}

func siblingOnLine(_ poll: () -> Void, _ ready: Bool, _ active: Bool) {
    repeat { poll() } while ready && active; if ready { if active { poll() } }
}

func nestedRepeat(_ poll: () -> Void, _ ready: Bool, _ active: Bool) {
    repeat {
        repeat {
            if ready { if active { break } }
        } while ready && active
    } while active && ready
}

func tailAfterClosure(_ poll: () -> Void, _ entries: [Bool], _ ready: Bool,
                      _ enabled: Bool, _ cached: Bool, _ connected: Bool) {
    repeat { poll() } while ready && entries.contains {
        $0
    } && enabled && cached && connected
}

func groupedTailAfterClosure(_ poll: () -> Void, _ entries: [Bool], _ ready: Bool,
                             _ enabled: Bool, _ cached: Bool, _ connected: Bool) {
    repeat { poll() } while (ready && entries.contains {
        $0
    } && enabled && cached && connected)
}

func multilineType(_ poll: () -> Void, _ value: Any, _ connected: Bool,
                   _ enabled: Bool, _ pending: Bool) {
    repeat { poll() } while value is Result<
        Bool,
        any Error
    > && connected && enabled && pending
    if connected { if enabled { poll() } }
}
"""
    functions = FileAnalyzer(get_extensions(['nd'])).analyze_source_code('Retry.swift', source).function_list
    assert [(function.name, function.max_nesting_depth) for function in functions] == [
        ('typeAndFlags', 1), ('groupedTypeAndFlags', 1), ('closureAndFlags', 1),
        ('trailingOperator', 2), ('siblingOnLine', 2), ('nestedRepeat', 4),
        ('tailAfterClosure', 1), ('groupedTailAfterClosure', 1), ('multilineType', 2),
    ]


def test_repeat_condition_continues_at_a_leading_operator():
    source = """\
func poll(_ jobs: [Bool], _ enabled: Bool) {
    repeat { print("poll") } while enabled
        && jobs.contains { job in
            if !job { return false }
            return enabled
        }
    if enabled { print("done") }
}
func next(_ ready: Bool) { if ready { print("next") } }
"""
    functions = FileAnalyzer(get_extensions(['nd'])).analyze_source_code('Retry.swift', source).function_list
    assert [(function.name, function.max_nesting_depth) for function in functions] == [('poll', 2), ('next', 1)]


@pytest.mark.parametrize('kind, operator, start, comparison, depth', [
    ('Int', '&', '0', ' != 0', 2), ('Int', '|', '0', ' != 0', 2), ('Int', '^', '0', ' != 0', 2),
    ('Int', '<<', '0', ' != 0', 2), ('Queue', '===', 'flags', '', 2), ('Queue', '!==', 'flags', '', 2),
    ('Bool', '&&', 'true', '', 2), ('Int?', '??', '0', ' != 0', 2), ('Any', 'as? Int ??', '0', ' != 0', 2),
    ('Bool', '? true :', 'false', '', 3)])
@pytest.mark.parametrize('line_break', ['\n        {} ', ' {}\n        '])
def test_repeat_condition_continues_on_either_side_of_an_operator(
        kind, operator, start, comparison, depth, line_break):
    source = """\
class Queue {}
func poll(_ jobs: [Int], _ flags: %s) {
    repeat { print("poll") } while flags%sjobs.reduce(%s) { total, job in
        if job < 0 { return total }
        return total
    }%s
    if jobs.isEmpty { print("done") }
}
func next(_ ready: Bool) { if ready { print("next") } }
""" % (kind, line_break.format(operator), start, comparison)
    functions = FileAnalyzer(get_extensions(['nd'])).analyze_source_code('Retry.swift', source).function_list
    assert [(function.name, function.max_nesting_depth) for function in functions] == [('poll', depth), ('next', 1)]


def test_repeat_condition_continues_after_a_forced_try():
    source = """\
func retry(_ jobs: [Bool], _ check: (Bool) throws -> Bool) {
    repeat { print("poll") } while try!
        jobs.contains { job in
            if !job { return false }
            return try check(job)
        }
}
func next(_ ready: Bool) { if ready { print("next") } }
"""
    functions = FileAnalyzer(get_extensions(['nd'])).analyze_source_code('Retry.swift', source).function_list
    assert [(function.name, function.max_nesting_depth) for function in functions] == [('retry', 2), ('next', 1)]


def test_repeat_condition_keeps_a_trailing_closure_on_the_next_line():
    source = """\
func drain(_ jobs: inout [Bool])
{
    repeat
    {
        jobs.removeFirst()
    } while jobs.contains
    { ready in
        if ready { return true }
        return false
    }
    if jobs.isEmpty { print("drained") }
}
func next(_ ready: Bool) { if ready { print("next") } }
"""
    functions = FileAnalyzer(get_extensions(['nd'])).analyze_source_code('Retry.swift', source).function_list
    assert [(function.name, function.max_nesting_depth) for function in functions] == [('drain', 2), ('next', 1)]

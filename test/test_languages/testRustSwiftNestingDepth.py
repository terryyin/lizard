from lizard import FileAnalyzer, get_extensions, line_counter


def nesting_depth(filename, source):
    functions = FileAnalyzer(get_extensions(['nd'])).analyze_source_code(filename, source).function_list
    return [(function.name, function.max_nesting_depth) for function in functions]


def test_rust_conditions_keep_their_level_across_expression_blocks():
    source = """\
pub struct Job { pub ready: bool }

pub fn ready(online: bool, enabled: bool, cached: bool, force: bool) -> bool {
    if online && enabled || cached && force { return true; }
    false
}
pub fn with_block(online: bool, enabled: bool, cached: bool) -> bool {
    if online && { let job = Job { ready: enabled }; job.ready } && cached {
        if enabled { return true; }
    }
    false
}
pub fn with_callback(online: bool, jobs: &[Job], cached: bool, force: bool) -> bool {
    if online && jobs.iter().any(|job| {
        if cached { return true; }
        job.ready
    }) && !cached || force {
        return true;
    }
    false
}
pub fn with_body(eligible: bool, cached: bool, online: bool, blocked: bool) -> bool {
    if eligible && cached {
        return online && !blocked;
    }
    false
}
pub fn while_ready(online: bool, enabled: bool, cached: bool, force: bool) {
    while online && (enabled || cached) && !force { break; }
}

pub enum Status { Running { ready: bool }, Finished }

pub fn with_pattern(online: bool, job: Status, cached: bool) -> bool {
    if let Status::Running { ready } = job && online && ready && !cached {
        return true;
    }
    false
}
pub fn with_match(online: bool, status: Status, cached: bool) -> bool {
    if online && match status {
        Status::Running { ready } => ready,
        Status::Finished => false,
    } && cached {
        if online { return true; }
    }
    false
}
pub fn with_nested_condition(online: bool, cached: bool, force: bool) -> bool {
    if (if online { cached } else { force }) && online && !force {
        if cached { return true; }
    }
    false
}
pub fn check_struct(online: bool, ready: bool, cached: bool) -> bool {
    if (Job { ready: online && ready && cached }).ready { return true; }
    false
}
pub fn struct_before_body(online: bool, ready: bool, cached: bool) -> bool {
    if (Job { ready: online && ready && cached }).ready {
        if online { return true; }
    }
    false
}
pub fn check_tail(online: bool, ready: bool, cached: bool) -> bool {
    if { let active = ready || !cached; online && active && cached } { return true; }
    false
}
pub fn tail_before_body(online: bool, ready: bool, cached: bool) -> bool {
    if { let active = ready || !cached; online && active && cached } {
        if online { return true; }
    }
    false
}
"""
    assert nesting_depth('jobs.rs', source) == [
        ('ready', 1), ('with_block', 2), ('with_callback', 2),
        ('with_body', 1), ('while_ready', 1), ('with_pattern', 1),
        ('with_match', 2), ('with_nested_condition', 2),
        ('check_struct', 1), ('struct_before_body', 2),
        ('check_tail', 1), ('tail_before_body', 2),
    ]


def test_rust_value_blocks_keep_the_condition_level():
    source = """\
pub fn unsafe_condition(flag: *const bool, enabled: bool, stop: bool) -> bool {
    if unsafe { *flag && enabled } {
        if stop { return true; }
    }
    false
}

pub fn grouped_condition(online: bool, enabled: bool, stop: bool) -> bool {
    if ({ let ready = online && enabled; ready && online }) {
        if stop { return true; }
    }
    false
}

pub fn grouped_while(online: bool, enabled: bool, stop: bool) {
    while (({ online && enabled })) {
        if stop { break; }
    }
}

pub fn unsafe_then_test(flag: *const bool, enabled: bool, stop: bool) -> bool {
    if unsafe { *flag && enabled } && enabled {
        if stop { return true; }
    }
    false
}

fn evaluate(ready: impl Fn() -> bool) -> bool { ready() }

pub fn callback_predicate(flag: *const bool, enabled: bool, stop: bool) -> bool {
    if evaluate(|| unsafe { *flag && enabled }) {
        if stop { return true; }
    }
    false
}
"""
    assert nesting_depth('jobs.rs', source) == [
        ('unsafe_condition', 2), ('grouped_condition', 2), ('grouped_while', 2),
        ('unsafe_then_test', 2), ('evaluate', 0), ('callback_predicate', 2),
    ]


def test_swift_conditions_keep_their_level_across_closures():
    source = """\
struct Job { let ready: Bool }

func ready(_ online: Bool, _ enabled: Bool, _ cached: Bool, _ force: Bool) -> Bool {
    if online && enabled || cached && force { return true }
    return false
}
func withClosure(_ online: Bool, _ jobs: [Job], _ cached: Bool) -> Bool {
    if online && jobs.contains { job in
        job.ready
    } && !cached {
        if cached { return true }
    }
    return false
}
func withCallback(_ online: Bool, _ jobs: [Job], _ cached: Bool, _ force: Bool) -> Bool {
    if online && jobs.contains(where: { job in
        if cached { return true }
        return job.ready
    }) && !cached || force {
        return true
    }
    return false
}
func withBody(_ eligible: Bool, _ cached: Bool, _ online: Bool, _ blocked: Bool) -> Bool {
    if eligible && cached {
        return online && !blocked
    }
    return false
}
func whileReady(_ online: Bool, _ enabled: Bool, _ cached: Bool, _ force: Bool) {
    while online && (enabled || cached) && !force { break }
}
func separateStatement(_ a: Bool, _ b: Bool, _ c: Bool, _ d: Bool, _ ping: () -> Void) {
    if a && b { ping() }
    (ping)()
    if c && d { ping() }
}
func standaloneBeforeCondition(_ waiting: Bool, _ online: Bool, _ cached: Bool) -> Bool {
    assert(waiting && online)
    if waiting {
        if [cached].contains(where: { $0 }) {
            if online { return true }
        }
    }
    return false
}
extension Job {
    func `repeat`(_ action: () -> Void) { action() }
}
func afterMember(_ job: Job, _ online: Bool, _ cached: Bool, _ ready: Bool) {
    job.repeat {}
    while online && cached && ready { break }
}
func chainAfterClosure(_ jobs: [Bool], _ online: Bool, _ cached: Bool) {
    if jobs.contains { $0 } {
        if online { return }
    } else if jobs.allSatisfy { $0 } {
        if cached { return }
    } else {
        if online { return }
    }
    if cached { return }
}
"""
    assert nesting_depth('Jobs.swift', source) == [
        ('ready', 1), ('withClosure', 2), ('withCallback', 2),
        ('withBody', 1), ('whileReady', 1), ('separateStatement', 1),
        ('standaloneBeforeCondition', 3), ('`repeat`', 0), ('afterMember', 1),
        ('chainAfterClosure', 2),
    ]


def test_rust_unary_and_let_blocks_keep_the_condition_level():
    source = """\
pub fn negated_block(ready: bool, cached: bool, retry: bool) -> bool {
    if !{ ready && cached } {
        if retry { return true; }
    }
    false
}

pub fn negated_group(ready: bool, cached: bool, retry: bool) -> bool {
    if !({ ready && cached }) {
        if retry { return true; }
    }
    false
}

pub fn block_with_sibling(ready: bool, cached: bool, retry: bool) -> bool {
    if {
        let _active = ready && cached;
        let _pending = cached && retry;
        ready
    } {
        if retry { return true; }
    }
    false
}

pub fn bare_block_operand(ready: bool, cached: bool, online: bool, retry: bool) -> bool {
    if ready && { cached && online && retry } {
        if retry { return true; }
    }
    false
}

pub fn let_condition_block(ready: bool, cached: bool, retry: bool) -> bool {
    if let true = { ready && cached } {
        if retry { return true; }
    }
    false
}

pub fn label_condition(ready: bool, cached: bool, retry: bool) -> bool {
    if 'check: {
        let active = ready && cached;
        break 'check active;
    } {
        if retry { return true; }
    }
    false
}

pub fn nested_operand(ready: bool, cached: bool, retry: bool) -> bool {
    if ready == if cached { true } else { false } {
        if retry { return true; }
    }
    false
}

pub fn sibling(ready: bool, retry: bool) -> bool {
    if { ready } { return true; }
    if retry { return true; }
    false
}
"""
    assert nesting_depth('retry.rs', source) == [
        ('negated_block', 2), ('negated_group', 2), ('block_with_sibling', 2),
        ('bare_block_operand', 2), ('let_condition_block', 2), ('label_condition', 2),
        ('nested_operand', 2), ('sibling', 1),
    ]


def test_rust_guard_level_ends_with_its_match():
    source = """\
pub fn report(online: bool, cached: bool, job: Option<bool>) {
    if online {
        match job {
            Some(ready) if ready => println!("ready"),
            _ => (),
        }
    }
    if cached { if online { println!("cached"); } }
}
pub fn next(online: bool) { if online { println!("online"); } }
"""
    assert nesting_depth('jobs.rs', source) == [('report', 2), ('next', 1)]


def test_swift_repeat_condition_is_not_a_loop_header():
    source = """\
func poll(_ done: Bool, _ ready: Bool, _ retry: Bool) {
    repeat { print("poll") } while !done
    if ready { print("ready") }
    while retry { if done { break } }
}
func next(_ ready: Bool) { if ready { print("next") } }
"""
    assert nesting_depth('Poll.swift', source) == [('poll', 2), ('next', 1)]


def test_swift_repeat_can_start_a_file():
    source = """\
repeat { print("Again?") } while readLine().map { $0 == "y" } ?? false
if CommandLine.arguments.count > 1 { print("Done") }
"""
    extensions = get_extensions(['nd', 'outside'])
    functions = FileAnalyzer(extensions).analyze_source_code('main.swift', source).function_list
    assert [(function.name, function.max_nesting_depth) for function in functions] == [('*global*', 1)]


def test_conditions_continue_across_newline_tokens():
    sources = {
        'jobs.rs': """\
fn run() {
    if true &&
        { true } { if true {} }
}
""",
        'Jobs.swift': """\
func run(_ done: Bool) {
    repeat
    { print("run") } while readLine().map { $0 == "y" } ?? false
    if done { print("done") }
}
""",
    }
    extensions = get_extensions(['nd'])
    # Lines are normally counted, and their newline tokens dropped, before the nesting depth.
    extensions.insert(extensions.index(line_counter), extensions.pop())
    result = {
        filename: FileAnalyzer(extensions).analyze_source_code(filename, source).function_list[0].max_nesting_depth
        for filename, source in sources.items()}
    assert result == {'jobs.rs': 2, 'Jobs.swift': 1}

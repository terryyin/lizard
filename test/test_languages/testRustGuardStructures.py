from lizard import FileAnalyzer, get_extensions


def test_a_guard_level_ends_with_its_arm():
    source = """\
pub fn run(mode: Mode, threads: usize) -> bool {
    match mode {
        Mode::Search(_) if threads == 0 => false,
        Mode::Search(level) if threads == 1 => search(level),
        Mode::Search(level) => search_parallel(level),
        Mode::Files if threads == 1 => files(),
        Mode::Files => files_parallel(),
    }
}
pub fn later_arm(mode: Mode, threads: usize) -> bool {
    match mode {
        Mode::Search(_) if threads == 0 => false,
        Mode::Search(level) => {
            if level > 1 { log(level); }
            search(level)
        }
        Mode::Files => if threads == 1 { files() } else { files_parallel() },
    }
}
pub fn guard_forms(modes: (Mode, Mode), last: Option<usize>, threads: usize) -> bool {
    match modes {
        (Mode::Files, _) | (_, Mode::Files)
            if threads == 1
                && last.is_none() =>
            files(),
        (Mode::Search(_), _) if matches!(last, Some(1..)) => search(1),
        (Mode::Search(1..), _) if (threads > 1) => search(2),
        _ if threads == 2 => search(3),
        _ => false,
    }
}
"""
    assert nested_structures(source) == [('run', 2), ('later_arm', 2), ('guard_forms', 2)]


def test_a_guard_contains_the_structures_of_its_arm():
    source = """\
pub fn block_arm(mode: Mode, threads: usize) -> bool {
    match mode {
        Mode::Search(level) if threads == 1 => {
            if level > 1 { log(level); }
            search(level)
        }
        _ => false,
    }
}
pub fn after_commas(mode: Mode, threads: usize) -> usize {
    match mode {
        Mode::Search(level) if threads == 1 => add(level, 1, if level > 1 { 2 } else { 3 }),
        _ => 0,
    }
}
pub fn after_subject_commas(mode: Mode, threads: usize) -> usize {
    match mode {
        Mode::Search(level) if threads == 1 => match add(level, 1, 2) { 3 => 1, _ => 2 },
        _ => 0,
    }
}
pub fn nested_match(mode: Mode, threads: usize) -> usize {
    match mode {
        Mode::Search(level) if threads == 1 => match level {
            1 if threads == 2 => 1,
            2 if threads == 3 => 2,
            _ => 3,
        },
        Mode::Files if threads == 2 => 4,
        _ => 0,
    }
}
"""
    assert nested_structures(source) == [
        ('block_arm', 3), ('after_commas', 3), ('after_subject_commas', 3), ('nested_match', 4)]


def nested_structures(source):
    functions = FileAnalyzer(get_extensions(['ns'])).analyze_source_code('jobs.rs', source).function_list
    return [(function.name, function.max_nested_structures) for function in functions]

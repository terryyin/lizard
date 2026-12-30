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
pub fn pattern_ends(byte: u8, base: usize, line: Line) -> usize {
    match byte {
        b'a' if base > 10 => return 1,
        b'b'..=b'f' if base > 11 => return 2,
        b'x'..=b'z' if base > 12 => return 3,
        _ => {}
    }
    match line {
        Line::Text("end") if base > 10 => 1,
        Line::Range { start, .. } if base > start => 2,
        Line::Range { end, .. } if base > end => 3,
        _ => 0,
    }
}
"""
    assert nested_structures(source) == [
        ('run', 2), ('later_arm', 2), ('guard_forms', 2), ('pattern_ends', 2)]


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
pub fn operand(mode: Mode, threads: usize) -> usize {
    match mode {
        Mode::Search(level) if threads == 1 => 1 + if level > 1 { 2 } else { 3 },
        _ => 0,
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
        Mode::Search(level) if threads == 1 => match add(level, 1, 2) { 3 if threads == 1 => 1, _ => 2 },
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
        ('block_arm', 3), ('operand', 3), ('after_commas', 3),
        ('after_subject_commas', 4), ('nested_match', 4)]


def test_an_if_in_the_body_of_an_arm_is_not_a_guard():
    source = """\
pub fn raw_place(mode: Mode, threads: usize) -> usize {
    match mode {
        Mode::Search(level) if threads == 1 => *&mut if level > 1 { 2 } else { 3 },
        _ => 0,
    }
}
pub fn break_label(mode: Mode, threads: usize) -> usize {
    'search: {
        match mode {
            Mode::Search(level) if threads == 1 => break 'search if level > 1 { 2 } else { 3 },
            _ => 0,
        }
    }
}
pub fn range_end(mode: Mode, threads: usize) -> Range<usize> {
    match mode {
        Mode::Search(level) if threads == 1 => 0..if level > 1 { 2 } else { 3 },
        _ => 0..1,
    }
}
pub fn range_after_commas(mode: Mode, threads: usize) -> Range<usize> {
    match mode {
        Mode::Search(level) if threads == 1 => add::<usize, usize>(level)..if level > 1 { 2 } else { 3 },
        _ => 0..1,
    }
}
pub fn character_guards(letter: char, threads: usize) -> usize {
    match letter {
        'a' if threads == 1 => 1,
        'b' if threads == 2 => 2,
        '\\'' if threads == 3 => 3,
        _ => 0,
    }
}
pub fn range_guards(level: usize, threads: usize) -> usize {
    match level {
        0 if threads == 1 => 1,
        2..5 if threads == 2 => 2,
        mut limit if threads == 3 => { limit += 1; limit }
        ref limit if threads == 4 => *limit,
        _ => 0,
    }
}
pub fn accented_guards(letter: Option<char>, threads: usize) -> usize {
    match letter {
        None if threads == 1 => 1,
        Some('é') if threads == 2 => 2,
        _ => 0,
    }
}
pub fn grouped_guards(level: Option<usize>, threads: usize) -> usize {
    match level {
        #[cfg(unix)]
        Some(1) if threads == 1 => 1,
        #[cfg(windows)]
        Some(1) if threads == 2 => 2,
        Option::Some::<usize>(2) if threads == 3 => 3,
        level!(3) if threads == 4 => 4,
        (Some(4)) if threads == 5 => 5,
        _ => 0,
    }
}
"""
    assert nested_structures(source) == [
        ('raw_place', 3), ('break_label', 3), ('range_end', 3),
        ('range_after_commas', 3), ('character_guards', 2), ('range_guards', 2),
        ('accented_guards', 2), ('grouped_guards', 2)]


def test_an_if_after_a_macro_variable_is_not_a_guard():
    source = """\
macro_rules! search_jobs {
    ($operator:tt, $search:lifetime) => {
        pub fn macro_operator(mode: Mode, threads: usize) -> usize {
            match mode {
                Mode::Search(level) if threads == 1 => 1 $operator if level > 1 { 2 } else { 3 },
                _ => 0,
            }
        }
        pub fn macro_match_subject(mode: Mode, threads: usize) -> usize {
            match mode {
                Mode::Search(level) if threads == 1 => match 1 $operator if level > 1 { 2 } else { 3 } { _ => 4 },
                _ => 0,
            }
        }
        pub fn macro_label(mode: Mode, threads: usize) -> usize {
            $search: {
                match mode {
                    Mode::Search(level) if threads == 1 => break $search if level > 1 { 2 } else { 3 },
                    _ => 0,
                }
            }
        }
    };
}
search_jobs!(+, 'search);
macro_rules! define_search {
    ($dollar:tt) => {
        macro_rules! nested_search {
            ($dollar operator:tt) => {
                pub fn nested_operator(mode: Mode, threads: usize) -> usize {
                    match mode {
                        Mode::Search(level) if threads == 1 => 1 $dollar operator if level > 1 { 2 } else { 3 },
                        _ => 0,
                    }
                }
            };
        }
    };
}
define_search!($);
nested_search!(+);
macro_rules! define_keyword_search {
    ($mut:tt) => {
        macro_rules! keyword_search {
            ($mut operator:tt) => {
                pub fn keyword_variable(mode: Mode, threads: usize) -> usize {
                    match mode {
                        Mode::Search(level) if threads == 1 => 1 $mut operator if level > 1 { 2 } else { 3 },
                        _ => 0,
                    }
                }
            };
        }
    };
}
define_keyword_search!($);
keyword_search!(+);
macro_rules! define_twice {
    ($dollar:tt) => {
        macro_rules! define_once {
            ($dollar ref:tt) => {
                macro_rules! twice_nested_search {
                    ($dollar ref operator:tt) => {
                        pub fn twice_nested_operator(mode: Mode, threads: usize) -> usize {
                            match mode {
                                Mode::Search(level) if threads == 1 => 1 $dollar ref operator if level > 1 { 2 } else { 3 },
                                _ => 0,
                            }
                        }
                    };
                }
            };
        }
    };
}
define_twice!($);
define_once!($);
twice_nested_search!(+);
macro_rules! define_repeated_search {
    ($($dollar:tt)*) => {
        macro_rules! repeated_search {
            ($($dollar)* operator:tt) => {
                pub fn repeated_operator(mode: Mode, threads: usize) -> usize {
                    match mode {
                        Mode::Search(level) if threads == 1 => 1 $($dollar)* operator if level > 1 { 2 } else { 3 },
                        _ => 0,
                    }
                }
            };
        }
    };
}
define_repeated_search!($);
repeated_search!(+);
macro_rules! joined_search {
    ($($part:tt)+) => {
        pub fn if_separator(mode: Mode, threads: usize) -> usize {
            match mode {
                Mode::Search(level) if threads == 1 => 1 $($part)if+ { 2 } else { 3 },
                _ => 0,
            }
        }
    };
}
joined_search!(+ true);
macro_rules! arrow_joined_search {
    ($($operator:tt)+) => {
        pub fn arrow_separator(mode: Mode, threads: usize) -> usize {
            match mode {
                Mode::Search(level) if threads == 1 => 1 $($operator)=>+ if level > 1 { 2 } else { 3 },
                _ => 0,
            }
        }
        pub fn arrow_separator_in_guard(mode: Mode, threads: usize) -> usize {
            match mode {
                Mode::Search(level) if threads $($operator)=>+ level > 1 => if level > 2 { 2 } else { 3 },
                _ => 0,
            }
        }
    };
}
arrow_joined_search!(+);
macro_rules! define_joined_search {
    ($dollar:tt) => {
        macro_rules! nested_joined_search {
            ($dollar($dollar part:tt)+) => {
                pub fn nested_if_separator(mode: Mode, threads: usize) -> usize {
                    match mode {
                        Mode::Search(level) if threads == 1 => 1 $dollar($dollar part)if+ { 2 } else { 3 },
                        _ => 0,
                    }
                }
            };
        }
    };
}
define_joined_search!($);
nested_joined_search!(+ true);
generate! {
    pub fn interpolated_operator(mode: Mode, threads: usize) -> usize {
        match mode {
            Mode::Search(level) if threads == 1 => 1 #operator if level > 1 { 2 } else { 3 },
            _ => 0,
        }
    }
    pub fn spaced_interpolation(mode: Mode, threads: usize) -> usize {
        match mode {
            Mode::Search(level) if threads == 1 => 1 # /* plus */ operator if level > 1 { 2 } else { 3 },
            _ => 0,
        }
    }
    pub fn interpolated_if_separator(mode: Mode, threads: usize) -> usize {
        match mode {
            Mode::Search(level) if threads == 1 => 1 #(#parts,)if* { 2 } else { 3 },
            _ => 0,
        }
    }
}
pub fn split_label(mode: Mode, threads: usize) -> usize {
    'col·lecció: {
        match mode {
            Mode::Search(level) if threads == 1 => break 'col·lecció if level > 1 { 2 } else { 3 },
            _ => 0,
        }
    }
}
"""
    assert nested_structures(source) == [
        ('macro_operator', 3), ('macro_match_subject', 4), ('macro_label', 3),
        ('nested_operator', 3), ('keyword_variable', 3), ('twice_nested_operator', 3),
        ('repeated_operator', 3), ('if_separator', 3), ('arrow_separator', 3),
        ('arrow_separator_in_guard', 3), ('nested_if_separator', 3),
        ('interpolated_operator', 3), ('spaced_interpolation', 3),
        ('interpolated_if_separator', 3), ('split_label', 3)]


def test_commas_inside_an_arm_keep_its_structures_open():
    source = """\
pub fn type_arguments(mode: Mode, threads: usize) -> bool {
    match mode {
        Mode::Search(level) => if equal::<usize, usize>(level, threads) {
            if level > 1 { search(level) } else { files() }
        } else { false },
        Mode::Files => false,
    }
}
pub fn guard_type_arguments(mode: Mode, threads: usize) -> bool {
    match mode {
        Mode::Files if equal::<usize, usize>(threads, 1) => if threads > 1 { files() } else { false },
        _ => false,
    }
}
pub fn closure_parameters(mode: Mode, threads: usize) -> fn(usize, usize) -> usize {
    match mode {
        Mode::Search(_) if threads == 1 => |level, limit| if level > limit { limit } else { level },
        Mode::Files if threads == 2 => |level, _| level,
        _ => |_, limit| limit,
    }
}
"""
    assert nested_structures(source) == [
        ('type_arguments', 3), ('guard_type_arguments', 3), ('closure_parameters', 3)]


def test_macro_input_does_not_start_an_arm():
    source = """\
pub fn macro_guard(mode: Mode, threads: usize) -> bool {
    match mode {
        Mode::Search(level) if check!(level => 1) => if threads > 1 { files() } else { false },
        Mode::Files if check![threads => 1] => files(),
        _ => false,
    }
}
pub fn macro_arm(mode: Mode, threads: usize) -> bool {
    match mode {
        Mode::Search(level) if threads == 1 => matches!(level, 1 if threads > 0),
        Mode::Files => if threads > 1 { files() } else { false },
        _ => false,
    }
}
filter! { match mode { #[when(
if ready)] if cached => 2 } }
pub fn after_macro(threads: usize) -> bool {
    if threads > 1 { files() } else { false }
}
"""
    assert nested_structures(source) == [('macro_guard', 3), ('macro_arm', 3), ('after_macro', 1)]


def nested_structures(source):
    functions = FileAnalyzer(get_extensions(['ns'])).analyze_source_code('jobs.rs', source).function_list
    return [(function.name, function.max_nested_structures) for function in functions]

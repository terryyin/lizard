from time import process_time

from lizard import FileAnalyzer, get_extensions


def test_a_binder_in_the_signature_is_not_a_loop():
    source = """\
pub fn format_span<'b, S: Subscriber + for<'a> LookupSpan<'a>>(span: &SpanRef<'b, S>, enter: bool) -> String {
    if enter { span.start() } else { span.end() }
}
pub fn any_line(matches: impl for<'a> Fn(&'a str) -> bool) -> bool { matches("x") }
pub fn compare<F: for<'a, 'b> Fn(&'a u8, &'b u8) -> bool>(equal: F) -> bool { equal(&1, &2) }
pub fn boxed(read: Box<dyn for<'a> Fn(&'a str)>, line: &str) { read(line) }
pub fn next(ready: bool) { if ready { run(); } }
"""

    result = metrics(source)

    # name, CCN, nesting depth, nested structures, cognitive complexity
    assert result == [
        ('format_span', 2, 1, 1, 2),
        ('any_line', 1, 0, 0, 0),
        ('compare', 1, 0, 0, 0),
        ('boxed', 1, 0, 0, 0),
        ('next', 2, 1, 1, 1),
    ]


def test_a_binder_in_a_where_clause_is_not_a_loop():
    source = """\
pub fn plain<F>(read: F, ready: bool) where F: Fn(&u8) { if ready { read(&1); } }
pub fn before_bound<F>(read: F, ready: bool) where F: for<'a> Fn(&'a u8) { if ready { read(&1); } }
pub fn before_type<F>(read: F, ready: bool) where for<'a> F: Fn(&'a u8) { if ready { read(&1); } }
"""

    result = metrics(source)

    assert result == [
        ('plain', 3, 1, 1, 1),    # `where` counts in CCN
        ('before_bound', 3, 1, 1, 1),
        ('before_type', 3, 1, 1, 1),
    ]


def test_a_binder_in_a_body_is_not_a_loop():
    source = """\
pub fn closure() { let _ = for<'a> |x: &'a u8| -> bool { if *x > 1 { true } else { false } }; }
pub fn alias(ready: bool) { type Read = for<'a> fn(&'a u8); if ready { run(); } }
pub fn object(ready: bool) { let read: Box<dyn for<'a> Fn(&'a str)> = make(); if ready { read("x"); } }
"""

    result = metrics(source)

    assert result == [
        ('closure', 2, 1, 1, 2),
        ('alias', 2, 1, 1, 1),
        ('object', 2, 1, 1, 1),
    ]


def test_binder_spellings():
    source = """\
pub fn spaces() { let _ = read as for < 'a > fn(&'a u8); }
pub fn comment() { let _ = read as for/* any */<
    // line
    'a> fn(&'a u8); }
pub fn empty() { let _: for<> fn() = run; }
pub fn next(ready: bool) { if ready { run(); } }
"""

    # An attribute or a raw string selects another tokenizer path.
    results = [metrics(source), metrics('#[inline]\n' + source), metrics('const NAME: &str = r"x";\n' + source)]

    assert results == [[
        ('spaces', 1, 0, 0, 0),
        ('comment', 1, 0, 0, 0),
        ('empty', 1, 0, 0, 0),
        ('next', 2, 1, 1, 1),
    ]] * 3


def test_a_hash_in_a_binder():
    source = """\
pub fn raw() { let _: for<'r#a> fn(&'r#a u8) = read; }
pub fn attribute() { let _: for<#[allow(unused)] 'a> fn(&'a u8) = read; }
pub fn attributes() { let _: for<#[cfg(unix)] /* any */ # [allow(unused)] 'a> fn(&'a u8) = read; }
pub fn next(ready: bool) { if ready { run(); } }
"""

    result = metrics(source)

    assert result == [
        ('raw', 1, 0, 0, 0),
        ('attribute', 1, 0, 0, 0),
        ('attributes', 1, 0, 0, 0),
        ('next', 2, 1, 1, 1),
    ]


def test_a_binder_in_a_match_subject_keeps_the_arms():
    source = """\
pub fn size_name() -> &'static str {
    match size_of_val::<dyn for<'a> Fn(&'a u8)>() { 1 => "one", 2 => "two", _ => "many" }
}
pub fn next(ready: bool) { if ready { run(); } }
"""

    result = metrics(source)

    assert result == [('size_name', 3, 0, 1, 1), ('next', 2, 1, 1, 1)]


def test_a_loop_next_to_a_binder_still_counts():
    source = """\
pub fn qualified_pattern() { for <Unit as Shape>::EMPTY in shapes() { if ready() { run(); } } }
pub fn pair(read: for<'a> fn(&'a u8)) { for (a, b) in pairs() { if a > b { read(a); } } }
"""

    result = metrics(source)

    assert result == [
        ('qualified_pattern', 3, 2, 2, 3),
        ('pair', 3, 2, 2, 3),
    ]


def test_a_loop_with_a_hash_in_macro_input_still_counts():
    source = """\
pub fn all_empty(shapes: [Unit; 2], ready: bool) {
    run!(for <#Unit as Shape>::EMPTY in shapes { if ready { run(); } });
}
pub fn all_empty_slices(shapes: [Slice; 2], ready: bool) {
    run!(for <#[Unit] as Shape>::EMPTY in shapes { if ready { run(); } });
}
"""

    result = metrics(source)

    assert result == [('all_empty', 3, 2, 2, 3), ('all_empty_slices', 3, 2, 2, 3)]


def test_comments_with_the_word_for_are_read_in_linear_time():
    source = "// for //\n" * 20000 + "pub fn next(ready: bool) { if ready { run(); } }\n"
    start = process_time()

    result = metrics(source)

    assert result == [('next', 2, 1, 1, 1)]
    assert process_time() - start < 2


def test_open_comments_in_a_shebang_are_read_in_linear_time():
    source = "#!/bin/echo " + "for /* " * 5000 + "\npub fn next(ready: bool) { if ready { run(); } }\n"
    start = process_time()

    result = metrics(source)

    assert result[-1] == ('next', 2, 1, 1, 1)
    assert process_time() - start < 2


def test_attributes_that_hide_a_bracket_are_read_in_linear_time():
    comments = "stringify! {\n" + "#[for<// ]\n" * 6000 + "}\n"
    strings = "stringify! {\n" + '#["]//" for<\n' * 6000 + "}\n"
    source = comments + strings + "pub fn next(ready: bool) { if ready { run(); } }\n"
    start = process_time()

    result = metrics(source)

    assert result == [('next', 2, 1, 1, 1)]
    assert process_time() - start < 2


def metrics(source):
    analyze = FileAnalyzer(get_extensions(['nd', 'ns', 'cognitive'])).analyze_source_code
    return [
        (function.name, function.cyclomatic_complexity, function.max_nesting_depth,
         function.max_nested_structures, function.cognitive_complexity)
        for function in analyze('a.rs', source).function_list]

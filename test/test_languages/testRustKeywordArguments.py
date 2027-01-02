from time import process_time

from lizard import FileAnalyzer, get_extensions


NEXT = 'pub fn next(ready: bool) { if ready { run(); } }\n'


def test_fn_as_a_macro_argument_declares_no_function():
    source = """\
pub(crate) fn parse_rest_of_item(input: ParseStream) -> Result<Item> {
    let lookahead = input.lookahead1();
    if lookahead.peek(Token![fn]) || peek_signature(input) {
        parse_rest_of_fn(input)
    } else {
        Err(lookahead.error())
    }
}
"""

    result = functions(source + NEXT)

    assert result == [('parse_rest_of_item', 1, 8), ('next', 9, 9)]


def test_where_as_a_macro_argument_is_not_a_decision():
    source = """\
pub fn make_where_clause(&mut self) -> &mut WhereClause {
    self.where_clause.get_or_insert_with(|| WhereClause {
        where_token: <Token![where]>::default(),
        predicates: Punctuated::new(),
    })
}
"""

    result = metrics(source + NEXT)

    # name, CCN, nesting depth, nested structures, cognitive complexity
    assert result == [('make_where_clause', 1, 0, 0, 0), ('next', 2, 1, 1, 1)]


def test_a_keyword_argument_has_the_metrics_of_a_name():
    source = """\
pub fn parse(input: ParseStream, token: Token![name]) -> Result<Token![name]> {
    match input.peek(Token![name]) {
        true if input.peek2(Token![name]) => input.parse::<Token![name]>(),
        true => { tokens! { name } Err(input.error()) }
        _ => { let Some(next) = input.next() else { return Ok(token) }; if next.is(Token!(name)) { run(); } Ok(token) }
    }
    if input.peek(Token![name]) { run(); } else { while input.peek(Token![name]) { run(); } }
}
"""
    keywords = ('else', 'fn', 'for', 'if', 'loop', 'match', 'try', 'where', 'while')

    results = {keyword: metrics(source.replace('name', keyword) + NEXT) for keyword in keywords}

    assert results == dict.fromkeys(keywords, metrics(source + NEXT))


def test_spaces_and_other_tokenizer_paths():
    source = """\
pub fn parse(input: ParseStream) {
    input.peek(Token![ fn ]);
    input.peek(Token![ where
    ]);
    if input.is_empty() { run(); }
}
"""

    # An attribute, a raw string or an import of `quote` selects another tokenizer path.
    prefixes = ('', '#[inline]\n', 'const NAME: &str = r"x";\n', 'use quote::quote;\n')
    results = [metrics(prefix + source + NEXT) for prefix in prefixes]

    assert results == [[('parse', 2, 1, 1, 1), ('next', 2, 1, 1, 1)]] * 4


def test_each_bracket_alone_in_a_file():
    groups = ('(where)', '[where]', '{where}', '(\twhere\t)', '[ where ]')
    sources = [f'pub fn parse() {{ tokens!{group}; }}\n' + NEXT for group in groups]

    results = [metrics(source) for source in sources]

    assert results == [[('parse', 1, 0, 0, 0), ('next', 2, 1, 1, 1)]] * len(groups)


def test_a_keyword_argument_keeps_its_text_in_the_signature():
    source = 'pub fn parse(token: Token![fn]) {}\n'

    result = analyze(source)

    assert [function.long_name for function in result] == ['parse token : Token ! [ fn ]']


def test_a_keyword_with_other_macro_input_keeps_its_meaning():
    source = """\
pub fn first(ready: bool) { $( if ready { one() } else )* { two() } }
pub fn commented(ready: bool) {
    $( if ready { one() } // or (
    else )* { two() }
}
pub fn code(ready: bool) { run!(if ready { one() } else { two() }); }
pub fn define() { items! { fn inner(ready: bool) { while ready { run(); } } } }
"""

    # The attribute selects a tokenizer path that reads every keyword.
    results = [metrics(source + NEXT), metrics('#[inline]\n' + source + NEXT)]

    assert results == [[
        ('first', 2, 1, 1, 2),
        ('commented', 2, 1, 1, 2),
        ('code', 2, 1, 1, 2),
        ('inner', 2, 1, 1, 1),
        ('define', 1, 0, 0, 0),
        ('next', 2, 1, 1, 1),
    ]] * 2


def test_spaces_around_keywords_are_read_in_linear_time():
    spaces = ' ' * 2000
    no_closer = 'tokens! {' + ('fn' + spaces) * 1000 + '}\n' + NEXT
    after_opener = 'tokens! {' + ('(' + spaces + 'fn' + spaces + ')') * 500 + '}\n' + NEXT
    start = process_time()

    results = [metrics(no_closer), metrics(after_opener)]

    assert process_time() - start < 2
    assert [result[-1] for result in results] == [('next', 2, 1, 1, 1)] * 2


def analyze(source):
    return FileAnalyzer(get_extensions(['nd', 'ns', 'cognitive'])).analyze_source_code('a.rs', source).function_list


def functions(source):
    return [(function.name, function.start_line, function.end_line) for function in analyze(source)]


def metrics(source):
    return [
        (function.name, function.cyclomatic_complexity, function.max_nesting_depth,
         function.max_nested_structures, function.cognitive_complexity)
        for function in analyze(source)]

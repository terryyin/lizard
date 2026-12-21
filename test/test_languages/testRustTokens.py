"""Rust tokenization keeps function metrics and extension inputs coherent."""

import unittest

from lizard import FileAnalyzer, get_extensions
from lizard_languages.rust import RustReader
from .testRust import get_rust_function_list


class TestRustTokens(unittest.TestCase):

    def test_raw_byte_string_keeps_the_return_type_macro_boundary(self):
        result = get_rust_function_list('''macro_rules! bytes {
            ($tag:literal) => { [u8; $tag.len()] };
        }

        pub fn header() -> bytes!(br#"RIFF"#) {
            *b"RIFF"
        }

        pub fn chunk_count() -> usize {
            4
        }
        ''')
        self.assertEqual(
            [('header', 5, 7), ('chunk_count', 9, 11)],
            [(f.name, f.start_line, f.end_line) for f in result])

    def test_raw_text_string_counts_as_one_token(self):
        result = get_rust_function_list('''fn example_source() -> &'static str {
            r#"fn greet() { println!("hello"); }"#
        }
        ''')
        self.assertEqual(
            [('example_source', 1, 3, 11, 1)],
            [(f.name, f.start_line, f.end_line, f.token_count,
              f.cyclomatic_complexity) for f in result])

    def test_raw_c_string_counts_as_one_token(self):
        # Since Rust 2021, `cr` is a reserved prefix that starts a raw C string.
        result = get_rust_function_list(r'''fn first() {
            let text = cr##"a "# b
            if x { fn fake() {}
            "##;
        }
        fn next() { let _ = "ok"; }
        ''')
        self.assertEqual(
            [('first', 1, 5, 1), ('next', 6, 6, 1)],
            [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity)
             for f in result])

    def test_hash_before_raw_literal_keeps_doc_examples_out_of_the_report(self):
        for prefix in ('r', 'br', 'cr'):
            with self.subTest(prefix=prefix):
                result = get_rust_function_list('''#[doc = stringify!(
                    #%s#"start " ]
                    fn sample() { if true {} }
                    "#
                )]
                pub fn documented() {}
                pub fn sibling() {}
                ''' % prefix)
                self.assertEqual(
                    [('documented', 6, 6, 1), ('sibling', 7, 7, 1)],
                    [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity)
                     for f in result])

    def test_closure_without_parameters_is_one_token(self):
        # `||` of a closure without parameters is one token of the source,
        # and not a logical or.
        empty, named = (get_rust_function_list(
            'fn f(v: Option<i32>) -> i32 {\n    v.unwrap_or_else(%s 0)\n}\n' % bars)[0]
            for bars in ('||', '|_|'))
        self.assertEqual(named.token_count - 2, empty.token_count)
        self.assertEqual(1, empty.cyclomatic_complexity)

    def test_char_literal_does_not_hide_the_functions_after_it(self):
        result = get_rust_function_list('''
        fn is_call(code: char) -> bool {
            code == 'C'
        }

        fn either(a: bool, b: bool) -> bool {
            if a {
                return true;
            }
            a || b
        }

        fn label(code: char) -> &'static str {
            match code {
                'C' => "call",
                'P' => "put",
                _ => "",
            }
        }
        ''')
        self.assertEqual(['is_call', 'either', 'label'],
                         [f.name for f in result])
        self.assertEqual([1, 3, 3],
                         [f.cyclomatic_complexity for f in result])

    def test_escaped_char_literals_lifetimes_and_labels(self):
        result = get_rust_function_list(r'''
        fn scan<'a>(text: &'a str) -> usize {
            let mut n = 0;
            'outer: for c in text.chars() {
                if c == '\'' || c == '\\' || c == '\n' {
                    break 'outer;
                }
                if c == '\x41' || c == '\u{1F600}' {
                    n += 1;
                }
            }
            n
        }

        fn after() {}
        ''')
        self.assertEqual(['scan', 'after'], [f.name for f in result])
        self.assertEqual(7, result[0].cyclomatic_complexity)

    def test_closure_without_parameters_is_not_a_logical_or(self):
        result = get_rust_function_list('''
        fn closures(x: Option<i32>) -> i32 {
            let zero = || 0;
            let task = move || x;
            let fs = [|| 1, || 2];
            x.unwrap_or_else(|| zero())
        }
        ''')
        self.assertEqual(1, result[0].cyclomatic_complexity)

    def test_logical_or_after_an_expression_is_counted(self):
        result = get_rust_function_list('''
        fn either(a: bool, b: Option<i32>, c: &[i32]) -> bool {
            a || b.is_some() || c[0] > 1 || (a) || true
        }
        ''')
        self.assertEqual(5, result[0].cyclomatic_complexity)

    def test_doc_attribute_keeps_the_original_hash_line(self):
        for doc in ('"Example"', 'stringify!(fn example() {})',
                    'stringify!(\n    if condition {}\n)'):
            with self.subTest(doc=doc):
                source = '#[doc = %s]' % doc

                first = next(RustReader.generate_tokens(source))

                self.assertEqual(source.splitlines()[0], first)

    def test_multiline_attribute_keeps_its_tokens_and_the_following_code(self):
        source = '#[cfg(\n    unix\n)] fn run() {}'

        tokens = RustReader.generate_tokens(source)

        self.assertEqual(source, ''.join(tokens))

    def test_doc_example_does_not_add_complexity_to_the_outer_function(self):
        for attribute in ('doc = %s', 'cfg_attr(all(), r#doc = %s)'):
            with self.subTest(attribute=attribute):
                doc = attribute % '''stringify!(
                    #[allow(dead_code)] fn example() { if true {} }
                )'''
                source = '''fn outer(flag: bool) {
                    #[%s]
                    fn actual() {}
                    if flag { actual(); }
                }
                fn after() {}
                ''' % doc

                analyzer = FileAnalyzer(get_extensions(['ND', 'cognitive']))
                result = analyzer.analyze_source_code('docs.rs', source).function_list

                self.assertEqual(
                    [('actual', 5, 5, 1, 0, 0), ('outer', 1, 7, 2, 1, 1),
                     ('after', 8, 8, 1, 0, 0)],
                    [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity,
                      f.max_nesting_depth, f.cognitive_complexity) for f in result])

    def test_doc_expression_keeps_decisions_out_of_the_enclosing_function(self):
        source = '''fn outer(flag: bool) {
            #[doc = stringify!(
                if true { loop { break; } }
            )]
            fn actual() {}
            if flag { actual(); }
        }
        fn after() {}
        '''
        analyzer = FileAnalyzer(get_extensions(['cognitive']))

        result = analyzer.analyze_source_code('docs.rs', source).function_list

        self.assertEqual(
            [('actual', 1, 0), ('outer', 2, 1), ('after', 1, 0)],
            [(f.name, f.cyclomatic_complexity, f.cognitive_complexity)
             for f in result])

    def test_procedural_attribute_keeps_its_local_function(self):
        for opener in ('#', '# // [doc = example\n'):
            with self.subTest(opener=opener):
                source = '''use thiserror::Error;

                #[derive(Debug, Error)]
                %s[error("{}", {
                    fn describe() -> &'static str { "closed" }
                    describe()
                })]
                pub struct Closed;

                pub fn verify() -> String { Closed.to_string() }
                pub fn sibling() {}
                ''' % opener

                result = get_rust_function_list(source)

                offset = opener.count('\n')
                self.assertEqual(
                    [('describe', 5, 5), ('verify', 10, 10), ('sibling', 11, 11)],
                    [(f.name, f.start_line - offset, f.end_line - offset) for f in result])

    def test_nested_block_comment_keeps_following_functions(self):
        # Rust block comments nest. A path like `src/**/foo.rs` contains `*/`,
        # so ending the comment there used to parse the rest as code and could
        # hide later functions (ripgrep globset docs: 86 → 0 on master).
        result = get_rust_function_list('''
        /*! Paths `src/**/foo.rs`.
         Nesting `{...}` is not currently allowed.
         `[ab]` matches `a` or `b`.
         `[!ab]` to match any character except for `a` and `b`.
         Metacharacters `*` and `?` can be escaped with character class.
         A `GlobBuilder` configures match semantics.
        */
        fn real() { if true {} }
        fn also() {}
        ''')
        self.assertEqual(
            [('real', 9, 9, 2), ('also', 10, 10, 1)],
            [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity)
             for f in result])

    def test_nested_block_comment_hides_inner_fn_examples(self):
        result = get_rust_function_list('''
        /*!
        See `src/**/foo.rs` for:
          fn example() { }
        */
        pub fn real() {}
        ''')
        self.assertEqual(
            [('real', 6, 6)],
            [(f.name, f.start_line, f.end_line) for f in result])

    def test_empty_closure_has_twelve_tokens(self):
        function = get_rust_function_list('fn run() { let f = || 1; }')[0]
        self.assertEqual(12, function.token_count)
        self.assertEqual(1, function.cyclomatic_complexity)

    def test_closure_opener_token_counts(self):
        for expression, token_count in (
                ('move || 1', 13),
                ('async || 1', 13),
                ('/* comment */ || 1', 12),
                ('|| || 1', 13),
                ('|x| x', 14)):
            with self.subTest(expression=expression):
                function = get_rust_function_list(
                    'fn run() { let f = %s; }' % expression)[0]
                self.assertEqual(token_count, function.token_count)
                self.assertEqual(1, function.cyclomatic_complexity)

    def test_empty_closure_does_not_add_punctuation_to_wordcount(self):
        analyzer = FileAnalyzer(get_extensions(['wordcount']))
        result = analyzer.analyze_source_code(
            'a.rs', 'fn run() { let f = || 1; }')
        self.assertEqual(
            {'fn': 1, 'run': 1, 'let': 1, 'f': 1, '1': 1},
            result.wordCount)

    def test_empty_closure_is_one_halstead_operator(self):
        analyzer = FileAnalyzer(get_extensions(['halstead']))
        function = analyzer.analyze_source_code(
            'a.rs', 'fn run() { let f = || 1; }').function_list[0]
        # ( ) { let = closure-opener ; } are eight operator occurrences.
        self.assertEqual(8, function.halstead_N1)

    def test_closure_keeps_following_function_metrics(self):
        result = get_rust_function_list(
            'fn run() { let f = || { if a || b { 1 } else { 0 } }; }\n'
            'fn next(a: bool) { if a { done(); } }\n')
        self.assertEqual(
            [('run', 1, 1, 24, 3), ('next', 2, 2, 17, 2)],
            [(f.name, f.start_line, f.end_line, f.token_count,
              f.cyclomatic_complexity) for f in result])

    def test_macro_interpolation_keeps_the_enclosing_range(self):
        result = get_rust_function_list('''macro_rules! capture {
            ($($tokens:tt)*) => { stringify!($($tokens)*) };
        }
        fn fields() -> &'static str {
            capture! {
                Record { fields: #fields } }
        }
        fn after() {}
        ''')
        self.assertEqual(
            [('fields', 4, 7), ('after', 8, 8)],
            [(f.name, f.start_line, f.end_line) for f in result])

    def test_interpolation_without_a_space_keeps_the_enclosing_range(self):
        # Rust editions before 2021 also allow for#suffix.
        for prefix in ('"a"', 'r#"a"#', 'for'):
            with self.subTest(prefix=prefix):
                result = get_rust_function_list('''fn emit(suffix: TokenStream) -> TokenStream {
                    quote! { %s#suffix }
                }
                fn after() {}
                ''' % prefix)
                self.assertEqual(
                    [('emit', 1, 3, 17), ('after', 4, 4, 6)],
                    [(f.name, f.start_line, f.end_line, f.token_count) for f in result])

    def test_raw_lifetime_in_quote_is_one_token(self):
        # Rust 2021 reads 'r#async as a lifetime, with no interpolation.
        result = get_rust_function_list(
            "fn emit() -> TokenStream { quote!('r#async) }\n"
            "fn after() {}")
        self.assertEqual(
            [('emit', 1, 1, 13), ('after', 2, 2, 6)],
            [(f.name, f.start_line, f.end_line, f.token_count) for f in result])

    def test_quoted_function_name_keeps_the_enclosing_function(self):
        for name in ('#name', '# name'):
            with self.subTest(name=name):
                result = get_rust_function_list('''fn generate(name: &Ident, flag: bool) -> TokenStream {
                    quote! {
                        fn %s() -> u8 {
                            if #flag { 1 } else { 2 }
                        }
                    }
                }
                fn after() {}
                ''' % name)
                self.assertEqual(
                    [('#name', 3, 5, 17, 2), ('generate', 1, 7, 21, 1),
                     ('after', 8, 8, 6, 1)],
                    [(f.name, f.start_line, f.end_line, f.token_count,
                      f.cyclomatic_complexity) for f in result])

    def test_repeated_macro_interpolation_keeps_the_enclosing_range(self):
        # A name is one token. The repetition starts with two tokens, # and (.
        for repetition, count in (('#( #fields ),*', 20), ('# ( || # r#type ),*', 21)):
            with self.subTest(repetition=repetition):
                result = get_rust_function_list('''macro_rules! capture {
                    ($($tokens:tt)*) => { stringify!($($tokens)*) };
                }
                fn fields() -> &'static str {
                    capture! { %s }
                }
                fn after() {}
                ''' % repetition)
                self.assertEqual(
                    [('fields', 4, 6, count, 1), ('after', 7, 7, 6, 1)],
                    [(f.name, f.start_line, f.end_line, f.token_count,
                      f.cyclomatic_complexity) for f in result])

    def test_executable_macro_keeps_its_condition(self):
        analyzer = FileAnalyzer(get_extensions(['ND', 'cognitive']))
        result = analyzer.analyze_source_code('macro.rs', '''macro_rules! run {
            ($value:expr) => { $value };
        }
        fn choose(flag: bool) -> usize {
            run! { if flag { 1 } else { 0 } }
        }
        ''').function_list
        self.assertEqual(
            [('choose', 4, 6, 2, 1, 2)],
            [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity,
              f.max_nesting_depth, f.cognitive_complexity) for f in result])

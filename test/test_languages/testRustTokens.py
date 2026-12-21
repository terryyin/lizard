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

    def test_nested_doc_comment_after_a_license_hides_example_functions(self):
        source = '''/* Licensed under MIT. */
        /** Matches paths like `src/**/foo.rs`.
            fn example() {}
        */
        pub fn real() {}
        '''

        functions = get_rust_function_list(source)

        self.assertEqual(['real'], [f.name for f in functions])

    def test_nested_comment_after_multiplication_ignores_an_opener_in_a_string(self):
        source = '''pub fn pattern() -> &'static str { "src/**" }
        pub fn scale(x: i32) -> i32 { x */* a /* b */ if c */ 2 }
        '''

        functions = get_rust_function_list(source)

        self.assertEqual([('pattern', 1), ('scale', 1)],
                         [(f.name, f.cyclomatic_complexity) for f in functions])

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

    def test_quote_repetition_counts_the_hash_and_opening_parenthesis(self):
        source = """use proc_macro2::TokenStream;
        use quote::quote;
        fn emit(xs: Vec<TokenStream>) -> TokenStream {
            quote! { #( #xs ),* }
        }"""

        functions = get_rust_function_list(source)

        self.assertEqual([('emit', 24)], [(f.name, f.token_count) for f in functions])

    def test_quote_arm_keeps_the_guard_separate_from_the_next_if(self):
        source = """use quote::quote;
        fn dispatch(form: u8, flat: bool, named: bool) -> proc_macro2::TokenStream {
            let call = match form {
                1 if flat => quote! { map() },
                _ => quote! { any() },
            };
            if named { return quote! { named(#call) }; }
            call
        }"""
        analyzer = FileAnalyzer(get_extensions(['cognitive']))

        functions = analyzer.analyze_source_code('dispatch.rs', source).function_list

        self.assertEqual([('dispatch', 4)], [(f.name, f.cognitive_complexity) for f in functions])

    def test_quote_imports_with_nested_groups_and_precise_capture(self):
        capture = """use quote::quote;
        fn items(v: &[u8]) -> impl use<'_> + Iterator<Item = u8> { v.iter().copied() }"""
        for imports in ('use quote::*;', 'use {quote::quote, std::{fmt, io}};', capture):
            with self.subTest(imports=imports):
                source = imports + """
                fn emit() -> proc_macro2::TokenStream { quote! { fn generated() {} } }
                fn after() {}
                """

                functions = get_rust_function_list(source)

                expected = ['items', 'emit', 'after'] if imports == capture else ['emit', 'after']
                self.assertEqual(expected, [f.name for f in functions])

    def test_quote_repetition_keeps_the_rest_of_the_template_inside_the_macro(self):
        for repeat in ('#(#fields)*', '# ( #fields )*'):
            with self.subTest(repeat=repeat):
                source = """use proc_macro2::TokenStream;
                fn render(fields: Vec<TokenStream>) -> TokenStream {
                    quote! { %s fn generated() {} }
                }
                fn after() {}
                use quote::quote;""" % repeat

                result = get_rust_function_list(source)

                self.assertEqual(
                    [('render', 2, 4), ('after', 5, 5)],
                    [(f.name, f.start_line, f.end_line) for f in result])

    def test_raw_c_string_with_a_quote_keeps_generated_functions_hidden(self):
        source = '''use quote::quote;
        fn messages() -> proc_macro2::TokenStream {
            quote! { const BANNER: &CStr = cr#"a " b"#; fn other() {} }
        }
        fn after() {}'''

        result = get_rust_function_list(source)

        self.assertEqual(
            [('messages', 2, 4), ('after', 5, 5)],
            [(f.name, f.start_line, f.end_line) for f in result])

    def test_quote_macro_preserves_custom_token_matches(self):
        source = 'quote::quote! { if ready {} }'

        matches = RustReader.generate_tokens(source, token_class=lambda match: match)

        self.assertEqual([('if', 16)], [(m.group(), m.start()) for m in matches if m.group() == 'if'])

    def test_quote_interpolation_keeps_the_closing_brace(self):
        result = get_rust_function_list('''use proc_macro2::TokenStream;
        use quote::quote;

        fn wrap(value: TokenStream) -> TokenStream {
            quote! { #value }
        }

        fn empty() -> TokenStream {
            quote! {}
        }
        ''')
        self.assertEqual(
            [('wrap', 4, 6, 1), ('empty', 8, 10, 1)],
            [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity)
             for f in result])

    def test_quote_keeps_raw_string_text_out_of_complexity(self):
        result = get_rust_function_list('''use proc_macro2::TokenStream;
        use quote::quote;

        fn template() -> TokenStream {
            quote! {
                writer.push_str(r#"one " if flag {} fn example() {} "#);
            }
        }

        fn empty() -> TokenStream {
            quote! {}
        }
        ''')
        self.assertEqual(
            [('template', 4, 8, 1), ('empty', 10, 12, 1)],
            [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity)
             for f in result])

    def test_quoted_condition_does_not_add_complexity(self):
        result = get_rust_function_list('''use proc_macro2::TokenStream;

        fn checks(value: TokenStream) -> TokenStream {
            quote::quote! {
                #value; if condition {}
            }
        }
        ''')
        self.assertEqual(
            [('checks', 3, 7, 1)],
            [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity)
             for f in result])

    def test_quoted_attribute_keeps_constraints_out_of_complexity(self):
        source = """use quote::quote;
        fn accounts() -> proc_macro2::TokenStream {
            quote! {
                struct Accounts {
                    #[account(
                        constraint = vault.ready && !vault.frozen
                    )]
                    vault: Vault
                }
            }
        }
        fn after(valid: bool) -> bool { if valid { true } else { false } }
        """
        analyzer = FileAnalyzer(get_extensions(['cognitive']))

        functions = analyzer.analyze_source_code('accounts.rs', source).function_list

        self.assertEqual(
            [('accounts', 2, 11, 1, 0), ('after', 12, 12, 2, 2)],
            [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity, f.cognitive_complexity)
             for f in functions])

    def test_quoted_function_does_not_create_a_report(self):
        result = get_rust_function_list('''use proc_macro2::TokenStream;

        fn declarations(value: TokenStream) -> TokenStream {
            quote::quote! {
                #value fn generated() {}
            }
        }

        fn after() {}
        ''')
        self.assertEqual(
            [('declarations', 3, 7), ('after', 9, 9)],
            [(f.name, f.start_line, f.end_line) for f in result])

    def test_quote_raw_string_keeps_the_later_delimiters(self):
        result = get_rust_function_list('''use proc_macro2::TokenStream;
        use quote::quote;

        fn template(value: TokenStream) -> TokenStream {
            quote! { { let label = r#"text " { "#; #value } }
        }

        fn after() {}
        ''')
        self.assertEqual(
            [('template', 4, 6), ('after', 8, 8)],
            [(f.name, f.start_line, f.end_line) for f in result])

    def test_raw_c_spelling_outside_quote_does_not_hide_function(self):
        for prefix in (
                '// Rust C literals can begin with cr#"',
                'const RAW_C_PREFIX: &str = r##"cr#""##;',
                'const LABEL: &std::ffi::CStr = cr#"label"#;'):
            with self.subTest(prefix=prefix):
                result = get_rust_function_list(prefix + '''
        use proc_macro2::TokenStream;
        use quote::quote;

        fn emit(value: TokenStream) -> TokenStream {
            quote! { /* cr#" in a comment */ #value }
        }

        fn after() {}
        ''')
                self.assertEqual(
                    [('emit', 5, 7), ('after', 9, 9)],
                    [(f.name, f.start_line, f.end_line) for f in result])

    def test_raw_c_fallback_is_local_to_the_macro_with_the_literal(self):
        result = get_rust_function_list('''use proc_macro2::TokenStream;
        use quote::quote;

        fn retained(value: TokenStream) -> TokenStream {
            quote! {
                let banner = cr#"text " { "#;
                #value
            }
        }

        fn recovered(value: TokenStream) -> TokenStream {
            quote! { #value }
        }
        ''')
        self.assertEqual(
            [('retained', 4, 9), ('recovered', 11, 13)],
            [(f.name, f.start_line, f.end_line) for f in result])

    def test_local_quote_macro_can_execute_its_argument(self):
        result = get_rust_function_list('''use proc_macro2::TokenStream;
        use quote::quote;

        fn choose(flag: bool) -> usize {
            macro_rules! quote { ($body:expr) => { $body }; }
            quote!(if flag { 1 } else { 0 })
        }

        fn emit(value: TokenStream) -> TokenStream {
            quote! { #value }
        }
        ''')
        self.assertEqual(
            [('choose', 4, 7, 2), ('emit', 9, 11, 1)],
            [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity)
             for f in result])

    def test_grouped_import_shadows_quote_until_the_end_of_the_function(self):
        source = """use quote::quote;
        mod other {
            macro_rules! evaluate { ($e:expr) => { $e }; }
            pub(crate) use evaluate as mac;
        }
        fn choose(flag: bool) -> i32 {
            use other::{mac as quote};
            quote!(if flag { 1 } else { 0 })
        }
        fn emit() -> proc_macro2::TokenStream { quote! { fn generated() {} } }
        """

        functions = get_rust_function_list(source)

        self.assertEqual([('choose', 2), ('emit', 1)],
                         [(f.name, f.cyclomatic_complexity) for f in functions])

    def test_foreign_quote_call_keeps_its_condition_beside_a_template(self):
        source = """use quote::quote;
        mod other {
            macro_rules! evaluate { ($e:expr) => { $e }; }
            pub(crate) use evaluate as quote;
        }
        fn choose(flag: bool) -> i32 {
            let _ = quote! { if generated {} };
            other::quote!(if flag { 1 } else { 0 })
        }"""

        functions = get_rust_function_list(source)

        self.assertEqual([('choose', 2)], [(f.name, f.cyclomatic_complexity) for f in functions])

    def test_unresolved_quote_invocations_keep_executable_conditions(self):
        for source in (
                '''macro_rules! evaluate { ($body:expr) => { $body }; }
                use evaluate as quote;
                fn choose(flag: bool) -> usize { quote!(if flag { 1 } else { 0 }) }
                ''',
                '''#[macro_use]
                mod local {
                    macro_rules! quote { ($body:expr) => { $body }; }
                }
                fn choose(flag: bool) -> usize { quote!(if flag { 1 } else { 0 }) }
                ''',
                '''macro_rules! define_chooser {
                    ($quote:ident) => {
                        fn choose(flag: bool) -> usize { $quote!(if flag { 1 } else { 0 }) }
                    };
                }
                macro_rules! eval { ($body:expr) => { $body }; }
                define_chooser!(eval);
                '''):
            with self.subTest(source=source):
                result = get_rust_function_list(source)
                self.assertEqual(
                    [('choose', 2)],
                    [(f.name, f.cyclomatic_complexity) for f in result])

    def test_feature_selected_quote_alias_preserves_executable_metrics(self):
        evaluate = '''#[cfg(feature = "proc-macro")]
        use evaluate as render;
        '''
        interpolate = '''#[cfg(not(feature = "proc-macro"))]
        use quote::quote as render;
        '''
        calls = '''
        #[cfg(feature = "proc-macro")]
        fn choose(flag: bool) -> usize {
            render!(if flag { 1 } else { 0 })
        }

        #[cfg(not(feature = "proc-macro"))]
        fn emit(value: proc_macro2::TokenStream) -> proc_macro2::TokenStream {
            render! { #value }
        }
        '''
        analyzer = FileAnalyzer(get_extensions(['ND', 'cognitive']))
        for items in ((evaluate, interpolate, calls), (interpolate, evaluate, calls),
                      (interpolate, calls, evaluate)):
            with self.subTest(items=items):
                source = 'macro_rules! evaluate { ($value:expr) => { $value }; }\n' + ''.join(items)
                functions = analyzer.analyze_source_code('feature_alias.rs', source).function_list
                self.assertEqual(
                    [('choose', 2, 1, 2), ('emit', 1, 0, 0)],
                    [(f.name, f.cyclomatic_complexity, f.max_nesting_depth,
                      f.cognitive_complexity) for f in functions])

    def test_quote_import_after_the_call_is_visible(self):
        result = get_rust_function_list('''use proc_macro2::TokenStream;

        fn emit(value: TokenStream) -> TokenStream {
            quote! { #value fn generated() {} }
        }

        fn choose(flag: bool) -> usize {
            macro_rules! evaluate { ($body:expr) => { $body }; }
            use evaluate as quote;
            quote!(if flag { 1 } else { 0 })
        }

        use quote::quote;
        ''')
        self.assertEqual(
            [('emit', 3, 5, 1), ('choose', 7, 11, 2)],
            [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity)
             for f in result])

    def test_quote_reexport_keeps_function_delimiters(self):
        result = get_rust_function_list('''mod reexport {
            pub(crate) use quote::quote;
        }

        fn emit(value: proc_macro2::TokenStream) -> proc_macro2::TokenStream {
            reexport::quote! { #value }
        }

        fn after() {}
        ''')
        self.assertEqual(
            [('emit', 5, 7, 1), ('after', 9, 9, 1)],
            [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity)
             for f in result])

    def test_bare_function_cast_before_quote_keeps_next_function(self):
        result = get_rust_function_list('''use proc_macro2::TokenStream;
        use quote::quote;

        fn convert(value: usize) -> TokenStream {
            let id = (|value: usize| value) as fn(_) -> _;
            let value = id(value);
            quote! { #value }
        }

        fn after() -> TokenStream { quote!(fixed) }
        ''')
        self.assertEqual(
            [('convert', 4, 8, 1), ('after', 10, 10, 1)],
            [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity)
             for f in result])

    def test_quote_with_raw_c_text_keeps_the_closing_brace(self):
        result = get_rust_function_list('''use proc_macro2::TokenStream;
        use quote::quote;

        fn emit(value: TokenStream) -> TokenStream {
            quote! { let label = cr#"default"#; #value }
        }

        fn after() {}
        ''')
        self.assertEqual(
            [('emit', 4, 6, 1), ('after', 8, 8, 1)],
            [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity)
             for f in result])

    def test_quote_in_span_expression_keeps_generated_function_out(self):
        result = get_rust_function_list('''use proc_macro2::TokenStream;
        use quote::{quote, quote_spanned};

        fn emit(value: TokenStream) -> TokenStream {
            quote_spanned!(quote!(fn generated() { if ready {} })
                .into_iter().next().unwrap().span()=> #value)
        }

        fn after() {}
        ''')
        self.assertEqual(
            [('emit', 4, 7, 1), ('after', 9, 9, 1)],
            [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity)
             for f in result])

    def test_quote_spanned_counts_the_span_expression(self):
        result = get_rust_function_list('''use proc_macro2::{Span, TokenStream};
        use quote::quote_spanned;

        fn annotate(value: TokenStream, cached: bool) -> TokenStream {
            quote_spanned! {
                if cached { Span::call_site() } else { Span::mixed_site() } =>
                #value; if condition {}
            }
        }
        ''')
        self.assertEqual(
            [('annotate', 4, 9, 2)],
            [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity)
             for f in result])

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

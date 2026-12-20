import unittest
from lizard import analyze_file


def get_rust_fileinfo(source_code):
    return analyze_file.analyze_source_code("a.rs", source_code)


def get_rust_function_list(source_code):
    return get_rust_fileinfo(source_code).function_list


class TestRust(unittest.TestCase):

    def test_hashed_attribute_in_const_argument_keeps_the_body(self):
        attributes = (
            r'#[doc = r#"quoted \" and ] or {"#]',
            '''#[cfg_attr(all(), doc = r##"literal "# and ]
                    more { documentation"##)]''',
        )
        for attribute in attributes:
            with self.subTest(attribute=attribute):
                result = get_rust_function_list('''struct Tag<const N: usize>;

                fn header(present: bool) -> Tag<{
                    %s
                    { 1 }
                }> {
                    if present { Tag } else { Tag }
                }

                fn sibling() {}
                ''' % attribute)
                end = 8 + attribute.count('\n')
                self.assertEqual(
                    [('header', 3, end, 2), ('sibling', end + 2, end + 2, 1)],
                    [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity)
                     for f in result])

    def test_split_attribute_in_const_argument_keeps_the_body(self):
        for documentation in ('"a } in the docs"', 'r#"a } in the docs"#',
                              'stringify!({ [Tag]; } > { Tag })'):
            with self.subTest(documentation=documentation):
                result = get_rust_function_list('''struct Tag<const N: usize>;

                fn header(present: bool) -> Tag<{
                    #[cfg_attr(
                        all(),
                        doc = %s
                    )]
                    { 1 }
                }> {
                    if present { Tag } else { Tag }
                }

                fn sibling() {}
                ''' % documentation)
                self.assertEqual(
                    [('header', 3, 11, 2), ('sibling', 13, 13, 1)],
                    [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity)
                     for f in result])

    def test_raw_attribute_leaves_the_inline_item_visible(self):
        cases = (
            ('''#[doc = r#"First paragraph with a ].
Second paragraph."#] pub fn documented(yes: bool) { if yes {} }

pub fn sibling() {}''', [('documented', 2, 2, 2), ('sibling', 4, 4, 1)]),
            ('''pub struct Settings;
impl Settings {
    #[doc = r#"A configured value.
    This value is cheap to read."#] pub fn load(reload: bool) {
        if reload {}
    }

    pub fn sibling() {}
}''', [('load', 4, 6, 2), ('sibling', 8, 8, 1)]),
        )
        for source, expected in cases:
            with self.subTest(source=source):
                self.assertEqual(
                    expected,
                    [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity)
                     for f in get_rust_function_list(source)])

    def test_nested_doc_attributes_keep_signature_boundaries(self):
        cases = (
            ('''pub struct Tag<const N: usize>;

pub fn header(present: bool) -> Tag<{
    #[doc = stringify!(
        #[allow(dead_code)])]
    let value = 1;
    value
}> {
    if present { Tag } else { Tag }
}
pub fn sibling() {}''', [('header', 3, 10, 2), ('sibling', 11, 11, 1)]),
            ('''pub struct Tag;
macro_rules! result_type {
    ($($t:tt)*) => { Tag };
}
pub fn header(present: bool) -> result_type!(
    #[doc = stringify!(
        #[doc = r#"] ["#])]
) {
    if present { Tag } else { Tag }
}
pub fn sibling() {}''', [('header', 5, 10, 2), ('sibling', 11, 11, 1)]),
        )
        for source, expected in cases:
            with self.subTest(source=source):
                self.assertEqual(
                    expected,
                    [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity)
                     for f in get_rust_function_list(source)])

    def test_split_doc_value_keeps_the_following_items(self):
        for return_type in ('', ' -> Vec<'):
            with self.subTest(return_type=return_type):
                result = get_rust_function_list('''#[doc = stringify!(
    #[allow(dead_code)] fn template()%s
)]
pub fn documented(flag: bool) { if flag {} }
pub fn sibling() {}''' % return_type)
                self.assertEqual(
                    [('documented', 4, 4, 2), ('sibling', 5, 5, 1)],
                    [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity)
                     for f in result])

    def test_split_doc_value_does_not_count_example_code(self):
        result = get_rust_function_list('''fn outer(flag: bool) {
    #[doc = stringify!(
        #[allow(dead_code)] fn template() { if true {} }
    )]
    fn actual(flag: bool) { if flag {} }
    if flag { actual(flag); }
}
fn sibling() {}''')
        self.assertEqual(
            [('actual', 5, 5, 2), ('outer', 1, 7, 2), ('sibling', 8, 8, 1)],
            [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity)
             for f in result])

    def test_split_doc_value_with_raw_attribute_name_keeps_items(self):
        result = get_rust_function_list('''#[r#doc = stringify!(
    #[allow(dead_code)] fn template() -> Vec<
)]
pub fn documented(flag: bool) { if flag {} }
pub fn sibling() {}''')
        self.assertEqual(
            [('documented', 4, 4, 2), ('sibling', 5, 5, 1)],
            [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity)
             for f in result])

    def test_nested_attribute_preserves_the_outer_doc_boundary(self):
        result = get_rust_function_list('''#[cfg_attr(all(), doc = stringify!(
    #[allow(dead_code)] fn template() -> Vec<))] pub fn documented(flag: bool) { if flag {} }
pub fn sibling() {}''')
        self.assertEqual(
            [('documented', 2, 2, 2), ('sibling', 3, 3, 1)],
            [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity)
             for f in result])

    def test_conditional_doc_value_keeps_executable_items(self):
        for example in ('r#await', '# +', 'let'):
            with self.subTest(example=example):
                result = get_rust_function_list('''#[cfg_attr(all(), doc = stringify!(
    %s fn template() -> Vec<
))]
pub fn documented(flag: bool) { if flag {} }
pub fn sibling() {}''' % example)
                self.assertEqual(
                    [('documented', 4, 4, 2), ('sibling', 5, 5, 1)],
                    [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity)
                     for f in result])

    def test_nested_conditional_doc_keeps_executable_items(self):
        result = get_rust_function_list('''#[cfg_attr(all(), cfg_attr(all(), r#doc = stringify!(
    r#await fn template() -> Vec<
)))]
pub fn documented(flag: bool) { if flag {} }
pub fn sibling() {}''')
        self.assertEqual(
            [('documented', 4, 4, 2), ('sibling', 5, 5, 1)],
            [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity)
             for f in result])

    def test_comment_trivia_does_not_hide_a_procedural_attribute(self):
        result = get_rust_function_list('''use thiserror::Error;

#[derive(Debug, Error)]
# // [doc = example
[error("{}", {
    fn describe() -> &'static str { "closed" }
    describe()
})]
pub struct Closed;

pub fn verify() -> String { Closed.to_string() }
pub fn sibling() {}''')
        self.assertEqual(
            [('describe', 6, 6, 1), ('verify', 11, 11, 1), ('sibling', 12, 12, 1)],
            [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity)
             for f in result])

    def test_doc_values_keep_raw_literal_delimiters_opaque(self):
        cases = (
            '''#[doc = stringify!(
    cr#"" ] "# "" fn fake() -> Vec<
)]
fn host(x: bool) { if x {} }
fn sibling() {}''',
            '''#[cfg_attr(all(), doc = stringify!(
    #br#"" ] "# "" fn fake() -> Vec<
))]
fn host(x: bool) { if x {} }
fn sibling() {}''',
        )
        for source in cases:
            with self.subTest(source=source):
                self.assertEqual(
                    [('host', 4, 4, 2), ('sibling', 5, 5, 1)],
                    [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity)
                     for f in get_rust_function_list(source)])

    def test_main(self):
        result = get_rust_function_list('''
        fn main() {
            println!("Hello, world!");
        }
        ''')
        self.assertEqual(1, len(result))
        self.assertEqual('main', result[0].name)

    def test_return(self):
        result = get_rust_function_list('''
        fn plus_one(x: i32) -> i32 {
            x + 1;
        }
        ''')
        self.assertEqual(1, len(result))
        self.assertEqual('plus_one', result[0].name)

    def test_empty_match(self):
        result = get_rust_function_list('''
        fn main() {
            match a() {}
        }
        ''')
        self.assertEqual(1, len(result))
        self.assertEqual(1, result[0].cyclomatic_complexity)

    def test_generic(self):
        result = get_rust_function_list('''
        fn largest<T>(list: &[T]) -> T {
            let mut largest = list[0];

            for &item in list.iter() {
                if item > largest {
                    largest = item;
                }
            }

            largest
        }

        fn main() {
            match a() {}
        }
        ''')
        self.assertEqual(2, len(result))
        self.assertEqual('largest', result[0].name)
        self.assertEqual(3, result[0].cyclomatic_complexity)

    def test_generic_with_where(self):
        result = get_rust_function_list('''
        fn some_function<T, U>(t: T, u: U) -> i32
            where T: Display + Clone,
                  U: Clone + Debug {
                  }
        ''')
        self.assertEqual(1, len(result))
        self.assertEqual(2, result[0].cyclomatic_complexity)

    def test_parameter_of_function_type(self):
        result = get_rust_function_list('''
        fn first(list: &[i32], less: impl Fn(i32, i32) -> bool) -> i32 {
            list[0]
        }
        fn apply(callback: fn(i32, i32) -> i32) -> i32 {
            callback(1, 2)
        }
        ''')
        self.assertEqual([('first', 2), ('apply', 1)],
                         [(f.name, f.parameter_count) for f in result])
        self.assertEqual(['list : & [ i32 ]', ' less : impl Fn i32 , i32 -> bool'],
                         result[0].full_parameters)
        self.assertEqual(['list', 'less'], result[0].parameters)

    def test_parameter_with_generic_arguments_or_a_tuple_type(self):
        result = get_rust_function_list('''
        fn from(item: HashMap<K, V, RandomState>, sizes: [u8; 4]) -> Self {
            item
        }
        fn pairs(ignored: (u8, u8), pairs: Vec<(u8, u8)>) -> usize {
            pairs.len()
        }
        ''')
        self.assertEqual([('from', 2), ('pairs', 2)],
                         [(f.name, f.parameter_count) for f in result])

    def test_parameter_with_a_pattern(self):
        result = get_rust_function_list('''
        fn add((ax, ay): Point<Fe>, b: Fe) -> Fe {
            ax
        }
        fn norm(Point { x, y }: Point) -> i32 {
            x
        }
        fn first(&(a, b): &(i32, i32)) -> i32 {
            a
        }
        ''')
        self.assertEqual([('add', 2), ('norm', 1), ('first', 1)],
                         [(f.name, f.parameter_count) for f in result])

    def test_comparison_in_array_length_does_not_join_parameters(self):
        result = get_rust_function_list('''
        fn flags(bits: [u8; (1 < 2) as usize], extra: u8) {}
        fn path(out: <T as Tr>::Out, extra: u8) {}
        ''')
        self.assertEqual([('flags', 2), ('path', 2)],
                         [(f.name, f.parameter_count) for f in result])

    def test_trait_declarations_leave_default_method(self):
        result = get_rust_function_list('''
        use std::path::Path;

        pub trait Installable {
            fn install_path(&self) -> &Path;
            fn write_to<W>(&self, writer: W) -> std::io::Result<()>
            where W: std::io::Write;

            fn to_resolution(&self, cached: bool) -> u32 {
                if cached { return 1; }
                0
            }
        }
        ''')
        self.assertEqual(['to_resolution'], [function.name for function in result])
        self.assertEqual((9, 12, 2), (result[0].start_line, result[0].end_line,
                                      result[0].cyclomatic_complexity))

    def test_extern_declaration_leaves_nested_wrapper(self):
        result = get_rust_function_list('''
        pub fn process_id() -> u32 {
            unsafe extern "C" {
                fn getpid() -> i32;
            }
            fn is_valid(pid: i32) -> bool {
                pid > 0
            }
            let pid = unsafe { getpid() };
            if is_valid(pid) { pid as u32 } else { 0 }
        }
        ''')
        self.assertEqual(['is_valid', 'process_id'], [function.name for function in result])
        self.assertEqual(2, result[1].cyclomatic_complexity)
        self.assertEqual(8, result[1].nloc)

    def test_default_method_with_array_return_type_has_a_body(self):
        result = get_rust_function_list('''
        pub trait Header {
            fn checksum(&self) -> [u8; 4];
            fn magic(&self) -> [u8; 4] {
                *b"RIFF"
            }
        }
        ''')
        self.assertEqual(['magic'], [function.name for function in result])
        self.assertEqual((4, 6), (result[0].start_line, result[0].end_line))

    def test_return_type_macro_can_contain_semicolon(self):
        result = get_rust_function_list('''
        macro_rules! packet_type {
            ($item:ty; $size:expr) => { [$item; $size] };
        }

        pub fn header() -> packet_type!(u8; 4) {
            *b"RIFF"
        }
        ''')
        self.assertEqual(['header'], [function.name for function in result])
        self.assertEqual((6, 8), (result[0].start_line, result[0].end_line))

    def test_type_macro_with_raw_byte_string_keeps_function_body(self):
        result = get_rust_function_list('''
        macro_rules! bytes_for {
            ($literal:literal) => { [u8; $literal.len()] };
        }

        pub fn header() -> bytes_for!(br#"RIFF"#)
        where
            (): Sized,
        {
            *b"RIFF"
        }

        pub fn chunk_count() -> usize {
            1
        }
        ''')
        self.assertEqual(['header', 'chunk_count'], [function.name for function in result])
        self.assertEqual((6, 11), (result[0].start_line, result[0].end_line))

    def test_type_macro_with_hidden_opening_bracket_keeps_function(self):
        result = get_rust_function_list('''
        macro_rules! packet_type {
            ($magic:literal, [$($flag:ident),* $(,)?]; $bytes:ty) => { $bytes };
        }

        pub fn header() -> packet_type!(
            br#"RIFF"#, [
                little_endian,
            ]; [u8; 4]
        ) {
            *b"RIFF"
        }

        pub fn chunk_count() -> usize {
            1
        }
        ''')
        self.assertEqual(['header', 'chunk_count'], [function.name for function in result])
        self.assertEqual((6, 12), (result[0].start_line, result[0].end_line))

    def test_forgive_in_foreign_block_stays_with_the_declaration(self):
        result = get_rust_function_list('''
        unsafe extern "C" {
            // #lizard forgives
            fn getpid() -> i32;
        }

        pub struct Process {}

        pub fn pid() -> i32 {
            unsafe { getpid() }
        }

        pub fn parent_pid() -> i32 {
            // #lizard forgives
            unsafe extern "C" {
                fn getppid() -> i32;
            }
            unsafe { getppid() }
        }

        pub fn pid_from_local_binding() -> i32 {
            unsafe extern "C" {
                // #lizard forgives
                fn getpid() -> i32;
            }
            unsafe { getpid() }
        }
        ''')
        self.assertEqual(['pid', 'pid_from_local_binding'], [function.name for function in result])

    def test_type_macro_with_hashless_raw_path_keeps_function(self):
        result = get_rust_function_list(r'''
        macro_rules! path_buf_type {
            ($root:literal, [$($dir:literal),+]; $cap:expr) => { [u8; $cap] };
        }

        pub fn default_path() -> path_buf_type!(r"C:\", ["Program Files"]; 32) {
            [0; 32]
        }

        pub fn default_size() -> usize {
            32
        }
        ''')
        self.assertEqual(['default_path', 'default_size'], [function.name for function in result])
        self.assertEqual((6, 8), (result[0].start_line, result[0].end_line))

    def test_callback_fields_and_foreign_declaration_have_no_body(self):
        result = get_rust_function_list('''
        pub struct Signal {
            pub first: Option<extern "C" fn(i32)>,
            pub second: Option<extern "C" fn(i32)>,
        }
        unsafe extern "C" {
            pub fn signal();
        }
        ''')
        self.assertEqual([], result)

    def test_comparison_in_const_bound_keeps_parameter_list(self):
        result = get_rust_function_list('''pub trait Encoder<const WIDE: bool> {
            fn encode(bytes: &[u8]) -> usize;
        }

        const HEADER_BYTES: usize = 16;

        pub fn encode_header<E: Encoder<{ HEADER_BYTES > 8 }>>(bytes: &[u8]) -> usize {
            E::encode(bytes)
        }

        pub fn header_size() -> usize {
            HEADER_BYTES
        }
        ''')
        self.assertEqual(
            [('encode_header', 7, 9, 1), ('header_size', 11, 13, 0)],
            [(f.name, f.start_line, f.end_line, f.parameter_count)
             for f in result])

    def test_const_arguments_do_not_start_function_bodies(self):
        result = get_rust_function_list('''pub struct Tag<const N: u8>;

        pub trait Header {
            fn tag() -> Tag<{ b'A' + 1 }>;
            fn size() -> usize { 4 }
        }

        fn header(cached: bool) -> Option<Tag<{ b'A' + 1 }>> {
            if cached { Some(Tag) } else { None }
        }
        ''')
        self.assertEqual(
            [('size', 5, 5, 1), ('header', 8, 10, 2)],
            [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity)
             for f in result])

    def test_braced_macro_in_return_type_does_not_start_function_body(self):
        result = get_rust_function_list('''macro_rules! header_type {
            ($size:expr) => { [u8; $size] };
        }

        fn magic() -> header_type!{4} {
            *b"RIFF"
        }

        fn wait() -> ! {
            loop { std::thread::park(); }
        }
        ''')
        self.assertEqual(
            [('magic', 5, 7), ('wait', 9, 11)],
            [(f.name, f.start_line, f.end_line) for f in result])

    def test_raw_text_in_braced_macro_keeps_the_following_method(self):
        result = get_rust_function_list('''macro_rules! header_type {
            ($label:literal) => { u8 };
        }

        trait Header {
            fn tag() -> header_type!{
                r"RIFF"
            };

            fn size() -> u8 {
                4
            }
        }
        ''')
        self.assertEqual(
            [('size', 10, 12)],
            [(f.name, f.start_line, f.end_line) for f in result])

    def test_hashed_raw_literal_keeps_braced_macro_delimiters(self):
        result = get_rust_function_list('''macro_rules! label_type {
            ($label:literal) => { [u8; $label.len()] };
        }

        fn label() -> label_type!{br#"DATA"#} {
            *b"DATA"
        }

        fn next() -> usize {
            4
        }
        ''')
        self.assertEqual(
            [('label', 5, 7), ('next', 9, 11)],
            [(f.name, f.start_line, f.end_line) for f in result])

    def test_attribute_in_const_argument_keeps_the_body(self):
        for attribute in ('#[allow(unused)]', '#[cfg_attr(target_pointer_width = "64", allow(unused))]'):
            with self.subTest(attribute=attribute):
                result = get_rust_function_list('''pub struct Tag<const N: usize>;

                fn header(present: bool) -> Option<Tag<{
                    %s
                    { 1 }
                }>> {
                    if present { Some(Tag) } else { None }
                }
                ''' % attribute)
                self.assertEqual(
                    [('header', 3, 8, 2)],
                    [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity)
                     for f in result])

    def test_attributed_array_element_keeps_the_const_bound_and_sibling(self):
        result = get_rust_function_list('''#![allow(dead_code)]
        trait Header<const N: usize> {}
        fn encode<T: Header<{
            const FIELDS: &[&str] = &["id", #[cfg(feature = "checksum")] "checksum"];
            if FIELDS.len() > 1 { 2 } else { 1 }
        }>>(value: &T) -> usize {
            if std::mem::size_of_val(value) > 0 { 1 } else { 0 }
        }
        fn next() {}
        ''')
        self.assertEqual(
            [('encode', 3, 8, 3), ('next', 9, 9, 1)],
            [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity)
             for f in result])

    def test_attributed_callback_keeps_closure_complexity(self):
        result = get_rust_function_list('''fn fallback() -> u8 { 2 }

        fn callbacks() -> &'static [fn() -> u8] {
            &[
                #[cfg(debug_assertions)] || 1,
                fallback,
            ]
        }
        fn after() {}
        ''')
        self.assertEqual(
            [('fallback', 1, 1, 1), ('callbacks', 3, 8, 1), ('after', 9, 9, 1)],
            [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity)
             for f in result])

    def test_multiline_attribute_does_not_change_array_parameter(self):
        result = get_rust_function_list('''fn wrapper() {
            fn choose(candidate: [bool; {
                #[doc = stringify!(
                    fast_mode || recovery_mode
                )]
                const CHANNELS: usize = 1;
                CHANNELS
            }]) -> bool {
                candidate[0]
            }
            choose([false]);
        }
        fn after() {}
        ''')
        self.assertEqual(['choose', 'wrapper', 'after'], [f.name for f in result])
        self.assertEqual(
            ['candidate : [ bool ; { const CHANNELS : usize = 1 ; CHANNELS } ]'],
            result[0].full_parameters)

    def test_multiline_attribute_keeps_the_braced_return_type(self):
        for doc in ('"part one\n        part two with ] and }"',
                    'r##"part one "#\n        part two with ] and }"##'):
            with self.subTest(doc=doc):
                result = get_rust_function_list('''#![allow(dead_code, unused_doc_comments)]
                struct Tag<const N: usize>;
                fn header(present: bool) -> Tag<{
                    #[cfg_attr(
                        all(),
                        doc = %s
                    )]
                    { 1 }
                }> {
                    if present { Tag } else { Tag }
                }
                fn next() {}
                ''' % doc)
                self.assertEqual(
                    [('header', 3, 12, 2), ('next', 13, 13, 1)],
                    [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity)
                     for f in result])

    def test_type_token_in_macro_keeps_the_condition_boundary(self):
        result = get_rust_function_list('''fn parse(input: ParseStream, b: bool) -> usize {
            if input.peek(Token![type]) { 1 } else if b { 2 } else { 3 }
        }''')
        self.assertEqual([('parse', 3)],
                         [(f.name, f.cyclomatic_complexity) for f in result])

    def test_type_metavariable_keeps_the_first_attributed_method(self):
        result = get_rust_function_list('''macro_rules! impl_id {
            ($type:ident) => {
                impl $type {
                    #[inline]
                    fn id(&self) -> u8 { self.0 }
                }
            };
        }
        struct User(u8);
        impl_id!(User);
        fn sibling() {}
        ''')
        self.assertEqual(
            [('id', 5, 5), ('sibling', 11, 11)],
            [(f.name, f.start_line, f.end_line) for f in result])

    def test_bodyless_signature_in_macro_keeps_wrapper_and_next_function(self):
        result = get_rust_function_list('''fn read(value: i32) -> i32 {
    syscall! {
        fn fetch(input: i32) via SYS_fetch -> i32
    }
    convert(unsafe { fetch(value) })
}
fn next(ok: bool) -> i32 { if ok { 1 } else { 0 } }''')

        self.assertEqual(
            [('read', 1, 6, 1), ('next', 7, 7, 2)],
            [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity) for f in result])

    def test_macro_signature_does_not_move_forgive_to_another_function(self):
        forgive = '/* #lizard forgive */'
        for before, wrapper, macro, after, expected in (
                (forgive, '', '', '', ['next']),
                ('', forgive, '', '', ['next']),
                ('', '', forgive, '', ['read', 'next']),
                ('', '', '', forgive, ['read'])):
            with self.subTest(wrapper=wrapper, expected=expected):
                result = get_rust_function_list('''%s
                fn read() -> i32 {
                    %s
                    syscall! { %s fn fetch() via SYS_fetch -> i32 }
                    convert(unsafe { fetch() })
                }
                %s
                fn next() {}
                ''' % (before, wrapper, macro, after))
                self.assertEqual(expected, [f.name for f in result])

    def test_stringified_signature_can_end_a_function_body(self):
        for expression in ('stringify!(fn read() -> i32)', 'stringify![fn read() -> i32]'):
            with self.subTest(expression=expression):
                result = get_rust_function_list('''fn label() -> &'static str { %s }
                fn after() {}
                ''' % expression)
                self.assertEqual([('label', 1, 1), ('after', 2, 2)],
                                 [(f.name, f.start_line, f.end_line) for f in result])

    def test_partial_return_type_in_macro_tokens_keeps_following_functions(self):
        for prefix in ('#[cfg_attr(any(), my_attr(fn fake() -> Vec<, {}))]',
                       'const S: &str = stringify!(fn fake() -> Vec<);',
                       'const S: &str = stringify![fn fake() -> Vec<];'):
            with self.subTest(prefix=prefix):
                result = get_rust_function_list('''%s
                fn host(flag: bool) { if flag {} }
                fn sibling() {}
                ''' % prefix)
                self.assertEqual(
                    [('host', 2, 2, 2), ('sibling', 3, 3, 1)],
                    [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity)
                     for f in result])

    def test_partial_return_type_keeps_the_next_macro_argument_executable(self):
        result = get_rust_function_list('''macro_rules! evaluate {
            ($prefix:tt, $body:expr) => { $body };
        }
        fn choose(flag: bool) -> u8 {
            evaluate!({fn fake() -> Vec<}, if flag { 1 } else { 0 })
        }
        fn sibling() {}
        ''')
        self.assertEqual(
            [('choose', 4, 6, 2), ('sibling', 7, 7, 1)],
            [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity)
             for f in result])

    def test_quote_interpolation_keeps_macro_and_sibling_ranges(self):
        result = get_rust_function_list('''macro_rules! quote {
            ($($token:tt)*) => { () };
        }
        fn emit() {
            quote! {
                fn visit<T>() -> Option<T>
                where T: Decode<#tag>,
                {
                    None
                }
            }
        }
        fn after() {}
        ''')
        self.assertEqual(
            [('visit', 6, 10), ('emit', 4, 12), ('after', 13, 13)],
            [(f.name, f.start_line, f.end_line) for f in result])

    def test_interpolated_const_argument_keeps_the_quoted_body(self):
        result = get_rust_function_list('''macro_rules! quote {
            ($($token:tt)*) => { stringify!($($token)*) };
        }
        fn emit() -> &'static str {
            quote! {
                fn #name() -> Option<Tag<{ #tag }>> {
                    if #flag { Some(Tag) } else { None }
                }
            }
        }
        fn after() {}
        ''')
        self.assertEqual(
            [('#name', 6, 8, 2), ('emit', 4, 10, 1), ('after', 11, 11, 1)],
            [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity)
             for f in result])

    def test_literal_hash_keeps_the_end_of_a_type_macro(self):
        result = get_rust_function_list('''macro_rules! bytes {
            (# $size:literal) => { [u8; $size] };
        }
        fn tag(flag: bool) -> bytes!{# 4} {
            if flag { *b"RIFF" } else { *b"DATA" }
        }
        fn after() {}
        ''')
        self.assertEqual(
            [('tag', 4, 6, 2), ('after', 7, 7, 1)],
            [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity)
             for f in result])

    def test_standalone_attribute_keeps_metrics(self):
        result = get_rust_function_list('''fn describe(verbose: bool) -> usize {
            #[allow(
                // Keep this binding available for a debugger.
                unused_variables
            )]
            let status = "ready";
            if verbose { 1 } else { 0 }
        }
        fn after() {}
        ''')
        self.assertEqual(
            [('describe', 1, 8, 2, 7, 29), ('after', 9, 9, 1, 1, 6)],
            [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity,
              f.nloc, f.token_count) for f in result])

    def test_nested_functions(self):
        result = get_rust_function_list('''
        fn main() {
            let x = 4;

            fn equal_to_x(z: i32) -> bool { z == x }

            let y = 4;

            assert!(equal_to_x(y));
        }
        ''')
        self.assertEqual(2, len(result))

    def test_lifetime(self):
        result = get_rust_function_list('''
        pub fn func<'a>(a: &'a i64)
        {
            _ = a
        }
        ''')

        self.assertEqual(1, len(result))

    def test_case_as_identifier(self):
        """
        Test that 'case' used as an identifier doesn't add to CCN.
        Rust doesn't have 'case' keyword (uses match expressions with arms).
        """
        code = '''
        fn handle_case_variable(case: i32) -> i32 {
            let case_value = case;
            match case_value {
                1 => println!("one"),
                2 => println!("two"),
                _ => println!("other"),
            }
            case
        }
        '''
        result = get_rust_function_list(code)
        self.assertEqual(1, len(result))

        # 3 match arms → CCN 3. 'case' as an identifier must not add more.
        self.assertEqual(3, result[0].cyclomatic_complexity,
                        "'case' as identifier doesn't add to CCN")

    def test_match_or_patterns_do_not_add_ccn(self):
        code = '''
        fn categorize(value: i32) -> &'static str {
            match value {
                1 | 2 | 3 => "small",
                4 | 5 => "medium",
                6..=10 => "large",
                _ => "other",
            }
        }
        '''
        result = get_rust_function_list(code)
        self.assertEqual(1, len(result))

        # 4 arms → CCN 4. `|` in patterns is not a logical operator.
        self.assertEqual(4, result[0].cyclomatic_complexity)

    def test_match_and_equivalent_if_else_chain_have_same_ccn(self):
        result = get_rust_function_list('''
        fn classify(n: i32) -> &'static str {
            match n {
                0 => "zero",
                1 => "one",
                2 => "two",
                3 => "three",
                4 => "four",
                5 => "five",
                _ => "many",
            }
        }

        fn classify_if(n: i32) -> &'static str {
            if n == 0 {
                "zero"
            } else if n == 1 {
                "one"
            } else if n == 2 {
                "two"
            } else if n == 3 {
                "three"
            } else if n == 4 {
                "four"
            } else if n == 5 {
                "five"
            } else {
                "many"
            }
        }
        ''')
        self.assertEqual(7, result[0].cyclomatic_complexity)
        self.assertEqual(7, result[1].cyclomatic_complexity)

    def test_match_ccn_equals_arm_count(self):
        for arm_count in (2, 5, 10):
            arms = ",\n".join(
                '%s => "%s"' % (i, i) for i in range(arm_count - 1)
            )
            arms += ',\n_ => "other"'
            code = '''
            fn f(n: i32) -> &'static str {
                match n {
                    %s
                }
            }
            ''' % arms
            result = get_rust_function_list(code)
            self.assertEqual(
                arm_count, result[0].cyclomatic_complexity,
                "%s match arms" % arm_count)

    def test_nested_match_adds_inner_arms(self):
        result = get_rust_function_list('''
        fn classify(x: i32, y: i32) -> i32 {
            match x {
                1 => match y {
                    10 => 1,
                    _ => 2,
                },
                _ => 3,
            }
        }
        ''')
        self.assertEqual(3, result[0].cyclomatic_complexity)

    def test_match_with_parenthesized_struct_subject(self):
        result = get_rust_function_list('''
        fn classify() -> i32 {
            match (Foo { a: 1 }) {
                0 => 0,
                1 => 1,
                _ => 2,
            }
        }
        ''')
        self.assertEqual(3, result[0].cyclomatic_complexity)

    def test_loop_has_the_ccn_of_the_equivalent_while(self):
        result = get_rust_function_list('''
        fn with_loop(n: i32) -> i32 {
            let mut total = 0;
            loop {
                if total > n {
                    break;
                }
                total += 1;
            }
            total
        }
        fn with_while(n: i32) -> i32 {
            let mut total = 0;
            while true {
                if total > n {
                    break;
                }
                total += 1;
            }
            total
        }
        ''')
        self.assertEqual([('with_loop', 3), ('with_while', 3)],
                         [(f.name, f.cyclomatic_complexity) for f in result])

    def test_labeled_loop_is_counted(self):
        result = get_rust_function_list('''
        fn find(rows: &[Vec<i32>]) -> Option<i32> {
            'rows: loop {
                for row in rows {
                    if row.is_empty() {
                        break 'rows;
                    }
                }
            }
            None
        }
        ''')
        self.assertEqual(4, result[0].cyclomatic_complexity)

    def test_match_with_a_block_in_its_subject(self):
        result = get_rust_function_list('''
            fn a(x: i32) -> i32 {
                match unsafe { get(x) } {
                    0 => 0,
                    _ => 1,
                }
            }
            fn b(x: i32) -> i32 {
                match if x > 0 { 1 } else { 2 } {
                    1 => 10,
                    2 => 20,
                    _ => 30,
                }
            }
            fn c(x: i32) -> i32 {
                match (if x > 0 { 1 } else { 2 }) {
                    1 => 10,
                    _ => 30,
                }
            }
        ''')
        # b: 1, the `if` and two arms after the first
        self.assertEqual([('a', 2), ('b', 4), ('c', 3)],
                         [(f.name, f.cyclomatic_complexity) for f in result])

    def test_match_without_arms_in_a_macro(self):
        result = get_rust_function_list('''
            fn keyword() -> TokenStream {
                quote!(match value)
            }
            fn after(x: i32) -> i32 {
                if x > 0 { 1 } else { 0 }
            }
            fn statement() -> TokenStream {
                tokens! { match value; }
            }
            fn last() {}
        ''')
        self.assertEqual([('keyword', 2, 4), ('after', 5, 7), ('statement', 8, 10), ('last', 11, 11)],
                         [(f.name, f.start_line, f.end_line) for f in result])

"""Rust numbers and operators are read as the tokens of the language."""

import unittest

from lizard import FileInfoBuilder
from lizard_languages import RustReader
from .testRust import get_rust_function_list


def rust_tokens(source):
    reader = RustReader(FileInfoBuilder('a.rs'))
    return list(reader.preprocess(reader.generate_tokens(source)))


class TestRustNumberAndOperatorTokens(unittest.TestCase):

    def test_range_operators_are_one_token(self):
        self.assertEqual(['0', '..', 'n', ',', 'a', '..=', 'b', ',', '..', 'c', '...'],
                         rust_tokens('0..n, a..=b, ..c ...'))

    def test_float_literals_are_one_token(self):
        self.assertEqual(['100.0', '1.5e3', '2.0e-3', '1.0f64'],
                         rust_tokens('100.0 1.5e3 2.0e-3 1.0f64'))

    def test_ranges_and_tuple_fields_are_not_float_literals(self):
        self.assertEqual(['0', '..', '2', 't', '.', '0', 't', '.', '0', '.', '1', 'f', '(', ')', '.', '0', '.', '1',
                          '1', '.', 'max', '0.5', '..', '1.5'],
                         rust_tokens('0..2 t.0 t.0.1 f().0.1 1.max 0.5..1.5'))

    def test_tuple_fields_after_try_and_block_are_not_float_literals(self):
        self.assertEqual(['x', '?', '.', '1', '.', '0', '}', '.', '1', '.', '0'],
                         rust_tokens('x?.1.0 }.1.0'))

    def test_compound_assignments_are_one_token(self):
        self.assertEqual(['*=', '/=', '%=', '+=', '-='],
                         rust_tokens('*= /= %= += -='))

    def test_function_token_count_with_ranges_floats_and_assignments(self):
        result = get_rust_function_list('''fn scale(mut a: f64, n: usize) -> f64 {
            for _ in 0..=n {
                a *= 1.5;
            }
            a
        }
        ''')
        self.assertEqual(29, result[0].token_count)

    def test_formatting_a_chained_tuple_access_keeps_the_token_count(self):
        for access in ('t.0.1', 't .0.1', 't. 0.1', 't /* pair */.0.1',
                       't\n.0.1', 't. /* pair */ 0.1', 't. // pair\n0.1'):
            with self.subTest(access=access):
                result = get_rust_function_list(
                    'pub fn spaced(t: ((u8,u8),)) -> u8 { ' + access + ' }')
                self.assertEqual(23, result[0].token_count)

    def test_decimal_divisor_after_a_trailing_dot_is_one_token(self):
        for division in ('1. / 0.5', '1. /* c */ / 0.5'):
            with self.subTest(division=division):
                result = get_rust_function_list(
                    'fn half() -> f64 { ' + division + ' }')
                self.assertEqual(12, result[0].token_count)

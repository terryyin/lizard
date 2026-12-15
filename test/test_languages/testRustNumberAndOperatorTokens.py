"""Rust numbers and operators are read as the tokens of the language."""

import unittest

from lizard_languages import RustReader
from .testRust import get_rust_function_list


def rust_tokens(source):
    return [token for token in RustReader.generate_tokens(source) if not token.isspace()]


class TestRustNumberAndOperatorTokens(unittest.TestCase):

    def test_range_operators_are_one_token(self):
        self.assertEqual(['0', '..', 'n', ',', 'a', '..=', 'b', ',', '..', 'c', '...'],
                         rust_tokens('0..n, a..=b, ..c ...'))

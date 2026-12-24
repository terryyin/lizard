import unittest

from .go_helpers import nesting_depths


NAMES_THAT_ARE_NOT_GO_KEYWORDS = ('def', 'try', 'catch', 'while', 'foreach')


class TestGoNestingDepthKeywords(unittest.TestCase):

    def test_variable_opens_no_level(self):
        for name in NAMES_THAT_ARE_NOT_GO_KEYWORDS:
            with self.subTest(name=name):
                code = """
                func work() int {
                    NAME := g()
                    return NAME + NAME
                }
                """.replace('NAME', name)
                self.assertEqual({'work': 0}, nesting_depths(code))

    def test_label_opens_no_level(self):
        for name in NAMES_THAT_ARE_NOT_GO_KEYWORDS:
            with self.subTest(name=name):
                code = """
                func work(y bool) {
                NAME:
                    for {
                        if y { break NAME }
                    }
                }
                """.replace('NAME', name)
                self.assertEqual({'work': 2}, nesting_depths(code))

    def test_go_keywords_open_a_level(self):
        code = """
        func work(x int, y bool) {
            for {
                switch x {
                case 1:
                    if y { println(x) }
                }
            }
        }
        """
        self.assertEqual({'work': 3}, nesting_depths(code))

import unittest

from lizard import FileAnalyzer, get_extensions


def functions_with_nesting_depth(code, *extensions):
    analyzer = FileAnalyzer(get_extensions([*extensions, 'nd']))
    return analyzer.analyze_source_code('work.go', 'package work\n' + code).function_list


def nesting_depths(code):
    return {f.name: f.max_nesting_depth for f in functions_with_nesting_depth(code)}


def depth_under(header):
    """Give the depths of a function with a nested if below the header."""
    code = """
    func work(n int, k string, q []int, m map[string]int, a, y, online bool) {
        %s
            if online { println(n) }
        }
    }
    """ % header
    return nesting_depths(code)


class HeaderDepthTestCase(unittest.TestCase):

    def assert_depths_under(self, expected, *headers):
        for header in headers:
            with self.subTest(header=header):
                self.assertEqual(expected, depth_under(header))

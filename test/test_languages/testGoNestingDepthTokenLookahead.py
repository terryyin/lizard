import unittest

from .go_helpers import functions_with_nesting_depth


class TestGoNestingDepthTokenLookahead(unittest.TestCase):

    def test_multiline_map_return_keeps_the_function_literal(self):
        code = """
        func makeMap(y bool) {
            g := func() map
            [string]int {
                if y { return nil }
                return map[string]int{}
            }
            _ = g
        }
        """
        functions = functions_with_nesting_depth(code)

        self.assertEqual([('anonymous__0', 2, 1), ('makeMap', 1, 0)],
                         [(f.name, f.cyclomatic_complexity, f.max_nesting_depth) for f in functions])

    def test_literal_when_an_extension_reads_ahead(self):
        def buffer_all(tokens, _reader):
            return list(tokens)

        def read_ahead(tokens, _reader):
            tokens = iter(tokens)
            previous = next(tokens)
            for token in tokens:
                yield previous
                previous = token
            yield previous

        code = '''func publish(active, enabled bool) {
            if []bool{active}[0] {
                if enabled { println("ready") }
            }
        }
        func next() {}
        '''
        for processor in (buffer_all, read_ahead):
            with self.subTest(processor=processor.__name__):
                functions = functions_with_nesting_depth(code, processor)

                self.assertEqual([('publish', 2), ('next', 0)],
                                 [(f.name, f.max_nesting_depth) for f in functions])

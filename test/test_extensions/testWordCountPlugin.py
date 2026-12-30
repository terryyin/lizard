import json
import unittest
from html.parser import HTMLParser
from unittest.mock import patch
from lizard import FileAnalyzer, get_extensions
from lizard_ext.lizardwordcount import LizardExtension


class FakeReader(object):

    class FI(object) : pass

    def __init__(self):
        self.fileinfo = self.FI()
        self.context = self
    def get_word_map(self):
        return self.fileinfo.wordCount


class TestWordCountPlugin(unittest.TestCase):

    def setUp(self):
        self.reader = FakeReader()
        self.ext = LizardExtension()

    def test_count_one_word(self):
        list(self.ext(["a", "b"], self.reader))
        self.assertEqual(1, self.reader.get_word_map()['a'])
        self.assertEqual(1, self.reader.get_word_map()['b'])

    def test_count_one_word_multiple_times(self):
        list(self.ext(["a", "a"], self.reader))
        self.assertEqual(2, self.reader.get_word_map()['a'])

    def test_count_one_word_multiple_times(self):
        list(self.ext(["a", "a"], self.reader))
        self.assertEqual(2, self.reader.get_word_map()['a'])

    def test_should_not_count_keywords(self):
        list(self.ext(["for"], self.reader))
        self.assertNotIn('for', self.reader.get_word_map())

    def test_should_count_non_keyword(self):
        list(self.ext(["For"], self.reader))
        self.assertIn('For', self.reader.get_word_map())

    def test_should_not_count_string(self):
        list(self.ext(["\"\""], self.reader))
        self.assertEqual(0, len(self.reader.get_word_map()))

    def test_should_not_line_continuer(self):
        list(self.ext(["\\\n"], self.reader))
        self.assertEqual(0, len(self.reader.get_word_map()))

    def test_reduce_the_result(self):
        list(self.ext(["a"], self.reader))
        list(self.ext.cross_file_process([self.reader.fileinfo, self.reader.fileinfo]))
        self.assertEqual(2, self.ext.result['a'])

class TestWordCountOutput(unittest.TestCase):

    def setUp(self):
        self.buf = ''

    def write_to_buffer(self, txt):
            self.buf += txt

    @patch('webbrowser.open')
    @patch('lizard_ext.lizardwordcount.open', create=True)
    def test_should_output_html(self, mock_open, browser_open):
        buf = ""
        mock_open.return_value.__enter__.return_value.write.side_effect = self.write_to_buffer
        ext = LizardExtension()
        ext.result = {'a':123}
        ext.print_result()
        mock_open.assert_called_once_with('codecloud.html', 'w')
        self.assertIn('<html>', self.buf)
        self.assertIn('["a", 123]', self.buf)

    @patch('webbrowser.open')
    @patch('lizard_ext.lizardwordcount.open', create=True)
    def test_should_open_the_browser(self, mock_open, browser_open):
        import os
        ext = LizardExtension()
        ext.result = {'a':123}
        ext.print_result()
        browser_open.assert_called_with('file://' + os.path.abspath('codecloud.html'));


class ScriptCollector(HTMLParser):

    def __init__(self):
        super().__init__()
        self.scripts = []
        self.in_script = False

    def handle_starttag(self, tag, attrs):
        self.in_script = tag == 'script'
        if self.in_script:
            self.scripts.append('')

    def handle_endtag(self, tag):
        self.in_script = False

    def handle_data(self, data):
        if self.in_script:
            self.scripts[-1] += data


class TestWordsInTheTagCloud(unittest.TestCase):

    def print_html(self, result):
        written = []
        ext = LizardExtension()
        ext.result = result
        with patch('webbrowser.open'), \
                patch('lizard_ext.lizardwordcount.open', create=True) as mock_open:
            mock_open.return_value.__enter__.return_value.write.side_effect = written.append
            ext.print_result()
        return ''.join(written)

    def read_tags(self, html):
        collector = ScriptCollector()
        collector.feed(html)
        _, _, rows = collector.scripts[1].partition('tagCloud.render([')
        rows, end, _ = rows.rpartition(']);')
        self.assertEqual(']);', end)
        return json.loads('[' + rows.strip().rstrip(',') + ']')

    def check_word(self, word):
        self.assertEqual([[word, 2], ['z', 1]], self.read_tags(self.print_html({word: 2, 'z': 1})))

    def test_plain_word(self):
        self.check_word('word')

    def test_double_quote(self):
        self.check_word('%"%')

    def test_single_quote(self):
        self.check_word("a'")

    def test_backslash(self):
        self.check_word('a\\b')

    def test_backslash_at_the_end(self):
        self.check_word('a\\')

    def test_backslash_before_a_quote(self):
        self.check_word('a\\"b')

    def test_line_breaks(self):
        self.check_word('a\nb\r\nc')

    def test_end_of_the_script_element(self):
        self.check_word('`</script>`')

    def test_no_markup_in_a_word(self):
        html = self.print_html({'`<!--<script>`': 1})
        self.assertNotIn('`<', html)
        self.assertEqual([['`<!--<script>`', 1]], self.read_tags(html))

    def test_non_ascii_word_does_not_depend_on_the_file_encoding(self):
        html = self.print_html({'caf\u00e9\u2028': 1})
        html.encode('ascii')
        self.assertEqual([['caf\u00e9\u2028', 1]], self.read_tags(html))

    def test_words_of_a_source_file(self):
        ext = LizardExtension()
        code = 'f <- function(x, y) {\n  p <- r"(a\\s\n"b")"\n  x %"% y %"% `it\'s`\n}\n'
        fileinfo = FileAnalyzer(get_extensions([ext])).analyze_source_code('a.R', code)
        list(ext.cross_file_process([fileinfo]))

        tags = dict(self.read_tags(self.print_html(ext.result)))

        self.assertEqual(ext.result, tags)
        self.assertEqual(2, tags['%"%'])
        self.assertEqual(1, tags["`it's`"])
        self.assertEqual(1, tags['r"(a\\s\n"b")"'])

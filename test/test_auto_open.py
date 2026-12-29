# coding=utf-8
import unittest
import codecs
import io
import os
from tempfile import NamedTemporaryFile, TemporaryDirectory
from unittest.mock import patch
from lizard import analyze_file
from lizard_ext import auto_open, auto_read


class TestAutoOpen(unittest.TestCase):

    def write_and_read(self, encoding, content):
        with NamedTemporaryFile() as f:
            filename = f.name
        with io.open(filename, 'w+b') as fh:
            fh.write(content)
            fh.flush()
        with auto_open(filename, 'rt', encoding=encoding) as handle:
            result = handle.read()
        os.unlink(filename)
        return result

    def test_ascii(self):
        result = self.write_and_read("ascii", "abcd123".encode('ascii'))
        self.assertEqual("abcd123", result)

    def test_utf_8(self):
        result = self.write_and_read("utf-8", u"天下太平".encode('utf-8'))
        self.assertEqual(u"天下太平", result)

    def test_utf_8_with_bom(self):
        binary = codecs.BOM_UTF8 + u"天下太平".encode('utf-8')
        result = self.write_and_read("utf-8-sig", binary)
        self.assertEqual(u"天下太平", result)

    def test_utf_8_with_unexpected_bom(self):
        binary = codecs.BOM_UTF8 + u"天下太平".encode('utf-8')
        result = self.write_and_read("utf-8", binary)
        self.assertEqual(u"天下太平", result)


class TestAutoRead(unittest.TestCase):

    def test_at(self):
        result = auto_read(os.path.join(os.path.dirname(os.path.realpath(__file__)), 'data/utf.c'))
        self.assertIn("after", result)


class TestReadWithoutUTF8Locale(unittest.TestCase):
    """The default encoding is cp1252, as on many Windows systems."""

    def setUp(self):
        folder = TemporaryDirectory()
        self.addCleanup(folder.cleanup)
        self.filename = os.path.join(folder.name, 'a.py')
        real_open = io.open

        def cp1252_open(file, mode='r', **kwargs):
            if 'b' not in mode:
                kwargs.setdefault('encoding', 'cp1252')
            return real_open(file, mode, **kwargs)

        patcher = patch('lizard_ext.auto_open.io.open', cp1252_open)
        patcher.start()
        self.addCleanup(patcher.stop)

    def function_names(self, code, encoding):
        with open(self.filename, 'wb') as source:
            source.write(code.encode(encoding))
        result = analyze_file(self.filename)
        return [function.name for function in result.function_list]

    def test_utf_8_function_names(self):
        code = u"def größe(a):\n    return a\n"
        self.assertEqual([u"größe"], self.function_names(code, 'utf-8'))

    def test_default_encoding_still_works(self):
        code = u"def größe(a):\n    return a\n"
        self.assertEqual([u"größe"], self.function_names(code, 'cp1252'))

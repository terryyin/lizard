import unittest
from unittest.mock import Mock, patch
from lizard import get_extensions, FileAnalyzer
from lizard_ext.lizardio import LizardExtension as FanInOut
from lizard_ext.lizardoutside import LizardExtension as Outside
from lizard import OutputScheme, FileInformation, FunctionInfo
import importlib


class FakeExtension:
    def LizardExtension(self):
        return "fake extension"


@patch.object(importlib, 'import_module')
class Test_mounting_extensions(unittest.TestCase):
    def test_should_append_extension_at_the_end_by_default(self, mock_import):
        mock_import.return_value = FakeExtension()
        exts = get_extensions(["my_ext"])
        self.assertEqual("fake extension", exts[-1])

    def test_should_insert_extension_at_the_index_when_specified(self, mock_import):
        extension = Mock(ordering_index=1)
        del extension.AVERAGE_CAPTION
        mock_import.return_value = extension
        exts = get_extensions([extension])
        self.assertEqual(extension, exts[1])


class Test_order_of_the_outside_extension(unittest.TestCase):

    def test_outside_runs_last_and_the_others_keep_their_order(self):
        def first(tokens, _): return tokens
        def second(tokens, _): return tokens
        def at_the_start(tokens, _): return tokens
        def past_the_end(tokens, _): return tokens
        at_the_start.ordering_index = 0
        past_the_end.ordering_index = 99

        for outside in ("outside", "OUTSIDE", Outside()):
            with self.subTest(outside=outside):
                exts = get_extensions([first, outside, second, at_the_start, past_the_end])
                self.assertEqual(
                    [at_the_start] + get_extensions([]) + [first, second, past_the_end], exts[:-1])
                self.assertIsInstance(exts[-1], Outside)

    def test_outside_keeps_its_place_until_the_others_have_theirs(self):
        def other(tokens, _): return tokens
        def indexed(tokens, _): return tokens

        for index, names, expected in (
                (-1, [other, "outside", indexed], [other, indexed]),
                (6, ["outside", other, indexed], [indexed, other])):
            with self.subTest(index=index):
                indexed.ordering_index = index
                exts = get_extensions(names)
                self.assertEqual(get_extensions([]) + expected, exts[:-1])
                self.assertIsInstance(exts[-1], Outside)

    def test_extension_that_is_equal_to_outside_keeps_its_place(self):
        class EqualToOutside:
            def __eq__(self, other):
                return self is other or isinstance(other, Outside)

        custom, outside = EqualToOutside(), Outside()
        exts = get_extensions([custom, outside])
        self.assertEqual([id(custom), id(outside)], [id(ext) for ext in exts[-2:]])

    def test_ordering_index_must_be_a_number(self):
        def custom(tokens, _): return tokens
        custom.ordering_index = None

        with self.assertRaises(TypeError):
            get_extensions(["outside", custom])

    def test_extension_after_outside_can_read_ahead(self):
        for filename, source, expected in (
                ("a.kt", "interface I { fun f(a: Int): Int }", ["*global*"]),
                ("a.scala", "trait I { def f(a: Int): Int }", ["*global*"]),
                ("a.c", "int f(int a) { return a; }", ["f", "*global*"])):
            with self.subTest(filename=filename):
                analyzer = FileAnalyzer(get_extensions(["outside", read_ahead, read_ahead]))
                result = analyzer.analyze_source_code(filename, source)
                self.assertEqual(expected, [f.name for f in result.function_list])

    def test_custom_extension_ends_before_the_global_function_is_reported(self):
        reported = []

        def custom(tokens, reader):
            yield from tokens
            reported.extend(f.name for f in reader.context.fileinfo.function_list)

        result = FileAnalyzer(get_extensions(["outside", custom])).analyze_source_code(
            "a.c", "int a; int f() { return 1; }")
        self.assertEqual(["f"], reported)
        self.assertEqual(["f", "*global*"], [f.name for f in result.function_list])


def read_ahead(tokens, _):
    tokens = iter(tokens)
    previous = next(tokens)
    for token in tokens:
        yield previous
        previous = token
    yield previous


class Test_using_extensions(unittest.TestCase):
    def setUp(self):
        self.func = FunctionInfo("foo", 'FILENAME', 100)
        self.file_info = FileInformation("filename", 10, [self.func])

    def test_should_generate_property_for_file_info(self):
        class MyExt:
            FUNCTION_INFO = {"max_nesting_depth": {"caption": "  ND  ", "average_caption": " Avg.ND "}}

        OutputScheme([MyExt()]).patch_for_extensions()
        self.func.max_nesting_depth = 1.5
        self.assertEqual(self.file_info.average_max_nesting_depth, 1.5)


class Test_using_multiple_base_extensions(unittest.TestCase):
    def setUp(self):
        self.ext = FanInOut()
        self.lizard_object = FileAnalyzer(get_extensions(
            ["io", "ns", "nd"])).analyze_source_code("a.cpp", """int foo(){
                                                                              bar();
                                                                              if(a){
                                                                                  b;
                                                                              }
                                                                          }
                                                              int bar(){foo();};""")

    def test_reduce_func_in_lizardio(self):
        lizard_object = None
        self.assertRaises((AttributeError, TypeError, ValueError), list(self.ext.cross_file_process([lizard_object])))


    def test_all_extension_simultaneously(self):
        list(self.ext.cross_file_process([self.lizard_object]))
        correct_max_nd = {'foo': 1,
                          'bar': 0}
        correct_max_nested_struct = {'foo': 1,
                                     'bar': 0}
        correct_fan_out = {'foo': 1,
                           'bar': 1}
        correct_general_fan_out = {'foo': 1,
                                   'bar': 1}
        correct_fan_in = {'foo': 1,
                          'bar': 1}
        self.assertDictEqual(correct_max_nd,
                             {func.name: func.max_nesting_depth for func in self.lizard_object.function_list})
        self.assertDictEqual(correct_max_nested_struct,
                             {func.name: func.max_nested_structures for func in self.lizard_object.function_list})
        self.assertDictEqual(correct_fan_out,
                             {func.name: func.fan_out for func in self.lizard_object.function_list})
        self.assertDictEqual(correct_general_fan_out,
                             {func.name: func.general_fan_out for func in self.lizard_object.function_list})
        self.assertDictEqual(correct_fan_in,
                             {func.name: func.fan_in for func in self.lizard_object.function_list})

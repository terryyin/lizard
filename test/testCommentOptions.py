import unittest
from unittest.mock import Mock, patch

import pytest

from lizard import FileAnalyzer, get_extensions
from .testHelpers import get_cpp_function_list, get_cpp_fileinfo

class TestCommentOptions(unittest.TestCase):

    def test_function_with_comment_option_should_be_forgiven(self):
        function_list = get_cpp_function_list("void foo(){/* #lizard forgives*/}")
        self.assertEqual(0, len(function_list))

    def test_function_with_comment_option_before_it_should_be_forgiven(self):
        function_list = get_cpp_function_list("/* #lizard forgives*/void foo(){}")
        self.assertEqual(0, len(function_list))

    def test_function_after_comment_option_should_not_be_forgiven(self):
        function_list = get_cpp_function_list("/* #lizard forgives*/void foo(){}void bar(){}")
        self.assertEqual(1, len(function_list))

    def test_generated_code_should_be_ignored(self):
        function_list = get_cpp_function_list("/* GENERATED CODE */void foo(){}")
        self.assertEqual(0, len(function_list))

    def test_function_with_single_metric_forgiveness_is_stored(self):
        fileinfo = get_cpp_fileinfo("void foo(){/* #lizard forgives(length) */}")
        self.assertEqual(1, len(fileinfo.function_list))
        self.assertEqual({'length'}, fileinfo.function_list[0].forgiven_metrics)

    def test_function_with_multiple_metrics_forgiveness(self):
        fileinfo = get_cpp_fileinfo(
            "void foo(){/* #lizard forgives(length, parameter_count) */}")
        self.assertEqual(1, len(fileinfo.function_list))
        self.assertEqual(
            {'length', 'parameter_count'},
            fileinfo.function_list[0].forgiven_metrics)

    def test_function_with_forgives_without_parentheses_still_works(self):
        function_list = get_cpp_function_list("void foo(){/* #lizard forgives */}")
        self.assertEqual(0, len(function_list))


@pytest.mark.parametrize('filename, header, signature, implementation, name', (
    ('cache.java', 'abstract class Cache {', 'abstract int read();',
     'int refresh() { return 1; }', 'Cache::refresh'),
    ('cache.cpp', 'struct Cache {', 'virtual int read() = 0;',
     'int refresh() { return 1; }', 'Cache::refresh'),
    ('cache.cs', 'abstract class Cache {', 'public abstract int Read();',
     'int Refresh() { return 1; }', 'Cache::Refresh'),
    ('cache.ts', 'abstract class Cache {', 'abstract read(): number;',
     'refresh(): number { return 1; }', 'refresh'),
    ('cache.scala', 'trait Cache {', 'def read(): Int',
     'def refresh(): Int = { 1 }', 'refresh'),
    ('cache.swift', 'protocol Cache {', 'func read() -> Int',
     '}\nfunc refresh() -> Int { return 1', 'refresh'),
    ('cache.kt', 'abstract class Cache {', 'abstract fun read(): Int',
     'fun refresh(): Int { return 1; }', 'refresh'),
))
def test_forgiveness_stays_with_a_bodyless_declaration(
        filename, header, signature, implementation, name):
    code = f'{header}\n// #lizard forgives\n{signature}\n{implementation}\n}}'
    analyzer = FileAnalyzer(get_extensions([]))

    functions = analyzer.analyze_source_code(filename, code).function_list

    assert [function.name for function in functions] == [name]


def test_forgiveness_after_scala_signature_applies_to_the_next_method():
    code = '''trait Cache {
    def read(): Int
    // #lizard forgives
    private def refresh(): Int = { 1 }
    def live(): Int = 2
}
'''
    analyzer = FileAnalyzer(get_extensions([]))

    functions = analyzer.analyze_source_code('cache.scala', code).function_list

    assert [function.name for function in functions] == ['live']

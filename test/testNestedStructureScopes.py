import unittest

import pytest

from lizard import FileAnalyzer, get_extensions
from lizard_languages.kotlin import KotlinReader
from lizard_ext.lizardns import LizardExtension

from .testNestedStructures import process_cpp


class TestCppNestedStructureScopes(unittest.TestCase):

    def test_scope(self):
        result = process_cpp("""
        x c() {
          {{{{{{for (a : c) {
            {{{{if(a != 0) {{{{
                a = b;
            }}}}}}}}
          }}}}}}}
        }
        """)
        self.assertEqual(2, result[0].max_nested_structures)

    def test_gotcha_if_else(self):
        """The last 'else' is associated with the innermost 'if'."""
        result = process_cpp("""
        x c() {
          if (a)
            if (b)
              call();
          else  // Deceiving indentation!
              for (auto c : d)  // #3 control structure is here!
                call(c);
        }
        """)
        self.assertEqual(3, result[0].max_nested_structures)

    def test_non_structure_braces(self):
        """Extra braces for initializer lists may confuse the nesting level."""
        result = process_cpp("""
        x c() {
          if (a) return {{}};  // Initializer list with a braceless structure.
          if (b)
            if (c)
              if (d) return 42;
        }
        """)
        self.assertEqual(3, result[0].max_nested_structures)

    def test_braceless_consecutive_if_structures(self):
        """Braceless structures one after another."""
        result = process_cpp("""
        x c() {
          if (a)
            if (b)
                foobar();
          if (c)
            if (d)
                baz();
        }
        """)
        self.assertEqual(2, result[0].max_nested_structures)

    def test_braceless_consecutive_for_if_structures(self):
        """Braceless structures one after another."""
        result = process_cpp("""
        x c() {
          for (;;)
            for (;;)
                foobar();
          if (c)
            if (d)
                baz();
        }
        """)
        self.assertEqual(2, result[0].max_nested_structures)

    def test_braceless_consecutive_if_structures_with_return(self):
        """Braceless structures one after another."""
        result = process_cpp("""
        x c() {
          if (a)
            if (b)
                return true;
          if (c)
            if (d)
                return false;
        }
        """)
        self.assertEqual(2, result[0].max_nested_structures)

    def test_braceless_nested_if_else_structures(self):
        result = process_cpp("""
        x c() {
          if (a)
            if (b) {
              return b;
            } else {
              if (b) return 42;
            }
        }
        """)
        self.assertEqual(3, result[0].max_nested_structures)

    def xtest_braceless_nested_if_else_if_structures(self):
        result = process_cpp("""
        x c() {
          if (a)
            if (b) {
              return b;
            } else if (c) {
              if (b) return 42;
            }
        }
        """)
        self.assertEqual(3, result[0].max_nested_structures)

    @unittest.skip("Unspecified. Not Implemented. Convoluted.")
    def test_struct_inside_declaration(self):
        """Extra complexity class/struct should be ignored."""
        result = process_cpp("""
        x c() {
          for (struct {int s; int foo() { while(c) return s; }} a{42};;) break;
        }
        """)
        self.assertEqual(1, result[0].max_nested_structures)

    @unittest.skip("Unspecified. Not Implemented. Convoluted.")
    def test_struct_inside_definition(self):
        """Extra complexity class/struct should be ignored."""
        result = process_cpp("""
        x c() {
          for (;;) {
            struct {int s; int foo() { while(c) return s; }} a{42};
          }
        }
        """)
        self.assertEqual(1, result[0].max_nested_structures)

    def test_raw_string_literal_with_braces(self):
        """Raw string literals containing braces should not cause IndexError."""
        result = process_cpp(r'''
        int main() {
            const char* json = R"({
  "name": "Ada Lovelace",
  "id": 101,
  "languages": ["C++", "Python", "Assembly"],
  "active": true,
  "profile": {
    "bio": "Mathematician & pioneer",
    "links": {
      "website": "https://example.com/ada",
      "github": "https://github.com/ada"
    }
  }
})";
            for (int i = 1; i <= 3; ++i) {
                for (int j = 1; j <= 3; ++j) {
                    return i + j;
                }
            }
            return 0;
        }
        ''')
        self.assertEqual(2, result[0].max_nested_structures)

    def test_raw_string_literal_with_delimiter(self):
        """Raw string literals with delimiters should be handled correctly."""
        result = process_cpp(r'''
        int fun() {
            const char* s = R"delim(some {content} with )delim";
            if (true) {
                return 1;
            }
            return 0;
        }
        ''')
        self.assertEqual(1, result[0].max_nested_structures)

    def test_raw_string_literal_simple(self):
        """Simple raw string literals should not interfere with complexity counting."""
        result = process_cpp(r'''
        int fun() {
            const char* s = R"(hello world)";
            if (a) {
                if (b) {
                    return c;
                }
            }
            return 0;
        }
        ''')
        self.assertEqual(2, result[0].max_nested_structures)


@pytest.mark.parametrize('suffix', ('kt', 'scala'))
@pytest.mark.parametrize('expression, depth', (
    ('if (rush) 10 else 0', 1),
    ('if (rush) 10 else if (pickup) 0 else (5 + (if (heavy) { if (insured) 4 else 3 } else 2))', 3),
    ('if (if (pickup) heavy else insured) 4 else 2', 2),
    ('if (rush) 10 else { 0 }', 1),
    ('if (rush) 10 else { if (heavy) { 4 } else { 2 } }', 2),
    ('if (rush) 10 else { if (heavy) 4 else { if (insured) 2 else { 0 } } }', 3),
    ('if (rush) { if (heavy) 14 else { 12 } } else { 0 }', 2),
    ('maxOf(if (rush) 10 else { 0 }, if (heavy) 4 else { 2 })', 1),
))
def test_conditional_expression_else(suffix, expression, depth):
    parameters = '(rush: Boolean, pickup: Boolean, heavy: Boolean, insured: Boolean)'
    if suffix == 'kt':
        source = f'fun shippingTier{parameters}: Int = {expression}'
    else:
        source = f'object Shipping {{ def shippingTier{parameters}: Int = {expression} }}'

    analyzer = FileAnalyzer(get_extensions(['ns']))
    functions = analyzer.analyze_source_code(f'shipping.{suffix}', source).function_list

    assert [(function.name, function.max_nested_structures) for function in functions] == [
        ('shippingTier', depth),
    ]


@pytest.mark.parametrize('suffix', ('kt', 'scala'))
def test_a_statement_after_a_braced_else_is_not_nested(suffix):
    body = """{
        if (rush) addFee(10) else { addFee(0) }
        if (heavy) addFee(4)
        else {
            addFee(2)
        }
        while (hasDiscount()) { applyDiscount() }
    }"""
    if suffix == 'kt':
        source = f'fun charge(rush: Boolean, heavy: Boolean) {body}'
    else:
        source = f'object Shipping {{ def charge(rush: Boolean, heavy: Boolean): Unit = {body} }}'
    analyzer = FileAnalyzer(get_extensions(['ns']))

    functions = analyzer.analyze_source_code(f'shipping.{suffix}', source).function_list

    assert [(f.name, f.max_nested_structures) for f in functions] == [('charge', 1)]


@pytest.mark.parametrize('suffix', ('kt', 'scala'))
def test_a_lambda_in_a_branch_before_a_braced_else(suffix):
    body = """{
        if (rush) parcels.map { if (it.heavy) { addFee(4) } } else { addFee(0) }
        if (insured) addFee(1) else { parcels.map { if (it.heavy) { addFee(2) } } }
    }"""
    if suffix == 'kt':
        source = f'fun charge(rush: Boolean, insured: Boolean) {body}'
    else:
        body = body.replace('{ if (it.heavy)', '{ parcel => if (parcel.heavy)')
        source = f'object Shipping {{ def charge(rush: Boolean, insured: Boolean): Unit = {body} }}'
    analyzer = FileAnalyzer(get_extensions(['ns']))

    functions = analyzer.analyze_source_code(f'shipping.{suffix}', source).function_list

    assert [(f.name, f.max_nested_structures) for f in functions] == [('charge', 2)]


def test_kotlin_if_after_an_empty_else_starts_a_new_statement():
    source = """
    fun charge(rush: Boolean, heavy: Boolean) {
        if (rush) addFee(10) else;
        if (heavy) addFee(4)
    }
    """
    analyzer = FileAnalyzer(get_extensions(['ns']))

    functions = analyzer.analyze_source_code('shipping.kt', source).function_list

    assert [(f.name, f.max_nested_structures) for f in functions] == [('charge', 1)]


def test_kotlin_if_after_a_lambda_call_starts_a_new_statement():
    source = """
    fun show(ready: Boolean, done: Boolean) {
        if (ready) print(listOf(1).map { it }.first())
        if (done) println("done")
    }
    """
    analyzer = FileAnalyzer(get_extensions(['ns']))

    functions = analyzer.analyze_source_code('show.kt', source).function_list

    assert [(f.name, f.max_nested_structures) for f in functions] == [('show', 1)]


def test_an_alias_keeps_the_readers_plain_else_semantics(monkeypatch):
    monkeypatch.setattr(KotlinReader, 'language_names', ['kotlin_alias', 'kotlin'])
    source = 'fun shippingTier(rush: Boolean): Int = if (rush) 10 else 0'
    analyzer = FileAnalyzer(get_extensions(['ns']))

    functions = analyzer.analyze_source_code('shipping.kt', source).function_list

    assert [(f.name, f.max_nested_structures) for f in functions] == [('shippingTier', 1)]


def test_kotlin_uses_the_supplied_structure_keywords():
    class LoopStructures(LizardExtension):
        structures = {'for', 'while', 'do'}

    analyzer = FileAnalyzer(get_extensions([LoopStructures()]))
    source = 'fun shippingTier(rush: Boolean): Int = if (rush) 10 else 0'

    functions = analyzer.analyze_source_code('shipping.kt', source).function_list

    assert [(function.name, function.max_nested_structures) for function in functions] == [
        ('shippingTier', 0),
    ]

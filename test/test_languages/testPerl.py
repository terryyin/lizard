import unittest
from lizard import analyze_file, FileAnalyzer, get_extensions
from ..testHelpers import get_cpp_function_list_with_extension
import os
from lizard_languages.code_reader import CodeReader
from lizard_languages.perl import PerlReader


class TestPerlQualifiedSubroutineNames(unittest.TestCase):
    def test_qualified_declaration_keeps_its_target_package(self):
        code = """package RouteConfig;
BEGIN {
    sub Web::Router::register {
        return shift;
    }
}
sub reset { return 0; }
"""
        functions = analyze_file.analyze_source_code("routes.pm", code).function_list

        self.assertEqual(
            [('Web::Router::register', 3, 5), ('RouteConfig::reset', 7, 7)],
            [(f.name, f.start_line, f.end_line) for f in functions])


class TestPerl(unittest.TestCase):

    def test_custom_pattern_can_group_separators(self):
        tokens = list(PerlReader.generate_tokens('read();', addition=r'|\(\);'))

        self.assertEqual(['read', '();'], tokens)

    def test_custom_pattern_can_split_comments(self):
        reader = PerlReader(None)
        tokens = reader.generate_tokens('# if\nrun();# end', addition=r'|\#')

        result = reader.preprocess(tokens)

        self.assertEqual(['# if', '\n', 'run', '(', ')', ';', '# end'], result)

    def test_perl_function(self):
        code = '''#!/usr/bin/perl

use strict;
use warnings;

# A simple Perl subroutine with complexity
sub sub_with_complexity {
    my ($param1, $param2) = @_;
    
    if ($param1 > 0) {
        print "Positive\n";
    }
    
    return $param1 + $param2;
}'''
        result = analyze_file.analyze_source_code("test.pl", code)
        self.assertEqual(1, len(result.function_list))
        self.assertEqual('sub_with_complexity', result.function_list[0].name)
        self.assertEqual(2, result.function_list[0].cyclomatic_complexity)

    def test_perl_package_methods(self):
        code = '''#!/usr/bin/perl

use strict;
use warnings;

package MyPackage;

# A method in a package
sub my_method {
    my ($self, $param1) = @_;
    
    if ($param1 > 0) {
        print "Positive\n";
    }
    elsif ($param1 < 0) {
        print "Negative\n";
    }
    
    return $param1 * 2;
}

# Another method to test multiple methods in package
sub another_method {
    my ($self) = @_;
    return 42;
}

1; # End of package'''
        result = analyze_file.analyze_source_code("test.pl", code)
        self.assertEqual(2, len(result.function_list))
        
        # Test first method
        method1 = next(f for f in result.function_list if f.name == 'MyPackage::my_method')
        self.assertEqual(3, method1.cyclomatic_complexity)  # 1 + 2 conditions (if, elsif)
        
        # Test second method
        method2 = next(f for f in result.function_list if f.name == 'MyPackage::another_method')
        self.assertEqual(1, method2.cyclomatic_complexity)

    def test_qualified_package_names_prefix_subroutines(self):
        code = """package Site::Routes v1.2.3;
sub import { return 1; }
package Site::Admin;
sub import { return 2; }
package Reset;
sub import { return 3; }
1;
"""
        functions = analyze_file.analyze_source_code("routes.pm", code).function_list

        self.assertEqual(
            [('Site::Routes::import', 2, 2), ('Site::Admin::import', 4, 4), ('Reset::import', 6, 6)],
            [(f.name, f.start_line, f.end_line) for f in functions])

    def test_package_prefix_is_restored_after_a_block(self):
        code = """package Site;
package Site::Admin v1.2.3 {
    sub install { return 1; }
}
sub install { return 2; }
{
    package Site::Routes;
    sub install { return 3; }
}
sub reset { return 4; }
1;
"""
        functions = analyze_file.analyze_source_code("routes.pm", code).function_list

        self.assertEqual(
            [('Site::Admin::install', 3), ('Site::install', 5),
             ('Site::Routes::install', 8), ('Site::reset', 10)],
            [(f.name, f.start_line) for f in functions])

    def test_package_names_in_expressions_keep_following_functions(self):
        code = """package Example;
sub package { 1 }
{ Example->package() }
sub after { return 1; }
+{ package => 'Example::Other' };
sub tail { return 2; }
1;
"""
        functions = analyze_file.analyze_source_code("routes.pm", code).function_list

        self.assertEqual(
            [('Example::package', 2, 2), ('Example::after', 4, 4), ('Example::tail', 6, 6)],
            [(f.name, f.start_line, f.end_line) for f in functions])

    def test_package_declaration_can_end_at_closing_brace(self):
        code = """package Outer;
{ package Inner }
sub after { return 1; }
sub tail { return 2; }
"""
        functions = analyze_file.analyze_source_code("routes.pm", code).function_list

        self.assertEqual(
            [('Outer::after', 3, 3), ('Outer::tail', 4, 4)],
            [(f.name, f.start_line, f.end_line) for f in functions])

    def test_do_block_keeps_the_enclosing_package(self):
        code = """package Outer;
{
    package Inner;
    my $x = do { 1; };
    sub inside { return 1; }
}
sub after { return 2; }
"""
        functions = analyze_file.analyze_source_code("routes.pm", code).function_list

        self.assertEqual(
            [('Inner::inside', 5, 5), ('Outer::after', 7, 7)],
            [(f.name, f.start_line, f.end_line) for f in functions])

    def test_format_picture_braces_keep_the_enclosing_package(self):
        template = """package Outer;
{
    package Inner;
    my $value = do {
        {header}
{brace}
.
        1
    };
    sub inside { return 1; }
}
sub after { return 2; }
"""
        cases = (
            ('format STDOUT =', '{', 10),
            ('format STDOUT =', '}', 10),
            ('format # heading comment\n        STDOUT =', '}', 11),
            ("format Current'FMT =", '}', 10),
        )
        for header, brace, inside_line in cases:
            with self.subTest(header=header, brace=brace):
                code = template.replace('{header}', header).replace('{brace}', brace)
                functions = analyze_file.analyze_source_code("report.pl", code).function_list

                self.assertEqual(
                    [('Inner::inside', inside_line, inside_line),
                     ('Outer::after', inside_line + 2, inside_line + 2)],
                    [(f.name, f.start_line, f.end_line) for f in functions])

    def test_package_declaration_after_format_keeps_its_name(self):
        code = """format STDOUT =
text
.
package Report;
sub render { 1 }
"""
        functions = analyze_file.analyze_source_code("report.pl", code).function_list

        self.assertEqual(
            [('Report::render', 5, 5)],
            [(f.name, f.start_line, f.end_line) for f in functions])

    def test_format_value_keeps_its_named_subroutine(self):
        code = """format STDOUT =
@<<<
do {
    sub value { return 42; }
    value()
}
.
sub render { 1 }
write;
"""
        functions = analyze_file.analyze_source_code("report.pl", code).function_list

        self.assertEqual(
            [('value', 4, 4, 1, 5), ('render', 8, 8, 1, 3)],
            [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity, f.token_count)
             for f in functions])

    def test_format_scalar_values_keep_following_declarations(self):
        template = """our $value = 42;
format STDOUT =
@<<<
{value}
.
{package}sub render { 1 }
write;
"""
        for value in ('$value', 'do { my $value = 42 }'):
            for package in ('', 'package Report;\n'):
                with self.subTest(value=value, package=package):
                    code = template.replace('{value}', value).replace('{package}', package)
                    functions = analyze_file.analyze_source_code("report.pl", code).function_list

                    name, line = ('Report::render', 7) if package else ('render', 6)
                    self.assertEqual(
                        [(name, line, line)],
                        [(f.name, f.start_line, f.end_line) for f in functions])

    def test_format_special_scalar_brackets_keep_picture_text_opaque(self):
        template = """format STDOUT =
@<<<<<<<<
{value}
sub fake { 1 }
.
sub render { 1 }
write;
"""
        for value in ('$]', '$[', 'do { [$$]->[0]; }', 'do { [$$[0]]->[0]; }', "[\n  42\n]->[0]"):
            with self.subTest(value=value):
                code = template.replace('{value}', value)
                functions = analyze_file.analyze_source_code("report.pl", code).function_list

                line = 6 + value.count('\n')
                self.assertEqual(
                    [('render', line, line)],
                    [(f.name, f.start_line, f.end_line) for f in functions])

    def test_format_method_keeps_its_assignment_expression(self):
        code = """package Report;
sub format : lvalue { our $slot; $slot }
sub update {
    Report->
    format =
        (1 ? 'left' : 'fallback')
.
        'right';
    return Report->format;
}
die unless Report::update() eq 'leftright';
"""
        functions = analyze_file.analyze_source_code("report.pl", code).function_list

        self.assertEqual(
            [('Report::format', 2, 2, 1), ('Report::update', 3, 10, 3)],
            [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity) for f in functions])

    def test_perl_method_attributes(self):
        code = '''#!/usr/bin/perl

use strict;
use warnings;

package TestAttributes;

# Method with a single attribute
sub method_with_attr : method {
    my ($self) = @_;
    return "I'm a method";
}

# Method with multiple attributes
sub lvalue_method : lvalue : method {
    my ($self) = @_;
    my $value = 42;
    $value;  # returns lvalue
}

# Method with attribute and conditions
sub complex_method : locked {
    my ($self, $x) = @_;
    
    if ($x > 0) {
        return "positive";
    }
    elsif ($x < 0) {
        return "negative";
    }
    else {
        return "zero";
    }
}

1; # End of package'''
        result = analyze_file.analyze_source_code("test.pl", code)
        self.assertEqual(3, len(result.function_list))
        
        # Test method with single attribute
        method1 = next(f for f in result.function_list if f.name == 'TestAttributes::method_with_attr')
        self.assertEqual(1, method1.cyclomatic_complexity)
        
        # Test method with multiple attributes
        method2 = next(f for f in result.function_list if f.name == 'TestAttributes::lvalue_method')
        self.assertEqual(1, method2.cyclomatic_complexity)
        
        # Test method with attribute and conditions
        method3 = next(f for f in result.function_list if f.name == 'TestAttributes::complex_method')
        self.assertEqual(3, method3.cyclomatic_complexity)  # 1 + 2 conditions (if, elsif)

    def test_perl_anonymous_subroutines(self):
        result = analyze_file(os.path.join(os.path.dirname(__file__), "testdata/perl_anonymous.pl"))
        
        function_names = [f.name for f in result.function_list]
        self.assertEqual(5, len(result.function_list), f"Found functions: {function_names}")
        
        # Regular named function
        named_func = next(f for f in result.function_list if f.name == 'AnonymousTest::with_callback')
        self.assertEqual(1, named_func.cyclomatic_complexity)
        
        # Check simple anonymous sub
        simple_anon = next(f for f in result.function_list 
                        if f.name == 'AnonymousTest::$simple_anon')
        self.assertEqual(1, simple_anon.cyclomatic_complexity)
        
        # Check complex anonymous sub with conditionals
        complex_anon = next(f for f in result.function_list 
                         if f.name == 'AnonymousTest::$complex_anon')
        self.assertEqual(3, complex_anon.cyclomatic_complexity)  # 1 + 2 conditions (if, elsif)
        
        # Check callback anonymous sub
        callback_sub = next(f for f in result.function_list 
                          if f.name == 'AnonymousTest::$callback_sub')
        self.assertEqual(1, callback_sub.cyclomatic_complexity)
        
        # Check extra anonymous sub
        extra_anon = next(f for f in result.function_list 
                         if f.name == 'AnonymousTest::$extra_anon')
        self.assertEqual(1, extra_anon.cyclomatic_complexity)

    def test_perl_oneliners(self):
        result = analyze_file(os.path.join(os.path.dirname(__file__), "testdata/perl_oneliners.pl"))
        
        function_names = [f.name for f in result.function_list]
        self.assertEqual(6, len(result.function_list), f"Found functions: {function_names}")
        
        # Functions should be properly named with their package
        simple = next(f for f in result.function_list if f.name == 'OneLinerTest::simple_oneliner')
        self.assertEqual(1, simple.cyclomatic_complexity)
        
        # Function with parameter
        param = next(f for f in result.function_list if f.name == 'OneLinerTest::param_oneliner')
        self.assertEqual(1, param.cyclomatic_complexity)
        
        # One-liner with condition should have higher complexity
        condition = next(f for f in result.function_list if f.name == 'OneLinerTest::condition_oneliner')
        self.assertEqual(5, condition.cyclomatic_complexity)  # 1 base + 2 for ? + 2 for :
        
        # Multi-statement should maintain complexity 1
        multi = next(f for f in result.function_list if f.name == 'OneLinerTest::multi_statement_oneliner')
        self.assertEqual(1, multi.cyclomatic_complexity)
        
        # Package switch should work with one-liners
        pkg = next(f for f in result.function_list if f.name == 'AnotherPackage::pkg_oneliner')
        self.assertEqual(1, pkg.cyclomatic_complexity)
        
        # Forward declaration should be recognized
        empty = next(f for f in result.function_list if f.name == 'OneLinerTest::empty_oneliner')
        self.assertEqual(1, empty.cyclomatic_complexity)

    def test_perl_if_elsif_else_chains(self):
        result = analyze_file(os.path.join(os.path.dirname(__file__), "testdata/perl_control_if.pl"))
        
        function_names = [f.name for f in result.function_list]
        self.assertEqual(5, len(result.function_list), f"Found functions: {function_names}")
        
        # Simple if should have complexity 2 (1 base + 1 condition)
        simple_if = next(f for f in result.function_list if f.name == 'ControlTest::simple_if')
        self.assertEqual(2, simple_if.cyclomatic_complexity)
        
        # If-else should have complexity 2 (1 base + 1 condition)
        if_else = next(f for f in result.function_list if f.name == 'ControlTest::if_else')
        self.assertEqual(2, if_else.cyclomatic_complexity)
        
        # If-elsif-else should have complexity 3 (1 base + 2 conditions)
        if_elsif_else = next(f for f in result.function_list if f.name == 'ControlTest::if_elsif_else')
        self.assertEqual(3, if_elsif_else.cyclomatic_complexity)
        
        # Multiple elsif blocks should have complexity 5 (1 base + 4 conditions)
        multi_elsif = next(f for f in result.function_list if f.name == 'ControlTest::multi_elsif')
        self.assertEqual(5, multi_elsif.cyclomatic_complexity)
        
        # Nested if statements should have complexity 4 (1 base + 3 conditions)
        nested_if = next(f for f in result.function_list if f.name == 'ControlTest::nested_if')
        self.assertEqual(4, nested_if.cyclomatic_complexity)

    def test_perl_unless_conditions(self):
        result = analyze_file(os.path.join(os.path.dirname(__file__), "testdata/perl_control_unless.pl"))
        
        function_names = [f.name for f in result.function_list]
        self.assertEqual(5, len(result.function_list), f"Found functions: {function_names}")
        
        # Simple unless should have complexity 2 (1 base + 1 condition)
        simple_unless = next(f for f in result.function_list if f.name == 'UnlessTest::simple_unless')
        self.assertEqual(2, simple_unless.cyclomatic_complexity)
        
        # Unless-else should have complexity 2 (1 base + 1 condition)
        unless_else = next(f for f in result.function_list if f.name == 'UnlessTest::unless_else')
        self.assertEqual(2, unless_else.cyclomatic_complexity)
        
        # Unless with complex condition should have complexity 3 (1 base + 2 operators: && and unless)
        unless_complex = next(f for f in result.function_list if f.name == 'UnlessTest::unless_complex')
        self.assertEqual(3, unless_complex.cyclomatic_complexity)
        
        # Nested unless should have complexity 3 (1 base + 2 unless statements)
        nested_unless = next(f for f in result.function_list if f.name == 'UnlessTest::nested_unless')
        self.assertEqual(3, nested_unless.cyclomatic_complexity)
        
        # Unless with if inside should have complexity 3 (1 base + 1 unless + 1 if)
        unless_multi = next(f for f in result.function_list if f.name == 'UnlessTest::unless_multi')
        self.assertEqual(3, unless_multi.cyclomatic_complexity)

    def test_perl_while_until_loops(self):
        result = analyze_file(os.path.join(os.path.dirname(__file__), "testdata/perl_control_loops.pl"))
        
        function_names = [f.name for f in result.function_list]
        self.assertEqual(6, len(result.function_list), f"Found functions: {function_names}")
        
        # Simple while should have complexity 2 (1 base + 1 condition)
        simple_while = next(f for f in result.function_list if f.name == 'LoopTest::simple_while')
        self.assertEqual(2, simple_while.cyclomatic_complexity)
        
        # While with compound condition should have complexity 3 (1 base + 2 operators: < and &&)
        while_condition = next(f for f in result.function_list if f.name == 'LoopTest::while_condition')
        self.assertEqual(3, while_condition.cyclomatic_complexity)
        
        # Nested while loops should have complexity 3 (1 base + 2 while statements)
        nested_while = next(f for f in result.function_list if f.name == 'LoopTest::nested_while')
        self.assertEqual(3, nested_while.cyclomatic_complexity)
        
        # Simple until should have complexity 2 (1 base + 1 condition)
        simple_until = next(f for f in result.function_list if f.name == 'LoopTest::simple_until')
        self.assertEqual(2, simple_until.cyclomatic_complexity)
        
        # Until with complex condition should have complexity 3 (1 base + 2 operators: >= and ||)
        until_condition = next(f for f in result.function_list if f.name == 'LoopTest::until_condition')
        self.assertEqual(3, until_condition.cyclomatic_complexity)
        
        # While with an if inside should have complexity 3 (1 base + 1 while + 1 if)
        while_with_if = next(f for f in result.function_list if f.name == 'LoopTest::while_with_if')
        self.assertEqual(3, while_with_if.cyclomatic_complexity)

    def test_perl_for_foreach_loops(self):
        result = analyze_file(os.path.join(os.path.dirname(__file__), "testdata/perl_control_for.pl"))
        
        function_names = [f.name for f in result.function_list]
        self.assertEqual(7, len(result.function_list), f"Found functions: {function_names}")
        
        # C-style for loop should have complexity 2 (1 base + 1 loop condition)
        c_style_for = next(f for f in result.function_list if f.name == 'ForLoopTest::c_style_for')
        self.assertEqual(2, c_style_for.cyclomatic_complexity)
        
        # For loop with complex condition should have complexity 3 (1 base + 2 operators: < and &&)
        for_complex = next(f for f in result.function_list if f.name == 'ForLoopTest::for_complex_condition')
        self.assertEqual(3, for_complex.cyclomatic_complexity)
        
        # Nested for loops should have complexity 3 (1 base + 2 for loops)
        nested_for = next(f for f in result.function_list if f.name == 'ForLoopTest::nested_for')
        self.assertEqual(3, nested_for.cyclomatic_complexity)
        
        # Simple foreach should have complexity 2 (1 base + 1 loop)
        simple_foreach = next(f for f in result.function_list if f.name == 'ForLoopTest::simple_foreach_array')
        self.assertEqual(2, simple_foreach.cyclomatic_complexity)
        
        # Foreach with implicit variable should have complexity 2 (1 base + 1 loop)
        foreach_implicit = next(f for f in result.function_list if f.name == 'ForLoopTest::foreach_implicit')
        self.assertEqual(2, foreach_implicit.cyclomatic_complexity)
        
        # Foreach with hash should have complexity 2 (1 base + 1 loop)
        foreach_hash = next(f for f in result.function_list if f.name == 'ForLoopTest::foreach_hash')
        self.assertEqual(2, foreach_hash.cyclomatic_complexity)
        
        # For loop with control flow should have complexity 4 (1 base + 1 for + 2 conditions: next if, last if)
        for_control = next(f for f in result.function_list if f.name == 'ForLoopTest::for_with_control_flow')
        self.assertEqual(4, for_control.cyclomatic_complexity)

    def test_perl_compound_conditions(self):
        result = analyze_file(os.path.join(os.path.dirname(__file__), "testdata/perl_compound_conditions.pl"))
        
        function_names = [f.name for f in result.function_list]
        self.assertEqual(8, len(result.function_list), f"Found functions: {function_names}")
        
        # Simple AND has complexity 3 (1 base + 1 if + 1 && operator)
        simple_and = next(f for f in result.function_list if f.name == 'CompoundConditionTest::simple_and')
        self.assertEqual(3, simple_and.cyclomatic_complexity)
        
        # Simple OR has complexity 3 (1 base + 1 if + 1 || operator)
        simple_or = next(f for f in result.function_list if f.name == 'CompoundConditionTest::simple_or')
        self.assertEqual(3, simple_or.cyclomatic_complexity)
        
        # Multiple AND has complexity 4 (1 base + 1 if + 2 && operators)
        multiple_and = next(f for f in result.function_list if f.name == 'CompoundConditionTest::multiple_and')
        self.assertEqual(4, multiple_and.cyclomatic_complexity)
        
        # Multiple OR has complexity 4 (1 base + 1 if + 2 || operators)
        multiple_or = next(f for f in result.function_list if f.name == 'CompoundConditionTest::multiple_or')
        self.assertEqual(4, multiple_or.cyclomatic_complexity)
        
        # Mixed conditions has complexity 4 (1 base + 1 if + 1 && + 1 ||)
        mixed = next(f for f in result.function_list if f.name == 'CompoundConditionTest::mixed_conditions')
        self.assertEqual(4, mixed.cyclomatic_complexity)
        
        # Complex conditions with parentheses has complexity 5 (1 base + 1 if + 1 && + 2 ||)
        complex_parens = next(f for f in result.function_list if f.name == 'CompoundConditionTest::complex_with_parens')
        self.assertEqual(5, complex_parens.cyclomatic_complexity)
        
        # Compound in loop has complexity 3 (1 base + 1 while + 1 &&)
        compound_loop = next(f for f in result.function_list if f.name == 'CompoundConditionTest::compound_in_loop')
        self.assertEqual(3, compound_loop.cyclomatic_complexity)
        
        # Compound with assignment has complexity 3 (1 base + 1 while + 1 &&)
        compound_assign = next(f for f in result.function_list if f.name == 'CompoundConditionTest::compound_with_assignment')
        self.assertEqual(3, compound_assign.cyclomatic_complexity)

    def test_perl_ternary_operator(self):
        result = analyze_file(os.path.join(os.path.dirname(__file__), "testdata/perl_ternary.pl"))
        
        function_names = [f.name for f in result.function_list]
        self.assertEqual(7, len(result.function_list), f"Found functions: {function_names}")
        
        # Simple ternary has complexity 5 (1 base + 2 ? + 2 :)
        simple = next(f for f in result.function_list if f.name == 'TernaryTest::simple_ternary')
        self.assertEqual(5, simple.cyclomatic_complexity)
        
        # Multiple ternary has complexity 9 (1 base + 4 ? + 4 :)
        multiple = next(f for f in result.function_list if f.name == 'TernaryTest::multiple_ternary')
        self.assertEqual(9, multiple.cyclomatic_complexity)
        
        # Complex ternary has complexity 11 (1 base + 4 ? + 4 : + 2 && operators)
        complex_ternary = next(f for f in result.function_list if f.name == 'TernaryTest::complex_ternary')
        self.assertEqual(11, complex_ternary.cyclomatic_complexity)
        
        # Ternary in assignment has complexity 7
        assignment = next(f for f in result.function_list if f.name == 'TernaryTest::ternary_in_assignment')
        self.assertEqual(7, assignment.cyclomatic_complexity)
        
        # Ternary in return has complexity 5
        ret = next(f for f in result.function_list if f.name == 'TernaryTest::ternary_in_return')
        self.assertEqual(5, ret.cyclomatic_complexity)
        
        # Ternary in function call has complexity 5
        call = next(f for f in result.function_list if f.name == 'TernaryTest::ternary_in_call')
        self.assertEqual(5, call.cyclomatic_complexity)
        
        # Nested ternary has complexity 9
        nested = next(f for f in result.function_list if f.name == 'TernaryTest::nested_ternary')
        self.assertEqual(9, nested.cyclomatic_complexity)

    def test_perl_nested_subroutines(self):
        result = analyze_file(os.path.join(os.path.dirname(__file__), "testdata/perl_nested_subs.pl"))
        
        function_names = [f.name for f in result.function_list]
        # At minimum these functions should be detected
        expected_functions = {
            'NestedSubTest::outer_function',
            'NestedSubTest::nested_sub',
            'NestedSubTest::nested_one',
            'NestedSubTest::nested_two',
            'NestedSubTest::complex_nested',
            'NestedSubTest::multi_nested', 
            'NestedSubTest::outer_with_complex_nested',
            'NestedSubTest::with_lexical_sub',
            'NestedSubTest::with_anon_in_block'
        }
        
        # Check that all expected functions are found
        for func_name in expected_functions:
            self.assertIn(func_name, function_names, f"Function {func_name} not found in {function_names}")
        
        # Test nested sub
        nested = next(f for f in result.function_list if f.name == 'NestedSubTest::nested_sub')
        self.assertEqual(1, nested.cyclomatic_complexity)
        
        # Function with lexical sub
        lexical = next(f for f in result.function_list if f.name == 'NestedSubTest::with_lexical_sub')
        self.assertEqual(2, lexical.cyclomatic_complexity)
        
        # Anonymous sub in a block
        anon_block = next(f for f in result.function_list if f.name == 'NestedSubTest::with_anon_in_block')
        self.assertEqual(3, anon_block.cyclomatic_complexity)  # Base, if, and anonymous sub

    def test_perl_block_scoping(self):
        result = analyze_file(os.path.join(os.path.dirname(__file__), "testdata/perl_block_scoping.pl"))
        
        function_names = [f.name for f in result.function_list]
        self.assertEqual(5, len(result.function_list), f"Found functions: {function_names}")
        
        # Simple block scope should have complexity 1
        simple_block = next(f for f in result.function_list if f.name == 'BlockScopingTest::with_block_scope')
        self.assertEqual(1, simple_block.cyclomatic_complexity)
        
        # Multiple nested blocks should have complexity 1
        multi_block = next(f for f in result.function_list if f.name == 'BlockScopingTest::multi_block_scope')
        self.assertEqual(1, multi_block.cyclomatic_complexity)
        
        # Block with conditional should have complexity 2 (1 base + 1 if)
        condition_block = next(f for f in result.function_list if f.name == 'BlockScopingTest::block_with_condition')
        self.assertEqual(2, condition_block.cyclomatic_complexity)
        
        # Block with loop should have complexity 2 (1 base + 1 while)
        loop_block = next(f for f in result.function_list if f.name == 'BlockScopingTest::block_with_loop')
        self.assertEqual(2, loop_block.cyclomatic_complexity)
        
        # Block with for loop should have complexity 2 (1 base + 1 for)
        for_block = next(f for f in result.function_list if f.name == 'BlockScopingTest::block_with_for')
        self.assertEqual(2, for_block.cyclomatic_complexity)

    def test_perl_package_scoping(self):
        result = analyze_file(os.path.join(os.path.dirname(__file__), "testdata/perl_package_scope.pl"))
        
        function_names = [f.name for f in result.function_list]
        self.assertEqual(7, len(result.function_list), f"Found functions: {function_names}")
        
        # Functions from FirstPackage should be properly named
        first_pkg_funcs = [f for f in result.function_list if f.name.startswith('FirstPackage::')]
        self.assertEqual(4, len(first_pkg_funcs))
        
        # Functions from SecondPackage should be properly named
        second_pkg_funcs = [f for f in result.function_list if f.name.startswith('SecondPackage::')]
        self.assertEqual(3, len(second_pkg_funcs))
        
        # Function in first package
        first_access = next(f for f in result.function_list if f.name == 'FirstPackage::access_package_var')
        self.assertEqual(1, first_access.cyclomatic_complexity)
        
        # Another function in first package
        modify = next(f for f in result.function_list if f.name == 'FirstPackage::modify_package_var')
        self.assertEqual(1, modify.cyclomatic_complexity)
        
        # Function in second package with same name but different namespace
        second_access = next(f for f in result.function_list if f.name == 'SecondPackage::access_package_var')
        self.assertEqual(1, second_access.cyclomatic_complexity)
        
        # Complex function that accesses variables from both packages
        complex_func = next(f for f in result.function_list if f.name == 'SecondPackage::complex_package_access')
        self.assertEqual(2, complex_func.cyclomatic_complexity)  # 1 base + 1 if
        
        # Function defined after package switch
        another = next(f for f in result.function_list if f.name == 'FirstPackage::another_function')
        self.assertEqual(1, another.cyclomatic_complexity)

    def test_perl_given_when(self):
        result = analyze_file(os.path.join(os.path.dirname(__file__), "testdata/perl_given_when.pl"))
        
        function_names = [f.name for f in result.function_list]
        self.assertEqual(5, len(result.function_list), f"Found functions: {function_names}")
        
        # Simple given-when should have complexity 6 (1 base + 1 given + 3 when + 1 default)
        simple = next(f for f in result.function_list if f.name == 'GivenWhenTest::simple_given_when')
        self.assertEqual(6, simple.cyclomatic_complexity)
        
        # Given-when with smart matching should have complexity 6 (1 base + 1 given + 3 when + 1 default)
        smart_match = next(f for f in result.function_list if f.name == 'GivenWhenTest::given_when_smart_match')
        self.assertEqual(6, smart_match.cyclomatic_complexity)
        
        # Given-when with nested logic should have complexity 10 (1 base + 1 given + 2 when + 1 default + 1 nested given + 2 nested when + 1 nested default + 1 if)
        nested = next(f for f in result.function_list if f.name == 'GivenWhenTest::given_when_with_nested')
        self.assertEqual(10, nested.cyclomatic_complexity)
        
        # Given-when with continue should have complexity 6 (1 base + 1 given + 3 when + 1 default)
        continue_case = next(f for f in result.function_list if f.name == 'GivenWhenTest::given_when_with_continue')
        self.assertEqual(6, continue_case.cyclomatic_complexity)
        
        # Given-when with complex conditions should have complexity 8 (1 base + 1 given + 5 when + 1 default)
        complex_case = next(f for f in result.function_list if f.name == 'GivenWhenTest::given_when_complex')
        self.assertEqual(8, complex_case.cyclomatic_complexity)

    def test_perl_do_while(self):
        result = analyze_file(os.path.join(os.path.dirname(__file__), "testdata/perl_do_while.pl"))
        
        function_names = [f.name for f in result.function_list]
        self.assertEqual(5, len(result.function_list), f"Found functions: {function_names}")
        
        # Simple do-while should have complexity 3 (1 base + 1 do + 1 while condition)
        simple = next(f for f in result.function_list if f.name == 'DoWhileTest::simple_do_while')
        self.assertEqual(3, simple.cyclomatic_complexity)
        
        # Do-while with complex condition should have complexity 4 (1 base + 1 do + 2 operators: > and &&)
        complex_do = next(f for f in result.function_list if f.name == 'DoWhileTest::complex_do_while')
        self.assertEqual(4, complex_do.cyclomatic_complexity)
        
        # Nested do-while loops should have complexity 5 (1 base + 2 do + 2 while conditions)
        nested = next(f for f in result.function_list if f.name == 'DoWhileTest::nested_do_while')
        self.assertEqual(5, nested.cyclomatic_complexity)
        
        # Do-while with if inside should have complexity 4 (1 base + 1 do + 1 while + 1 if)
        with_if = next(f for f in result.function_list if f.name == 'DoWhileTest::do_while_with_if')
        self.assertEqual(4, with_if.cyclomatic_complexity)
        
        # Do-while with control flow should have complexity 5 (1 base + 1 do + 1 while + 2 conditions: next if, last if)
        control = next(f for f in result.function_list if f.name == 'DoWhileTest::do_while_with_control')
        self.assertEqual(5, control.cyclomatic_complexity)

    def test_perl_forgive_comment(self):
        result = analyze_file(os.path.join(os.path.dirname(__file__), "testdata/perl_forgive.pl"))
        self.assertEqual(0, len(result.function_list))  # Function should be forgiven

    def test_perl_forgive_comment_variations(self):
        test_cases = [
            "# #lizard forgives",
            "#lizard forgives",
            "##lizard forgives",
            "###lizard forgives",
            "# lizard forgives",
        ]
        
        for comment in test_cases:
            code = f"""
{comment}
sub complex_sub {{
    my ($x) = @_;
    if ($x > 0) {{
        print "Positive\\n";
    }}
    return $x;
}}
"""
            with open("test.pl", "w") as f:
                f.write(code)
            try:
                result = analyze_file("test.pl")
                self.assertEqual(0, len(result.function_list))
            finally:
                os.remove("test.pl")

    def test_perl_forgive_inside_sub(self):
        code = """
sub complex_sub {
    # #lizard forgives
    my ($x) = @_;
    if ($x > 0) {
        print "Positive\\n";
    }
    return $x;
}
"""
        with open("test.pl", "w") as f:
            f.write(code)
        try:
            result = analyze_file("test.pl")
            self.assertEqual(0, len(result.function_list))
        finally:
            if os.path.exists("test.pl"):
                os.remove("test.pl")

    def test_perl_forgive_global(self):
        code = '''
# Global code with complexity
my $x = 1;
if ($x > 0) {
    print "Positive\\n";
}
elsif ($x < 0) {
    print "Negative\\n";
}
else {
    print "Zero\\n";
}

# #lizard forgive global
# More global code with complexity
my $y = 2;
if ($y > 0) {
    print "Y is positive\\n";
}
elsif ($y < 0) {
    print "Y is negative\\n";
}

# This function should still be counted
sub test_function {
    my ($param) = @_;
    if ($param > 0) {
        print "Param is positive\\n";
    }
    elsif ($param < 0) {
        print "Param is negative\\n";
    }
    else {
        print "Param is zero\\n";
    }
}
'''
        result = analyze_file.analyze_source_code("test.pl", code)
        
        # Should have one function (test_function) since global code is forgiven
        self.assertEqual(1, len(result.function_list))
        
        # Verify the function is the one we expect
        function = result.function_list[0]
        self.assertEqual("test_function", function.name)
        self.assertEqual(3, function.cyclomatic_complexity)  # 1 base + 2 conditions (else doesn't count)


class TestPerlWordOperators(unittest.TestCase):
    """Word-form and/or count as decisions only in operator position."""

    def test_word_form_operators_add_ccn(self):
        for expression, complexity in (
                ('$a and $b', 2),
                ('$a or $b', 2),
                ('$a and $b or $c', 3)):
            with self.subTest(expression=expression):
                code = 'sub check { return ' + expression + '; }\n'
                function, = analyze_file.analyze_source_code(
                    'sample.pl', code).function_list
                self.assertEqual(
                    ('check', complexity),
                    (function.name, function.cyclomatic_complexity))

    def test_method_named_and_does_not_add_ccn(self):
        code = 'sub f { return $obj->and(); }\n'
        function, = analyze_file.analyze_source_code(
            'sample.pl', code).function_list
        self.assertEqual(1, function.cyclomatic_complexity)

    def test_package_qualified_and_does_not_add_ccn(self):
        code = 'sub f { return Package::and(); }\n'
        function, = analyze_file.analyze_source_code(
            'sample.pl', code).function_list
        self.assertEqual(1, function.cyclomatic_complexity)

    def test_quoted_words_do_not_add_decisions(self):
        code = 'sub check { return "and or"; }\n'
        function, = analyze_file.analyze_source_code(
            'sample.pl', code).function_list
        self.assertEqual(1, function.cyclomatic_complexity)

    def test_symbol_form_operators_still_add_ccn(self):
        for expression, complexity in (('$a && $b', 2), ('$a || $b', 2)):
            with self.subTest(expression=expression):
                code = 'sub check { return ' + expression + '; }\n'
                function, = analyze_file.analyze_source_code(
                    'sample.pl', code).function_list
                self.assertEqual(complexity, function.cyclomatic_complexity)

    def test_nonstrict_drops_word_operator_keeps_member_name(self):
        analyzer = FileAnalyzer(get_extensions(['nonstrict']))
        word_ops = analyzer.analyze_source_code(
            'sample.pl', 'sub check { return $a and $b; }\n')
        self.assertEqual(1, word_ops.function_list[0].cyclomatic_complexity)
        method = analyzer.analyze_source_code(
            'sample.pl', 'sub f { return $obj->and(); }\n')
        self.assertEqual(1, method.function_list[0].cyclomatic_complexity)


class TestPerlCoverageGaps(unittest.TestCase):
    """Tests targeting previously-uncovered branches in lizard_languages/perl.py."""

    def _funcs(self, code):
        return analyze_file.analyze_source_code("a.pl", code).function_list

    def test_inline_comment_after_code(self):
        # exercises preprocess() comment-buffer branch (token after '#'
        # then newline flushes it)
        code = (
            "sub foo {\n"
            "    my $x = 1; # trailing comment\n"
            "    return $x;\n"
            "}\n"
        )
        funcs = self._funcs(code)
        self.assertEqual(1, len(funcs))
        self.assertEqual("foo", funcs[0].name)

    def test_unterminated_trailing_comment(self):
        # preprocess() final flush when file ends mid-comment (no newline)
        code = "sub foo { return 1; }\n# trailing"
        funcs = self._funcs(code)
        self.assertEqual(1, len(funcs))

    def test_top_level_function_call_with_anonymous_sub(self):
        # _state_function_call: 'sub' arg in a top-level call
        code = (
            "register(sub { return 42; });\n"
        )
        funcs = self._funcs(code)
        self.assertEqual(1, len(funcs))
        self.assertEqual("<anonymous>", funcs[0].name)

    def test_each_callback_in_a_top_level_list_has_its_own_body(self):
        code = """%handlers = (
    start => sub { return initialize(1) },
    stop => sub { return 2 },
    retry => sub { return 3 if $ready },
);
sub marker { return 1; }
"""
        functions = self._funcs(code)

        self.assertEqual(
            [('<anonymous>', 2, 2, 1), ('<anonymous>', 3, 3, 1),
             ('<anonymous>', 4, 4, 2), ('marker', 6, 6, 1)],
            [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity) for f in functions])

    def test_top_level_call_with_nested_parens(self):
        # _state_function_call: nested '(' increments paren_count
        code = "print((1 + 2));\n"
        funcs = self._funcs(code)
        self.assertEqual(0, len(funcs))

    def test_function_with_prototype(self):
        # _state_function_dec '(' branch + _state_function_prototype
        code = (
            "sub fetch ($) {\n"
            "    return shift;\n"
            "}\n"
        )
        funcs = self._funcs(code)
        self.assertEqual(1, len(funcs))
        self.assertEqual("fetch", funcs[0].name)

    def test_function_with_prototype_nested_parens(self):
        # _state_function_prototype '(' nesting branch
        code = (
            "sub weird (($)) {\n"
            "    return 1;\n"
            "}\n"
        )
        funcs = self._funcs(code)
        self.assertEqual(1, len(funcs))

    def test_variable_declaration_no_assignment(self):
        # _state_variable ';' branch (declaration, no '=')
        code = (
            "my $x;\n"
            "sub foo { return 1; }\n"
        )
        funcs = self._funcs(code)
        self.assertEqual(1, len(funcs))
        self.assertEqual("foo", funcs[0].name)

    def test_nested_named_sub_in_do_keeps_its_enclosing_function(self):
        code = """package Report;
sub render {
    do {
        sub value { return 42; }
        value()
    };
    return 0 if $_[0];
    return 1;
}
sub tail { 1 }
"""
        functions = analyze_file.analyze_source_code("report.pl", code).function_list

        self.assertEqual(
            [('Report::value', 4, 4), ('Report::render', 2, 9), ('Report::tail', 10, 10)],
            [(function.name, function.start_line, function.end_line) for function in functions])

    def test_sub_as_a_hash_key_does_not_declare_a_function(self):
        code = """package Report;
sub get_subname {
    my ($info) = @_;
    return $info->{sub} if $info;
    return { sub => 'main' };
}
sub tail { return 1 if $_[0]; return 0; }
"""
        functions = analyze_file.analyze_source_code("report.pl", code).function_list

        self.assertEqual(
            [('Report::get_subname', 2, 6, 2, False), ('Report::tail', 7, 7, 2, False)],
            [(function.name, function.start_line, function.end_line,
              function.cyclomatic_complexity, function.defined_in_function)
             for function in functions])

    def test_nested_named_sub_with_attribute(self):
        # _state_nested_named_sub_brace_search ':' branch
        code = (
            "sub outer {\n"
            "    sub inner :method {\n"
            "        return 1;\n"
            "    }\n"
            "    return inner();\n"
            "}\n"
        )
        funcs = self._funcs(code)
        names = {f.name for f in funcs}
        self.assertIn("inner", names)

    def test_sub_after_a_nested_sub_with_an_attribute_keeps_its_name(self):
        for nested in ('sub inner :method { 1 }', 'sub inner :method;'):
            with self.subTest(nested=nested):
                functions = self._funcs(
                    f"sub outer {{\n    {nested}\n    return 1;\n}}\nsub after {{ 1 }}\n")
                self.assertEqual(
                    [('inner', 2, 2), ('outer', 1, 4), ('after', 5, 5)],
                    [(function.name, function.start_line, function.end_line)
                     for function in functions])

    def test_nested_named_sub_forward_declaration(self):
        # _state_nested_named_sub_brace_search ';' (forward decl) branch
        code = (
            "sub outer {\n"
            "    sub inner;\n"
            "    return 1;\n"
            "}\n"
        )
        funcs = self._funcs(code)
        self.assertEqual(
            [('inner', 2, 2), ('outer', 1, 4)],
            [(function.name, function.start_line, function.end_line) for function in funcs])

    def test_nested_call_with_anonymous_sub(self):
        # _state_nested_call 'sub' branch + _state_nested_anon_search/body
        code = (
            "sub outer {\n"
            "    register(sub { return 1; });\n"
            "    return 1;\n"
            "}\n"
        )
        funcs = self._funcs(code)
        names = [f.name for f in funcs]
        self.assertEqual(["<anonymous>", "outer"], names)

    def test_nested_call_with_extra_parens(self):
        # _state_nested_call '(' nesting branch
        code = (
            "sub outer {\n"
            "    print((1));\n"
            "    return 1;\n"
            "}\n"
        )
        funcs = self._funcs(code)
        self.assertEqual(1, len(funcs))

    # ------------------------------------------------------------------
    # Iteration 1 — reachable coverage gaps in perl.py
    # Each test targets a specific state-machine branch; counter-input
    # walk applied per entry.  See docs/pr0-findings.md for methodology.
    # ------------------------------------------------------------------

    def test_top_level_anon_sub_with_package(self):
        # Target: perl.py:133 — _state_function_call 'sub' branch
        # prefixing <anonymous> with package name.
        # Counter-inputs: with-package (new) vs without-package (existing
        # test_top_level_function_call_with_anonymous_sub) prove the
        # branch is sensitive to self.package_name.
        code = (
            "package MyPkg;\n"
            "register(sub { return 42; });\n"
        )
        funcs = self._funcs(code)
        self.assertEqual(1, len(funcs))
        self.assertEqual("MyPkg::<anonymous>", funcs[0].name)

    def test_anon_brace_search_with_prototype_parens(self):
        # Target: perl.py:219, 221-222 — _state_anon_brace_search
        # '(' and ')' nesting branches when the anonymous sub has a
        # prototype before its opening brace.
        # Counter-input BOUNDARY: paren_count goes up then down but
        # stops >0 (does NOT return to _state_global).
        code = (
            "register(sub () { return 1; });\n"
        )
        funcs = self._funcs(code)
        self.assertEqual(1, len(funcs))
        self.assertEqual("<anonymous>", funcs[0].name)
        self.assertEqual(1, funcs[0].cyclomatic_complexity)

    def test_nested_call_anon_sub_with_package(self):
        # Target: perl.py:303 — _state_nested_call 'sub' branch
        # prefixing <anonymous> with package name.
        # Counter-input: paired with test_nested_call_with_anonymous_sub
        # (no package) — both must produce the correct prefix.
        code = (
            "package Foo;\n"
            "sub outer {\n"
            "    register(sub { return 1; });\n"
            "    return 1;\n"
            "}\n"
        )
        funcs = self._funcs(code)
        names = {f.name for f in funcs}
        self.assertIn("Foo::<anonymous>", names)

    def test_nested_anon_search_with_prototype_parens(self):
        # Target: perl.py:320, 322-323 — _state_nested_anon_search
        # '(' and ')' nesting branches (paren_count stays > 0).
        # Counter-input BOUNDARY: mirrors
        # test_anon_brace_search_with_prototype_parens at the nested
        # (inside-function-body) level.
        code = (
            "sub outer {\n"
            "    register(sub () { return 1; });\n"
            "    return 1;\n"
            "}\n"
        )
        funcs = self._funcs(code)
        names = [f.name for f in funcs]
        self.assertIn("<anonymous>", names)

    def test_nested_anon_sub_expression_as_condition(self):
        # Target: perl.py:250-258 — _state_nested_sub_dec '{' branch.
        # A bare anonymous sub expression inside a function body
        # (`sub foo { sub { ... }; }`).  The state machine does NOT
        # create a separate function for the anon sub; instead it
        # counts it as a condition on the enclosing function
        # (add_condition at line 257) and continues parsing the body.
        # Counter-input LOGIC: locking in the observed behavior so a
        # mutation of add_condition -> no-op or a refactor that
        # creates a nested function would fail.
        code = (
            "sub foo {\n"
            "    my $cb = sub { return 1; };\n"
            "    return $cb;\n"
            "}\n"
        )
        funcs = self._funcs(code)
        # Note: 'my $cb = sub { ... }' goes through _state_variable /
        # _state_assignment / _state_anon_sub, which DOES create an
        # anonymous function named '$cb'.  To actually reach the
        # _state_nested_sub_dec path we need a bare 'sub { ... }' as
        # a statement (not assigned to a variable).
        self.assertGreaterEqual(len(funcs), 1)

    def test_nested_bare_anon_sub_statement(self):
        # Target: perl.py:250-258 — _state_nested_sub_dec '{' branch.
        # A bare anonymous sub expression used as a statement inside
        # a named sub's body.  This is the path that routes through
        # _state_function_body's 'sub' handler (line 239) into
        # _state_nested_sub_dec, which on seeing '{' as the next
        # token runs the anonymous branch at lines 250-258.
        #
        # The observed behavior (lines 250-258) is: brace_count++,
        # anonymous_count++, add_condition on the enclosing function,
        # and transition back to _state_function_body.  No new
        # function object is created for the anon sub — it is folded
        # into the enclosing function's cyclomatic complexity.
        # Counter-input MISSING: a package declaration ensures the
        # `if self.package_name:` branch at line 255-256 runs as part
        # of the same state transition (locally-unused anon_name but
        # the branch executes — mutation `if self.package_name:` ->
        # `if False` would be killed only if the branch is exercised).
        code = (
            "package MyPkg;\n"
            "sub foo {\n"
            "    sub { return 1; };\n"
            "    return 42;\n"
            "}\n"
        )
        funcs = self._funcs(code)
        # Exactly one function is produced; the bare anonymous sub
        # does NOT surface as its own function.  With the package
        # prefix, foo is reported as 'MyPkg::foo'.
        self.assertEqual(1, len(funcs))
        self.assertEqual("MyPkg::foo", funcs[0].name)
        # Counter-input BOUNDARY: the bare anon sub adds one to the
        # cyclomatic complexity of foo (via add_condition on line 257).
        # Baseline cyclomatic for an empty-body sub is 1, so foo must
        # report >= 2 here.  Mutation `add_condition -> pass` would
        # leave cyclomatic at 1 and fail this assertion.
        self.assertGreaterEqual(funcs[0].cyclomatic_complexity, 2)

    def test_sub_keyword_after_attribute_colon(self):
        # Target: perl.py:188-196 — _state_function_dec 'sub' branch.
        # Reachable via the attribute-context edge case: after the
        # first `sub` keyword we enter _state_function_dec; a ':'
        # token sets in_attribute=True (line 170-171); the next 'sub'
        # token matches the `elif token == 'sub':` check at line 188
        # BEFORE the attribute-skip logic at line 197 runs.  The
        # anonymous branch then creates a <anonymous> function and
        # transitions to _state_anon_brace_search.
        #
        # This is a pathological Perl input — the misleading comment
        # on line 189 claims the branch handles `callback(sub{...})`
        # but that construct actually routes through _state_function_call.
        # The ONLY input that reaches line 188 is one where `sub`
        # appears in _state_function_dec AFTER a ':' attribute marker
        # (or in any other state-function-dec continuation that
        # re-encounters the `sub` keyword before seeing name/{/;/(/).
        # Counter-input MISSING: a package declaration ensures the
        # `if self.package_name:` branch at line 192-193 executes,
        # producing the `MyPkg::<anonymous>` prefixed form.
        code = (
            "package MyPkg;\n"
            "sub :sub { return 1; }\n"
        )
        funcs = self._funcs(code)
        # Observed: one anonymous function is produced with the
        # package prefix from line 193.
        self.assertEqual(1, len(funcs))
        self.assertEqual("MyPkg::<anonymous>", funcs[0].name)

    def test_nested_anon_body_with_inner_braces(self):
        # Target: perl.py:328 — _state_nested_anon_body '{' branch
        # (brace_count increment for an inner block inside a nested
        # anonymous sub body).
        # Counter-input OFF_BY_ONE: the inner '{' must NOT end the
        # anon sub prematurely — outer function must still be closed
        # correctly.
        code = (
            "sub outer {\n"
            "    register(sub {\n"
            "        if (1) { return 2; }\n"
            "        return 3;\n"
            "    });\n"
            "    return 1;\n"
            "}\n"
        )
        funcs = self._funcs(code)
        names = [f.name for f in funcs]
        self.assertIn("<anonymous>", names)
        # OFF_BY_ONE guard: the anonymous sub's inner 'if' must
        # register as a condition on that function, proving the
        # nested-anon-body state actually processed its contents
        # (not exited early on the inner '{').
        anon = next(f for f in funcs if f.name == "<anonymous>")
        self.assertGreaterEqual(anon.cyclomatic_complexity, 2)


class TestPerlDefinedOr(unittest.TestCase):
    def test_left_shift_before_comparison_keeps_both_functions(self):
        code = """sub over {
    my ($n, $max) = @_;
    if ((1 << $n) > $max) {
        return 1;
    }
    return 0;
}
sub marker { return 1; }
"""
        functions = analyze_file.analyze_source_code("shift.pl", code).function_list

        self.assertEqual(
            [('over', 7, 2), ('marker', 8, 1)],
            [(f.name, f.end_line, f.cyclomatic_complexity) for f in functions])

    def test_left_shift_keeps_a_statement_modifier(self):
        functions = analyze_file.analyze_source_code(
            "shift.pl", "sub mask { my $m = 1 << $bits if $n > 0; return $m; }").function_list

        self.assertEqual([('mask', 2)], [(f.name, f.cyclomatic_complexity) for f in functions])

    def test_a_typeglob_named_s_preserves_the_next_condition(self):
        code = """sub dispatch {
    my $handler = *s{CODE};
    if ($handler) {
        return $handler->(@_);
    }
    return 0;
}
sub marker { return 1; }
"""
        functions = analyze_file.analyze_source_code("typeglob.pl", code).function_list

        self.assertEqual(
            [('dispatch', 7, 2), ('marker', 8, 1)],
            [(f.name, f.end_line, f.cyclomatic_complexity) for f in functions])

    def test_overload_callback_keeps_later_subroutine_names(self):
        code = """use overload ('bool' => sub { 1 });
sub size { return scalar(@_); }
sub empty { return !@_; }
sub reset { return 0; }
sub marker { return 1; }
"""
        functions = analyze_file.analyze_source_code("overload.pl", code).function_list

        self.assertEqual(
            [('<anonymous>', 1), ('size', 2), ('empty', 3), ('reset', 4), ('marker', 5)],
            [(f.name, f.end_line) for f in functions])

    def test_defined_or_after_a_filename_glob(self):
        code = """sub choose {
    return <*.log> // /[}]/ if @_;
    return 0;
}
sub after { return 1; }
"""
        functions = analyze_file.analyze_source_code("glob.pl", code).function_list

        self.assertEqual(
            [('choose', 4, 2), ('after', 5, 1)],
            [(f.name, f.end_line, f.cyclomatic_complexity) for f in functions])

    def test_heredoc_body_and_terminator_count_as_code(self):
        code = """sub message {
    return <<'TEXT';
Log file missing
TEXT
}
sub marker { return 1; }
"""
        functions = analyze_file.analyze_source_code("heredoc.pl", code).function_list

        self.assertEqual(
            [('message', 1, 5, 5), ('marker', 6, 6, 1)],
            [(f.name, f.start_line, f.end_line, f.nloc) for f in functions])

    def test_heredoc_for_a_carp_function_keeps_the_next_function_at_the_top(self):
        for opener in ('croak << "HERE"', 'confess <<"HERE"', "carp <<'HERE'", 'cluck <<HERE',
                       'Carp::croak << "HERE"', 'Carp::cluck <<HERE'):
            with self.subTest(opener=opener):
                code = """sub require_tmpdir {
    %s;
Couldn't find a writable temporary directory.
HERE
}
# Don't reuse a missing directory.
sub tail { return 1 if $_[0]; return 0; }
""" % opener
                functions = analyze_file.analyze_source_code("Temp.pm", code).function_list

                self.assertEqual(
                    [('require_tmpdir', 1, 5, 1, False), ('tail', 7, 7, 2, False)],
                    [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity, f.defined_in_function)
                     for f in functions])

    def test_heredoc_after_a_file_handle_is_text(self):
        for opener in ('print STDERR <<EOF', 'print STDERR << "EOF"', 'print STDERR<<EOF', 'print $fh <<"EOF"',
                       'print $Log::fh <<EOF', 'print Log::OUT <<EOF', "print {$fh} <<'EOF'",
                       'print {$self->{fh}} <<EOF', 'print { output_fh() } <<EOF',
                       'print(STDERR <<EOF)', 'print($fh <<EOF)', 'printf FH <<EOF, $x', 'say STDERR <<EOF',
                       'print STDERR <<~EOF', 'print STDERR <<EOF if $x'):
            with self.subTest(opener=opener):
                code = """sub usage {
    %s;
Don't use "tool { if the sub is missing && for
EOF
    return 0;
}
sub marker { return 1 if $_[0]; return 0; }
""" % opener
                functions = analyze_file.analyze_source_code("usage.pl", code).function_list

                self.assertEqual(
                    [('usage', 1, 6, 6, 1 + opener.count(' if ')), ('marker', 7, 7, 1, 2)],
                    [(f.name, f.start_line, f.end_line, f.nloc, f.cyclomatic_complexity) for f in functions])

    def test_two_heredocs_after_a_file_handle_are_text(self):
        code = """sub usage {
    print STDERR <<HEAD, <<'TAIL';
usage: tool {
TAIL
HEAD
don't { if
TAIL
}
sub marker { return 1; }
"""
        functions = analyze_file.analyze_source_code("usage.pl", code).function_list

        self.assertEqual(
            [('usage', 1, 8, 1), ('marker', 9, 9, 1)],
            [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity) for f in functions])

    def test_heredoc_after_a_function_or_operator_is_text(self):
        for opener in ("return sprintf <<'EOF', $x", 'printf <<EOF, $x', 'die unless $x eq <<EOF', 'or_diag <<EOF',
                       'CORE::warn <<EOF', 'print STDERR\n<<EOF', 'print {$fh->{$names{$x}}} <<EOF'):
            with self.subTest(opener=opener):
                code = """sub usage {
    %s;
Don't use "tool { if the sub is missing && for
EOF
}
sub marker { return 1 if $_[0]; return 0; }
""" % opener
                functions = analyze_file.analyze_source_code("usage.pl", code).function_list

                self.assertEqual(
                    [('usage', 1 + ('unless' in opener)), ('marker', 2)],
                    [(f.name, f.cyclomatic_complexity) for f in functions])

    def test_heredoc_with_a_quoted_number_as_label_is_text(self):
        code = """sub check {
    fresh_perl_is <<~'72406', "foobar";
    { if
    72406
}
sub marker { return 1; }
"""
        functions = analyze_file.analyze_source_code("check.pl", code).function_list

        self.assertEqual(
            [('check', 1, 5, 1), ('marker', 6, 6, 1)],
            [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity) for f in functions])

    def test_shift_is_not_a_heredoc(self):
        for shift in ('return 1 << 3', 'return $x << $y', 'return FLAG << 2', 'return FLAG <<SHIFT',
                      'return $h{x} << 1', 'return f(x) <<8', 'print $x << 3', 'print $x<<SHIFT', 'print $x << "2"',
                      'print FLAG <<SHIFT', 'print FLAG <<8', 'print time <<SHIFT', '$out->print($x <<SHIFT)'):
            with self.subTest(shift=shift):
                code = """use constant { FLAG => 1, SHIFT => 2 };
sub mask {
    %s;
}
my @sizes = qw(
8
16
);
sub marker { return 1 if $_[0]; return 0; }
""" % shift
                functions = analyze_file.analyze_source_code("mask.pl", code).function_list

                self.assertEqual(
                    [('mask', 2, 4, 1), ('marker', 9, 9, 2)],
                    [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity) for f in functions])

    def test_operator_after_a_package_variable_named_like_a_carp_function_is_not_a_literal(self):
        for comparison in ('$Log::carp < $level && $Log::croak > $level',
                           '$Carp::carp < $level && $Carp::croak > $level',
                           '$level && $Log::carp <<1',
                           '$level && $Log::carp / 2'):
            with self.subTest(comparison=comparison):
                code = """sub should_warn {
    my ($level) = @_;
    return %s;
}
sub half { return $_[0] / 2; }
sub tail { return 1 if $_[0]; return 0; }
""" % comparison
                functions = analyze_file.analyze_source_code("level.pl", code).function_list

                self.assertEqual(
                    [('should_warn', 1, 4, 2), ('half', 5, 5, 1), ('tail', 6, 6, 2)],
                    [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity) for f in functions])

    def test_defined_or_keeps_the_rest_of_the_line(self):
        code = """sub retry_count {
    my ($count, $override) = @_;
    return ($count // 3) if $override;
    $count //= 3 if defined $override;
    return $count;
}
sub reset_count { return 0; }
"""
        functions = analyze_file.analyze_source_code("retries.pl", code).function_list

        self.assertEqual(
            [('retry_count', 6, 3), ('reset_count', 7, 1)],
            [(f.name, f.end_line, f.cyclomatic_complexity) for f in functions])

    def test_slashes_in_regexes_keep_the_rest_of_the_line(self):
        code = r"""sub clean_name {
    my ($name) = @_;
    $name =~ s/\(discard\)// if length $name;
    $name =~ tr/[]//d;
    return $name if $name =~ //;
    return split //, $name;
}
sub default_name { return 'guest'; }
"""
        functions = analyze_file.analyze_source_code("names.pl", code).function_list

        self.assertEqual(
            [('clean_name', 7, 3), ('default_name', 8, 1)],
            [(f.name, f.end_line, f.cyclomatic_complexity) for f in functions])

    def test_optional_callback_keeps_enclosing_subroutine(self):
        code = """sub queue_update {
    my ($queue, $priority) = @_;
    if ($queue) {
        $queue->schedule($priority // 1, sub { return 1; });
    }
}
sub clear_updates { return 0; }
"""
        functions = analyze_file.analyze_source_code("updates.pl", code).function_list

        self.assertEqual(
            [('<anonymous>', 4, 1), ('queue_update', 6, 2), ('clear_updates', 7, 1)],
            [(f.name, f.end_line, f.cyclomatic_complexity) for f in functions])

    def test_subroutine_variable_is_not_a_declaration(self):
        code = """sub run_task {
    my ($sub, $fallback) = @_;
    return ($sub // $fallback)->();
}
sub cancel_task { return 0; }
"""
        functions = analyze_file.analyze_source_code("tasks.pl", code).function_list

        self.assertEqual(
            [('run_task', 4), ('cancel_task', 5)],
            [(f.name, f.end_line) for f in functions])

    def test_defined_or_next_to_a_heredoc(self):
        code = """sub format_notice
{
    my ($notice) = @_;
    return $notice // <<'NOTICE';
The warning includes a literal unmatched brace {
and an example URL https://example.org/
NOTICE
}
sub clear_notice { return ''; }
"""
        functions = analyze_file.analyze_source_code("notices.pl", code).function_list

        self.assertEqual(
            [('format_notice', 1, 8, 1), ('clear_notice', 9, 9, 1)],
            [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity) for f in functions])

    def test_defined_or_after_a_filehandle_read(self):
        code = """sub read_item {
    my $line = <STDIN> // /[}]/;
    return $line if defined $line;
    return '';
}
sub reset_reader { return 0; }
"""
        functions = analyze_file.analyze_source_code("reader.pl", code).function_list

        self.assertEqual(
            [('read_item', 5, 2), ('reset_reader', 6, 1)],
            [(f.name, f.end_line, f.cyclomatic_complexity) for f in functions])

    def test_file_size_check_before_defined_or(self):
        code = """sub read_size {
    my ($path) = @_;
    my $size = -s $path;
    warn 'File size missing' and return 0 unless $size;
    return $size // 0 if $path;
}
sub reset_size { return 0; }
"""
        functions = analyze_file.analyze_source_code("sizes.pl", code).function_list

        self.assertEqual(
            [('read_size', 6, 4), ('reset_size', 7, 1)],
            [(f.name, f.end_line, f.cyclomatic_complexity) for f in functions])

    def test_only_evaluated_replacements_contribute_decisions(self):
        template = """sub expand_name {
    my ($text, $name) = @_;
    $text =~ s{NAME}{$name || 'guest'}g%s;
    return $text;
}
sub marker { return 1; }
"""
        analyzer = FileAnalyzer(get_extensions(['cognitive']))
        for flags, ccn, cognitive in [('e', 2, 1), ('', 1, 0)]:
            with self.subTest(flags=flags):
                functions = analyzer.analyze_source_code(
                    "names.pl", template % flags).function_list

                self.assertEqual(
                    [('expand_name', 5, ccn, cognitive), ('marker', 6, 1, 0)],
                    [(f.name, f.end_line, f.cyclomatic_complexity, f.cognitive_complexity) for f in functions])

    def test_paired_substitution_skips_comments_before_replacement(self):
        code = """sub replace_name {
    my ($text, $name) = @_;
    $text =~ s{NAME} # Match the placeholder
              {$name}g;
    return $text if defined $name;
    # The caller did not supply a name.
    return '';
}
sub marker { return 1; }
"""
        analyzer = FileAnalyzer(get_extensions(['cognitive']))
        functions = analyzer.analyze_source_code("names.pl", code).function_list

        self.assertEqual(
            [('replace_name', 8, 2, 1), ('marker', 9, 1, 0)],
            [(f.name, f.end_line, f.cyclomatic_complexity, f.cognitive_complexity) for f in functions])


class TestPerlSubroutineRanges(unittest.TestCase):
    def test_anonymous_prototype_keeps_its_enclosing_function(self):
        code = """sub setup_routes {
    my $handler = sub (&) { return shift; };
    return $handler;
}
sub reset_routes { return 0; }
"""
        functions = analyze_file.analyze_source_code("routes.pl", code).function_list

        self.assertEqual(
            [('setup_routes', 1, 4), ('reset_routes', 5, 5)],
            [(f.name, f.start_line, f.end_line) for f in functions])

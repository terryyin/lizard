import unittest

from lizard import FileAnalyzer, get_extensions


class TestTypeScriptRegexDivisors(unittest.TestCase):
    def test_generic_assertion_preserves_division_and_logical_condition(self):
        for type_argument in (
                '<T = string>() => T',
                '<T = () => string>() => T',
                '<T = <U = string>() => U>() => T',
                '`data-${`?${string}`}`'):
            for force_forward_scan in ('', '// async\n'):
                with self.subTest(type_argument=type_argument, forward=bool(force_forward_scan)):
                    source = f'''{force_forward_scan}type Numeric<T> = number;
function average(total: number, count: number) {{
  return total as Numeric<{type_argument}> / (count || 1) / 100;
}}
function following() {{ return 1; }}
'''
                    analyzer = FileAnalyzer(get_extensions(['Cognitive']))
                    functions = analyzer.analyze_source_code('measure.ts', source).function_list

                    self.assertEqual(
                        [('average', 2, 1), ('following', 1, 0)],
                        [(function.name, function.cyclomatic_complexity,
                          function.cognitive_complexity) for function in functions])

    def test_comparison_keeps_regexp_operand(self):
        for left_operand in (
                'key < `data-${`?${value.toUpperCase()}`}`',
                'key < `data-${`?${value = "!"}`}`',
                'key as string < `data-${`?${value.toUpperCase()}`}`',
                'key satisfies string < `data-${`?${value.toUpperCase()}`}`',
                'key as LookupKey\n    < `data-${`?${value.toUpperCase()}`}`',
                'key satisfies LookupKey\n    < `data-${`?${value.toUpperCase()}`}`',
                'key as LookupKey /* first\n    second */ < `data-${`?${value.toUpperCase()}`}`',
                'left < right as Ranked<<T = string>() => T>'):
            for force_forward_scan in ('', '// async\n'):
                with self.subTest(left=left_operand, forward=bool(force_forward_scan)):
                    source = f'''{force_forward_scan}type Ranked<T> = boolean;
type LookupKey = string;
function matches(key: string, value: string, left: number, right: number) {{
  return {left_operand} > /(foo||bar)/.test(value);
}}
'''
                    analyzer = FileAnalyzer(get_extensions(['Cognitive']))
                    function, = analyzer.analyze_source_code('match.ts', source).function_list

                    self.assertEqual((1, 0), (function.cyclomatic_complexity,
                                              function.cognitive_complexity))

    def test_nested_template_type_keeps_division_in_complex_type_expressions(self):
        template = '`data-${`row-${number}`}`'
        for expression in (
                f'total as Calibrated & Metrics.Reading<{template}>',
                f'Metrics.numeric<{template}>'):
            for force_forward_scan in ('', '// async\n'):
                with self.subTest(expression=expression, forward=bool(force_forward_scan)):
                    source = f'''{force_forward_scan}declare namespace Metrics {{
  type Reading<Key extends string> = number & {{ readonly key: Key }};
  const numeric: {{ <T>(): T }} & number;
}}
type Calibrated = {{ readonly calibrated: true }};
function average(total: number, count: number) {{
  return {expression} / (count || 1) / 100;
}}
'''
                    analyzer = FileAnalyzer(get_extensions(['Cognitive']))
                    functions = analyzer.analyze_source_code('measure.ts', source).function_list
                    function = next(function for function in functions if function.name == 'average')

                    self.assertEqual((2, 1), (function.cyclomatic_complexity,
                                              function.cognitive_complexity))

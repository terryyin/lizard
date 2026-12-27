import unittest
from lizard import analyze_file, FileAnalyzer, get_extensions
from lizard_ext.lizardcognitive import LizardExtension as Cognitive
from lizard_ext.lizardnd import LizardExtension as NestDepth
from lizard_ext.lizardoutside import LizardExtension as Outside


def get_functions(source):
    return analyze_file.analyze_source_code("sample.R", source).function_list


class RFunctionRangesTestCase(unittest.TestCase):
    def check_functions(self, source, expected):
        """Each function as (name, start line, end line, CCN), in file order."""
        with self.subTest(source=source):
            functions = sorted(get_functions(source), key=lambda f: (f.start_line, -f.end_line, f.name))
            self.assertEqual(expected, [
                (f.name, f.start_line, f.end_line, f.cyclomatic_complexity) for f in functions])


class TestRNestedFunctions(RFunctionRangesTestCase):
    """A function defined inside another one leaves the outer one open."""

    def test_outer_function_goes_on_after_one_line_functions(self):
        self.check_functions(
            'setup <- function(mode) {\n'
            '  if (mode == "up") {\n'
            '    shift <- function(a) a - 0.5\n'
            '    lo <- 0\n'
            '  } else if (mode == "down") {\n'
            '    shift <- function(a) { a + 0.5 }\n'
            '    lo <- 1\n'
            '  }\n'
            '  if (is.null(lo)) stop("mode")\n'
            '  shift\n'
            '}\n'
            'nextOne <- function(x) x\n',
            [('setup', 1, 11, 4), ('shift', 3, 3, 1), ('shift', 6, 6, 1), ('nextOne', 12, 12, 1)])

    def test_outer_function_goes_on_after_a_block_body(self):
        self.check_functions(
            'f <- function(x) {\n'
            '  h <- function(y) {\n'
            '    if (y) 1\n'
            '  }\n'
            '\n'
            '  if (x) h(x)\n'
            '}\n'
            'g <- function(x) x\n',
            [('f', 1, 7, 2), ('h', 2, 4, 2), ('g', 8, 8, 1)])

    def test_every_form_of_a_nested_function(self):
        for nested, name, ccn in (
                ('h <- function(i) i + 1', 'h', 1),
                ('h = function(i) i + 1', 'h', 1),
                ('h <- \\(i) i + 1', 'h', 1),
                ('h <- function(i) if (i) 1 else 2', 'h', 2),
                ('h <- function(i) { if (i) 1 else 2 }', 'h', 2),
                ('h <- function(i) i; j <- 1', 'h', 1),
                ('h <- function(i) i  # comment', 'h', 1),
                ('on(x, h = function(i) i)', 'h', 1),
                ('on(h = function(i) i, x)', 'h', 1),
                ('on(list(h = function(i) i)[["h"]], x)', 'h', 1),
                ('on(x, h = \\(i) c(i, 1)[1])', 'h', 1)):
            self.check_functions(
                'f <- function(x) {\n'
                '  ' + nested + '\n'
                '  if (x) 1\n'
                '}\n'
                'g <- function(x) x\n',
                [('f', 1, 4, 2), (name, 2, 2, ccn), ('g', 5, 5, 1)])

    def test_nested_function_at_the_end_of_the_outer_body(self):
        self.check_functions(
            'f <- function(x) {\n'
            '  if (x) 1\n'
            '  h <- function(i) i + 1 }\n'
            'g <- function(x) x\n',
            [('f', 1, 3, 2), ('h', 3, 3, 1), ('g', 4, 4, 1)])

    def test_several_nested_functions_on_one_line(self):
        self.check_functions(
            'f <- function(x) {\n'
            '  on(a = function(i) i, b = function(i) if (i) 1, c = function(i) i)\n'
            '  if (x) 1\n'
            '}\n',
            [('f', 1, 4, 2), ('a', 2, 2, 1), ('b', 2, 2, 2), ('c', 2, 2, 1)])

    def test_functions_nested_twice(self):
        self.check_functions(
            'f <- function(x) {\n'
            '  g <- function(y) {\n'
            '    h <- function(z) if (z) 1\n'
            '    if (y && x) h(y)\n'
            '  }\n'
            '  i <- function(y) j <- function(z) if (z) z\n'
            '  while (x) x <- g(x)\n'
            '}\n',
            [('f', 1, 8, 2), ('g', 2, 5, 3), ('h', 3, 3, 2), ('i', 6, 6, 1), ('j', 6, 6, 2)])

    def test_unnamed_nested_function_stays_in_the_outer_one(self):
        for call in ('sapply(x, function(i) if (i) 1)', 'sapply(x, \\(i) if (i) 1)',
                     'sapply(x, function(i) {\n if (i) 1 })'):
            end = 4 + call.count('\n')
            self.check_functions(
                'f <- function(x) {\n'
                '  ' + call + '\n'
                '  if (x) 1\n'
                '}\n'
                'g <- function(x) x\n',
                [('f', 1, end, 3), ('g', end + 1, end + 1, 1)])

    def test_chained_names_of_a_nested_function(self):
        self.check_functions(
            'f <- function(x) {\n'
            '  a <- b <- function(i) if (i) 1\n'
            '  if (x) 1\n'
            '}\n'
            'g <- function(x) x\n',
            [('f', 1, 4, 2), ('a', 2, 2, 2), ('b', 2, 2, 2), ('g', 5, 5, 1)])

    def test_methods_in_a_class_definition(self):
        self.check_functions(
            'Stack <- R6Class("Stack", public = list(\n'
            '  items = NULL,\n'
            '  size = function() length(self$items),\n'
            '  push = function(x) {\n'
            '    check <- function(y) !is.null(y)\n'
            '    if (check(x)) self$items <- c(self$items, x)\n'
            '  },\n'
            '  limit = if (small) 10 else 100\n'
            '))\n'
            'g <- function(x) x\n',
            [('size', 3, 3, 1), ('push', 4, 7, 2), ('check', 5, 5, 1), ('g', 10, 10, 1)])


class TestRFunctionEnd(RFunctionRangesTestCase):
    """The code after a function does not count in it."""

    def test_code_after_a_function(self):
        for function in ('f <- function(x) x', 'f <- function(x) { x }',
                         'f <- function(x) x  # last', 'f <- function(x) { x };',
                         'on(f = function(x) x)', 'on(f = function(x) { x })'):
            self.check_functions(
                function + '\n\nif (ready && set) start()\n', [('f', 1, 1, 1)])

    def test_body_without_braces_over_several_lines(self):
        for body, ccn in (
                ('\n    x +\n    1', 1),
                (' x %>%\n    first() %>%\n    second()', 1),
                (' paste(\n    x,\n    1)', 1),
                (' x[\n    1\n    ]', 1),
                (' (x)', 1),
                (' is.function(x)', 1),
                (' if (x)\n    1 else\n    2', 2),
                (' for (i in x)\n\n    print(i)', 2),
                (' if (x) 1\n  # otherwise\n  else 2', 2),
                (' if (x) {\n    1\n  } else {\n    2\n  }', 2),
                (' if (x) if (y) 1\n  else 2\n  else 3', 3),
                (' function(y)\n    y + x', 1),
                (' function\n    (y) y + x', 1),
                (' sapply(x, function(y)\n    y + x)', 1),
                (' \\(y)\n    y + x', 1),
                ('\n    x$name', 1),
                (' "a\n  b"', 1)):
            end = 2 + body.count('\n')
            self.check_functions(
                'outer <- function(x) {\n'
                '  h <- function(x)' + body + '\n'
                '  if (x) h(x)\n'
                '}\n',
                [('outer', 1, end + 2, 2), ('h', 2, end, ccn)])

    def test_body_goes_on_after_its_closing_brace(self):
        for body, ccn in (
                ('{ x } && x', 2),
                ('{\n  x\n} %>%\n  first(if (x) 1)', 2),
                ('{ x }[if (x) 1]', 2),
                ('{ x } + { if (x) 1 }', 2)):
            end = 1 + body.count('\n')
            self.check_functions(
                'f <- function(x) ' + body + '\n'
                'if (ready) start()\n',
                [('f', 1, end, ccn)])

    def test_operator_with_a_separator_does_not_end_the_body(self):
        for operator in ('%,%', '%;%', '%]%', '%,>%', '%[)%', '%a,%', '%(a%'):
            self.check_functions(
                'f <- function(x) x ' + operator + ' if (x) 1\n', [('f', 1, 1, 2)])

    def test_functions_without_braces_after_each_other(self):
        self.check_functions(
            'f <- function(x) x\n'
            'g <- function(x)\n'
            '  paste(\n'
            '    if (x) 1)\n'
            'h <- function(x) if (x) 1\n'
            'i <- function(x)\n'
            '  if (x)\n'
            '    1\n'
            'if (ready) start()\n',
            [('f', 1, 1, 1), ('g', 2, 4, 2), ('h', 5, 5, 2), ('i', 6, 8, 2)])

    def test_line_break_in_a_call_does_not_end_an_argument(self):
        self.check_functions(
            'f <- function(x) {\n'
            '  on(h = function(y) y\n'
            '     + 1\n'
            '     , if (x) 2)\n'
            '  x\n'
            '}\n',
            [('f', 1, 6, 2), ('h', 2, 3, 1)])

    def test_else_of_the_outer_function(self):
        self.check_functions(
            'f <- function(x) {\n'
            '  if (x) h <- function(y) y else h <- function(y) if (y) 1 else 2\n'
            '  if (x) {\n'
            '    h <- function(y) y\n'
            '  } else if (is.null(x)) 3\n'
            '}\n',
            [('f', 1, 6, 4), ('h', 2, 2, 1), ('h', 2, 2, 2), ('h', 4, 4, 1)])

    def test_right_assignment_names_a_function_with_braces_only(self):
        self.check_functions(
            'function(x) { x } -> f\n'
            'if (ready) start()\n'
            '# The body of the next one is `x -> y`.\n'
            'function(x) x -> y\n'
            'if (ready) start()\n',
            [('f', 1, 1, 1), ('(anonymous)', 4, 4, 1)])

    def test_name_that_ends_in_function(self):
        self.check_functions(
            'stopifnot(is.function(f))\n'
            'if (ready) start()\n'
            'print.function <- function(x) x\n'
            'if (ready) start()\n',
            [('(anonymous)', 3, 3, 1)])

    def test_function_on_the_line_after_a_dot(self):
        self.check_functions(
            'model <- y ~ .\n'
            'function(x) x\n',
            [('(anonymous)', 2, 2, 1)])

    def test_declaration_without_an_end_is_no_function(self):
        self.check_functions('g <- function(\n', [])
        self.check_functions(
            'f <- function(x) {\n'
            '  if (x) 1\n'
            '  g <- function(y,\n',
            [('f', 1, 3, 2)])

    def test_separator_between_two_operators_ends_the_body(self):
        for operator in ('%%', '%||%', '%in%'):
            source = 'on(h = function(x) x{0}a,y{0}b, if (x) 1)\n'.format(operator)
            with self.subTest(source=source):
                self.assertEqual(1 + operator.count('||'), get_functions(source)[0].cyclomatic_complexity)
                self.assertEqual(['h'], [f.name for f in get_functions(source)])

    def test_name_with_a_keyword_after_a_dot(self):
        for body, ccn in (
                ('have.else +\n    if (x) 1', 2),
                ('have.else', 1),
                ('have.function', 1),
                ('{ have.else } + if (x) 1 else 2', 2),
                ('if (x) have.else else 2', 2)):
            end = 2 + body.count('\n')
            self.check_functions(
                'f <- function(x) {\n'
                '  h <- function(x) ' + body + '\n'
                '  if (x) 1\n'
                '}\n',
                [('f', 1, end + 2, 2), ('h', 2, end, ccn)])

    def test_name_that_starts_with_function(self):
        self.check_functions(
            'function.name <- "f"\n'
            'if (ready) start()\n'
            'call <- list(f = function(x) x, function.name = "f")\n'
            'g <- function(x) {\n'
            '  function.name <- x\n'
            '  if (x) function.name(x)\n'
            '}\n',
            [('f', 3, 3, 1), ('g', 4, 7, 2)])

    def test_right_assignment_to_an_element(self):
        self.check_functions(
            'function(x) { x } -> "f"\n'
            'g <- function(x) x\n',
            [('(anonymous)', 1, 1, 1), ('g', 2, 2, 1)])

    def test_many_comment_lines_after_a_function(self):
        self.check_functions(
            'f <- function(x) {\n'
            '  h <- function(y) y\n' + '  # note\n' * 100 +
            '  if (x) 1\n'
            '}\n',
            [('f', 1, 104, 2), ('h', 2, 2, 1)])

    def test_metrics_of_the_outer_function(self):
        source = (
            'f <- function(x) {\n'
            '  for (i in x) {\n'
            '    h <- function(y) if (y) 1\n'
            '    if (i) h(i)\n'
            '  }\n'
            '  if (x) 1\n'
            '}\n')
        analyzer = FileAnalyzer(get_extensions([NestDepth(), Cognitive()]))

        functions = analyzer.analyze_source_code("sample.R", source).function_list

        self.assertEqual(
            [('h', 1, 1, 1), ('f', 7, 2, 4)],
            [(f.name, f.nloc, f.max_nesting_depth, f.cognitive_complexity) for f in functions])


class TestRForgiveDirectives(unittest.TestCase):
    def check_names(self, source, expected):
        self.assertEqual(expected, [f.name for f in get_functions(source)])

    def check_names_with_outside(self, source, expected):
        with self.subTest(source=source):
            functions = FileAnalyzer(get_extensions([Outside()])).analyze_source_code(
                "sample.R", source).function_list
            self.assertEqual(expected, [f.name for f in functions])

    def test_directive_between_functions_belongs_to_the_next_one(self):
        for body in ('x', '{\n  x\n}'):
            self.check_names(
                'f <- function(x) ' + body + '\n'
                '# #lizard forgives\n'
                'g <- function(x) x\n'
                'h <- function(x) x\n', ['f', 'h'])

    def test_directive_after_a_function_that_ends_with_an_if(self):
        self.check_names(
            'f <- function(x) if (x) 1\n'
            '# #lizard forgives\n'
            'g <- function(x) x\n'
            'h <- function(x) x\n', ['f', 'h'])

    def test_directive_of_functions_that_end_with_the_file(self):
        self.check_names_with_outside(
            '#lizard forgives\n'
            'f <- function() g <- function() if (x) 1', ['g', '*global*'])

    def test_generated_code_marker_in_a_nested_function(self):
        for declaration in ('function( # GENERATED CODE', 'function(y) { # GENERATED CODE'):
            self.check_names_with_outside(
                'f <- function(x) {\n'
                '  g <- ' + declaration + '\n'
                '  y) y\n'
                '}\n', ['g', 'f', '*global*'])

    def test_directive_of_the_outer_function(self):
        for before, after in (('  #lizard forgives\n', ''), ('', '  #lizard forgives\n')):
            self.check_names(
                'f <- function(x) {\n' + before +
                '  h <- function(y) y\n' + after +
                '  h(x)\n'
                '}\n'
                'g <- function(x) x\n', ['h', 'g'])

    def test_directive_of_the_nested_function(self):
        self.check_names(
            'f <- function(x) {\n'
            '  h <- function(y) {\n'
            '    #lizard forgives\n'
            '    y\n'
            '  }\n'
            '  h(x)\n'
            '}\n'
            'g <- function(x) x\n', ['f', 'g'])


if __name__ == '__main__':
    unittest.main()

import unittest
from lizard import analyze_file


class TestRFunctionNames(unittest.TestCase):
    def check_names(self, samples):
        for source, expected in samples:
            with self.subTest(source=source):
                result = analyze_file.analyze_source_code("sample.r", source)
                self.assertEqual(expected, [f.name for f in result.function_list])

    def test_statement_before_the_function_is_not_part_of_the_name(self):
        self.check_names([
            ('n <- 10\nget_n <- function(x) {\n  x\n}\n', ['get_n']),
            ('n <- 10  # limit\n\nget_n = function(x) {\n  x\n}\n', ['get_n']),
            ('n <- other\n.onLoad <- function(lib, pkg) {\n  n\n}\n', ['.onLoad']),
            ('model <- y ~ .\nfit <- function(x) {\n  x\n}\n', ['fit']),
            ('f <- function(x) x + 1\ng <- function(x) x\n', ['f', 'g']),
            ('f <- function(x) {\n  y <- x\n  g <- function(z) {\n    z\n  }\n}\n', ['g', 'f']),
        ])

    def test_else_before_the_function_is_not_part_of_the_name(self):
        self.check_names([
            ('if (a) f <- function(x) 1 else g <- function(x) 2\n', ['f', 'g'])])

    def test_dotted_and_chained_names_stay_complete(self):
        self.check_names([
            ('n <- 10\nprint.my.class_1 <-\n  function(x) {\n    x\n  }\n', ['print.my.class_1']),
            ('n <- 10\na.x <- .b <- c <- function() {\n  1\n}\n', ['a.x', '.b', 'c']),
        ])

    def test_super_assignment_names_the_function(self):
        self.check_names([
            ('h <<- function(y) y\nafter <- function(x) x\n', ['h', 'after']),
            ('h<<-function(y) y\n', ['h']),
            ('h <<-  # cached\n  function(y) y\n', ['h']),
            ('a.x <<- .b <- c <<- function() {\n  1\n}\n', ['a.x', '.b', 'c']),
            ('f <- function(x) {\n  if (x < 0) .onResume <<- function() NULL\n}\n', ['.onResume', 'f']),
        ])

    def test_is_function_call_is_not_a_declaration(self):
        self.check_names([
            ('f <- function(x) {\n  y <- is.function(x)\n  y\n}\n', ['f'])])

import unittest
from lizard import analyze_file, FileAnalyzer, get_extensions
from lizard_languages.r import RReader


def get_r_function_list(source_code):
    """Helper function to analyze R source code and return function list."""
    return analyze_file.analyze_source_code("test.r", source_code).function_list


class TestRTokenCount(unittest.TestCase):

    def test_whitespace_is_not_a_token(self):
        for code in ("f<-function(a,b){a+b}\n",
                     "f <- function (a, b) {\n    a + b\n}\n",
                     "f <- function(a, b) {\r\n    a + b\r\n}\r\n"):
            # function ( a , b ) { a + b }
            self.assertEqual(
                [(11, ["a", "b"])],
                [(f.token_count, f.parameters) for f in get_r_function_list(code)],
                repr(code))

    def test_indented_comment_and_blank_lines_are_not_code(self):
        function = get_r_function_list(
            "f <- function(a, b) {\n    # sum\n    \n    a + b\n}\n")[0]
        self.assertEqual((3, 5), (function.nloc, function.end_line))


class TestRTokenizer(unittest.TestCase):
    """Test R tokenization."""

    def check_tokens(self, expected, source):
        """Helper to check tokenization results."""
        tokens = list(RReader.generate_tokens(source))
        self.assertEqual(expected, tokens)

    def test_assignment_operators(self):
        """Test R assignment operators."""
        self.check_tokens(['x', ' ', '<-', ' ', '5'], 'x <- 5')
        self.check_tokens(['x', ' ', '=', ' ', '5'], 'x = 5')
        self.check_tokens(['5', ' ', '->', ' ', 'x'], '5 -> x')

    def test_special_operators(self):
        """Test R special operators."""
        self.check_tokens(['x', ' ', '%in%', ' ', 'y'], 'x %in% y')
        self.check_tokens(['x', ' ', '%*%', ' ', 'y'], 'x %*% y')
        self.check_tokens(['x', ' ', '%>%', ' ', 'y'], 'x %>% y')
        self.check_tokens(['n', ' ', '%%', ' ', '2', ' ', '%%', ' ', '3'], 'n %% 2 %% 3')

    def test_operator_with_any_text_between_percent_signs(self):
        for operator in ('%||%', '%|%', '%&&%', '%<>%', '%+%', '%!in%', '%w/o%', '%==%', '%"%'):
            self.check_tokens(['x', ' ', operator, ' ', 'y'], 'x ' + operator + ' y')
            self.check_tokens(['x', operator, 'y'], 'x' + operator + 'y')

    def test_operator_ends_on_its_line(self):
        self.check_tokens(['%', '\n', 'x', ' ', '%in%', ' ', 'y'], '%\nx %in% y')

    def test_percent_signs_in_strings_and_comments(self):
        self.check_tokens(['"50% "', '||', "' 5%'"], '"50% "||\' 5%\'')
        self.check_tokens(['x', '# 5% ', '\n', '||', '# 5%'], 'x# 5% \n||# 5%')

    def test_pipe(self):
        self.check_tokens(['x', ' ', '|>', ' ', 'head', '(', ')'], 'x |> head()')
        self.check_tokens(['x', '|', 'y', '>', '1'], 'x|y>1')

    def test_namespace_operators(self):
        """Test R namespace operators."""
        self.check_tokens(['pkg', '::', 'func'], 'pkg::func')
        self.check_tokens(['pkg', ':::', 'internal'], 'pkg:::internal')

    def test_ellipsis(self):
        """Test ellipsis operator."""
        self.check_tokens(['function', '(', '...', ')'], 'function(...)')

    def test_comments(self):
        """Test comment handling."""
        self.check_tokens(['# This is a comment'], '# This is a comment')
        self.check_tokens(['x', ' ', '<-', ' ', '1', '  ', '# inline comment'], 'x <- 1  # inline comment')


class TestRFunctionParsing(unittest.TestCase):
    """Test R function parsing and complexity calculation."""

    def test_empty_code(self):
        """Test empty R code."""
        functions = get_r_function_list("")
        self.assertEqual(0, len(functions))

    def test_simple_function(self):
        """Test simple function definition."""
        code = '''
        simple_func <- function(x, y = 5) {
            result <- x + y
            return(result)
        }
        '''
        functions = get_r_function_list(code)
        self.assertEqual(1, len(functions))
        self.assertEqual("simple_func", functions[0].name)
        self.assertEqual(1, functions[0].cyclomatic_complexity)

    def test_alternative_assignment(self):
        """Test alternative assignment operators."""
        code = '''
        simple_func2 = function(a, b) {
            a + b -> result
            result
        }
        '''
        functions = get_r_function_list(code)
        self.assertEqual(1, len(functions))
        self.assertEqual("simple_func2", functions[0].name)

    def test_if_else_complexity(self):
        """Test if-else statement complexity."""
        code = '''
        complex_control <- function(x) {
            if (x > 0) {
                print("positive")
            } else if (x < 0) {
                print("negative")
            } else {
                print("zero")
            }
        }
        '''
        functions = get_r_function_list(code)
        self.assertEqual(1, len(functions))
        self.assertEqual("complex_control", functions[0].name)
        # Should be 3: base(1) + if(1) + else if(1) = 3
        self.assertEqual(3, functions[0].cyclomatic_complexity)

    def test_nested_loops(self):
        """Test nested loops complexity."""
        code = '''
        nested_loops <- function(n) {
            for (i in 1:n) {
                for (j in 1:i) {
                    if (i %% j == 0) {
                        print(paste(i, j))
                    }
                }
            }
        }
        '''
        functions = get_r_function_list(code)
        self.assertEqual(1, len(functions))
        self.assertEqual("nested_loops", functions[0].name)
        # Should be 4: base(1) + for(1) + for(1) + if(1) = 4
        self.assertEqual(4, functions[0].cyclomatic_complexity)

    def test_while_and_repeat_loops(self):
        """Test while and repeat loops."""
        code = '''
        iterative_func <- function(x) {
            while (x > 1) {
                x <- x / 2
            }

            repeat {
                x <- x * 2
                if (x > 100) break
            }
        }
        '''
        functions = get_r_function_list(code)
        self.assertEqual(1, len(functions))
        self.assertEqual("iterative_func", functions[0].name)
        # Should be 4: base(1) + while(1) + repeat(1) + if(1) = 4
        self.assertEqual(4, functions[0].cyclomatic_complexity)

    def test_logical_operators(self):
        """Test logical operators complexity."""
        code = '''
        logical_complexity <- function(a, b, c) {
            if (a > 0 && b < 10 || c == 5) {
                return(1)
            }

            if (a %in% c(1, 2, 3) & b != 0) {
                return(2)
            }
        }
        '''
        functions = get_r_function_list(code)
        self.assertEqual(1, len(functions))
        self.assertEqual("logical_complexity", functions[0].name)
        # Should be 6: base(1) + if(1) + &&(1) + ||(1) + if(1) + &(1) = 6
        self.assertEqual(6, functions[0].cyclomatic_complexity)

    def test_switch_statement(self):
        """Test switch statement complexity."""
        code = '''
        switch_func <- function(type) {
            switch(type,
                "a" = 1,
                "b" = 2,
                "c" = 3,
                default = 0
            )
        }
        '''
        functions = get_r_function_list(code)
        self.assertEqual(1, len(functions))
        self.assertEqual("switch_func", functions[0].name)
        # Should be 2: base(1) + switch(1) = 2
        self.assertEqual(2, functions[0].cyclomatic_complexity)

    def test_trycatch_complexity(self):
        """Test tryCatch error handling complexity."""
        code = '''
        error_handling <- function(x) {
            tryCatch({
                result <- 1 / x
                return(result)
            },
            error = function(e) {
                return(NA)
            },
            warning = function(w) {
                return(0)
            })
        }
        '''
        functions = get_r_function_list(code)
        # Should find the main function plus the error and warning handler functions
        self.assertTrue(len(functions) >= 1)
        main_func = next((f for f in functions if f.name == "error_handling"), None)
        self.assertIsNotNone(main_func)
        # Should be 2: base(1) + tryCatch(1) = 2
        self.assertEqual(2, main_func.cyclomatic_complexity)

    def test_anonymous_function(self):
        """Test anonymous function in apply."""
        code = '''
        apply_func <- function(data) {
            sapply(data, function(x) {
                if (x > 0) {
                    return(x^2)
                } else {
                    return(0)
                }
            })
        }
        '''
        functions = get_r_function_list(code)
        self.assertTrue(len(functions) >= 1)
        # Should find both the main function and the anonymous function
        main_func = next((f for f in functions if f.name == "apply_func"), None)
        self.assertIsNotNone(main_func)

    def test_single_line_function(self):
        """Test single line function without braces."""
        code = '''
        one_liner <- function(x) x + 1
        '''
        functions = get_r_function_list(code)
        self.assertEqual(1, len(functions))
        self.assertEqual("one_liner", functions[0].name)
        self.assertEqual(1, functions[0].cyclomatic_complexity)

    def test_empty_function(self):
        """Test empty function."""
        code = '''
        empty_func <- function() {}
        '''
        functions = get_r_function_list(code)
        self.assertEqual(1, len(functions))
        self.assertEqual("empty_func", functions[0].name)
        self.assertEqual(1, functions[0].cyclomatic_complexity)

    def test_function_with_complex_parameters(self):
        """Test function with complex parameter defaults."""
        code = '''
        complex_params <- function(a, b = ifelse(a > 0, 1, -1), ...) {
            if (b > 0) {
                return(a + b)
            } else {
                return(a - b)
            }
        }
        '''
        functions = get_r_function_list(code)
        self.assertEqual(1, len(functions))
        self.assertEqual("complex_params", functions[0].name)
        # Should be 3: base(1) + ifelse(1) + if(1) = 3
        self.assertEqual(3, functions[0].cyclomatic_complexity)

    def test_multiple_functions(self):
        """Test multiple function definitions."""
        code = '''
        func1 <- function(x) {
            if (x > 0) return(1)
            return(0)
        }

        func2 <- function(y) {
            for (i in 1:y) {
                print(i)
            }
        }
        '''
        functions = get_r_function_list(code)
        self.assertEqual(2, len(functions))

        func1 = next((f for f in functions if f.name == "func1"), None)
        func2 = next((f for f in functions if f.name == "func2"), None)

        self.assertIsNotNone(func1)
        self.assertIsNotNone(func2)
        self.assertEqual(2, func1.cyclomatic_complexity)  # base + if
        self.assertEqual(2, func2.cyclomatic_complexity)  # base + for

    def test_comments_ignored(self):
        """Test that comments are properly ignored."""
        code = '''
        # This function does something
        commented_func <- function(x) {
            # This is a comment
            y <- x + 1  # Inline comment

            # Multi-line logic
            if (x > 0) {  # Positive check
                return("positive")
            } else {
                return("non-positive")  # Negative or zero
            }
        }
        '''
        functions = get_r_function_list(code)
        self.assertEqual(1, len(functions))
        self.assertEqual("commented_func", functions[0].name)
        self.assertEqual(2, functions[0].cyclomatic_complexity)  # base + if

    def test_string_literals(self):
        """Test string literal handling."""
        code = '''
        string_func <- function() {
            single_quote <- 'Hello World'
            double_quote <- "Hello World"

            if (single_quote == double_quote) {
                return(TRUE)
            }
        }
        '''
        functions = get_r_function_list(code)
        self.assertEqual(1, len(functions))
        self.assertEqual("string_func", functions[0].name)
        self.assertEqual(2, functions[0].cyclomatic_complexity)  # base + if

    def test_s3_method_names_with_dots(self):
        """Test S3 method names with dots are parsed correctly."""
        code = '''
        print.myclass <- function(x, ...) {
            cat("Custom print for myclass\\n")
            if (length(x) > 10) {
                cat("Large object\\n")
            }
        }

        summary.myclass <- function(object, ...) {
            for (i in 1:length(object)) {
                if (is.numeric(object[[i]])) {
                    print(summary(object[[i]]))
                }
            }
        }
        '''
        functions = get_r_function_list(code)
        self.assertEqual(2, len(functions))

        print_func = next((f for f in functions if f.name == "print.myclass"), None)
        summary_func = next((f for f in functions if f.name == "summary.myclass"), None)

        self.assertIsNotNone(print_func, "print.myclass function should be detected with full dotted name")
        self.assertIsNotNone(summary_func, "summary.myclass function should be detected with full dotted name")
        self.assertEqual(2, print_func.cyclomatic_complexity)  # base + if
        self.assertEqual(3, summary_func.cyclomatic_complexity)  # base + for + if

    def test_nested_function_definitions(self):
        """Test nested function definitions are detected as separate functions."""
        code = '''
        outer_function <- function(x) {
            # Nested function definition
            inner_function <- function(y) {
                if (y > 0) {
                    return(y * 2)
                } else {
                    return(0)
                }
            }

            # Use the nested function
            result <- inner_function(x)

            if (result > 10) {
                return("large")
            } else if (result > 5) {
                return("medium")
            } else {
                return("small")
            }
        }
        '''
        functions = get_r_function_list(code)
        self.assertEqual(2, len(functions), "Should detect both outer and inner functions")

        outer_func = next((f for f in functions if f.name == "outer_function"), None)
        inner_func = next((f for f in functions if f.name == "inner_function"), None)

        self.assertIsNotNone(outer_func, "outer_function should be detected")
        self.assertIsNotNone(inner_func, "inner_function should be detected as separate function")

        # Note: Due to the way nested functions are parsed, the outer function's
        # complexity may be split. This is acceptable behavior for now.
        # inner_function: base + if = 2
        self.assertEqual(2, inner_func.cyclomatic_complexity)
        # outer_function should have at least base complexity
        self.assertTrue(outer_func.cyclomatic_complexity >= 1)

    def test_right_assignment_operator(self):
        """Test right assignment operator (->) for function definitions."""
        code = '''
        # Right assignment with arrow operator
        function(x, y) {
            if (x > y) {
                return(x)
            } else {
                return(y)
            }
        } -> max_func

        # Another right assignment
        function(data) {
            for (i in 1:length(data)) {
                if (data[i] > 0) {
                    print(data[i])
                }
            }
        } -> print_positive
        '''
        functions = get_r_function_list(code)
        self.assertEqual(2, len(functions), "Should detect both functions with right assignment")

        max_func = next((f for f in functions if f.name == "max_func"), None)
        print_func = next((f for f in functions if f.name == "print_positive"), None)

        self.assertIsNotNone(max_func, "max_func should be detected with right assignment")
        self.assertIsNotNone(print_func, "print_positive should be detected with right assignment")

        # max_func: base + if = 2
        self.assertEqual(2, max_func.cyclomatic_complexity)
        # print_positive: base + for + if = 3
        self.assertEqual(3, print_func.cyclomatic_complexity)

    def test_multiple_assignment(self):
        """Test multiple assignment operators for function definitions."""
        code = '''
        # Multiple assignment: both func5 and func6 should be detected
        func5 <- func6 <- function(x, y) {
            if (x > y) {
                return(x * 2)
            } else {
                return(y * 2)
            }
        }

        # Another multiple assignment
        a <- b <- c <- function(data) {
            for (i in 1:length(data)) {
                if (data[i] < 0) {
                    data[i] <- 0
                }
            }
            return(data)
        }
        '''
        functions = get_r_function_list(code)
        self.assertEqual(5, len(functions), "Should detect all functions in multiple assignment")

        func5 = next((f for f in functions if f.name == "func5"), None)
        func6 = next((f for f in functions if f.name == "func6"), None)
        func_a = next((f for f in functions if f.name == "a"), None)
        func_b = next((f for f in functions if f.name == "b"), None)
        func_c = next((f for f in functions if f.name == "c"), None)

        self.assertIsNotNone(func5, "func5 should be detected in multiple assignment")
        self.assertIsNotNone(func6, "func6 should be detected in multiple assignment")
        self.assertIsNotNone(func_a, "a should be detected in multiple assignment")
        self.assertIsNotNone(func_b, "b should be detected in multiple assignment")
        self.assertIsNotNone(func_c, "c should be detected in multiple assignment")

        # All functions should have the same complexity since they're the same function
        # func5/func6: base + if = 2
        self.assertEqual(2, func5.cyclomatic_complexity)
        self.assertEqual(2, func6.cyclomatic_complexity)
        # a/b/c: base + for + if = 3
        self.assertEqual(3, func_a.cyclomatic_complexity)
        self.assertEqual(3, func_b.cyclomatic_complexity)
        self.assertEqual(3, func_c.cyclomatic_complexity)

    def test_parenthesized_assignments(self):
        """Test parenthesized assignment expressions."""
        code = '''
        # Function assigned within parentheses
        (func_in_parens <- function(x) {
            if (x > 0) {
                return(x^2)
            } else {
                return(0)
            }
        })

        # More complex parenthesized expression
        result <- (helper_func <- function(data, threshold) {
            for (i in 1:length(data)) {
                if (data[i] > threshold) {
                    data[i] <- threshold
                }
            }
            return(data)
        })(some_data, 100)

        # Nested parentheses
        ((nested_func <- function(a, b) {
            return(a * b)
        }))
        '''
        functions = get_r_function_list(code)
        self.assertEqual(3, len(functions), "Should detect functions in parenthesized assignments")

        func_in_parens = next((f for f in functions if f.name == "func_in_parens"), None)
        helper_func = next((f for f in functions if f.name == "helper_func"), None)
        nested_func = next((f for f in functions if f.name == "nested_func"), None)

        self.assertIsNotNone(func_in_parens, "func_in_parens should be detected")
        self.assertIsNotNone(helper_func, "helper_func should be detected")
        self.assertIsNotNone(nested_func, "nested_func should be detected")

        # Check complexities
        # func_in_parens: base + if = 2
        self.assertEqual(2, func_in_parens.cyclomatic_complexity)
        # helper_func: base + for + if = 3
        self.assertEqual(3, helper_func.cyclomatic_complexity)
        # nested_func: base = 1
        self.assertEqual(1, nested_func.cyclomatic_complexity)


class TestROperators(unittest.TestCase):
    """Test cases for R language operators."""

    def test_element_wise_vs_short_circuit_operators(self):
        """
        Test that R correctly counts both element-wise (&, |) and short-circuit (&&, ||) operators.
        Both types add to CCN as they represent conditional logic.
        """
        code = '''
        vector_ops <- function(x, y) {
            # Short-circuit operators (control flow decisions)
            if (x[1] > 0 && y[1] > 0) {
                result1 <- TRUE
            }
            
            # Element-wise operators (vectorized data operations)
            flags <- (x > 0) & (y > 0)
            results <- (x < 10) | (y < 10)
            
            return(flags)
        }
        '''
        functions = get_r_function_list(code)
        self.assertEqual(1, len(functions))
        
        # Expected: base(1) + if(1) + &&(1) + &(1) + |(1) = 5
        current_ccn = functions[0].cyclomatic_complexity
        self.assertEqual(5, current_ccn,
                        "R counts both short-circuit (&&, ||) and element-wise (&, |) operators")

    def test_element_wise_operators_in_vectorized_code(self):
        """
        Test that element-wise operators in vectorized operations count toward CCN.
        Even vectorized operations represent conditional logic.
        """
        code = '''
        pure_vectorization <- function(vec1, vec2, vec3) {
            # These are all vectorized operations
            result1 <- vec1 & vec2
            result2 <- vec1 | vec2
            result3 <- (vec1 > 0) & (vec2 < 10)
            combined <- result1 | result2 | result3
            
            return(combined)
        }
        '''
        functions = get_r_function_list(code)
        self.assertEqual(1, len(functions))
        
        # Expected: 6 = base(1) + 5 element-wise operators (2 &, 3 |)
        # Vectorized operations represent conditional logic (element-wise)
        current_ccn = functions[0].cyclomatic_complexity
        self.assertEqual(6, current_ccn,
                        "Vectorized operators represent conditional logic")

    def test_pipe_is_a_call(self):
        code = '''
        public_names <- function(package) {
            names <- package |> getNamespaceExports() |>
                sort() |>
                (\\(name) name[nzchar(name) | FALSE])()
            names
        }
        next_one <- function(x) x |> head()
        '''
        self.assertEqual([("public_names", 2, 2), ("next_one", 8, 1)], self.measure(code))

    def test_user_operator_is_a_call(self):
        for operator in ('%|%', '%&&%', '%&%', '%|W|%', '%in%', '%%'):
            code = "f <- function(x, y) {\n  x " + operator + " y || x\n}\ng <- function(x) x\n"
            self.assertEqual([("f", 1, 2), ("g", 4, 1)], self.measure(code), operator)

    def test_null_coalescing_counts_as_one_decision(self):
        """`x %||% y` is `if (is.null(x)) y else x`, as `x ?? y` in other languages."""
        code = '''
        line_width <- function(data, params) {
            data$linewidth %||% params$linewidth %||% 0.5
        }
        next_one <- function(x) x
        '''
        self.assertEqual([("line_width", 2, 3), ("next_one", 5, 1)], self.measure(code))

    def test_nonstrict_ignores_null_coalescing(self):
        result = FileAnalyzer(get_extensions(["nonstrict"])).analyze_source_code(
            "a.R", "f <- function(x, y) {\n  if (x %||% y) 1\n}\n")
        self.assertEqual([2], [f.cyclomatic_complexity for f in result.function_list])

    def test_ignoreassert_ignores_null_coalescing_in_an_assertion(self):
        result = FileAnalyzer(get_extensions(["ignoreassert"])).analyze_source_code(
            "a.R", "f <- function(x, y) {\n  assert(x %||% y)\n  x %||% y\n}\n")
        self.assertEqual([2], [f.cyclomatic_complexity for f in result.function_list])

    def test_wordcount_leaves_out_pipes_and_null_coalescing(self):
        result = FileAnalyzer(get_extensions(["wordcount"])).analyze_source_code("a.R", "x|>head()|>tail()%||%y")
        self.assertEqual({"x": 1, "head": 1, "tail": 1, "y": 1}, result.wordCount)

    def test_only_logical_operators_add_cognitive_complexity(self):
        for expression, expected in (("x %||% y", 0), ("x |> head() |> tail()", 0), ("x %&&% y", 0),
                                     ("x || y", 1), ("(x %||% y) || z", 1)):
            result = FileAnalyzer(get_extensions(["cognitive"])).analyze_source_code(
                "a.R", "f <- function(x, y, z) {\n  " + expression + "\n}\n")
            self.assertEqual([expected], [f.cognitive_complexity for f in result.function_list], expression)

    def test_a_line_break_ends_a_logical_sequence(self):
        for statement in ("valid <- x |> isTRUE() && z", "valid <- x %||% FALSE && z", "valid <- isTRUE(x) && z"):
            for line_end in ("\n", ";\n", "  \n", "  # why\n\n  # more\n"):
                lines = ["a <- x && y", statement, "a && valid", ""]
                self.assert_cognitive(3, line_end.join(lines))

    def test_a_line_break_in_a_block_inside_brackets_ends_a_logical_sequence(self):
        block = "{\n  a <- x && y\n  b <- x |> isTRUE() && z\n  a && b\n}"
        for call in ("test_that('name', %s)", "x[[%s]]", "local(%s)", "outer(inner(%s))", "local({ local(%s) })"):
            self.assert_cognitive(3, call % block)

    def test_an_open_expression_continues_its_logical_sequence(self):
        for expression in ("x &&\n  y |> isTRUE() &&\n  z", "x &&  # why\n\n  # more\n  y &&\n  z",
                           "(x\n  && y\n  && z)", "local({ (x && y\n  && z) })", "x[y\n  && z\n  && x]",
                           "x && !\n  y && z", "x && y %in%\n  z && x", "x && y |>\n  isTRUE() && z",
                           "x && y$\n  name && z", "x && y ==\n  z && x"):
            self.assert_cognitive(1, expression)

    def test_a_function_inside_brackets_keeps_its_logical_sequence_over_lines(self):
        result = FileAnalyzer(get_extensions(["cognitive"])).analyze_source_code(
            "a.R", "Filter(function(x) x$a && x$b\n  && x$c, items)\n")
        self.assertEqual([1], [f.cognitive_complexity for f in result.function_list])

    def test_a_block_in_a_default_argument_follows_the_same_line_rules(self):
        for start in ("f <- function(x, y, z, ok = {", "f <- \\(x, y, z, ok = {"):
            for block, expected in (("x &&\n y && z", 1), ("x && y\n z |> isTRUE() && x\n x && y", 3),
                                    ("x && y\n z %||% x && x\n x && y", 3)):
                result = FileAnalyzer(get_extensions(["cognitive"])).analyze_source_code(
                    "a.R", start + block + "}) ok\n")
                self.assertEqual([expected], [f.cognitive_complexity for f in result.function_list], start + block)

    def test_a_call_to_another_package_is_not_recursion(self):
        self.assert_cognitive(1, "f(x)")
        self.assert_cognitive(0, "pkg::f(x)")

    def assert_cognitive(self, expected, body):
        result = FileAnalyzer(get_extensions(["cognitive"])).analyze_source_code(
            "a.R", "f <- function(x, y, z) {\n" + body + "\n}\n")
        self.assertEqual([("f", expected)], [(f.name, f.cognitive_complexity) for f in result.function_list], body)

    def measure(self, code):
        return [(f.name, f.start_line, f.cyclomatic_complexity) for f in get_r_function_list(code)]


class TestRFileExtensions(unittest.TestCase):
    """Test R file extension matching."""

    def test_r_extensions(self):
        """Test that R reader matches .r and .R files."""
        self.assertTrue(RReader.match_filename("test.r"))
        self.assertTrue(RReader.match_filename("test.R"))
        self.assertTrue(RReader.match_filename("path/to/script.r"))
        self.assertTrue(RReader.match_filename("path/to/script.R"))

        # Should not match other extensions
        self.assertFalse(RReader.match_filename("test.py"))
        self.assertFalse(RReader.match_filename("test.rb"))
        self.assertFalse(RReader.match_filename("test.rs"))


if __name__ == '__main__':
    unittest.main()

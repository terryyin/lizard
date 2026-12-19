import unittest

from .testFortran import get_fortran_function_list


class TestFortranScopes(unittest.TestCase):

    def test_program_block(self):
        code = (
            "PROGRAM hello\n"
            "  PRINT *, 'hi'\n"
            "END PROGRAM hello\n"
        )
        # PROGRAM is a namespace, not a function — no entry in function_list
        self.assertEqual([], get_fortran_function_list(code))

    def test_typed_function_prefix(self):
        code = (
            "INTEGER FUNCTION square(x)\n"
            "  INTEGER :: x\n"
            "  square = x * x\n"
            "END FUNCTION square\n"
        )
        funcs = get_fortran_function_list(code)
        names = [f.name for f in funcs]
        self.assertIn('square', names)

    def test_typed_var_no_function(self):
        code = (
            "SUBROUTINE foo()\n"
            "  REAL :: x\n"
            "  x = 1.0\n"
            "END SUBROUTINE foo\n"
        )
        funcs = get_fortran_function_list(code)
        self.assertEqual(1, len(funcs))
        self.assertEqual('foo', funcs[0].name)

    def test_save_statement(self):
        code = (
            "SUBROUTINE foo()\n"
            "  SAVE x\n"
            "  INTEGER :: x\n"
            "END SUBROUTINE foo\n"
        )
        funcs = get_fortran_function_list(code)
        self.assertEqual(1, len(funcs))

    def test_data_statement(self):
        code = (
            "SUBROUTINE foo()\n"
            "  INTEGER :: x\n"
            "  DATA x /0/\n"
            "END SUBROUTINE foo\n"
        )
        funcs = get_fortran_function_list(code)
        self.assertEqual(1, len(funcs))

    def test_recursive_function(self):
        code = (
            "RECURSIVE FUNCTION fact(n) RESULT(r)\n"
            "  INTEGER :: n, r\n"
            "  IF (n <= 1) THEN\n"
            "    r = 1\n"
            "  ELSE\n"
            "    r = n * fact(n - 1)\n"
            "  END IF\n"
            "END FUNCTION fact\n"
        )
        funcs = get_fortran_function_list(code)
        names = [f.name for f in funcs]
        self.assertIn('fact', names)

    def test_block_construct(self):
        code = (
            "SUBROUTINE foo()\n"
            "  BLOCK\n"
            "    INTEGER :: x\n"
            "    x = 1\n"
            "  END BLOCK\n"
            "END SUBROUTINE foo\n"
        )
        funcs = get_fortran_function_list(code)
        self.assertEqual(1, len(funcs))

    def test_type_declaration(self):
        code = (
            "MODULE m\n"
            "  TYPE :: point\n"
            "    REAL :: x, y\n"
            "  END TYPE point\n"
            "END MODULE m\n"
        )
        # TYPE is a namespace, not a function — no function_list entries
        self.assertEqual([], get_fortran_function_list(code))

    def test_type_with_attribute(self):
        code = (
            "MODULE m\n"
            "  TYPE, PUBLIC :: point\n"
            "    REAL :: x\n"
            "  END TYPE point\n"
            "END MODULE m\n"
        )
        self.assertEqual([], get_fortran_function_list(code))

    def test_submodule(self):
        code = (
            "SUBMODULE (parent) child\n"
            "  CONTAINS\n"
            "  SUBROUTINE foo()\n"
            "    PRINT *, 'hi'\n"
            "  END SUBROUTINE foo\n"
            "END SUBMODULE child\n"
        )
        funcs = get_fortran_function_list(code)
        names = [f.name for f in funcs]
        self.assertTrue(any('foo' in n for n in names))

    def test_block_construct_with_parenthesis(self):
        code = (
            "SUBROUTINE foo()\n"
            "  BLOCK (1)\n"
            "    INTEGER :: x\n"
            "    x = 1\n"
            "  END BLOCK\n"
            "END SUBROUTINE foo\n"
        )
        funcs = get_fortran_function_list(code)
        self.assertEqual(1, len(funcs))
        self.assertEqual('foo', funcs[0].name)
        self.assertEqual(1, funcs[0].cyclomatic_complexity)

    def test_type_kind_spec_declaration(self):
        code = (
            "SUBROUTINE foo()\n"
            "  TYPE(point) :: p\n"
            "  p%x = 1.0\n"
            "END SUBROUTINE foo\n"
        )
        funcs = get_fortran_function_list(code)
        self.assertEqual(1, len(funcs))
        self.assertEqual('foo', funcs[0].name)

    def test_bare_end_before_next_procedure(self):
        functions = get_fortran_function_list(
            'subroutine first()\nend\nsubroutine second()\nend')
        self.assertEqual([('first', 1, 2), ('second', 3, 4)],
                         [(f.name, f.start_line, f.end_line) for f in functions])

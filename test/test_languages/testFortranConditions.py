import unittest

from lizard import FileAnalyzer, analyze_file, get_extensions
from .testFortran import get_fortran_function_list


class TestFortranConditions(unittest.TestCase):

    def test_if(self):
        result = get_fortran_function_list('''
        subroutine test
            if (a) call sub(a)
            if (b) then
                call sub(b)
            end if
        endsubroutine test
        ''')
        self.assertEqual(1, len(result))
        self.assertEqual(3, result[0].cyclomatic_complexity)

    def test_if_else(self):
        result = get_fortran_function_list('''
        subroutine test
            if (a) then
                call sub(a)
            else
                call sub(-a)
            end if
            if (b) then
                call sub(b)
            else  if (c) then
                call sub(c)
            end if
        endsubroutine test
        ''')
        self.assertEqual(1, len(result))
        self.assertEqual(4, result[0].cyclomatic_complexity)

    def test_complexity(self):
        result = get_fortran_function_list('''
        subroutine test
            if (a .AND. b) then
                do b = 1, 10
                    select case (b)
                    case (1)
                        do xxx
                            do xxx
                                call sub()
                            end do
                        enddo
                    case (2)
                        call sub()
                    endselect
                end do
            else if (a .OR. b) then
                sub()
            endif
        endsubroutine test
        ''')
        self.assertEqual(1, len(result))
        self.assertEqual(11, result[0].cyclomatic_complexity)

    def test_labeled_do(self):
        result = get_fortran_function_list('''
        subroutine test
            DIMENSION U(100)
            S = 0.0
            DO 1 J = 1, 100
                    S = S + U(J)
                    IF ( S .GE. 1000000 ) GO TO 2
        1   CONTINUE
            STOP
        2   CONTINUE
        endsubroutine test
        ''')
        self.assertEqual(1, len(result))
        self.assertEqual(3, result[0].cyclomatic_complexity)

    def test_macro_branched(self):
        result = get_fortran_function_list('''
        #ifdef TEST
            subroutine test
        #elif TEST2
            #ifndef TEST3
                subroutine test3
                end subroutine
            #elif TEST4
                subroutine test4
                end subroutine
            #endif
            subroutine test2
        #elif TEST5
            subroutine test5
        #else
            subroutine test6
        #endif
            end subroutine
        #if true
            subroutine test7
            end subroutine
        #endif
        ''')
        self.assertEqual(2, len(result))
        self.assertEqual('test', result[0].name)
        self.assertEqual('test7', result[1].name)

    def test_case_insensitive_tokens(self):
        '''Test that tokens are matched case-insensitively'''
        result = get_fortran_function_list('''
        subroutine test
            If (a) Then
                CALL sub(a)
            elseIF (b) THEN
                call SUB(b)
            END IF
        ENDsubroutine test
        ''')
        self.assertEqual(1, len(result))
        self.assertEqual('test', result[0].name)
        self.assertEqual(3, result[0].cyclomatic_complexity)

    def test_if_single_line(self):
        code = (
            "SUBROUTINE foo(x)\n"
            "  INTEGER :: x\n"
            "  IF (x > 0) x = x + 1\n"
            "END SUBROUTINE foo\n"
        )
        funcs = get_fortran_function_list(code)
        self.assertEqual(1, len(funcs))
        # Single-line IF should still bump CCN
        self.assertGreaterEqual(funcs[0].cyclomatic_complexity, 2)

    def test_fixed_form_comment_lines(self):
        code = (
            "      SUBROUTINE foo()\n"
            "C     IF (x) CALL foo()\n"
            "c     DO i=1,2\n"
            "*     END SUBROUTINE foo\n"
            "      END SUBROUTINE foo\n"
        )
        functions = analyze_file.analyze_source_code('a.f', code).function_list
        self.assertEqual([('foo', 1, 5)], [
            (f.name, f.cyclomatic_complexity, f.end_line) for f in functions])

    def test_fixed_form_quotes_in_comments_do_not_hide_procedures(self):
        code = (
            "      subroutine first\n"
            "* It's a comment\n"
            "      end\n"
            "      subroutine second\n"
            "C It's another comment\n"
            "      end\n"
        )
        functions = analyze_file.analyze_source_code('a.for', code).function_list
        self.assertEqual([('first', 3), ('second', 6)],
                         [(f.name, f.end_line) for f in functions])

    def test_keyword_names_keep_source_spelling(self):
        functions = get_fortran_function_list('subroutine CaSe(Do)\nend subroutine CaSe')
        self.assertEqual(['CaSe( Do )'], [f.long_name for f in functions])

    def test_if_identifier_not_keyword(self):
        code = (
            "SUBROUTINE foo()\n"
            "  INTEGER :: if\n"
            "  if = 1\n"
            "END SUBROUTINE foo\n"
        )
        funcs = get_fortran_function_list(code)
        self.assertEqual(1, len(funcs))
        self.assertEqual('foo', funcs[0].name)
        self.assertEqual(3, funcs[0].cyclomatic_complexity)

    def test_mixed_case_keywords_and_operators(self):
        code = """Subroutine Mixed(DoNe)
    Do i = 1, 3
        If (x > 1 .And. x < 5 .Or. DoNe) x = x + 1
    End Do
End Subroutine Mixed"""
        strict = get_fortran_function_list(code)
        analyzer = FileAnalyzer(get_extensions(['nonstrict']))
        nonstrict = analyzer.analyze_source_code('a.f90', code).function_list
        self.assertEqual([('Mixed', 5), ('Mixed', 3)],
                         [(f.name, f.cyclomatic_complexity) for f in strict + nonstrict])

    def test_free_form_case_in_first_column(self):
        code = """subroutine first(x)
select case (x)
case (1)
x = 2
CaSe (2)
x = 3
end select
end subroutine first"""
        for ext in ('f90', 'F95', 'f03', 'F08'):
            with self.subTest(ext=ext):
                funcs = analyze_file.analyze_source_code('a.' + ext, code).function_list
                self.assertEqual([4], [f.cyclomatic_complexity for f in funcs])

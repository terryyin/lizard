import textwrap
import unittest
from unittest.mock import patch

from lizard import FileAnalyzer, FileInfoBuilder, get_extensions, preprocessing
from lizard_languages import ScalaReader
from .scala_helpers import get_scala_function_list


def methods(source):
    return [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity)
            for f in get_scala_function_list(textwrap.dedent(source))]


class TestIndentedBodyAfterUsingClause(unittest.TestCase):
    """Only Scala 3 has a `(using Context)` clause, so the indentation of
    the body that follows is significant."""

    def test_scala3_primitive_lookup(self):
        # From compiler/src/dotty/tools/backend/ScalaPrimitives.scala in scala3.
        result = methods('''\
            def getPrimitive(fun: Tree)(using Context): Option[Int] =
              val sym = fun.symbol
              if sym == NoSymbol then
                // the only trees that do not have a symbol assigned are array.{update,select,length,clone}
                fun match
                  case Select(_, nme.primitive.arrayUpdate) => Some(UPDATE)
                  case Select(_, nme.primitive.arrayLength) => Some(LENGTH)
                  case Select(_, nme.primitive.arrayApply) => Some(APPLY)
                  case Select(_, nme.clone_) => None // but array.clone is NOT a primitive op
                  case Apply(s, _) => getPrimitive(s)
                  case _ => throw new AssertionError("Tried to get the primitive of an unknown function")
              else
                getPrimitive(sym)

            def next(x: Int) = x
            ''')

        self.assertEqual([('getPrimitive', 1, 13, 8), ('next', 15, 15, 1)], result)

    def test_forms_of_the_clause(self):
        for signature in (
                'def f(using Context): Int =',
                'def f(x: Int)(using ctx: Context, tree: Tree) =',
                'def f(x: Int)( /* scope */ using\n    Context\n  ): Int =',
                'def f(using Context)(x: Int): Int =',
                'def f(using (Int, String)): Int =',
                'def f(using `type`: Context): Int =',
                '@tailrec private def f(using Context): Int = // start'):
            with self.subTest(signature=signature):
                source = ('object A {\n  ' + signature + '\n    val x = 1\n    if x > 0 then 1 else 2\n'
                          '  def g(x: Int) = x\n}\n')
                last = 4 + signature.count('\n')

                self.assertEqual([('f', 2, last, 2), ('g', last + 1, last + 1, 1)], methods(source))

    def test_lines_inside_parentheses_need_no_indentation(self):
        for line in ('extension,', '; y <- ys', '@unchecked', 'private'):
            with self.subTest(line=line):
                self.assertEqual([('f', 1, 5, 2), ('g', 6, 6, 1)], methods(
                    'def f(using Context) =\n  val x = 1\n  call(x\n' + line +
                    '\n  , if x > 0 then 1 else 2)\ndef g(x: Int) = x\n'))

    def test_first_line_of_the_file_has_more_indentation(self):
        self.assertEqual([('f', 2, 4, 2), ('g', 5, 5, 1)], methods(
            '  type B = Int\ndef f(using Context) =\n  val x = 1\n  if x > 0 then 1 else 2\ndef g(x: Int) = x\n'))

    def test_case_class_above_the_method(self):
        for line in ('case class B(x: Int)', 'case object B'):
            with self.subTest(line=line):
                self.assertEqual([('f', 3, 5, 2), ('g', 6, 6, 1)], methods(
                    'object A {\n  ' + line + '\n  def f(using Context) =\n    val x = 1\n'
                    '    if x > 0 then 1 else 2\n  def g(x: Int) = x\n}\n'))

    def test_block_that_a_case_opens(self):
        # The `case` above the brace does not enclose the method.
        self.assertEqual([('f', 4, 6, 2)], methods(
            'object A {\n  val a = 1 match\n  case 1 => locally {\n  def f(using Context) =\n    val x = 1\n'
            '    if x > 0 then 1 else 2\n  }\n}\n'))

    def test_case_with_more_indentation_above_the_method(self):
        self.assertEqual([('f', 4, 6, 2)], methods(
            'object A {\n  val a = 1 match\n    case 1 => 2\n  def f(using Context) =\n    val x = 1\n'
            '    if x > 0 then 1 else 2\n}\n'))

    def test_comment_that_ends_above_the_first_code_of_the_body(self):
        self.assertEqual([('f', 1, 3, 2), ('g', 4, 4, 1)], methods(
            'def f(using Context) = /* scope\n  */ val x = 1\n  if x > 0 then 1 else 2\ndef g(x: Int) = x\n'))

    def test_selection_with_less_indentation_continues_the_body(self):
        self.assertEqual([('f', 1, 4, 2), ('g', 5, 5, 1)], methods('''\
            def f(using Context) =
                val x = List(1)
                x
              .map(y => if y > 0 then 1 else 2)
            def g(x: Int) = x
            '''))

    def test_code_below_the_body_is_outside_the_method(self):
        for line in ('val a = if b then 1 else 2', '{ if (b) print(1) }', 'while (b) print(1)',
                     'given Int = if b then 1 else 2'):
            with self.subTest(line=line):
                source = ('object A {\n  def f(using Context) =\n    val x = 1\n    x match\n'
                          '      case 1 => 2\n      case _ =>\n  ' + line + '\n  def g(x: Int) = x\n}\n')

                self.assertEqual([('f', 2, 6, 3), ('g', 8, 8, 1)], methods(source))

    def test_brace_below_the_body_closes_the_enclosing_scope(self):
        for indent in ('', '  ', '    ', '      '):
            with self.subTest(indent=indent):
                source = ('object A {\n  def f(using Context) =\n    val x = 1\n    x\n'
                          + indent + '}\nobject B { def g(x: Int) = x }\n')

                self.assertEqual([('f', 2, 4, 1), ('g', 6, 6, 1)], methods(source))

    def test_inner_method_still_ends_the_outer_one(self):
        self.assertEqual([('f', 1, 3, 2), ('g', 4, 4, 2), ('h', 6, 6, 1)], methods('''\
            def f(using Context) =
              val x = 1
              val y = if x > 0 then 1 else 2
              def g(z: Int) = if z > 0 then 1 else 2
              g(y)
            def h(x: Int) = x
            '''))


class TestEndMarkersInAnIndentedBody(unittest.TestCase):

    def test_end_marker_is_no_condition(self):
        for head, marker in (('if x > 0 then', 'end if'), ('if x > 0 then', 'end if // done'),
                             ('if x > 0 then', 'end /* the */ if /* done */'),
                             ('while (x > 0)', 'end while'), ('for (i <- List(x))', 'end for')):
            with self.subTest(marker=marker):
                self.assertEqual([('f', 1, 5, 2), ('g', 6, 6, 1)], methods(
                    'def f(using Context) =\n  val x = 1\n  ' + head + '\n    print(x)\n  ' + marker +
                    '\ndef g(x: Int) = x\n'))

    def test_end_as_a_name(self):
        for line in ('end && x', 'end && /* next */ x', 'end /* next */ && x', 'end\n  if x then 1 else 2',
                     'end\n  if\n    x then 1 else 2'):
            with self.subTest(line=line):
                last = 3 + line.count('\n')
                self.assertEqual([('f', 1, last, 2), ('g', last + 1, last + 1, 1)], methods(
                    'def f(using Context) =\n  val x = true\n  ' + line + '\ndef g(x: Int) = x\n'))

    def test_end_as_a_name_before_a_method_on_the_same_line(self):
        for line in ('end(); def g(y: Int) = if\n    (y > 0) 1 else 2', 'end = 1; def g(y: Int) = while\n    (y > 0) print(1)'):
            with self.subTest(line=line):
                self.assertEqual([('g', 2)], [(name, ccn) for name, _, _, ccn in methods(
                    'object A {\n  ' + line + '\n}\n')])

    def test_name_before_a_keyword_that_ends_the_line(self):
        analyzer = FileAnalyzer(get_extensions(['ns']))
        for lines in ('while\n    end do\n    print(1)\n', 'if x then\n    end else\n    1\n'):
            with self.subTest(lines=lines):
                source = 'def f(using Context) =\n  val x = true\n  ' + lines

                end, other = [[(f.cyclomatic_complexity, f.max_nested_structures) for f in
                               analyzer.analyze_source_code('a.scala', text).function_list]
                              for text in (source, source.replace('end', 'done'))]

                self.assertEqual(other, end)

    def test_guard_after_end_on_the_same_line(self):
        self.assertEqual([('f', 1, 5, 3), ('g', 6, 6, 1)], methods('''\
            def f(using Context) =
              val end = 2
              for i <- List(1, 2)
                  x =
                end if /* guard */ x > 0 yield x
            def g(x: Int) = x
            '''))


class TestDirectivesAroundAnIndentedBody(unittest.TestCase):

    BODY = 'def f(using Context) =\n  val x = 1\n  x\n'

    def names(self, source):
        return [method[0] for method in methods(source)]

    def test_directive_below_the_body_is_for_the_next_method(self):
        for comment in ('// #lizard forgives', '/* #lizard forgives */', '  // #lizard forgives\n// text'):
            with self.subTest(comment=comment):
                self.assertEqual(['f', 'h'], self.names(
                    self.BODY + comment + '\ndef g(x: Int) = x\ndef h(x: Int) = x\n'))

    def test_directive_above_an_inner_method(self):
        for method in ('def g(x: Int) = x', '@tailrec\n  def g(x: Int) = x'):
            with self.subTest(method=method):
                self.assertEqual(['f', 'h'], self.names(
                    self.BODY + '  // #lizard forgives\n  ' + method + '\n  g(x)\ndef h(x: Int) = x\n'))

    def test_directive_between_a_modifier_and_an_inner_method(self):
        for modifier in ('private', '@a', '@`a`'):
            with self.subTest(modifier=modifier):
                self.assertEqual(['f', 'h'], self.names(
                    self.BODY + '  ' + modifier + ' /* #lizard forgives */ def g(x: Int) = x\n  g(x)\ndef h(x: Int) = x\n'))

    def test_directive_above_a_method_with_an_inner_method_in_braces(self):
        self.assertEqual(['g', 'h'], self.names(
            '// #lizard forgives\n' + self.BODY + '  x.map { y => def g(x: Int) = x; g(y) }\ndef h(x: Int) = x\n'))

    def test_directive_inside_the_body(self):
        for body in ('  // #lizard forgives\n  val x = 1\n  x\n',
                     '  val x = 1 // #lizard forgives\n  x\n',
                     '  List(1)\n// #lizard forgives\n    .map(_ + 1)\n'):
            with self.subTest(body=body):
                self.assertEqual(['g'], self.names('def f(using Context) =\n' + body + 'def g(x: Int) = x\n'))

    def test_directive_after_a_semicolon_is_for_the_next_method(self):
        for end in (' ', '\n'):
            with self.subTest(end=end):
                self.assertEqual(['f', 'h'], self.names(
                    'def f(using Context) =\n  print(1); /* #lizard forgives */' + end +
                    'def g() = 0\ndef h(x: Int) = x\n'))

    def test_directive_after_a_loop_and_a_semicolon(self):
        for loop in ('while b do ()', 'for i <- List(1) do ()'):
            with self.subTest(loop=loop):
                self.assertEqual(['f', 'h'], self.names(
                    'def f(using Context) =\n  ' + loop + '\n  print(1); /* #lizard forgives */ def g() = 0\n'
                    '  g()\ndef h(x: Int) = x\n'))

    def test_other_comments_inside_the_body(self):
        for comment in ('// text', '/* text\n*/'):
            with self.subTest(comment=comment):
                last = 5 + comment.count('\n')
                self.assertEqual([('f', 1, last, 1), ('g', last + 1, last + 1, 1)], methods(
                    'def f(using Context) =\n  val x = 1\n  print(x)\n' + comment + '\n  x\ndef g(x: Int) = x\n'))

    def test_any_directive_below_the_clause_keeps_the_measurement(self):
        # A longer body could take a directive from the next method. So the
        # body ends after its first expression, also if there is no such risk.
        for line in ('// #lizard forgive global', '// see #lizard forgives'):
            with self.subTest(line=line):
                self.assertEqual([('f', 1, 2, 1), ('g', 6, 6, 1)], methods(
                    self.BODY + line + '\n  x\ndef g(x: Int) = x\n'))
        self.assertEqual(['f', 'h'], self.names(
            self.BODY + '  x // #lizard forgives\ndef g(x: Int) = x\ndef h(x: Int) = x\n'))

    def test_generated_code_below_the_body(self):
        for comment in ('// GENERATED CODE', '// #lizard forgives GENERATED CODE',
                        '// Code generated by a. DO NOT EDIT.'):
            with self.subTest(comment=comment):
                self.assertEqual([('f', 1, 2, 1)], methods(self.BODY + comment + '\ndef g(x: Int) = x\n'))


class TestLayoutsThatKeepTheirMeasurement(unittest.TestCase):

    def test_code_that_scala2_accepts(self):
        for clause in ('(x: Int)', '(using: Int)', '(x: Int, using: Int)', '(using$ctx: Int)', '(implicit c: Context)'):
            with self.subTest(clause=clause):
                self.assertEqual([('f', 2, 3, 1), ('g', 5, 5, 1)], methods(
                    'object A {\n  def f' + clause + ' =\n    print(1)\n    if (b) print(2)\n  def g(x: Int) = x\n}\n'))

    def test_body_without_more_indentation(self):
        for start in ('object A {\n  def f(using Context) =\n  1\n', 'object A { def f(using Context) =\n\n  1\n',
                      'object A {\n  type B\ndef f(using Context) =\n  1\n',
                      '  def f(using Context) =\n  1\n'):
            with self.subTest(start=start):
                last = start.count('\n')
                self.assertEqual([('f', last), ('g', last + 2)], [(f.name, f.end_line) for f in get_scala_function_list(
                    start + '  val y = if b then 1 else 2\n  def g(x: Int) = x\n}\n')])

    def test_body_whose_indentation_mixes_tabs_and_spaces(self):
        # Scala does not see the first body as deeper than its `def`. It sees
        # the second one so, but a simple check excludes both.
        for indent, more in (('  \t', '  '), ('  ', '\t')):
            with self.subTest(indent=indent, more=more):
                body = indent + more
                self.assertEqual([('f', 2, 3, 1)], methods(
                    'object A {\n' + indent + 'def f(using Int) =\n' + body + 'print(1)\n'
                    + body + 'if b then 1 else 2\n}\n'))

    def test_method_in_an_indented_scope(self):
        # The code around such a method can go on at any indentation, as the
        # `catch` of `try new Object:` does.
        for scope in ('object A:', 'val x = new Object:', 'val x = try new Object:', 'val x = List(new Object:',
                      'val x = if new Object:'):
            for line in ('    val y = ', '    catch case _ => ', '    , ', '    ) ++ List', '    then ', '.equals'):
                with self.subTest(scope=scope, line=line):
                    self.assertEqual([('f', 2, 3, 1), ('g', 6, 6, 1)], methods(
                        scope + '\n  def f(using Context) =\n    print(1)\n    1\n' + line +
                        '(if b then 1 else 2)\ndef g(x: Int) = x\n'))

    def test_method_inside_an_unfinished_expression(self):
        # Scala starts an indented scope in each of these, although the
        # method looks as if it were directly in the braces.
        for start in ('  val a = 1\nval x = List(new Object:\n  ',
                      'object A { val a = (\n    1)\n  val x = List(new Object:\n    ',
                      'object A { val x = List(new Object:\n    ',
                      'object A { val x = List(() =>\n    ',
                      'object A { val x = Some {\n      1\n    } ++ List(new Object:\n    ',
                      'object A {\n    val a = 1\n    val x = List(\n  new Object:\n    ',
                      'object A {\n  val x = List(3 match\n  case 1 => ',
                      'object A {\n  val x = List(3 match\n  case 2 => 2\n  case 1 => ',
                      'object A {\n  val s = s\"\"\"${\nList(new Object:\n  ',
                      'val s = s\"\"\"${\nList(new Object:\n'):
            with self.subTest(start=start):
                line = start.count('\n') + 1
                self.assertEqual([('f', line, line + 1, 1)], methods(
                    start + 'def f(using Context) =\n        1\n        , if b then 1 else 2)\n'))

    def test_comment_before_the_first_code_of_a_line(self):
        # Spaces between a comment and the code are no indentation.
        for blank in ('', '\n'):
            for start, end in (('object A {\n  val a = List(new Object:\n' + blank + '    /* x */  ',
                                '      1\n      , if b then 1 else 2)\n'),
                               ('object A {\n  ', blank + '  /* x */   print(1)\n   val y = if b then 1 else 2\n'),
                               ('object A {\n  ', blank + '    /* x\n*/   print(1)\n   val y = if b then 1 else 2\n'),
                               ('object A {\n  ', blank + '    /* x\n*/   print(1)\n    val y = if b then 1 else 2\n')):
                with self.subTest(blank=blank, start=start, end=end):
                    line = start.count('\n') + 1
                    last = line + end[:end.index('1')].count('\n') + 1

                    self.assertEqual([('f', line, last, 1)], methods(start + 'def f(using Context) =\n' + end + '}\n'))

    def test_semicolon_ends_the_body(self):
        self.assertEqual([('f', 1, 2, 1), ('g', 4, 4, 1)], methods('''\
            def f(using Context) =
              val x = 1; val y = 2
              if x > y then 1 else 2
            def g(x: Int) = x
            '''))

    def test_semicolon_at_a_line_start_is_outside_the_body(self):
        for body in ('  1\n', '  val x = 1\n  x\n'):
            for line in ('  ;', '    ;', ';', '  ; // text'):
                with self.subTest(body=body, line=line):
                    last = 1 + body.count('\n')
                    self.assertEqual([('f', 1, last, 1), ('g', last + 2, last + 2, 1)], methods(
                        'def f(using Context) =\n' + body + line + '\ndef g(x: Int) = x\n'))

    def test_statement_after_a_selection_with_less_indentation(self):
        self.assertEqual([('f', 2, 4, 1), ('g', 6, 6, 1)], methods('''\
            object A {
              def f(using Context) =
                List(1)
              .size
                if b then 1 else 2
              def g(x: Int) = x
            }
            '''))

    def test_block_after_a_selection_with_less_indentation(self):
        self.assertEqual([('f', 2, 5, 1), ('g', 7, 7, 1)], methods('''\
            object A {
              def f(using Context) =
                val x = List(1)
                x
              .size
            { (if b then 1 else 2) }
              def g(x: Int) = x
            }
            '''))

    def test_line_with_less_indentation_after_one_expression(self):
        self.assertEqual([('f', 2), ('g', 1)], [(name, ccn) for name, _, _, ccn in methods('''\
            object A {
              def f(using Context) =
                x match
                  case _ =>
              val y = List(1)
                ++ List(if b then 1 else 2)
              def g(x: Int) = x
            }
            ''')])

    def test_file_with_a_macro_quote_or_an_xml_literal(self):
        # The tokenizer can lose a brace of these.
        for value in ("'{ $x }", "'[Int]", "'{ 1 }; val c = 'c'", "'{\n  1 }\nval c = 'c'",
                      '<a>http://a.b</a>', '{ <br/> }', 'foo(<!-- a -->)', '<?a {?>', '<![CDATA[{]]>',
                      '''s"${g("a", '{ x })}"''', '''s"${<a>b</a>}"''', '''"//${'{ 1 }}''',
                      't\u0301"${\'{1}}" // \'', 't\u0301"${<a>}</a>}" // \'\ndef g() = 0'):
            with self.subTest(value=value):
                self.assertEqual(('f', 1, 2, 1), methods(
                    'def f(using Quotes) =\n  val x = 1\n  if x > 0 then 1 else 2\nval y = ' + value + '\n')[0])

    def test_string_that_the_tokenizer_reads_as_code(self):
        # A keyword or a name in backticks is no interpolator. The tokenizer
        # does not know an interpolator that ends in a combining mark.
        for value in ('return"${"', 'return"$" + "{"', 'a `b`"${"', 't\u0301"""${"""{"""}"""'):
            with self.subTest(value=value):
                self.assertEqual(('f', 1, 2, 1), methods(
                    'def f(using Int) =\n  val x = 1\n  ' + value + '\nval y = if b then 1 else 2\n')[0])

    def test_local_method_after_an_annotation_in_backticks(self):
        for annotation in ('@`a`', '@a.`b`', '@`a`\n '):
            with self.subTest(annotation=annotation):
                self.assertEqual([('h', 2), ('g', 1)], [(name, ccn) for name, _, _, ccn in methods(
                    'def f(using Int) =\n  val x = 1\n  ' + annotation
                    + ' def h() = if b then 1 else 2\n  h()\ndef g() = 0\n')][1:])

    def test_first_expression_with_an_unseen_local_method(self):
        # The reader takes this `def` for a name, so `h` would add all its
        # decisions to a longer `f`.
        self.assertEqual([('f', 1, 3, 2), ('g', 6, 6, 1)], methods('''\
            def f(using Int) =
              @`a` def h(x: Int) = x match
                case 1 => 2
                case 2 => 3
              h(1)
            def g() = 0
            '''))

    def test_line_that_scala_ends_elsewhere(self):
        # The tokenizer joins a backslash and the line break below it, and it
        # reads on after a comment that ends in a carriage return alone. A
        # form feed ends a line in Scala only.
        for line in ('\\\n', 'val a = { 1 //\r  }\n', 'val a = 1\f'):
            with self.subTest(line=line):
                self.assertEqual([('f', 1, 2, 1)], methods(
                    'def f(using Int) =\n  val x = 1\n  ' + line + 'val y = if b then 1 else 2\n'))

    def test_number_that_starts_with_a_dot_is_no_selection(self):
        self.assertEqual([('f', 2, 3, 1), ('g', 6, 6, 1)], methods('''\
            object A {
              def f(using Int) =
                val x = 1
                x
              .5 + (if b then 1 else 2)
              def g(x: Int) = x
            }
            '''))

    def test_comparisons_and_decimals_are_reliable(self):
        for value in ('1 < x', '1 <x', 'a[B <: C]', 'x <- y', '"{ <a>"', '1.5'):
            with self.subTest(value=value):
                self.assertEqual([('f', 1, 3, 2)], methods(
                    'def f(using Context) =\n  val x = 1\n  if x > 0 then 1 else 2\nval y = ' + value + '\n'))

    def test_any_apostrophe_tag_or_substitution_below_the_clause(self):
        # None of these hides a brace. A cheap check cannot tell, so the
        # body ends after its first expression.
        for value in ("'{'", "'['", "'\\''", "'\\u007b'",
                      "// don't '{ <a>\n", '"\'{ <a>"', "/* /* a */ don't '{ <a> */ 1", "`'{ <a>`",
                      '''s"'${x}' <a>"''', '''s"\\"'{ ${g("'{")} <a>"''', '''""""'{ <a>"""''', "if'a' == c then 1",
                      "c match { case'a' => 1 }",
                      't\u0301"${"don\'t"}"', '''s"${f('t)}"''', '1 // </a>', 's"${x}"'):
            with self.subTest(value=value):
                self.assertEqual([('f', 1, 2, 1)], methods(
                    'def f(using Context) =\n  val x = 1\n  if x > 0 then 1 else 2\nval y = ' + value + '\n'))

    def test_brace_that_the_tokenizer_invents_above_the_clause(self):
        # The indented scope then looks like a scope in braces.
        for value in ('return"$" + "{//"', "'{ 1 /* ' {// */ }", '<a>{{ // </a>'):
            with self.subTest(value=value):
                self.assertEqual(('f', 3, 4, 1), methods(
                    'val x = List(new Object:\n  def s = ' + value + '\n  def f(using Int) =\n    1\n'
                    '    , if b then 1 else 2)\n')[-1])

    def test_any_apostrophe_above_the_clause(self):
        # This hides no brace, but a cheap check cannot tell.
        for line in ("val y = '{ 1 }", "// don't", "'//'using'", "1'0 using '"):
            with self.subTest(line=line):
                self.assertEqual([('f', 2, 3, 1)], methods(
                    line + '\ndef f(using Context) =\n  val x = 1\n  if x > 0 then 1 else 2\n'))

    def test_option_that_turns_indentation_off(self):
        for option in ('-no-indent', '-noindent', '-old-syntax', '-source:3.0-migration'):
            with self.subTest(option=option):
                self.assertEqual([('f', 3, 4, 1)], methods(
                    '//> using options "' + option + '"\nobject A {\n  def f(using Int) =\n    println(1)\n'
                    '    if (true) println(2)\n}\n'))

    def test_extension_that_reads_the_tokens_first(self):
        def extension(tokens, _reader):
            yield from tokens
        source = 'def f(using Context) =\n  val x = 1\n  if x > 0 then 1 else 2\n'

        result = FileAnalyzer([extension] + get_extensions([])).analyze_source_code('a.scala', source)

        self.assertEqual([('f', 3, 2)], [
            (f.name, f.end_line, f.cyclomatic_complexity) for f in result.function_list])

    def test_brace_below_a_body_with_one_expression(self):
        self.assertEqual([('f', 1, 4, 1)], methods('def f(using Context) =\n    call\n  {\n    1 }\n'))


class TestDemandOfALongFile(unittest.TestCase):

    def analyze(self, source, reader=ScalaReader):
        """The methods, and how many tokens preprocess read for each token."""
        read, ahead = [], []

        def record(tokens, _reader):
            for token in tokens:
                read.append(token)
                yield token

        def compare(tokens, _reader):
            count = 0
            for token in tokens:
                ahead.append(len(read) - count)
                count = len(read)
                yield token

        with patch('lizard_core.file_analyzer.get_reader_for', return_value=reader):
            result = FileAnalyzer([record, preprocessing, compare] + get_extensions([])[1:]).analyze_source_code(
                'a.scala', source)
        return [(f.name, f.end_line, f.cyclomatic_complexity) for f in result.function_list], ahead

    def test_no_read_ahead(self):
        for lines, expected in (('  println(2)\n' * 1000, ('f', 1002, 2)),
                                ('  end ' + '/**/ ' * 1000 + 'if\n', ('f', 3, 2)),
                                ('  end if' + ' /**/' * 1000 + '\n', ('f', 3, 2)),
                                ('  for x <-\n    end if' + ' /**/' * 1000 + ' x > 0 yield x\n', ('f', 4, 4))):
            with self.subTest(lines=lines[:24]):
                functions, ahead = self.analyze('def f(using c: C) =\n  if a then b\n' + lines)

                self.assertEqual([expected], functions)
                self.assertLess(max(ahead), 5)

    def test_generated_code_after_an_end_marker(self):
        for comment in ('// GENERATED CODE', '/* GENERATED CODE */'):
            with self.subTest(comment=comment):
                source = 'def f(using c: C) =\n  if a then b\n  end if %s\n' % comment

                function, = FileAnalyzer(get_extensions([])).analyze_source_code('a.scala', source).function_list

                self.assertEqual((2, 13), (function.cyclomatic_complexity, function.token_count))

    def test_no_read_ahead_with_separate_spaces(self):
        class Reader(ScalaReader):
            @staticmethod
            def generate_tokens(source_code, addition='', token_class=None):
                return ScalaReader.generate_tokens(source_code, '| ' + addition, token_class)

        _, ahead = self.analyze('case' + ' ' * 1000 + 'class C(x: Int)\n', Reader)

        self.assertLess(ahead[0], 5)

    def test_no_read_ahead_when_an_extension_splits_spaces(self):
        read, ahead = [], []

        def split_spaces(tokens, _reader):
            for token in tokens:
                for part in token if token.isspace() else [token]:
                    read.append(part)
                    yield part

        def compare(tokens, _reader):
            for token in tokens:
                ahead.append(len(read))
                yield token

        FileAnalyzer([split_spaces, preprocessing, compare] + get_extensions([])[1:]).analyze_source_code(
            'a.scala', 'case' + ' ' * 1000 + 'class C(x: Int)\ndef f(using Int) =\n  1\n')

        self.assertLess(ahead[0], 5)

    def test_an_extension_can_split_the_indentation(self):
        def split_spaces(tokens, _reader):
            for token in tokens:
                yield from token if token.isspace() else [token]

        source = 'def f(using Int) =\n    List(1)\n  .size\n    val x = if true then 1 else 0\n'

        function, = FileAnalyzer([split_spaces] + get_extensions([])).analyze_source_code(
            'a.scala', source).function_list

        self.assertEqual((3, 1), (function.end_line, function.cyclomatic_complexity))

    def test_an_extension_can_change_the_comments_before_the_code(self):
        def strip_comments(tokens, _reader):
            for token in tokens:
                yield token.rstrip() if token.startswith('/') else token

        for comment in ('// License\n', '\n/* License */ // Text\n'):
            with self.subTest(comment=comment):
                source = comment + 'def f(using Int) =\n  val x = 1\n  if x > 0 then 1 else 2\n'

                function, = FileAnalyzer([strip_comments] + get_extensions([])).analyze_source_code(
                    'a.scala', source).function_list

                self.assertEqual((source.count('\n'), 2), (function.end_line, function.cyclomatic_complexity))

    def test_an_extension_can_preprocess_the_tokens_in_parts(self):
        def preprocess_parts(tokens, reader):
            tokens = iter(tokens)
            yield from reader.preprocess(iter([next(tokens), next(tokens)]))
            yield from reader.preprocess(tokens)

        source = ('object A {\n    val a = 1\n  val x = List(new Object:\n    def f(using Int) =\n        1\n'
                  '        , if b then 1 else 2)\n}\n')

        function, = FileAnalyzer([preprocess_parts] + get_extensions([])[1:]).analyze_source_code(
            'a.scala', source).function_list

        self.assertEqual((5, 1), (function.end_line, function.cyclomatic_complexity))

    def test_an_extension_can_drop_the_first_line_of_a_scope(self):
        def drop_modifiers(tokens, _reader):
            return (token for token in tokens if token not in ('@', 'inline'))

        source = ('object A {\n@inline\n  def f(using Int) =\n    val x = 1\n    if x > 0 then 1 else 2\n'
                  '  def g() = 0\n}\n')
        extensions = get_extensions([])
        extensions.insert(1, drop_modifiers)

        result = FileAnalyzer(extensions).analyze_source_code('a.scala', source)

        # The line of the modifier still encloses the method.
        self.assertEqual([('f', 3, 4, 1), ('g', 6, 6, 1)], [
            (f.name, f.start_line, f.end_line, f.cyclomatic_complexity) for f in result.function_list])

    def test_case_line_encloses_and_case_class_does_not(self):
        body = 'def f(using Int) =\n    val x = 1\n    if x > 0 then 1 else 2\n'
        for line, expected in (('case 1 =>', (4, 1)), ('case', (4, 1)),
                               ('case class C(x: Int)', (5, 2)), ('case   object C', (5, 2))):
            with self.subTest(line=line):
                self.assertEqual([('f', 3) + expected], methods('object A {\n  ' + line + '\n  ' + body + '}\n'))

    def test_mixed_indentation_is_kept_once(self):
        reader = ScalaReader(FileInfoBuilder('a.scala'))
        source = 'def f(using x: Int) =\n  1 +\n' + '    2 +\n  \t3 +\n  \t 4 +\n    5 +\n  \t6 +\n' * 1000

        for _ in reader.preprocess(reader.generate_tokens(source)):
            pass

        self.assertLess(len(reader.parallel_states[0].open_bodies.enclosing_lines), 6)


class TestUnfinishedIndentedBody(unittest.TestCase):

    def test_file_ends_inside_the_body(self):
        self.assertEqual([('f', 1, 3, 2)], methods('def f(using Context) =\n  val x = 1\n  if x > 0 then 1 else 2'))

    def test_unmatched_bracket_does_not_hide_the_next_method(self):
        for argument in ('x', '"x"'):
            with self.subTest(argument=argument):
                self.assertEqual([('f', 1, 3, 1), ('g', 4, 4, 1)], methods(
                    'def f(using Context) =\n  val x = 1\n  call(' + argument + '\ndef g(x: Int) = x\n'))

    def test_unclosed_brace_does_not_hide_the_method(self):
        body = 'def f(using Context) =\n    val x = 1\n    foo { x\n'
        for start, end in (('', ''), ('object A {\n  ', '  }\n'), ('', 'def g(x: Int) = x\n'), ('', 'def g(x: Int)')):
            for extensions in ([], ['outside']):
                with self.subTest(start=start, end=end, extensions=extensions):
                    result = FileAnalyzer(get_extensions(extensions)).analyze_source_code(
                        'a.scala', start + body + end)

                    self.assertIn('f', [method.name for method in result.function_list])

    def test_unclosed_brace_below_the_method_reports_the_global_scope_once(self):
        result = FileAnalyzer(get_extensions(['outside'])).analyze_source_code(
            'a.scala', 'def f(using Context) =\n  val x = 1\n  x\nobject A {\n')

        self.assertEqual(['f', '*global*'], [method.name for method in result.function_list])

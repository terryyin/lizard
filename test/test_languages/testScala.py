__author__ = 'David Baum'

import unittest
from lizard import analyze_file, FileAnalyzer, get_extensions
from lizard_core.file_info_builder import FileInfoBuilder
from lizard_languages.scala import ScalaReader


def get_scala_function_list(source_code):
    return analyze_file.analyze_source_code(
        "a.scala", source_code).function_list


class TestScala(unittest.TestCase):
    def test_source_written_dollar_method_name(self):
        source = '''object SnapshotMetadata {
  // From Apache Pekko's SnapshotProtocol.scala.
  def apply$default$3(): Long = 0L
  def `<init>$default$3`: Long = 0L
  def label(snapshot: String): String = s"${snapshot}"
}
'''

        functions = get_scala_function_list(source)

        self.assertEqual(
            [('apply$default$3', 3, 3, 0, []),
             ('label', 5, 5, 1, ['snapshot'])],
            [(f.name, f.start_line, f.end_line, f.parameter_count, f.parameters)
             for f in functions])

    def test_dollar_name_after_comment_keeps_the_token_count(self):
        source = "def /* bridge */\n  $read() = obj.value$1"

        functions = get_scala_function_list(source)

        self.assertEqual([('$read', 1, 2, 11)],
                         [(f.name, f.start_line, f.end_line, f.token_count)
                          for f in functions])

    def test_keywords_in_dollar_names_do_not_count_as_branches(self):
        for name in ('a$if', '$if', 'test$while', 'def$$if'):
            with self.subTest(name=name):
                source = f"object X {{ def {name}() = 0; def next() = 1 }}"
                analyzer = FileAnalyzer(get_extensions(['ND', 'NS', 'cognitive']))

                functions = analyzer.analyze_source_code('a.scala', source).function_list

                self.assertEqual(
                    [(name, 1, 0, 0, 0), ('next', 1, 0, 0, 0)],
                    [(f.name, f.cyclomatic_complexity, f.cognitive_complexity,
                      f.max_nesting_depth, f.max_nested_structures) for f in functions])

    def test_empty(self):
        functions = get_scala_function_list("")
        self.assertEqual(0, len(functions))

    def test_no_function(self):
        result = get_scala_function_list('''
            for {
                i <- 0 to 10
                if i % 2 == 0
                if i > 5
            }
                ''')
        self.assertEqual(0, len(result))
    def test_function(self):
        result = get_scala_function_list('''
            def foo() { }
                ''')
        self.assertEqual(1, len(result))
        self.assertEqual("foo", result[0].name)
        self.assertEqual(0, result[0].parameter_count)
        self.assertEqual(1, result[0].cyclomatic_complexity)

    def test_func_with_one_parameter(self):
        result = get_scala_function_list('''
            def main(args: Array[String]) { }
                ''')
        self.assertEqual(1, len(result))
        self.assertEqual("main", result[0].name)
        self.assertEqual(1, result[0].parameter_count)

    def test_func_with_two_parameters(self):
        result = get_scala_function_list('''
            def foo(array: Array[String], name: String) { }
                ''')
        self.assertEqual(1, len(result))
        self.assertEqual("foo", result[0].name)
        self.assertEqual(2, result[0].parameter_count)

    def test_multiline_default_keeps_its_parameter_name(self):
        functions = get_scala_function_list('''\
object Notices {
    def readNotice(locale: String, notice: String = """Service is unavailable.
Try again later."""): String = locale + notice
}
''')
        self.assertEqual(["locale", "notice"], functions[0].parameters)
        self.assertEqual(2, functions[0].parameter_count)

    def test_annotation_arguments_do_not_name_the_parameter(self):
        functions = get_scala_function_list('''\
object Notices {
    def read(@deprecated(message = """Use the new
API.""", since = "2") id: Long, locale: String)(using Ordering[Long]): Long = id
    def after(): Int = 0
}
''')
        self.assertEqual(
            [("read", ["id", "locale"], 3), ("after", [], 0)],
            [(f.name, f.parameters, f.parameter_count) for f in functions],
        )

    def test_function_with_complexity(self):
        result = get_scala_function_list('''
            def foo(query: String): Bool = {
                if(query.equalsIgnoreCase('foo')) {
                    println(true)
                } else {
                    println(false)
                }

                for {
                    i <- 0 to 10
                    if i % 2 == 0
                    if i > 5
                }
            }''')
        self.assertEqual(1, result[0].parameter_count)
        self.assertEqual(5, result[0].cyclomatic_complexity)

    def test_symbolic_declaration_names_do_not_count_as_decisions(self):
        result = get_scala_function_list('''
            object Checks {
              def explain(left: String): String = {
                extension (inline current: String) inline def &&(inline fallback: String): String =
                  if current == "" then fallback else current
                left && "fallback"
              }
              def /* custom operator */ ||(value: Int): Int = value
              def ready(left: Boolean, right: Boolean): Boolean = left && right || !right
            }
            ''')
        self.assertEqual([("&&", 2), ("explain", 2), ("||", 1), ("ready", 3)],
                         [(f.name, f.cyclomatic_complexity) for f in result])

    def test_foreach_and_break_count_only_at_call_sites(self):
        analyzer = FileAnalyzer(get_extensions(['ND', 'cognitive']))
        result = analyzer.analyze_source_code("steps.scala", '''
            final class Steps(step: Int) {
              def foreach(run: Int => Unit): Unit = run(step)
              def break(): Nothing = throw new InterruptedException()
              def visit(): Unit = foreach(println)
              def stop(): Unit = break()
            }
            ''').function_list
        self.assertEqual([('foreach', 0, 0), ('break', 0, 0),
                          ('visit', 1, 0), ('stop', 0, 1)],
                         [(f.name, f.max_nesting_depth, f.cognitive_complexity)
                          for f in result])

    def test_question_marks_do_not_count_as_conditions(self):
        analyzer = FileAnalyzer(get_extensions(['ND', 'cognitive']))
        result = analyzer.analyze_source_code("requests.scala", '''
            object Requests {
              final class Worker {
                def ?(message: String): String = message
              }
              def ask(worker: Worker, message: String): String = worker ? message
              def planned(): String = ???
              def size(items: List[?]): Int = items.size
            }
            ''').function_list
        self.assertEqual([('?', 1, 0, 0), ('ask', 1, 0, 0),
                          ('planned', 1, 0, 0), ('size', 1, 0, 0)],
                         [(f.name, f.cyclomatic_complexity,
                           f.max_nesting_depth, f.cognitive_complexity) for f in result])

    def test_preprocessing_streams_method_names(self):
        reader = ScalaReader(FileInfoBuilder("steps.scala"))
        seen = []

        def record(match):
            seen.append(match.group())
            return match.group()

        tokens = reader.generate_tokens("def /* step */ foreach(run: Int => Unit) = run(1)",
                                        token_class=record)
        result = reader.preprocess(tokens)
        self.assertEqual("def", next(result))
        self.assertEqual("/* step */", next(result))
        self.assertTrue(next(result).is_member_name)
        self.assertEqual("foreach", seen[-1])

    @staticmethod
    def _custom_reader_functions(source):
        class CustomReader(ScalaReader):
            @staticmethod
            def generate_tokens(source_code, addition='', token_class=None):
                return ScalaReader.generate_tokens(source_code, addition, token_class)

        analyzer = FileAnalyzer(get_extensions(['nd', 'cognitive']))
        reader = CustomReader(FileInfoBuilder("custom.scala"))
        tokens = reader.generate_tokens(source)
        for processor in analyzer.processors:
            tokens = processor(tokens, reader)
        list(reader(tokens, reader))
        return reader.context.fileinfo.function_list

    def test_custom_reader_keeps_the_branch_across_literal_lines(self):
        source = '''def label(ok: Boolean, b: Boolean, x: Int) = {
  if (ok) s"""a ${x}
 b""" + (if (b) "1" else "2") else "c"
}'''

        function, = self._custom_reader_functions(source)

        self.assertEqual(2, function.max_nesting_depth)
        self.assertEqual(5, function.cognitive_complexity)

    def test_for_generators_keep_the_loop_open_across_a_semicolon(self):
        source = """object Grid {
  def first(rows: Int, cols: Int): Int = {
    for (row <- 1 to rows; col <- 1 to cols) {
      if (row > 1) { if (col > 1) return col }
    }
    0
  }
  def after(): Int = 0
}
"""
        analyzer = FileAnalyzer(get_extensions(['nd']))

        functions = analyzer.analyze_source_code('Grid.scala', source).function_list

        self.assertEqual([('first', 3), ('after', 0)],
                         [(f.name, f.max_nesting_depth) for f in functions])

    def test_custom_reader_counts_the_xml_match_body_once(self):
        source = """def read(n: Any, ok: Boolean) = n match {
  case <a>{x}</a> => if (ok) 1 else 2
  case _ => 0
}"""

        function, = self._custom_reader_functions(source)

        self.assertEqual(2, function.max_nesting_depth)

    def test_interpolation_keeps_configured_states(self):
        reader = ScalaReader(FileInfoBuilder("states.scala"))
        seen = []

        class Observer:
            def __call__(self, token):
                seen.append(token)

            def statemachine_before_return(self):
                pass

        reader.parallel_states.append(Observer())
        source = 'def f(ok: Boolean) = s"${if (ok) 1 else 2}"'
        tokens = reader.generate_tokens(source)
        list(reader(reader.preprocess(tokens), reader))

        self.assertIn('if', seen)

    def test_preprocessing_preserves_positioned_tokens(self):
        class PositionedToken(str):
            def __new__(cls, match):
                token = super().__new__(cls, match.group())
                token.offset = match.start()
                return token

        source = "def ask(worker: Worker) = worker ? 42"
        reader = ScalaReader(FileInfoBuilder("requests.scala"))
        tokens = list(reader.generate_tokens(source, token_class=PositionedToken))
        positioned_question = next(token for token in tokens if token == '?')

        result = list(reader.preprocess(iter(tokens)))
        question = next(token for token in result if token == '?')

        self.assertIs(question, positioned_question)
        self.assertEqual(source.index('?'), question.offset)

        projection = reader.generate_tokens('A#B', token_class=PositionedToken)
        self.assertEqual([('A', 0), ('#', 1), ('B', 2)],
                         [(token, token.offset) for token in projection])

    def test_placeholder_is_the_body_of_an_if(self):
        analyzer = FileAnalyzer(get_extensions(['cognitive']))
        result = analyzer.analyze_source_code("guard.scala", '''
            object Guard {
              def check(requireSetup: Boolean, notify: Boolean): Unit = {
                if (requireSetup) ???
                if (notify) println("ready")
              }
            }
            ''').function_list
        self.assertEqual([('check', 3, 2)],
                         [(f.name, f.cyclomatic_complexity, f.cognitive_complexity) for f in result])

    def test_comments(self):
        result = get_scala_function_list('''
            object HelloWorld {
               /* This is my first java program.
                * This will print 'Hello World' as the output
                * This is an example of multi-line comments.
                */
               def main(args: Array[String]) {
                  // Prints Hello World
                  // This is also an example of single line comment.
                  var a = 1
                  var b = 1
                  if(a == b) {
                      println("Hello, world!")
                  }
               }
            }
            ''')
        self.assertEqual(1, result[0].parameter_count)
        self.assertEqual(2, result[0].cyclomatic_complexity)
        self.assertEqual(1, result[0].parameter_count)

    def test_unclosed_nested_comment_keeps_following_methods(self):
        source = '''object Files {
  /** Reads dir/*.scala files. */
  def read() = 1
  def limit(n: Int) = if (n > 0) n else 0
}'''

        functions = get_scala_function_list(source)

        self.assertEqual([('read', 3, 1), ('limit', 4, 2)],
                         [(f.name, f.start_line, f.cyclomatic_complexity) for f in functions])

    def test_custom_pattern_keeps_the_same_comment_boundaries_as_a_callback(self):
        source = '/* outer /* inner */ rest */ @@'
        addition = r'|@@'

        tokens = ScalaReader.generate_tokens(source, addition)
        matches = ScalaReader.generate_tokens(source, addition, lambda match: match[0])

        self.assertEqual(list(matches), list(tokens))

    def test_join_hint_doc_keeps_following_methods(self):
        source = '''object ResolveHints {
  /**
   * Query examples adapted from Apache Spark's ResolveHints.scala.
   * In a query `SELECT /*+ BROADCAST(t) */ * FROM db1.t JOIN t`,
   * In a query `SELECT /*+ BROADCAST(default.t) */ * FROM default.t JOIN t`,
   * def exampleOnly(): Int = 0
   */
  def matchedIdentifier(identInHint: String, identInQuery: String): Boolean = {
    identInQuery.endsWith(identInHint)
  }
  def commentText(): String = "/*"
}
'''

        functions = get_scala_function_list(source)

        self.assertEqual(
            [('matchedIdentifier', 8, 10, 2, ['identInHint', 'identInQuery']),
             ('commentText', 11, 11, 0, [])],
            [(f.name, f.start_line, f.end_line, f.parameter_count, f.parameters)
             for f in functions])

    def test_field(self):
        result = get_scala_function_list('''
            class A {
                def id = column[Long]("id", O.PrimaryKey, O.AutoInc)
                def list(): Future[Seq[Person]] = db.run {
                  people.result
                }
            }
            ''')
        self.assertEqual(1, len(result))
        self.assertEqual('list', result[0].name)

    def test_oneliner(self):
        result = get_scala_function_list('''
                def list(): Future[Seq[Person]] = a && b
                def list1(): Future[Seq[Person]] = a && b
            ''')
        self.assertEqual(2, len(result))
        self.assertEqual('list', result[0].name)
        self.assertEqual(2, result[0].cyclomatic_complexity)

    def test_oneliner_with_braces(self):
        result = get_scala_function_list('''
                def list(): Future[Seq[Person]] = a + {
                a && b}
                def list(): Future[Seq[Person]] = a + {
                a && b}
            ''')
        self.assertEqual(2, len(result))
        self.assertEqual('list', result[0].name)
        self.assertEqual(2, result[0].cyclomatic_complexity)

    def test_nested(self):
        result = get_scala_function_list('''
                def list1(): Future[Seq[Person]] = a + {
                    def list2(): Future[Seq[Person]] = a + b
                }
            ''')
        self.assertEqual(2, len(result))
        self.assertEqual('list2', result[0].name)

    def test_generic_function_with_type_param(self):
        result = get_scala_function_list('''
            def identity[T](x: T): T = { x }
                ''')
        self.assertEqual(1, len(result))
        self.assertEqual("identity", result[0].name)
        self.assertEqual(1, result[0].parameter_count)

    def test_generic_function_with_multiple_type_params(self):
        result = get_scala_function_list('''
            def merge[A, B](a: A, b: B): String = { a.toString + b.toString }
                ''')
        self.assertEqual(1, len(result))
        self.assertEqual("merge", result[0].name)
        self.assertEqual(2, result[0].parameter_count)

    def test_generic_method_in_class_not_dropped(self):
        result = get_scala_function_list('''
            class Box {
                def plain(x: Int): Int = { x + 1 }
                def generic[T](x: T): T = { x }
                def after(y: Int): Int = { y * 2 }
            }
                ''')
        names = sorted(f.name for f in result)
        self.assertEqual(["after", "generic", "plain"], names)

    def test_brace_body_ends_at_its_closing_brace(self):
        result = get_scala_function_list('''
            object Pricing {
              def discount(order: Order): Int = {
                if (order.isLarge) 10 else 0
              } // no discount for small orders

              val defaultRate = if (enabled) 5 else 0

              def total(order: Order): Int = {
                order.amount
              }
            }
            ''')
        self.assertEqual([(3, 5, 3, 21), (9, 11, 3, 15)],
                         [(f.start_line, f.end_line, f.nloc, f.token_count)
                          for f in result])

    def test_next_line_case_does_not_count_for_the_function_above(self):
        result = get_scala_function_list('''
            object Shapes {
              def area(s: Shape): Double = s.width * s.height
              case class Circle(radius: Double)
              def kind(s: Shape): String = s match {
                case _: Circle => "circle"
                case _ => "other"
              }
              case object Empty
            }
            ''')
        self.assertEqual([("area", 3, 1), ("kind", 8, 3)],
                         [(f.name, f.end_line, f.cyclomatic_complexity)
                          for f in result])

    def test_expression_body_on_the_next_line(self):
        result = get_scala_function_list('''
            class Report {
              def title(r: Row): String =
                if (r.isEmpty) "none" else if (r.isShort) r.name else "long"
              def size(r: Row): Int = r.count
            }
            ''')
        self.assertEqual([("title", 4, 3), ("size", 5, 1)],
                         [(f.name, f.end_line, f.cyclomatic_complexity)
                          for f in result])

    def test_expression_body_with_arguments_on_later_lines(self):
        result = get_scala_function_list('''
            object Defaults {
              def config(env: Env): Config = Config(
                env.name,
                if (env.debug) 1 else 0)
              def id(env: Env): Int = env.id
            }
            ''')
        self.assertEqual([("config", 5, 2), ("id", 6, 1)],
                         [(f.name, f.end_line, f.cyclomatic_complexity)
                          for f in result])

    def test_expression_body_ends_at_a_closing_brace_on_its_line(self):
        result = get_scala_function_list('''
            class Worker {
              val task = new Runnable { def run(): Unit = execute() }
              def stop(w: Worker): Unit = {
                if (w.running) w.halt()
              }
            }
            ''')
        self.assertEqual([("run", 3, 3), ("stop", 4, 6)],
                         [(f.name, f.start_line, f.end_line) for f in result])

    def test_expression_body_that_continues_on_the_next_line(self):
        result = get_scala_function_list('''
            object Access {
              def allowed(u: User): Boolean =
                u.isAdmin ||
                  u.roles.contains("editor")
              def label(u: User): String = if (u.isAdmin) {
                "admin"
              }
              else {
                "user"
              }
              def names(us: Seq[User]): Seq[String] = us
                .filter(_.active)
                .map(_.name)
              def load(path: String): String = try {
                read(path)
              }
              catch {
                case e: IOException => ""
              }
            }
            ''')
        self.assertEqual([("allowed", 5, 2), ("label", 11, 2),
                          ("names", 14, 1), ("load", 20, 3)],
                         [(f.name, f.end_line, f.cyclomatic_complexity)
                          for f in result])

    def test_process_operators_do_not_count_as_logical_decisions(self):
        source = '''import scala.sys.process.ProcessBuilder
            object Jobs {
              def both(a: ProcessBuilder, b: ProcessBuilder) = a #&&
                b
              def either(a: ProcessBuilder, b: ProcessBuilder) = a #||/* fallback */ b
              def ready(a: Boolean, b: Boolean) = a && b
            }'''
        analyzer = FileAnalyzer(get_extensions(['cognitive']))

        result = analyzer.analyze_source_code("Jobs.scala", source).function_list

        self.assertEqual([("both", 4, 1, 0), ("either", 5, 1, 0), ("ready", 6, 2, 1)],
                         [(f.name, f.end_line, f.cyclomatic_complexity, f.cognitive_complexity)
                          for f in result])

    def test_infix_hash_operators_continue_on_the_next_line(self):
        source = '''import scala.sys.process.ProcessBuilder
            object Pipe {
              def pipe(a: ProcessBuilder, b: ProcessBuilder) = a #|
                b
              def append(a: ProcessBuilder, file: java.io.File) = a #>>
                file
              def hash(x: Int) = x.##
              val limit = 10
              def size() = limit
            }'''

        result = get_scala_function_list(source)

        self.assertEqual([("pipe", 4), ("append", 6), ("hash", 7), ("size", 9)],
                         [(f.name, f.end_line) for f in result])

    def test_hash_operators_and_type_projections(self):
        source = "x.## #:: xs // Bus#Event\nBus#Event"

        tokens = ScalaReader.generate_tokens(source)

        self.assertEqual(["x", ".", "##", "#::", "xs", "// Bus#Event", "Bus", "#", "Event"],
                         [t for t in tokens if not t.isspace()])

    def test_common_separators_keep_longer_operators_together(self):
        source = ":: := =:= =>> => ... == === . : ="

        tokens = ScalaReader.generate_tokens(source)

        self.assertEqual(source.split(), [token for token in tokens if not token.isspace()])

    def test_signature_tokens_take_priority_over_custom_separators(self):
        source = "def is_<:() = x.##"

        tokens = ScalaReader.generate_tokens(
            source, r'|\(\)|is_|#', lambda match: (match[0], match.start()))

        self.assertEqual([("def", 0), ("is_<:", 4), ("()", 9), ("=", 12),
                          ("x", 14), (".", 15), ("##", 16)],
                         [(t, pos) for t, pos in tokens if not t.isspace()])

    def test_hash_code_call_in_expression_body(self):
        result = get_scala_function_list('''
            class Key(name: String) {
              def hash(k: Key): Int = improve(k.##)
              def same(k: Key): Boolean = k.name == name
            }
            ''')
        self.assertEqual([("hash", 3), ("same", 4)],
                         [(f.name, f.end_line) for f in result])

    def test_expression_body_with_a_member_without_parameters(self):
        result = get_scala_function_list('''
            object Flags {
              def on(): Flag =
                new Flag { override def value = true }
            }
            ''')
        self.assertEqual([("on", 3, 4)],
                         [(f.name, f.start_line, f.end_line) for f in result])

    def test_expression_body_after_a_condition_on_its_own_line(self):
        result = get_scala_function_list('''
            object Pick {
              def pick(a: Boolean, b: Boolean): Int = if (a)
                if (b) 1 else 2
              else 3
              def none(): Int = 0
            }
            ''')
        self.assertEqual([("pick", 5, 3), ("none", 6, 1)],
                         [(f.name, f.end_line, f.cyclomatic_complexity)
                          for f in result])

    def test_body_ends_at_a_semicolon(self):
        result = get_scala_function_list('''
            object Values {
              def one(): Int = { 1 }; val a = if (ok) 2 else 3
              def two(): Int = 2; val b = if (ok) 4 else 5
            }
            ''')
        self.assertEqual([("one", 3, 1), ("two", 4, 1)],
                         [(f.name, f.end_line, f.cyclomatic_complexity)
                          for f in result])

    def test_expression_body_after_a_default_in_a_second_parameter_list(self):
        result = get_scala_function_list('''
            class Ref {
              def send(m: Any)(implicit s: Ref = Ref.none): Unit = ()

              def stop(): Unit = ()
            }
            ''')
        self.assertEqual([("send", 3), ("stop", 5)],
                         [(f.name, f.end_line) for f in result])

    def test_unclosed_outer_comment_keeps_the_following_interpolation(self):
        source = '''\
            object Files {
              /** Reads dir/*.scala files. */
              def label(ok: Boolean) = s"${if (ok) "ready" else "missing"}"
              def after() = 0
            }
            '''

        result = get_scala_function_list(source)

        self.assertEqual([("label", 3, 2), ("after", 4, 1)],
                         [(f.name, f.end_line, f.cyclomatic_complexity) for f in result])

    def test_nested_comment_after_an_unclosed_outer_comment_keeps_both_methods(self):
        source = '''\
            object Files {
              /** Reads dir/*.scala files. */
              def count() = s"${/* outer /* example */ if */ 1}"
              def after() = 0
            }
            '''

        result = get_scala_function_list(source)

        self.assertEqual([("count", 3), ("after", 4)],
                         [(f.name, f.end_line) for f in result])

    def test_comment_and_symbol_literals_inside_interpolation(self):
        result = get_scala_function_list('''
            object Status {
              def label(): String = s"${/* outer /* example */ if */ 1}"
              def report(): String = s"key ${'mode.name}"
              def next(): Symbol = 'status
            }
            ''')
        self.assertEqual([("label", 3, 1), ("report", 4, 1), ("next", 5, 1)],
                         [(f.name, f.end_line, f.cyclomatic_complexity) for f in result])

    def test_backtick_call_in_interpolation_keeps_the_next_method(self):
        result = get_scala_function_list('''
            object Format {
              def `def`(n: Int): Int = n
              def format(n: Int): String = s"${`def`(n)}"
              def after(): Int = 0
            }
            ''')
        self.assertEqual([("def", 3, 1), ("format", 4, 1), ("after", 5, 1)],
                         [(f.name, f.end_line, f.cyclomatic_complexity) for f in result])

    def test_backtick_type_in_interpolation_keeps_both_methods(self):
        source = '''\
            case class Event(`type`: String)
            object Events {
              def describe(e: Event): String = {
                s"Unknown event ${e.`type`}"
              }
              def next(): Int = 0
            }
            '''

        result = get_scala_function_list(source)

        self.assertEqual([("describe", 3, 5), ("next", 6, 6)],
                         [(f.name, f.start_line, f.end_line) for f in result])

    def test_backtick_name_in_interpolation_is_not_a_condition(self):
        result = get_scala_function_list('''
            object Labels {
              val `if` = "yes"
              def label(ok: Boolean): String =
                s"""${if (ok) `if` else "unknown"}"""
              def after(): Int = 0
            }
            ''')
        self.assertEqual([("label", 5, 2), ("after", 6, 1)],
                         [(f.name, f.end_line, f.cyclomatic_complexity) for f in result])

    def test_scala3_macro_quotes_keep_their_ranges(self):
        result = get_scala_function_list('''
            import scala.quoted.*

            inline def example: Int = ${ exampleImpl }
            def exampleImpl(using Quotes): Expr[Int] =
              val ignored = '{ 1 }

              '{ 2 }
            ''')
        self.assertEqual([("exampleImpl", 5, 8)],
                         [(f.name, f.start_line, f.end_line) for f in result])

    def test_interpolations_keep_surrounding_and_sibling_nesting(self):
        cases = (
            ('interpolation in a branch',
             '''if (ok) s"user ${id.toString}" + (if (verbose) " selected" else "") else ""''',
             '''if (ok) "user " + id.toString + (if (verbose) " selected" else "") else ""'''),
            ('multiline interpolation in a branch',
             '''if (ok) s"""${
                id.toString
             }""" + (if (verbose) " selected" else "") else ""''',
             '''if (ok) id.toString + (if (verbose) " selected" else "") else ""'''),
            ('adjacent interpolations',
             '''s"${if (ok) 1 else 0}, ${if (ok) 2 else 3}"''',
             '''{
                val first = if (ok) 1 else 0;
                val second = if (ok) 2 else 3;
                first.toString + ", " + second.toString
             }'''),
        )
        for name, interpolation, control in cases:
            with self.subTest(name):
                result = self._status_metrics(interpolation)
                self.assertEqual(self._status_metrics(control), result)

    def test_interpolation_in_else_keeps_sibling_branches_at_the_same_depth(self):
        expression = '''{
            val name = if (ok) "guest" else s"user ${id}"
            val role = if (verbose) "admin" else s"group ${id}"
            name + role
        }'''

        _, depth, _, _ = self._status_metrics(expression)

        self.assertEqual(1, depth)

    def test_else_if_ends_at_the_line_break_after_an_interpolated_branch(self):
        cases = (
            ('name', 's"user ${id}"'),
            ('decision', 's"${if (verbose) id else 0}"'),
            ('nested chain', 's"${if (verbose) { 1 } else if (ok) 2 else 3}"'),
            ('nested interpolation', 's"${s"${id}"}"'),
            ('code on several lines', 's"""user ${\nid\n}"""'),
            ('call argument', 'print(s"user ${id}")'),
            ('XML splice', '<b>{id}\n</b>'),
        )
        for name, branch in cases:
            with self.subTest(name):
                expression = ('{\nif (ok) { print(id) }\nelse if (verbose) ' + branch +
                              '\nif (id > 0) { if (ok) "a" else "b" } else "c"\n}')

                _, depth, _, _ = self._status_metrics(expression)

                self.assertEqual(2, depth)

    def test_else_if_branch_starts_on_the_line_after_an_interpolated_condition(self):
        expression = '''if (ok) { "guest" } else if (s"${id}".isEmpty)
            (if (verbose) "a" else "b") else "none"'''

        _, depth, _, _ = self._status_metrics(expression)

        self.assertEqual(2, depth)

    def test_else_if_branch_continues_after_a_line_break_in_an_interpolated_string(self):
        expression = '''if (ok) { "guest" } else if (verbose) s"""user ${id}
            active""" + (if (id > 0) "!" else "") else "none"'''

        _, depth, _, _ = self._status_metrics(expression)

        self.assertEqual(2, depth)

    def test_if_inside_else_interpolation_adds_depth(self):
        expression = '''if (ok) "guest" else s"user ${if (verbose) id else 0}"'''

        _, depth, _, _ = self._status_metrics(expression)

        self.assertEqual(2, depth)

    def test_else_in_interpolation_does_not_join_the_next_if(self):
        expression = ('if (ok) s"${if (verbose) 1 else 2}" + '
                      '(if (id > 0) (if (verbose) "a" else "b") else "c") else ""')

        _, depth, _, _ = self._status_metrics(expression)

        self.assertEqual(3, depth)

    def test_line_break_in_literal_after_interpolation_keeps_the_branch_open(self):
        expression = '''if (ok) s"""user ${id}
            active""" + (if (verbose) "!" else "") else "guest"'''

        _, _, _, cognitive = self._status_metrics(expression)

        self.assertEqual(5, cognitive)

    def test_interpolation_continues_after_a_nested_block(self):
        expression = '''s"${(1 to id).map { n => if (ok) n else -n }.mkString(if (verbose) ", " else ",")}"'''

        result = self._status_metrics(expression)

        self.assertEqual((3, 1, 1, 4), result)

    def test_multiline_literal_starting_on_the_next_line(self):
        expression = '''
            """status:
            ready"""'''

        result = self._status_metrics(expression)

        self.assertEqual((1, 0, 0, 0), result)

    def test_interpolated_decisions_inherit_only_enclosing_bodies(self):
        cases = (
            ('if condition', (1, 4),
             '''if (s"${if (ok) id.toString else ""}".nonEmpty) "yes" else "no"'''),
            ('while condition', (1, 3),
             '''{
                var n = id
                while (s"${if (ok) "+" else ""}$n".length > 3) { n /= 10 }
                n.toString
             }'''),
            ('while condition inside an if body', (2, 6),
             '''{
                var n = id
                if (verbose) {
                  while (s"${if (ok) "+" else ""}$n".length > 3) { n /= 10 }
                }
                n.toString
             }'''),
            ('if body', (2, 4),
             '''{
                if (verbose) { println(s"${if (ok) "+" else ""}$id") }
                id.toString
             }'''),
            ('while body inside an if body', (3, 7),
             '''{
                var n = id
                if (verbose) {
                  while (n > 0) {
                    println(s"${if (ok) "+" else ""}$n")
                    n /= 10
                  }
                }
                n.toString
             }'''),
        )
        for name, expected, expression in cases:
            with self.subTest(name):
                _, _, structures, cognitive = self._status_metrics(expression)
                self.assertEqual(expected, (structures, cognitive))

    def _status_metrics(self, expression):
        analyzer = FileAnalyzer(get_extensions(['ND', 'NS', 'cognitive']))
        source = (
            'object Status {\n'
            'def status(ok: Boolean, verbose: Boolean, id: Int): String = ' + expression + '\n}')
        function, = analyzer.analyze_source_code('status.scala', source).function_list
        return (function.cyclomatic_complexity, function.max_nesting_depth,
                function.max_nested_structures, function.cognitive_complexity)

    def test_expression_body_that_continues_after_else(self):
        result = get_scala_function_list('''
            object Pick {
              def pick(a: Boolean): Int = if (a) 1 else
                if (a) 2 else 3
              def none(): Int = 0
            }
            ''')
        self.assertEqual([("pick", 4, 3), ("none", 5, 1)],
                         [(f.name, f.end_line, f.cyclomatic_complexity)
                          for f in result])

    def test_enclosing_function_ends_at_a_brace_after_an_inner_body(self):
        result = get_scala_function_list('''
            object Outer {
              def outer(): Unit = {
                def inner(): Int =
                  1 }
            }
            ''')
        self.assertEqual([("inner", 4, 5), ("outer", 3, 5)],
                         [(f.name, f.start_line, f.end_line)
                          for f in result])

    def test_member_without_parameters_counts_once(self):
        result = get_scala_function_list('''
            object Flags {
              def on(): AnyRef =
                new AnyRef { def value = true }
            }
            ''')
        self.assertEqual([("on", 2, 15)],
                         [(f.name, f.nloc, f.token_count) for f in result])

    def test_expression_body_with_a_do_while_loop(self):
        result = get_scala_function_list('''
            object Ticker {
              def repeat(again: Boolean): Unit = do { tick() } while (again)
              def once(again: Boolean): Unit = do tick() while (again)
              def after(): Int = 1
            }
            ''')
        self.assertEqual([("repeat", 3), ("once", 4), ("after", 5)],
                         [(f.name, f.end_line) for f in result])

    def test_expression_body_with_a_do_while_loop_after_a_condition(self):
        result = get_scala_function_list('''
            object Ticker {
              def maybe(ok: Boolean): Unit = if (ok) do tick() while (ok)
              def loop(n: Int): Unit = while (n > 0) do step()
              def after(): Int = 1
            }
            ''')
        self.assertEqual([("maybe", 3), ("loop", 4), ("after", 5)],
                         [(f.name, f.end_line) for f in result])

    def test_function_with_a_backtick_name(self):
        result = get_scala_function_list('''
            object Matcher {
              def outer(): Boolean = {
                def `match`(x: Int): Boolean = x > 0
                `match`(1)
              }
              def `set asScala`(s: Set[Int]): Int = s.size
            }
            ''')
        self.assertEqual([("match", 4, 4), ("outer", 3, 6), ("set asScala", 7, 7)],
                         [(f.name, f.start_line, f.end_line)
                          for f in result])

    def test_hash_in_a_backtick_name_keeps_the_next_method(self):
        result = get_scala_function_list('''
            object Requests {
              def `request#42 keeps the default status`(): Int = 200
              def timeout(): Int = 504
            }
            ''')
        self.assertEqual([("request#42 keeps the default status", 3, 3), ("timeout", 4, 4)],
                         [(f.name, f.start_line, f.end_line) for f in result])

    def test_expression_body_that_continues_after_a_comparison(self):
        result = get_scala_function_list('''
            object Compare {
              def le(a: Int, b: Int): Boolean = a <=
                b
              def after(): Int = 0
            }
            ''')
        self.assertEqual([("le", 4), ("after", 5)],
                         [(f.name, f.end_line) for f in result])

    def test_expression_body_after_a_nested_condition(self):
        result = get_scala_function_list('''
            object Pick {
              def pick(a: Boolean): Int = if (if (a) true else false)
                1
              else 0
              def after(): Int = 0
            }
            ''')
        self.assertEqual([("pick", 5), ("after", 6)],
                         [(f.name, f.end_line) for f in result])

    def test_closing_brace_after_an_inner_body_counts_once(self):
        result = get_scala_function_list('''
            object Outer {
              def outer(): Unit = {
                def inner(): Int =
                  1 }
            }
            ''')
        self.assertEqual([("inner", 8), ("outer", 10)],
                         [(f.name, f.token_count) for f in result])

    def test_expression_body_with_an_xml_literal(self):
        result = get_scala_function_list('''
            object Page {
              def row(kv: (String, String)) = <tr><td>{kv._1}</td></tr>
              def cell(v: String) = <td>{v}</td>
            }
            ''')
        self.assertEqual([("row", 3), ("cell", 4)],
                         [(f.name, f.end_line) for f in result])

    def test_expression_body_that_ends_with_a_symbolic_member(self):
        result = get_scala_function_list('''
            object Ops {
              def bind(counter: Counter): Int => Int = counter.+
              def next(): Int = 2
            }
            ''')
        self.assertEqual([("bind", 3), ("next", 4)],
                         [(f.name, f.end_line) for f in result])

    def test_expression_body_with_a_block_on_the_next_line(self):
        result = get_scala_function_list('''
            object Ticker {
              def work(ok: Boolean): Unit = repeat
              {
                if (ok) println("tick")
              }
              def next(): Int = 1
            }
            ''')
        self.assertEqual([("work", 6, 2), ("next", 7, 1)],
                         [(f.name, f.end_line, f.cyclomatic_complexity)
                          for f in result])

    def test_expression_body_with_a_loop_that_continues_on_the_next_line(self):
        result = get_scala_function_list('''
            object Ticker {
              def repeat(ok: Boolean): Unit = do { tick() }
                while (ok)
              def each(ok: Boolean): Unit = for { i <- 1 to 2 }
                if (ok) println(i)
              def next(): Int = 1
            }
            ''')
        self.assertEqual([("repeat", 4), ("each", 6), ("next", 7)],
                         [(f.name, f.end_line) for f in result])

    def test_block_after_a_blank_line_does_not_continue_the_body(self):
        result = get_scala_function_list('''
            object Journal {
              def send(ok: Boolean): Unit = {
                if (ok) println("ok")
              }

              {
                if (ready) println("init")
              }
              def next(): Int = 1
            }
            ''')
        self.assertEqual([("send", 5, 2), ("next", 10, 1)],
                         [(f.name, f.end_line, f.cyclomatic_complexity)
                          for f in result])

    def test_function_after_a_comment_that_ends_on_its_line(self):
        result = get_scala_function_list('''
            object C {
              def first(): Int = 1 /* note
              */ def next(): Int = 2
            }
            ''')
        self.assertEqual([("first", 3), ("next", 4)],
                         [(f.name, f.start_line) for f in result])

    def test_block_after_a_brace_body_does_not_continue_it(self):
        result = get_scala_function_list('''
            object C {
              def first(): Int = { 1 }
              { if (ready) println("init") }
              def next(): Int = 2
            }
            ''')
        self.assertEqual([("first", 3, 1), ("next", 5, 1)],
                         [(f.name, f.end_line, f.cyclomatic_complexity)
                          for f in result])

    def test_do_while_loop_with_a_semicolon(self):
        result = get_scala_function_list('''
            object C {
              def repeat(ok: Boolean): Unit = do (); while (ok)
              def next(): Int = 2
            }
            ''')
        self.assertEqual([("repeat", 3, 3), ("next", 4, 1)],
                         [(f.name, f.end_line, f.cyclomatic_complexity)
                          for f in result])

    def test_block_on_the_next_line_after_a_comment_line(self):
        result = get_scala_function_list('''
            object Ticker {
              def work(ok: Boolean): Unit = repeat
              // keep the block below
              {
                if (ok) println("tick")
              }
              def next(): Int = 1
            }
            ''')
        self.assertEqual([("work", 7, 2), ("next", 8, 1)],
                         [(f.name, f.end_line, f.cyclomatic_complexity)
                          for f in result])

    def test_definition_text_in_a_multi_line_string(self):
        result = get_scala_function_list('''
            object C {
              def usage(): String = """ "def fake()"
                """
              def next(): Int =
                1
            }
            ''')
        self.assertEqual([("usage", 3, 4), ("next", 5, 6)],
                         [(f.name, f.start_line, f.end_line) for f in result])

    def test_quotes_in_a_multi_line_string(self):
        result = get_scala_function_list('''
            object Users {
              def query(): String =
                """SELECT "if" FROM users
                  |WHERE name = "guest"""".stripMargin
              def next(): Int = 1
            }
            ''')
        self.assertEqual([("query", 5, 1), ("next", 6, 1)],
                         [(f.name, f.end_line, f.cyclomatic_complexity)
                          for f in result])

    def test_conditions_in_string_interpolation(self):
        result = get_scala_function_list('''
            object Status {
              def label(ok: Boolean): String = s"status: ${if (ok) "ready" else "failed"}"
              def report(ok: Boolean): String =
                s"""status: ${if (ok) """ready""" else """failed"""}"""
              def next(): Int = 0
            }
            ''')
        self.assertEqual([("label", 3, 2), ("report", 5, 2), ("next", 6, 1)],
                         [(f.name, f.end_line, f.cyclomatic_complexity)
                          for f in result])

    def test_call_of_a_function_with_the_backtick_name_def(self):
        result = get_scala_function_list('''
            object C {
              def `def`(): Int = 1
              def call(): Int = `def`()
              def next(): Int =
                2
            }
            ''')
        self.assertEqual([("def", 3, 3), ("call", 4, 4), ("next", 5, 6)],
                         [(f.name, f.start_line, f.end_line) for f in result])

    def test_expression_body_that_continues_after_a_shift_or_less_than(self):
        for operator in ('<<', '>>', '>>>', '<'):
            with self.subTest(operator=operator):
                result = get_scala_function_list('''
                    object C {
                      def first(x: Int): Any = x %s
                        1
                      def next(): Int = 2
                    }
                    ''' % operator)
                self.assertEqual(
                    [("first", 4, 2), ("next", 5, 1)],
                    [(f.name, f.end_line, f.nloc) for f in result])

    def test_statement_after_a_comment_that_ends_on_its_line(self):
        result = get_scala_function_list('''
            object C {
              def first(): Int =
                1 /* note
                */ println(if (ready) 2 else 3)
            }
            ''')
        self.assertEqual([("first", 4, 1)],
                         [(f.name, f.end_line, f.cyclomatic_complexity)
                          for f in result])

    def test_function_with_a_symbolic_name(self):
        result = get_scala_function_list('''
            final class Division(numerator: Int) {
              def /%(divisor: Int): (Int, Int) =
                (numerator / divisor, numerator % divisor)
              def value(): Int = numerator
            }
            ''')
        self.assertEqual([("/%", 3, 4, 1), ("value", 5, 5, 0)],
                         [(f.name, f.start_line, f.end_line, f.parameter_count)
                          for f in result])

    def test_symbolic_method_uses_the_signature_scanner(self):
        source = """trait Bus {
          type Event
          def /%(pair: (Bus#Event, Int))(limit: Int = 0): Int =
            if (pair._2 > limit) pair._2 else limit
          def next(): Int = 0
        }"""

        functions = get_scala_function_list(source)

        self.assertEqual([("/%", 4, ["pair", "limit"], 2), ("next", 5, [], 1)],
                         [(f.name, f.end_line, f.parameters, f.cyclomatic_complexity) for f in functions])

    def test_abstract_symbolic_method_keeps_following_method(self):
        result = get_scala_function_list('''
            trait Output {
              def >>(path: String): Unit
              def >>(code: Int): Int =:= Int
              def extension(path: String): String = path.split('.').last
            }
            ''')
        self.assertEqual([("extension", 5, 5)],
                         [(f.name, f.start_line, f.end_line) for f in result])

    def test_symbolic_method_example_in_a_string_is_literal_text(self):
        result = get_scala_function_list('''
            object Examples {
              def docs(): String = """Divider operator: "
                def /%(x: Int): Int = x
                """
              def follow(x: Int): Int = x
            }
            ''')
        self.assertEqual([("docs", 3, 5), ("follow", 6, 6)],
                         [(f.name, f.start_line, f.end_line) for f in result])

    def test_symbolic_methods_inside_xml_are_scala_only_in_splices(self):
        result = get_scala_function_list('''
            object Template {
              def documentation(): scala.xml.Elem =
                <pre label="if (ready)">
                  def /%(n: Int): Int = n
                  <![CDATA[def /%(n: Int): Int = n]]>
                  <!-- def /%(n: Int): Int = n -->
                  {{ def /%(n: Int): Int = n }}
                  <span>{def /%(n: Int): Int = n; /%(3)}</span>
                </pre>
              def after(): Int = 42
            }
            ''')
        self.assertEqual([("/%", 9, 9), ("documentation", 3, 10), ("after", 11, 11)],
                         [(f.name, f.start_line, f.end_line) for f in result])

    def test_deep_xml_splices_keep_the_decision_and_the_next_method(self):
        depth = 1200
        for start, end in [('<a>{', '}</a>'), ('s"${<a>{', '}</a>}"')]:
            with self.subTest(start=start):
                nested = start * depth + 'if (ok) 1 else 0' + end * depth
                source = ('object View {\n'
                          '  def render(ok: Boolean) = ' + nested + '\n'
                          '  def next(): Int = 0\n}')

                functions = get_scala_function_list(source)

                self.assertEqual([('render', 2, 2), ('next', 3, 1)],
                                 [(f.name, f.end_line, f.cyclomatic_complexity) for f in functions])

    def test_comparison_before_xml_keeps_example_text_out_of_the_method_list(self):
        source = """object View {
          def smaller(a: Int, b: Int) = a<b
          def example() = <pre>def sample() = 1</pre>
          def next() = 0
        }"""

        functions = get_scala_function_list(source)

        self.assertEqual(['smaller', 'example', 'next'], [f.name for f in functions])

    def test_comparison_in_a_splice_keeps_the_surrounding_xml(self):
        source = """object View {
          def render(i: Int, limit: Int) =
            <pre>def /%(n: Int): Int = n{if (i <limit) { 1 } else 2}</pre>
          def next(): Int = 0
        }"""

        functions = get_scala_function_list(source)

        self.assertEqual([('render', 3, 2), ('next', 4, 1)],
                         [(f.name, f.end_line, f.cyclomatic_complexity) for f in functions])

    def test_unclosed_xml_splices_keep_the_original_tokens(self):
        source = '<a>{' * 1200 + 'value' + '}</a>' * 1199

        tokens = list(ScalaReader.generate_tokens(source))

        self.assertEqual(['<', 'a', '>', '{'] * 1200 + ['value'] + ['}', '<', '/', 'a', '>'] * 1199, tokens)

    def test_xml_patterns_keep_sibling_case_depth(self):
        analyzer = FileAnalyzer(get_extensions(['ND']))
        source = """
            import scala.xml.Elem

            object XmlMatchDepth {
              def plain(node: Elem): Int = node match {
                case <item>{ _ }</item> => 1
                case <literal>2</literal> => 2
                case <empty/> => 3
                case <check>{ _ }</check> if node.label.nonEmpty => 4
                case _ => 0
              }

              def nested(node: Elem): Int = node match {
                case <item>{ _ }</item> => 1
                case <box>{ _ }</box> => if (node.label == "box") 2 else 3
                case _ => 0
              }
            }
            """

        functions = analyzer.analyze_source_code('XmlMatchDepth.scala', source).function_list

        self.assertEqual([('plain', 1), ('nested', 2)],
                         [(function.name, function.max_nesting_depth) for function in functions])

    def test_indented_xml_match_keeps_sibling_case_depth(self):
        analyzer = FileAnalyzer(get_extensions(['ND']))
        source = """
            import scala.xml.Elem

            object XmlMatchIndentBody {
              def classify(node: Elem): Int = {
                node match
                  case <item>{ _ }</item> => 1
                  case <box>{ _ }</box> => 2
                  case _ => 0
              }

              def braced(node: Elem): Int = {
                node match {
                  case <item>{ _ }</item> => 1
                  case <box>{ _ }</box> => 2
                  case _ => 0
                }
              }
            }
            """

        functions = analyzer.analyze_source_code('XmlMatchIndentBody.scala', source).function_list

        self.assertEqual([('classify', 1), ('braced', 1)],
                         [(function.name, function.max_nesting_depth) for function in functions])

    def test_xml_literal_keeps_ordinary_indented_match_depth(self):
        analyzer = FileAnalyzer(get_extensions(['ND']))
        source = """
            object OrdinaryMatch {
              def decide(value: Int): Int = {
                if (value > 0)
                  value match
                    case 1 => { 1 }
                    case 2 => 2
                    case _ => 3
                else 0
              }
              def xml(): scala.xml.Elem = <note/>
            }
            """

        functions = analyzer.analyze_source_code('OrdinaryMatch.scala', source).function_list

        self.assertEqual([('decide', 2), ('xml', 0)],
                         [(function.name, function.max_nesting_depth) for function in functions])

    def test_indented_xml_match_counts_only_the_nested_branch_at_match_depth(self):
        source = """object View {
          def classify(node: scala.xml.Node, ok: Boolean): Int = {
            node match
              case <item>{x}</item> => if (ok) 1 else 2
              case _ => 0
          }
          def report(node: scala.xml.Node, ok: Boolean): Int = {
            val value = node match
              case null => 0
              case <item>{x}</item> => if (ok) 1 else 2
              case _ => 3
            if (ok) value else 0
          }
          def next(): Int = 0
        }"""
        analyzer = FileAnalyzer(get_extensions(['cognitive', 'ND']))

        functions = analyzer.analyze_source_code('View.scala', source).function_list

        self.assertEqual([('classify', 4, 4, 2), ('report', 6, 6, 2), ('next', 1, 0, 0)],
                         [(f.name, f.cyclomatic_complexity, f.cognitive_complexity, f.max_nesting_depth)
                          for f in functions])

    def test_later_xml_pattern_does_not_open_a_new_match_in_a_guard(self):
        source = """object View {
          def classify(value: Any, ok: Boolean): Int = {
            value match
              case Some(x) if ok => 0
              case <item/> => if (ok) 1 else 2
              case _ => 3
          }
        }"""
        analyzer = FileAnalyzer(get_extensions(['cognitive']))

        functions = analyzer.analyze_source_code('View.scala', source).function_list

        self.assertEqual([('classify', 4)], [(f.name, f.cognitive_complexity) for f in functions])

    def test_indented_xml_match_ends_with_the_interpolation(self):
        source = '''object View {
          def report(node: scala.xml.Node): String =
            if (s"""${
              node match
                case <box/> => 1
                case _ => 0
            }""".isEmpty) "empty" else "full"
          def next(): Int = 0
        }'''
        analyzer = FileAnalyzer(get_extensions(['cognitive', 'ND']))

        functions = analyzer.analyze_source_code('View.scala', source).function_list

        self.assertEqual([("report", 7, 3, 2), ("next", 8, 0, 0)],
                         [(f.name, f.end_line, f.cognitive_complexity, f.max_nesting_depth) for f in functions])

    def test_xml_match_end_marker_keeps_outer_case_depth(self):
        analyzer = FileAnalyzer(get_extensions(['ND', 'cognitive']))
        source = """
            import scala.xml.Elem

            object XmlEdges {
              def nestedEnd(node: Elem, other: Elem): Int = {
                node match
                  case <item>{ _ }</item> =>
                    other match
                      case <box>{ _ }</box> => 1
                      case _ => 0
                    end match
                  case _ => if (other.label.nonEmpty) 1 else 0
              }
            }
            """

        functions = analyzer.analyze_source_code('XmlEdges.scala', source).function_list

        self.assertEqual([('nestedEnd', 5, 13, 2)],
                         [(function.name, function.start_line, function.end_line, function.max_nesting_depth)
                          for function in functions])
        self.assertEqual(6, functions[0].cognitive_complexity)

    def test_symbolic_method_example_in_a_backtick_identifier_is_opaque(self):
        functions = get_scala_function_list(
            "object QuotedSymbolicText {\n"
            "  val `sample def /%(n: Int): Int = n` = 1\n"
            "  def after(): Int = 42\n"
            "}\n"
        )
        self.assertEqual([("after", 3, 3)], [(f.name, f.start_line, f.end_line) for f in functions])

    def test_bodyless_def_owns_no_body(self):
        result = get_scala_function_list(
            "trait A {\ndef read(): Int\ndef f(): Int = { if (a) 1 else 2 }\n}")
        self.assertEqual([("f", 3, 2)],
                         [(f.name, f.start_line, f.cyclomatic_complexity)
                          for f in result])

    def test_dollar_in_a_name_before_an_operator_suffix(self):
        source = "def x$_+(a: Int) = if (a > 0) 1 else 2"

        result = get_scala_function_list(source)

        self.assertEqual([("x$_+", 2)], [(f.name, f.cyclomatic_complexity) for f in result])

    def test_type_operator_in_a_name_keeps_the_next_method(self):
        result = get_scala_function_list('''
            trait Rank {
              def is_<:(other: Rank): Boolean
              def compare(other: Rank): Int = 0
            }
            class Equal extends Rank {
              def is_<:(other: Rank): Boolean = true
            }
            ''')
        self.assertEqual([("compare", 4, 4), ("is_<:", 7, 7)],
                         [(f.name, f.start_line, f.end_line) for f in result])

    def test_abstract_methods_do_not_take_following_bodies(self):
        result = get_scala_function_list('''
            trait Port {
              def read(offset: Int): Int
              val capacity = 10
              def write(value: Int): Unit; def size(): Int = capacity
              def label(offset: Int):
                  String = if (offset < 0) "invalid" else offset.toString
            }
            ''')
        self.assertEqual([("size", 5, 5, 1), ("label", 6, 7, 2)],
                         [(f.name, f.start_line, f.end_line,
                           f.cyclomatic_complexity) for f in result])

    def test_abstract_method_at_the_end_of_a_local_trait(self):
        result = get_scala_function_list('''
            object Status {
              def outer(n: Int): Int = {
                trait Source {
                  def value(key: String): Int
                }
                if (n < 0) 0 else n
              }
              def next(): Int = 1
            }
            ''')
        self.assertEqual([("outer", 3, 8, 2), ("next", 9, 9, 1)],
                         [(f.name, f.start_line, f.end_line,
                           f.cyclomatic_complexity) for f in result])

    def test_singleton_type_at_the_end_of_a_body(self):
        result = get_scala_function_list('''
            object Settings

            object Reader {
              def cast(input: Any): Settings.type = {
                input.asInstanceOf[Settings.type]
              }
              def next(): Int = 0
            }
            ''')
        self.assertEqual([("cast", 5, 7), ("next", 8, 8)],
                         [(f.name, f.start_line, f.end_line) for f in result])

    def test_anonymous_context_parameter_occupies_one_slot(self):
        result = get_scala_function_list('''
            trait Encoder[A, B]
            def render[A, B](using Encoder[A, B]): String = "encoded"
            def named[A, B](using encoder: Encoder[A, B]): String = "encoded"
            ''')
        self.assertEqual([("render", 1, []), ("named", 1, ["encoder"])],
                         [(f.name, f.parameter_count, f.parameters) for f in result])

    def test_multiline_default_in_a_second_parameter_list(self):
        result = get_scala_function_list('''
            object Mailbox {
              def send(message: (String, Int))(
                options: (Int, Int) = (0, 3)
              ): Int =
                if (message._1.nonEmpty) options._1 else 0
              def stop(): Unit = ()
            }
            ''')
        self.assertEqual([("send", 6, 2, ["message", "options"]), ("stop", 7, 1, [])],
                         [(f.name, f.end_line, f.cyclomatic_complexity, f.parameters) for f in result])

    def test_scala3_quote_preserves_the_macro_body_and_the_next_method(self):
        result = get_scala_function_list('''
            import scala.quoted.*
            trait Source:
              type Value
              def read: Value
            inline def expand(inline input: Source): Source#Value = ${ impl('input) }
            def impl[A: Type](input: Expr[Source { def read: A }])(using Quotes): Expr[A] =
              '{ $input.read }
            ''')
        self.assertEqual([("expand", 6, 6), ("impl", 7, 8)],
                         [(f.name, f.start_line, f.end_line) for f in result])

    def test_projected_parameter_with_a_quoted_method_name_and_string_body(self):
        result = get_scala_function_list('''trait Bus {
          type Event
          def `match`(event: Bus#Event): String = s"event: $event"
          def next(): Int = 0
        }''')

        self.assertEqual([("match", 3, ["event"]), ("next", 4, [])],
                         [(f.name, f.end_line, f.parameters) for f in result])

    def test_type_projection_preserves_decisions_in_the_string_body(self):
        source = '''trait Status {
          type Event
          def label(event: Status#Event, ok: Boolean): String = s"${if (ok) 1 else 0}"
          def next(): Int = 0
        }'''

        result = get_scala_function_list(source)
        control = get_scala_function_list(source.replace('Status#Event', 'Event'))

        self.assertEqual(["label", "next"], [f.name for f in result])
        self.assertEqual([f.cyclomatic_complexity for f in control],
                         [f.cyclomatic_complexity for f in result])

    def test_type_projection_in_a_parameter_list(self):
        result = get_scala_function_list('''
            trait EventBus {
              type Event <: AnyRef
              def describe(event: EventBus#Event): String = event.toString
              def eventIds(count: Int) = 0 until count
            }
            ''')
        self.assertEqual([("describe", 4, 4, 1), ("eventIds", 5, 5, 1)],
                         [(f.name, f.start_line, f.end_line, f.parameter_count)
                          for f in result])

    def test_continues_infix_result_type(self):
        result = get_scala_function_list('''object Boundary {
              trait Assoc[A, B]
              def complete(value: Int): Int Assoc
                String = new Assoc[Int, String] {}
              def next(): Int = 1

              trait Config {
                def first(
                  key: String
                ): List[
                  Int
                ]
                def second(key: String): String = key
              }

              def metadata(key: Int): Any {
                def getValue(i: Int): Int
              } = new {
                def getValue(i: Int): Int = i + key
              }
              def last(): Int = 2
            }
            ''')
        self.assertEqual([
            ('complete', 3, 4),
            ('next', 5, 5),
            ('second', 13, 13),
            ('getValue', 19, 19),
            ('metadata', 16, 20),
            ('last', 21, 21),
        ], [(f.name, f.start_line, f.end_line) for f in result])

    def test_ends_abstract_signature_before_annotated_method(self):
        result = get_scala_function_list('''trait AnnotationLine {
              def resolve(key: Int): Int

              @deprecated("use resolve", "1") def resolveOld(key: Int): Int = key + 1

              def after(): Int = 0
            }
            ''')
        self.assertEqual([
            ('resolveOld', 4, 4),
            ('after', 6, 6),
        ], [(f.name, f.start_line, f.end_line) for f in result])

    def test_balances_macro_splices_with_quoted_arguments(self):
        result = get_scala_function_list('''import scala.quoted.*

            trait Source:
              type Value
              def read: Value

            object Macros:
              inline def original(inline input: Source): Source#Value = ${ impl('input) }
              inline def multiline(inline input: Source): Source#Value =
                ${ impl('input) }
              inline def explicit(inline input: Source): Source#Value = ${ impl('input, 'input) }
              inline def simple(inline input: Int): Int = ${ passthrough('input) }
              def impl[A: Type](input: Expr[Source { def read: A }])(using Quotes): Expr[A] =
                '{ $input.read }
              def impl[A: Type](input: Expr[Source { def read: A }], other: Expr[Source])(using Quotes): Expr[A] =
                '{ $input.read }
              def passthrough(input: Expr[Int])(using Quotes): Expr[Int] = input
              def after(): Int = 1
            ''')
        self.assertEqual([
            ('original', 8, 8),
            ('multiline', 9, 10),
            ('explicit', 11, 11),
            ('simple', 12, 12),
            ('impl', 13, 14),
            ('impl', 15, 16),
            ('passthrough', 17, 17),
            ('after', 18, 18),
        ], [(f.name, f.start_line, f.end_line) for f in result])

    def test_equality_evidence_in_an_abstract_result_type(self):
        result = get_scala_function_list('''
            trait Conversions[A, B] {
              def evidence(key: String): A =:= B
              def convert(value: A)(using A =:= B): B = value
            }
            ''')
        self.assertEqual([("convert", 4, 2, ["value"])],
                         [(f.name, f.start_line, f.parameter_count, f.parameters)
                          for f in result])

    def test_directives_at_abstract_method_boundaries(self):
        result = get_scala_function_list('''
            trait Source {
              // #lizard forgives
              def read(key: String): Int
              val limit = 10
              def size(): Int = limit
              def load(/* #lizard forgives */ path: String): Int
              val data = 1
              def current(): Int = data
              def version(key: String): Int
              // #lizard forgives
              def cached(): Int = data
              def live(): Int = data
            }
            ''')
        self.assertEqual(["size", "live"], [f.name for f in result])

    def test_local_declaration_preserves_enclosing_directive(self):
        result = get_scala_function_list('''
            object Settings {
              // #lizard forgives
              def load(n: Int): Int = {
                trait Source {
                  def read(key: String): Int
                  val limit = 10
                }
                if (n < 0) 0 else n
              }
              def next(): Int = 1
            }
            ''')
        self.assertEqual(["next"], [f.name for f in result])

    def test_abstract_result_ends_before_an_assignment_or_given(self):
        result = get_scala_function_list('''
            trait Cache {
              var capacity: Int = 0
              def read(path: String): Int
              capacity = 10
              def format(id: Int): String
              given prefix: String = "cached"
              def size(): Int = capacity
            }
            ''')
        self.assertEqual([("size", 8, 8)],
                         [(f.name, f.start_line, f.end_line) for f in result])

    def test_anonymous_context_parameter_with_a_refinement(self):
        result = get_scala_function_list('''
            trait Context {
              def accept(using AnyRef { def read: String }): String = "value"
              def next(): Int = 1
            }
            ''')
        self.assertEqual([("accept", 1, []), ("next", 0, [])],
                         [(f.name, f.parameter_count, f.parameters) for f in result])

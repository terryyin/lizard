import unittest

from lizard import FileAnalyzer, get_extensions

from .scala_helpers import get_scala_function_list


def bodies(source):
    return [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity)
            for f in get_scala_function_list(source)]


class TestScalaIndentedBodies(unittest.TestCase):

    def test_an_indented_body_holds_all_its_statements(self):
        source = '''object Primitives:
  def getPrimitive(fun: Tree)(using Context): Option[Int] =
    val sym = fun.symbol
    if sym == NoSymbol then
      fun match
        case Select(_, nme.arrayUpdate) => Some(UPDATE)
        case Apply(s, _) => getPrimitive(s)
        case _ => None
    else
      getPrimitive(sym)

  def isPrimitive(sym: Symbol): Boolean = primitives.contains(sym)
'''
        self.assertEqual([("getPrimitive", 2, 10, 5), ("isPrimitive", 12, 12, 1)], bodies(source))

    def test_indented_cases_after_a_match_on_the_signature_line(self):
        source = '''def label(tp: Type): String = tp.dealias match
  case _: TypeRef => "ref"
  // both sides
  case tp: AndType =>
    val left = label(tp.left)

    left + label(tp.right)
  case _ => "other"
val after = if ready then 1 else 0
'''
        self.assertEqual([("label", 1, 8, 4)], bodies(source))

    def test_a_local_function_is_nested_in_the_indented_body(self):
        source = '''object Reader:
  def total(lines: List[String]): Int =
    def parse(line: String): Int =
      val text = line.trim
      if text.isEmpty then 0 else text.toInt
    val limit = if strict then 10 else 20
    inline def capped(n: Int): Int = if n > limit then limit else n
    lines.map(parse).map(capped).sum
  def count(lines: List[String]): Int = lines.size
'''
        self.assertEqual(
            [("parse", 3, 5, 2), ("capped", 7, 7, 2), ("total", 2, 8, 2), ("count", 9, 9, 1)],
            bodies(source))

    def test_a_branch_after_a_local_function_belongs_to_the_outer_body(self):
        source = '''def run(ready: Boolean, retry: Boolean): Any =
  if ready then
    def twice(n: Int): Int = n * 2
    twice(4)
  else if retry then
    def half(n: Int): Int = n / 2
  else 0
def stop(): Unit = ()
'''
        self.assertEqual(
            [("twice", 3, 3, 1), ("half", 6, 6, 1), ("run", 1, 7, 3), ("stop", 8, 8, 1)],
            bodies(source))

    def test_a_local_member_without_parameters_counts_in_the_outer_body(self):
        source = '''def width(n: Int): Int =
  def base = if n > 0 then n else 1
  val factor = 2
  base * factor
def height(n: Int): Int = n
'''
        self.assertEqual([("width", 1, 4, 2), ("height", 5, 5, 1)], bodies(source))

    def test_methods_of_a_local_class(self):
        source = '''def build(n: Int): Shape =
  class Square extends Shape:
    def area(): Int = n * n
    def name(): String =
      val prefix = "square"
      prefix + n
  trait Named { def id(): Int; val kind = 1 }
  Square()
val next = 1
'''
        self.assertEqual([("area", 3, 3, 1), ("name", 4, 6, 1), ("build", 1, 8, 1)], bodies(source))

    def test_an_operator_at_a_line_break_continues_the_body(self):
        source = '''class Finder {
  def find(name: String): Either[String, File] =
    files filter (_ hasName name) map (Right(_)) getOrElse
      Left(if (name.isEmpty) "no name" else name)
  def isRecovery(sel: Select): Boolean =
    sel.isSynthetic
      && sel.name == unknown
    || sel.isError
  val after = if (ready) 1 else 0
}
'''
        self.assertEqual([("find", 2, 4, 2), ("isRecovery", 5, 8, 3)], bodies(source))

    def test_statements_of_the_class_after_a_method_on_its_line(self):
        source = '''class Task { def run(n: Int): Int = n
    val limit = if (strict) 1 else 2
    def stop(n: Int): Int = n }
'''
        self.assertEqual([("run", 1, 1, 1), ("stop", 3, 3, 1)], bodies(source))

    def test_a_body_that_ends_in_a_block(self):
        source = '''object Worker {
  def add(level: Int): Unit =
    if (magic) {
      raise(level)
    } else {
      addCode()
    }
    imports.clear()
  def size(): Int = {
    imports.size
  }
}
'''
        self.assertEqual([("add", 2, 8, 2), ("size", 9, 11, 1)], bodies(source))

    def test_a_semicolon_in_an_indented_body(self):
        source = '''def bump(key: String): Int =
  var next = 1; next += key.size
  if next > 9 then 9 else next
def reset(n: Int): Int = n; val limit = if strict then 1 else 2
'''
        self.assertEqual([("bump", 1, 3, 2), ("reset", 4, 4, 1)], bodies(source))

    def test_a_local_function_after_a_line_that_ends_in_a_string(self):
        source = '''def report(line: String): String =
  val indent = "    "
  def strip(text: String): String = text.replace("#", "")
  def pad(text: String): String = if text.isEmpty then indent else text
  pad(strip(line))
'''
        self.assertEqual([("strip", 3, 3, 1), ("pad", 4, 4, 2), ("report", 1, 5, 1)], bodies(source))

    def test_a_local_function_at_the_end_of_the_file(self):
        source = '''def tupled(f: Handler): Handler =
  new Handler:
    def close(n: Int): Int = n
    def run(n: Int): Int = if n > 0 then n else 0'''
        self.assertEqual([("close", 3, 3, 1), ("run", 4, 4, 2), ("tupled", 1, 4, 1)], bodies(source))

    def test_a_leading_operator_before_the_column_of_the_body(self):
        source = '''def index(isGiven: Boolean): Int =
    (if isGiven then 1 else 0)
  + (if isPure then 2 else 0)
def next(): Int = 1
'''
        self.assertEqual([("index", 1, 3, 3), ("next", 4, 4, 1)], bodies(source))

    def test_a_case_without_a_body_at_the_end(self):
        source = '''object Log:
  def write(level: Level): Unit = level match
    case Warning => print("warning")
    case Silent =>
  val limit = if strict then 1 else 2
'''
        self.assertEqual([("write", 2, 4, 3)], bodies(source))

    def test_a_declaration_with_one_more_space_than_the_method_before_it(self):
        source = '''class Profiler {
  def before(id: Int): Int = id
   inline def after(id: Int): Int = if (id > 0) id else 0

  def traced(id: Int): Int =
      try run(id)
      finally close(id)
    val limit = if (strict) 1 else 2
}
'''
        self.assertEqual([("before", 2, 2, 1), ("after", 3, 3, 2), ("traced", 5, 7, 1)], bodies(source))

    def test_a_line_after_a_block_comment_that_ends_on_it(self):
        source = '''def first(n: Int): Int =
  start(n) /* the
  first */ if ready then 1 else 2
def second(n: Int): Int =
  start(n) /* the
*/ def third(n: Int): Int = n
'''
        self.assertEqual([("first", 1, 3, 2), ("second", 4, 5, 1), ("third", 6, 6, 1)], bodies(source))

    def test_a_directive_before_the_outer_method_does_not_forgive_the_nested_one(self):
        for name, source in (
                ('before the signature', '''// #lizard forgives
def total(orders: List[Order]) =
  val fee = 4
  def price(order: Order) = order.price + fee
  def tax(order: Order) = order.price / 5
  orders.map(price).sum
'''),
                ('in the signature', '''def total(orders: List[Order]) = // #lizard forgives
  val fee = 4

  def price(order: Order) = order.price + fee
  def tax(order: Order) = order.price / 5
  orders.map(price).sum
''')):
            with self.subTest(name):
                self.assertEqual([("price", 4, 4, 1), ("tax", 5, 5, 1)], bodies(source))

    def test_a_directive_before_the_nested_method_forgives_only_that_one(self):
        source = '''def total(orders: List[Order]) =
  val fee = 4
  // #lizard forgives
  def price(order: Order) = order.price + fee
  orders.map(price).sum
'''
        self.assertEqual([("total", 1, 5, 1)], bodies(source))

    def test_a_directive_after_a_body_forgives_the_next_method(self):
        for name, body, end in (
                ('indented body', '\n  val fee = 4\n  fee', 3),
                ('body on the next line', '\n  4', 2),
                ('body on the same line', ' 4', 1)):
            for separator in ('\n', '\n\n'):
                with self.subTest(name, separator=separator):
                    source = ('def fee(order: Order) =' + body + separator
                              + '// #lizard forgives\ndef tax(order: Order) = 5\n')
                    self.assertEqual([("fee", 1, end, 1)], bodies(source))

    def test_a_directive_in_the_last_lines_of_a_body_forgives_that_body(self):
        source = '''object Orders:
  def fee(order: Order) =
    val base = 4
    // #lizard forgives
    base

  def tax(order: Order) = 5
'''
        self.assertEqual([("tax", 7, 7, 1)], bodies(source))

    def test_the_do_of_a_loop_without_parentheses_needs_no_while(self):
        for head in ('while left < 9 do', 'while (left < 9) && open do', 'for order <- orders do',
                     'while\n      left < 9\n    do'):
            with self.subTest(head):
                source = f'''def drain(orders: List[Order]): Unit =
  var left = 0
  def step(): Unit =
    {head} left += 1
    left -= 1
  while left > 0 do step()
'''
                last = source.count('\n')
                self.assertEqual(
                    [("step", 3, last - 1), ("drain", 1, last)], [body[:3] for body in bodies(source)])

    def test_a_directive_forgives_the_last_method_of_the_file_next_to_the_global_code(self):
        for name, method in (
                ('one line', 'def fee(order: Order) = if order.paid then 0 else 4\n'),
                ('indented body', 'def fee(order: Order) =\n  val base = 4\n  base\n'),
                ('braces', 'def fee(order: Order) = {\n  4\n}\n')):
            with self.subTest(name):
                self.assertEqual(
                    [("*global*", set())], forgiven_metrics('// #lizard forgives\n' + method))
                self.assertEqual(
                    ("fee", {'cyclomatic_complexity'}),
                    forgiven_metrics('// #lizard forgives(cyclomatic_complexity)\n' + method)[0])

    def test_a_directive_before_the_outer_method_when_a_nested_one_ends_the_file(self):
        source = '''// #lizard forgives
def total(orders: List[Order]) =
  val fee = 4
  def price(order: Order) = order.price + fee
'''
        self.assertEqual([("price", set()), ("*global*", set())], forgiven_metrics(source))

    def test_a_directive_before_a_local_member_that_is_no_function(self):
        for name, member in (
                ('without parameters', '  // #lizard forgives\n  def fee = 4\n'),
                ('without a body', '  trait Priced:\n    // #lizard forgives\n    def price(): Int\n')):
            with self.subTest(name):
                source = ('def total(orders: List[Order]) =\n  val base = 4\n' + member
                          + '  def tax(order: Order) = order.price / 5\n  orders.map(tax).sum\n')
                self.assertEqual(["tax", "total"], [body[0] for body in bodies(source)])

    def test_an_indented_line_after_a_complete_body_on_the_signature_line(self):
        source = '''object Orders {
  def fee() = 1
    println(if ready then 1 else 2)
  def tax() = if ready then 1
    else 2
    println(if ready then 1 else 2)
  def next() = 0
}
'''
        self.assertEqual([("fee", 2, 2, 1), ("tax", 4, 5, 2), ("next", 7, 7, 1)], bodies(source))

    def test_a_block_that_starts_after_the_signature_line(self):
        for head, complexity in (
                ('if (ready)', 2), ('if ready then', 2), ('for (order <- orders)', 2), ('new Order:', 1),
                ('orders.map: order =>', 1), ('try', 1), ('(order: Order) ?=>', 1)):
            with self.subTest(head):
                source = 'def fee(): Any = ' + head + '\n  start()\n  stop()\ndef next() = 0\n'
                self.assertEqual([("fee", 1, 3, complexity), ("next", 4, 4, 1)], bodies(source))

    def test_enumerators_after_the_signature_line(self):
        source = '''def fee(): Option[Int] = for
    order <- current
    if order.open
yield
    val base = 4
    base
def next() = 0
'''
        self.assertEqual([("fee", 1, 6, 3), ("next", 7, 7, 1)], bodies(source))

    def test_an_operator_at_a_line_start_after_the_signature_line(self):
        for operator in ('+', '&&', '++', '|>'):
            with self.subTest(operator):
                source = ('def fee() = base(4)\n    .total\n    ' + operator
                          + ' (if ready then 1 else 2)\ndef next() = 0\n')
                first, last = bodies(source)
                self.assertEqual((("fee", 1, 3), ("next", 4, 4)), (first[:3], last[:3]))

    def test_a_result_type_that_continues_on_a_line_with_less_indentation(self):
        for rest in ('| String = 1', '& Matchable = 1', '=> Int = identity', '?=> Int = 1',
                     '=:= Int = summon[Int =:= Int]', '*: EmptyTuple = 1 *: EmptyTuple',
                     '\u2295 String = combine', '.type = Int'):
            with self.subTest(rest):
                source = 'object A {\n  def fee(): Int\n' + rest + '\n  def next() = 0\n}\n'
                self.assertEqual([("fee", 2, 3, 1), ("next", 4, 4, 1)], bodies(source))

    def test_a_statement_after_the_operand_of_an_operator_at_a_line_end(self):
        for head in ('base +', 'base ||', 'base.'):
            with self.subTest(head):
                source = ('def fee() = ' + head + '\n    rate\n    println(if ready then 1 else 2)\n'
                          'def next() = 0\n')
                self.assertEqual([("fee", 1, 2), ("next", 4, 4)], [body[:3] for body in bodies(source)])

    def test_a_deeper_line_after_a_block_that_ended(self):
        for end in ('else stop()', 'catch case _ => stop()'):
            with self.subTest(end):
                head = 'if (ready)' if end.startswith('else') else 'try'
                source = ('def fee() = ' + head + '\n    start()\n' + end + '\n    println("done")\n'
                          'def next() = 0\n')
                self.assertEqual([("fee", 1, 3), ("next", 5, 5)], [body[:3] for body in bodies(source)])

    def test_an_end_marker_closes_the_body(self):
        for body, marker in (
                ('try send()\n  catch case _ => stop()', 'try'), ('rate match\n    case _ => 1', 'match'),
                ('if ready then\n    start()', 'if'), ('while ready do\n    start()', 'while')):
            with self.subTest(marker):
                source = ('object A {\n  def fee() =\n  ' + '  ' + body.replace('\n', '\n  ') + '\n    end ' + marker
                          + '\n  val size = if ready then 1 else 0\n  def next() = 0\n}\n')
                last = 4 + body.count('\n')
                self.assertEqual([("fee", 2, last), ("next", last + 2, last + 2)],
                                 [body[:3] for body in bodies(source)])

    def test_a_tuple_after_an_end_marker(self):
        source = 'def fee() =\n  if ready then\n    start()\n  end if\n  (base, rate)\nval size = 1\ndef next() = 0\n'
        self.assertEqual([("fee", 1, 5), ("next", 7, 7)], [body[:3] for body in bodies(source)])

    def test_a_brace_after_a_local_method_without_a_body(self):
        source = '''def fee() =
  locally {
    trait T:
      def id(): Int
  }
def next() = 0
'''
        self.assertEqual([("fee", 1, 5, 1), ("next", 6, 6, 1)], bodies(source))

    def test_a_match_on_a_value_named_end(self):
        source = 'def fee(end: Int) = end match\n  case 0 => 1\n  case _ => 2\ndef next() = 0\n'
        self.assertEqual([("fee", 1, 3, 3), ("next", 4, 4, 1)], bodies(source))

    def test_a_parenthesis_at_the_line_start_after_a_condition_opens_no_block(self):
        source = 'def fee() = while (ready)\n    (base + rate).send()\n    stop()\ndef next() = 0\n'
        self.assertEqual([("fee", 1, 2, 2), ("next", 4, 4, 1)], bodies(source))

    def test_a_body_that_ends_with_a_local_method_after_a_condition(self):
        source = '''def tax() = if (ready) 1 else 2
def fee() =
  def rate() = base(1)
def next() = 0
'''
        self.assertEqual([("tax", 1, 1, 2), ("rate", 3, 3, 1), ("fee", 2, 3, 1), ("next", 4, 4, 1)],
                         bodies(source))

    def test_a_negated_statement_after_a_complete_body_on_the_signature_line(self):
        source = 'def enabled() = true\n    !enabled() && enabled()\ndef next() = 0\n'
        self.assertEqual([("enabled", 1, 1, 1), ("next", 3, 3, 1)], bodies(source))

    def test_a_negated_statement_after_a_local_method_without_a_body(self):
        source = 'def fee() =\n  trait T:\n    def id(): Int\n  !ready && open\ndef next() = 0\n'
        self.assertEqual([("fee", 1, 4, 2), ("next", 5, 5, 1)], bodies(source))

    def test_a_directive_in_a_signature_before_the_equals_sign(self):
        source = '''object A {
  def fee(): Int
    // #lizard forgives
    = 1
  def next() = 0
}
'''
        self.assertEqual([("next", 5, 5, 1)], bodies(source))

    def test_a_local_method_whose_result_type_is_a_literal(self):
        for literal in ('"abc"', "'a'", '42', '1.5', 'true'):
            with self.subTest(literal):
                source = 'def fee() =\n  trait T:\n    def id(): ' + literal + '\n  if true then 42 else 0\n'
                self.assertEqual([("fee", 1, 4, 2)], bodies(source))

    def test_a_directive_after_a_local_method_without_a_body(self):
        for name, end, expected in (
                ('next member', '    // #lizard forgives\n    def tax(order: Order) = 5\n', ["total"]),
                ('next method', '// #lizard forgives\ndef tax(order: Order) = 5\n', ["total"])):
            with self.subTest(name):
                source = 'def total() =\n  trait Priced:\n    def price(): Int\n' + end
                self.assertEqual(expected, [body[0] for body in bodies(source)])

    def test_an_expression_after_a_local_method_without_a_body(self):
        for result in ('42', '"none"', '(4, 2)', '-1', '`type`', '!ready'):
            for end in ('', '\n', '\ndef tax(order: Order) = 5\n'):
                with self.subTest(result, end=end):
                    source = 'def total() =\n  trait Priced:\n    def price(): Int\n  ' + result + end
                    self.assertEqual(("total", 1, 4, 1), bodies(source)[0])

    def test_a_local_method_without_a_body_at_the_end_of_the_file(self):
        source = '''def total() =
  trait Priced:
    def price(): Int
'''
        self.assertEqual([("total", 1, 3, 1)], bodies(source))

    def test_an_indented_method_on_the_first_line_of_the_file(self):
        source = '''  def fee(order: Order): Int = if order.paid then 0
  else 4
  def tax(order: Order): Int = 5
'''
        self.assertEqual([("fee", 1, 2, 2), ("tax", 3, 3, 1)], bodies(source))

    def test_the_do_of_a_do_while_after_a_loop_in_an_else_branch(self):
        for loop in ('while (open) drop()', 'while (open) { drop() }', 'for (order <- orders) drop()'):
            for start, indent in ((' ', ''), ('\n  ', '  ')):
                with self.subTest(loop, indent=indent):
                    body = 'if (ready) ' + loop + ' else do step()\n' + indent + 'while (left > 0)\n'
                    source = 'def drain() =' + start + body + 'def next() = 0\n'
                    last = source.count('\n')
                    self.assertEqual([("drain", 1, last - 1, 5), ("next", last, last, 1)], bodies(source))


def forgiven_metrics(source):
    analyzer = FileAnalyzer(get_extensions(['outside']))
    return [(f.name, f.forgiven_metrics)
            for f in analyzer.analyze_source_code('a.scala', source).function_list]

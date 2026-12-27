import unittest

from lizard import FileAnalyzer, get_extensions


METRICS = {'ND': 'max_nesting_depth', 'NS': 'max_nested_structures'}


def nesting(source, extensions=('ND', 'NS')):
    analyzer = FileAnalyzer(get_extensions(list(extensions)))
    return [(f.name,) + tuple(getattr(f, METRICS[name]) for name in sorted(extensions))
            for f in analyzer.analyze_source_code('a.scala', source).function_list]


class TestScalaStatementNesting(unittest.TestCase):

    def test_one_line_methods_do_not_nest_in_each_other(self):
        source = '''class Switch {
  def ifOnYield[T](action: => T): Option[T] = if (isOn.get) Some(action) else None

  def ifOffYield[T](action: => T): Option[T] = if (!isOn.get) Some(action) else None

  def ifLocked[T](action: => T): Option[T] = if (lock.isHeld) Some(action) else None
}'''
        self.assertEqual([('ifOnYield', 1, 1), ('ifOffYield', 1, 1), ('ifLocked', 1, 1)], nesting(source))

    def test_sibling_statements_without_braces(self):
        for name, body in (
                ('same line', '''
    if (order.paid) ship(order)
    if (order.late) refund(order)
    while (order.open) poll(order)'''),
                ('next line', '''
    if (order.paid)
      ship(order)
    if (order.late)
      refund(order)
    for (item <- order.items)
      pack(item)'''),
                ('values', '''
    val fee = if (order.late) 5 else 0
    val tax = if (order.paid) 1 else 0
    if (fee > tax) refund(order)'''),
                ('after a block', '''
    if (order.paid) { ship(order) }
    if (order.late) refund(order)
    if (order.open) { poll(order) }''')):
            with self.subTest(name):
                source = 'object Orders {\n  def process(order: Order): Unit = {' + body + '\n  }\n}'
                self.assertEqual([('process', 1, 1)], nesting(source))

    def test_braceless_bodies_still_nest(self):
        source = '''object Orders {
  def process(order: Order): Unit = {
    if (order.paid)
      for (item <- order.items)
        if (item.ready)
          pack(item)
    if (order.late) refund(order)
  }
}'''
        self.assertEqual([('process', 3, 3)], nesting(source))

    def test_a_statement_goes_on_over_a_line_break(self):
        for name, head in (
                ('operator at the line end', 'if (paid) total +\n      '),
                ('operator at the line start', 'if (paid) total\n      + '),
                ('member at the line start', 'if (paid) items\n      .map(price)\n      .fold(0)(add) + '),
                ('body on the next line', 'if (paid)\n      '),
                ('else on the next line', 'if (paid) total\n    else '),
                ('operator at the same indentation', 'if (paid) total\n    | '),
                ('plus at the same indentation', 'if (paid) total\n    + '),
                ('minus at the same indentation', 'if (paid) total\n    - '),
                ('two signs at the same indentation', 'if (paid) items\n    ++ '),
                ('arrow at the same indentation', 'if (paid) total\n    -> '),
                ('inequality at the same indentation', 'if (paid) total\n    != '),
                ('tilde arrow at the same indentation', 'if (paid) total\n    ~> '),
                ('body at the same indentation', 'if (paid)\n    '),
                ('condition at the same indentation', 'if\n    (paid) '),
                ('word operator at the line end', 'if (paid) total max\n      '),
                ('operand at the same indentation', 'if (paid) total +\n    '),
                ('arguments on their own lines', 'if (paid) add(\n      fee,\n      tax) + '),
                ('string over two lines', 'if (paid) text indexOf """a\n    b""" + ')):
            with self.subTest(name):
                source = ('object Orders {\n  def due(paid: Boolean, late: Boolean): Int = {\n    '
                          + head + '(if (late) { if (total > 9) 5 else 1 } else 0)\n  }\n}')
                braced = ('object Orders {\n  def due(paid: Boolean, late: Boolean): Int = {\n    '
                          + ' '.join(head.split()) + ' (if (late) { if (total > 9) 5 else 1 } else 0)\n  }\n}')
                self.assertEqual(nesting(braced), nesting(source))

    def test_each_operator_at_a_line_start_continues_the_statement(self):
        for operator in ('&', '&&', '|', '*', '/', '%', '<', '>', '==', '^', '::', '#::', '\\\\'):
            with self.subTest(operator):
                source = '''object Orders {
  def due(paid: Boolean, late: Boolean) = {
    if (paid) total
    ''' + operator + ''' (if (late) 5 else 0)
  }
}'''
                self.assertEqual(('due', 2), nesting(source)[0][:2])

    def test_a_prefix_operator_starts_a_statement(self):
        for sign in '+-!~':
            with self.subTest(sign):
                source = '''object Orders {
  def due(paid: Boolean, late: Boolean): Int = {
    if (paid) log("paid")
    ''' + sign + '''(if (late) 5 else 0)
  }
}'''
                self.assertEqual([('due', 1, 1)], nesting(source))

    def test_an_unimplemented_value_is_a_statement(self):
        source = '''object Orders {
  def due(paid: Boolean, late: Boolean): Int = {
    if (paid) log("paid")
    ???
    if (late) 5 else 0
  }
}'''
        self.assertEqual([('due', 1, 1)], nesting(source))

    def test_the_order_of_the_extensions_does_not_matter(self):
        source = '''object Orders {
  def process(order: Order): Unit = {
    if (order.paid) ship(order)
    if (order.late) refund(order)
  }
}'''
        self.assertEqual([('process', 1, 1)], nesting(source, ['NS', 'ND']))

    def test_values_in_a_lambda_in_parentheses(self):
        source = '''object Orders {
  def fees(orders: List[Order]): List[Int] = {
    orders.map(order => {
      val fee = if (order.late) 5 else 0
      val tax = if (order.paid) 1 else 0
      fee + tax
    })
  }
}'''
        self.assertEqual([('fees', 1, 1)], nesting(source))

    def test_sibling_statements_in_a_lambda_in_parentheses(self):
        for name, body in (
                ('braces', '''
    future.whenComplete((order, error) => {
      if (order != null) ship(order)
      if (error != null) log(error)
    })'''),
                ('indentation', '''
    future.whenComplete((order, error) =>
      if order != null then ship(order)
      if error != null then log(error))''')):
            with self.subTest(name):
                source = 'object Orders {\n  def process(future: Future): Unit = {' + body + '\n  }\n}'
                self.assertEqual([('process', 1, 1)], nesting(source))

    def test_an_else_does_not_reach_the_next_statement(self):
        source = '''object Orders {
  def process(order: Order): Unit = {
    val fee = if (order.late) 5 else 0
    if (fee > 0) { if (order.paid) refund(order) }
  }
}'''
        self.assertEqual([('process', 2, 2)], nesting(source))

    def test_an_else_if_condition_over_a_line_break(self):
        for rest in ('\n    then', '\n      then', '\n      && order.paid then', '\n    && order.paid\n    then',
                     '\n      || order.paid then', '\n    || order.paid\n    then', ' &&\n      order.paid\n    then'):
            for extensions in (('ND', 'NS'), ('NS', 'ND')):
                with self.subTest(rest=rest, extensions=extensions):
                    source = '''object Orders {
  def process(order: Order): Unit = {
    if order.open then
      ship(order)
    else if order.late''' + rest + '''
      if order.paid then refund(order)
    if order.closed then log(order)
  }
  def next(order: Order) = if order.open then 1 else 0
}'''
                    joined = source.replace(rest, ' ' + ' '.join(rest.split()))
                    self.assertEqual([('process', 2, 2), ('next', 1, 1)], nesting(joined, extensions))
                    self.assertEqual(nesting(joined, extensions), nesting(source, extensions))

    def test_a_condition_that_continues_after_its_parentheses(self):
        for head, start in (('if', 'then'), ('if (order.open) { ship(order) } else if', 'then'), ('while', 'do')):
            for condition in '(order.late)', '(order.late\n      )':
                for rest in ('\n      && order.paid\n    ', '\n      || order.paid\n    ', '\n      && order.paid ',
                             '\n      && order.paid\n      || order.closed\n    ',
                             ' // late\n      && order.paid // paid\n    '):
                    for extensions in (('ND', 'NS'), ('NS', 'ND'), ('ND',)):
                        with self.subTest(head=head, condition=condition, rest=rest, extensions=extensions):
                            source = '''object Orders {
  def process(order: Order): Unit = {
    ''' + head + ' ' + condition + rest + start + '''
      log(order)
      if order.paid then refund(order)
    if order.closed then log(order)
  }
  def next(order: Order) = if order.open then 1 else 0
}'''
                            joined = source.replace(
                                rest, ' ' + ' '.join(rest.replace('// late', '').replace('// paid', '').split()) + ' ')
                            self.assertEqual([('process', 2), ('next', 1)],
                                             [found[:2] for found in nesting(joined, extensions)])
                            self.assertEqual(nesting(joined, extensions), nesting(source, extensions))

    def test_a_body_after_the_parentheses_of_a_condition(self):
        for first in '-order.fee', '!order.paid', 'order.paid', '(order.paid)', '{ order.paid }':
            for extensions in (('ND', 'NS'), ('NS', 'ND')):
                with self.subTest(first=first, extensions=extensions):
                    source = '''object Orders:
  def process(order: Order) =
    if (order.late)
      ''' + first + '''
      if order.paid then refund(order)
    if order.closed then log(order)
  def next(order: Order) = if order.open then 1 else 0
'''
                    self.assertEqual([('process', 2, 2), ('next', 1, 1)], nesting(source, extensions))

    def test_the_statement_after_an_else_if(self):
        for name, branch in (
                ('body on the same line', 'else if (order.late) refund(order)'),
                ('body on the next line', 'else if (order.late)\n      refund(order)'),
                ('then', 'else if order.late then refund(order)'),
                ('then on the next line', 'else if order.late\n    then refund(order)'),
                ('operator in the body', 'else if (order.late) order.paid\n      && refund(order)'),
                ('else', 'else if (order.late) refund(order)\n    else log(order)')):
            for statement in ('if (order.closed) log(order)', '-(if (order.closed) 1 else 0)',
                              '!(if (order.closed) true else false)'):
                for first in 'ship(order)', '{ ship(order) }':
                    for extensions in (('ND', 'NS'), ('NS', 'ND'), ('ND',)):
                        with self.subTest(name, statement=statement, first=first, extensions=extensions):
                            source = '''object Orders {
  def process(order: Order) = {
    if (order.open) ''' + first + '''
    ''' + branch + '''
    ''' + statement + '''
  }
  def next(order: Order) = if (order.open) 1 else 0
}'''
                            self.assertEqual([('process', 1), ('next', 1)],
                                             [found[:2] for found in nesting(source, extensions)])

    def test_a_statement_that_looks_continued_after_an_else_if(self):
        for name, line_break, statement in (
                ('operator after a blank line', '\n\n    ', '- (if (order.closed) 1 else 0)'),
                ('do while', '\n    ', 'do log(order) while (order.closed)'),
                ('more indentation', '\n      ', 'if (order.closed) log(order)')):
            for branch in 'else if (order.late) refund(order)', 'else if (order.late && order.paid) refund(order)':
                for end in line_break, ';' + line_break, '; ':
                    for extensions in (('ND', 'NS'), ('NS', 'ND'), ('ND',)):
                        with self.subTest(name, branch=branch, end=end, extensions=extensions):
                            source = '''object Orders {
  def process(order: Order) = {
    if (order.open) { ship(order) } ''' + branch + end + statement + '''
  }
  def next(order: Order) = if (order.open) 1 else 0
}'''
                            self.assertEqual([('process', 1), ('next', 1)],
                                             [found[:2] for found in nesting(source, extensions)])

    def test_cases_at_the_indentation_of_their_match(self):
        for before in ('order.state match', 'try { ship(order) } catch'):
            with self.subTest(before):
                source = '''object Orders:
  def process(order: Order): Unit =
    if order.open then ''' + before + '''
    case Paid =>
    case Lost => if order.late then refund(order)
    case Sent =>
      if order.late then log(order)
    if order.ready then
      if order.paid then ship(order)
'''
                braced = source.replace(before, before + ' {').replace('log(order)\n', 'log(order) }\n')
                self.assertEqual(nesting(braced), nesting(source))

    def test_sibling_cases_do_not_nest_in_each_other(self):
        source = '''object Orders {
  def label(order: Order): String = order.state match {
    case Paid => if (order.late) "late" else "paid"
    case Lost =>
    case Open => if (order.late) "due" else "open"
    case Sent =>
      if (order.late) "slow" else "sent"
  }
}'''
        self.assertEqual([('label', 2, 1)], nesting(source))

    def test_an_indented_body_counts_like_a_braced_one(self):
        for name, indented, braced in (
                ('if', '''
    if order.paid then
      log(order)
      if order.late then
        refund(order)
        while (order.open)
          poll(order)
      ship(order)
    if order.open then poll(order)
''', '''
    if (order.paid) {
      log(order)
      if (order.late) {
        refund(order)
        while (order.open) {
          poll(order)
        }
      }
      ship(order)
    }
    if (order.open) { poll(order) }
'''), ('then on its own line', '''
    if order.paid
      && order.late
    then
      if order.ready then ship(order)
      if order.open then poll(order)
    if order.sent then log(order)
''', '''
    if (order.paid && order.late) {
      if (order.ready) { ship(order) }
      if (order.open) { poll(order) }
    }
    if (order.sent) { log(order) }
'''), ('else', '''
    if order.paid then
      ship(order)
    else if order.late then
      refund(order)
    else
      if order.ready then log(order)
      if order.sent then close(order)
      if order.open then
        poll(order)
''', '''
    if (order.paid) {
      ship(order)
    } else if (order.late) {
      refund(order)
    } else {
      if (order.ready) { log(order) }
      if (order.sent) { close(order) }
      if (order.open) {
        poll(order)
      }
    }
'''), ('try', '''
    try
      log(order)
      if order.paid then
        ship(order)
    catch
      case e: IOException =>
        log(e)
        if order.late then
          refund(order)
      case e: SQLException => if order.sent then log(e)
    finally
      if order.late then log(order)
      if order.sent then close(order)
    if order.open then
      poll(order)
''', '''
    try {
      log(order)
      if (order.paid) {
        ship(order)
      }
    } catch {
      case e: IOException => {
        log(e)
        if (order.late) {
          refund(order)
        }
      }
      case e: SQLException => if (order.sent) { log(e) }
    } finally {
      if (order.late) { log(order) }
      if (order.sent) { close(order) }
    }
    if (order.open) {
      poll(order)
    }
'''), ('for', '''
    for (item <- order.items)
      if item.ready then pack(item)
      if item.last then
        ship(order)
    if order.open then
      poll(order)
''', '''
    for (item <- order.items) {
      if (item.ready) { pack(item) }
      if (item.last) {
        ship(order)
      }
    }
    if (order.open) {
      poll(order)
    }
'''), ('for yield', '''
    for item <- order.items yield
      if item.ready then pack(item)
      if item.last then ship(order)
    if order.open then poll(order)
''', '''
    for (item <- order.items) yield {
      if (item.ready) { pack(item) }
      if (item.last) { ship(order) }
    }
    if (order.open) { poll(order) }
'''), ('value', '''
    if order.open then
      val fee =
        if order.late then log(order)
        if order.paid then 5 else 3
      if fee > 4 then poll(order)
''', '''
    if (order.open) {
      val fee = {
        if (order.late) { log(order) }
        if (order.paid) { 5 } else { 3 }
      }
      if (fee > 4) { poll(order) }
    }
'''), ('argument', '''
    if order.open then
      retry(order):
        if order.late then log(order)
        if order.paid then ship(order)
      if order.sent then poll(order)
''', '''
    if (order.open) {
      retry(order) {
        if (order.late) { log(order) }
        if (order.paid) { ship(order) }
      }
      if (order.sent) { poll(order) }
    }
'''), ('empty cases', '''
    order.state match
      case Paid =>
      case Open =>
        if order.late then
          refund(order)
      case Sent =>
    if order.open then
      poll(order)
''', '''
    order.state match {
      case Paid =>
      case Open => {
        if (order.late) {
          refund(order)
        }
      }
      case Sent =>
    }
    if (order.open) {
      poll(order)
    }
''')):
            with self.subTest(name):
                following = '\n  def next(order: Order): Int = if (order.paid) 1 else 0\n'
                self.assertEqual(
                    nesting('object Orders {\n  def process(order: Order): Unit = {' + braced
                            + '  }' + following + '}'),
                    nesting('object Orders:\n  def process(order: Order): Unit =' + indented + following))

    def test_an_indented_loop_body_after_do(self):
        for name, head in (
                ('same line', 'for order <- orders do'),
                ('own line', 'while\n      poll(orders)\n      orders.nonEmpty\n    do')):
            with self.subTest(name):
                source = '''object Orders:
  def process(orders: List[Order]): Unit =
    ''' + head + '''
      if order.paid then ship(order)
      if order.late then refund(order)
    if orders.isEmpty then close()
'''
                self.assertEqual([('process', 2)], [item[:2] for item in nesting(source)])

    def test_a_branch_in_an_indented_loop_head(self):
        for name, first in (('branch', ''), ('group', '(queue.first).send()\n    ')):
            with self.subTest(name):
                source = '''def drain(queue: Queue, closed: Boolean): Unit =
  while
    ''' + first + '''if closed then
      queue.close()
    else if (if queue.full then closed else queue.open) then queue.trim()
    queue.nonEmpty
  do ()
'''
                self.assertEqual(('drain', 3), nesting(source)[0][:2])

    def test_the_body_and_the_end_of_a_structure_with_an_indented_head(self):
        for name, head, start in (
                ('while', 'while', 'do'), ('if', 'if', 'then'), ('for', 'for', 'do')):
            with self.subTest(name):
                condition = 'item <- queue.items' if name == 'for' else 'queue.open'
                source = 'def drain(queue: Queue): Unit =\n  ' + head + '''
    ''' + condition + '''
  ''' + start + '''
    if queue.full then queue.trim()
  if queue.closed then log("closed")
  if queue.empty then log("empty")
'''
                self.assertEqual(('drain', 2), nesting(source)[0][:2])

    def test_an_end_marker_opens_no_head(self):
        for name, line in (('statement', ''), ('group', '(queue.first, queue.last)\n  ')):
            with self.subTest(name):
                source = '''def drain(queue: Queue): Unit =
  if queue.full then
    queue.trim()
  end if
  ''' + line + '''if queue.closed then log("closed")
'''
                self.assertEqual([('drain', 1, 1)], nesting(source))

    def test_an_indented_head_on_the_line_of_its_brace(self):
        source = '''def drain(queue: Queue): Unit = { while
    if queue.full then queue.trim()
    queue.open
  do ()
  if queue.closed then log("closed")
}
'''
        self.assertEqual(('drain', 2), nesting(source)[0][:2])

    def test_an_indented_lambda(self):
        for arrow in ('=>', '?=>'):
            with self.subTest(arrow):
                source = '''object Orders:
  def process(orders: List[Order]): Unit =
    orders.map: order ''' + arrow + '''
      if order.paid then ship(order)
      if order.late then refund(order)
    if orders.isEmpty then close()
'''
                self.assertEqual([('process', 1, 1)], nesting(source))

    def test_an_indented_lambda_in_an_argument(self):
        source = '''object Orders:
  def process(orders: List[Order]): Unit =
    orders.map(order =>
      if order.paid then
        ship(order)
      if order.late then
        refund(order))
    if orders.isEmpty then
      close()
'''
        self.assertEqual([('process', 1, 1)], nesting(source))

    def test_a_case_on_the_line_of_its_brace(self):
        source = '''object Orders {
  def process(orders: List[Order]): Unit = {
    orders.map { case Order(item, late) =>
      log(item)
      if (late) refund(item)
      if (item.ready) ship(item)
    }
    orders.head match { case Order(item, true) => if (item.ready) ship(item)
                        case Order(item, _) => if (item.ready) pack(item) }
  }
}'''
        self.assertEqual([('process', 2, 1)], nesting(source))

    def test_extension_methods_do_not_nest_in_each_other(self):
        source = '''object Orders:
  extension (
    order: Order
  )
    def isLate: Boolean = if order.paid then false else order.late
    def due(rate: Int): Int = if order.late then rate else 0
    def tax(rate: Int): Int = if order.paid then rate else 0
  def total(rate: Int): Int = if rate > 0 then rate else 0
'''
        self.assertEqual([('due', 1, 1), ('tax', 1, 1), ('total', 1, 1)], nesting(source))

    def test_a_brace_ends_the_last_statement_before_it(self):
        source = '''object Orders {
  def process(orders: List[Order]): Unit = {
    orders.foreach { order => if (order.late) refund(order) }; if (orders.isEmpty) close()
  }
}'''
        braced = source.replace('refund(order)', '{ refund(order) }').replace('close()', '{ close() }')
        self.assertEqual(nesting(braced), nesting(source))

    def test_a_block_ends_the_arguments_and_cases_in_it(self):
        source = '''object Orders:
  def process(order: Order): Unit =
    log(order.state match
      case Paid => 1
      case Open => 2)
    if order.late then refund(order)
'''
        braced = source.replace('match', 'match {').replace('2)', '2 })')
        self.assertEqual(nesting(braced), nesting(source))

    def test_a_statement_after_a_block_that_ends_with_an_operator(self):
        source = '''object Orders:
  def process(orders: List[Order]): Unit =
    def ship(order: Order): Unit =
      import order.*
    for order <- orders do ship(order)
'''
        self.assertEqual([('ship', 0), ('process', 1)], [item[:2] for item in nesting(source)])

    def test_a_declaration_in_a_refinement(self):
        source = '''object Orders {
  def label(order: Order): AnyRef { def show(short: Boolean): String } = new {
    def show(short: Boolean): String = order.name
  }
}'''
        self.assertEqual([('show', 0, 0), ('label', 1, 0)], nesting(source))

    def test_a_block_goes_on_after_a_nested_function(self):
        source = '''object Orders:
  def process(order: Order): Unit =
    def fee(rate: Int): Int =
      if order.late then
        rate
    if order.paid then
      if order.ready then
        ship(order)
'''
        self.assertEqual([('fee', 1, 1), ('process', 2, 2)], nesting(source))

    def test_a_stray_brace(self):
        source = '}\nobject Orders {\n  def fee(order: Order): Int = if (order.late) 5 else 3\n}'
        self.assertEqual([('fee', 1, 1)], nesting(source))

    def test_members_of_a_local_given(self):
        source = '''object Orders:
  def process(order: Order): Unit =
    given Label[Order] with
      def short(order: Order): String = if order.late then "late" else "open"
      def long(order: Order): String = if order.late then "is late" else "is open"
    if order.paid then ship(order)
'''
        self.assertEqual([('short', 1), ('long', 1), ('process', 1)], [item[:2] for item in nesting(source)])

    def test_sibling_nested_functions_do_not_add_up(self):
        source = '''object Orders {
  def total(orders: List[Order]): Int = {
    def price(order: Order): Int = if (order.late) 5 else 3
    def tax(order: Order): Int = { if (order.paid) 1 else 0 }
    def fee = 4
    if (orders.isEmpty) 0 else orders.map(price).sum
  }
}'''
        self.assertEqual([('price', 1, 1), ('tax', 1, 1), ('total', 1, 1)], nesting(source))


if __name__ == '__main__':
    unittest.main()

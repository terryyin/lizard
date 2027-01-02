import sys
import unittest

from lizard import FileAnalyzer, get_extensions


class TestScalaSiblingStatements(unittest.TestCase):
    """Nesting depth and nested structures of statements without braces."""

    def test_if_statements_with_bodies_on_the_next_line(self):
        self.assert_nesting((1, 1), '''
    if (order.paid)
      ship(order)
    if (order.late)
      refund(order)
    if (order.open)
      poll(order)''')

    def test_a_keyword_starts_a_sibling_statement(self):
        for statement in (
                'if (late) refund(order)',
                'for (item <- items) pack(item)',
                'while (late) poll(order)',
                'try { refund(order) } finally { close(order) }',
                'val fee = if (late) 5 else 0',
                'var fee = if (late) 5 else 0',
                'lazy val fee = if (late) 5 else 0',
                'implicit val fee: Int = if (late) 5 else 0',
                'return if (late) 5 else 0',
                'throw if (late) tooLate else notPaid'):
            with self.subTest(statement):
                self.assert_nesting((1, 1), '''
    if (paid) ship(order)
    ''' + statement)

    def test_one_line_methods(self):
        source = '''class Switch {
  def ifOn(action: => Unit): Unit = if (isOn) action
  def ifOff(action: => Unit): Unit = if (!isOn) action
  private def ifLocked(action: => Unit): Unit = if (isLocked) action
  override def ifOpen(action: => Unit): Unit = if (isOpen) action
}'''
        self.assertEqual(
            [('ifOn', 1, 1), ('ifOff', 1, 1), ('ifLocked', 1, 1), ('ifOpen', 1, 1)],
            nesting(source))

    def test_statements_in_a_lambda_in_braces(self):
        self.assert_nesting((2, 1), '''
    items.foreach { item =>
      if (item.paid) ship(item)
      if (item.late) refund(item)
    }''')

    def test_statements_after_a_case_class(self):
        self.assert_nesting((1, 1), '''
    case class Fee(amount: Int)
    if (paid) ship(order)
    if (late) refund(order)''')

    def test_a_definition_after_an_end_marker(self):
        source = '''class Orders {
  def ship(): Unit =
    if paid then
      send()
    end if

  def refund(): Unit = if (late) pay()
}'''
        self.assertEqual([('ship', 1, 1), ('refund', 1, 1)], nesting(source))

    def test_a_first_line_with_indentation_at_the_top_level(self):
        self.assertEqual([('process', 2, 2), ('next', 0, 0)], nesting('''    def process(paid: Boolean, #? : => Unit): Unit =
  if paid then
    #?
    if late then refund(order)
def next(): Unit = ()'''))

    def test_a_statement_after_an_interpolation(self):
        self.assert_nesting((1, 1), '''
    val label = s"${ if (paid) 1 else 2 }"
    if (late) refund(order)''')

    def test_a_body_with_the_indentation_of_its_structure_stays_nested(self):
        for expected, head in (
                ((2, 2), 'if (paid)'),
                ((2, 2), 'for (item <- items)'),
                ((2, 2), 'while (paid)'),
                ((1, 2), 'if (paid) ship(order)\n    else')):
            with self.subTest(head):
                self.assert_nesting(expected, '''
    ''' + head + '''
    if (late) refund(order)''')

    def test_other_code_on_the_line_of_the_brace(self):
        for start in (
                'if (paid &&\n      late) then\n    ship(order)',
                'if paid\n      && late then\n    ship(order)',
                'print(paid)\n    if paid then return',
                'print(paid, // now\n      late)\n    if paid then return',
                'print { max(paid,\n      late) }\n    if paid then return',
                'item => print(item,\n      late)\n    if paid then return',
                'orders.exists(item =>\n      late)\n    if paid then return',
                'exists(item =>\n      late)\n    if paid then return',
                'val fees: Map[Item,\n      Int] = all\n    if paid then return',
                # The tokenizer hides these two line breaks.
                'print((fees :\\\n      0)(add))\n    if paid then return',
                'print(0 < ?\n      > false)\n    if paid then return',
                'if (fees :\\\n      0)(add) > 0 then callback = item =>\n    ship(item)',
                'print((fees :\\\n      0)(add)); try callback = item =>\n    ship(item)'):
            with self.subTest(start):
                self.assert_nesting((2, 2), ' ' + start + '''
    if late then refund(order)''')

    def test_a_lambda_head_with_a_line_break(self):
        # The second `if` belongs to the first one.
        for line in ('print(item)', '\\'):
            with self.subTest(line):
                self.assert_nesting((2, 2), ''' (item: Item,
      fee: Int) =>
        ''' + line + '''
    if paid then
        print(fee)
        if late then refund(item)''')
        # These are siblings, but nothing shows that before the second one.
        self.assert_nesting((2, 2), ''' (item: Item,
     fee: Int) => // all
    if (paid) ship(order)
    if (late) refund(order)''')

    def test_a_callback_in_a_condition_on_the_line_of_the_brace(self):
        self.assert_nesting((2, 2), ''' if orders exists: item =>
      print(item)
      if item.late then refund(item)
      item.paid
    then ship(order)''')

    def test_a_callback_on_the_line_of_the_brace(self):
        for start in ('orders(paid,\n      late) foreach: item =>', 'foreach[Item,\n      Fee]: item =>'):
            with self.subTest(start):
                self.assert_nesting((2, 2), ' ' + start + '''
        ship(item)
        if item.late then refund(item)''')

    def test_a_local_method_on_the_line_of_the_brace(self):
        self.assertEqual([('each', 0, 0), ('process', 2, 1)], nesting('''object Orders {
  def process(order: Order): Unit = { def each(fee: Int,
      late: Boolean) = callback = item =>
        ship(item)
        if late then refund(item)
  }
}'''))

    def test_only_a_head_on_the_line_of_the_brace(self):
        for start in ('// all', '/* all */', 'item =>', '(item, fee) =>', 'item: Item =>', 'implicit item \u21d2',
                      '/* each */ item => // all', 'item => fee =>'):
            with self.subTest(start):
                self.assert_nesting((1, 1), ' ' + start + '''
    if (paid) ship(order)
    if (late) refund(order)''')

    def test_a_form_feed_starts_a_line(self):
        self.assert_nesting((2, 2), '''\f    if paid then
        ship(order)
        if late then refund(order)''')
        for head in ('item\f=>', '\f(item: Item) =>', '(item: Item, /* \f */ fee: Int) =>', 'item /* all */\f=>'):
            with self.subTest(head):
                self.assert_nesting((2, 2), ' ' + head + '''
        print(item)
    if paid then
        ship(order)
        if late then refund(order)''')

    def test_a_comment_before_the_keyword_on_its_line(self):
        self.assert_nesting((1, 1), '''
    if (paid) ship(order)
    /* late */ if (late) refund(order)''')
        # The keyword has the indentation of the last line of the comment.
        self.assert_nesting((2, 2), '''
    if paid then
      ship(order)
    /* late
      */ if (late) refund(order)''')

    def test_statements_after_an_unmatched_closing_brace(self):
        self.assertEqual([('process', 1, 1)], nesting('''}
def process(order: Order): Unit = {
  if (paid) ship(order)
  if (late) refund(order)
}'''))

    def test_a_line_with_more_indentation_stays_in_the_body(self):
        self.assert_nesting((2, 2), '''
    if paid then
      ship(order)
      if late then refund(order)''')

    def test_an_incomplete_line_stays_open(self):
        self.assert_nesting((1, 3), '''
    val fee =
    if (late) 5 else 0
    ship(order, fee) +
    if (paid) 1 else 2''')

    def test_a_condition_on_the_next_line_stays_in_its_structure(self):
        for head, end in (('if', 'then'), ('while', 'do'), ('fee = order.end\n    if', 'then')):
            with self.subTest(head):
                self.assert_nesting((2, 2), '''
    ''' + head + '''
    if (paid) { late } else { false }
    ''' + end + ''' ship(order)''')

    def test_a_guard_without_braces_is_not_a_statement(self):
        for expected, generator in (
                ((2, 2), 'item <- items'),
                ((2, 2), 'item \u2190 items'),
                ((2, 2), '(item, fee) <- items'),
                ((2, 2), 'given"$" <- items'),
                ((2, 2), 'item end"$" <- items'),
                ((2, 2), 'item `Pair`"$" <- items'),
                ((3, 3), 'item <- for box <- boxes yield box')):
            with self.subTest(generator):
                self.assert_nesting(expected, '''
    for ''' + generator + '''
    if item.paid
    yield item''')

    def test_a_comparison_with_a_negative_number_is_not_a_generator(self):
        for before in ('', 'for (item <- items) ship(item)', 'for (item <- items) ship(item);'):
            with self.subTest(before):
                self.assert_nesting((1, 1), '''
    ''' + before + '''
    if (paid) late = fee < -1
    if (late) refund(order)''')

    def test_the_body_of_a_function_on_the_next_line_stays_in_its_statement(self):
        for arrow in ('=>', '?=>', '\u21d2'):
            with self.subTest(arrow):
                self.assert_nesting((2, 2), '''
    if (paid) callback = (late: Boolean) ''' + arrow + '''
    if (late) refund(order)''')

    def test_a_statement_after_code_that_is_not_implemented(self):
        self.assert_nesting((1, 1), '''
    if (paid) ???
    if (late) refund(order)''')

    def test_a_line_separator_in_a_comment_is_not_a_line_break(self):
        for expected, separator in (((2, 2), '\u2028'), ((1, 1), '\n')):
            with self.subTest(separator):
                self.assert_nesting(expected, '''
    if (paid) return /* early''' + separator + '''    exit */ if (late) refund(order)''')

    def test_an_operator_that_begins_with_a_keyword_is_not_a_statement(self):
        self.assert_nesting((2, 2), '''
    if (paid) order
    val$_\u2295 { if (late) refund(order) }''')

    def test_statements_after_a_control_character_in_a_name_keep_their_values(self):
        # Scala takes U+0085 for a letter, but the tokenizer for a space.
        for code in (
                '''order
    val\x85_+ { if (late) refund(order) }''',
                '''mark\x85"${"x//" match { case "x//"
    if late => refund(order)
    }}"'''):
            with self.subTest(code):
                self.assert_nesting((2, 2), '''
    if (paid) ''' + code)

    def test_statements_after_an_end_marker_with_a_control_character_keep_their_values(self):
        self.assertEqual([('execute', 0, 0), ('process', 2, 2)], nesting('''object Orders {
  def execute(using paid: Boolean): Unit =
    val `if\x85` =
      ship(order)
    end if\x85
  def process(order: Order): Unit = {
    if (paid) ship(order)
    if (late) refund(order)
  }
}'''))

    def test_a_control_character_stays_in_names_and_strings(self):
        source = '''object Orders {
  def max(): Int = 1
  def `ma\x85`(): Int = max()
  def pair() = ("x", "\x85")
}'''
        functions = FileAnalyzer(get_extensions(['cognitive', 'halstead'])).analyze_source_code(
            'a.scala', source).function_list
        self.assertEqual(
            [('max', 0), ('ma\x85', 0), ('pair', 0)],
            [(function.name, function.cognitive_complexity) for function in functions])
        self.assertEqual(3, functions[-1].halstead_N2)

    def test_a_control_character_in_a_string_or_a_comment_has_no_effect(self):
        for code in ('print("\x85")', 'ship(order) /* \x85 */'):
            with self.subTest(code):
                self.assert_nesting((1, 1), '''
    if (paid) ''' + code + '''
    if (late) refund(order)''')

    def test_statements_after_an_apostrophe_that_hides_code_keep_their_values(self):
        self.assert_nesting((2, 2), '''
    if (paid) 'ready match { case 'ready
    if late => refund(order)
    }''')

    def test_an_apostrophe_that_hides_no_code_has_no_effect(self):
        for value in ("'a'", "'\\''", "'\\u0041'", "'{'", 's"${fee}", \'ready'):
            with self.subTest(value):
                self.assert_nesting((1, 1), '''
    if (paid) print(''' + value + ''')
    if (late) refund(order)''')

    def test_statements_after_a_string_that_hides_code_keep_their_values(self):
        for start, end in (
                ('return"$" match { case "$"', '}'),
                ('return"""$""" match { case """$"""', '}'),
                ('mark\u0301"""${"x//" match { case """x//"""', '}}"""'),
                ('mark_\u2295+"${"x//" match { case "x//"', '}}"'),
                ('$_+"${"x//" match { case "x//"', '}}"'),
                ('mark_+"${"x//" match { case "x//"', '}}"'),
                ('mark_\u2295"${"x//" match { case "x//"', '}}"')):
            with self.subTest(start):
                self.assert_nesting((2, 2), '''
    if (paid) ''' + start + '''
    if late => refund(order)
    ''' + end)

    def test_a_string_directly_after_catch_can_hide_a_case(self):
        self.assert_nesting((2, 2), '''
    try { ship(order) } catch"$" match { case "$"
    if late => refund
    }''')

    def test_a_string_that_hides_no_code_has_no_effect(self):
        for value in ('s"${fee}"', 'if (late) "fee" else "none"', 'late == "fee"', 'fee("$", "$")', '\u00e9"${fee}"'):
            with self.subTest(value):
                self.assert_nesting((1, 1), '''
    val text = ''' + value + '''
    if (paid) ship(order)
    if (late) refund(order)''')

    def test_a_line_of_xml_text_is_not_a_statement(self):
        for start, end in (('<p>', '</p>'), ('<!-- a', '-->'), ('<?a b', '?>')):
            with self.subTest(start):
                self.assert_nesting((2, 2), '''
    if (paid) ''' + start + '''
    text
    val {if (late) 1 else 2} ''' + end)

    def test_the_end_of_a_do_while_is_not_a_statement(self):
        self.assert_nesting((2, 3), '''
    do
      if (late) poll(order)
    while (open)''')

    def test_generators_in_braces_are_not_statements(self):
        self.assert_nesting((3, 3), '''
    for {
      item <- items
      if item.paid
      if item.late
    } refund(item)''')

    def test_a_case_stays_open_after_a_statement_in_its_body(self):
        for expected, head in (((3, 1), 'items.foreach { case'), ((2, 1), 'order match {\n      case')):
            with self.subTest(head):
                self.assert_nesting(expected, '''
    ''' + head + ''' Paid(price) =>
      val fee = price + 1
      if (late) refund(order, fee)
    }''')

    def test_a_guard_on_its_own_line_is_not_a_statement(self):
        self.assert_nesting((3, 2), '''
    order match {
      case Paid(items)
      if items.isEmpty => if (late) refund(order)
    }''')

    def test_statements_in_parentheses_keep_their_values(self):
        self.assert_nesting((3, 2), '''
    items.foreach(item => {
      if (item.paid) ship(item)
      if (item.late) refund(item)
    })''')

    def test_each_extension_on_its_own(self):
        source = '''object Orders {
  def process(order: Order): Unit = {
    if (order.paid) ship(order)
    if (order.late) refund(order)
  }
}'''
        for names in (['nd'], ['ns'], ['ns', 'nd']):
            with self.subTest(names):
                function = FileAnalyzer(get_extensions(names)).analyze_source_code(
                    'orders.scala', source).function_list[0]
                self.assertEqual([1] * len(names), [
                    getattr(function, {'nd': 'max_nesting_depth', 'ns': 'max_nested_structures'}[name])
                    for name in names])

    def test_an_extension_that_returns_a_list(self):
        passed_on = []

        def buffer_all(tokens, _reader):
            return list(tokens)

        def record(tokens, _reader):
            for token in tokens:
                passed_on.append(token)
                yield token

        source = 'def pay(): Unit = {\n}'
        self.assertEqual([('pay', 0, 0)], nesting(source, [buffer_all, 'nd', 'ns', record]))
        self.assertEqual(['def', 'pay', '(', ')', ':', 'Unit', '=', '{', '}'], passed_on)

    def test_the_marks_change_no_token(self):
        class AddEmptyToken:  # pylint: disable=R0903
            ordering_index = 0

            def __call__(self, tokens, _reader):
                return [part for token in tokens for part in ((token, '') if token in ('pay', 'if') else (token,))]

        def record(tokens, _reader):
            for token in tokens:
                passed_on.append(token)
                yield token

        # The file ends with a keyword at the start of a line.
        source = 'def pay(): Unit = {}\nif (paid) pay()\nif (late) pay()\nfor'
        results = []
        for extensions in ([], ['nd'], ['ns']):
            passed_on = []
            analyzer = FileAnalyzer(get_extensions([AddEmptyToken()] + extensions + [record]))
            file_info = analyzer.analyze_source_code('orders.scala', source)
            results.append((passed_on, file_info.nloc, file_info.token_count))
        self.assertEqual([results[0]] * 2, results[1:])

    def test_the_tokens_of_an_extension_keep_their_data(self):
        class PositionedToken(str):
            position = None

        class AddPositions:  # pylint: disable=R0903
            ordering_index = 0

            def __call__(self, tokens, _reader):
                for position, token in enumerate(tokens):
                    token = PositionedToken(token)
                    token.position = position
                    yield token

        def record(tokens, _reader):
            for token in tokens:
                if token == 'if':
                    positions.append(token.position)
                yield token

        positions = []
        source = 'def pay(): Unit = {\n  if (paid) go()\n  if (late) go()\n}'
        # The reader does not replace these tokens, so the first `if` stays open.
        self.assertEqual([('pay', 2, 2)], nesting(source, [AddPositions(), 'nd', 'ns', record]))
        self.assertEqual([14, 25], positions)

    def test_an_extension_that_reads_the_second_of_two_braces_ahead(self):
        def read_ahead_at_a_brace(tokens, _reader):
            for token in tokens:
                yield from (token, next(tokens)) if token == '{' else (token,)

        self.assertEqual([('process', 2, 2)], nesting('''def process(order: Order): Unit = { { item =>
      ship(item) }
    if (paid) ship(order)
    if (late) refund(order)
}''', [read_ahead_at_a_brace, 'nd', 'ns']))

    def test_an_extension_that_reads_ahead(self):
        for extensions in ([read_ahead, 'nd', 'ns'], ['nd', read_ahead, 'ns'], ['ns', read_ahead, 'nd']):
            with self.subTest(extensions):
                self.assert_nesting((2, 2), '''
    log
    if (paid) return if
    ( late ) log''', extensions)

    def test_an_extension_that_reads_a_line_break_ahead(self):
        class ReadAheadAtLineEnd:  # pylint: disable=R0903
            ordering_index = 1  # Before the line counter drops the line breaks.

            def __call__(self, tokens, _reader):
                for token in tokens:
                    yield from (token, next(tokens)) if token in ('log', 'try') else (token,)

        self.assert_nesting((2, 3), '''
    log
    if paid then
      ship(order)
      try
        refund(order)
      finally log''', [ReadAheadAtLineEnd(), 'nd', 'ns'])

    def test_an_extension_that_reads_an_equal_token_ahead(self):
        class ShareTokens:  # pylint: disable=R0903
            ordering_index = 0

            def __call__(self, tokens, _reader):
                return (sys.intern(str(token)) for token in tokens)

        def read_ahead_after_return(tokens, _reader):
            for token in tokens:
                yield token
                if token == 'return':
                    yield from [next(tokens), next(tokens)]

        self.assert_nesting((3, 3), '''
    if (paid) return if
    if (late) { late } else { paid }
    then refund(order)''', [ShareTokens(), read_ahead_after_return, 'nd', 'ns'])

    def test_an_extension_that_changes_the_code(self):
        def remove_then(tokens, _reader):
            return (token for token in tokens if token != 'then')

        for expected, extension, body in (
                ((2, 2), remove_then, '''
    if paid then
    if late then refund(order)'''),
                ((1, 1), 'ignoreassert', '''
    assert(paid && late)
    if (paid) ship(order)
    if (late) refund(order)''')):
            for extensions in ([extension, 'nd', 'ns'], ['nd', extension, 'ns'], ['ns', extension, 'nd']):
                with self.subTest(extensions):
                    self.assert_nesting(expected, body, extensions)

    def test_the_nesting_extensions_read_no_token_ahead_of_the_others(self):
        class CommentOwners:  # pylint: disable=R0903
            ordering_index = 0

            def __call__(self, tokens, reader):
                for token in tokens:
                    if token.startswith('/*'):
                        owners.append((token, reader.context.current_function.name))
                    yield token

        source = '''object Orders { def pay(/* cents */ fee: Int): Int = fee
  object Generated { /* GENERATED CODE */ /* more */ }
}'''
        for extensions in (['nd'], ['ns']):
            with self.subTest(extensions):
                owners = []
                FileAnalyzer(get_extensions([CommentOwners()] + extensions)).analyze_source_code('orders.scala', source)
                self.assertEqual([('/* cents */', 'pay'), ('/* GENERATED CODE */', '*global*')], owners)

    def assert_nesting(self, expected, body, extensions=('nd', 'ns')):
        source = 'object Orders {\n  def process(order: Order): Unit = {' + body + '\n  }\n}'
        self.assertEqual([('process',) + expected], nesting(source, extensions))


def read_ahead(tokens, _reader):
    previous = next(tokens)
    for token in tokens:
        yield previous
        previous = token
    yield previous


def nesting(source, extensions=('nd', 'ns')):
    analyzer = FileAnalyzer(get_extensions(list(extensions)))
    functions = analyzer.analyze_source_code('orders.scala', source).function_list
    return [(f.name, f.max_nesting_depth, f.max_nested_structures) for f in functions]

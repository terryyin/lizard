import unittest


class Test_Python_token_patterns(unittest.TestCase):
    def test_custom_token_pattern_keeps_precedence_and_capture_groups(self):
        from lizard_languages.python import PythonReader

        for source, addition, expected in (
                ('f"{value}"', r'|f"[^"]*"', ['f"{value}"']),
                ('cache.cache', r'|(\w+)\.\1', ['cache.cache']),
                ('kind = "text"', r'|(?P<interpolated>kind)', ['kind', ' ', '=', ' ', '"text"'])):
            with self.subTest(addition=addition):
                self.assertEqual(expected, list(PythonReader.generate_tokens(source, addition)))

    def test_custom_tokenization_uses_legacy_format_tokens(self):
        from lizard_languages.python import PythonReader

        def rename_value(match):
            return 'amount' if match[0] == 'value' else match[0]

        source = 'f"{value:#{width}x}" + billing.total'
        addition = r'|billing\.total'
        for pattern, factory, value, label in (
                (addition, None, 'value', ['billing.total']),
                ('', rename_value, 'amount', ['billing', '.', 'total']),
                (addition, rename_value, 'amount', ['billing.total'])):
            with self.subTest(addition=pattern, token_class=factory):
                tokens = list(PythonReader.generate_tokens(source, pattern, factory))
                self.assertEqual(['f', value, ':', '#{width}x', ' ', '+', ' '] + label, tokens)

    def test_token_factory_uses_custom_patterns_only_in_the_source_scan(self):
        from lizard_languages.python import PythonReader

        source = 'f"{value}" + value'
        addition = r'|(?P<metric>value)|(?P<format_prefix>f)'
        calls = []

        def rename_metric(match):
            token = match.group()
            if token in ('f', 'value'):
                calls.append((token, match.lastgroup, match.span(), match.string, match.pos, match.endpos))
            return 'metric' if match.lastgroup == 'metric' else token

        tokens = list(PythonReader.generate_tokens(source, addition, rename_metric))

        self.assertEqual(['f', 'value', ' ', '+', ' ', 'metric'], tokens)
        self.assertEqual([
            ('f', 'format_prefix', (0, 1), source, 0, len(source)),
            ('value', None, (0, 5), 'value', 0, 5),
            ('value', 'metric', (13, 18), source, 0, len(source)),
        ], calls)

    def test_token_factory_keeps_explicit_quote_pattern(self):
        from lizard_languages.python import PythonReader

        source = 'f"{value}"'
        matches = []

        def mark_quote(match):
            if match.lastgroup == 'quote':
                matches.append((match.span(), match.string, match.pos, match.endpos))
                return 'quote'
            return match.group()

        tokens = list(PythonReader.generate_tokens(source, r'|(?P<quote>")', mark_quote))

        self.assertEqual(['f', 'quote', '{', 'value', '}', 'quote'], tokens)
        self.assertEqual([((1, 2), source, 0, 10), ((9, 10), source, 0, 10)], matches)

    def test_caller_quote_patterns_win_at_reused_fstring_quotes(self):
        from lizard_languages.python import PythonReader

        source = 'f"{record["value"]}" + tail'
        tail = [' ', '+', ' ', 'tail']
        for addition, opening, name, groups, rest in (
                (r'|(?P<quote>")', '"', 'quote', ('"',),
                 ['quote', '{', 'record', '[', 'quote', 'value', 'quote', ']', '}', 'quote']),
                (r'|(?P<quote>"[^"]*")', '"{record["', 'quote', ('"{record["',),
                 ['quote', 'value', 'quote']),
                (r'|"[^"]*"', '"{record["', None, (), ['quote', 'value', 'quote']),
                (r'|(")[^"]*\1', '"{record["', None, ('"',), ['quote', 'value', 'quote'])):
            with self.subTest(addition=addition):
                calls = []

                def mark_quote(match):
                    token = match[0]
                    calls.append((token, match.span(), match.lastgroup, match.groups(), match.re.groups))
                    return 'quote' if token.startswith('"') else token

                tokens = iter(PythonReader.generate_tokens(source, addition, mark_quote))

                self.assertEqual('f', next(tokens))
                self.assertEqual([
                    ('f', (0, 1), None, (None,) * len(groups), len(groups)),
                    (opening, (1, 1 + len(opening)), name, groups, len(groups)),
                ], calls)
                self.assertEqual(rest + tail, list(tokens))

    def test_caller_partial_quotes_keep_the_legacy_identity_factory_trace(self):
        from lizard_languages.python import PythonReader

        source = 'f"{record["value"]}" + tail'
        calls = []

        def identity(match):
            calls.append((match[0], match.span(), match.string, match.pos, match.endpos, match.lastgroup))
            return match[0]

        tokens = iter(PythonReader.generate_tokens(source, r'|(?P<quote>"[^"]*")', identity))

        self.assertEqual([], calls)
        self.assertEqual('f', next(tokens))
        self.assertEqual([
            ('f', (0, 1), source, 0, len(source), None),
            ('"{record["', (1, 11), source, 0, len(source), 'quote'),
        ], calls)
        self.assertEqual('record', next(tokens))
        self.assertEqual([('record', (0, 6), 'record', 0, 6, None)], calls[2:])

        for token, start, end, name in (
                ('value', 11, 16, None), ('"]}"', 16, 20, 'quote'),
                (' ', 20, 21, None), ('+', 21, 22, None),
                (' ', 22, 23, None), ('tail', 23, 27, None)):
            call_count = len(calls)
            self.assertEqual(token, next(tokens))
            self.assertEqual([(token, (start, end), source, 0, len(source), name)], calls[call_count:])
        self.assertEqual([], list(tokens))
        self.assertEqual(9, len(calls))

    def test_caller_quote_covering_an_adjacent_literal_keeps_field_tokens(self):
        from lizard_languages.python import PythonReader

        source = 'f"{total if taxed else base}" " USD"'
        addition = r'|(?P<quote>"[^"]*" +" USD")'
        field = 'total if taxed else base'
        calls = []

        def identity(match):
            calls.append((match[0], match.span(), match.string, match.pos, match.endpos, match.lastgroup))
            return match[0]

        tokens = iter(PythonReader.generate_tokens(source, addition, identity))

        self.assertEqual([], calls)
        self.assertEqual('f', next(tokens))
        self.assertEqual([
            ('f', (0, 1), source, 0, len(source), None),
            (source[1:], (1, len(source)), source, 0, len(source), 'quote'),
        ], calls)
        self.assertEqual('total', next(tokens))
        field_tokens = ['total', ' ', 'if', ' ', 'taxed', ' ', 'else', ' ', 'base']
        offset = 0
        field_calls = []
        for token in field_tokens:
            end = offset + len(token)
            field_calls.append((token, (offset, end), field, 0, len(field), None))
            offset = end
        self.assertEqual(field_calls, calls[2:])
        self.assertEqual(field_tokens[1:] + ['"" " USD"'], list(tokens))
        self.assertEqual(field_calls, calls[2:])

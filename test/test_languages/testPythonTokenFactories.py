import unittest


class Test_Python_token_factories(unittest.TestCase):
    def test_fstring_fields_use_the_custom_token_factory(self):
        from lizard_languages.python import PythonReader

        positions = {}

        def uppercase(match):
            text = match.group()
            positions[text] = match.span()
            return text if text.startswith('"') else text.upper()

        tokens = list(PythonReader.generate_tokens(
            'f"{ready if enabled else fallback}"', token_class=uppercase))

        self.assertEqual(
            ['F', 'READY', ' ', 'IF', ' ', 'ENABLED', ' ', 'ELSE', ' ', 'FALLBACK'],
            tokens)
        self.assertEqual((0, 1), positions['f'])
        self.assertEqual((0, 5), positions['ready'])
        self.assertEqual((6, 8), positions['if'])

    def test_token_factory_visits_dynamic_format_fields_in_order(self):
        from lizard_languages.python import PythonReader

        for field, pieces in (
                ('value:{width}', ('value', ':', '{', 'width', '}')),
                ('value!s:>{width}.{precision}',
                 ('value', '!', 's', ':', '>', '{', 'width', '}', '.',
                  '{', 'precision', '}'))):
            with self.subTest(field=field):
                source = 'f"{' + field + '}"'
                calls = []

                def rename_width(match):
                    token = match.group()
                    rename = token == 'width' and any(call[0] == 'value' for call in calls)
                    calls.append((token, match.span(), match.string, match.pos, match.endpos))
                    return f'width_at_{match.start() - match.pos}' if rename else token

                tokens = list(PythonReader.generate_tokens(source, token_class=rename_width))

                expected_calls = [
                    ('f', (0, 1), source, 0, len(source)),
                    (source[1:], (1, len(source)), source, 0, len(source)),
                ]
                offset = 0
                for piece in pieces:
                    end = offset + len(piece)
                    expected_calls.append((piece, (offset, end), field, 0, len(field)))
                    offset = end
                self.assertEqual(expected_calls, calls)
                width_token = f'width_at_{field.index("width")}'
                self.assertEqual(
                    ['f'] + [width_token if piece == 'width' else piece for piece in pieces],
                    tokens)

    def test_token_factory_keeps_source_scan_origin_across_fstrings(self):
        from lizard_languages.python import PythonReader

        source = 'f"{value}" + f"{count}" + label'
        calls = []
        replacements = {'"{value}"': '"{price}"', '"{count}"': '"{quantity}"', 'label': 'unit'}

        def rename_label(match):
            token = match.group()
            calls.append((token, match.span(), match.string, match.pos, match.endpos))
            return replacements.get(token, token) if match.pos == 0 else token

        tokens = list(PythonReader.generate_tokens(source, token_class=rename_label))

        self.assertEqual(['f', 'price', ' ', '+', ' ', 'f', 'quantity', ' ', '+', ' ', 'unit'], tokens)
        self.assertEqual([
            ('f', (0, 1), source, 0, len(source)),
            ('"{value}"', (1, 10), source, 0, len(source)),
            ('price', (0, 5), 'price', 0, 5),
            (' ', (10, 11), source, 0, len(source)),
            ('+', (11, 12), source, 0, len(source)),
            (' ', (12, 13), source, 0, len(source)),
            ('f', (13, 14), source, 0, len(source)),
            ('"{count}"', (14, 23), source, 0, len(source)),
            ('quantity', (0, 8), 'quantity', 0, 8),
            (' ', (23, 24), source, 0, len(source)),
            ('+', (24, 25), source, 0, len(source)),
            (' ', (25, 26), source, 0, len(source)),
            ('label', (26, 31), source, 0, len(source)),
        ], calls)

    def test_token_factory_sees_legacy_matches_at_reused_quotes(self):
        from lizard_languages.python import PythonReader

        source = 'f"{record["value"]}" + label'
        calls = []

        def rename_label(match):
            token = match.group()
            if match.string is source:
                calls.append((token, match.span(), match.pos, match.endpos))
            if token == 'label':
                if match.pos == 0:
                    return 'unit'
            return token

        tokens = list(PythonReader.generate_tokens(source, token_class=rename_label))

        self.assertEqual(['f', 'record', 'value', '"]}"', ' ', '+', ' ', 'unit'], tokens)
        self.assertEqual([
            (source[start:end], (start, end), 0, len(source))
            for start, end in ((0, 1), (1, 11), (11, 16), (16, 20), (20, 21),
                               (21, 22), (22, 23), (23, 28))
        ], calls)

    def test_token_factory_folds_hash_values_in_source_and_expressions(self):
        from lizard_languages.python import PythonReader

        def comment_out_debug(match):
            return '#' if match[0] == 'debug' else match[0]

        for source, expected in (
                ('debug = 1\nvalue = 2', ['# = 1', '\n', 'value', ' ', '=', ' ', '2']),
                ('f"{debug + 1}"', ['f', '# + 1'])):
            with self.subTest(source=source):
                tokens = list(PythonReader.generate_tokens(source, token_class=comment_out_debug))
                self.assertEqual(expected, tokens)

    def test_field_factory_waits_until_the_consumer_advances_past_the_prefix(self):
        from lizard_languages.python import PythonReader

        calls = []

        def record_value(match):
            calls.append(match[0])
            return match[0]

        tokens = iter(PythonReader.generate_tokens('f"{value}"', token_class=record_value))

        self.assertEqual('f', next(tokens))
        self.assertEqual(['f', '"{value}"'], calls)
        self.assertEqual(['value'], list(tokens))
        self.assertEqual(['f', '"{value}"', 'value'], calls)

    def test_token_factory_transforms_fstring_literal_text(self):
        from lizard_languages.python import PythonReader

        tokens = list(PythonReader.generate_tokens(
            'f"status: {value}"', token_class=lambda match: match.group().upper()))
        self.assertEqual(['F', '"STATUS: "', 'VALUE'], tokens)

    def test_token_factory_transforms_nested_quoted_tokens_in_order(self):
        from lizard_languages.python import PythonReader

        calls = []

        def rename_label(match):
            text = match.group()
            calls.append((text, match.span()))
            return text.replace('ready', 'available') if text.startswith("'") else text

        tokens = list(PythonReader.generate_tokens(
            'f"{f\'{ready}\'}"', token_class=rename_label))

        self.assertEqual(['f', 'f', 'available'], tokens)
        self.assertEqual([
            ('f', (0, 1)), ('"{f\'{ready}\'}"', (1, 15)),
            ('f', (0, 1)), ("'{ready}'", (1, 10)), ('available', (0, 9)),
        ], calls)

    def test_token_factory_can_replace_an_fstring_prefix(self):
        from lizard_languages.python import PythonReader

        def replace_prefix(match):
            text = match.group()
            return {'f': 'prefix', 'r': 'f'}.get(text, text)

        for source, expected in (
                ('f"{ready}"', ['prefix', '"{ready}"']),
                ('r"{ready}"', ['f', 'ready']),
                ('F"{r\'{ready}\'}"', ['F', 'f', 'ready']),
                ('F"{f\'{ready}\'}"', ['F', 'prefix', "'{ready}'"])):
            with self.subTest(source=source):
                tokens = list(PythonReader.generate_tokens(source, token_class=replace_prefix))
                self.assertEqual(expected, tokens)

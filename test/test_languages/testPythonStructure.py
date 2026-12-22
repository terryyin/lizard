import inspect
import unittest
from textwrap import dedent

from .testPython import get_python_function_list


class Test_Python_nesting_level(unittest.TestCase):

    def test_top_level_function(self):
        functions = get_python_function_list(
            "def a():\n" +
            "    pass")
        self.assertEqual(0, functions[0].top_nesting_level)

    def test_second_top_level_functions(self):
        functions = get_python_function_list(
            "def a():\n" +
            "    pass\n" +
            "def b():\n" +
            "    pass"
        )
        self.assertEqual(0, functions[1].top_nesting_level)

    def test_top_level_function_with_leading_space(self):
        functions = get_python_function_list(
            " def a():\n" +
            "    pass\n"
        )
        self.assertEqual(1, functions[0].top_nesting_level)

    def test_2nd_level_function_with_leading_space(self):
        functions = get_python_function_list(
            "class C:\n" +
            "    def f():\n" +
            "        pass\n"
        )
        self.assertEqual(1, functions[0].top_nesting_level)

    def test_miss_indented_comment(self):
        functions = get_python_function_list(
            "class C:\n" +
            " class D:\n" +
            "  def a():\n" +
            "   pass\n" +
            " #\n" +
            "   def b():\n" +
            "    pass")
        self.assertEqual(7, functions[0].end_line)


class Test_Python_function_structure(unittest.TestCase):

    def test_multi_line_function_def_function_end(self):
        source = """
            def foo(arg1,
                arg2,
            ):
                # comment
                return True

            def foo2(arg1,
                arg2,
                arg3
            ):
                if True:
                    return False
            """
        functions = get_python_function_list(source)
        self.assertEqual(6, functions[0].end_line)
        self.assertEqual(13, functions[1].end_line)

    def test_multi_line_function_def_with_indentation_more_than_function_body(self):
        def function(arg1,
                     arg2
                     ):
            if True:
                return False

        functions = get_python_function_list(inspect.getsource(function))
        self.assertEqual(5, functions[0].nloc)
        self.assertEqual(5, functions[0].end_line)

    def test_multiline_return_annotation_keeps_function_body(self):
        source = """\
class Parser:
    def parse_call_args(
        self,
    ) -> tuple[
        list[Expr],
        list[Keyword],
    ]:
        if self.has_args():
            return self.read_args(), []
        return [], []
"""
        functions = get_python_function_list(source)
        self.assertEqual([(2, 10, 2)], [
            (f.start_line, f.end_line, f.cyclomatic_complexity)
            for f in functions
        ])

    def test_multiline_return_annotation_keeps_inline_suite(self):
        source = """\
class Parser:
    def read(self, enabled) -> (
        int
    ): return 1 if enabled else 0
    def fallback(self):
        return 2
"""
        functions = get_python_function_list(source)
        self.assertEqual([("read", 4, 2), ("fallback", 6, 1)], [
            (f.name, f.end_line, f.cyclomatic_complexity) for f in functions
        ])

    def test_inline_annotation_keeps_bounds_with_reused_fstring_quotes(self):
        source = """\
class Parser:
    def read(self, table) -> (
        str
    ): return f"{table["["]}"
    def fallback(self):
        return "empty"
"""
        functions = get_python_function_list(source)
        self.assertEqual([("read", 4), ("fallback", 6)], [
            (f.name, f.end_line) for f in functions
        ])

    def test_interpolated_return_annotation_preserves_function_bounds(self):
        source = """\
class Parser:
    def read(self, value) -> (
        PREFIX"{types["["]}"
    ):
        if value:
            return 1
        return 0
    def fallback(self):
        return 2
"""
        for prefix in ("f", "t"):
            with self.subTest(prefix=prefix):
                functions = get_python_function_list(source.replace("PREFIX", prefix))
                self.assertEqual([("read", 7, 2), ("fallback", 9, 1)], [
                    (f.name, f.end_line, f.cyclomatic_complexity)
                    for f in functions
                ])

    def test_function_surrounded_by_global_statements(self):
        source = """
        s1 = 'global statement'
        def function(arg1,
                     arg2
                     ):
            if True:
                return False
        s2 = 'global statement'
        """
        functions = get_python_function_list(source)
        self.assertEqual(5, functions[0].nloc)
        self.assertEqual(7, functions[0].end_line)

    def test_function_end(self):
        class namespace3:
            def simple_function(self):
                pass

            blah = 42
        functions = get_python_function_list(inspect.getsource(namespace3))
        self.assertEqual(1, len(functions))
        self.assertEqual("simple_function", functions[0].name)
        self.assertEqual(3, functions[0].end_line)

    def test_nested_functions(self):
        class namespace5:
            def function1(a, b):
                def function2(a, b):
                    pass
                a = 1 if b == 2 else 3
        functions = get_python_function_list(inspect.getsource(namespace5))
        self.assertEqual(2, len(functions))
        self.assertEqual("function1.function2", functions[0].name)
        self.assertEqual(4, functions[0].end_line)
        self.assertEqual("function1", functions[1].name)
        self.assertEqual(5, functions[1].end_line)
        self.assertEqual(2, functions[1].cyclomatic_complexity)
        self.assertEqual(1, functions[1].max_nesting_depth)

    def test_deeply_nested_function_uses_each_enclosing_name_once(self):
        functions = get_python_function_list("""
def recursive_repr(fillvalue='...'):
    def decorating_function(user_function):
        def wrapper(self):
            return user_function(self)
        return wrapper
    return decorating_function
""")
        self.assertEqual(
            ['recursive_repr.decorating_function.wrapper',
             'recursive_repr.decorating_function', 'recursive_repr'],
            [f.name for f in functions])
        self.assertEqual('recursive_repr.decorating_function.wrapper( self )',
                         functions[0].long_name)

    def test_nested_function_name_after_explicit_line_join(self):
        functions = get_python_function_list(r"""
def normalize_message(prefix):
    def with_suffix(suffix):
        def \
            normalize(value):
            return prefix + value + suffix
        return normalize
    return with_suffix
""")
        self.assertEqual(
            ['normalize_message.with_suffix.normalize',
             'normalize_message.with_suffix', 'normalize_message'],
            [f.name for f in functions])

    def test_nested_functions_ended_at_eof(self):
        class namespace6:
            def function1(a, b):
                def function2(a, b):
                    pass
        functions = get_python_function_list(inspect.getsource(namespace6))
        self.assertEqual(2, len(functions))
        self.assertEqual("function1.function2", functions[0].name)
        self.assertEqual(4, functions[0].end_line)
        self.assertEqual("function1", functions[1].name)
        self.assertEqual(4, functions[1].end_line)

    def test_nested_functions_ended_at_same_line(self):
        class namespace7:
            def function1(a, b):
                def function2(a, b):
                    pass

            def function3():
                pass
        functions = get_python_function_list(inspect.getsource(namespace7))
        self.assertEqual(3, len(functions))
        self.assertEqual("function1.function2", functions[0].name)
        self.assertEqual(4, functions[0].end_line)
        self.assertEqual("function1", functions[1].name)
        self.assertEqual(4, functions[1].end_line)

    def test_inline_methods_are_reported_before_next_definition_and_eof(self):
        source = """\
class Stream:
    def read(self) -> str: ...
    async def close(self) -> None: ..."""
        functions = get_python_function_list(source)
        self.assertEqual([("read", 2, 2), ("close", 3, 3)], [
            (f.name, f.start_line, f.end_line) for f in functions
        ])

    def test_nested_inline_suite_keeps_its_continuation_and_enclosing_function(self):
        source = """\
def reader_factory():
    def read(items): return (
        items[0] if items else None
    )
    if cached:
        return cached
    return read
"""
        functions = get_python_function_list(source)
        self.assertEqual([("reader_factory.read", 4, 2), ("reader_factory", 7, 2)], [
            (f.name, f.end_line, f.cyclomatic_complexity) for f in functions
        ])

    def test_inline_docstring_shares_a_source_line_with_code(self):
        source = 'def value(): """Return the value."""; return 1'
        functions = get_python_function_list(source)
        self.assertEqual([("value", 1)], [(f.name, f.nloc) for f in functions])

    def test_nested_depth_metric_multiple_continuous_loop_statements(self):
        class namespace9:
            def function1():
                if IamOnEarth:
                    if IamOnShip:
                        return toMars()
        functions = get_python_function_list(inspect.getsource(namespace9))
        self.assertEqual(1, len(functions))
        self.assertEqual("function1", functions[0].name)
        self.assertEqual(3, functions[0].cyclomatic_complexity)
        self.assertEqual(2, functions[0].max_nesting_depth)
        self.assertEqual(5, functions[0].end_line)

    def xtest_nested_depth_metric_multiple_discrete_loop_statement(self):
        class namespace10:
            def function1():
                if IamOnEarth:
                    if not IamOnShip:
                        return toMars()
                elif IamOnMoon:
                    return backEarth()
        functions = get_python_function_list(inspect.getsource(namespace10))
        self.assertEqual(1, len(functions))
        self.assertEqual("function1", functions[0].name)
        self.assertEqual(4, functions[0].cyclomatic_complexity)
        self.assertEqual(2, functions[0].max_nesting_depth)
        self.assertEqual(7, functions[0].end_line)

    def test_odd_blank_line(self):
        code = "class c:\n" + \
                "    def f():\n" +\
                "  \n" +\
                "         pass\n"
        functions = get_python_function_list(code)
        self.assertEqual(4, functions[0].end_line)

    def test_nesting_depth_closes_suites_at_dedent(self):
        code = dedent("""
            def collect_ready(rows):
                if rows is None:
                    return []
                ready = []
                for row in rows:
                    if row.ready:
                        ready.append(row)
                return ready if ready else rows
            """)
        function, = get_python_function_list(code)
        self.assertEqual(2, function.max_nesting_depth)

    def test_nesting_depth_counts_context_manager_and_sibling_handlers(self):
        code = dedent("""
            async def read_all(client):
                try:
                    async with client.session() as session:
                        return await session.read()
                except OSError:
                    if client.closed:
                        return b''
                    raise
                finally:
                    client.flush()
            """)
        function, = get_python_function_list(code)
        self.assertEqual(2, function.max_nesting_depth)

    def test_nesting_depth_counts_with_suite(self):
        code = dedent("""
            async def read_buffer(client):
                async with client.session() as session:
                    if session.ready:
                        return await session.read()
            """)
        function, = get_python_function_list(code)
        self.assertEqual(2, function.max_nesting_depth)

    def test_nesting_depth_counts_alternative_branch_body(self):
        code = dedent("""
            def emit(record, write):
                if record.skip:
                    if record.log:
                        write("skipped")
                elif record.urgent:
                    write(record)
                else:
                    while record.has_data():
                        write(record.read())
            """)
        function, = get_python_function_list(code)
        self.assertEqual(2, function.max_nesting_depth)

    def test_nesting_depth_keeps_inline_suite_through_semicolon(self):
        code = dedent("""
            def render(record, write):
                if record.visible: write(record); write(record.text if record.loud else "")
                if record.done: write("done")
            """)
        function, = get_python_function_list(code)
        self.assertEqual(2, function.max_nesting_depth)

    def test_nesting_depth_keeps_multiline_expression_in_its_suite(self):
        code = dedent("""
            def available(primary, backup, use_primary):
                if primary is None: return backup
                if (primary
                        if use_primary else backup):
                    return primary
            """)
        function, = get_python_function_list(code)
        self.assertEqual(2, function.max_nesting_depth)

    def test_nesting_depth_separates_sibling_ternaries(self):
        code = """
        def pack(ready, cached):
            return (1 if ready else 0, 2 if cached else 0)

        def choose(enabled, ready, cached):
            return (1 if ready else 0, 2 if cached else 0) if enabled else ()
        """
        functions = get_python_function_list(code)
        self.assertEqual([('pack', 1), ('choose', 2)],
                         [(f.name, f.max_nesting_depth) for f in functions])

    def test_nesting_depth_separates_interpolated_fields_and_dictionary_values(self):
        code = """
        def spaced(active, ready):
            return f"{'on' if active else 'off'} {'ready' if ready else 'waiting'}"

        def adjacent(active, ready):
            return f"{ 'on' if active else 'off' }{ 'ready' if ready else 'waiting' :>{8 if active else 4}}"

        def guarded(active, ready):
            if active:
                return f"{('on' if active else 'off', 'ready' if ready else 'waiting')}"

        def nested(active, ready):
            return f"{('on' if ready else 'idle') if active else 'off'}"

        def alternative(active, ready):
            return 'off' if not active else f"{'ready' if ready else 'waiting'}"

        def pair(active, ready):
            return {'enabled' if active else 'disabled': 'ready' if ready else 'waiting'}

        def following(active):
            return 'on' if active else 'off'
        """
        functions = get_python_function_list(code)
        self.assertEqual([('spaced', 1), ('adjacent', 1), ('guarded', 2), ('nested', 2),
                          ('alternative', 2), ('pair', 1), ('following', 1)],
                         [(f.name, f.max_nesting_depth) for f in functions])

    def test_nesting_depth_separates_fields_of_a_nested_fstring(self):
        code = '''
        def permissions(read, write):
            return f"Access: {f'{"r" if read else "-"}{"w" if write else "-"}':>4}"

        def commented(active, ready):
            return f\"\"\"{'on' if active else 'off'}{# show readiness
                'ready' if ready else 'waiting'}\"\"\"

        def guarded(read, write, known):
            return f"{'none' if not known else f'{"r" if read else "-"}{"w" if write else "-"}'}"

        def after_nested(read, known):
            return f"{f'{"r" if read else "-"}' if known else 'none'}"

        def widths(value, wide, deep):
            return f"{value:{8 if wide else 4}}{f'{value:{8 if deep else 4}}'}"

        def following(active):
            return 'on' if active else 'off'
        '''
        functions = get_python_function_list(code)
        self.assertEqual([('permissions', 1), ('commented', 1), ('guarded', 2), ('after_nested', 2),
                          ('widths', 1), ('following', 1)],
                         [(f.name, f.max_nesting_depth) for f in functions])

    def test_nesting_depth_separates_fields_after_a_line_join(self):
        code = (
            'def status(read, write):\n'
            '    return f"{\\\n'
            "        'read' if read else '-'} {\\\n"
            "        'write' if write else '-'}\"\n"
            'def following(ok):\n'
            '    if ok: return 1\n')
        functions = get_python_function_list(code)
        self.assertEqual(
            [('status', 1), ('following', 1)],
            [(function.name, function.max_nesting_depth) for function in functions])

    def test_nesting_depth_counts_defaults_with_the_enclosing_function(self):
        code = """
        def create(ready, value):
            def save(item=value if ready else None):
                return item
            return save
        """
        functions = get_python_function_list(code)
        self.assertEqual([('create.save', 0), ('create', 1)],
                         [(f.name, f.max_nesting_depth) for f in functions])

    def test_nesting_depth_ignores_word_operators_in_a_condition(self):
        code = dedent(r"""
            def eligible(account, policy, override):
                if account.active \
                        and (policy.permits(account) or override):
                    if account.verified:
                        return True
                return False
            """)
        function, = get_python_function_list(code)
        self.assertEqual(2, function.max_nesting_depth)

    def test_nesting_depth_ignores_word_operators_in_separate_statements(self):
        code = dedent("""
            def choose(account, backup, default):
                enabled = account and account.enabled
                return (account or backup) and enabled or default
            """)
        function, = get_python_function_list(code)
        self.assertEqual(0, function.max_nesting_depth)

    def test_nesting_depth_ignores_word_operators_in_an_inline_suite(self):
        code = dedent("""
            def resolve(account, backup, default):
                if account and account.enabled: return backup or default
                return default
            """)
        function, = get_python_function_list(code)
        self.assertEqual(1, function.max_nesting_depth)

    def test_nesting_depth_ignores_word_operators_in_a_default(self):
        code = dedent("""
            def create(ready, value, enabled):
                def save(item=(ready and value) if enabled else False):
                    return item
                return save
            """)
        functions = get_python_function_list(code)
        self.assertEqual([('create.save', 0), ('create', 1)],
                         [(f.name, f.max_nesting_depth) for f in functions])

    def test_odd_line_with_comment(self):
        code = "class c:\n" + \
                "    def f():\n" +\
                "  #\n" +\
                "         pass\n"
        functions = get_python_function_list(code)
        self.assertEqual(4, functions[0].end_line)

    def test_tab_is_same_as_8_spaces(self):
        code = ' ' * 7 + "def a():\n" + \
               '\t' + "pass\n"
        functions = get_python_function_list(code)
        self.assertEqual(2, functions[0].end_line)

    def xtest_if_elif_and_or_for_while_except_finally(self):
        code = 'def a():\n' + \
                '    if elif and or for while except finally\n'
        functions = get_python_function_list(code)
        self.assertEqual(9, functions[0].cyclomatic_complexity)
        self.assertEqual(8, functions[0].max_nesting_depth)

    def test_return_annotation_interpolations_keep_the_whole_function(self):
        for annotation in (
                'f"{version}"',
                'f"{metadata["["]}"',
                'f"""Schema {metadata["tag"]}"""',
                't"{metadata["["]}"'):
            with self.subTest(annotation=annotation):
                source = (
                    'class Parser:\n'
                    '    def read(self, value) -> Annotated[int, ' + annotation + ',\n'
                    '        "payload",\n'
                    '    ]:\n'
                    '        if value:\n'
                    '            return 1\n'
                    '        return 0\n')
                functions = get_python_function_list(source)
                self.assertEqual([('read', 2, 7, 2)], [
                    (f.name, f.start_line, f.end_line, f.cyclomatic_complexity)
                    for f in functions
                ])

    def test_unindented_continuation_does_not_end_function(self):
        functions = get_python_function_list("""
def build_message(title):
    message = (
"Your account is ready. "
"Open your dashboard to get started."
    )
    return title + message

def send_notice(message):
    return message
""")
        self.assertEqual(
            [('build_message', 2, 7), ('send_notice', 9, 10)],
            [(f.name, f.start_line, f.end_line) for f in functions])

    def test_closing_parenthesis_does_not_start_function_body(self):
        functions = get_python_function_list("""
class CookieSettings:
    def __init__(self,
                 secure_protocols=("https", "wss")
                 ):
        self.secure_protocols = secure_protocols

    def accepts(self, protocol):
        return protocol in self.secure_protocols
""")
        self.assertEqual(
            [('__init__', 3, 6), ('accepts', 8, 9)],
            [(f.name, f.start_line, f.end_line) for f in functions])

    def test_interpolation_lines_do_not_end_function_body(self):
        source = (
            'def render(label):\n'
            '    return f"""{\n'
            'label.upper() if label else ""\n'
            '}"""\n')
        functions = get_python_function_list(source)
        self.assertEqual([('render', 4, 2)], [
            (f.name, f.end_line, f.cyclomatic_complexity) for f in functions
        ])

    def test_inline_suite_keeps_explicit_crlf_continuation(self):
        source = (
            "def isxdigit(c): return isdigit(c) or \\\r\n"
            "    'a' <= c <= 'f' or 'A' <= c <= 'F'\r\n")
        function, = get_python_function_list(source)
        self.assertEqual((2, 3, 2),
                         (function.end_line, function.cyclomatic_complexity, function.nloc))

    def test_multiline_inline_docstring_preserves_lines_with_code(self):
        for prefix, closing_code, expected_nloc in (
                ("", "; return 1", 2),
                ("r", "", 1),
                ("u", "; return 1", 2)):
            with self.subTest(prefix=prefix, closing_code=closing_code):
                source = f'def value(): {prefix}"""Return the\nvalue."""{closing_code}\n'
                function, = get_python_function_list(source)
                self.assertEqual((2, expected_nloc), (function.end_line, function.nloc))

    def test_inline_fstring_keeps_replacement_field_on_the_same_logical_line(self):
        source = (
            'def render(label): return f"""{\n'
            '    label.upper() if label else "untitled"\n'
            '}."""\n'
            'def fallback(): return "untitled"\n'
        )
        functions = get_python_function_list(source)
        self.assertEqual([("render", 1, 3, 2), ("fallback", 4, 4, 1)], [
            (f.name, f.start_line, f.end_line, f.cyclomatic_complexity)
            for f in functions
        ])

    def test_custom_tokenizers_keep_bracketed_inline_suite(self):
        source = (
            'def labels(name): return [name,\n'
            '    name.upper()] if name else []\n'
            'def fallback(): return []\n')
        for options in ({'addition': r'|name\.upper'}, {'token_class': lambda match: match[0]}):
            with self.subTest(options=options):
                reader, processors = self.createTestContext()

                tokens = reader.generate_tokens(source, **options)
                for processor in processors:
                    tokens = processor(tokens, reader)
                list(reader(tokens, reader))

                self.assertEqual([('labels', 1, 2, 2), ('fallback', 3, 3, 1)], [
                    (f.name, f.start_line, f.end_line, f.cyclomatic_complexity)
                    for f in reader.context.fileinfo.function_list
                ])

    def createTestContext(self):
        from lizard import FileInfoBuilder, get_extensions
        from lizard_languages.python import PythonReader

        return PythonReader(FileInfoBuilder('labels.py')), get_extensions([])

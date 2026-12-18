from lizard import analyze_file
from lizard_languages.scala import ScalaReader


def test_multiline_string_keeps_embedded_quotes_and_definitions_as_text():
    code = 'def real(): String = {\n""" a " if (x) { def fake() = 1 }\ntext """\n}\ndef after() = 1'
    functions = analyze_file.analyze_source_code('sample.scala', code).function_list
    assert [(f.name, f.cyclomatic_complexity, f.end_line) for f in functions] == [
        ('real', 1, 4), ('after', 1, 5)]


def test_quote_before_multiline_terminator_does_not_swallow_following_function():
    code = 'def real() = """quoted""""\ndef after() = if (ok) 1 else 0'
    functions = analyze_file.analyze_source_code('sample.scala', code).function_list
    assert [(f.name, f.cyclomatic_complexity) for f in functions] == [('real', 1), ('after', 2)]


def test_custom_token_callback_receives_whole_raw_string_before_caller_pattern():
    literal = '"""\nquoted""""'
    source = literal + ' <@>'

    def span(match):
        assert match.string is source
        return match.group(), match.span()

    tokens = list(ScalaReader.generate_tokens(source, r'|"""(?=\n)|<@>', span))

    assert tokens == [(literal, (0, 14)), (' ', (14, 15)), ('<@>', (15, 18))]


def test_deep_interpolation_keeps_the_decision_and_the_next_method():
    depth = 1200
    nested = 's"${' * depth + 'if (ok) 1 else 0' + '}"' * depth
    source = ('object Status {\n'
              '  def report(ok: Boolean): String = ' + nested + '\n'
              '  def next(): Int = 0\n}')

    functions = analyze_file.analyze_source_code('Status.scala', source).function_list

    assert [(f.name, f.end_line, f.cyclomatic_complexity) for f in functions] == [
        ('report', 2, 2), ('next', 3, 1)]

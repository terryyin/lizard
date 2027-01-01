import unittest
from lizard import analyze_file
from lizard_languages.js_style_regex_context import _MARK_CACHE
from lizard_languages.ruby import MyToken, RubyReader


def get_ruby_function_list(source_code):
    return analyze_file.analyze_source_code(
        "a.rb", source_code).function_list


class Test_Ruby_regex_literal_context(unittest.TestCase):

    def test_methods_that_return_an_extended_regexp_have_no_decisions(self):
        # From Rails, activerecord postgresql/quoting.rb.
        source = r'''
module Quoting # :nodoc:
  def column_name_matcher
    /
      \A
      (
        (?:
          # "schema_name"."table_name"."column_name"::type_name | function(one or no argument)::type_name
          ((?:\w+\.|"\w+"\.){,2}(?:\w+|"\w+")(?:::\w+)? | \w+\((?:|\g<2>)\)(?:::\w+)?)
        )
        (?:(?:\s+AS)?\s+(?:\w+|"\w+"))?
      )
      (?:\s*,\s*\g<1>)*
      \z
    /ix
  end

  def column_name_with_order_matcher
    /
      (?:\s+ASC|\s+DESC)?
    /ix
  end

  def quote(name)
    name ? name : 'NULL'
  end
end
'''
        self.assertEqual([('column_name_matcher', 3, 16, 1),
                          ('column_name_with_order_matcher', 18, 22, 1),
                          ('quote', 24, 26, 2)],
                         self.measures(source))

    def test_text_of_a_returned_regexp_is_not_code(self):
        for newline in '\n', '\r\n':
            with self.subTest(newline=newline):
                source = '''require "set"
def self.rule
  /
    it's # an 'if' or an "end

\\/ (?:do|end)?
/x
end
def after(a)
  a ? 1 : 2
end
'''.replace('\n', newline)

                self.assertEqual([('self.rule', 2, 8, 1), ('after', 9, 11, 2)], self.measures(source))

    def test_def_in_text_does_not_return_a_regexp(self):
        for opening, closing in (
                ('usage = %q!', '!'), ('usage = /a', ''), ('usage = "', '"'), ("usage = '", "'"),
                ('usage = `', '`'), ('puts <<~TEXT', 'TEXT'), ('=begin', '=end'),
                (r'usage = "\"', '"'), (r"usage = '\'", "'"), ('usage = "#{"', '"}"'),
                ('usage = [?\', "\'', '"]'), ('usage = [$\', "\'', '"]')):
            with self.subTest(opening=opening):
                source = opening + '''
def rule
  /
''' + closing + '''
def ratio(x, y)
  x ? 1 : x/y
end
'''
                self.assertEqual([('ratio', 5, 7, 2)], self.measures(source))

    def test_def_in_text_after_a_returned_regexp_does_not_return_one(self):
        source = '''def rule
  /a?/
end
usage = %q!
def example
  /
!
def ratio(x, y)
  x ? 1 : x/y
end
'''
        self.assertEqual([('rule', 1, 3, 1), ('ratio', 8, 10, 2)], self.measures(source))

    def test_condition_after_a_returned_regexp_keeps_its_decision(self):
        source = 'def rule\n  /(?:a)|b?/.match(@name) ? 1 : 2 # yes/no\nend\n'

        self.assertEqual([('rule', 1, 3, 2)], self.measures(source))

    def test_returned_regexp_keeps_the_decision_in_its_interpolation(self):
        source = "def rule\n  /\n    #{\n      @on ? 'a' : 'b'\n    }\n  /x\nend\n"

        self.assertEqual([2], [ccn for *_, ccn in self.measures(source)])

    def test_slash_of_a_global_variable_does_not_end_a_returned_regexp(self):
        self.assertEqual([('rule', 1, 3, 1)], self.measures('def rule\n  /a#$/(?:b)/\nend\n'))

    def test_slash_of_a_control_escape_does_not_end_a_returned_regexp(self):
        for escape in r'\c/', r'\C-/', r'\M-/':
            with self.subTest(escape=escape):
                source = 'def rule\n  /"' + escape + """
def fake
  /xn # "
end
def real(x, y)
  x ? 1 : x/y
end
"""
                self.assertEqual([('rule', 1, 5, 1), ('real', 6, 8, 2)], self.measures(source))

    def test_marker_text_in_a_returned_regexp_keeps_later_regexps(self):
        for text in '<<', '__END__':
            with self.subTest(text=text):
                source = 'def rule\n  /' + text + """/
end
def check
  text = %q{it's}
  return /(?:x)?/
end
"""
                self.assertEqual([('rule', 1, 3, 1), ('check', 4, 7, 1)], self.measures(source))

    def test_returned_regexp_leaves_no_copy_of_the_source(self):
        source = 'def rule\n  /a/\nend\n'
        cached = len(_MARK_CACHE)

        list(RubyReader.generate_tokens(source))

        self.assertEqual(cached, len(_MARK_CACHE))

    def test_tokens_after_a_returned_regexp_keep_their_positions(self):
        tokens = RubyReader.generate_tokens('def rule\n  /a?/\nend\nx = 1\n')

        self.assertEqual(
            [('def', 0), ('rule', 4), ('/a?/', 11), ('end', 16), ('x', 20), ('=', 22), ('1', 24)],
            [(token, token.begin) for token in tokens if token.strip()])

    def test_data_after_a_returned_regexp_keeps_its_tokens(self):
        data = '__END__\ndef rule\n  /\n    b\n  /x\nend\n'

        tokens = list(RubyReader.generate_tokens('def rule\n  /a/\nend\n' + data))

        self.assertEqual(['end', '\n'] + 6 * ['\n'], tokens[-8:])

    def test_private_character_in_a_string_stays_before_a_returned_regexp(self):
        source = 'icon = "\ue001"\ndef rule\n  /a/\nend\n'

        self.assertEqual(source, "".join(RubyReader.generate_tokens(source)))

    def test_private_character_before_an_interpolation_after_a_returned_regexp(self):
        source = 'def rule\n  /a/\nend\ndef icon(x)\n  "\ue001#{x ? 1 : 2}"\nend\n'

        self.assertEqual([('rule', 1, 3, 1), ('icon', 4, 6, 2)], self.measures(source))

    def test_default_regexp_on_its_own_line_after_a_returned_regexp(self):
        for name in 'f?', 'f!', 'self.f?':
            for text in "%q{it's}", '%q{its}', "/z/; t = %q{it's}":
                with self.subTest(name=name, text=text):
                    source = f'def {name}\n  /a/\nend\ns = {text}\ndef g(x =\n  /b/)\n  x ? 1 : 2\nend\n'

                    method = get_ruby_function_list(source)[1]

                    self.assertEqual(('g x = /b/ )', ['x = /b/'], 5, 8, 2),
                                     (method.long_name, method.full_parameters, method.start_line,
                                      method.end_line, method.cyclomatic_complexity))

    def test_token_type_and_offset_of_a_regexp_after_a_returned_regexp_with_a_quote(self):
        for method in ("f\n/'/", 'f\n/"/', "f\n/\n  a'\n/x", "f\n/%q{it's}/", 'f\n/a/', 'f?\n/a/'):
            for rest in ('x=/b/', 'def g(x=/b/)\nend', 'def g(x =\n  /b/)\nend', 'z=/z/\nx=/b/',
                         "m = %q{it's}\nz=/z/\nu = %q{it's}\nx=/b/", "s = %q{it's}\ndef g(x =\n  /b/)\nend"):
                source = 'def ' + method + '\nend\n' + rest
                with self.subTest(source=source):
                    tokens = list(RubyReader.generate_tokens(source))

                    self.assertEqual({MyToken}, {type(token) for token in tokens})
                    self.assertEqual(tokens, [source[token.begin:token.begin + len(token)] for token in tokens])
                    self.assertIn('/b/', [token.strip() for token in tokens])

    def test_regexp_in_a_heredoc_after_a_returned_regexp(self):
        tokens = list(RubyReader.generate_tokens('def f?\n  /a/\nend\ns = <<~T\n  #{/b?/}\nT\n'))

        self.assertIn('/b?/', tokens)

    def test_marker_character_in_a_string_after_a_returned_regexp(self):
        source = 'def rule\n  /"/\nend\ns = "\ue000"\nt = [1].map { return /b?/ }\n'

        self.assertEqual(source, "".join(RubyReader.generate_tokens(source)))

    def test_source_of_a_string_subclass_has_one_cached_copy(self):
        class Source(str):
            pass
        source = Source('def ratio(a)\n  a / 2\nend\n')
        list(RubyReader.generate_tokens(source))
        cached = len(_MARK_CACHE)

        list(RubyReader.generate_tokens(source))

        self.assertEqual(cached, len(_MARK_CACHE))

    def test_operator_method_after_a_call_is_not_a_returned_regexp(self):
        source = 'builder.\ndef def\n  /(other)\n  other ? 1 : 2\nend\nhalf = 4 / 2\n'

        self.assertEqual([(2, 5, 2)], [measures[1:] for measures in self.measures(source)])

    def test_directive_in_a_returned_regexp_applies(self):
        for directive, expected in ('lizard forgives', [('after', 6, 7, 1)]), ('GENERATED CODE', []):
            with self.subTest(directive=directive):
                source = 'def rule\n  /\n    a # ' + directive + '\n  /x\nend\ndef after\nend\n'

                self.assertEqual(expected, self.measures(source))

    def test_token_addition_applies_in_a_returned_regexp(self):
        tokens = list(RubyReader.generate_tokens('def rule\n  /;;/\nend\n', '|;;'))

        self.assertIn(';;', tokens)

    def measures(self, source):
        return [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity)
                for f in get_ruby_function_list(source)]

    def test_return_regex_exposes_ternary_condition(self):
        functions = get_ruby_function_list(
            'def a(s)\n return /#/ =~ s ? 1 : 0\nend\n')
        self.assertEqual([('a', 2)], [
            (f.name, f.cyclomatic_complexity) for f in functions])

    def test_plain_regex_after_an_append(self):
        source = r'''
def append_defaults(rules, enabled)
  rules << %r{#} << /\A(?:end|quit)?\z/ if enabled
end

def append_guard(rules, input, enabled)
  rules << /#/ if /#/ =~ input && enabled
end

def append_prefix(rules, prefix)
  rules << /#{prefix.delete_suffix('/')}/
end

def normalized_shift(enabled)
  self.<< / (enabled ? 2 : 1) / 3
end

def normalize(batch, wide)
  batch::<< / (wide ? 8 : 4) / 2
end
'''

        functions = get_ruby_function_list(source)

        self.assertEqual(
            [('append_defaults', 4, 2), ('append_guard', 8, 3),
             ('append_prefix', 12, 1), ('normalized_shift', 16, 2),
             ('normalize', 20, 2)],
            [(function.name, function.end_line, function.cyclomatic_complexity)
             for function in functions])

    def test_continued_shift_call_keeps_division(self):
        for call in ('batch. \\\n    <<', 'batch:: # Use the default size.\n    <<'):
            with self.subTest(call=call):
                source = f'def normalize(batch, wide)\n  {call} / (wide ? 8 : 4) / 2\nend\n'

                function, = get_ruby_function_list(source)

                self.assertEqual(('normalize', 4, 2),
                                 (function.name, function.end_line, function.cyclomatic_complexity))

    def test_append_examples_in_heredocs_stay_text(self):
        for example in ("<<~'RUBY'\n  rules << /#/ if enabled\nRUBY",
                        "`cat <<'RUBY'\nrules << /#/ if enabled\nRUBY\n`",
                        "expect_offense(<<~RUBY)\n  rules << /#/ if enabled\nRUBY",
                        "<<~SQL.squish\n  rules << /#/ if enabled\nSQL",
                        "foo(<<~EOS, 1)\n  rules << /#/ if enabled\nEOS",
                        "x = <<~EOS.strip\n  rules << /#/ if enabled\nEOS",
                        "render <<DOC\nrules << /#/ if enabled\nDOC"):
            with self.subTest(example=example):
                source = f"""
def example
  {example}
end

def append_rules(rules, enabled)
  rules << /#/ if enabled
end
"""

                functions = get_ruby_function_list(source)

                self.assertEqual([('example', 1), ('append_rules', 2)], [
                    (f.name, f.cyclomatic_complexity) for f in functions])

    def test_append_examples_in_a_second_heredoc_stay_text(self):
        for label in ('A', 'B'):
            with self.subTest(label=label):
                source = f"""
def example
  foo(<<~A, <<~{label})
    first
  A
    rules << /#/ if enabled
  {label}
end
def after; end
"""

                functions = get_ruby_function_list(source)

                self.assertEqual([('example', 1), ('after', 1)], [
                    (f.name, f.cyclomatic_complexity) for f in functions])

    def test_append_after_a_heredoc_opener_is_code(self):
        source = """
def example(rules, enabled)
  text = <<~EOS; rules << /#/ if enabled
    first
  EOS
end
"""

        function, = get_ruby_function_list(source)

        self.assertEqual(2, function.cyclomatic_complexity)

    def test_backtick_operator_does_not_hide_later_regexps(self):
        prefixes = (
            'def capture(shell, command)\n  shell.`(command)\nend\n',
            'def `(command)\n  capture(command)\nend\n',
            'module ShellOperators\n  alias_method :execute, :`\nend\n',
            'expect(shell).to receive(:`).with(command)\n',
            'text =~ /:/; prefix = $`\n',
            'class Shell\n  alias execute `\nend\n',
            'class Shell\n  alias execute # Save the command method.\n    `\nend\n',
            'class Shell\n  undef `\nend\n',
            'command = method :`\n',
            'output = `printf "#{method(:`).name}"`\n',
        )
        usage = r'''
def ignore_rules(rules, count)
  rules << /\Awhen\z/
  return /#/ if count > 0
end

def dispatch(command)
  command if /#/ =~ command
end
'''
        for prefix in prefixes:
            with self.subTest(prefix=prefix):
                functions = get_ruby_function_list(prefix + usage)

                self.assertEqual(
                    [('ignore_rules', 2), ('dispatch', 2)],
                    [(function.name, function.cyclomatic_complexity)
                     for function in functions[-2:]])
                self.assertEqual(11, functions[-1].token_count)

    def test_member_division_keeps_condition_and_tokens(self):
        functions = get_ruby_function_list(
            'def divide(obj,a,b,c)\n obj.return / (a || b) / c\nend\n')
        self.assertEqual(1, len(functions))
        self.assertEqual(2, functions[0].cyclomatic_complexity)
        self.assertEqual(22, functions[0].token_count)

    def test_split_and_gsub_regex_controls_keep_conditions(self):
        split_fn = get_ruby_function_list(
            'def a(s)\n s.split(/"/).include?(s) || s.nil?\nend\n')[0]
        gsub_fn = get_ruby_function_list(
            'def a(s)\n s.gsub(/#/, "") || s\nend\n')[0]
        self.assertEqual(2, split_fn.cyclomatic_complexity)
        self.assertEqual(2, gsub_fn.cyclomatic_complexity)


class Test_Ruby_regex_after_a_keyword(unittest.TestCase):
    """After a keyword such as `if` or `when`, a `/` starts a regex."""

    def tokens(self, code):
        return [t for t in RubyReader.generate_tokens(code) if not t.isspace()]

    def test_end_in_a_regex_after_if_does_not_end_the_block(self):
        functions = get_ruby_function_list(r'''
def strip_end(g)
  if /^\s*end\s*$/.match?(g)
    g
  end
  1
end

def last
  1
end
''')
        self.assertEqual(
            [('strip_end', 2, 7), ('last', 9, 11)],
            [(f.name, f.start_line, f.end_line) for f in functions])

    def test_interpolated_regex_after_an_append_keeps_its_guard(self):
        functions = get_ruby_function_list(r'''
def append_pattern(rules, value)
  rules << /a#{value}b/ if value && rules
end
def next_method; end
''')
        self.assertEqual(
            [('append_pattern', 4, 3), ('next_method', 5, 1)],
            [(f.name, f.end_line, f.cyclomatic_complexity) for f in functions])

    def test_question_marks_in_a_regex_after_a_keyword_add_no_complexity(self):
        functions = get_ruby_function_list(r'''
def check(a, b)
  return 1 if /^(ab)?$/ =~ a
  return 2 unless /[cd]?/.match?(b)
  while /(x)?y/ =~ a
    a = a[1..]
  end
  a and /(z)?/.match?(b)
end
''')
        self.assertEqual([5], [f.cyclomatic_complexity for f in functions])

    def test_regex_after_each_keyword_is_one_token(self):
        for keyword in ('if', 'unless', 'elsif', 'when', 'while', 'until',
                        'and', 'or', 'not', 'then', 'return', 'next',
                        'break'):
            self.assertEqual([keyword, '/a b/i', '.', 'match?', 's'],
                             self.tokens(keyword + ' /a b/i.match? s'))

    def test_division_stays_division(self):
        self.assertEqual(['a', '/', 'b', '/', 'c'], self.tokens('a / b / c'))
        self.assertEqual(['x', '/', '=', '2'], self.tokens('x /= 2'))
        self.assertEqual(['def', '/', '(', 'o', ')'], self.tokens('def /(o)'))
        self.assertEqual(['1', '/', '2', 'if', 'c'], self.tokens('1 / 2 if c'))
        self.assertEqual(['@when', '/', 'a', '/', 'b'],
                         self.tokens('@when / a / b'))
        self.assertEqual(['@@if', '/', 'a', '/', 'b'],
                         self.tokens('@@if / a / b'))

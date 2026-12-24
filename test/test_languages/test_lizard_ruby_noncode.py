import subprocess
import sys
from time import process_time

import lizard
import pytest
from lizard import analyze_file


@pytest.mark.parametrize(('source', 'line'), [
    ('def real\n 1\nend\n__END__\ndef fake\n if x\n end\nend\n', 1),
    ('def real\n=begin\nif fake\n=end\n1\nend\n', 1),
    ('=begin example\ndef fake\n if x\n end\nend\n=end\ndef real\n1\nend\n', 7),
])
def test_documentation_and_data_do_not_count_as_code(source, line):
    result = analyze_file.analyze_source_code('sample.rb', source)
    assert [(f.name, f.start_line, f.cyclomatic_complexity)
            for f in result.function_list] == [('real', line, 1)]
    assert result.nloc == 3


@pytest.mark.parametrize('expression', ['__END__value', '__END__ = 1'])
def test_only_a_bare_data_marker_line_ends_executable_source(expression):
    source = f'def real\n{expression}\n if x\n  1\n end\nend\n'
    result = analyze_file.analyze_source_code('sample.rb', source)
    assert result.nloc == 6
    assert [(f.name, f.cyclomatic_complexity)
            for f in result.function_list] == [('real', 2)]


def test_generated_code_text_in_documentation_does_not_end_analysis():
    source = '=begin\nGENERATED CODE\n=end\ndef real\n if x\n  1\n end\nend\n'
    result = analyze_file.analyze_source_code('sample.rb', source)
    assert [(f.name, f.start_line, f.cyclomatic_complexity)
            for f in result.function_list] == [('real', 4, 2)]
    assert result.nloc == 5


def test_generated_code_comment_still_ends_analysis():
    source = 'def real\n 1\nend\n# GENERATED CODE\ndef skipped\n 2\nend\n'
    result = analyze_file.analyze_source_code('sample.rb', source)
    assert [f.name for f in result.function_list] == ['real']


def test_standalone_heredoc_body_counts_as_literal_text():
    source = '''
def notice
  <<~MESSAGE
    Use the new settings if you changed teams.
    Keep your presets until your trial ends.
  MESSAGE
end

def template
  body = <<~'TEMPLATE'
    Account: #{account.name if account}
  TEMPLATE
  body
end

def shift_pages(pages, mask)
  limit = pages <<~mask
  mask
  limit
end
'''
    result = analyze_file.analyze_source_code('notices.rb', source)

    assert [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity)
            for f in result.function_list] == [
        ('notice', 2, 7, 1), ('template', 9, 14, 1), ('shift_pages', 16, 20, 1),
    ]


def test_continued_shift_does_not_consume_the_following_branch():
    source = r'''
def shift_pages(pages, mask, display)
  limit = pages \
    <<~mask
  acknowledge(limit) if display
  mask
  limit
end
'''

    function, = analyze_file.analyze_source_code('pages.rb', source).function_list

    assert function.cyclomatic_complexity == 2


def test_heredoc_with_simple_references_keeps_following_method():
    source = '''
def overview(label)
  help = <<~HELP
    You'll see your version in the settings.
  HELP
  info = <<~INFO
    Here's the #{label}: #{Bundle::VERSION}
  INFO
  [help, info]
end

def verified
  'ready'
end
'''
    result = analyze_file.analyze_source_code('bundle.rb', source)

    assert [(f.name, f.start_line, f.end_line) for f in result.function_list] == [
        ('overview', 2, 10), ('verified', 12, 14),
    ]


def test_heredoc_before_a_call_closing_parenthesis_preserves_later_code():
    source = '''
def prepare(checker)
  checker.verify(<<~RUBY)
    if requested
      authorize
    end
  RUBY
  use_fallback if enabled?
end
'''

    result = analyze_file.analyze_source_code('verify.rb', source)

    assert [(f.name, f.start_line, f.end_line, f.nloc, f.cyclomatic_complexity)
            for f in result.function_list] == [('prepare', 2, 9, 8, 2)]


def test_heredoc_keeps_the_named_arguments_after_the_opener():
    source = '''
def prepare(checker, keyword)
  checker.verify(<<~RUBY, keyword: keyword)
    Use the new settings if the trial ends.
  RUBY
  use_fallback if enabled?
end
'''

    function, = analyze_file.analyze_source_code('verify.rb', source).function_list

    assert (function.end_line, function.cyclomatic_complexity) == (7, 2)


@pytest.mark.parametrize('call', [
    'checker.verify(<<~RUBY.squish)',
    'checker.verify "rules.rb", <<~RUBY',
    'checker.verify(<<~"RUBY")',
    'checker.verify(<<~RUBY) # generated help',
])
def test_heredoc_keeps_text_in_command_arguments_and_receiver_calls(call):
    source = f'''def prepare(checker)
  {call}
    verify if configured
  RUBY
  use_fallback if enabled?
end
'''

    function, = analyze_file.analyze_source_code('verify.rb', source).function_list

    assert (function.end_line, function.cyclomatic_complexity) == (6, 2)


def test_heredoc_counts_expressions_and_skips_surrounding_text():
    source = '''def status(enabled)
  format(<<~BODY)
    try again if the service is busy
    result: #{enabled ? "on" : "off"}
    end
  BODY
end

def ready
  true
end
'''

    result = analyze_file.analyze_source_code('status.rb', source)

    assert [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity)
            for f in result.function_list] == [('status', 1, 7, 2), ('ready', 9, 11, 1)]


def test_bare_heredoc_command_and_shift_by_a_local():
    source = '''def install
  run <<-RUBY
    use_defaults if configured?
  RUBY
  restore if failed?
end

def by_parameter(pages, size)
  pages <<~size
  reload if changed?
  size
end

def by_assignment
  size = 16
  pages <<-size
  reload if changed?
  size
end
'''

    result = analyze_file.analyze_source_code('install.rb', source)

    assert [(f.name, f.end_line, f.cyclomatic_complexity) for f in result.function_list] == [
        ('install', 6, 2), ('by_parameter', 12, 2), ('by_assignment', 19, 2),
    ]


def test_a_command_with_the_name_of_a_parameter_starts_a_heredoc():
    source = '''def output_from(puts)
  puts
end

def generated_help
  puts <<~TEXT
    Report if the order shipped.
  TEXT
end
'''

    result = analyze_file.analyze_source_code('report.rb', source)

    assert [(f.name, f.cyclomatic_complexity) for f in result.function_list] == [
        ('output_from', 1), ('generated_help', 1)]


@pytest.mark.parametrize('parameters', [
    '(pages, ready, size:)', ' pages, ready, size = 1', '(pages, ready,\n         size)',
    '(\n  ready, # the guard\n  size: 1,\n  pages: []\n)',
])
def test_every_parameter_can_be_the_operand_of_a_shift(parameters):
    source = f'''def mask{parameters}
  pages <<~size
  save if ready
  size
end
'''

    function, = analyze_file.analyze_source_code('pages.rb', source).function_list

    assert (function.end_line, function.cyclomatic_complexity) == (source.count('\n'), 2)


def test_a_block_parameter_can_be_the_operand_of_a_shift():
    source = '''def mask(ready, books)
  books.each { |pages, size|
    log "Mask #{pages}"
    pages <<~size
    save if ready
    size
  }
end
'''

    function, = analyze_file.analyze_source_code('pages.rb', source).function_list

    assert (function.end_line, function.cyclomatic_complexity) == (8, 2)


@pytest.mark.parametrize('block', [
    '{ |puts| log puts }', '{ |puts| log "Job #{puts}" }', '{ |puts| puts.each { |job| log job } }',
    'do |puts| log puts end', 'do |puts|\n    log puts\n  end',
])
def test_a_block_parameter_does_not_outlive_its_block(block):
    source = f'''def explain(jobs)
  jobs.each {block}
  puts <<~HELP
    Skip the job if enabled.
  HELP
end
'''

    function, = analyze_file.analyze_source_code('explain.rb', source).function_list

    assert (function.end_line, function.cyclomatic_complexity) == (source.count('\n'), 1)


@pytest.mark.parametrize('pattern', [
    '{ body: copy }', '{ body:\n      copy }', 'body: copy',
    '{\n    copy: ^(body())\n  }',
])
def test_heredoc_receiver_can_share_a_nonbinding_pattern_name(pattern):
    source = '''def email_body(payload)
  case payload
  in PATTERN
    render(copy)
  else
    return
  end
  body <<~TEXT
    return copy if ready
  TEXT
end
'''.replace('PATTERN', pattern)

    function, = analyze_file.analyze_source_code('email.rb', source).function_list

    assert function.cyclomatic_complexity == 1


def test_a_hash_pair_does_not_hide_a_heredoc():
    source = '''def archive(response)
  handlers = {
    response => { body: }
  }
  body <<~TEXT
    Skip if already archived.
  TEXT
end
'''

    function, = analyze_file.analyze_source_code('archive.rb', source).function_list

    assert (function.end_line, function.cyclomatic_complexity) == (8, 1)


@pytest.mark.parametrize('call', [
    'configure :report,\n    format => default_format',
    'configure :report, # Explicit format\n    format => default_format',
    'configure(\n    format => default_format\n  )',
    'configure \\' '\n    format => default_format',
])
def test_continued_hash_argument_does_not_bind_a_heredoc_receiver(call):
    source = '''def render_report(format)
  CALL
  default_format <<~TEXT
    skip if disabled?
  TEXT
end
'''.replace('CALL', call)

    function, = analyze_file.analyze_source_code('report.rb', source).function_list

    assert function.cyclomatic_complexity == 1


@pytest.mark.parametrize('last_argument', ['<<~\'FOOTER\'', 'footer: <<~\'FOOTER\''])
def test_multiple_heredoc_bodies_keep_the_call_guard_and_interpolation(last_argument):
    source = '''def status(enabled)
  format(<<~HEADER, <<~BODY, ARGUMENT) if enabled
    Include the report if available.
  HEADER
    Status: #{enabled ? "on" : "off"}
    end
  BODY
    #{warn("offline") if enabled}
  FOOTER
end

def ready
  true
end
'''.replace('ARGUMENT', last_argument)

    result = analyze_file.analyze_source_code('status.rb', source)

    assert [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity)
            for f in result.function_list] == [('status', 1, 10, 3), ('ready', 12, 14, 1)]


def test_bare_command_can_use_several_heredocs():
    source = '''def command
  format <<~FIRST, <<~SECOND
    Cancel if the order shipped.
  FIRST
    Report if requested.
  SECOND
end
'''

    function, = analyze_file.analyze_source_code('command.rb', source).function_list

    assert (function.end_line, function.cyclomatic_complexity, function.token_count) == (7, 1, 6)


def test_bare_queue_keeps_single_quoted_body_interpolation_literal():
    source = '''def generated_help(show_details)
  format <<~'TEMPLATE', <<~DETAILS
    Show #{show_details ? 'account' : 'summary'}.
  TEMPLATE
    Account details.
  DETAILS
end
'''

    analyzer = lizard.FileAnalyzer(lizard.get_extensions(['nd']))
    function, = analyzer.analyze_source_code('help.rb', source).function_list

    assert (function.end_line, function.cyclomatic_complexity, function.max_nesting_depth) == (7, 1, 0)


def test_documentation_quote_does_not_hide_following_regex():
    source = "=begin\nWhat's this?\n=end\ndef real\n if /if/ =~ x\n  1\n end\nend\n"
    result = analyze_file.analyze_source_code('sample.rb', source)
    assert [(f.name, f.start_line, f.cyclomatic_complexity)
            for f in result.function_list] == [('real', 4, 2)]
    assert result.nloc == 5


def test_documentation_marker_inside_percent_literal_is_still_text():
    source = 'def real\n  value = %q(\n=begin\n)\n  if /if/ =~ value\n    1\n  end\nend\n'
    result = analyze_file.analyze_source_code('sample.rb', source)
    assert [(f.name, f.start_line, f.cyclomatic_complexity)
            for f in result.function_list] == [('real', 1, 2)]
    assert result.nloc == 8


def test_percent_string_counts_only_executable_interpolation():
    source = r'''
def lines(enabled, framework)
  %(#{"# " if enabled}require "#{framework}" if configured)
end

def literal(enabled, framework)
  %q(#{"# " if enabled}require "#{framework}" if configured)
end

def escaped
  %Q(\#{legacy if active} report #{name if available})
end
'''

    result = analyze_file.analyze_source_code('config.rb', source)

    assert [(f.name, f.cyclomatic_complexity)
            for f in result.function_list] == [('lines', 2), ('literal', 1), ('escaped', 2)]


def test_interpolation_does_not_make_a_data_marker_start_a_line():
    source = 'def real\n  __END__ = 1\n  "#{__END__\n}"\nend\ndef following\n  1\nend\n'
    result = analyze_file.analyze_source_code('sample.rb', source)
    assert [(f.name, f.start_line) for f in result.function_list] == [
        ('real', 1), ('following', 6),
    ]


def _run_forgiveness_check(tmp_path, prefix):
    source = tmp_path / 'warning.rb'
    source.write_text(prefix + 'def real\n if x then 1 end\n if y then 2 end\n if z then 3 end\nend\n')
    result = subprocess.run(
        [sys.executable, lizard.__file__, '-C', '3', '-w', str(source)],
        capture_output=True, text=True, cwd=tmp_path,
    )
    return source, result


def test_documentation_does_not_forgive_a_ruby_warning(tmp_path):
    source, result = _run_forgiveness_check(tmp_path, '=begin\n#lizard forgive\n=end\n')
    assert result.returncode == 1, result.stderr
    assert f'{source}:4: warning: real has' in result.stdout


def test_a_ruby_comment_can_forgive_a_warning(tmp_path):
    _, result = _run_forgiveness_check(tmp_path, '#lizard forgive\n')
    assert result.returncode == 0, result.stderr
    assert 'warning: real has' not in result.stdout


@pytest.mark.parametrize('command', [
    'puts <<~HELP', 'raise UsageError, <<~HELP', 'expect(notice).to eq <<~HELP',
    "return <<~'HELP' unless tap", 'puts <<~HELP # if asked', 'log([<<~HELP,\n  notice])'])
def test_text_with_an_apostrophe_does_not_hide_its_method(command):
    opener, _, rest = command.partition('\n')
    source = f'''
def explain(tap)
  notice = <<~NOTICE
    It's ready.
  NOTICE
  {opener}
    To do this in #{{tap.path}} with #{{Gem.ruby}}, use the author's settings.
  HELP
  {rest}
  finish if notice
end

def verified
  ready
end
'''
    result = analyze_file.analyze_source_code('notices.rb', source)

    assert [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity)
            for f in result.function_list] == [
        ('explain', 2, 11, 2 + ('unless' in command)), ('verified', 13, 15, 1)]


def test_a_shift_of_a_local_keeps_the_guard_before_its_operand_line():
    source = '''
def mask(pages, size)
  pages <<~size
  save if ready
  size
end
'''
    function, = analyze_file.analyze_source_code('pages.rb', source).function_list

    assert (function.end_line, function.cyclomatic_complexity) == (6, 2)


def test_many_shifts_do_not_search_the_file_again_for_a_closing_label():
    def cost(shifts):
        source = 'def mask(pages)\n' + '  pages <<~MASK\n' * shifts + '  save if ready\nend\n'
        start = process_time()
        function, = analyze_file.analyze_source_code('pages.rb', source).function_list
        assert (function.end_line, function.cyclomatic_complexity) == (shifts + 3, 2)
        return process_time() - start

    # Four times the lines take about four times as long in a single pass,
    # and more than ten times when each shift reads the rest of the file.
    assert min(cost(8000) for _ in range(2)) < 8 * min(cost(2000) for _ in range(3))


def test_a_guarded_command_heredoc_keeps_its_text_out_of_the_method():
    source = '''def explain(enabled)
  puts <<~HELP.strip if enabled # it's optional
    Skip the job if disabled.
  HELP
end
'''

    function, = analyze_file.analyze_source_code('explain.rb', source).function_list

    assert (function.end_line, function.cyclomatic_complexity) == (5, 2)


@pytest.mark.parametrize('opener', [
    'puts <<~HELP', 'puts <<~"HELP".strip', 'Kernel.puts <<~HELP if tap', 'notes << <<~HELP',
    'reports.each do |puts| log puts end\n  puts <<~HELP'])
@pytest.mark.parametrize('text', [
    "To do this, use the 'Help' button.", 'Run "do" with #{tap.map { |name| name[1..] }}.'])
def test_quotes_in_a_later_heredoc_do_not_hide_its_method(opener, text):
    source = f'''
def explain(tap, reports, notes)
  notice = <<~NOTICE
    It's ready.
  NOTICE
  {opener}
    {text}
  HELP
  finish if notice
end

def verified
  ready
end
'''
    result = analyze_file.analyze_source_code('notices.rb', source)

    last_line = source.count('\n') - 4
    assert [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity)
            for f in result.function_list] == [
        ('explain', 2, last_line, 2 + (' if tap' in opener)), ('verified', last_line + 2, last_line + 4, 1)]


@pytest.mark.parametrize('append', [
    '@changes <<-delta', '$changes <<-delta', 'self <<-delta', 'changes(1) <<-delta', 'changes <<-delta',
    'changes.each do |change|\n    change <<-delta\n  end'])
def test_an_apostrophe_in_a_comment_does_not_turn_an_append_into_a_heredoc(append):
    source = f'''def undo(changes, delta, verbose)
  {append}
  # Don't log twice.
  log(delta) if verbose
  delta
end
'''
    function, = analyze_file.analyze_source_code('undo.rb', source).function_list

    assert (function.end_line, function.cyclomatic_complexity) == (source.count('\n'), 2)


def test_a_guard_in_an_argument_after_the_opener_counts():
    source = '''def report(verbose, details)
  puts <<~HELP, "Details: #{details if verbose}", %(#{" (copy)" if verbose})
    Usage: demo
  HELP
end
'''
    function, = analyze_file.analyze_source_code('report.rb', source).function_list

    assert (function.end_line, function.cyclomatic_complexity) == (5, 3)


@pytest.mark.parametrize('text', [
    "end of input: can't read more", "in production, don't do this.", "when it's done, stop"])
def test_text_that_starts_with_a_keyword_does_not_end_its_method(text):
    source = f'''def usage(debug)
  report <<~HELP
    {text}
  HELP
  trace if debug
end

def report(text)
  puts text
end
'''
    result = analyze_file.analyze_source_code('usage.rb', source)

    assert [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity) for f in result.function_list] == [
        ('usage', 1, 6, 2), ('report', 8, 10, 1)]


@pytest.mark.parametrize('line_end', ['\n', '\r\n'])
@pytest.mark.parametrize('command', ['', 'puts '])
def test_an_endless_method_ends_on_the_line_of_its_heredoc_opener(command, line_end):
    source = f'''def banner = {command}<<~TEXT
  Welcome
TEXT
def after(ready)
  log if ready
end
'''.replace('\n', line_end)
    result = analyze_file.analyze_source_code('banner.rb', source)

    assert [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity) for f in result.function_list] == [
        ('banner', 1, 1, 1), ('after', 4, 6, 2)]


def test_a_label_in_the_data_section_does_not_close_a_heredoc():
    source = '''def finish(lines)
  lines <<"END"
end
__END__
BEGIN
END
def example
end
'''
    result = analyze_file.analyze_source_code('finish.rb', source)

    assert [(f.name, f.start_line, f.end_line) for f in result.function_list] == [('finish', 1, 3)]


@pytest.mark.parametrize('setup', ['', '  amount = fee\n', '  fees.each { |amount| pay amount }\n'])
def test_an_append_of_a_negated_local_keeps_a_continued_guard(setup):
    parameters = 'ledger, fee, approved' if setup else 'ledger, amount, approved'
    source = f'''def refund({parameters})
{setup}  ledger <<-amount if approved &&
    amount.positive?
  audit if approved
  amount
end
'''
    function, = analyze_file.analyze_source_code('refund.rb', source).function_list

    assert (function.end_line, function.cyclomatic_complexity) == (source.count('\n'), 4)


def test_a_lowercase_label_that_is_no_variable_starts_a_heredoc():
    source = '''def explain(enabled)
  puts <<-eos
    Skip the job if enabled.
  eos
  raise UsageError, \\
    <<~eos if enabled
      Stop if you see this.
    eos
end
'''
    function, = analyze_file.analyze_source_code('explain.rb', source).function_list

    assert (function.end_line, function.cyclomatic_complexity) == (9, 2)


@pytest.mark.parametrize('literal', ['<<~TEXT\n    #{CODE}\n  TEXT', '%(#{CODE})'])
def test_a_regexp_after_an_operator_in_an_interpolation_is_not_code(literal):
    code = 'line if line =~ /unless "/'
    source = '''def quote(line)
  puts ''' + literal.replace('CODE', code) + '''
end
def after(ready)
  log if ready
end
'''
    result = analyze_file.analyze_source_code('quote.rb', source)

    assert [(f.name, f.cyclomatic_complexity) for f in result.function_list] == [('quote', 2), ('after', 2)]


def test_a_shift_on_the_last_line_does_not_search_for_its_label_before_it():
    source = '''def mask(pages)
  pages if pages
end
MASK
puts <<MASK'''
    function, = analyze_file.analyze_source_code('mask.rb', source).function_list

    assert (function.end_line, function.cyclomatic_complexity) == (3, 2)


@pytest.mark.parametrize(('openers', 'first', 'second'), [
    ("<<~'RAW', <<~TEXT", '#{raw && 1}\n  RAW', '#{name || 1}\n  TEXT'),
    ("<<~TEXT, <<~'RAW'", '#{name || 1}\n  TEXT', '#{raw && 1}\n  RAW'),
])
def test_only_the_unquoted_heredoc_of_a_line_has_code(openers, first, second):
    source = f'def banner(name)\n  puts {openers}\n    {first}\n    {second}\nend\n'

    function, = analyze_file.analyze_source_code('banner.rb', source).function_list

    assert (function.end_line, function.nloc, function.cyclomatic_complexity) == (7, 7, 2)


@pytest.mark.parametrize('text', ['Hello #{format_name(user)}', 'Hello #{names.join(", ")}'])
def test_a_percent_string_in_a_default_keeps_the_rest_of_the_method(text):
    source = f'def greet(label = %({text}), loud = false)\n  log if loud\nend\n'

    function, = analyze_file.analyze_source_code('greet.rb', source).function_list

    assert (function.parameter_count, function.end_line, function.cyclomatic_complexity) == (2, 3, 2)


@pytest.mark.parametrize('description', ['%(shows #{role})', '%Q(shows #{roles.map { |r| r }})'])
def test_an_example_keeps_its_percent_string_description(description):
    source = f'it {description} do\n  visit if ready\nend\n'

    function, = analyze_file.analyze_source_code('role_spec.rb', source).function_list

    assert (function.name, function.end_line, function.cyclomatic_complexity) == (description, 3, 2)


@pytest.mark.parametrize('ledger', ['(ledger)\n', '\n    ledger, = accounts', '\n    ledger, status = account'])
def test_an_append_of_a_negated_method_result_is_not_a_heredoc(ledger):
    source = f'''class Payment
  def refund{ledger}
    ledger <<-amount
    audit if approved
  end

  def total
    amount
  end
end
'''
    functions = analyze_file.analyze_source_code('payment.rb', source).function_list

    assert [(f.name, f.end_line, f.cyclomatic_complexity) for f in functions] == [('refund', 6, 2), ('total', 10, 1)]

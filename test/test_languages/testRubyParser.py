import unittest
from lizard import FileAnalyzer, analyze_file, get_extensions


def get_ruby_function_list(source_code):
    return analyze_file.analyze_source_code(
        "a.rb", source_code).function_list


class Test_parser_for_Ruby(unittest.TestCase):

    def test_empty(self):
        functions = get_ruby_function_list("")
        self.assertEqual(0, len(functions))

    def test_no_function(self):
        result = get_ruby_function_list(''' p "1" ''')
        self.assertEqual(0, len(result))

    def test_one_function(self):
        result = get_ruby_function_list('''
            def f
            end
                ''')
        self.assertEqual(1, len(result))
        self.assertEqual("f", result[0].name)
        self.assertEqual(0, result[0].parameter_count)
        self.assertEqual(1, result[0].cyclomatic_complexity)
        self.assertEqual(2, result[0].length)

    def test_anonymous_parameters_count_as_formal_slots(self):
        code = '''
def connect(adapter: nil, **)
  adapter
end

def clear_entries(*)
  @entries.clear
end

def visit_entries(&)
  @entries.each(&)
end

def dispatch(action, ...)
  public_send(action, ...)
end

def import_rows(rows, *, **, &)
  @store.import(rows, *, **, &)
end
'''

        functions = get_ruby_function_list(code)

        self.assertEqual(
            [('connect', 2), ('clear_entries', 1), ('visit_entries', 1),
             ('dispatch', 2), ('import_rows', 4)],
            [(fn.name, fn.parameter_count) for fn in functions])
        self.assertEqual(['action'], functions[3].parameters)
        self.assertEqual(['rows'], functions[4].parameters)

    def test_nested_default_and_destructuring_keep_outer_slots(self):
        source = '''
def destructure(*, (key, value))
  store(key, value)
end

def default_forward(*, source: build_default(0, *))
  source
end

def register_event(event, format:, message: render(event, output: format))
  record(event, message)
end
'''

        functions = get_ruby_function_list(source)

        self.assertEqual(
            [('destructure', 2, []), ('default_forward', 2, ['source']),
             ('register_event', 3, ['event', 'format', 'message'])],
            [(fn.name, fn.parameter_count, fn.parameters) for fn in functions])

    def test_each_slot_keeps_its_own_name_whatever_its_default_is(self):
        source = '''
def write_node(name: :"", value: default_node(source, node))
end

def connect(adapter: nil, **)
end

def label(text: "", **)
end

def retry_job(job, limit = 3, *rest, queue:, wait: 5, **options, &block)
end

def (registry).fetch(key)
end

def next_id(id) (id + step) end
'''

        functions = get_ruby_function_list(source)

        self.assertEqual(
            [(2, ['name', 'value']), (2, ['adapter']), (2, ['text']),
             (7, ['job', 'limit', 'rest', 'queue', 'wait', 'options', 'block']), (1, ['key']), (1, ['id'])],
            [(fn.parameter_count, fn.parameters) for fn in functions])

    def test_an_empty_regexp_default_keeps_the_header_and_later_methods(self):
        source = '''
def expect_warning(expected=//)
  log(expected)
end

def scan(line, patterns = [//], fallback: match(//)) # do not log
  log(line)
end

def match_all(first = //, # (the default
              last = 1)
  log(first)
end

def after(line)
  log(line) if line
end
'''

        functions = get_ruby_function_list(source)

        self.assertEqual(
            [('expect_warning', 2, 4, 1, 1), ('scan', 6, 8, 1, 3),
             ('match_all', 10, 13, 1, 2), ('after', 15, 17, 2, 1)],
            [(fn.name, fn.start_line, fn.end_line, fn.cyclomatic_complexity, fn.parameter_count)
             for fn in functions])

    def test_strings_after_an_empty_regexp_default_stay_whole(self):
        source = '''
def format_tags(text, separator = //, prefix = "[")
  parts = text.split(separator)
  prefix + parts.join("][") + "]"
end

def check(pattern=//i, sep=",", open: "(#{sep},", trim: true)
  log(pattern)
end

def valid(text)
  return false if text.empty?
  true
end
'''

        functions = get_ruby_function_list(source)

        self.assertEqual(
            [('format_tags', 2, 5, 1, ['text', 'separator', 'prefix']),
             ('check', 7, 9, 1, ['pattern', 'sep', 'open', 'trim']), ('valid', 11, 14, 2, ['text'])],
            [(fn.name, fn.start_line, fn.end_line, fn.cyclomatic_complexity, fn.parameters)
             for fn in functions])
        self.assertEqual([3, 4, 1], [fn.parameter_count for fn in functions])

    def test_a_bracket_character_as_a_default_does_not_open_a_group(self):
        source = '''
def wrap(text, opening = ?(, closing = "]", limit: ?[)
  log(text)
end

def valid(text)
  true
end
'''

        functions = get_ruby_function_list(source)

        self.assertEqual(
            [('wrap', 2, 4, 1, ['text', 'opening', 'closing', 'limit']), ('valid', 6, 8, 1, ['text'])],
            [(fn.name, fn.start_line, fn.end_line, fn.cyclomatic_complexity, fn.parameters)
             for fn in functions])

    def test_an_empty_regexp_or_bracket_character_ends_with_its_parameter(self):
        for default, ccn in (
                ('= fallback || //', 2), ('=\n    //', 1), ('= //.freeze', 1),
                ('= ?(.ord', 1), ('= fallback || ?{', 2), ('=  ?{', 1), ('= flags & ?{', 1), ('= ?[.freeze', 1), ('= ?)', 1), ('= [?(, ?)]', 1)):
            with self.subTest(default):
                source = f'''def split(text, separator {default}, limit: 1)
  text.split(separator)
end
def valid(text)
  log if text
end
'''
                lines = source.count('\n')

                functions = get_ruby_function_list(source)

                self.assertEqual(
                    [('split', lines - 3, ccn, 3), ('valid', lines, 2, 1)],
                    [(fn.name, fn.end_line, fn.cyclomatic_complexity, fn.parameter_count) for fn in functions])

    def test_a_ternary_can_choose_between_bracket_characters(self):
        for choice in ('open ? ?{ : ?}', 'open? ? ?( : ?)', 'open ? ?[ : fallback', 'open ?(1) : 2', 'open?() ?(1) : 2'):
            with self.subTest(choice):
                functions = get_ruby_function_list(f'''def wrap(open, delimiter = {choice})
  delimiter
end
def delimiter(open)
  {choice}
end
def after(text)
  log if text
end
''')

                self.assertEqual(
                    [('wrap', 3, 2, 2), ('delimiter', 6, 2, 1), ('after', 9, 2, 1)],
                    [(fn.name, fn.end_line, fn.cyclomatic_complexity, fn.parameter_count) for fn in functions])

    def test_a_compact_keyword_slot_can_have_an_empty_regexp(self):
        split, valid = get_ruby_function_list('''def split(text, separator://)
  text.split(separator)
end
def valid(text)
  log if text
end
''')

        self.assertEqual((3, 1, 2), (split.end_line, split.cyclomatic_complexity, split.parameter_count))
        self.assertEqual((6, 2), (valid.end_line, valid.cyclomatic_complexity))

    def test_a_comma_in_a_block_of_a_default_does_not_end_its_slot(self):
        for opener in ('Hash.new do |hash, name|', 'lambda do |hash, name|', 'build do', 'begin'):
            with self.subTest(opener):
                functions = get_ruby_function_list(f'''def fetch(key, cache = {opener}
  store hash, name
end, limit: 1)
  cache[key] if key
end
def valid(text)
  log if text
end
''')

                self.assertEqual(
                    [('fetch', 5, 2, ['key', 'cache', 'limit']), ('valid', 8, 2, ['text'])],
                    [(fn.name, fn.end_line, fn.cyclomatic_complexity, fn.parameters) for fn in functions])

    def test_a_comma_in_a_conditional_default_does_not_end_its_slot(self):
        for default, ccn in (('case key\n  when :read, :list then 10\n  else 1\n  end', 3),
                             ('if key\n    pick 1, 2\n  end', 3)):
            for metric in ('max_nesting_depth', 'max_nested_structures'):
                with self.subTest((default, metric)):
                    analyzer = FileAnalyzer(get_extensions(['nd', 'ns']))
                    functions = analyzer.analyze_source_code('fetch.rb', f'''def fetch(key, limit = {default})
  log if key
end
def valid(text)
  log if text
end
''').function_list

                    self.assertEqual(
                        [('fetch', ccn, ['key', 'limit'], 1), ('valid', 2, ['text'], 1)],
                        [(fn.name, fn.cyclomatic_complexity, fn.parameters, getattr(fn, metric)) for fn in functions])

    def test_the_signature_keeps_the_block_of_a_default(self):
        for metrics in ([], ['nd']):
            with self.subTest(metrics):
                analyzer = FileAnalyzer(get_extensions(metrics))
                function, = analyzer.analyze_source_code('fetch.rb', '''def fetch(cache = Hash.new do |h, k| h[k] = [] end, **opts)
  cache
end
''').function_list

                self.assertEqual(['cache', 'opts'], function.parameters)
                self.assertEqual('fetch cache = Hash . new do | h , k | h [ k ] = [ ] end , ** opts )', function.long_name)

    def test_a_default_can_call_do_and_hold_nested_blocks(self):
        for default in ('actions.do', 'client.do(1)', 'range.end', 'Hash.new do |map, rows|\n'
                        '  sum = rows.sum do |row|\n    row.size\n  end\n  map.store rows, sum\nend',
                        'build do |range|\n  last = range.end\n  store range, last\nend',
                        '[build do |a, b|\n  store a, b\nend]'):
            for metrics in ([], ['nd'], ['ns']):
                with self.subTest((default, metrics)):
                    source = f'''def run(key, value = {default}, limit: 1)
  log if key
end
def valid(text)
  log if text
end
'''
                    lines = source.count('\n')

                    analyzer = FileAnalyzer(get_extensions(metrics))
                    functions = analyzer.analyze_source_code('run.rb', source).function_list

                    self.assertEqual(
                        [('run', lines - 3, 2, ['key', 'value', 'limit']), ('valid', lines, 2, ['text'])],
                        [(fn.name, fn.end_line, fn.cyclomatic_complexity, fn.parameters) for fn in functions])

    def test_a_header_with_an_unread_literal_ends_before_the_body(self):
        for default in ('fallback ||   ?(', 'fallback ||   ?(.ord', 'fallback == ?[', 'ready && // =~ text'):
            for metrics in ([], ['nd'], ['ns']):
                with self.subTest((default, metrics)):
                    source = f'''def split(text, separator = {default})
  if text
    text.split(separator)
  end
  log if separator
end
def valid(text)
  log if text
end
'''

                    analyzer = FileAnalyzer(get_extensions(metrics))
                    functions = analyzer.analyze_source_code('split.rb', source).function_list

                    self.assertEqual([('split', 1, 6), ('valid', 7, 9)],
                                     [(fn.name, fn.start_line, fn.end_line) for fn in functions])

    def test_a_default_can_have_statements_on_lines_of_its_own(self):
        source = '''def run(jobs, report = lambda { |job|
  log job
  job.report
}, size = begin
  jobs.size
  1
end, name = (
  "all"
),
        limit: jobs
          .size
)
  report.call(jobs) if size
end
'''

        function, = get_ruby_function_list(source)

        self.assertEqual((14, 2, ['jobs', 'report', 'size', 'name', 'limit']),
                         (function.end_line, function.cyclomatic_complexity, function.parameters))

    def test_one_function_loc(self):
        result = get_ruby_function_list('''
            def f
                something
            end
                ''')
        self.assertEqual(3, result[0].length)
        self.assertEqual(3, result[0].nloc)

    def test_two_functions(self):
        result = get_ruby_function_list('''
            def f
            end
            def g
            end
                ''')
        self.assertEqual(2, len(result))
        self.assertEqual("g", result[1].name)

    def test_one_with_begin_and_end(self):
        result = get_ruby_function_list('''
            def f
                begin
                    something
                end
            end
                ''')
        self.assertEqual(5, result[0].nloc)

    def test_one_with_begin_and_end_outside(self):
        result = get_ruby_function_list('''
        begin
            def f
                begin
                end
            end
        end
                ''')
        self.assertEqual(4, result[0].nloc)

    def test_one_with_brackets_and_end_outside(self):
        result = get_ruby_function_list('''
        {
            def f
                begin
                end
            end
        }
                ''')
        self.assertEqual(4, result[0].nloc)

    def test_string(self):
        result = get_ruby_function_list('''
  def path_with_locale(params, to)
    xx
    "#{"a"}"
    xx
  end

  mount JasmineRails::Engine => '/specs' if defined?(JasmineRails)
end
                ''')
        self.assertEqual(5, result[0].nloc)

    def test_one_with_class_in_it(self):
        result = get_ruby_function_list('''
            def f
                class a
                end
                module a
                end
            end
                ''')
        self.assertEqual(6, result[0].nloc)

    def test_one_with_class_as_identifier(self):
        result = get_ruby_function_list('''
            def f
                a.class
            end
                ''')
        self.assertEqual(3, result[0].nloc)

    def test_one_with_do(self):
        result = get_ruby_function_list('''
            def f
                x do
                    something
                end
            end
                ''')
        self.assertEqual(5, result[0].nloc)

    def test_one_within_do(self):
        result = get_ruby_function_list('''
            x do
                def f
                    something
                end
            end
                ''')
        self.assertEqual(3, result[0].nloc)

    def test_one_within_embedded_doc(self):
        result = get_ruby_function_list('''
=begin
    def f
    end
=end
                ''')
        self.assertEqual(0, len(result))

    def test_one_within_embedded_doc_harder(self):
        result = get_ruby_function_list('''
=begin
the everything between a line beginning with =begin and
that with =end will be skipped by the interpreter.
    def f
    end
=end
def f
end
                ''')
        self.assertEqual(1, len(result))

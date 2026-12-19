import unittest
from lizard import FileAnalyzer, FileInfoBuilder, analyze_file, get_extensions
from lizard_languages.code_reader import CodeStateMachine
from lizard_languages.ruby import RubyReader, _Nesting
from lizard_languages.rubylike import RubylikeStateMachine


def get_ruby_function_list(source_code):
    return analyze_file.analyze_source_code(
        "a.rb", source_code).function_list


class Test_parser_for_Ruby_if_while_for(unittest.TestCase):
    def test_basic_if_block(self):
        result = get_ruby_function_list('''
            def f
                if a
                end
            end
                ''')
        self.assertEqual(4, result[0].nloc)

    def test_basic_if_oneliner_block(self):
        result = get_ruby_function_list('''
            def f; if a; end; end
                ''')
        self.assertEqual(1, result[0].nloc)

    def test_basic_if_modifier(self):
        result = get_ruby_function_list('''
            def f
                a if b
            end
                ''')
        self.assertEqual(3, result[0].nloc)

    def test_basic_if_with_then_on_one_line(self):
        result = get_ruby_function_list('''
            def f
                a = if b then c else d end
            end
                ''')
        self.assertEqual(3, result[0].nloc)

    def test_unless(self):
        result = get_ruby_function_list('''
            def f
                a = unless b then c else d end
            end
                ''')
        self.assertEqual(3, result[0].nloc)

    def test_basic_while_block(self):
        result = get_ruby_function_list('''
            def f
                while a
                end
                for a
                end
            end
                ''')
        self.assertEqual(6, result[0].nloc)

    def test_basic_while_modifier(self):
        result = get_ruby_function_list('''
            def f
                a while a
            end
                ''')
        self.assertEqual(3, result[0].nloc)

    def test_while_with_do(self):
        result = get_ruby_function_list('''
            def f
                while a do
                end
            end
                ''')
        self.assertEqual(4, result[0].nloc)

    def test_while_modifier_with_block(self):
        result = get_ruby_function_list('''
            def f
                begin
                end while a
            end
                ''')
        self.assertEqual(4, result[0].nloc)

    def test_class_as_an_symbol(self):
        result = get_ruby_function_list('''
            def f
                begin
                end while a
            end
                ''')
        self.assertEqual(4, result[0].nloc)


    def test_rspec_it(self):
        result = get_ruby_function_list('''
            describe 'xx' do
              it "does something" do
              end
              it "does something else" do
              end
              context "xx" do
                it "xxxx" do
                    xxx
                end
              end
            end
                ''')
        self.assertEqual(3, result[2].nloc)

    def test_rspec_it_with_brackets(self):
        result = get_ruby_function_list('''
            describe 'xx' do
              it { }
              it "does something else" do
                a if b
              end
              context "xx" do
                it "xxxx" do
                    xxx
                end
              end
            end
                ''')
        self.assertEqual(3, len(result))
        self.assertEqual(1, result[0].nloc)
        self.assertEqual(1, result[0].cyclomatic_complexity)

    def test_it_as_variable(self):
        result = get_ruby_function_list('''
            describe 'xx' do
              it = 3
            end
                ''')
        self.assertEqual(0, len(result))


def test_nesting_depth_closes_each_ruby_control_structure():
    source = '''
def render(ready, cached)
  if ready
    show_current
  end
  if cached
    show_saved
  end
end

def dispatch(jobs, paused)
  if jobs.any? { |job| job.pending? }
    queue_jobs(jobs) if paused
  else
    if jobs.empty?
      notify_workers
    end
  end
end

def save_valid
  while (item = next_item) do
    save(item) if item.valid?
  end
  for job in pending
    if job.valid?
      job.save
    end
  end
end

def status(active, cached)
  if active && available?
    return cached ? :saved : :new
  end
  :offline
end

def finish
  flush
end
'''

    functions = createTestContext().analyze_source_code('jobs.rb', source).function_list

    assert [(f.name, f.max_nesting_depth) for f in functions] == [
        ('render', 1), ('dispatch', 2), ('save_valid', 2), ('status', 2), ('finish', 0)]
    assert (functions[-1].start_line, functions[-1].end_line) == (39, 41)


def test_nesting_depth_of_postfix_guards_is_local_to_the_statement():
    source = '''
def rendered_jobs(jobs, ready)
  (jobs.map do |job|
    job.render if job.active?
  end.compact) if ready
end

def retry_jobs(left, right, enabled)
  begin
    return true if left.empty? && right.empty?
  end while left == right if enabled
end

def later_guard(jobs, ready)
  jobs.map do |job|
    job.render if job.active?
  end.compact
  @result ||= read_cache if ready
end

def validate_cache(ready, expired)
  if ready || expired
    validate
  end
end
'''

    functions = createTestContext().analyze_source_code('jobs.rb', source).function_list

    assert [(f.name, f.max_nesting_depth) for f in functions] == [
        ('rendered_jobs', 2), ('retry_jobs', 3), ('later_guard', 1), ('validate_cache', 1)]


def test_guards_in_loop_headers_predicates_and_endless_methods():
    source = '''
def process(queue)
  while queue.any? { |job| job.pending? if job.active? }
    queue.pop
  end
end

def cancel(jobs)
  return if jobs.any? { |job| job.failed? if job.active? }
end

def render(jobs, ready) = (jobs.map do |job|
  job.render if job.active?
end if ready)
'''

    functions = createTestContext().analyze_source_code('jobs.rb', source).function_list

    assert [(f.name, f.max_nesting_depth) for f in functions] == [
        ('process', 2), ('cancel', 2), ('render', 2)]


def test_ternaries_in_method_and_loop_headers_keep_their_depth():
    source = '''
def display(active, label = active ? :busy : :ready)
  label
end

def status(active) = active ? :busy : :ready

def drain(queue)
  while (fast? ? queue.ready? : queue.available?)
    queue.pop
  end
end
'''

    functions = createTestContext().analyze_source_code('jobs.rb', source).function_list

    assert [(f.name, f.max_nesting_depth) for f in functions] == [
        ('display', 1), ('status', 1), ('drain', 2)]


def test_nesting_depth_counts_if_modifiers_and_expressions_in_defaults():
    source = '''
def publish(channel = (preview_channel if draft?))
  send_update(channel)
end

def retry_limit(limit = if busy? then 1 else 3 end)
  limit
end
'''

    functions = createTestContext().analyze_source_code('jobs.rb', source).function_list

    assert [(f.name, f.max_nesting_depth) for f in functions] == [
        ('publish', 1), ('retry_limit', 1)]


def test_nested_decisions_in_a_default_have_the_same_depth_as_in_the_body():
    source = '''
def retry_limit(limit = if busy? then urgent? ? 1 : 2 else 3 end)
  limit
end

def current_limit
  if busy? then urgent? ? 1 : 2 else 3 end
end

def override(limit = (if busy? then 1 else 3 end if urgent?))
  limit
end
'''

    functions = createTestContext().analyze_source_code('jobs.rb', source).function_list

    assert [(f.name, f.max_nesting_depth) for f in functions] == [
        ('retry_limit', 2), ('current_limit', 2), ('override', 2)]


def test_independent_defaults_do_not_nest_the_method_body():
    source = '''
def publish(draft, channel = draft ? :preview : :live, notify = draft ? false : true)
  send_update(channel) if notify
end

def delay(seconds = busy? ? 30 : 10) = paused? ? 0 : seconds

def finish
  flush
end
'''

    functions = createTestContext().analyze_source_code('jobs.rb', source).function_list

    assert [(f.name, f.max_nesting_depth, f.start_line, f.end_line) for f in functions] == [
        ('publish', 1, 2, 4), ('delay', 1, 6, 6), ('finish', 0, 8, 10)]


def test_nesting_depth_excludes_the_receiver_but_includes_parameter_defaults():
    source = '''
def (preview? ? draft : live).publish
  flush
end

def (self).label(draft, title = draft ? :preview : :live)
  title
end

def finish
  flush
end
'''

    functions = createTestContext().analyze_source_code('jobs.rb', source).function_list

    assert [(f.name, f.max_nesting_depth, f.start_line, f.end_line) for f in functions] == [
        ('(anonymous).publish', 0, 2, 4), ('(anonymous).label', 1, 6, 8), ('finish', 0, 10, 12)]


def test_nesting_depth_counts_a_while_loop_in_a_default_argument():
    analyzer = createTestContext()
    source = "def wait(value = while busy? do sleep 1 end) = value"

    functions = analyzer.analyze_source_code('jobs.rb', source).function_list

    assert [(f.name, f.max_nesting_depth) for f in functions] == [('wait', 1)]


def test_nesting_depth_keeps_rspec_examples_and_unless_boundaries():
    analyzer = createTestContext()
    source = """\
it "runs" do
  run if ready
end

def limited
  unless ready
    wait
  end
  done
end
"""

    functions = analyzer.analyze_source_code('jobs.rb', source).function_list

    example, method = functions
    assert (example.name, example.max_nesting_depth) == ('"runs"', 1)
    assert (method.name, method.end_line) == ('limited', 10)


def test_nesting_depth_resumes_after_an_it_receiver_a_nested_method_and_a_loop():
    analyzer = createTestContext()
    source = """\
def mapped
  items.map do
    it.save
    a ? b : (c if d)
  end
end

def outer
  def inner
  end
  (a if b) ? c : d
end

def retry_job
  while ready do
    run
  end
  a ? (b ? c : d) : e
end
"""

    functions = analyzer.analyze_source_code('jobs.rb', source).function_list

    assert [(f.name, f.max_nesting_depth) for f in functions] == [
        ('mapped', 2), ('inner', 0), ('outer', 2), ('retry_job', 2)]


def test_nesting_depth_keeps_interpolation_and_for_loop_boundaries():
    analyzer = createTestContext()
    source = '''\
def label(name)
  "Hello #{name}"
  ready ? current : saved
end

def notify(users)
  for user in users do
    send(user) if user.active?
  end
  ready ? current : saved
end
'''

    functions = analyzer.analyze_source_code('jobs.rb', source).function_list

    assert [(f.name, f.end_line, f.max_nesting_depth) for f in functions] == [
        ('label', 4, 1), ('notify', 11, 2)]


class TestRubyReaderConfiguration:
    def test_depth_setup_accepts_an_independent_first_state(self):
        reader = self.createTestContext()
        reader.parallel_states.insert(0, FallbackDecision(reader.context))

        functions = self.read(reader, ['nd'])

        assert [(f.name, f.cyclomatic_complexity) for f in functions] == [
            ('render', 3), ('finish', 1)]

    def test_depth_counts_top_level_decisions_before_the_first_method(self):
        reader = self.createTestContext()

        self.read(reader, ['nd'], 'y = a ? (b ? c : d) : e\ndef finish\nend\n')

        assert reader.context.global_pseudo_function.max_nesting_depth == 2

    def test_return_from_a_custom_state_resumes_depth_tracking(self):
        class PragmaParser(RubylikeStateMachine):
            def _state_global(self, token):
                if token == 'pragma':
                    self.next(self._pragma)
                else:
                    super()._state_global(token)

            def _pragma(self, token):
                if self.context.newline:
                    self.next(self._state_global, token)

        reader = self.createTestContext()
        reader.parallel_states[0] = PragmaParser(reader.context)
        source = 'def render\n  pragma x\n  y = (a ? b : c) if d\nend\n'

        functions = self.read(reader, ['nd'], source)

        assert [(f.name, f.max_nesting_depth) for f in functions] == [('render', 2)]

    def test_appending_a_state_keeps_the_default_parser(self):
        reader = self.createTestContext()
        reader.parallel_states.append(FallbackDecision(reader.context))

        functions = self.read(reader, [])

        assert [(f.name, f.cyclomatic_complexity) for f in functions] == [
            ('render', 3), ('finish', 1)]

    def test_nesting_depth_keeps_the_configured_parser_and_extra_state(self):
        class ConfiguredParser(RubylikeStateMachine):
            def _state_global(self, token):
                if token == 'ready':
                    self.context.add_condition()
                super()._state_global(token)

        reader = self.createTestContext()
        parser = ConfiguredParser(reader.context)
        reader.parallel_states = [parser, FallbackDecision(reader.context)]

        functions = self.read(reader, ['nd'])

        assert [(f.name, f.cyclomatic_complexity, f.max_nesting_depth) for f in functions] == [
            ('render', 4, 1), ('finish', 1, 0)]
        assert reader.parallel_states[0] is parser

    def test_nesting_depth_uses_the_configured_method_keyword(self):
        reader = self.createTestContext()
        reader.parallel_states[0].FUNC_KEYWORD = 'method'

        functions = self.read(reader, ['nd'], 'method render\nend\nmethod finish\nend\n')

        assert [f.name for f in functions] == ['render', 'finish']

    def test_nesting_depth_keeps_a_configured_block_keyword(self):
        reader = self.createTestContext()
        reader.parallel_states[0].BLOCK_KEYWORDS += ('struct',)
        source = 'struct it "works" do\n  if ready\n    run\n  end\nend end'

        functions = self.read(reader, ['nd'], source)

        assert [(f.name, f.max_nesting_depth) for f in functions] == [('"works"', 1)]

    def test_parser_accepts_a_counter_set_before_analysis(self):
        reader = self.createTestContext()
        reader.parallel_states[0].nesting = _Nesting(reader.context.current_function)

        functions = self.read(reader, [])

        assert [(f.name, f.max_nesting_depth) for f in functions] == [('render', 1), ('finish', 0)]

    def createTestContext(self):
        return RubyReader(FileInfoBuilder('jobs.rb'))

    def read(self, reader, extensions, source=None):
        source = source or 'def render\n  if ready\n    fallback\n  end\nend\ndef finish\nend\n'
        tokens = reader.generate_tokens(source)
        for processor in get_extensions(extensions):
            tokens = processor(tokens, reader)
        list(reader(tokens, reader))
        return reader.context.fileinfo.function_list


class FallbackDecision(CodeStateMachine):
    def _state_global(self, token):
        if token == 'fallback':
            self.context.add_condition()


def createTestContext():
    return FileAnalyzer(get_extensions(['nd']))

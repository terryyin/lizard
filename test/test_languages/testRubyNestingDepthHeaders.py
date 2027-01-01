from .ruby_helpers import createTestContext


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


def test_a_comma_in_a_call_does_not_end_the_default_around_it():
    source = '''
def retry_limit(limit = busy? ? delay(item, urgent? ? 1 : 2) : 3,
                pause = busy? ? 4 : 5)
  limit
end
'''

    function, = createTestContext().analyze_source_code('jobs.rb', source).function_list

    assert (function.max_nesting_depth, function.parameters) == (2, ['limit', 'pause'])

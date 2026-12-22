from .ruby_helpers import createTestContext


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

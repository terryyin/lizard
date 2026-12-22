import lizard

from .ruby_helpers import createTestContext


def nesting_depth(source):
    function, = createTestContext().analyze_source_code('jobs.rb', source).function_list
    return function.max_nesting_depth


def test_sequential_modifiers_are_siblings():
    assert nesting_depth('''
def notify(a, b, c)
  return if a
  log if b
  mail unless c
end
''') == 1


def test_a_condition_in_a_do_block_ends_before_the_next_block():
    assert nesting_depth('''
def sweep(jobs)
  jobs.each do |job|
    if job.ready?
      job.run
    end
  end
  jobs.each { |job| job.skip if job.stale? }
end
''') == 1


def test_modifiers_in_begin_and_rescue_end_before_the_next_statement():
    assert nesting_depth('''
def load
  begin
    read if cached?
  rescue IOError
    retry_later if online?
  end
  report if verbose?
end
''') == 1


def test_a_ternary_after_an_elsif_chain_is_a_sibling():
    assert nesting_depth('''
def label(state, short)
  if state == :new
    prepare
  elsif state == :busy
    wait
  elsif state == :done
    archive
  end
  short ? state[0] : state
end
''') == 1


def test_an_if_in_a_while_in_an_if_is_three_levels():
    assert nesting_depth('''
def drain(queue, open)
  if open
    while queue.any?
      if queue.first.ready?
        queue.pop
      end
    end
  end
end
''') == 3


def test_sequential_ifs_stay_within_a_nesting_depth_limit_of_one(tmp_path, capsys):
    source = tmp_path / 'render.rb'
    source.write_text('''
def render(ready, cached)
  if ready
    show_current
  end
  if cached
    show_saved
  end
end
''')

    lizard.main(['lizard', '-END', '-N1', str(source)])

    output = capsys.readouterr().out
    assert 'render@2-9@' in output
    assert 'No thresholds exceeded' in output

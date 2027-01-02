import pytest

from .ruby_helpers import nesting_depth


def statement_depth(statement):
    return nesting_depth('def report\n  ' + statement + '\nend\n')


@pytest.mark.parametrize('statement', [
    'f(a ? 1 : 2, b ? 3 : 4)',
    '[(x if a), (y if b)]',
    'f(a ? 1 : 2) + g(b ? 3 : 4)',
    'h = {a: b ? 1 : 2, c: d ? 3 : 4}',
    'f(a ? "#{x}" : 2, b ? 3 : 4)',
    'log a ? 1 : 2, b ? 3 : 4',
    'f(jobs.map { |job| job if a }, b ? 3 : 4)',
    'merge!(a: b ? 1 : f(o),\n         c: (d ? [n, x] : [n, o]).join("_"))',
    'format("...", :prefix => ssl ? "https" : "http", '
    ':address => a.include?(":") ? "[#{a}]" : a, :baseurl => b ? "#{b}/" : "")',
])
def test_conditions_in_separate_arguments_or_brackets_are_siblings(statement):
    assert statement_depth(statement) == 1


@pytest.mark.parametrize('statement, depth', [
    ('x ? f(a, b ? 1 : 2) : 3', 2),
    ('x ? f(a ? 1 : 2) : g(b ? 3 : 4)', 2),
    ('x ? f(1, 2) : (b ? 3 : 4)', 2),
    ('f(x ? [a, b ? 1 : 2] : 3, c ? 4 : 5)', 2),
    ('(a ? b : c) ? 1 : 2', 2),
    ('x ? (y ? f(a, b ? 1 : 2) : 3) : 4', 3),
    ('x unless g(f(a ? 1 : 2, b ? 3 : 4) ? 5 : 6, c ? 7 : 8)', 3),
])
def test_a_condition_inside_another_one_nests(statement, depth):
    assert statement_depth(statement) == depth


@pytest.mark.parametrize('statement', [
    'f(a ? 1 : 2, b ? 3 : 4) if c',
    'f a ? 1 : 2, b if c',
    'y = (a ? b : c) if d',
    'x if f(a ? 1 : 2, b ? 3 : 4)',
    'x if f a, b ? 1 : 2',
    'f(a ? 1 : 2) if b ? 3 : 4',
])
def test_a_modifier_covers_all_of_its_statement_and_no_more(statement):
    assert statement_depth(statement) == 2


def test_a_comma_in_a_block_of_a_modifier_condition_ends_no_outer_condition():
    assert statement_depth('x if a ? f { |b, c| d ? 1 : 2 } : e') == 3


def test_a_block_if_in_a_modifier_condition_nests():
    assert statement_depth('x if y = if z then 1 else 2 end') == 2


def test_a_block_over_lines_in_a_modifier_condition_nests():
    statement = 'return if jobs.any? do |job|\n    log job\n    job.late? ? job.urgent? : job.ready?\n  end'

    assert statement_depth(statement) == 2


def test_brackets_in_an_endless_method_end_their_conditions():
    assert nesting_depth('def pair(a, b) = [f(a ? 1 : 2), (b ? 3 : 4)]\n') == 1


def test_brackets_in_a_parameter_default_end_their_conditions():
    assert nesting_depth('''
def report(size = [a ? 1 : 2] + [b ? 3 : 4])
  size
end
''') == 1


@pytest.mark.parametrize('statement, depth', [
    ('x if a; y if b', 1),
    ('jobs.each { x if a; y if b }', 1),
    ('x if jobs.any? { |job| y; z if job }; w if b', 2),
])
def test_a_semicolon_after_a_modifier_ends_its_statement(statement, depth):
    assert statement_depth(statement) == depth

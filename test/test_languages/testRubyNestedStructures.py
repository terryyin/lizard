import pytest

from lizard import FileAnalyzer, get_extensions


def analyze_nesting(statement, extensions):
    source = 'def report\n  ' + statement + '\nend\n'
    analyzer = FileAnalyzer(get_extensions(extensions))
    function, = analyzer.analyze_source_code('report.rb', source).function_list
    return function


def structures(statement):
    return analyze_nesting(statement, ['ns']).max_nested_structures


@pytest.mark.parametrize('statement', [
    '[(x if a), (y if b)]',
    'f((x if a), (y if b))',
    'x if a; y if b',
    'jobs.each { x if a; y if b }',
    'x if jobs.any? { a }; y if b',
])
def test_conditions_in_separate_arguments_or_statements_are_siblings(statement):
    assert structures(statement) == 1


@pytest.mark.parametrize('statement, expected', [
    ('(x if a) if b', 2),
    ('x if a while b', 2),
    ('jobs.each do |job| x if a; y if b end', 2),
    ('x if jobs.any? { |job| y; z if job }; w if b', 2),
    ('return if jobs.any? do _1.ready? end', 2),
    ('return if jobs.any? do |job| job.ready? end', 2),
    ('x if jobs.any? do _1.ready? end; y if b', 2),
    ('return if users.any? { |u| u.jobs.any? do |j| j.active? end }', 2),
    ('return if users.any? { |u| u.jobs.any? do |j| j.tasks.any? do |t| t.ready? end end }', 3),
    ('return if users.any? { |u| u.jobs.any? do _1.active? end || u.roles.any? do _1.admin? end }', 2),
    ('x if jobs.any? do _1.ready? end && b\n  jobs.each do y end', 2),
    ('x ? y : z', 0),
])
def test_only_enclosing_structures_add_a_level(statement, expected):
    assert structures(statement) == expected


@pytest.mark.parametrize('extensions', [['nd', 'ns'], ['ns', 'nd']])
def test_depth_and_structures_are_measured_together(extensions):
    function = analyze_nesting('jobs.each do |job|\n    job ? 1 : 2 if a\n    b ? c ? 1 : 2 : 3\n  end', extensions)

    assert (function.max_nesting_depth, function.max_nested_structures) == (2, 2)


def test_a_block_inside_the_braces_of_a_modifier_can_go_on_over_lines():
    source = '''def check(users)
  return if users.any? { |user| user.jobs.any? do |job|
    job.active?
  end }
end
def after
  log if ready
end
'''
    functions = FileAnalyzer(get_extensions([])).analyze_source_code('check.rb', source).function_list

    assert [(f.name, f.start_line, f.end_line) for f in functions] == [('check', 1, 5), ('after', 6, 8)]

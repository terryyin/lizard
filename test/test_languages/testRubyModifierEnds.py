import unittest

from lizard import FileAnalyzer, get_extensions

from .testRubyBlockEnds import get_ruby_function_list


class Test_Ruby_modifiers_before_the_end_of_a_block(unittest.TestCase):
    """An `end` or `}` that the condition of a modifier did not open closes
    the block or the function around the modifier."""

    def test_modifier_if_inside_a_one_line_block(self):
        result = get_ruby_function_list('''
def find(items)
  items.each { |x| return x if x }
  nil
end

def names(items)
  items.map { |i| i.name unless i.nil? }
end

def title(item)
  "#{item.name if item}"
end

def last
  1
end
''')
        self.assertEqual(
            [('find', 2, 5), ('names', 7, 9), ('title', 11, 13),
             ('last', 15, 17)],
            [(f.name, f.start_line, f.end_line) for f in result])

    def test_modifier_before_an_end_on_the_same_line(self):
        for modifier in ('if', 'unless'):
            with self.subTest(modifier=modifier):
                result = get_ruby_function_list('''
def sweep(jobs)
  jobs.each do |job| job.run %s job.ready? end
end

def ready(a) return a %s a.ok? end

def after
  1
end
''' % (modifier, modifier))
                self.assertEqual(
                    [('sweep', 2, 4, 2), ('ready', 6, 6, 2),
                     ('after', 8, 10, 1)],
                    [(f.name, f.start_line, f.end_line,
                      f.cyclomatic_complexity) for f in result])

    def test_modifier_before_an_end_in_a_class(self):
        result = get_ruby_function_list('''
class Queue
  def sweep(jobs)
    jobs.each do |job| job.run if job.ready? end
  end

  def after
    1
  end
end
''')
        self.assertEqual(
            [('sweep', 3, 5), ('after', 7, 9)],
            [(f.name, f.start_line, f.end_line) for f in result])

    def test_modifier_condition_keeps_its_own_ends(self):
        for condition in ('jobs.any? do |job| job.late? end',
                          'begin jobs.any? end',
                          'jobs.end(0)'):
            with self.subTest(condition=condition):
                result = get_ruby_function_list('''
def sweep(jobs)
  stop if %s
end

def after
  1
end
''' % condition)
                self.assertEqual(
                    [('sweep', 2, 4, 2), ('after', 6, 8, 1)],
                    [(f.name, f.start_line, f.end_line,
                      f.cyclomatic_complexity) for f in result])

    def test_modifier_before_an_end_has_the_depth_of_its_block(self):
        analyzer = FileAnalyzer(get_extensions(['nd']))
        result = analyzer.analyze_source_code('a.rb', '''
def sweep(jobs)
  jobs.each do |job| job.run if job.ready? end
end

def after
  1
end
''').function_list
        self.assertEqual(
            [('sweep', 1), ('after', 0)],
            [(f.name, f.max_nesting_depth) for f in result])

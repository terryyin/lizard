"""The braces after a `case` or `default` label hold statements, not object members."""
import pytest

from lizard import FileAnalyzer, get_extensions


SUFFIXES = pytest.mark.parametrize('suffix', ['js', 'jsx', 'ts', 'tsx'])
LABELS = pytest.mark.parametrize('label', [
    "case '>':", "case '>':\n     ", "case ' ': case '>':", "case (wide ? '>' : ' '):", 'default:'])


@SUFFIXES
@LABELS
def test_conditional_call_in_a_case_block_is_no_function(suffix, label):
    analyze = createTestContext(suffix)
    labels = 'function related(node, wide, deep) {\n  switch (node.kind) {\n    %s' % label
    first_line = labels.count('\n') + 1

    functions = analyze(labels + """ {
      const parents = wide
        ? descendants(node, wide || deep)
        : ancestors(node);
      return parents;
    }
  }
}
function after(node) { return node ? 1 : 0; }""")

    decisions = label.count('case') + label.count('?')
    assert [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity) for f in functions] == [
        ('related', 1, first_line + 7, 3 + decisions),
        ('after', first_line + 8, first_line + 8, 2)]


@SUFFIXES
def test_nested_conditional_calls_in_nested_case_blocks_are_no_functions(suffix):
    analyze = createTestContext(suffix)

    functions = analyze("""function area(shape, unit) {
  switch (shape.kind) {
    case 'circle': {
      switch (unit) {
        case 'cm': {
          return shape.open ? arc(shape) : shape.half ? half(shape) : full(shape);
        }
        default: { return shape.open ? arc(shape) : 0; }
      }
    }
  }
}
function after() {}""")

    assert [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity) for f in functions] == [
        ('area', 1, 12, 6), ('after', 13, 13, 1)]


@SUFFIXES
@pytest.mark.parametrize('callback', ['() => {', 'function () {', 'async (shape) => {'])
def test_callback_after_an_argument_in_a_case_block_is_a_function(suffix, callback):
    analyze = createTestContext(suffix)

    functions = analyze("""function draw(element, canvas) {
  switch (element.type) {
    case 'image': {
      withSavedContext(canvas, %s
        if (element.cached) { canvas.drawImage(element); }
      });
      break;
    }
  }
}
function after() {}""" % callback)

    assert [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity) for f in functions] == [
        ('(anonymous)', 4, 6, 2), ('draw', 1, 10, 2), ('after', 11, 11, 1)]


@SUFFIXES
def test_case_block_keeps_its_functions(suffix):
    analyze = createTestContext(suffix)

    functions = analyze("""function handlers(kind, ready) {
  switch (kind) {
    case 'open': {
      function show(item) { return item ? 1 : 0; }
      const hide = (item) => item && item.close();
      return { show, hide, toggle(item) { return item ? show(item) : hide(item); } };
    }
    case 'lazy': {
      return ready ? { load(item) { return item || 0; } } : { get size() { return 1; } };
    }
    case 'plain':
      return { reset(item) { return item; }, clear: function (item) { return item; } };
    default: {
      return ready ? (item) => item : null;
    }
  }
}
function after() {}""")

    assert [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity) for f in functions] == [
        ('show', 4, 4, 2), ('hide', 5, 5, 2), ('toggle', 6, 6, 2),
        ('load', 9, 9, 2), ('get size', 9, 9, 1),
        ('reset', 12, 12, 1), ('clear', 12, 12, 1),
        ('(anonymous)', 14, 14, 1),
        ('handlers', 1, 17, 6), ('after', 18, 18, 1)]


@pytest.mark.parametrize('suffix', ['ts', 'tsx'])
def test_case_block_keeps_typed_methods(suffix):
    analyze = createTestContext(suffix)

    functions = analyze("""function handlers(kind: string, ready: boolean): Handlers {
  switch (kind) {
    case 'open': {
      const count: number = ready ? size(kind) : 0;
      return { count, show(item: Item): number { return item ? 1 : 0; } };
    }
    default: {
      return ready ? { show(item: Item): number { return 1; } } : fallback(kind);
    }
  }
}
function after() {}""")

    assert [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity) for f in functions] == [
        ('show', 5, 5, 2), ('show', 8, 8, 1), ('handlers', 1, 11, 4), ('after', 12, 12, 1)]


@SUFFIXES
def test_braces_after_other_colons_still_hold_members(suffix):
    analyze = createTestContext(suffix)

    functions = analyze("""function build(kind, ready) {
  switch (kind) {
    case 'open':
      ready = ready ? null : { show(item) { return item; } };
    default:
      return { inner: { hide(item) { return item; } } };
  }
}
function after() {}""")

    assert [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity) for f in functions] == [
        ('show', 4, 4, 1), ('hide', 6, 6, 1), ('build', 1, 8, 3), ('after', 9, 9, 1)]


@SUFFIXES
@pytest.mark.parametrize('separator, line', [(', ', 4), (',\n        ', 5)])
def test_comma_ends_an_arrow_declaration_in_a_case_block(suffix, separator, line):
    analyze = createTestContext(suffix)

    functions = analyze("""function build(kind) {
  switch (kind) {
    case 'pair': {
      const first = item => item ? 1 : 0%ssecond = (item) => item || 0;
      return first(kind) + second(kind);
    }
  }
}
function after() {}""" % separator)

    assert [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity) for f in functions] == [
        ('first', 4, 4, 2), ('second', line, line, 2),
        ('build', 1, line + 4, 2), ('after', line + 5, line + 5, 1)]


@SUFFIXES
@pytest.mark.parametrize('call', [
    'handlers[kind](item, ', '`${kind}`.split(item, ', 'load(item)(item, ', 'new Loader(item, '])
def test_callback_of_any_call_in_a_case_block_is_a_function(suffix, call):
    analyze = createTestContext(suffix)

    functions = analyze("""function run(kind, item) {
  switch (kind) {
    case 'load': {
      %s(value) => value ? 1 : 0);
    }
  }
}
function after() {}""" % call)

    assert [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity) for f in functions] == [
        ('(anonymous)', 4, 4, 2), ('run', 1, 7, 2), ('after', 8, 8, 1)]


@SUFFIXES
@pytest.mark.parametrize('head, decisions', [
    ('if (ready)\n', 1), ('if (ready) load(kind); else', 1), ('try', 0), ('try { load(kind); } catch', 1),
    ('try { load(kind); } finally', 0), ('do { load(kind); } while (ready);', 1),
    ('if (ready) { load(kind); }', 1), ('load(kind)\n', 0), ('', 0)])
def test_blocks_inside_a_case_block_hold_statements(suffix, head, decisions):
    analyze = createTestContext(suffix)
    tail = 'finally { load(kind); }' if head == 'try' else ''

    functions = analyze("""function run(kind, ready) {
  switch (kind) {
    case 'load': {
      %s {
        const size = ready ? measure(kind) : 0;
        load(size, (value) => value || 0);
      } %s
    }
  }
}
function after() {}""" % (head, tail))

    line = 6 + head.count('\n')
    assert [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity) for f in functions] == [
        ('(anonymous)', line, line, 2), ('run', 1, line + 4, 3 + decisions),
        ('after', line + 5, line + 5, 1)]


@SUFFIXES
def test_call_after_a_block_in_a_case_block_is_no_function(suffix):
    analyze = createTestContext(suffix)

    functions = analyze("""function run(kind, ready) {
  switch (kind) {
    case 'load': {
      if (ready) { load(kind); }
      (async () => { await load(kind || ready); })();
    }
  }
}
function after() {}""")

    assert [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity) for f in functions] == [
        ('(anonymous)', 5, 5, 2), ('run', 1, 8, 3), ('after', 9, 9, 1)]


@SUFFIXES
@pytest.mark.parametrize('brace', [' {', '\n      {'])
def test_class_in_a_case_block_keeps_its_methods(suffix, brace):
    analyze = createTestContext(suffix)

    functions = analyze("""function build(kind, Base) {
  switch (kind) {
    case 'local': {
      class Local extends mixin(Base)%s
        show(item) { return item ? 1 : 0; }
        hide = (item) => item || 0;
      }
      return new Local(kind);
    }
  }
}
function after() {}""" % brace)

    first = 5 + brace.count('\n')
    assert [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity) for f in functions] == [
        ('show', first, first, 2), ('hide', first + 1, first + 1, 2),
        ('build', 1, first + 6, 2), ('after', first + 7, first + 7, 1)]


@SUFFIXES
@pytest.mark.parametrize('statements', [
    'const cache = {}; cache[kind = 1] = 2;', '{ kind = 1; } of(kind);'])
def test_assignment_in_a_case_block_is_no_decision(suffix, statements):
    analyze = createTestContext(suffix)

    functions = analyze("""function run(kind) {
  switch (kind) {
    case 'load': {
      %s
    }
  }
}
function after() {}""" % statements)

    assert [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity) for f in functions] == [
        ('run', 1, 7, 2), ('after', 8, 8, 1)]


@SUFFIXES
@pytest.mark.parametrize('prefix', [
    'return ready ? null : ', 'return void ', 'return kind in\n        ', 'load(kind, '])
def test_object_in_a_case_block_keeps_its_methods(suffix, prefix):
    analyze = createTestContext(suffix)
    end = ')' if prefix.startswith('load') else ''

    functions = analyze("""function build(kind, ready) {
  switch (kind) {
    case 'lazy': {
      %s{ load(item) { return item || 0; } }%s;
    }
  }
}
function after() {}""" % (prefix, end))

    line = 4 + prefix.count('\n')
    assert [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity) for f in functions] == [
        ('load', line, line, 2), ('build', 1, line + 3, 2 + prefix.count('?')),
        ('after', line + 4, line + 4, 1)]


@SUFFIXES
def test_parameter_default_of_a_returned_arrow_in_a_case_block_is_a_decision(suffix):
    analyze = createTestContext(suffix)

    functions = analyze("""function run(kind) {
  switch (kind) {
    case 'load': {
      const load = (kind) => ({ size = 1 }) => size;
    }
  }
}""")

    assert [(f.name, f.start_line, f.end_line, f.cyclomatic_complexity) for f in functions] == [
        ('load', 4, 4, 2), ('run', 1, 7, 2)]


@SUFFIXES
def test_condition_in_an_argument_in_a_case_block_adds_to_the_nesting_metrics(suffix):
    analyze = createTestContext(suffix, 'cognitive', 'nd')

    functions = analyze("""function run(kind, ready) {
  switch (kind) {
    case 'load': {
      load(kind, ready ? 1 : 2);
    }
  }
}""")

    # The switch adds 1 and the nested condition adds 2 to the cognitive complexity.
    assert [(f.name, f.cyclomatic_complexity, f.cognitive_complexity, f.max_nesting_depth)
            for f in functions] == [('run', 3, 3, 2)]


def createTestContext(suffix, *extensions):
    analyzer = FileAnalyzer(get_extensions(extensions))

    def analyze(source):
        return analyzer.analyze_source_code('a.' + suffix, source).function_list

    return analyze

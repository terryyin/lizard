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


def createTestContext(suffix):
    analyzer = FileAnalyzer(get_extensions([]))

    def analyze(source):
        return analyzer.analyze_source_code('a.' + suffix, source).function_list

    return analyze

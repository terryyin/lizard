"""An `if` expression without braces ends at the bracket that holds it."""
import pytest

from .testCognitiveComplexity import cogc


def measures(body):
    """The cognitive complexity of a function with this body, and the next one."""
    return cogc('a.kt', 'fun render() {\n%s\n}\nfun close() { if (a) show() }\n' % body)


@pytest.mark.parametrize('call, expected', [
    # An `if` and its `else` add 2.
    ('show(if (a) b else c)', 2),
    ('show(if (a) b else c, d)', 2),
    ('show(d, if (a) b else c)', 2),
    ('show(if (a) b else c)(if (d) e else f)', 4),
    ('show(more(if (a) b else c), if (d) e else f)', 4),
    ('(if (a) b else c) + (if (d) e else f)', 4),
    # A conditional inside an arm is one level deeper.
    ('show(if (a) if (g) h else i else c)', 5),
    ('show(if (a) more(x, if (g) h else i) else c)', 5),
    ('if (z) show(if (a) b else c) else show(if (d) e else f)', 8),
])
def test_argument_conditional_ends_with_its_call(call, expected):
    # The `if` after the call adds 1, so the call leaves nothing open.
    assert measures(call + '\nif (e) show()') == [expected + 1, 1]


def test_braces_do_not_change_an_argument_conditional():
    plain = 'show(more(if (a) b else c), if (d) e else f)\nif (e) show()'
    braced = 'show(more(if (a) { b } else { c }), if (d) { e } else { f })\nif (e) show()'

    assert measures(plain) == measures(braced) == [5, 1]


def test_branches_of_a_when_are_siblings():
    # `when` 1, each `if` 2 and each `else` 1. This is from SimpleX Chat.
    assert cogc('ChatListView.kt', """
private fun presetTagLabel(tag: PresetTagKind, active: Boolean): Triple<ImageResource, ImageResource?, StringResource> =
  when (tag) {
    PresetTagKind.GROUP_REPORTS -> Triple(if (active) MR.images.ic_flag_filled else MR.images.ic_flag, null, MR.strings.reports)
    PresetTagKind.FAVORITES -> Triple(if (active) MR.images.ic_star_filled else MR.images.ic_star, null, MR.strings.favorites)
    PresetTagKind.CONTACTS -> Triple(if (active) MR.images.ic_person_filled else MR.images.ic_person, null, MR.strings.contacts)
  }

private fun presetCanBeCollapsed(tag: PresetTagKind): Boolean = when (tag) {
  PresetTagKind.GROUP_REPORTS -> false
  else -> true
}
""") == [10, 1]


def test_interpolation_keeps_the_arm_around_it_open():
    assert measures('show(if (a) "${more(x, y) + (if (g) h else i)}" else c)\nif (e) show()') == [6, 1]


def test_get_call_in_a_local_object_keeps_the_arm_open():
    # The reader first takes `get` as an accessor of the property.
    assert measures('val m = object : Table() {\nval z = show(if (a) get(x) + (if (g) h else i) else c)\n}') == [5, 1]

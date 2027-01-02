import unittest

from .kotlin_helpers import function_range_and_ccn, get_kotlin_function_list


class TestKotlinDefaultArguments(unittest.TestCase):

    def test_when_counts_like_the_same_if(self):
        when = '''when (alignment) {
        Alignment.RIGHT -> Style.outgoing()
        else -> Style.incoming()
    }'''
        conditional = '''if (alignment == Alignment.RIGHT) {
        Style.outgoing()
    } else { Style.incoming()
    }'''
        for default in (when, conditional):
            with self.subTest(default=default):
                bubble, after = get_kotlin_function_list(f'''\
fun bubble(
    alignment: Alignment,
    style: Style = {default},
    onClick: (() -> Unit)? = null
) {{
    show(style)
}}
fun after() {{}}
''')
                self.assertEqual([("bubble", 1, 10, 2), ("after", 11, 11, 1)],
                                 function_range_and_ccn([bubble, after]))
                self.assertEqual(["alignment", "style", "onClick"], bubble.parameters)

    def test_each_when_counts_only_its_own_arms(self):
        result = get_kotlin_function_list('''\
fun render(
    sizes: List<Int>,
    label: String = when (sizes.count { size -> size > 0 }) {
        0 -> "none"
        1, 2 -> when { sizes.isEmpty() -> context.empty; isSmall(sizes) -> "small"; else -> "few" }
        else -> sizes.joinToString { size -> "$size" }
    },
    onClick: (Int) -> Unit = debounce { index ->
        when {
            isFirst(index) -> return@debounce
            isLast(index) -> last()
            else -> other()
        }
    },
): String = when (label) {
    "none" -> ""
    else -> label
}
fun after() = 1
''')
        self.assertEqual([("render", 1, 18, 8), ("after", 19, 19, 1)],
                         function_range_and_ccn(result))

    def test_function_type_in_a_when_arm_is_not_an_arm(self):
        for value in ("beep as? () -> Unit",
                      "beep as suspend () -> Unit",
                      "beep as Player.() -> Unit",
                      "beep as @Composable () -> Unit",
                      "beep as @ui.Composable () -> Unit",
                      "beep as @Tag<Kind>(1) () -> Unit",
                      "beep as @Tag<() -> Unit>(1)\n() -> Unit",
                      "beep as @Tag<@Composable () -> Unit>(1) () -> Unit",
                      "beep as @Priority(\n1\n) @Composable\n() -> Unit",
                      "beep as context(Player) () -> Unit",
                      "beep as context(() -> Unit)\n() -> Unit",
                      "beepFor as (Int) -> (Int) -> Unit",
                      "emptyList<() -> Unit>()",
                      "beeps as MutableList<in () -> Unit>",
                      "beeps as MutableList<out () -> Unit>",
                      "emptyMap<Kind, () -> Unit>()",
                      "beeps as MutableMap<Kind, in () -> Unit>",
                      "fun(): () -> Unit { return ::stop }"):
            with self.subTest(value=value):
                result = get_kotlin_function_list(f'''\
fun listen(
    kind: Kind,
    beep: Function<Unit>,
    callback: Any? = when {{
        kind.isSilent() -> {value}
        kind == Kind.LOUD -> null
        kind.isMuted() -> {value}
        else -> {value}
    }},
) {{}}
''')
                self.assertEqual([("listen", 1, 10 + 3 * value.count("\n"), 4)],
                                 function_range_and_ccn(result))

    def test_each_when_condition_is_one_arm(self):
        for source, first, second in (
                ("Function<Unit>", "is () -> Unit", "muted"),
                ("Function<Unit>", "muted", "!is () -> Unit"),
                ("Function<Unit>", "find<() -> Unit>()", "muted"),
                ("Function<Unit>", "muted", "find<() -> Unit>()"),
                ("Int", "in (1..2)", "in (3..4)"),
                ("Int", "out(1)", "out(2)"),
                ("Int", "scale(1)(source)", "scale(2)(source)")):
            with self.subTest(first=first, second=second):
                result = get_kotlin_function_list(f'''\
fun volume(
    source: {source},
    control: Any? = when (source) {{
        {first} -> Control(source, @Composable {{ Slider() }})
        {second} -> Mute
        else -> null
    }},
) {{}}
''')
                self.assertEqual([("volume", 1, 8, 3)], function_range_and_ccn(result))

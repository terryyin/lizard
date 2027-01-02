"""C# reads the text of `#region`, `#error` and `#warning` as plain text."""

import pytest

from lizard import analyze_file
from lizard_languages import CSharpReader


def test_apostrophe_in_a_region_name_hides_no_method():
    functions = analyze('''class ImplicitRemotingCommands {
    #region Logic to avoid commands we don't want to shadow
    private bool IsCommandNameMatchingParameters(string name) {
        return name.Length > 0 && name != "*";
    }
    #endregion
    #region Logic to avoid format data we don't want to shadow
    private bool IsTypeNameMatchingParameters(string name) { return name != "*"; }
    #endregion
}''')

    assert functions == [
        ("ImplicitRemotingCommands::IsCommandNameMatchingParameters", 2, 3, 5),
        ("ImplicitRemotingCommands::IsTypeNameMatchingParameters", 1, 8, 8)]


@pytest.mark.parametrize("directive", [
    "#region don't",
    "#endregion don't",
    "#error Don't build this",
    "#warning Don't use this",
    "  #  region don't",
    "#region'quoted",
    '#region 12" disks',
    '#region @"C:',
    '#region """',
    '#region $"{',
    "#region src/*",
    "#region Copy C:\\copy\\",
    "#region Orders",
    "#region",
    "#region // don't",
])
@pytest.mark.parametrize("line_end", ["\n", "\r\n"])
# The reader finds interpolated strings in a separate scan.
@pytest.mark.parametrize("text", ['"don\'t"', '$"don\'t {(ready ? 1 : 2)}"'])
def test_text_of_a_directive_ends_at_its_line(directive, line_end, text):
    functions = analyze(f'''class Shop {{
{directive}
    char Check(bool ready) {{ return ready ? 'y' : 'n'; }}
    string Text(bool ready) {{ return {text}; }} /* it's */
    string Path() {{ return @"*/ C:\\"; }}
}}'''.replace("\n", line_end))

    assert functions == [
        ("Shop::Check", 2, 3, 3),
        ("Shop::Text", 2 if "?" in text else 1, 4, 4),
        ("Shop::Path", 1, 5, 5)]


@pytest.mark.parametrize("line_end", ["\r", "\x85", "\u2028", "\u2029"])
@pytest.mark.parametrize("text", ['"{"', '$"{ "{" }"'])
def test_directive_ends_at_each_line_end_of_csharp(line_end, text):
    functions = analyze(f'''class Shop {{
    bool Check(bool ready) {{
#region don't{line_end}/* if (ready)
        || ready */
        return ready;
    }}
#endregion don't{line_end}string Text() {{ return {text}; }}
    int Last() {{ return 1; }}
}}''')

    assert [(name, ccn) for name, ccn, *_ in functions] == [
        ("Shop::Check", 1), ("Shop::Text", 1), ("Shop::Last", 1)]


def test_directive_branch_after_a_region_name_still_counts():
    functions = analyze('''class Shop {
    int Next(bool ready) {
#region don't
#if DEBUG
        return ready ? 1 : 2;
#elif TRACE
        return 3;
#else
        return 4;
#endif
#endregion don't
    }
    int Last() => 1;
}''')

    assert functions == [("Shop::Next", 4, 2, 12), ("Shop::Last", 1, 13, 13)]


def test_custom_token_factory_still_reads_each_part_of_a_directive():
    parts = []

    def record(match):
        parts.append(match[0])
        return match[0]

    tokens = list(CSharpReader.generate_tokens("#region Old orders\n", token_class=record))

    assert tokens == ["#region Old orders", "\n"]
    assert parts == ["#", "region", " ", "Old", " ", "orders", "\n"]


def analyze(source):
    """The name, CCN and line range of each function."""
    functions = analyze_file.analyze_source_code("Shop.cs", source).function_list
    return [(f.name, f.cyclomatic_complexity, f.start_line, f.end_line) for f in functions]

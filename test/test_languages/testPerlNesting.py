"""Nesting depth and nested structures of the Perl control words."""

import unittest

from lizard import FileAnalyzer, get_extensions


def perl_nesting(body):
    """The depth and structures of a sub, and of the plain `if` after it."""
    code = "sub deliver {\n" + body + "\n}\nsub audit { if ($verbose) { report(); } }\n"
    return nesting(code)


def nesting(code, *extensions):
    analyzer = FileAnalyzer(get_extensions(['nd', 'ns', *extensions]))
    functions = analyzer.analyze_source_code('delivery.pl', code).function_list
    return [(f.name, f.max_nesting_depth, f.max_nested_structures) for f in functions]


class TestPerlNesting(unittest.TestCase):

    def assert_nesting(self, depth, structures, body):
        self.assertEqual([('deliver', depth, structures), ('audit', 1, 1)], perl_nesting(body))

    def test_unless_block(self):
        self.assert_nesting(1, 1, r"""
            my ($status, $line) = read_packet();
            unless ($line =~ s/\n$//) {
                die "A non-binary line MUST be terminated by an LF.";
            }
            return ($status, $line);
        """)

    def test_until_block(self):
        self.assert_nesting(1, 1, "until ($queue->is_empty) { send_next($queue); }")

    def test_if_in_unless_and_until(self):
        self.assert_nesting(3, 3, """
            until ($queue->is_empty) {
                unless ($paused) {
                    if ($verbose) { report(); }
                }
            }
        """)

    def test_else_of_unless_is_no_deeper(self):
        self.assert_nesting(1, 1, """
            unless ($address) { reject(); } else { send_parcel($address); }
        """)

    def test_elsif_is_as_deep_as_its_if(self):
        self.assert_nesting(1, 1, """
            if ($express) { fly(); } elsif ($heavy) { ship(); } elsif ($fragile) { carry(); } else { drive(); }
        """)

    def test_if_in_elsif(self):
        self.assert_nesting(2, 2, """
            unless ($express) { drive(); }
            elsif ($heavy) {
                if ($fragile) { carry(); }
            }
        """)

    def test_modifiers(self):
        for modifier in ('unless', 'until', 'if', 'while'):
            for condition in ('$ready', '($ready)'):
                with self.subTest(modifier=modifier, condition=condition):
                    self.assert_nesting(2, 2, """
                        for my $parcel (@parcels) { wait_for($parcel) %s %s; }
                    """ % (modifier, condition))

    def test_until_after_do_block(self):
        self.assert_nesting(1, 1, "do { send_next($queue); } until ($queue->is_empty);")

    def test_statement_after_modifier_starts_again(self):
        self.assert_nesting(1, 1, """
            return unless $ready;
            unless ($paid) { reject(); }
            sleep 1 until $paid;
            until ($sent) { retry(); }
        """)

    def test_closing_brace_ends_a_modifier(self):
        for modifier in ('unless', 'until', 'if', 'while'):
            with self.subTest(modifier=modifier):
                self.assert_nesting(2, 2, """
                    for my $parcel (@parcels) { wait_for($parcel) %s $ready }
                    if ($express) { fly() %s $grounded }
                    elsif ($heavy) { ship(); }
                    if ($verbose) { report(); }
                """ % (modifier, modifier))

    def test_brace_in_a_loop_header_keeps_the_level_of_the_loop(self):
        for express in ('$express ? $_ : ()', '$_ if $express'):
            with self.subTest(express=express):
                self.assert_nesting(3, 3, """
                    for (map { %s } @parcels) {
                        if ($ready) { send_parcel($_) unless $paused; }
                    }
                """ % express)

    def test_blocks_in_the_arm_of_a_ternary(self):
        for condition in ('$express', '$until'):
            with self.subTest(condition=condition):
                self.assert_nesting(2, 1, """
                    sort_parcels() unless $sorted;
                    return $express ?
                        map { track($_); $_ } map { %s ? $_ : 9 } @weights :
                        map { $_ > 5 ? $_ : 5 } @weights;
                """ % condition)

    def test_ternary_before_elsif(self):
        self.assert_nesting(2, 2, """
            if ($express) { $days = $heavy ? 2 : 1 }
            elsif ($heavy) {
                if ($ready) { $days = 5; }
            }
        """)

    def test_modifier_after_process_id(self):
        self.assert_nesting(1, 1, "kill 'TERM', $$ unless $ready;")

    def test_callback_counts_only_its_own_structures(self):
        for word in ('unless', 'until', 'if', 'elsif'):
            with self.subTest(word=word):
                body = """
                    if ($express) { fly(); }
                    %s ($grounded) {
                        on_arrival(sub { return unless $ready; });
                        if ($verbose) { report(); }
                    }
                """ % word
                self.assertEqual(
                    [('<anonymous>', 1, 1), ('deliver', 2, 2), ('audit', 1, 1)], perl_nesting(body))

    def test_callback_in_a_condition_counts_its_own_structures(self):
        for head in ('unless (%s)', 'until (%s)', 'unless ($paused) { wait_for(); } elsif (%s)'):
            for callback, own in (
                    ('any(sub { return if $late; }, @parcels)', 1),
                    ('any(sub { return if $late; return unless $paid; }, @parcels)', 1),
                    ('any(sub { if ($late) { if ($paid) { report(); } } }, @parcels)', 2),
                    ('$ready && (any(sub { return if $late{$_}; }, @parcels))', 1)):
                with self.subTest(head=head, callback=callback):
                    self.assertEqual(
                        [('<anonymous>', own, own), ('deliver', 2, 2), ('audit', 1, 1)],
                        perl_nesting(head % callback + " { if ($express) { fly(); } }"))

    def test_callback_in_the_condition_of_a_modifier(self):
        for word in ('unless', 'until'):
            with self.subTest(word=word):
                self.assertEqual(
                    [('<anonymous>', 1, 1), ('deliver', 1, 1), ('audit', 1, 1)],
                    perl_nesting("fly() %s (any(sub { return if $late; }, @parcels));" % word))

    def test_condition_in_a_callback_in_a_condition(self):
        functions = perl_nesting("""
            until (any(sub {
                unless ($paid && grep { $_ > 5 } @_) { if ($late) { report(); } }
            }, @parcels)) { wait_for(); }
        """)
        self.assertEqual([2, 1, 1], [structures for _, _, structures in functions])

    def test_block_in_a_condition(self):
        for word in ('unless', 'until'):
            with self.subTest(word=word):
                self.assert_nesting(3, 2, """
                    %s (grep { if ($late) { if ($paid) { 1 } } } @parcels) { fly(); }
                """ % word)

    def test_callback_in_a_condition_outside_subs(self):
        code = "unless (any(sub { return if $late; }, @parcels)) { if ($express) { fly(); } }"
        self.assertEqual([('<anonymous>', 1, 1), ('*global*', 2, 2)], nesting(code, 'outside'))

    def test_modifiers_in_parentheses(self):
        for word in ('unless', 'until'):
            for body in (
                    '(map { track($_) %s $late } @sent), (map { track($_) if $paid } @parcels)',
                    '(map { track($_) %s $late; track($_) if $paid; } @parcels)',
                    'send_all((map { track($_) %s $late; if ($paid) { fly(); } } @parcels))'):
                with self.subTest(word=word, body=body):
                    self.assert_nesting(1, 1, "return " + body % word + ";")

    def test_closing_brace_ends_a_modifier_with_a_callback(self):
        for word in ('unless', 'until'):
            with self.subTest(word=word):
                functions = perl_nesting("""
                    for my $parcel (@sent) { track($parcel) %s any(sub { $_ > 5 }, @late) }
                    for my $parcel (@parcels) { if ($paid) { fly(); } }
                """ % word)
                self.assertEqual([('<anonymous>', 0, 0), ('deliver', 2, 2), ('audit', 1, 1)], functions)

    def test_semicolon_in_a_loop_header_keeps_the_level_of_the_loop(self):
        self.assert_nesting(2, 2, """
            for (my $i = 0; $i < 5; $i++) { retry() unless $sent; }
        """)
        self.assert_nesting(2, 2, "for (; $else; ) { if ($paid) { fly(); } }")

    def test_loop_outside_subs(self):
        code = """
            until ($queue->is_empty) {
                unless ($paused) { send_next($queue); }
            }
        """
        self.assertEqual([('*global*', 2, 2)], nesting(code, 'outside'))


class TestPerlNamesInNesting(unittest.TestCase):

    def test_names_are_no_control_words(self):
        for name in (
                'my $%s = 5;',
                'my @%s = (5);',
                'my $last = $#%s;',
                'my $first = $$%s;',
                'my $value = ${%s};',
                'my $value = ${%s[0]};',
                'my $value = ${ %s {parcel} };',
                'my @values = @{%s[0, 1]};',
                'my $value = $options{%s};',
                'my $value = $options->{ %s };',
                'my %%options = (%s => 5);',
                'my $options = {\n %s\n => 5 };',
                '$options->%s(5);',
                'Template::%s(5);',
                '%s::check(5);',
                'my $handle = \\* %s;',
                'my $bits = $mask & * %s . "x";',
                'my $bits = $mask &* %s . "x";',
                'my $rest = $sum %%* %s;',
                "my $value = $main'%s . 5;",
                "&main'%s(5);",
                'my $value = $::%s . 5;',
                'use %s qw(check);',
                'no %s;',
                'my %s $parcel = 5;',
                'state %s $parcel = 5;',
                'CORE::my %s $parcel = 5;',
                'CORE::no %s "check";',
                'my $rest = $sum %%* %s + 1;',
                'method %s { 5 }',
                "my $value = $'%s . 5;",
                'my $rest = $sum %%my %s $parcel;',
                '$$->%s(5);',
                'print $$ $ %s, 5;',
                'return $ $ $ %s . 5;',
                'return $$ my %s $parcel;',
                'return $1my %s $parcel;',
                'return $$@%s . 5;',
                'return $$&&&%s . 5;',
                'return $ "s"%s "s", 5;',
                'return new @ < ->%s . 5;',
                "return new %s'next . 5;",
                '&%s(5);',
                'my $ %s = 5;',
                'my %%options = (%s # the state\n => 5);',
                '$options-> # the state\n %s(5);',
                '%s: send_next();'):
            for word in ('unless', 'until', 'elsif'):
                with self.subTest(name=name % word):
                    self.assertEqual([('deliver', 1, 1), ('audit', 1, 1)],
                                     perl_nesting("if ($ready) { " + name % word + " }"))

    def test_words_in_attributes_are_no_control_words(self):
        """Perl gives the text in `my $parcel :Weight(...)` to the attribute as it is."""
        for attribute in (
                'my $parcel :Weight(%s $late);',
                'my $parcel :Weight(5 %s $late);',
                'my $parcel :Weight({ %s $late });',
                'my $parcel :Weight(} %s $late);',
                'my $parcel :Weight(\\) %s $late);',
                'my $parcel :Weight(({ 5 }) { %s $late });',
                'my Parcel $parcel :Weight({ %s $late });',
                'my ($parcel, %%late) :Weight({ %s $late });',
                'my $parcel :Weight(5) Size({ %s $late });',
                'my $parcel :Weight(5) :Size({ %s $late });',
                'our $parcel : method : Weight({ %s $late });',
                "my Main'Parcel $parcel :Weight({ %s $late });"):
            for word in ('unless', 'until', 'elsif'):
                with self.subTest(attribute=attribute % word):
                    self.assertEqual([('deliver', 1, 1), ('audit', 1, 1)],
                                     perl_nesting("if ($ready) { " + attribute % word + " }"))

    def test_attribute_with_the_name_elsif(self):
        for attribute in (': elsif(5)', ':elsif(5)', ':Weight elsif(5)', ':Weight(5) : elsif(5)'):
            with self.subTest(attribute=attribute):
                self.assertEqual([('deliver', 1, 1), ('audit', 1, 1)],
                                 perl_nesting("if ($ready) { my $parcel " + attribute + "; }"))

    def test_sub_with_the_name_of_a_control_word(self):
        for word in ('unless', 'until', 'elsif'):
            with self.subTest(word=word):
                code = "sub %s {\n if ($ready) { report(); }\n}" % word
                self.assertEqual([(word, 1, 1), ('*global*', 0, 0)], nesting(code, 'outside'))

    def test_package_with_the_name_of_a_control_word(self):
        for word in ('unless', 'until', 'elsif'):
            with self.subTest(word=word):
                self.assertEqual([('*global*', 0, 0)], nesting("package %s; fly();" % word, 'outside'))

    def test_modifiers_that_look_like_names(self):
        for statement in (
                '$name = $sub unless $name;', '$name = $package unless $name;',
                'return unless ::ready();', 'return $parcels->@* unless $paid;',
                'return $parcels->&* unless $paid;',
                'return \\%state unless $paid;',
                'return $no unless $paid;',
                'return $$state unless $paid;',
                'return @$state unless $paid;',
                'return $@ unless $paid;',
                '$sent++ unless $paid;',
                'return "" unless $paid;',
                'report(5), unless $paid;',
                'SEND: unless ($paid) { fly(); }',
                'return <STDIN> unless $paid;',
                'return split /,/ unless $paid;',
                'return $parcels->use unless $paid;'):
            with self.subTest(statement=statement):
                self.assertEqual([('deliver', 1, 1), ('audit', 1, 1)], perl_nesting(statement))

    def test_clear_names_are_no_decisions(self):
        analyzer = FileAnalyzer(get_extensions(['cognitive']))
        for name in ('${%s[0]}', '${%s{parcel}}', '@{%s[0, 1]}', '$%s = 5', 'pick($%s)', '[$parcel{%s}]'):
            for word in ('unless', 'until', 'elsif'):
                with self.subTest(name=name % word):
                    code = 'sub deliver { return ' + name % word + '; }'
                    function = analyzer.analyze_source_code('delivery.pl', code).function_list[0]
                    self.assertEqual((1, 0), (function.cyclomatic_complexity, function.cognitive_complexity))

    def test_modifiers_near_attributes_and_ternaries(self):
        for depth, statement in (
                (1, 'my $parcel :Weight(5) unless $paid;'),
                (1, 'my $parcel :Weight unless $paid;'),
                (1, 'my $parcel :Weight({ 5 }) = 5 unless $paid;'),
                (2, 'my $days = $express ? 5 : pick(map { track() unless $paid } @parcels);'),
                (2, 'return $my ? $state : pick(map { track() unless $paid } @parcels);'),
                (1, 'SEND: pick(map { track() unless $paid } @parcels);')):
            with self.subTest(statement=statement):
                self.assertEqual([('deliver', depth, 1), ('audit', 1, 1)], perl_nesting(statement))

    def test_unclear_words_still_count_as_decisions(self):
        """`* no unless $paid` is a modifier, but `no unless "check"` is not. Add no depth here."""
        analyzer = FileAnalyzer(get_extensions(['nd', 'ns', 'cognitive']))
        for value in ('* no', "$main'no", '@ *', '% *', 'state', '@$', '%%', 'main:: # all\n'):
            for word in ('unless', 'until'):
                with self.subTest(value=value, word=word):
                    code = 'sub deliver { return %s %s $paid; }' % (value, word)
                    function = analyzer.analyze_source_code('delivery.pl', code).function_list[0]
                    self.assertEqual((2, 1), (function.cyclomatic_complexity, function.cognitive_complexity))

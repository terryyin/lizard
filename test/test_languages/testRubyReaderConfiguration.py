from lizard import FileInfoBuilder, get_extensions
from lizard_languages.code_reader import CodeStateMachine
from lizard_languages.ruby import RubyReader
from lizard_languages.rubylike import RubylikeStateMachine


class TestRubyReaderConfiguration:
    def test_depth_setup_accepts_an_independent_first_state(self):
        reader = self.createTestContext()
        reader.parallel_states.insert(0, FallbackDecision(reader.context))

        functions = self.read(reader, ['nd'])

        assert [(f.name, f.cyclomatic_complexity) for f in functions] == [
            ('render', 3), ('finish', 1)]

    def test_an_independent_first_state_keeps_an_interpolated_default_in_the_signature(self):
        reader = self.createTestContext()
        reader.parallel_states.insert(0, FallbackDecision(reader.context))
        source = 'def greet(label = %(Hello #{format_name(user)}), loud = false)\n  log if loud\nend\n'

        functions = self.read(reader, [], source)

        assert [(f.name, f.parameters, f.cyclomatic_complexity) for f in functions] == [
            ('greet', ['label', 'loud'], 2)]

    def test_depth_counts_top_level_decisions_before_the_first_method(self):
        reader = self.createTestContext()

        self.read(reader, ['nd'], 'y = a ? (b ? c : d) : e\ndef finish\nend\n')

        assert reader.context.global_pseudo_function.max_nesting_depth == 2

    def test_return_from_a_custom_state_resumes_depth_tracking(self):
        class PragmaParser(RubylikeStateMachine):
            def _state_global(self, token):
                if token == 'pragma':
                    self.next(self._pragma)
                else:
                    super()._state_global(token)

            def _pragma(self, token):
                if self.context.newline:
                    self.next(self._state_global, token)

        reader = self.createTestContext()
        reader.parallel_states[0] = PragmaParser(reader.context)
        source = 'def render\n  pragma x\n  y = (a ? b : c) if d\nend\n'

        functions = self.read(reader, ['nd'], source)

        assert [(f.name, f.max_nesting_depth) for f in functions] == [('render', 2)]

    def test_appending_a_state_keeps_the_default_parser(self):
        reader = self.createTestContext()
        reader.parallel_states.append(FallbackDecision(reader.context))

        functions = self.read(reader, [])

        assert [(f.name, f.cyclomatic_complexity) for f in functions] == [
            ('render', 3), ('finish', 1)]

    def test_nesting_depth_keeps_the_configured_parser_and_extra_state(self):
        class ConfiguredParser(RubylikeStateMachine):
            def _state_global(self, token):
                if token == 'ready':
                    self.context.add_condition()
                super()._state_global(token)

        reader = self.createTestContext()
        parser = ConfiguredParser(reader.context)
        reader.parallel_states = [parser, FallbackDecision(reader.context)]

        functions = self.read(reader, ['nd'])

        assert [(f.name, f.cyclomatic_complexity, f.max_nesting_depth) for f in functions] == [
            ('render', 4, 1), ('finish', 1, 0)]
        assert reader.parallel_states[0] is parser

    def test_nesting_depth_uses_the_configured_method_keyword(self):
        reader = self.createTestContext()
        reader.parallel_states[0].FUNC_KEYWORD = 'method'

        functions = self.read(reader, ['nd'], 'method render\nend\nmethod finish\nend\n')

        assert [f.name for f in functions] == ['render', 'finish']

    def test_nesting_depth_keeps_a_configured_block_keyword(self):
        reader = self.createTestContext()
        reader.parallel_states[0].BLOCK_KEYWORDS += ('struct',)
        source = 'struct it "works" do\n  if ready\n    run\n  end\nend end'

        functions = self.read(reader, ['nd'], source)

        assert [(f.name, f.max_nesting_depth) for f in functions] == [('"works"', 1)]

    def createTestContext(self):
        return RubyReader(FileInfoBuilder('jobs.rb'))

    def read(self, reader, extensions, source=None):
        source = source or 'def render\n  if ready\n    fallback\n  end\nend\ndef finish\nend\n'
        tokens = reader.generate_tokens(source)
        for processor in get_extensions(extensions):
            tokens = processor(tokens, reader)
        list(reader(tokens, reader))
        return reader.context.fileinfo.function_list


class FallbackDecision(CodeStateMachine):
    def _state_global(self, token):
        if token == 'fallback':
            self.context.add_condition()

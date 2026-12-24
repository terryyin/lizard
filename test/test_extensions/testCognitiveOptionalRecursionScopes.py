"""Where a block, loop, `catch` or `case` ends the binding that hides a function's name."""
import unittest

from .testCognitiveComplexity import cogc


class TestCognitiveOptionalRecursionScopes(unittest.TestCase):
    def test_async_declaration_after_switch_label_shadows_optional_call(self):
        for label, score in (('case 1', 1), ('case count ? 1 : 2', 3), ('default', 1)):
            source = """
                async function restore<T>(count: number): Promise<number> {
                  switch (count) {
                    %s: async function restore<U>(value: U): Promise<U> { return value; }
                      return restore?.(count);
                  }
                  return 0;
                }
            """ % label
            for filename in ('workflow.ts', 'workflow.tsx'):
                with self.subTest(filename=filename, label=label):
                    self.assertEqual([0, score], cogc(filename, source))

    def test_async_function_expression_in_case_preserves_recursion(self):
        source = """
            async function repeat(count: number): Promise<number> {
              switch (count) {
                case 1:
                  const next = count ? count - 1 : async function repeat<T>(value: T) { return value; };
                  return repeat?.(Number(next));
                default:
                  return count;
              }
            }
        """
        self.assertEqual([0, 4], cogc('workflow.ts', source))

    def test_async_declaration_in_switch_case_block_shadows_optional_call(self):
        source = """
            async function restore(count: number): Promise<number> {
              switch (count) {
                case 1: {
                  async function restore<T>(value: T): Promise<T> { return value; }
                  return restore?.(count);
                }
                default: return 0;
              }
            }
        """
        self.assertEqual([0, 1], cogc('workflow.ts', source))

    def test_loop_binding_covers_the_whole_braceless_body(self):
        source = """
            function dispatch(handlers, active) {
              for (const dispatch of handlers)
                if (active)
                  dispatch?.();
            }
            function route(handlers, active) {
              for (const route of handlers)
                if (active)
                  route?.(1);
                else
                  route?.(2);
            }
            function notify(handlers, active) {
              for (const notify of handlers)
                if (active) {
                  notify?.(1);
                } else {
                  notify?.(2);
                }
            }
            function send(targets) {
              for (const send of targets)
                try { send?.(1); } catch (error) { send?.(2); }
            }
        """
        for filename in ('workflow.js', 'workflow.jsx', 'workflow.ts', 'workflow.tsx'):
            with self.subTest(filename=filename):
                self.assertEqual([3, 4, 4, 3], cogc(filename, source))

    def test_loop_binding_covers_a_braceless_body_that_continues(self):
        source = """
            function cleanup(tasks) {
              for (const cleanup of tasks)
                try { log(); } finally { cleanup?.(); }
            }
            function drain(tasks) {
              for (const drain of tasks)
                do { log(); } while (drain?.());
            }
            function send(tasks, active) {
              for (const send of tasks)
                active &&
                  send?.();
            }
        """
        for filename in ('workflow.js', 'workflow.jsx', 'workflow.ts', 'workflow.tsx'):
            with self.subTest(filename=filename):
                self.assertEqual([1, 3, 2], cogc(filename, source))

    def test_loop_binding_ends_with_its_block(self):
        source = """
            function work(items, again) {
              for (const work of items) { if (work) work?.(); } return again && work?.([], false);
            }
            function recover(tasks, run) {
              for (const recover of tasks) { recover?.(); }
              try { run(); } catch (e) { recover?.([], null); }
            }
        """
        for filename in ('workflow.js', 'workflow.jsx', 'workflow.ts', 'workflow.tsx'):
            with self.subTest(filename=filename):
                self.assertEqual([5, 3], cogc(filename, source))

    def test_typed_call_through_a_loop_binding_in_a_braceless_body(self):
        source = """
            function dispatch<T>(handlers: Handler[], active: boolean) {
              for (const dispatch of handlers)
                if (active)
                  dispatch?.<T>();
            }
        """
        for filename in ('workflow.ts', 'workflow.tsx'):
            with self.subTest(filename=filename):
                self.assertEqual([3], cogc(filename, source))

    def test_catch_binding_ends_before_the_optional_call(self):
        source = 'function run(n) { try {} catch (run) {} return run?.(n); }'
        self.assertEqual([2], cogc('retry.js', source))

    def test_var_pattern_shadows_the_function_outside_the_block(self):
        source = 'function run(n, o) { if (n) { var {run} = o; } return run?.(n); }'
        self.assertEqual([1], cogc('retry.js', source))

    def test_block_local_binding_does_not_shadow_another_block(self):
        source = """
            function retry({retry: count}) {
              if (count < 0) {
                const retry = (value) => value + 1;
                return retry?.(count);
              }
              if (count) return retry?.({retry: count - 1});
            }
            function start({start: count}, callback) {
              if (count) {
                const start = callback;
                start?.();
              }
            }
        """
        self.assertEqual([0, 3, 1], cogc('retry.js', source))

    def test_scoped_bindings_leave_enclosing_function_visible(self):
        source = """
            function repeat({repeat: count}, callback) {
              const handle = function repeat(value) { return value + 1; };
              for (const repeat of [callback]) { repeat?.(count); }
              if (count) return repeat?.({repeat: count - 1}, handle);
            }
            function schedule({schedule: count}, callback) {
              for (const schedule of [callback]) schedule?.(count);
            }
        """
        self.assertEqual([0, 3, 1], cogc('retry.js', source))

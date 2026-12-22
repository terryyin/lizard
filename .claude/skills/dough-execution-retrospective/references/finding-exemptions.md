# Process finding exemptions

- **Overlapping slice execution with CI.** After focused proof passes and the slice is published,
  starting the next slice while CI runs is intentional. A later failure can require a pause,
  repair and resume. Report a specific failure of proof selection, [CI observation or
  repair](../../dough-execute-plan/references/ci-monitor.md), or the
  [final CI wait](../../dough-execute-plan/references/ci-completion-wait.md) when the evidence shows one.

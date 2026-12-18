# Slice 4 stopped at the active-minute limit

Slice 4, "Keep type argument commas inside a call", used 18.6 active minutes and overran. This is the story's second overrun (`storyOverruns` 2). Replanning was not granted, so the attempt was not retried and the unfinished edits were removed from the language reader and tests.

## Delivered

Slices 1–3 are on this branch. A keyword-named method after a completed class field keeps its own CCN. The preprocessing loop, token definitions, state lifecycle, and declaration markers are separate modules, each under 250 lines.

## Remaining

The call lookahead that marks a type-argument comma was not added. `typescript_preprocess.py` is unchanged. The removed attempt had only the comma mark, a default-off query-operand flag, a property-value exception, a cognitive peer-comma exception, and unrun cases. That diff is `slice4-unfinished.patch` beside this note. It was not proven.

The quiet-host paired comparison was not run.

## Boundary

The story is still one correction. Slices 1–3 are the field boundary and the reader seams. Slice 4 is the remaining behavior and the benchmark, and it did not fit one 15-minute slice. Another attempt needs an explicit replan or retry.

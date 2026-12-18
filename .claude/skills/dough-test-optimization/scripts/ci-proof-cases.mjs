// The optional case breakdown of a CI proof file breakdown
// (ci-proof-figures.mjs, "Case breakdown"): each file's results grouped by
// the line that names their case, accumulated by the converters
// (ci-proof-fragments.mjs) and summed across parts by the collector
// (ci-proof-collect.mjs). A case is named by its file and line only. Node
// built-ins only, like the rest of the collector (ci-proof-summary.mjs).
import {
  addFiguresAt,
  publishedFigures,
  resultFigures,
} from "./ci-proof-figures.mjs";

// CASES maps each repository path to its figures by line, or to null once a
// result of that path came without a line, so its breakdown is incomplete.

// Records one counted result, FIELD with optional DURATION_MS, of the case at
// LINE (undefined when none was named) of PATH in CASES.
export const recordCase = (cases, path, line, field, durationMs) =>
  addCase(cases, path, line, resultFigures(field, durationMs));

// Adds FIGURES of the case at LINE (undefined when none) of PATH to CASES.
export function addCase(cases, path, line, figures) {
  if (cases.get(path) === null) return;
  if (line === undefined) {
    cases.set(path, null);
    return;
  }
  const byLine = cases.get(path) ?? new Map();
  cases.set(path, addFiguresAt(byLine, line, figures));
}

// A case line: a positive integer, or undefined.
export const caseLine = (value) =>
  Number.isSafeInteger(value) && value >= 1 ? value : undefined;

// An outcomes label `<path>:<line>` as its path and line; a label without a
// line suffix is its path alone.
export function labelledCase(label) {
  const match = /^(.+):([0-9]+)$/.exec(label);
  const line = match === null ? undefined : caseLine(Number(match[2]));
  return line === undefined ? { path: label } : { path: match[1], line };
}

// CASES summed from published FILES (`{path, cases?}`): a file without
// `cases` leaves its path incomplete.
export function addPublishedCases(cases, files) {
  for (const { path, cases: published } of files) {
    if (published === undefined) {
      cases.set(path, null);
      continue;
    }
    for (const { line, ...figures } of published)
      addCase(cases, path, line, figures);
  }
}

// EXTRAS (a breakdown) with each file whose CASES are complete carrying
// `cases` in line order.
export function withCases(extras, cases) {
  return {
    ...extras,
    files: extras.files.map((file) => {
      const byLine = cases.get(file.path);
      if (byLine === undefined || byLine === null) return file;
      return {
        ...file,
        cases: [...byLine.keys()]
          .sort((left, right) => left - right)
          .map((line) => ({ line, ...publishedFigures(byLine.get(line)) })),
      };
    }),
  };
}

// BREAKDOWN, a map from each outcomes label to its figures, as one by path
// (`byPath`) and the CASES its `<path>:<line>` labels name.
export function byCaseLabel(breakdown) {
  const byPath = new Map();
  const cases = new Map();
  for (const [label, figures] of breakdown) {
    const { path, line } = labelledCase(label);
    addFiguresAt(byPath, path, figures);
    addCase(cases, path, line, figures);
  }
  return { byPath, cases };
}

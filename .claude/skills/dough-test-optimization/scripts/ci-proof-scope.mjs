// The part of one attempt's CI proof summary (./ci-proof-contract.mjs) that a
// requested scope holds, at the granularity the summary supports, for a lead
// reading to rank (./ci-proof-ranking.mjs), and the gaps that keep its
// figures partial. A summary is read in the current version
// (./ci-proof-check.mjs): each entry holds test cases or test files as
// separate `evidence` for each unit. Of each unit's results the scope holds
// each in-scope test file of its breakdown and, as one block each, results
// without a breakdown, parts reported without one, and results its reports
// could not place in a file. Each gap names its results in their unit; a
// part names its unit when the same entry holds results in both units.
import { unitNoun } from "./ci-proof-contract.mjs";

/**
 * One rankable item of the scope: its path, its entry, what it is, the unit
 * of its results, its folder when it is a file, and its counted results, how
 * many failed, how many recorded no duration, and the summed time of the
 * rest, absent when none recorded one.
 * @typedef {{
 *   readonly path: string;
 *   readonly entry: string;
 *   readonly kind: "file" | "entry" | "parts" | "unassigned";
 *   readonly unit: "case" | "file";
 *   readonly folder?: string;
 *   readonly parts?: readonly number[];
 *   readonly results: number;
 *   readonly failed: number;
 *   readonly untimed: number;
 *   readonly durationMs?: number;
 * }} ScopeItem
 */

// Whether PATH is SCOPE or inside it.
const isWithin = (path, scope) =>
  path === scope || path.startsWith(`${scope}/`);

// FIGURES' results, failed and untimed, and the time those timed took. A
// figure without a duration recorded none for any of its results.
function measured(figures) {
  const results = figures.passed + figures.failed + figures.other;
  const { failed } = figures;
  if (figures.durationMs === undefined)
    return { results, failed, untimed: results };
  const untimed = Math.min(results, figures.untimed ?? 0);
  return { results, failed, untimed, durationMs: figures.durationMs };
}

// Figures ONE and OTHER of one unit, summed.
function plus(one, other) {
  const durations = [one.durationMs, other.durationMs].filter(
    (value) => value !== undefined,
  );
  return {
    results: one.results + other.results,
    failed: one.failed + other.failed,
    untimed: one.untimed + other.untimed,
    ...(durations.length === 0
      ? {}
      : { durationMs: durations.reduce((sum, value) => sum + value, 0) }),
  };
}

const none = { results: 0, failed: 0, untimed: 0 };

const partList = (numbers, of) =>
  `part${numbers.length > 1 ? "s" : ""} ${numbers.slice(0, 8).join(", ")}${numbers.length > 8 ? ", …" : ""} of ${of}`;

const counted = (count, unit) => `${count} ${unitNoun(unit, count)}`;

// The items and gaps of EVIDENCE, one unit's results at the entry PATH, whole
// or, when INSIDE names scope paths inside it, only for its files under
// them. NAMED says the entry holds another unit's results beside these.
function unitScope(evidence, path, inside, named) {
  const { unit } = evidence;
  const where = inside
    ? `${inside.join(", ")}: inside ${path}, whose`
    : `${path}:`;
  const ofUnit = named ? ` of its ${unitNoun(unit, 2)}` : "";
  const block = inside
    ? "some of its results may be"
    : "they rank as one block";
  const item = (at, kind, figures, extra = {}) => ({
    path: at,
    entry: path,
    kind,
    unit,
    ...extra,
    ...figures,
  });
  const withStatus = (status) =>
    evidence.parts.filter((part) => part.status === status);
  const of = evidence.parts.length;
  const present = withStatus("present");
  const items = [];
  const gaps = [];
  if (evidence.files === undefined) {
    const total = present.map(measured).reduce(plus, none);
    if (!inside && total.results > 0) items.push(item(path, "entry", total));
    gaps.push(
      inside
        ? `${where} ${named ? unitNoun(unit, 2) : "results"} have no file breakdown, so they cannot be measured`
        : `${path}: no file breakdown${named ? `${ofUnit}; they` : "; its results"} rank as one entry total`,
    );
  } else {
    for (const file of evidence.files)
      if (!inside || inside.some((scope) => isWithin(file.path, scope)))
        items.push(
          item(file.path, "file", measured(file), {
            folder: file.path.slice(0, file.path.lastIndexOf("/")),
          }),
        );
    const unbroken = present.filter((part) => part.breakdown !== true);
    const unbrokenTotal = unbroken.map(measured).reduce(plus, none);
    if (unbrokenTotal.results > 0) {
      const parts = unbroken.map(({ part }) => part);
      if (!inside) items.push(item(path, "parts", unbrokenTotal, { parts }));
      gaps.push(
        `${where} ${partList(parts, of)}${ofUnit} reported no file breakdown; ${inside ? `${block} there` : block}`,
      );
    }
    const unassigned = evidence.unassigned && measured(evidence.unassigned);
    if (unassigned && unassigned.results > 0) {
      const count = unassigned.results;
      if (!inside) items.push(item(path, "unassigned", unassigned));
      gaps.push(
        `${where} ${counted(count, unit)} ${count === 1 ? "was" : "were"} not placed in a file; ${inside ? `${block} among them` : block}`,
      );
    }
  }
  const reported = [];
  for (const status of ["missing", "ambiguous"]) {
    const listed = withStatus(status).map(({ part }) => part);
    if (listed.length > 0)
      reported.push(
        `${path}: ${partList(listed, of)}${ofUnit} ${status}${status === "ambiguous" ? " (reported more than once)" : ""}; their results are not counted`,
      );
  }
  const { results, failed, untimed } = items.reduce(plus, none);
  if (failed > 0)
    reported.push(`${path}: ${counted(failed, unit)} failed in this attempt`);
  if (untimed > 0)
    reported.push(
      untimed === results
        ? `${path}: no duration recorded for its ${counted(results, unit)}; they cannot rank`
        : `${path}: ${untimed} of ${counted(results, unit)} recorded no duration; its time sums are partial`,
    );
  return { items, gaps: [...reported, ...gaps] };
}

/**
 * The part of SUMMARY, a valid summary in the current version, that SCOPE
 * holds: repository paths of entries, folders or files, or every entry when
 * SCOPE is undefined. `noBreakdown` names each in-scope entry once that
 * holds results in some unit without a file breakdown.
 * @param {{ readonly entries: readonly any[] }} summary
 * @param {readonly string[] | undefined} scope
 * @returns {{ items: ScopeItem[]; gaps: string[]; noBreakdown: string[] }}
 */
export function scopeOf(summary, scope) {
  const paths = scope ?? summary.entries.map((entry) => entry.path);
  const items = [];
  const gaps = [];
  const noBreakdown = [];
  for (const entry of summary.entries) {
    const root = entry.sourceRoot ?? entry.path;
    const whole = paths.some(
      (path) => isWithin(entry.path, path) || isWithin(root, path),
    );
    const inside = paths.filter((path) => isWithin(path, root));
    if (!whole && inside.length === 0) continue;
    if (entry.evidence.some((evidence) => evidence.files === undefined))
      noBreakdown.push(entry.path);
    for (const evidence of entry.evidence) {
      const held = unitScope(
        evidence,
        entry.path,
        whole ? undefined : inside,
        entry.evidence.length > 1,
      );
      items.push(...held.items);
      gaps.push(...held.gaps);
    }
  }
  for (const path of paths) {
    const covering = summary.entries.filter((entry) => {
      const root = entry.sourceRoot ?? entry.path;
      return (
        isWithin(entry.path, path) ||
        isWithin(root, path) ||
        isWithin(path, root)
      );
    });
    if (covering.length === 0)
      gaps.push(`${path}: no entry of this summary covers it`);
    else if (
      covering.every((entry) =>
        entry.evidence.every((evidence) => evidence.files !== undefined),
      ) &&
      !items.some((item) => isWithin(item.path, path) || item.entry === path)
    )
      gaps.push(`${path}: the summary holds no results under it`);
  }
  return { items, gaps, noBreakdown };
}

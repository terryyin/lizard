// The bounded text a lead reading prints (./ci-proof-leads.mjs), never the
// raw summary: the requested revision, the attempt read and how it relates
// to that revision, gaps, per-unit totals, then for each ranked unit
// (./ci-proof-ranking.mjs) its leads and the folders beyond them. Results,
// time, shares and means never cross units. Every list is capped and every
// path or reason shortened, so the text stays within LIMIT_BYTES whatever
// the summary holds.
import { unitNoun } from "./ci-proof-contract.mjs";

const LIMIT_BYTES = 16 * 1024;
const PATH_CHARACTERS = 96;
const REASON_CHARACTERS = 220;
const GAP_LINES = 12;
const CHANGED_LINES = 10;

const counts = new Intl.NumberFormat("en-US");
const tenths = new Intl.NumberFormat("en-US", {
  minimumFractionDigits: 1,
  maximumFractionDigits: 1,
});
const hundredths = new Intl.NumberFormat("en-US", {
  minimumFractionDigits: 2,
  maximumFractionDigits: 2,
});

const count = (value) => counts.format(value);
const seconds = (ms) => tenths.format(ms / 1000);
// Seconds per case over CASES timed cases; "-" with none.
const meanSeconds = (ms, cases) =>
  cases > 0 ? hundredths.format(ms / 1000 / cases) : "-";
const share = (ms, total) =>
  total > 0 ? `${tenths.format((100 * ms) / total)}%` : "-";
// TEXT cut at its end; a path cut in its middle, keeping both ends.
const clip = (text, max) =>
  text.length <= max ? text : `${text.slice(0, max - 1)}…`;
const elide = (path) =>
  path.length <= PATH_CHARACTERS
    ? path
    : `${path.slice(0, 32)}…${path.slice(path.length - (PATH_CHARACTERS - 33))}`;
const unitText = ({ unit }) => unitNoun(unit, 2);
const label = (name, text) => `${name.padEnd(14)} ${text}`;
const capped = (lines, limit, more) =>
  lines.length <= limit
    ? lines
    : [
        ...lines.slice(0, limit),
        `  … and ${count(lines.length - limit)} more ${more}`,
      ];

// ROWS under HEADER as aligned columns; NUMERIC columns align right, and a
// last column of text is left as it is.
function columns(header, rows, numeric) {
  const widths = header.map((title, index) =>
    Math.max(title.length, ...rows.map((row) => row[index].length)),
  );
  const cellOf = (cell, index) => {
    if (numeric.includes(index)) return cell.padStart(widths[index]);
    return index === header.length - 1 ? cell : cell.padEnd(widths[index]);
  };
  const line = (row) => `  ${row.map(cellOf).join("  ")}`.trimEnd();
  return [line(header), ...rows.map(line)];
}

// LINES as text within LIMIT_BYTES, cut at a line, and saying so, when they
// would not fit.
function bounded(lines) {
  const kept = [];
  const note = "… output cut at its byte limit";
  const reserved = Buffer.byteLength(note) + 1;
  let bytes = 0;
  for (const line of lines) {
    const size = Buffer.byteLength(line) + 1;
    if (bytes + size + reserved > LIMIT_BYTES) {
      kept.push(note);
      break;
    }
    kept.push(line);
    bytes += size;
  }
  return `${kept.join("\n")}\n`;
}

// An item's path as a lead shows it: a block of an entry says what it is,
// and results without a duration are counted beside it.
function itemPath(item) {
  const untimed = item.untimed > 0 ? ` (+${count(item.untimed)} untimed)` : "";
  const parts = (item.parts ?? []).slice(0, 6).join(", ");
  const kinds = {
    file: "",
    entry: " (entry total, no file breakdown)",
    parts: ` (parts ${parts}${item.parts?.length > 6 ? ", …" : ""} without file breakdown)`,
    unassigned: " (results not placed in a file)",
  };
  return `${elide(item.path)}${kinds[item.kind]}${untimed}`;
}

function totalsLines({ units, rankings }) {
  const rows = units.map((unit) => [
    unitText(unit),
    count(unit.entries),
    count(unit.paths),
    count(unit.results),
    seconds(unit.durationMs),
    count(unit.untimed),
  ]);
  const unranked = units.length - rankings.length;
  return [
    label(
      "Scope totals",
      "per unit; results, time, shares and means never cross units",
    ),
    ...columns(
      ["unit", "entries", "paths", "results", "time s", "untimed"],
      rows,
      [1, 2, 3, 4, 5],
    ),
    ...(unranked > 0
      ? [
          label(
            "Unranked",
            `${count(unranked)} ${unranked === 1 ? "unit" : "units"} without timed items`,
          ),
        ]
      : []),
  ];
}

// One ranked unit's section: its leads and the folders beyond them, shares
// of its own summed time.
function unitRankingLines(ranking) {
  const { leads, timedItems, folders, folderCount, totalMs } = ranking;
  const name = unitText(ranking);
  const results = { case: "cases", file: "files" }[ranking.unit];
  const ranked = "ranked by summed CI time";
  const leadRows = leads.map((item, index) => [
    String(index + 1),
    seconds(item.durationMs),
    share(item.durationMs, totalMs),
    count(item.results),
    meanSeconds(item.durationMs, item.results - item.untimed),
    itemPath(item),
  ]);
  const folderRows = folders.map((folder) => [
    seconds(folder.durationMs),
    share(folder.durationMs, totalMs),
    count(folder.paths),
    count(folder.results),
    meanSeconds(folder.durationMs, folder.timedResults),
    elide(folder.folder),
  ]);
  return [
    label(
      "Leads",
      `${name}: ${
        leads.length < timedItems
          ? `${count(leads.length)} of ${count(timedItems)} timed items, ${ranked}`
          : `all ${count(leads.length)} timed items, ${ranked}`
      }`,
    ),
    ...columns(
      ["#", "time s", "share", results, "mean s", "path"],
      leadRows,
      [0, 1, 2, 3, 4],
    ),
    label(
      "Folders",
      `${name}: ${
        folders.length === 0
          ? "none beyond the leads"
          : `${count(folders.length)} of ${count(folderCount)} folders beyond the leads, ${ranked}`
      }`,
    ),
    ...(folderRows.length === 0
      ? []
      : columns(
          ["time s", "share", "paths", results, "mean s", "folder"],
          folderRows,
          [0, 1, 2, 3, 4],
        )),
  ];
}

function attemptLines({ attempt, compatibility }) {
  if (!attempt) return [];
  const changed = (compatibility?.changed ?? []).map(
    ({ status, path }) => `  ${status.padEnd(2)} ${elide(path)}`,
  );
  return [
    label(
      "Attempt",
      `${attempt.identity} (${attempt.outcome}) at ${attempt.revision}`,
    ),
    ...(compatibility
      ? [
          label("Compatibility", clip(compatibility.text, REASON_CHARACTERS)),
          ...capped(changed, CHANGED_LINES, "changed paths"),
        ]
      : []),
  ];
}

/**
 * What one lead reading found, as the bounded text it prints. `attempt`
 * names the attempt read, its revision and how it ended; `compatibility`
 * relates it to the requested revision; each gap is one line; `ranking` is
 * absent, with `verdict` saying why, when nothing ranked.
 * @param {{
 *   readonly repository: string;
 *   readonly requested: { readonly spec: string; readonly revision: string };
 *   readonly source: string;
 *   readonly attempt?: { identity: string; revision: string; outcome: string };
 *   readonly compatibility?: {
 *     readonly text: string;
 *     readonly changed: readonly { status: string; path: string }[];
 *   };
 *   readonly gaps: readonly string[];
 *   readonly ranking?: import("./ci-proof-ranking.mjs").Ranking;
 *   readonly verdict?: string;
 * }} report
 * @returns {string}
 */
export function leadsTable(report) {
  const { requested, ranking, gaps } = report;
  const gapLines = gaps.map((gap) => `  - ${clip(gap, REASON_CHARACTERS)}`);
  const noLeads = ranking
    ? "no in-scope result recorded a duration"
    : clip(report.verdict ?? "nothing ranked", REASON_CHARACTERS);
  return bounded([
    `CI proof leads for ${clip(report.repository, 100)}`,
    label("Requested", `${clip(requested.spec, 60)} = ${requested.revision}`),
    label("Source", clip(report.source, REASON_CHARACTERS)),
    ...attemptLines(report),
    label("Gaps", gaps.length > 0 ? count(gaps.length) : "none"),
    ...capped(gapLines, GAP_LINES, "gaps"),
    ...(ranking ? totalsLines(ranking) : []),
    ...(ranking?.rankings.length > 0
      ? ranking.rankings.flatMap(unitRankingLines)
      : [label("Leads", `none: ${noLeads}`)]),
  ]);
}

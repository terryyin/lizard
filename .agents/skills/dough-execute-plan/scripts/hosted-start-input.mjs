// The one hosted start input: what a launcher supplies and every installed
// start command consumes, naming the published revision, the story and the
// launch that a cloud session starts from. Holds its fields, the launcher's
// builder with the flag's spelling, and the commands' reader. Pure, so the
// dashboard shares it.

export const hostedStartFlag = "--hosted-start";
const hostedStartVersion = 1;

/**
 * @typedef {{ repository: string, target: string, revision: string, identity: string, workflow: "refinement" | "execution", launch: string }} HostedStartFacts
 * @typedef {HostedStartFacts & { version: number }} HostedStartInput
 * @typedef {{ field: string, error: string }} HostedStartProblem
 */

const line = /^[^\p{Cc}]*\S[^\p{Cc}]*$/u;
/** @type {Record<string, { valid: (value: unknown) => boolean, expected: string }>} */
const fields = {
  version: {
    valid: (value) => value === hostedStartVersion,
    expected: `the number ${hostedStartVersion}`,
  },
  repository: {
    valid: matching(/^[\w.-]+\/[\w.-]+$/),
    expected: 'the GitHub repository as "owner/name"',
  },
  target: { valid: matching(line), expected: "the target branch name" },
  revision: {
    valid: matching(/^[0-9a-f]{40}$/),
    expected: "the full 40-character lowercase commit SHA",
  },
  identity: { valid: matching(line), expected: "the story identity" },
  workflow: {
    valid: (value) => value === "refinement" || value === "execution",
    expected: '"refinement" or "execution"',
  },
  launch: {
    valid: matching(/^[\w][\w.:-]*$/),
    expected: "the launch identity, without spaces",
  },
};

/** @param {RegExp} pattern @returns {(value: unknown) => boolean} */
function matching(pattern) {
  return (value) => typeof value === "string" && pattern.test(value);
}

/**
 * Each missing, invalid or unknown field of a candidate input.
 * @param {unknown} candidate
 * @returns {HostedStartProblem[]}
 */
function inputProblems(candidate) {
  if (
    candidate === null ||
    typeof candidate !== "object" ||
    Array.isArray(candidate)
  )
    return [{ field: hostedStartFlag, error: "must be a JSON object" }];
  const given = new Map(Object.entries(candidate));
  const problems = [];
  for (const [field, { valid, expected }] of Object.entries(fields)) {
    if (!given.has(field))
      problems.push({ field, error: `missing; expected ${expected}` });
    else if (!valid(given.get(field)))
      problems.push({ field, error: `invalid; expected ${expected}` });
  }
  for (const field of given.keys())
    if (!Object.hasOwn(fields, field))
      problems.push({ field, error: "unknown field" });
  return problems;
}

/** @param {readonly HostedStartProblem[]} problems */
export const describeProblems = (problems) =>
  problems.map(({ field, error }) => `${field}: ${error}`).join("; ");

/**
 * The flag's value as its input, or why it is unusable.
 * @param {string} value
 * @returns {{ input: HostedStartInput, problems: HostedStartProblem[] } | { input?: undefined, problems: HostedStartProblem[] }}
 */
export function parseHostedStart(value) {
  let input;
  try {
    input = JSON.parse(value);
  } catch {
    return { problems: [{ field: hostedStartFlag, error: "is not JSON" }] };
  }
  const problems = inputProblems(input);
  return problems.length > 0 ? { problems } : { input, problems };
}

/**
 * The argument a launcher hands a cloud session, `--hosted-start '<JSON>'`.
 * The JSON spells an apostrophe as its escape, so a shell reads the quoted
 * value unchanged whatever the fields hold. Throws for facts the start
 * commands would refuse.
 * @param {HostedStartFacts} facts
 * @returns {string}
 */
export function hostedStartArgument(facts) {
  const input = { version: hostedStartVersion, ...facts };
  const problems = inputProblems(input);
  if (problems.length > 0) throw new Error(describeProblems(problems));
  return `${hostedStartFlag} '${JSON.stringify(input).replaceAll("'", "\\u0027")}'`;
}

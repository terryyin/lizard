// How this tool says no. Every refusal is a BacklogError carrying the same
// promise — the file was left as it was — and every missing input is refused
// in the one shape below, so a caller reads the same kind of answer whichever
// operation they asked for.

export class BacklogError extends Error {
  // `disputed` holds the identities of the work two versions of a backlog
  // disagree about, for a caller that tells its reader in its own words.
  constructor(message, { disputed = [] } = {}) {
    super(message);
    this.name = "BacklogError";
    this.disputed = disputed;
  }

  // Every refusal carries the same promise: the file was left as it was.
  get refusal() {
    return `${this.message}\nThe backlog was not changed.`;
  }
}

// The one shape of a missing-input refusal. Each operation supplies the hint
// that suits it, because what to do about a missing value differs between
// writing a new entry and naming an entry the backlog already carries.
export function requireField(value, field, hint = "") {
  if (typeof value !== "string" || value.trim() === "") {
    throw new BacklogError(`Missing ${field}: supply --${field}.${hint}`);
  }
}

// Agent name collections and assignment rotation shared by preparation and
// execution, independent of filesystem, Git, and Node APIs.

// Fixed rotation, in order. A prime count keeps the cycle even.
export const agentNames = Object.freeze([
  "Yui",
  "Akiho",
  "Yuma",
  "Sola",
  "Yua",
  "Ai",
  "Kirara",
  "Mana",
  "Tsubomi",
  "Yumi",
  "Julia",
  "Tsukasa",
  "Kaoru",
  "Nao",
  "Maria",
  "Mihiro",
  "Aino",
  "Rio",
  "Airi",
  "Shunka",
  "Eimi",
  "Hitomi",
  "Hibiki",
  "Maki",
  "Nana",
  "Honoka",
  "Anri",
  "Koharu",
  "Rina",
]);

// Agents named for the Odd-e nerds. A second collection beside the rotation;
// its names are recognized wherever an agent name is read.
export const nerdAgentNames = Object.freeze([
  "terry",
  "stanly",
  "bas",
  "viktor",
  "ziqing",
  "aki",
  "YeongSheng",
  "Jane",
  "chaifeng",
  "jackson",
  "juacompe",
  "DavidKo",
  "mrsn",
  "joseph",
  "steven",
  "yilv",
  "ebacky",
  "bastiaan",
  "ivan",
  "d.kanai",
  "jacked",
  "darren",
  "pyo",
  "dbs",
  "joey",
  "ruuf",
  "ealden",
  "mike.li",
  "philip",
  "yusuke",
]);

// Every collection, searched by lookups. `agentNames` stays the rotation.
export const agentCollections = Object.freeze([agentNames, nerdAgentNames]);
export const knownAgentNames = agentCollections.flat();

// The project setting file that selects the rotation, and what it may say.
export const agentSettingsPath = ".planning/open-dough.json";

// The rotation new assignments draw from, given the setting file's text
// (undefined when the file is absent): `{ ok: true, names }`, or
// `{ ok: false, error }` naming the file and the `nerds` key when the file is
// not JSON or `nerds` is anything but true.
export function agentRotationFor(settingsText) {
  if (settingsText === undefined) return { ok: true, names: agentNames };
  let settings;
  try {
    settings = JSON.parse(settingsText);
  } catch {
    return {
      ok: false,
      error: `${agentSettingsPath} is not readable JSON, so the "nerds" key cannot be read`,
    };
  }
  const nerds = settings?.nerds;
  if (nerds === undefined) return { ok: true, names: agentNames };
  if (nerds === true) return { ok: true, names: nerdAgentNames };
  return {
    ok: false,
    error: `${agentSettingsPath} key "nerds" must be true when set`,
  };
}

// The first name of `names` (the current rotation by default) after
// `mostRecent` (the profile most recently added on trunk, even if since
// released) that is not held, wrapping after the last to the first. When
// `mostRecent` is in no such list, or no profile was ever added, rotation
// starts at the first name. Undefined when all are held.
export function selectAgentName(mostRecent, held, names = agentNames) {
  const start = names.indexOf(mostRecent) + 1;
  for (let offset = 0; offset < names.length; offset += 1) {
    const name = names[(start + offset) % names.length];
    if (!held.includes(name)) return name;
  }
  return undefined;
}

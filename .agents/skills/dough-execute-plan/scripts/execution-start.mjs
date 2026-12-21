#!/usr/bin/env node
// Installed CLI for authorized queued startup, admission of accepted work
// that no backlog list holds yet, or preparation of one-shot work.
import { isDirectCliEntry } from "./ci-direct-entry.mjs";
import { draftAdmission } from "./execution-owned-admission.mjs";
import { startExecution } from "./execution-start-operation.mjs";
import { sessionPolicyToggles } from "./session-policy.mjs";

export { startExecution } from "./execution-start-operation.mjs";

function argumentsOf(argv) {
  if (argv[0] !== "start" && argv[0] !== "draft")
    throw new Error(
      "usage: execution-start.mjs start [--integration PATH] [--repository PATH] --workspace PATH --branch NAME [--identity ID] [--publisher-id ID] --mode trunk|story-branch|plan --remote NAME --target BRANCH [--push-authorized] --workspace-authorized [--admit --link HREF --title TEXT [--carry | --owned-draft JSON [--retry-admission true]] | --one-shot [--default-main] [--auto-land]] [--hosted-start JSON] [--plan PATH] [--host claude|codex|cursor] [--model TEXT] [--starting-revision SHA --candidate-sha SHA]\n       execution-start.mjs draft --repository PATH --remote NAME --target BRANCH --title TEXT --goal TEXT",
    );
  const result = {};
  for (let index = 1; index < argv.length; index += 1) {
    const flag = argv[index];
    const toggle = {
      "--push-authorized": "pushAuthorized",
      "--workspace-authorized": "workspaceAuthorized",
      "--admit": "admit",
      "--carry": "carry",
      ...sessionPolicyToggles,
    }[flag];
    if (toggle) {
      result[toggle] = true;
      continue;
    }
    if (!flag.startsWith("--") || index + 1 >= argv.length)
      throw new Error(`invalid argument ${flag}`);
    const key = flag
      .slice(2)
      .replace(/-[a-z]/g, (match) => match[1].toUpperCase());
    result[key] = argv[++index];
  }
  return result;
}

if (isDirectCliEntry(import.meta.url, process.argv[1])) {
  try {
    const args = argumentsOf(process.argv.slice(2));
    const result = await (process.argv[2] === "draft"
      ? draftAdmission(args)
      : startExecution(args));
    process.stdout.write(`${JSON.stringify(result)}\n`);
    if (!result.ok) process.exitCode = 1;
  } catch (error) {
    process.stderr.write(`${error.message}\n`);
    process.exitCode = 2;
  }
}

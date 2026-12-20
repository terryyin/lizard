---
id: SEED-093
status: active
scope: one story
---

# SEED-093 — Website availability

<a id="website-availability"></a>

### Restore access to the public Lizard analyzer

**Identity:** SEED-093#website-availability

**Goal** — Visitors to [lizard.ws](https://lizard.ws/) can load the analyzer
and run a sample. [Issue #856](https://github.com/terryyin/lizard/issues/856)
reported a service unavailable response. The December 15 review saw HTTP
503 on both hosts. On December 17 UTC, the bare domain timed out twice,
www returned 500 and lizardanalyzer.appspot.com returned the reported 503.

**Scope** — An authenticated maintainer should inspect the serving version,
traffic split, logs and billing in the lizardanalyzer project using
[website operations](../../docs/website-operations.md). This review had no
active gcloud account. The cause remains unknown. Establish the cause before
changing code, traffic or billing. Qualify a repository repair with
`lizard-process-pr --local-change` before landing.

**Key examples** — Follow the bare domain to the working site, verify HTTP
200 and the release guide's sample Python result, then check the App Engine
host separately. Record the serving version and public checks. Keep reporter
confirmation separate.

On 20 December 2026, 18:21 (Asia/Shanghai), `https://lizard.ws` did not answer
within 20 seconds and `https://www.lizard.ws` returned HTTP 500.

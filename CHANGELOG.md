# Revision history for assay

Before 1.0, a version promises nothing. Any release may change what
the programs accept, what they compute and what they write. By
convention, a release under which the same documents give different
bytes changes the second number, but nothing should be built on that.

What a document means is said by the names inside it
(`assay-algebra/v1`, `assay-dossier/v1`, `warden-policy/v1` and the
rest), which `assay version` and `warden version` print. 1.0 is where
the line will be drawn: what a version commits to will be written
down then, and kept from there.

A release is tagged `v` and the version below, and is built by
`.github/workflows/release.yml`.

## Unreleased

* A third program, `assaybot` (`signal`): a continuation policy
  applied to the Warden's ruling, and to the approvals people gave in
  a pull request's comments. It writes go on, stop or hold, and
  reaches nothing. Formats `assaybot-continuation-policy/v1` and
  `assaybot-signal/v1`, each with a schema in `schemas/`.
* The release archive holds `assaybot` beside the other two.
* `assay` and `warden` write what they wrote.

## 0.1.0.0 -- 2026-12-05

* First release: `assay` (`assess`, `select`, `explain`,
  `receipt create`) and `warden` (`decide`, `brief`), as statically
  linked programs for x86-64 Linux.
* Algebra `assay-algebra/v1`. Formats `assay-standard/v1`,
  `assay-report/v1`, `assay-receipt/v1`, `assay-dossier/v1`,
  `assay-selection/v1`, `assay-explanation/v1`, `warden-policy/v1`,
  `warden-decision/v1` and `warden-brief/v1`, each with a schema in
  `schemas/`.

## 0.1.0.1 -- 2026-12-05

* First release: `assaybot`

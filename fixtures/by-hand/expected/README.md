# What the programs write from the worked example

Every file here was written by `assay` or `warden` from the documents beside this directory (`../standard.json`, `../policy.json`, `../coil-*/`). The test suite compares each with what the programs write now, byte for byte, and checks each against its schema in `schemas/`. So these are safe to develop a reader against.

After a change that is meant to change a document, run `./regenerate`, read the diff, and commit it with the change. `regenerate` is also the record of how each file was made.

## Assay

| File | What it is |
|---|---|
| `dossiers/coil-A.json` to `coil-D.json` | `eligible`, substantively. A has an advisory rule fired (`heavy`); C has two |
| `dossiers/coil-E.json` | `reject`: a terminal rule fired. Two requirements are also undischarged |
| `dossiers/coil-F.json` | `reject` on an observation (`too-weak`) |
| `dossiers/coil-G.json` | `escalate`: the pull test was inconclusive, so an axis is incomplete |
| `dossiers/not-assessed.json` | `"outcome": "not_assessed"`: coil A's documents, asked about `coil-Z` |
| `selection.json` | `assay select` over the seven coils: a front of two (A and B), two dominated, two rejected, one unresolved |
| `explanation.json` | `assay explain` over the same seven |

## The Warden

Each directory under `rulings/` holds `decision.json` and `brief.json` for one question. The policy is P-1 (`../policy.json`) unless the directory has a `policy.json` of its own, which is P-1 with the one change named here.

| Directory | Subject, cohort | Policy | Ruling |
|---|---|---|---|
| `permitted` | B, alone | P-1 | `permitted` |
| `forbidden` | C, among the seven | P-1 | `forbidden`: A dominates it |
| `referred` | A against B, among the seven | P-1 | `referred` to the board and the head rigger |
| `referred-against-reference` | A against B, among the seven | a row refers a `mixed` comparison to the board | `referred`; the brief shows the comparison with the reference |
| `referred-possibly` | G, among the seven | a row refers to the rope-maker when the flag `frayed` fired | `referred` to the stores officer, `possibly` the rope-maker: no rule is called `frayed`, so that row is open |
| `referred-inputs-incomplete` | B, with a dossier that was not assessed | a row refers incomplete inputs to the clerk | `referred` to the clerk; the brief lists the unusable dossier |
| `out-of-scope` | A, among the seven | lists another standard | `out_of_scope` |
| `undetermined-no-row-applies` | B, alone | the permit row is removed | `undetermined`, `no_row_applies` |
| `undetermined-not-established` | A, among the seven | a row forbids when the flag `frayed` fired | `undetermined`, `not_established`: an open forbid row stops everything after it |
| `not-decided` | Z, among the seven | P-1 | `"outcome": "not_decided"`: no dossier is about the subject |
| `not-decided-policy-refused` | A, among the seven | row 1 has no conditions | `"outcome": "not_decided"`: the policy is refused at admission |

Between them the briefs show every kind of exhibit: `standing`, `eligibility`, `cohort`, `against_reference`, `flag`, `inputs` and `standard`.

# What the programs write from the worked example

Every file here was written by `assay`, `warden` or `assaybot` from the documents beside this directory (`../standard.json`, `../policy.json`, `../continuation.json`, `../coil-*/`, `../comments/`). The test suite compares each with what the programs write now, byte for byte, and checks each against its schema in `schemas/`. So these are safe to develop a reader against.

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

## Assaybot

Each directory under `signals/` holds `signal.json` for one of the questions above, asked again of the bot. The continuation policy is C-1 (`../continuation.json`) unless the directory has a `continuation.json` of its own, which is C-1 with the one change named here. Ines and Tomas answer for the board, Rosa is the head rigger, and Sam the stores officer.

`comments.json`, where there is one, is the list of comments handed in, in the shape GitHub gives it. `regenerate` writes it from `../comments/<name>.json`, putting the digest of the decision kept under `rulings/` where `@decision@` stands. So an approval here names a decision here.

| Directory | The ruling asked about | Comments | Signal |
|---|---|---|---|
| `go-on` | `permitted` | none | `go_on` |
| `stop` | `forbidden` | Rosa approves | `stop`; the approval is set aside, `nothing_to_release` |
| `hold` | `referred` | Ines approves, and five more that do not count | `hold`, for the head rigger. The five are set aside: `for_no_party`, `edited`, `not_a_command`, `for_another_decision`, `unattributed` |
| `released` | `referred` | Ines, Rosa and Tomas approve | `go_on`, where `then` is `hold`: every party answered |
| `hold-possibly` | `referred-possibly` | Sam approves | `hold`: the rope-maker is `possibly_referred`, and C-1 lists nobody for it |
| `hold-named` | `out-of-scope` | none | `hold`, for the board, which C-1 names for that ruling |
| `not-signalled` | `not-decided` | none | `"outcome": "not_signalled"`: the Warden made no decision |
| `not-signalled-policy-refused` | `referred` | none | `"outcome": "not_signalled"`: the hold on `undetermined` names nobody, and the continuation policy is refused at admission |

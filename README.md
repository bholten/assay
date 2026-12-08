# The Threnody Project

Code is cheap today. LLMs generate code faster than humans can review it.

And yet, we virtually never have total oracles that can categorically validate programs. We instead have an assortment of partial oracles that can contribute a decision, but often require a human to review.

tl;dr we are attempting to formalize assessment of contributions and to encode the heuristics to incorporate them or escalate to human review. We hope this is a mechanism to advance high-contribution velocity and prioritize human reviews.

The corollary to this, however, is that the assessment and decision heuristics are only as good as the probes, standards, and policies that you enact.

The project is divided into different tools along semantic boundaries.

| Tool | Reads | Writes | Answers |
|---|---|---|---|
| `assay` | a standard, the reports, a receipt | a dossier | What does the evidence establish about this subject? |
| `assay select`, `explain` | dossiers | a selection, an explanation | How do these subjects stand beside each other? |
| `warden` | a policy, dossiers | a decision, a brief | May this be done? If that is not for a machine to say, who should look, and at what? |
| `assaybot` | a continuation policy, what the Warden was given, a pull request's comments | a signal | Given that ruling, may this go on? If it waits for someone, for whom, and have they answered? |
| a collector (yours) | the subject | the reports and the receipt | Assay does not run anything. See [the collector](#assessing-this-repository). |

All three programs are pure functions of the documents they are handed. None runs a test, reads a clock, or fails a build.

## Evidence Collection

At this time, we deliberately **do not** provide a generic way of collecting evidence.

We **do** provide a generic interface, however: the report JSON format.

You can view this repository's own method (in the `.assay` directory) of using `make` and `jq` to transform output from `cabal test`, etc. to produce valid reports. 

For your own project, you will need to write your own probes and collection runner in order to generate such reports. Integration with `cargo`, `gradle`, whatever else -- beyond our scope, for now.

## Assay - Assessment as Code (AaC)

Assay assesses an opaque subject against an authored standard. It composes partial oracles ("probes") into an assessment that carries its evidence, and it keeps the gaps between the probes visible instead of papering over them.

The subject can be anything with a name: a commit sha, a build, a laboratory sample, a coil of rope with a label.

Assay essentially runs an assessment algebra over collected evidence and produces a

Nothing in Assay is specific to software.

### The three documents

| Document | Written by | Says |
|---|---|---|
| The **standard** | whoever answers for the rubric, in advance | which probes are required, who may answer each, which rules follow from what they find, and which measurements are axes to compare on |
| A **report** | a source: a test run, a scanner, an inspector | what one source found about one subject, for one probe. All of it is a claim |
| The **receipt** | the collector, who gathered the reports | which bytes it received (by SHA-256), for which subject, which probe each is for, and who answered |

Part of a standard, and one report. Example:

```json
{ "standard": "assay-standard/v1",
  "probes": [
    { "id": "tensile",  "requirement": "must_apply", "source": { "is": "lab:pull-frame" } },
    { "id": "weighing", "requirement": "must_apply", "source": { "is": "bench:balance" } } ],
  "rules": [
    { "id": "too-weak", "probe": "tensile",  "role": "terminal",
      "when": { "observation": "breaking.kn", "op": "lt", "value": 24 } },
    { "id": "heavy",    "probe": "weighing", "role": "advisory",
      "when": { "observation": "mass.g_per_m", "op": "gt", "value": 75 } } ],
  "axes": [
    { "id": "strength", "probe": "tensile",  "observation": "breaking.kn",  "direction": "maximize", "unit": "kN" },
    { "id": "mass",     "probe": "weighing", "observation": "mass.g_per_m", "direction": "minimize", "unit": "g/m" } ] }
```

```json
{ "report": "assay-report/v1", "probe": "tensile", "subject": "coil-A",
  "claim": "satisfied", "observations": { "breaking.kn": 34 }, "summary": "pulled to break" }
```

### What an assessment is: `(standard, receipt, reports) -> dossier`

```
standard, receipt, reports
   │  reconcile   which reports are admissible, and for which probe
   │  assess      findings, rules, axes, requirements
   ▼
dossier:  reject    a terminal rule fired
          escalate  something required was not established
          eligible  nothing required is missing and no terminal rule fired
```

- **A submitted report is not yet evidence.** It is admitted only if the receipt lists its bytes, it decodes whole, and its source is the one the standard asked for. A refusal is not a finding against the subject.
- **Assay never chooses between reports.** Two different admissible reports for one probe leave the probe in conflict, even if they agree.
- **Untrusted evidence never fires a rule.** A missing or inconclusive report leaves its rules *not evaluated*, which is different from *not fired*, and leaves the requirement undischarged.
- **`escalate` is not a failure and `eligible` is not "accept".** `escalate` says the evidence does not settle the matter. `eligible` says only that this standard has no objection.
- **Not assessed is a fourth thing.** If the standard or the receipt cannot be used there is no assessment at all, and the dossier says why.
- **A dossier is a pure function of the documents.** No clock, host or path goes into it, and it names every document by digest. Recomputing it and comparing bytes is how it is checked.

### select

`assay select` reads dossiers and describes how the subjects stand together: which are eligible, which no other dominates on the axes, and what is still owed before a choice could be made. It never ranks, scores, or weighs one axis against another. Its strongest statement is that nothing dominates a candidate. `assay explain` is the same selection with its reasons and the values behind them.

This is also how one change is compared with what it would replace: a cohort of two.

### Running it

```sh
cabal build all
cabal install exe:assay exe:warden exe:assaybot   # or: cabal run assay -- ...

cd fixtures/by-hand
assay assess --subject coil-A --standard standard.json \
    --receipt coil-A/receipt.json coil-A/reports/*.json > coil-A.json
# assay: coil-A: eligible

assay select  expected/dossiers/coil-?.json | jq .
assay explain expected/dossiers/coil-?.json | jq .
assay version
```

A collector writes a receipt for reports it has already gathered with `assay receipt create`. That command hashes the files and takes everything else from whoever runs it. It does not open a report.

**Exit status is about Assay, not about the subject**: 0 when an assessment was made, whatever it says; 1 when none could be made; 2 for wrong usage or an unreadable file. There is no flag that turns a classification into a failure. Stopping a pipeline is a decision, and decisions are the Warden's.

## Warden - Decisions as Code (DaC)

No amount of evidence turns into permission by itself. The step from "this is so" to "this may be done" needs a premise that somebody wrote down and answers for. The Warden makes that step, and only with such a premise: a **policy**.

A threshold goes where its meaning puts it. "Coverage is thin below 80%" is a statement about evidence and belongs in the standard. "A change with thin coverage needs a person to look" is a statement about what to do and belongs in the policy.

### A policy is a table of rows

The policy of the worked example, [`fixtures/by-hand/policy.json`](fixtures/by-hand/policy.json):

```json
{ "policy": "warden-policy/v1",
  "act": "buy this rope for the wall",
  "standards": [ { "sha256": "cc7ccc18bd4ce9494c2a328421217cdd882afe968e292a3d49bda5b5d783bab1" } ],
  "rows": [
    { "id": "1", "outcome": "forbid", "when": { "standing": ["rejected"] } },
    { "id": "2", "outcome": "refer", "to": "the stores officer", "when": { "standing": ["unresolved"] } },
    { "id": "3", "outcome": "forbid", "when": { "cohort": ["dominated"] } },
    { "id": "4", "outcome": "refer", "to": "the board", "when": { "cohort": ["on_front_with_others"] },
      "note": "Two ropes that nothing beats. Which matters more on this wall, strength or weight?" },
    { "id": "5", "outcome": "refer", "to": "the head rigger", "when": { "flags": { "heavy": ["fired"] } },
      "note": "Is the extra weight acceptable on the long pitches?" },
    { "id": "6", "outcome": "permit",
      "when": { "standing": ["eligible"], "eligibility": ["substantive"],
                "cohort": ["only_candidate", "alone_on_front"] } } ] }
```

A row asks questions about how one subject stands, each with the answers that satisfy it, and says what follows. There are six questions:

| Question | Asks |
|---|---|
| `standing` | eligible, rejected, unresolved, or one of the ways its dossiers do not settle that |
| `eligibility` | whether an eligible subject is so on evidence (`substantive`) or because nothing was required of it (`vacuous`) |
| `cohort` | its place among the other candidates: alone on the front, on it with others, dominated, and so on |
| `against_reference` | beside the one subject named with `--against`: ahead, level, mixed, behind, or not compared |
| `flags` | whether an advisory rule of the standard fired |
| `inputs` | whether every dossier handed in could be used |

The rules of reading are short:

- A condition is "the answer is one of these". There is no "not" and no "otherwise".
- A row applies when every condition holds, does not apply when any fails, and is otherwise **open**: it rests on an answer that is not established.
- Forbid rows are read first, then refer, then permit. The order rows are written in changes nothing.
- **Silence is never assent.** If no row applies, the ruling is `undetermined`, not permitted.
- A policy lists the standards it rules under by digest. A subject assessed under any other standard is `out_of_scope`. So editing a standard means re-pinning the policy, and a diff shows it.

Every comparative fact comes from Assay. The Warden compares no two numbers.

### A decision

```sh
cd fixtures/by-hand
warden decide --policy policy.json --subject coil-A --against coil-B expected/dossiers/coil-?.json | jq .
# warden: coil-A: referred to the board, the head rigger

warden brief  --policy policy.json --subject coil-A --against coil-B expected/dossiers/coil-?.json | jq .
```

| Ruling | Means |
|---|---|
| `permitted` | a permit row applies, and no forbid or refer row applies or is open |
| `forbidden` | a forbid row applies |
| `referred` | a refer row applies. `to` lists the parties confirmed; `possibly` lists those of refer rows that are open. The two are never merged |
| `out_of_scope` | the subject was assessed under a standard the policy does not list |
| `undetermined` | no row applies, or a row that could change the ruling is open |

If no decision could be made (the policy cannot be read, or no dossier is about the subject) the document says `"outcome": "not_decided"` and why. That is not a ruling.

A **brief** is the same decision with what to look at written out: the rows that made the ruling what it is, each with the policy author's note, and for every question those rows asked, the parts of the dossiers it was read off. It says where to look, never what to conclude.

**Exit status is about the Warden, not about the subject**: 0 when a decision was made, whatever its ruling; 1 when none was; 2 for wrong usage or an unreadable file. There is no gate command. What a ruling does to a pipeline is said by another authored document, which is Assaybot's.

## Assaybot - the gate's reasoning

A ruling is a statement on paper. Whatever acts on one needs a further premise that somebody wrote down and answers for: which rulings let the work go on, which stop it, and which hold it for someone. That is a **continuation policy**. The one of the worked example, [`fixtures/by-hand/continuation.json`](fixtures/by-hand/continuation.json):

```json
{ "continuation_policy": "assaybot-continuation-policy/v1",
  "rulings": {
    "permitted":    { "then": "go_on" },
    "forbidden":    { "then": "stop" },
    "referred":     { "then": "hold" },
    "out_of_scope": { "then": "hold", "for": ["the board"] },
    "undetermined": { "then": "hold", "for": ["the board"] } },
  "parties": {
    "the board":          ["ines", "tomas"],
    "the head rigger":    ["rosa"],
    "the stores officer": ["sam"] } }
```

All five rulings are written, and none has a default. A hold is for someone: on a referral, the parties the decision names, and on anything else the parties the policy names. `parties` says who may answer for each, by GitHub login.

A hold is answered in the pull request's comments, on a line of its own:

```
/assaybot approve <the SHA-256 of the decision>
```

The digest is written out whole, and it is what binds the approval to one decision. A new commit, another reference or a changed policy gives another decision, and the approval does not follow. An edited comment approves nothing, since its text is no longer known to be its author's. When every party a hold is for has an approval from someone listed for it, the hold is released.

```sh
cd fixtures/by-hand
assaybot signal --continuation continuation.json --policy policy.json \
    --subject coil-A --against coil-B \
    --comments expected/signals/hold/comments.json expected/dossiers/coil-?.json | jq .
# assaybot: coil-A: hold (referred; waiting for the head rigger)
```

`assaybot signal` takes what `warden decide` takes and makes the decision again, so a signal never rests on a decision file that was edited or has gone stale. The **signal** says `go_on`, `stop` or `hold`, who a hold is for and who has answered, and what each command in the comments came to: counted, or set aside and why.
 
Assaybot is specific to GitHub in one respect, the comments it reads. It reaches nothing: it sets no status and blocks no merge. A workflow that fetches the comments and turns the signal into a commit status is the other half of a gate, and is not built yet.

**Exit status is about Assaybot, not about the subject**: 0 when a signal was given, whatever it says; 1 when none was; 2 for wrong usage or an unreadable file. No signal is not a hold, and nothing should go on because of it.

## Status

Early, and used on itself. The formats are `v1` and are not yet promised stable. Not built, on purpose: probes that consult an agent, signatures or attestation on receipts, approvals and other context in the Warden, and any way of acting on a ruling or a signal.

MIT licensed.

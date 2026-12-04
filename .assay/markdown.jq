# A ruling as a page of Markdown, for a person: a pull request, or a
# CI run's summary. It adds nothing and decides nothing. Every line is
# read off a document: the Warden's brief, the dossiers it ruled on,
# and the reports those dossiers admitted. No two values are compared
# here: where one stands against another is the brief's word.
#
#   warden brief ... | jq -r -n -f .assay/markdown.jq /dev/stdin DOSSIER... REPORT...
#
# The documents may come in any order: each says what it is.

def words: tostring | gsub("_"; " ");
def cell:  tostring | gsub("\\|"; "\\|") | gsub("\n"; " ");
def code:  "`\(.)`";
def list:  map(tostring) | join(", ");

[inputs] as $all
| ($all | map(select(type == "object" and has("brief")))   | first) as $brief
| ($all | map(select(type == "object" and has("dossier")))) as $dossiers
| ($all | map(select(type == "object" and has("report"))))  as $reports

# What the subject of a dossier is to this ruling.
| def role:
    if   . == $brief.subject   then "Subject"
    elif . == $brief.reference then "Reference"
    else "Beside them" end;

# An answer in the case: given, not arising, or not established.
def answer:
  if   has("answer")       then .answer | words
  elif .arises == false    then "does not arise"
  else "not established (\(.not_established | words))" end;

def condition:
  "\(if .question == "flag" then "flag \(.flag | code)" else .question | words end)"
  + " is one of \(.one_of | map(words) | list): **\(.result | words)**";

def row:
  "- **\(.id | code)** \(.outcome)s"
  + (if .to then " to \(.to)" else "" end)
  + ", and \(if .state == "applies" then "applies" else "is \(.state | words)" end)."
  + (.asked | map("\n  - " + condition) | add // "")
  + (if .note then "\n\n  > \(.note)\n" else "" end);

# What a source said in the report a dossier admitted for a probe.
# The report's subject and probe are its own claims, but an admitted
# report was checked against the receipt on both.
def said($subject):
  . as $probe
  | if $probe.evidence.status != "admitted" then
      "\($probe.evidence.status | words)\(if $probe.evidence.note then ": \($probe.evidence.note)" else "" end)"
    else
      ($reports | map(select(.subject == $subject and .probe == $probe.id)) | first | .summary) // ""
    end;

def measured: if .result == "measured" then "\(.value)\(if .unit then " \(.unit)" else "" end)" else .result | words end;

def evidence:
  . as $dossier
  | "#### \(.subject | role) \(.subject | code): "
    + (if .outcome != "assessed" then "not assessed"
       else "\(.classification)\(if .eligibility then " (\(.eligibility))" else "" end)" end),
    "",
    (if .outcome != "assessed" then "```json", (.obstacles | tojson), "```" else
      "| Probe | Finding | Claim | What the source said |",
      "| --- | --- | --- | --- |",
      (.probes[] | "| \(.id | code) | \(.finding | words) | \(.claim // "" | words) | \(said($dossier.subject) | cell) |"),
      "",
      ([ .rules[] | select(.outcome != "not_fired") ] as $rules
       | if $rules == [] then "No rule fired, and every rule was evaluated."
         else $rules | group_by(.outcome)[]
              | "- Rules **\(.[0].outcome | words)**: " + (map("\(.id | code) (\(.role))") | join(", "))
         end),
      ([ .requirements[] | select(.status != "discharged") ] as $owed
       | if $owed == [] then empty
         else "", "Still owed: " + ($owed | map("\(.probe | code) (\(.reasons | map(.reason | words) | list))") | join("; ")) + "." end),
      (if (.inventory | [ .refused, .extraneous, .unreceived ] | add) == [] then empty
       else "", "Reports set aside:", "", "```json", (.inventory | tojson), "```" end)
    end),
    "";

if $brief == null then "No brief was given, so there is nothing to show."
elif $brief.outcome != "decided" then
  "## No decision was made",
  "",
  "Subject \($brief.subject | code). The Warden could not rule:",
  "",
  "```json", ($brief.obstacles | tojson), "```"
else
  # The ruling.
  "## "
  + ( if   $brief.ruling == "referred" then "Referred to \($brief.to | list)"
      else $brief.ruling | words | (.[0:1] | ascii_upcase) + .[1:] end )
  + ": \($brief.act)",
  "",
  "| | |",
  "| --- | --- |",
  "| Subject | \($brief.subject | code) |",
  (if $brief.reference then "| Reference | \($brief.reference | code) |" else "| Reference | none |" end),
  "",
  (if ($brief.possibly // []) != [] then
     "Possibly also referred, on an answer that is not established: "
     + ($brief.possibly | map("\(.to) (row \(.row | code))") | join("; ")) + ".", ""
   else empty end),
  (if   $brief.cause == "no_row_applies"  then "No row of the policy applies to this case, and silence is not assent.", ""
   elif $brief.cause == "not_established" then "A row that could change the ruling rests on an answer that is not established: \($brief.open | map(code) | list).", ""
   else empty end),
  (if $brief.ruling == "out_of_scope" then
     "The subject was assessed under a standard this policy does not list, so no row was examined.", ""
   else empty end),

  # The rows that made it.
  (if $brief.rows != [] then "### The rows that made this ruling", "", ($brief.rows[] | row), "" else empty end),

  # How the subject stands.
  (if $brief.case | has("standing") then
     "### How the subject stands",
     "",
     "| Question | Answer |",
     "| --- | --- |",
     "| standing | \($brief.case.standing | answer) |",
     "| eligibility | \($brief.case.eligibility | answer) |",
     "| place in the cohort | \($brief.case.cohort | answer) |",
     ( $brief.case.against_reference
       | "| against the reference | \(answer)"
         + (if .axes   then " on \(.axes | list)" else "" end)
         + (if .reason then ": \(.reason | words)" else "" end) + " |" ),
     ( $brief.case.flags // {} | to_entries[] | "| flag \(.key | code) | \(.value | answer) |" ),
     "| inputs | \($brief.case.inputs | answer) |",
     ""
   else empty end),

  # The axes, side by side. Which way a difference counts, and what
  # it comes to, is said above and not worked out here.
  ( [ $dossiers[] | select(.outcome == "assessed" and (.axes | length) > 0) ]
    | sort_by(.subject | if . == $brief.subject then 0 elif . == $brief.reference then 1 else 2 end)
    | if . == [] then empty else
        . as $with
        | "### The axes",
          "",
          "| Axis | " + ($with | map("\(.subject | role)<br>\(.subject[0:16] | code)") | join(" | ")) + " |",
          "| --- |" + ($with | map(" --- |") | add),
          ( [ $with[].axes[].id ] | unique[] as $axis
            | "| \($axis | code) | "
              + ($with | map(.axes | map(select(.id == $axis)) | first | if . then measured else "not an axis here" end) | join(" | "))
              + " |" ),
          ""
      end ),

  # The evidence, subject first.
  "### The evidence",
  "",
  ( $dossiers
    | sort_by(.subject | if . == $brief.subject then 0 elif . == $brief.reference then 1 else 2 end)
    | .[] | evidence ),

  # What all of this was read from.
  "<details><summary>Documents</summary>",
  "",
  "- policy \($brief.policy.sha256 | code)",
  ($brief.case.standards[] | "- standard \(.sha256 | code)"),
  ($brief.dossiers[] | "- dossier \(.sha256 | code)"),
  "",
  "</details>"
end

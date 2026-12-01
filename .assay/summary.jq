# A dossier in a dozen lines, for a person. It adds nothing and
# decides nothing: every line is read off the dossier.
#   jq -r -f .assay/summary.jq DOSSIER
def pad(n): tostring | . + (" " * (n - length));

"subject         \(.subject)",
"classification  \(.classification // "not assessed")\(if .eligibility then " (\(.eligibility))" else "" end)",
"",
(.probes // [] | .[]
  | "probe  \(.id | pad(10)) \(.finding | pad(20)) \(.claim // (.evidence.status | select(. != "admitted")) // "")\(if .evidence.note then ": \(.evidence.note)" else "" end)"),
(.rules // [] | .[] | select(.outcome != "not_fired")
  | "rule   \(.id | pad(20)) \(.role | pad(9)) \(.outcome)"),
(.axes // [] | .[]
  | "axis   \(.id | pad(14)) \(if .result == "measured" then "\(.value) \(.unit // "")" else .result end)"),
(.requirements // [] | .[] | select(.status != "discharged")
  | "owed   \(.probe | pad(10)) \(.status)"),
(.inventory.refused // [] | .[] | "refused     \(tojson)"),
(.obstacles // [] | .[] | "obstacle    \(tojson)")

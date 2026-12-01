# A decision in a few lines, for a person. It adds nothing and decides
# nothing: every line is read off the decision. The full document is
#   warden decide ... | jq .
#   jq -f .assay/ruling.jq DECISION
if .outcome != "decided" then . else
  { act, subject }
  + (if .reference then { reference } else {} end)
  + { ruling }
  + (if .to then { to } else {} end)
  + (if (.possibly // []) != [] then { possibly } else {} end)
  + (if .cause then { cause } else {} end)
  + (if .open then { open } else {} end)
  + { case: (.case | del(.standards)),
      rows: [ .rows[] | select(.state != "does_not_apply") | { id, outcome, state } ] }
end

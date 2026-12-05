# What an assessment would take, for `make worklist`: the Makefile's own
# words for the subject, the kit, what the subject is compared with
# and the kit's probes, and one line of input, "SUBJECT PROBE", for
# each report that is not there yet. It lays these out and decides
# nothing.
{ subject: $subject,
  kit: $kit,
  against: ($against | split(" ")),
  probes: ($probes | split(" ")),
  owed: [inputs | split(" ") | { subject: .[0], probe: .[1] }] }

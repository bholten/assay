# The collector for this repository: it runs the probes, gathers
# their reports, writes the receipt, and asks Assay for a dossier.
# Assay does none of the running.
#
#   make -f .assay/Makefile             assess the commit checked out
#   make -f .assay/Makefile selection   describe it as a cohort of one
#   make -f .assay/Makefile selection AGAINST=<commit>...
#                                       ...or beside commits assessed earlier
#   make -f .assay/Makefile explain [AGAINST=...]
#   make -f .assay/Makefile decision [AGAINST=<commit>...]
#                                       rule on it under policy.json; the
#                                       first commit named is the reference
#   make -f .assay/Makefile brief [AGAINST=...]
#                                       the same, with what to look at
#   make -f .assay/Makefile clean       forget every run and build cache
#
# Everything for one subject lives in .assay/runs/<subject>/. A new
# commit is a new, empty directory, so no report can go stale: a
# report is only ever beside the subject it was written about.
#
# ASSAY is the program that makes the assessment. It should be one you
# already trust, installed from a commit you have accepted, and not
# one built from the commit under assessment.
#
# WARDEN is the program that rules on the assessment, on the same
# terms. It changes nothing: `decision` prints a ruling, and whatever
# acts on it reads it from there. The policy and the standard are read
# from this tree, so a change that edits them is judged by its own
# rubric. A changed standard shows (its digest changes, the reference
# is no longer comparable, and the policy refers the change to a
# person). A changed policy does not: when that matters, pass
# POLICY=/a/copy/the/change/cannot/edit.
#
# Whoever runs this is the collector. The receipt says the reports
# came from the probe scripts on that party's word alone.

ASSAY     ?= assay
WARDEN    ?= warden
COLLECTOR ?= make:local
AGAINST   ?=
PROBES    := tests build layering coverage

HERE := $(patsubst %/,%,$(dir $(abspath $(lastword $(MAKEFILE_LIST)))))
ROOT := $(abspath $(HERE)/..)

.PHONY: dossier selection explain decision brief clean
dossier:

clean:
	rm -rf $(HERE)/runs $(HERE)/cache

ifneq ($(MAKECMDGOALS),clean)

SUBJECT := $(shell cd $(ROOT) && .assay/subject)
ifeq ($(SUBJECT),)
$(error no subject, so nothing to assess)
endif
ifeq ($(shell command -v $(ASSAY)),)
$(error cannot find '$(ASSAY)'; install one you trust, or pass ASSAY=/path/to/assay)
endif

RUN     := $(HERE)/runs/$(SUBJECT)
REPORTS := $(PROBES:%=$(RUN)/reports/%.json)
COHORT  := $(RUN)/dossier.json $(AGAINST:%=$(HERE)/runs/%/dossier.json)

POLICY    ?= $(HERE)/policy.json
REFERENCE := $(firstword $(AGAINST))
QUESTION  := --policy $(POLICY) --subject $(SUBJECT) $(if $(REFERENCE),--against $(REFERENCE))

dossier: $(RUN)/dossier.json
	@jq -r -f $(HERE)/summary.jq $<

selection: $(COHORT)
	@$(ASSAY) select $(COHORT) | jq .

explain: $(COHORT)
	@$(ASSAY) explain $(COHORT) | jq .

decision: $(COHORT)
	@command -v $(WARDEN) > /dev/null \
	  || { echo "assay: cannot find '$(WARDEN)'; install one you trust, or pass WARDEN=/path/to/warden" >&2; exit 2; }
	@$(WARDEN) decide $(QUESTION) $(COHORT) | jq -f $(HERE)/ruling.jq

brief: $(COHORT)
	@command -v $(WARDEN) > /dev/null \
	  || { echo "assay: cannot find '$(WARDEN)'; install one you trust, or pass WARDEN=/path/to/warden" >&2; exit 2; }
	@$(WARDEN) brief $(QUESTION) $(COHORT) | jq .

$(RUN)/reports $(RUN)/logs:
	@mkdir -p $@

# One report per probe. A probe script exits 0 when it wrote a report,
# whatever the report claims, and non-zero only when it could not
# write one. That failure is not fatal here (the leading `-`): the
# probe is left without a report, and the receipt says so.
$(RUN)/reports/%.json: $(HERE)/probes/% $(HERE)/report | $(RUN)/reports $(RUN)/logs
	@echo "probe: $*" >&2
	@rm -f $@ $@.tmp
	-@cd $(ROOT) && .assay/probes/$* $(SUBJECT) $@.tmp > $(RUN)/logs/$*.log 2>&1 \
	  && mv $@.tmp $@

# The receipt binds each report, by the digest of its bytes, to the
# probe it is for. It is refused if the tree moved while the probes
# ran: the reports would then name a subject nobody examined.
$(RUN)/receipt.json: $(REPORTS)
	@test "$$(cd $(ROOT) && .assay/subject)" = "$(SUBJECT)" \
	  || { echo "assay: the tree changed while the probes ran; no receipt written" >&2; exit 1; }
	@set --; \
	for probe in $(PROBES); do \
	  report=$(RUN)/reports/$$probe.json; \
	  if [ -f "$$report" ]; then \
	    set -- "$$@" --from "script:$$probe" "$$probe=$$report"; \
	  else \
	    set -- "$$@" --note "$$probe=the probe wrote no report (logs/$$probe.log)"; \
	  fi; \
	done; \
	$(ASSAY) receipt create --collector "$(COLLECTOR)" --subject "$(SUBJECT)" \
	  --output $@ "$$@"

$(RUN)/dossier.json: $(HERE)/standard.json $(RUN)/receipt.json
	@set --; \
	for report in $(RUN)/reports/*.json; do \
	  [ -f "$$report" ] && set -- "$$@" "$$report"; \
	done; \
	$(ASSAY) assess --subject "$(SUBJECT)" --standard $(HERE)/standard.json \
	  --receipt $(RUN)/receipt.json --output $@ "$$@"

# An earlier commit's dossier is made by checking that commit out and
# running this there. It cannot be made from here.
$(HERE)/runs/%/dossier.json:
	@echo "assay: no dossier for $*; check that commit out and assess it first" >&2; exit 1

endif

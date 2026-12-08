# The collector for this repository: it runs the probes, gathers
# their reports, writes the receipt, and asks Assay for a dossier.
# Assay does none of the running.
#
#   make -f .assay/Makefile             assess what is in the working
#                                       tree, committed or not
#   make -f .assay/Makefile selection   describe it beside the commit
#                                       it is compared with
#   make -f .assay/Makefile explain     the same, with reasons
#   make -f .assay/Makefile decision    rule on it under policy.json
#   make -f .assay/Makefile brief       the same, with what to look at
#   make -f .assay/Makefile signal      say whether it may go on, under
#                                       continuation.json (see below)
#   make -f .assay/Makefile markdown    the ruling, the brief and the
#                                       evidence as a page for a person:
#                                       ... markdown >> "$$GITHUB_STEP_SUMMARY"
#   make -f .assay/Makefile retry PROBE=<id>
#                                       ask a probe again that said
#                                       nothing about the subject
#   make -f .assay/Makefile probe PROBE=<id>
#                                       run that one probe and nothing
#                                       else, and print its report
#   make -f .assay/Makefile worklist    say what an assessment would
#                                       take, and run nothing (see below)
#   make -f .assay/Makefile take FROM=<directory>
#                                       take reports another run made
#                                       about what the subject is
#                                       compared with (see below)
#   make -f .assay/Makefile pin         make policy.json list standard.json
#                                       as it now stands (see `pin`)
#   make -f .assay/Makefile clean       forget every run, kit and build
#
#   SUBJECT=<revision>      assess that commit instead; it need not be
#                           checked out
#   GATHERED=yes            run no probe: the reports are the ones
#                           already in .assay/runs/, and a probe with
#                           none there is left without
#   AGAINST=<revision>...   compare with these; the first is the
#                           reference. AGAINST= compares with nothing.
#                           Left out, the reference is where the
#                           subject left BASE (main).
#
# What is assessed is a subject laid out on the bench, and never the
# working tree itself: see `subject` for what a subject is and `bench`
# for the laying out. So work not committed can be assessed as it
# stands, a commit can be assessed without checking it out, and
# nothing edited while the probes run can reach them.
#
# Every subject in one comparison is assessed with one kit: the
# standard and the probes of the subject asked about (see `kit`). A
# reference that has no dossier under that kit is assessed there and
# then. So a change to the standard or to a probe does not leave the
# change with nothing to be compared with: the reference is asked
# the new question too, and a regression still shows.
#
# Everything for one subject under one kit lives in
# .assay/runs/<subject>/<kit>/. No report can go stale: it is only
# ever beside the subject it was written about and the kit it was
# written with.
#
# ASSAY is the program that makes the assessment. It should be one you
# already trust, installed from a commit you have accepted, and not
# one built from the commit under assessment.
#
# WARDEN is the program that rules on the assessment, on the same
# terms. It changes nothing: `decision` prints a ruling, and whatever
# acts on it reads it from there. The standard comes from the kit, so
# a change that edits it is judged by its own rubric, and so is its
# reference. The policy is read from the working tree, so a change
# that edits the policy is judged by that too, and nothing shows it:
# when that matters, pass POLICY=/a/copy/the/change/cannot/edit.
#
# ASSAYBOT is the program that says whether what was ruled on may go
# on, on the same terms again. It reaches nothing either: `signal`
# prints go_on, stop or hold, and who a hold is for. CONTINUATION is
# the continuation policy, read from the working tree like the
# policy, and to be passed in the same way when the change edits it.
# COMMENTS names a file holding GitHub's list of the pull request's
# comments, where a hold is answered; left out, nobody has answered.
#
# Whoever runs this is the collector. The receipt says the reports
# came from the probe scripts on that party's word alone.
#
# The probes need not run in one place, or one after another. `probe`
# runs one; `worklist` lists them all, for the subject and for what it is
# compared with. So several machines can each take a probe, and a
# last one, handed their .assay/runs/, finds the reports there and
# only has the receipt to write and Assay to ask. Neither goal needs
# `assay` or `warden` where it runs.
#
# Nor need the reference be asked every time. What a subject is
# compared with is nearly always a commit that was itself assessed
# when it was accepted, and with the same kit unless the change edits
# the kit. `take FROM=<directory>` lays in the reports such a run
# kept, where FROM is its runs directory, and `worklist` then owes
# only the rest. See `take` for which reports it will have: only one
# that answered, with this kit, in an environment of the same name.
# ENVIRONMENT is that name, and whoever runs this chooses it (a
# machine's image and its toolchain, say). When it is set, each
# report is written with a note of it beside it, in made-in/, which
# is what lets a later run take the report. Left unset, nothing is
# noted and nothing can be taken.
#
# That last one should say GATHERED=yes. Without it a probe that left
# no report is run again here, which is right on one machine and
# wrong on the one that only gathers: there, a report that did not
# arrive is a fact for the receipt to note. It holds for every
# subject in the comparison.

ASSAY     ?= assay
WARDEN    ?= warden
ASSAYBOT  ?= assaybot
COLLECTOR ?= make:local
BASE      ?= main

HERE := $(patsubst %/,%,$(dir $(abspath $(lastword $(MAKEFILE_LIST)))))
ROOT := $(abspath $(HERE)/..)
RUNS := $(HERE)/runs
KITS := $(HERE)/cache/kits

# The bench: the working tree where subjects are laid out, and the
# builds the probes keep between runs. It is outside this repository
# on purpose (see `bench`), and one per checkout of it.
BENCH ?= $(or $(XDG_CACHE_HOME),$(HOME)/.cache)/assay/$(notdir $(ROOT))-$(firstword $(shell printf %s '$(ROOT)' | cksum))
ifeq ($(strip $(BENCH)),)
$(error BENCH is empty; it must name a directory outside this repository)
endif

.PHONY: dossier selection explain decision brief signal markdown retry probe worklist take pin clean FORCE
dossier:

# Both files are this working tree's: pinning is an edit to the
# change in hand, whatever POLICY a ruling is asked under.
pin:
	@$(HERE)/pin $(HERE)/policy.json $(HERE)/standard.json

clean:
	rm -rf $(RUNS) $(HERE)/cache
	-@git -C $(ROOT) worktree remove --force $(BENCH)/tree 2> /dev/null
	@git -C $(ROOT) worktree prune
	rm -rf $(BENCH)/cache
	-@rmdir $(BENCH)/lock $(BENCH) 2> /dev/null

ifeq ($(filter clean pin,$(MAKECMDGOALS)),)

# Running a probe, listing them and taking reports ask nothing of
# Assay.
ifneq ($(filter-out probe worklist take,$(or $(MAKECMDGOALS),dossier)),)
ifeq ($(shell command -v $(ASSAY)),)
$(error cannot find '$(ASSAY)'; install one you trust, or pass ASSAY=/path/to/assay)
endif
endif

# The subject: the working tree, or the revision asked for.
override SUBJECT := $(shell cd $(ROOT) && .assay/subject $(SUBJECT))
ifeq ($(SUBJECT),)
$(error no subject, so nothing to assess)
endif

# The kit is the subject's own, unless this is a reference being
# assessed on behalf of another subject. Then it is that subject's,
# said one of two ways: KIT names a kit already copied here, which is
# how this Makefile passes it down to itself; KIT_OF names the
# subject whose kit it is, for a machine that has no copy yet.
ifeq ($(origin KIT),undefined)
KIT := $(shell cd $(ROOT) && .assay/kit $(or $(KIT_OF),$(SUBJECT)) $(KITS))
endif
ifeq ($(KIT),)
$(error no kit, so nothing to assess $(SUBJECT) with)
endif

STANDARD := $(KITS)/$(KIT)/standard.json
PROBES   := $(notdir $(wildcard $(KITS)/$(KIT)/probes/*))
RUN      := $(RUNS)/$(SUBJECT)/$(KIT)
REPORTS  := $(PROBES:%=$(RUN)/reports/%.json)

# Gathered already: the receipt waits on the reports that are there,
# and so on no probe. It is written again every time, since what was
# gathered may be more than last time, or less.
ifneq ($(GATHERED),)
ifneq ($(filter probe retry,$(MAKECMDGOALS)),)
$(error GATHERED says no probe is to be run, and $(filter probe retry,$(MAKECMDGOALS)) runs one)
endif
REPORTS := $(filter $(REPORTS),$(wildcard $(RUN)/reports/*.json))
NO_REPORT := no report of it was gathered
else
NO_REPORT := the probe wrote no report (logs/$$probe.log)
endif

# What the subject is set beside. Only the goals that compare ask,
# and `worklist` and `take`, which are about what comparing takes.
ifneq ($(filter selection explain decision brief signal markdown worklist take,$(MAKECMDGOALS)),)
ifeq ($(origin AGAINST),undefined)
AGAINST := $(shell cd $(ROOT) && .assay/reference $(SUBJECT) $(BASE))
else
override AGAINST := $(foreach name,$(AGAINST),$(or \
  $(shell cd $(ROOT) && .assay/subject $(name)),\
  $(error cannot compare with '$(name)')))
endif
endif

COHORT    := $(RUN)/dossier.json $(AGAINST:%=$(RUNS)/%/$(KIT)/dossier.json)
POLICY    ?= $(HERE)/policy.json
CONTINUATION ?= $(HERE)/continuation.json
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

# The decision is made again by the bot, from the same policy and
# dossiers, and is named in the signal by its digest: the digest an
# approval has to name.
signal: $(COHORT)
	@command -v $(ASSAYBOT) > /dev/null \
	  || { echo "assay: cannot find '$(ASSAYBOT)'; install one you trust, or pass ASSAYBOT=/path/to/assaybot" >&2; exit 2; }
	@$(ASSAYBOT) signal --continuation $(CONTINUATION) $(QUESTION) \
	    $(if $(COMMENTS),--comments $(COMMENTS)) $(COHORT) | jq .

# The brief again, and beside it every dossier in the cohort and the
# reports each was made from, for markdown.jq to lay out.
#
# Under the page the collector adds a note of its own when the change
# touches what it is assessed with or by (INSTRUMENTS): the kit, this
# collector, the policy, the CI workflow. No document says so: a
# dossier names its standard and nothing else of these, and a reader
# of the page should know before trusting it.
INSTRUMENTS ?= .assay .github
markdown: $(COHORT)
	@command -v $(WARDEN) > /dev/null \
	  || { echo "assay: cannot find '$(WARDEN)'; install one you trust, or pass WARDEN=/path/to/warden" >&2; exit 2; }
	@set --; \
	for file in $(COHORT) $(COHORT:%/dossier.json=%/reports/*.json); do \
	  [ -f "$$file" ] && set -- "$$@" "$$file"; \
	done; \
	$(WARDEN) brief $(QUESTION) $(COHORT) | jq -r -n -f $(HERE)/markdown.jq /dev/stdin "$$@"
	@test -n "$(REFERENCE)" || exit 0; \
	changed=$$(cd $(ROOT) && git diff-tree -r --name-only \
	    "$(REFERENCE:tree-%=%)^{tree}" "$(SUBJECT:tree-%=%)^{tree}" -- $(INSTRUMENTS)) || exit 0; \
	if [ -n "$$changed" ]; then \
	  echo; \
	  echo "> **The collector notes: this change edits how it is assessed.**"; \
	  echo "> Between the reference and the subject these differ:"; \
	  echo ">"; \
	  echo "$$changed" | sed 's/.*/> - `&`/'; \
	  echo ">"; \
	  echo "> Both were assessed with the subject's standard and probes."; \
	fi

$(RUN)/reports $(RUN)/logs:
	@mkdir -p $@

# One report per probe. The probe is run on the bench, where the
# subject is laid out, with a directory of its own to build in. A
# probe script exits 0 when it wrote a report, whatever the report
# claims, and non-zero only when it could not write one. That failure
# is not fatal here: the probe is left without a report, and the
# receipt says so. A bench that could not be made to hold the subject
# is fatal (75): then nothing was examined, which is no finding.
#
# A probe that wrote no report is run again whenever this is. `retry`
# does the same for one that wrote `inconclusive`, or a report that
# cannot be read.
#
# Where it was made is noted beside it when ENVIRONMENT says: see
# `take`, which is what reads the note.
$(RUN)/reports/%.json: | $(RUN)/reports $(RUN)/logs
	@echo "probe: $* on $(SUBJECT)" >&2
	@rm -f $@ $@.tmp $(RUN)/made-in/$*
	@cd $(ROOT) && .assay/bench $(SUBJECT) $(BENCH) \
	    $(KITS)/$(KIT)/probes/$* $(SUBJECT) $@.tmp $(BENCH)/cache/$* \
	    > $(RUN)/logs/$*.log 2>&1; \
	status=$$?; \
	if [ $$status -eq 75 ]; then cat $(RUN)/logs/$*.log >&2; exit 1; fi; \
	if [ $$status -eq 0 ] && [ -f $@.tmp ]; then \
	  if [ -n "$$ENVIRONMENT" ]; then \
	    mkdir -p $(RUN)/made-in && printf '%s\n' "$$ENVIRONMENT" > $(RUN)/made-in/$*; \
	  fi; \
	  mv $@.tmp $@; \
	fi; \
	rm -f $@.tmp

# Asking again is for a probe that said nothing about the subject: a
# toolchain that fell over, a network that was down. A probe that
# answered (satisfied, violated, not applicable) is not asked again.
# The collector hands over what it was told, and asking until the
# answer changes would be choosing between reports, which Assay never
# does and a collector must not do for it.
retry:
	@test -n "$(PROBE)" || { echo "assay: say which probe: retry PROBE=<id>" >&2; exit 2; }
	@report=$(RUN)/reports/$(PROBE).json; \
	claim=$$(jq -r '.claim // empty' "$$report" 2> /dev/null); \
	case $$claim in \
	  ''|inconclusive) rm -f "$$report" ;; \
	  *) echo "assay: $(PROBE) answered ($$claim), and an answer is not asked for again" >&2; exit 1 ;; \
	esac
	@$(MAKE) --silent --no-print-directory -f $(HERE)/Makefile SUBJECT=$(SUBJECT) KIT=$(KIT) dossier

# One probe, and nothing after it: no receipt, no dossier. The report
# is printed as the probe wrote it. A probe that has answered is not
# run again, as everywhere here. The status follows the probe's own
# contract: 0 when there is a report, whatever it claims, and not 0
# when the probe could not write one.
#
# For a subject assessed on another's behalf (one `worklist` lists under
# `against`), pass SUBJECT=<rev> and KIT_OF=<the subject asked about>.
ifneq ($(filter probe,$(MAKECMDGOALS)),)
ifneq ($(words $(PROBE)),1)
$(error say which probe: probe PROBE=<id>. This kit has: $(PROBES))
endif
ifeq ($(filter $(PROBE),$(PROBES)),)
$(error this kit has no probe '$(PROBE)'. It has: $(PROBES))
endif
endif

probe: $(PROBE:%=$(RUN)/reports/%.json)
	@test -f $(RUN)/reports/$(PROBE).json \
	  || { echo "assay: $(PROBE) wrote no report about $(SUBJECT) (see $(RUN)/logs/$(PROBE).log)" >&2; exit 1; }
	@cat $(RUN)/reports/$(PROBE).json

# What an assessment of the subject would take, as one line of JSON,
# for whatever shares the work out (a CI matrix, say). Nothing is run.
#
#   subject, kit   as every goal here would name them
#   against        what the subject is compared with, the reference
#                  first; assessed with the same kit
#   probes         the kit's probes
#   owed           each subject and probe with no report yet: what
#                  `probe PROBE=... SUBJECT=... KIT_OF=<subject>` has
#                  still to be asked for. A probe that answered
#                  `inconclusive` is not owed: asking again is
#                  `retry`, on purpose
worklist:
	@for subject in $(SUBJECT) $(AGAINST); do \
	  for probe in $(PROBES); do \
	    [ -f $(RUNS)/$$subject/$(KIT)/reports/$$probe.json ] || echo "$$subject $$probe"; \
	  done; \
	done | jq -c -R -n -f $(HERE)/worklist.jq --arg subject '$(SUBJECT)' --arg kit '$(KIT)' \
	    --arg against '$(strip $(AGAINST))' --arg probes '$(strip $(PROBES))'

# Reports another run made, about what the subject is compared with
# and never about the subject itself: see `take`. FROM is that run's
# runs directory.
take:
	@test -n "$(FROM)" || { echo "assay: say where from: take FROM=<a runs directory>" >&2; exit 2; }
	@for subject in $(AGAINST); do \
	  $(HERE)/take "$(FROM)" $(RUNS) $$subject $(KIT) $(PROBES) || exit $$?; \
	done

# The receipt binds each report, by the digest of its bytes, to the
# probe it is for. A subject nothing was gathered about still gets
# one, with a note for every probe, and so has to be given somewhere
# to put it.
$(RUN)/receipt.json: $(REPORTS) $(if $(GATHERED),FORCE)
	@mkdir -p $(@D)
	@set --; \
	for probe in $(PROBES); do \
	  report=$(RUN)/reports/$$probe.json; \
	  if [ -f "$$report" ]; then \
	    set -- "$$@" --from "script:$$probe" "$$probe=$$report"; \
	  else \
	    set -- "$$@" --note "$$probe=$(NO_REPORT)"; \
	  fi; \
	done; \
	$(ASSAY) receipt create --collector "$(COLLECTOR)" --subject "$(SUBJECT)" \
	  --output $@ "$$@"

$(RUN)/dossier.json: $(STANDARD) $(RUN)/receipt.json
	@set --; \
	for report in $(RUN)/reports/*.json; do \
	  [ -f "$$report" ] && set -- "$$@" "$$report"; \
	done; \
	$(ASSAY) assess --subject "$(SUBJECT)" --standard $(STANDARD) \
	  --receipt $(RUN)/receipt.json --output $@ "$$@"

# Another subject's dossier under this kit is made by this Makefile,
# asked about that subject. It is asked every time, so that a probe
# that wrote no report is run again there as it would be here.
$(RUNS)/%/$(KIT)/dossier.json: FORCE
	@$(MAKE) --silent --no-print-directory -f $(HERE)/Makefile SUBJECT=$* KIT=$(KIT) $@

endif

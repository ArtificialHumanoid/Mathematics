.DEFAULT_GOAL := check
.NOTPARALLEL:
.PRECIOUS: .build/gourion25-case-%

GHC ?= ghc
PYTHON ?= python3
GHCFLAGS := -O2 -Wall -Wextra -rtsopts
BUILD := .build
SOURCES := CountChessDirect.hs CountChessPawnExclusions.hs CountChessGourionLanguage.hs
JOINT_SOURCES := $(SOURCES) CountChessJoint.hs
LIMIT := timeout 600s prlimit --as=2147483648 --
HALL_LIMIT := timeout 6900s prlimit --as=2147483648 --
PILOT_LIMIT := timeout 1100s prlimit --as=2147483648 --
SUBSET_LIMIT := timeout 2300s prlimit --as=2147483648 --
RTS := +RTS -M768m -RTS

.PHONY: check check-haskell check-python check-hall check-no-promotion comparison-artifacts verify-sources pilot-gourion26 pilot-gourion25 check-gourion26-safe collect-gourion25 check-gourion25-safe
.PHONY: pilot-gourion-symbolic count-gourion-all16 check-gourion-all16-safe check-gourion-language

check: check-current

.PHONY: check-current check-joint check-capture-recurrence reproduce regenerate-capture check-historical check-regenerated
check-current: verify-sources check-joint check-capture-recurrence check-gourion-language $(BUILD)/pawn-tests reproduce reproduce-square-colors
	$(LIMIT) $(BUILD)/pawn-tests $(RTS)
	$(LIMIT) $(PYTHON) -I -S -B verify_constraint_systems.py
	$(LIMIT) $(PYTHON) -S -B test_release.py
	sha256sum -c SOURCES.sha256

check-historical: check-haskell check-python check-no-promotion

$(BUILD)/joint: $(JOINT_SOURCES) Makefile
	mkdir -p $(BUILD)/joint-objects
	$(GHC) $(GHCFLAGS) -outputdir $(BUILD)/joint-objects -main-is CountChessJoint CountChessJoint.hs -o $@

$(BUILD)/joint-tests: $(JOINT_SOURCES) CountChessJointTest.hs Makefile
	mkdir -p $(BUILD)/joint-test-objects
	$(GHC) $(GHCFLAGS) -outputdir $(BUILD)/joint-test-objects -main-is CountChessJointTest CountChessJointTest.hs -o $@

check-joint: verify-sources $(BUILD)/joint-tests
	$(LIMIT) $(BUILD)/joint-tests $(RTS)
	sha256sum -c SOURCES.sha256

$(BUILD)/capture-recurrence-tests: $(JOINT_SOURCES) CountChessJointTest.hs Makefile
	mkdir -p $(BUILD)/recurrence-test-objects
	$(GHC) $(GHCFLAGS) -outputdir $(BUILD)/recurrence-test-objects -main-is CountChessJointTest.captureRecurrenceTests CountChessJointTest.hs -o $@

check-capture-recurrence: verify-sources $(BUILD)/capture-recurrence-tests
	$(LIMIT) $(BUILD)/capture-recurrence-tests $(RTS)
	sha256sum -c SOURCES.sha256

reproduce: verify-sources $(BUILD)/joint
	$(LIMIT) $(BUILD)/joint $(RTS)
	sha256sum -c SOURCES.sha256

$(BUILD)/capture: $(JOINT_SOURCES) Makefile
	mkdir -p $(BUILD)/capture-objects
	$(GHC) $(GHCFLAGS) -outputdir $(BUILD)/capture-objects -main-is CountChessJoint.regenerateCapture CountChessJoint.hs -o $@

regenerate-capture: verify-sources $(BUILD)/capture
	$(HALL_LIMIT) $(BUILD)/capture $(RTS) +RTS -T -s -RTS
	sha256sum -c SOURCES.sha256

.PHONY: pilot-square-colors regenerate-square-colors resume-square-colors reproduce-square-colors
$(BUILD)/square-color-pilot $(BUILD)/square-color-capture $(BUILD)/square-color-resume $(BUILD)/square-color-joint: $(JOINT_SOURCES) Makefile
	mkdir -p $(BUILD)/square-color-objects
	$(GHC) $(GHCFLAGS) -outputdir $(BUILD)/square-color-objects -main-is CountChessJoint.$(ENTRY) CountChessJoint.hs -o $@

$(BUILD)/square-color-pilot: ENTRY = pilotCaptureColors
$(BUILD)/square-color-capture: ENTRY = regenerateCaptureColors
$(BUILD)/square-color-resume: ENTRY = resumeCaptureColors
$(BUILD)/square-color-joint: ENTRY = mainSquareColors

pilot-square-colors: verify-sources $(BUILD)/square-color-pilot
	$(LIMIT) $(BUILD)/square-color-pilot $(RTS)
	sha256sum -c SOURCES.sha256

regenerate-square-colors: verify-sources $(BUILD)/square-color-capture
	$(HALL_LIMIT) $(BUILD)/square-color-capture $(RTS)
	sha256sum -c SOURCES.sha256

resume-square-colors: verify-sources $(BUILD)/square-color-resume
	$(HALL_LIMIT) $(BUILD)/square-color-resume $(RTS)
	sha256sum -c SOURCES.sha256

reproduce-square-colors: verify-sources $(BUILD)/square-color-joint
	$(LIMIT) $(BUILD)/square-color-joint $(RTS)
	sha256sum -c SOURCES.sha256

$(BUILD)/regenerated-tests: $(JOINT_SOURCES) Makefile
	mkdir -p $(BUILD)/regenerated-objects
	$(GHC) $(GHCFLAGS) -outputdir $(BUILD)/regenerated-objects -main-is CountChessJoint.checkRegeneratedOrigins CountChessJoint.hs -o $@

check-regenerated: verify-sources $(BUILD)/regenerated-tests
	$(LIMIT) $(BUILD)/regenerated-tests $(RTS)
	sha256sum -c SOURCES.sha256

verify-sources:
	sha256sum -c SOURCES.sha256

$(BUILD)/gourion-symbolic-pilot: $(SOURCES) Makefile
	mkdir -p $(BUILD)/symbolic-pilot-objects
	$(GHC) $(GHCFLAGS) -outputdir $(BUILD)/symbolic-pilot-objects -main-is CountChessDirect.runGourionSymbolicPilot CountChessDirect.hs -o $@

pilot-gourion-symbolic: verify-sources $(BUILD)/gourion-symbolic-pilot
	$(PILOT_LIMIT) $(BUILD)/gourion-symbolic-pilot $(RTS) +RTS -T -s -RTS > $(BUILD)/gourion-symbolic-pilot.log 2>&1
	sha256sum -c SOURCES.sha256

$(BUILD)/gourion-all16: $(SOURCES) Makefile
	mkdir -p $(BUILD)/all16-objects
	$(GHC) $(GHCFLAGS) -outputdir $(BUILD)/all16-objects -main-is CountChessDirect.runGourionAll16 CountChessDirect.hs -o $@

count-gourion-all16: verify-sources $(BUILD)/gourion-all16
	$(HALL_LIMIT) $(BUILD)/gourion-all16 $(RTS) +RTS -T -s -RTS > $(BUILD)/gourion-all16.log 2>&1
	sha256sum -c SOURCES.sha256

$(BUILD)/gourion-all16-safe: $(SOURCES) Makefile
	mkdir -p $(BUILD)/all16-safe-objects
	$(GHC) $(GHCFLAGS) -outputdir $(BUILD)/all16-safe-objects -main-is CountChessDirect.runGourionAll16SafeAudit CountChessDirect.hs -o $@

check-gourion-all16-safe: verify-sources $(BUILD)/gourion-all16-safe
	$(LIMIT) $(BUILD)/gourion-all16-safe $(RTS) +RTS -T -s -RTS > $(BUILD)/gourion-all16-safe.log 2>&1
	sha256sum -c SOURCES.sha256

$(BUILD)/direct: $(SOURCES) Makefile
	mkdir -p $(BUILD)/direct-objects
	$(GHC) $(GHCFLAGS) -outputdir $(BUILD)/direct-objects -main-is CountChessDirect CountChessDirect.hs -o $@

$(BUILD)/pawn-tests: CountChessPawnExclusions.hs CountChessPawnExclusionsTest.hs Makefile
	mkdir -p $(BUILD)/test-objects
	$(GHC) $(GHCFLAGS) -outputdir $(BUILD)/test-objects -main-is CountChessPawnExclusionsTest CountChessPawnExclusionsTest.hs -o $@

$(BUILD)/gourion-language-tests: CountChessGourionLanguage.hs CountChessGourionLanguageTest.hs Makefile
	mkdir -p $(BUILD)/language-test-objects
	$(GHC) $(GHCFLAGS) -Werror -outputdir $(BUILD)/language-test-objects -main-is CountChessGourionLanguageTest CountChessGourionLanguageTest.hs -o $@

check-gourion-language: verify-sources $(BUILD)/gourion-language-tests
	$(LIMIT) $(BUILD)/gourion-language-tests $(RTS)
	sha256sum -c SOURCES.sha256

$(BUILD)/hall-audit: $(SOURCES) Makefile
	mkdir -p $(BUILD)/hall-objects
	$(GHC) $(GHCFLAGS) -outputdir $(BUILD)/hall-objects -main-is CountChessDirect.runMcDonaghAudit CountChessDirect.hs -o $@

$(BUILD)/gourion26-pilot: $(SOURCES) Makefile
	mkdir -p $(BUILD)/pilot-objects
	$(GHC) $(GHCFLAGS) -outputdir $(BUILD)/pilot-objects -main-is CountChessDirect.runGourion26Pilot CountChessDirect.hs -o $@

pilot-gourion26: verify-sources $(BUILD)/gourion26-pilot
	$(PILOT_LIMIT) $(BUILD)/gourion26-pilot $(RTS) +RTS -T -s -RTS > $(BUILD)/gourion26-pilot.log 2>&1
	sha256sum -c SOURCES.sha256

$(BUILD)/gourion25-pilot: $(SOURCES) Makefile
	mkdir -p $(BUILD)/pilot25-objects
	$(GHC) $(GHCFLAGS) -outputdir $(BUILD)/pilot25-objects -main-is CountChessDirect.runGourion25Pilot CountChessDirect.hs -o $@

pilot-gourion25: verify-sources $(BUILD)/gourion25-pilot
	$(PILOT_LIMIT) $(BUILD)/gourion25-pilot $(RTS) +RTS -T -s -RTS > $(BUILD)/gourion25-pilot.log 2>&1
	sha256sum -c SOURCES.sha256

$(BUILD)/gourion25-case-%: $(SOURCES) Makefile
	mkdir -p $(BUILD)/case25-$*-objects
	$(GHC) $(GHCFLAGS) -outputdir $(BUILD)/case25-$*-objects -main-is CountChessDirect.runGourion25Case$* CountChessDirect.hs -o $@

case-gourion25-%: verify-sources $(BUILD)/gourion25-case-%
	$(PILOT_LIMIT) $(BUILD)/gourion25-case-$* $(RTS) +RTS -T -s -RTS > $(BUILD)/gourion25-case-$*.log 2>&1
	sha256sum -c SOURCES.sha256

$(BUILD)/gourion25-collector: $(SOURCES) Makefile
	mkdir -p $(BUILD)/collect25-objects
	$(GHC) $(GHCFLAGS) -outputdir $(BUILD)/collect25-objects -main-is CountChessDirect.runGourion25All16Audit CountChessDirect.hs -o $@

collect-gourion25: verify-sources $(BUILD)/gourion25-collector
	$(LIMIT) $(BUILD)/gourion25-collector $(RTS)
	sha256sum -c SOURCES.sha256

$(BUILD)/gourion25-safe: $(SOURCES) Makefile
	mkdir -p $(BUILD)/subset25-objects
	$(GHC) $(GHCFLAGS) -outputdir $(BUILD)/subset25-objects -main-is CountChessDirect.runGourion25SafeAudit CountChessDirect.hs -o $@

check-gourion25-safe: verify-sources $(BUILD)/gourion25-safe
	$(LIMIT) $(BUILD)/gourion25-safe $(RTS) +RTS -T -s -RTS > $(BUILD)/gourion25-safe.log 2>&1
	sha256sum -c SOURCES.sha256

$(BUILD)/gourion26-safe: $(SOURCES) Makefile
	mkdir -p $(BUILD)/subset-objects
	$(GHC) $(GHCFLAGS) -outputdir $(BUILD)/subset-objects -main-is CountChessDirect.runGourion26SafeAudit CountChessDirect.hs -o $@

check-gourion26-safe: verify-sources $(BUILD)/gourion26-safe
	$(SUBSET_LIMIT) $(BUILD)/gourion26-safe $(RTS) +RTS -T -s -RTS > $(BUILD)/gourion26-safe.log 2>&1
	sha256sum -c SOURCES.sha256

check-haskell: verify-sources $(BUILD)/direct $(BUILD)/pawn-tests $(BUILD)/gourion-language-tests
	$(LIMIT) $(BUILD)/direct $(RTS)
	$(LIMIT) $(BUILD)/pawn-tests $(RTS)
	$(LIMIT) $(BUILD)/gourion-language-tests $(RTS)
	sha256sum -c SOURCES.sha256

check-python: verify-sources
	$(LIMIT) env -u PYTHONPATH $(PYTHON) -S -B count_chess.py
	sha256sum -c SOURCES.sha256

check-hall: verify-sources $(BUILD)/hall-audit
	$(HALL_LIMIT) $(BUILD)/hall-audit $(RTS)
	sha256sum -c SOURCES.sha256

check-no-promotion: check-hall
	$(LIMIT) env -u PYTHONPATH $(PYTHON) -S -B -c 'import json; import count_chess as c; c.Test().no_visible_promotions_match_original_piece_polynomial(); c.Test().no_promotion_diagram_specialization(); print(json.dumps({"baseline": c.no_promotion_diagram_bound()}))' > $(BUILD)/no-promotion-python.json
	sha256sum -c SOURCES.sha256

comparison-artifacts: verify-sources
	mkdir -p $(BUILD)
	$(MAKE) check-no-promotion > $(BUILD)/comparison.log 2>&1

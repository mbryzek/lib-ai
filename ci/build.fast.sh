#!/usr/bin/env bash
#
# lib-ai's build (ISS-2173). READ devops/templates/ci/build.sh AND
# devops/docs/ci.md FIRST: the three load-bearing properties — landing this file
# IS the enrolment, `set -euo pipefail` is not style, and the fleet posts the
# `ci` context — are explained there and are unchanged here.
#
# WHAT A GREEN HERE VOUCHES FOR: this library's own sources compile under
# `-Werror` with the full `-Wunused` set and its own ScalaTest suite passes, at
# the commit it ran on: the build of `main` runs it after each merge, and a
# session runs it by hand on its branch before `dev agent pr ready`.
#
# WHAT IT DOES NOT VOUCH FOR, and this is the important half: THAT ANY CONSUMER
# STILL COMPILES. Nothing in the fleet builds `platform` or `acumen` against a
# lib PR's tree. A consumer resolves a RELEASED version from maven.bryzek.com, and
# a merge here is released only by the rollout platform creates from it
# (`dev rollout show`), not by this script. So a PR that
# retypes a client method is green here and breaks platform at the moment
# somebody bumps the pin. That break surfaces in the CONSUMER's own version-bump
# PR, verified by the consumer's own `ci`, which is where the rollout and
# `Agent::LibraryPin` already put it. Enrolling this repo narrows nothing about
# that and is not meant to.
#
# AND IT VOUCHES FOR NOTHING ABOUT api.anthropic.com. This repo is service-shaped
# — `app/`, `test/`, a `.api` config — but every one of its Claude tests
# runs against captured wire fixtures and a `TestClaudeClient`, with no network
# call and no credential. That is the property that makes it verifiable by an
# unattended job at all, and it means a green here says the client still parses
# the bodies Anthropic sent on the day they were captured, not that Anthropic
# still sends them.
#
# THE GENERATED CLIENT IS COMMITTED (`app/scala/com/bryzek/ai/generated`), so
# this build does NOT run `api` and needs no apibuilder credential. A spec change
# that was not regenerated is caught here as a compile error like any other, and
# `codegen-sync` is what notices drift on `main`.
#
# NO DATABASE BLOCK, and that is the whole difference from
# devops/templates/ci/build-scala.sh. That template exists for platform and
# acumen, which reach a Postgres through `CONF_DB_DEV_URL`; this suite opens no
# connection to anything. Copying the block would start a container, hold a host
# port from the range `dev db session` allocates out of, and depend on the
# DigitalOcean registry credential — three ways to go red that have nothing to do
# with the code under test, and the session-database port range is the single
# biggest producer of false red in the fleet (ISS-2178).
#
# FORMATTING IS REPORTED, NEVER ENFORCED (ISS-19427). A build fails only for a
# functional problem, and an unformatted file behaves exactly as its formatted
# copy does. `scalafmtOnCompile := true` formats `app/` and `test/`, and
# `dev ci step check-format` (the devops release's format check, which runs
# `dev fmt report`: the native scalafmt CLI over the sources AND `build.sbt`,
# which nothing else formats) prints every unformatted file and exits 0. The
# hygiene sweep runs it over `main` and fixes what it finds.
#
# `-Xmx4G` in `.jvmopts` — MEASURED, not copied (ISS-1171's method, run
# 2026-08-11). Cold checkout, `SBT_OPTS="-Xmx4G -Xss4M"`, process-tree RSS
# sampled with `/bin/ps -axo pid=,ppid=,rss=`: peak 1.7 GB across the whole tree
# INCLUDING the forked test JVM, exit 0, 113 tests passed. 4G is
# `Agent::Heap::MIN_GB` — the least any runner hands a build, so nothing below it
# is worth measuring. The file is here rather than omitted because an omission
# is indistinguishable from nobody having looked.
#
# THIS IS THE ONE LIB THAT FORKS ITS TEST JVM (`Test / fork := true`, from the
# Play plugin), and a forked JVM inherits none of `SBT_OPTS` — left unset its max
# heap is a QUARTER OF PHYSICAL RAM, which is 16G on the 64G laptop and 6G on the
# 24G mini. So the same suite would be allowed different memory on the two
# runners and the measurement above would be a fact about the machine rather than
# about the suite. `build.sbt` pins `Test / javaOptions += "-Xmx4g"` for that
# reason, exactly as platform and acumen do.
#
# TEST HEALTH READS THE NEXT TWO LINES (ISS-19887, design DES-18577 "Every repository
# with CI"). The first is where sbt leaves a JUnit report per suite, which is what the
# fleet writes the test ledger from: `TEST-<suite>.xml` is the build's run of a suite,
# `FIRST-<suite>.xml` the first run of one the build reran. The second says this build
# runs with the lists platform holds: whatever starts it fetches them first and exports
# the file as `CI_TEST_LISTS`. The runner half is devops templates/sbt-test-health/ci/test-health.sh,
# sourced from the devops release below and never copied, and scala-build-sbt's CiTestListsPlugin and
# CiTestRerunPlugin (project/plugins.sbt).
#
# ci-test-reports: target/test-reports/*.xml
# ci-test-lists: required
set -euo pipefail

echo "building ${CI_REPO:-?} @ ${CI_SHA:-?} (${CI_EVENT:-?}, clean=${CI_CLEAN_BUILD:-?})"

# ci-advisory: scripts/check-format
dev ci step check-format || echo "check-format: could not measure this tree — advisory, nothing fails on it"

# THE SUITE, WITH TEST HEALTH (ISS-19887). `ci_test_health_sbt` prints the `ci-lists:` line for
# the lists `CI_TEST_LISTS` names (exiting 75 on a file that is not one, or on `CI_SLOW_SPECS=1`
# with none), and `ciTest` runs every spec the lists leave in -- the slow ones alone under
# `CI_SLOW_SPECS=1` -- then reruns each spec that failed once, printing `ci-flake:` per spec that
# passed the second time and `ci-rerun: done`. A spec that fails twice fails the build.
ci_th=$(dev ci template sbt-test-health/ci/test-health.sh) || exit 75
source "$ci_th"
ci_test_health_sbt
ci_sbt_suite
# THE PROOF OF A QUARANTINE'S FIX (ISS-115750): when the lists hold `proof <spec>` lines, the
# template's `ci_sbt_proof` runs scala-build-sbt's `ciProof` and fails on a red proof or on one that
# never printed `ci-proof: passed`; otherwise it does nothing. It runs after a green suite, and
# `ci_sbt_suite` runs it itself after a suite red on specs that failed again, then returns the red
# (ISS-181544): a spec `main` broke says nothing about whether the quarantined spec's fix works.
ci_sbt_proof

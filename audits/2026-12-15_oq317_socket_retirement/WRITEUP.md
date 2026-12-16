# OQ-317: the two unpowered signatures are retired

**Executed:** 2026-12-15
**OQ:** OQ-317 (resolved here); OQ-303 arm (a), one predicate; GAP-08
**Verdict:** `natural_law_signature/1` and `coordination_scaffold_signature/1` are removed and `epistemic_access_check/2` is converted; no classification output changed on any corpus tested.
**Manifest:** before-engine `outputs/` manifests `2026-12-16T04:43:29Z` (testsets, n=299, 270 stories + 29 contradictions files); haiku n=960; kernel_v1 n=1106. Code: before = HEAD after the contradictions-file commit, after = this change.
**Fired:** live (the bound-`false` defect was live in the definition: wrong answer on 27,030 of 27,943 story files before, 0 after. The retirement half changed nothing, as expected.)

## The ruling

OQ-296 kept the two signatures on the promise that GAP-08 §7, an author-independent signal that something is
immovable, would power both. The promise had a date, 2026-11-17, with *retire* as the default. It was not
built. Operator, 2026-12-15: "retire OQ-317".

## What was removed

- Both detectors and every clause that called them or explained, scored or resolved their labels.
- Engine rows keyed on the two atoms in ten other modules, and diagnostic pattern P4.
- Four config thresholds with no other reader. `natural_law_collapse_min` and `natural_law_resistance_max`
  stay: `nl_certification_chain/1` reads them.
- `test_oq113_dead_natural_law.pl`, replaced by `test_oq317_retired_signatures.pl`.

## What was kept, and why

- `has_viable_alternatives/2`: `dirac_classification` reads it. Still constant `unknown`.
- `boltzmann_invariant_mountain/2`: Test 4 is now an explicit fail, the value it always returned. Dropping the
  test would have let `invariant` be certified on three tests of four.
- The routing sink's `detector` field, constant `nl_absent`, so the record shape is unchanged.
- The `natural_law` column in Python tools that read archived output.

## Evidence

| Check | Result | File |
|---|---|---|
| Either detector fires, old engine | 0 on all 38 corpora and archives | `census_before.txt` |
| Signature, purity and Boltzmann verdict per story, old vs new | identical hashes, 38 of 38 | `census_before.txt`, `census_after.txt` |
| Full `per_constraint` output, old vs new | identical: testsets 299, haiku 960, kernel_v1 1,106; a planted change is detected | `classification_diff.txt` |
| Engine test files, old vs new | identical results | `suites_before.txt`, `suites_after.txt` |
| New regression test | 4/4 on the new engine; on the old one 2 of 4 fail, as they should | `prolog/tests/test_oq317_retired_signatures.pl` |
| Bound `epistemic_access_check(C, false)` where access is sufficient | succeeded 27,030 times before, 0 after | `census_*.txt`, `access=` |

Scripts: `probe_census.pl` (one corpus per process), `classify_three.py`.

## Limits

- 27,943 counts files, not distinct stories: the archives hold several copies of the same 214-story set.
- Full output was compared on three corpora, the per-story probe on all 38.
- A corpus that authored `intent_viable_alternative/3` in a form the engine reads would have produced
  `coordination_scaffold` before and now reads `ambiguous`. Early archives contain that field, but not so the
  engine could use it. The regression test plants exactly this case.
- Several suites in `suites_*.txt` fail on both engines. Some need a load chain the common runner does not give
  them; they were compared, not diagnosed. Files showing "No tests to run" were not exercised.
- `test_cs_pattern_detection.pl` was already red (OQ-266). Three of its failing cases tested the retired labels
  and were removed.

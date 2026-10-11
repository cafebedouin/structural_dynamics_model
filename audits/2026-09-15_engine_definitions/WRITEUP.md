# Engine definitions — tests, then four flagged changes — WRITEUP

Pre-registration `PREREGISTRATION.md` frozen at `78afcfd99` before any test and before any edit.
Branch `engine-definitions-2026-09-15`, **not merged** (see §5: the pre-registered merge bar was
K1 = 0 and the result is K1 = 3 live / 2 sonnet, with the residual located and explained).
Harness: `harness/testb2.pl` (Test B with corpus + config overrides), `harness/census.pl`,
`harness/diff_outputs.py`. Raw: `t0_*`, `t1_*`, `t1b_*`, `t5_*`, `post_*.jsonl`;
`census_output.txt`; `sweep_summary.txt`; `diff_live.txt`; `diff_sonnet.txt`.
Corpus fingerprints held across every run: `testsets` md5 `9bd95a29d1e4`, `testsets_sonnet`
`c74b37bf8290`. Zero spend.

**Fired:** live — the pre-registered merge bar (K1 = 0) FAILED: the four changes cut K1 46 → 3 live and 261 → 2 sonnet, and the residual is located (explicit rope claim → FCR upstream of the guard), so "these definitions close the claim leak" does not hold as stated; T1–T6 themselves all held.

## 1. Tests, before any edit — every prediction held

| # | prediction | result |
|---|---|---|
| T1 | `piton_refinement_enabled=0` drops live K1 from 46 to route-3 (15) + route-4 (1) | **16 pairs over 4 constraints**; exactly the mountain-guard trio ×5 + procurement_inertia |
| T1b | `fcr_override_enabled=0` adds nothing | **identical to T1** |
| T2 | ≥ 20 of 29 piton candidates name a beneficiary | **29 of 29** (live); **251 of 252** (sonnet) |
| T3 | CI-rope stories above the rope ε ceiling > 0 | **1** live (procurement_inertia 0.68); **1** sonnet (0.52) |
| T4 | guard Arm 2 with and without the claim clause select equal sets | **12 = 12** live, **15 = 15** sonnet, symmetric difference empty on both |
| T5 | sonnet shows the same shape | baseline **K1 261 pairs over 241 of 1001 (24 %)**; ablated **11 over 3** |
| T6 | disappearance verdict skews mountain→`world_unchanged`, piton→`world_rearranges` | mountain-claimed live 9/19 `world_unchanged`, piton candidates **0/29**; sonnet 9/34 vs 2/252 |

Note on T1: my first ablated sweeps were byte-identical to baseline because an
`initialization(_, now)` directive ran before its predicate was defined and my grep hid the
warning. Caught by comparing file sizes; fixed (directive moved after the definition, overrides
now echoed to stderr, `override piton_refinement_enabled: 1 -> 0` in the log); re-run. Recorded
because the failure mode is the one this repo names: a null perturbation reported as a result.

## 2. Changes (all on the branch; each a declared flag, legacy behavior recoverable)

| | file | change | flag (default) |
|---|---|---|---|
| C1a | `prolog/config.pl` | piton refinement: overwrite → **route** | `piton_refinement_enabled` (1 → **0**) |
| C1b | `prolog/narrative_ontology.pl` `piton_candidate/1` | additionally requires **no `constraint_beneficiary/2`** fact | `piton_requires_no_beneficiary` (**1**) |
| C2 | `prolog/signature_detection.pl` `resolve_with_perspectival_check/4` | CI-rope → rope override **routes to the metric type when base ε > rope ceiling** | `ci_rope_override_requires_rope_eps` (**1**) |
| C3 | `prolog/signature_detection.pl` `only_mountain_classifications/1` | guard Arm 2 reads **`nl_metric_profile/1`** (the certification chain minus `constraint_claim(C, mountain)`) | `mountain_guard_reads_claim` (**0**) |
| C4 | `prompts/constraint_story_generation_prompt.md` (3 sites) | piton redefined around **QWERTY**: no beneficiary, known viable alternative, prohibitive switching cost; theater removed; superseded-mountain and undetermined-mountain cases stated | — (generation-side) |
| — | `prolog/config_schema.pl` | `param_spec` rows for the three new flags | — |

C5 (comment-layer mountain status from series drift + disappearance verdict) is **deferred**
even though T6 skews as predicted: it needs a report-surface consumer, and a producer with no
consumer is the wiring defect this repo already catalogues. Drafted as an OQ in §6.

## 3. Verification after the changes

**Test B (post_live / post_sonnet):** self-diff and restore 0 violations on 263 and 1001; OQ-122
control reproduces exactly; K3 = 0 on both; type-5 invariant on both.
**K1: 46 → 3 (live), 261 → 2 (sonnet).** K2 (signature follows the claim, allowed as commentary)
423 → 403 and 1505 → 1493.

**Per-constraint classification diff, `classify_corpus` pre vs post, same corpus fingerprints:**
- **live:** 15 of 291 changed, all at all four seats, **0 signature changes** — the diagnostics still
  ride. 14 are the FCR-piton set reverting to their metric type (piton → unknown 17 seat-cells,
  scaffold 16, tangled_rope 12, rope 11); the 15th is procurement_inertia rope → unknown (ε 0.68
  now routes; χ 0.93 sits in the band hole above 0.90).
- **sonnet:** **124 of 1001 changed (12.4 %)**, all at all four seats, **0 signature changes**. 123 are
  piton relabels reverting to the metric type (seat-cells: piton → unknown 169, rope 120, tangled_rope
  118, scaffold 82, snare 3); the 124th is the one CI-rope story above the ε ceiling (rope →
  tangled_rope). `diff_sonnet.txt`.

**The fourteen stories read in session vs. the post-change analytical type:** 12 of 14 match the
session's call table (`family`, `relational` tangled; `silence`, `bounded` snare; `mixed_sector`
unknown; `adjacency`, `domestic` seat-split rope/unknown; `genealogical` tangled; `refugee`
scaffold; CI trio rope). The two that do not are honest abstentions rather than wrong labels:
`evaluator_incentive_asymmetry` → unknown (the tangled-rope clause requires enforcement, which the
author set false) and `procurement_inertia` → unknown (band hole). Both were wrong labels before
(piton; rope).

**Suites:** `test_residual_signature_guard` 17/17, `test_residual_signature_inert` 12/12,
`test_contradiction_signatures` 12/12, `validation_suite` 0 failed / 0 errors, both before and
after. `module_boundary_check` GREEN. `scripts/gate.sh`: RED on four rows — `audit writeup`
(this dir lacked a WRITEUP until this file), and three pre-existing rows not touched by this
work: `ledger grammar` (four August plan-review runs with empty post-impl gaps),
`sunset` (OQ-375 review due 2026-09-10), `apparatus` (informational catch-rate). Reported, not fixed.

## 4. What the residual is

All five remaining K1 pairs are the same path: an **explicit rope claim** enters `appears_as_rope/2`
through its explicit-claim clause, which is *upstream* of the mountain guard (the guard only
protects the metric-profile clause), so FCR fires on a coupling-invariant rope; FCR outranks CI-rope
in the cascade and **routes to the metric type (scaffold)**, whereas CI-rope **overrides to rope**.
The type flip is therefore the CI-rope override and the metric type disagreeing, exposed by the
claim. Two ways to close it, both design rulings, neither taken here:
- route CI-rope always (K1 → 0 by construction; the trio's baseline becomes scaffold at all seats,
  which is wrong on the stories' own terms — nothing in them is temporary), or
- fix the metric scaffold clause: `scaffold_temporality_check/1` passes on **absence of
  enforcement** in place of a sunset (`drl_core.pl:293-296`), so a permanent, unenforced,
  low-extraction constraint reads as a scaffold. A scaffold needs a declared end.
The second is the definitional gap; the first is a symptom fix. Recommendation: the second.

## 5. Merge status

Not merged. The pre-registration set K1 = 0 as the bar and the run returned 3 / 2. The bar was
right to set and wrong to meet by widening scope: the residual is a scaffold-definition gap, not
a claim read, and closing it means changing `classify_from_metrics/6`, the single source of
truth, which the operator owns. Everything else the pre-registration required holds.

## 6. Drafted for the operator (no edits to `ISSUES.md` / `KNOWN_STATE.md` made here)

- **OQ (scaffold):** `scaffold_temporality_check/1` accepts no-enforcement as temporality;
  require `has_sunset_clause/1` (or a declared end in the interval) and re-run Test B expecting K1 = 0.
- **OQ (piton, engine side):** `classify_from_metrics/6`'s piton clause is theater-based; the
  operator's definition is beneficiary-free + prohibitive switching cost + known alternative.
  Re-found it on `piton_candidate/1` (now beneficiary-aware) plus `disappearance_verdict`, and
  demote theater to a diagnostic. T6 shows the verdict field discriminates in the right direction.
- **OQ (C5):** comment-layer `mountain_claim_status/2` — series drift over the interval (2 of 22
  live mountain claims are invariant; 20 move, 7 by > 0.15 ε) and the counterfactual state from
  `disappearance_verdict` — surfaced in the per-constraint entry, never in the type.
- **OQ (specimen):** re-author the QWERTY kernel under the C4 prompt on a free route and check
  that a piton reading appears; the archived kernel authored it as mountain / tangled / tangled /
  rope and never as piton.
- **KNOWN_STATE row (draft):** "[landed, branch] Engine definitions: piton refinement routes;
  piton_candidate beneficiary-aware; CI-rope override ε-gated; mountain guard claim-free; prompt
  piton = QWERTY. Live: 15/291 types change (14 piton relabels revert), 0 signatures change;
  K1 46 → 3. Files: config.pl, config_schema.pl, narrative_ontology.pl, signature_detection.pl,
  prompts/constraint_story_generation_prompt.md. Residual + merge bar: this WRITEUP §4–5."

## Not claimed
Nothing about the 16 other legs (live + sonnet only, per the pre-registration). Nothing about
`pipeline_output.json` (canonical, untouched; all outputs here are non-canonical names). The
prompt change has no witness until a story is generated under it.

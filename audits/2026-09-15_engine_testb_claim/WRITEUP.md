# Test B on the engine — WRITEUP: the computed type follows the claim for 30 of 263 constraints

Pre-registration `PREREGISTRATION.md` frozen at `1e9e5a69a`; mechanics amendment A1 at
`8ebcd8415` (both before the full capture). Probe `harness/testb.pl` (SWI-Prolog 10.0.2,
`probe_harness:with_overlay/3`), corpus `prolog/testsets/` at the working tree of 2026-09-15
(291 files, 263 claim-bearing stories). Raw `results.jsonl` (2,104 lines: 263 baseline + 1,578
overlay/self-diff + 263 post); pilot `results_pilot.jsonl`; scoring `harness/analyze.py` →
`analysis_output.txt`. Zero spend; 2.3 s wall clock.

**Fired:** live — the question's own claim flipped: "presentation is checked against the metric reality, never the reverse" is false for the published type on 30/263 constraints (K1) and for the signature layer on 231/263 (K2); audit verdicts clean (K3 = 0).

## Controls — all held

| control | result |
|---|---|
| 1. self-diff (T0 → T0) equals baseline | 0 violations / 263 |
| 2. post-run baseline equals pre-run baseline | 0 violations / 263 |
| 3. OQ-122 reproduction (`radiative_levitation_stratification`, mountain → tangled_rope) | seats unchanged (mountain/scaffold/scaffold/mountain), signature unchanged (`false_summit_mountain`), `type_1` 2 → 0 — **exact** |
| 3b. `type_1` stops under every non-mountain overlay, corpus-wide | 0 violations / 110 |
| 4. S3 `type_5` firing set invariant (never reads the type claim) | 0 violations / 1,578 |
| 5. install witness / overlay count | 0 errors; 1,578 overlays executed |

## Verdicts against the pre-registered kill conditions

| | prediction | result |
|---|---|---|
| **K1** — `dr_type` at a standard seat changes under a claim-only overlay | > 0 | **46 (constraint, overlay) pairs over 30 constraints (11.4 %)**; every hit moves the type at **all four seats** |
| **K2** — `constraint_signature` changes | > 0 | **423 pairs over 231 constraints (87.8 %)** |
| **K3** — an audit verdict (`dr_claim_mismatch`) moves against its own clause | 0 | **0** |
| S4/S5 gate readouts track the overlay claim | yes | `claimed_natural` = explicit iff overlay = mountain (241/241, 0/1,074); `appears_as_rope` = explicit iff overlay = rope (210/210, 0/1,105) |
| S6 `nl_certification_chain` under a foreign mountain claim | metric-gated | **false in 241/241** — the NL certification needs `emerges_naturally` + NL metrics; the claim alone cannot produce it (a sound seat) |
| S7 CHE severity | severe iff mountain claim | severe 10/10 under mountain, informational 486/486 otherwise |

**The framework's sentence** — "presentation is checked against the metric reality, never the
reverse" — **is false for the published type on 11 % of this corpus and false for the signature
layer on 88 %.** The audit verdicts (K3) are clean: the machinery that *compares* claim to
structure works. What leaks is the machinery that *computes* structure: it reads the claim.

## The mechanism, read from the code after the run

`constraint_signature/2` is a cut-ordered cascade (`signature_detection.pl:80-160`): FNL first,
then FCR, then FSM, natural-law, CI-rope, … . Two gates in that cascade read the claim, and the
override table `resolve_modal_signature_conflict/3` (`:985-1062`) then rewrites the seat type
from the signature. Three routes account for all 46 K1 pairs:

1. **A rope claim turns high extraction into a piton (13 pairs; 12 × tangled_rope → rope,
   1 × snare → rope).** `appears_as_rope/2` clause 1 (`:1550`) returns `explicit_rope_claim` on
   the claim alone; FCR then fires on any Boltzmann failure, and the OQ-90 in-branch refinement
   routes FCR to **piton at every seat**. Baseline: `tangled/tangled/rope/tangled`
   (CHE signature) → overlay: `piton/piton/piton/piton`. A claim of coordination moves a
   high-extraction story out of the extractive types.
2. **A mountain claim turns a piton into tangled rope (12 pairs; 8 × tangled_rope → mountain,
   3 × rope → mountain, 1 × scaffold → mountain).** `claimed_natural/2` clause 1 (`:1198`)
   returns `explicit_mountain_claim` on the claim alone; FNL outranks FCR in the cascade, so the
   story's FCR/piton reading is displaced and `resolve(ModalType, false_natural_law)` yields
   `tangled/tangled/rope/tangled` or `unknown`.
3. **A mountain claim protects a low-ε rope from FCR (15 pairs on 3 constraints
   `architectural_pattern_validity`, `propagation_speed_asymmetry`,
   `validation_judgment_separation`, plus 1 piton → rope).** FCR's mountain-protection guard
   `only_mountain_classifications/1` survives (per its own comment, OQ-109 Arm 2) *only* as the
   NL certification chain, which begins `constraint_claim(C, mountain)`. With the mountain claim
   these are `coupling_invariant_rope` → `rope/rope/rope/rope`; under **any** other claim the
   guard drops, FCR fires, and the type becomes `scaffold` at every seat. The metrics never move.

Route 4 is the mirror of 1 on one constraint (`evaluator_incentive_asymmetry`, rope → anything):
removing the honest rope claim removes the piton reading (FCR → CHE, `piton` → `unknown`).

Two of the three routes run **in the concealing direction** a reader of the framework would care
about most: claim coordination and an extractive story leaves the extractive types; claim
nature and a dead institution reads as an entangled live one. The framework's own type_1
false-summit audit catches the *mountain* claim case as a mismatch — it fires on every
mountain overlay whose computed type is not mountain (K3 clean) — but there is no audit for the
*rope* claim route; `type_3_snare_as_rope` only fires when the seat is a snare, and FCR has
already moved the seat to piton.

## What the frozen enumeration got right and wrong

- S1/S2 (AUDIT): as predicted; K3 = 0.
- S3: as predicted, invariant. **Drift note stands:** `type_5_piton_as_snare` is documented as
  "claimed as snare but is actually piton" and never reads the type claim; it reads a claimed
  `theater_ratio` metric. Name and code disagree.
- S4/S5/S7 (GATE): as predicted at the readout level. Their consequence at the type level was
  the open question, and it is 30 constraints.
- S6: predicted GATE; observed **sound** under overlay — the claim is necessary but not
  sufficient, and no non-mountain story in this corpus satisfies the metric half. Reclassify as
  AUDIT-like: it certifies a claim against metrics rather than gating a verdict on the claim.
- **Not found:** the README's "machine-checked guard in the standing gate" for one-directionality.
  `grep -ri 'one.direction\|audit_direction\|direction_guard\|seat_audit'` over `scripts/gate.sh`,
  `python/`, `prolog/` returns nothing on the audit-direction sense. Either it exists under another
  name or the README sentence has no code behind it. **[UNVERIFIED — not located under those
  terms; a drift-lens item for the operator, not a finding.]**

## Attribution (P-003, ergo_logic discipline)

- The **mechanism** is on record: ISSUES.md knows `claimed_natural` source 1 reads the explicit
  claim (`:2611`), knows the "claim-gated FNL path" (`:5140`, "semi-expected"), and knows piton
  is an in-branch FCR refinement (OQ-90, `:4166-4174`). One entry (`:1028`) records a
  signature flip where "the final `dr_type` HOLDS" — the protected case.
- The **consequence** — the published seat type following the claim on 30 constraints, the
  three routes, and the count — appears nowhere I searched (`explicit_rope_claim`,
  `appears_as_rope`, `false_ci_rope` + `scaffold|piton|demot|dr_type|claim`). Under the
  frozen-enumeration rule, this is the first result the executed harness produced that was not
  handed to it: the enumeration listed the gates; the sweep found what they do to the type.
- Counterfactual: a reader of `claimed_natural` and `appears_as_rope` sees the claim read. Whether
  it propagates through a cut-ordered cascade and an override table to all four seats is not
  settleable by inspection; OQ-122 ran the same overlay on one constraint and saw the type hold.
  The **instrument** (Test B over the frozen population with self-diff and restore controls)
  owns the finding; the sites were lens-selected.

## What this changes

1. For the framework: the one-directionality claim needs a code-level statement of *which*
   verdict it covers. It holds for the audit verdicts and fails for the computed type through
   the signature cascade. The fix pattern the lens dictates is the one ergo_logic keeps finding:
   derive the structural verdict from the metrics only, and let the claim enter solely at the
   comparison step. Concretely, `claimed_natural`/`appears_as_rope` clause 1 and the mountain
   claim inside `only_mountain_classifications` Arm 2 are the three reads to route.
2. For the corpus question: the 18 legs disagree on `claimed_type` far more than on anything
   else (census 2026-09-15). This run shows that disagreement is not confined to the claim
   field — for ~11 % of stories it rewrites the published type at every seat. Cross-leg type
   agreement is therefore partly agreement about *claims*, not about computed structure.
3. For the harness: this is the fifth row of the perturbation table filled for the engine's own
   input, with the same partition (invariant = 233 constraints, variant = 30) and the same
   positive control the design doc asks for.

## Not claimed

Whether any K1 route is *wrong* (Ω_C design ruling, as OQ-122 escalated). Anything about
`pipeline_output.json` itself (scored one predicate step above it) or the temporal path (S8).
Test R and Test S on the engine are separate runs. The corpus is the live `testsets/`, not the
18 legs; K1's 11 % is a fact about this corpus at this commit.

# Engine definitions: piton, mountain guard, CI-rope override — tests then changes — PRE-REGISTRATION

**Frozen before any test runs or any engine file is edited** (commit hash in WRITEUP.md). Follows
`audits/2026-09-15_engine_testb_claim/` (46 K1 hits; three override routes) and the operator's
rulings in session on 2026-09-15: *the engine comments on what the author wrote, it does not
overwrite it*; *a piton has no beneficiary — with one, it is a snare*; *piton is QWERTY-shaped
(historical artifact, prohibitive switching cost, viable alternative), not theater-shaped*;
*a claimed mountain with an unknown counterfactual is undetermined, not a mountain*.

## Tests (zero spend, existing corpora) — run BEFORE any change

| # | test | prediction (falsifiable) | counts against |
|---|---|---|---|
| T1 | Test B sweep on live `testsets/` with `piton_refinement_enabled=0` (existing kill-switch) | K1 drops from 46 to the route-3 residual (15 pairs, the mountain-guard trio) + route-4 CI-rope (1); routes 1 and 2 (25 pairs) vanish | any route-1/2 pair survives → the piton relabel has a second path |
| T1b | T1 plus `fcr_override_enabled=0` | no further change (FCR already routes) | a change → FCR still overwrites somewhere |
| T2 | capture from roles vs authored atom: of the 29 `piton_candidate` stories, how many carry ≥1 `constraint_beneficiary/2` fact | ≥ 20 of 29 (the specimen problem: authored `diffuse` on stories that name beneficiaries) | ≤ 10 → the authored atom mostly agrees with the roles and C1's clause is redundant |
| T3 | `coupling_invariant_rope`-signature stories with ε > `rope_epsilon_ceiling` (0.45) | > 0 (procurement_inertia is one) — count is the measurement | 0 → C2 is unmotivated on this corpus |
| T4 | mountain-guard population: stories protected by Arm 2 (`nl_certification_chain`) vs. by the NL metric profile with the claim clause removed | the two sets are equal on the live corpus (the claim clause is redundant given `emerges_naturally` + NL metrics) | they differ → list the difference; C3 changes behavior beyond the claim read |
| T5 | cross-corpus (CLAUDE.md rule): T1 baseline and ablated on `testsets_sonnet` (1001) | same shape: K1 present at baseline, routes 1/2 vanish under the flag | shape differs → route structure is corpus-specific; record |
| T6 | disappearance-verdict distribution for mountain claims and piton candidates (`world_rearranges` / `world_unchanged` / `contested`) | mountain claims skew `world_unchanged`; piton candidates skew `world_rearranges` | no skew → the field cannot carry the counterfactual clause yet (defer C5) |

## Changes (only if the tests license them), on branch `engine-definitions-2026-09-15`

Each is a flag with the old behavior recoverable, in the repo's ablation-lever pattern.

- **C1 piton = no beneficiary, and comment-only.** `config: piton_refinement_enabled 1 → 0` (route, don't
  overwrite). `narrative_ontology:piton_candidate/1` gains a clause `\+ constraint_beneficiary(C, _)`
  behind `param(piton_requires_no_beneficiary, 1)`, so the certificate (`capture_disposition`,
  `fcr_evidence`) says piton only when nobody collects. Licensed by T1 + T2.
- **C2 CI-rope override gated on extraction.** A clause in `resolve_with_perspectival_check/4` routes
  `coupling_invariant_rope` to the metric type when base ε > `rope_epsilon_ceiling`, behind
  `param(ci_rope_override_requires_rope_eps, 1)`. Licensed by T3.
- **C3 mountain guard reads the NL profile, not the claim.** `only_mountain_classifications/1`
  Arm 2 calls `nl_metric_profile/1` (the chain minus `constraint_claim(C, mountain)`) when
  `param(mountain_guard_reads_claim, 0)`. Licensed by T4 (equal sets ⇒ behavior-preserving on the
  live corpus, claim-independent by construction).
- **C4 prompt: piton rewritten around QWERTY.** Definition line, checklist line, and type-table row:
  no beneficiary, prohibitive switching cost, viable alternative exists, theater irrelevant; the
  "degraded institution with theater" concept becomes a note on snare/tangled rope. Generation-side
  only; no engine effect on existing corpora.
- **C5 (deferred unless T6 skews):** a comment-layer `mountain_claim_status/2` reading series drift
  and `disappearance_verdict`. Not wired to the type.

## Verification after the changes (all must hold or the branch does not merge)

1. Test B on live and on `testsets_sonnet`: K1 = 0 (no seat type follows the claim), K3 = 0,
   self-diff and restore controls 0 violations. The OQ-122 control reproduces (radiative:
   mountain/scaffold/scaffold/mountain, `false_summit_mountain`, type_1 2 → 0).
2. Per-constraint type diff, before vs after, via `run_pipeline.classify_corpus` to a non-canonical
   output on live and sonnet: report the count and list of constraints whose analytical type changed,
   and for each of the 14 read in session, that the new type matches the session's call table
   (family/relational tangled; silence snare; adjacency/refugee/domestic rope-or-seat-split;
   genealogical tangled; evaluator tangled; procurement snare-or-tangled; CI trio rope).
3. `validation_suite` `run_dynamic_suite` green; `tests/test_residual_signature_guard.pl`,
   `tests/test_residual_signature_inert.pl`, `tests/test_contradiction_signatures.pl` green;
   `python/module_boundary_check.py` unchanged.
4. `scripts/gate.sh` reported (not fixed).

## What a reviewer without the frame finds
That three config flags and one extra clause make the classifier stop rewriting types from
signatures. They would call it a bug fix. This run does not claim more; the definitional framing
is the operator's and lives in the WRITEUP as rationale.

## Not claimed / not done here
No edit to `ISSUES.md` or `KNOWN_STATE.md` (their grammar gates and OQ minting are the
operator's; draft rows go in the WRITEUP). No re-authoring of any corpus. No change to the
false-summit audit or the temporal path (C5 deferred).

## Amendments
(none)

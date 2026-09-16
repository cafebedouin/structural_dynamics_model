# Test B on the engine — mutate the claim, hold the reference — PRE-REGISTRATION

**Frozen before the probe runs** (commit hash in WRITEUP.md). Zero spend; in-session Prolog over
the live corpus `prolog/testsets/` (291 files, 263 claim-bearing stories). Instrument shape from
`~/bin/ergo_logic/lenses/anchor-soundness.md` (Test B: mutate the claim, hold the proof, require
the audit to react only as an audit should) and the frozen-enumeration discipline of
`~/bin/ergo_logic/audits/ergo-rust/2026-09-15_anchor_enum_blind/`. Probe mechanics from
`prolog/probe_harness.pl` (`with_overlay/3`, install-witnessed, restore-verified) as used by
`audits/2026-06-13_oq122_retype_discriminator/probe.pl`.

## The claim under test, what counts against it, what a reviewer without the frame finds

**Claim (the framework's own, README "Framework in Twenty Lines"):** *"The audit is
one-directional — presentation is checked against the metric reality, never the reverse."* In
code: the story-level `constraint_claim/2` is the presentation; the authored metrics and
beneficiary/victim facts are the metric reality. Under Test B — overlay a different claim, hold
every other fact — **no structural verdict should follow the claim**. Verdicts that *compare*
the claim to the computed structure (audit verdicts) should change exactly as the comparison
changes; verdicts that describe the structure (computed type, signature) should not change at
all.

**Counts against it:**
- **K1 — computed type follows the claim.** Any constraint whose `dr_type/3` at any standard
  seat changes under a claim-only overlay. The paper's sentence predicts zero. The code path
  (`dr_type` → `integrate_signature_with_modal` → `constraint_signature` → `claimed_natural` /
  `appears_as_rope` / `nl_certification_chain`, each of which reads the claim) predicts it can
  happen. **Prediction, stated so it can fail: K1 count > 0.** If K1 = 0 the code is cleaner than
  its own text suggests and that is the finding.
- **K2 — a structural signature follows the claim.** `constraint_signature/2` changes under a
  claim-only overlay. Predicted > 0 (the explicit-claim clauses of `claimed_natural` and
  `appears_as_rope` are the mechanism); the count and which signatures is the measurement.
- **K3 — an audit verdict moves the wrong way.** `dr_claim_mismatch/4` must fire iff (claim,
  computed) mismatch per its own clause; a case where it fires with claim == computed type, or
  fails to fire with claim ≠ computed at a seat its clause covers, is a defect in the audit.
- **VOID conditions:** the self-diff overlay (claim → same claim) produces any change; or the
  post-run baseline differs from the pre-run baseline (restore or cache failure).

**What a reviewer without the frame finds:** that predicates named `claimed_natural` and
`appears_as_rope` read the claim, which is what their names say. The non-obvious part is
whether that read propagates to the *computed type* — the number the framework publishes as
"metric reality". K1 is the only claim here that a reader of the code could not settle by
inspection, because the propagation goes through the signature-override table.

## The frozen enumeration — every verdict-path read of `constraint_claim/2`

Located by `grep -n 'constraint_claim(' prolog/*.pl` (37 files) and read for role. Classes:
**AUDIT** = compares claim to computed structure (sound direction by design; must track the
mismatch); **GATE** = the claim is a precondition for a structural verdict/label with the
reference held (the Test-B candidate class); **REPORT** = echoes/aggregates the claim;
**MEMBER** = existence check only (corpus membership). Predictions are per site.

| # | site | file:line | reads | class | prediction under claim-only overlay |
|---|---|---|---|---|---|
| S1 | `dr_claim_mismatch(_,_,type_1_false_summit,_)` | drl_core.pl:682,686 | claim = mountain ∧ dr_type ≠ mountain | AUDIT | fires iff overlay claim = mountain and computed ≠ mountain; severity `severe` iff computed = snare |
| S2 | `dr_claim_mismatch(_,_,type_3_snare_as_rope,_)` | drl_core.pl:701 | claim = rope ∧ is_snare | AUDIT | fires iff overlay claim = rope and seat is snare |
| S3 | `dr_claim_mismatch(_,_,type_5_piton_as_snare,_)` | drl_core.pl:709 | `constraint_claim(C, theater_ratio, TR)` — a claimed **metric**, not the type claim | AUDIT (misnamed) | **invariant** under type-claim overlay (it never reads the type). Recorded: name says "claimed as snare", code never checks claim = snare — a drift note |
| S4 | `claimed_natural/2` | signature_detection.pl:1198 | claim = mountain → `explicit_mountain_claim` (else profile match) | GATE | T flips to/from `explicit_mountain_claim` with the overlay; whether the *signature* then flips is K2 |
| S5 | `appears_as_rope/2` | signature_detection.pl:1550 | claim = rope → `explicit_rope_claim` | GATE | same shape, for rope |
| S6 | `nl_certification_chain/1` | signature_detection.pl:1620 | claim = mountain ∧ emerges_naturally ∧ NL metrics | GATE | true only under mountain overlay; feeds the FSM/FNL guard at :1612-1615 |
| S7 | `signature_diagnostic_severity(_, constructed_high_extraction, _)` | signature_detection.pl:1925 | claim = mountain → severe | GATE (severity) | severity flips severe↔informational with a mountain overlay for CHE-signature stories |
| S8 | `transformation_type(_, mountain, rope/snare, …, discovery)` | drl_composition.pl:270-275 | claim = mountain | GATE (temporal path) | not on the static vector; **not scored** (temporal path, see perturb_substrate.md §8) — listed for coverage |
| S9 | `write_per_constraint_entry` `claimed_type`; `tally_claimed_types`; `severity_by_type_rows` | json_report.pl:291, 2165, 2233 | echo / group-by | REPORT | follows the overlay by construction; not scored |
| S10 | `wasserstein_corpus_fracture`, `network_drifting_constraints`, `maxent_run` (+2) | measurement_layer:288, network_dynamics:205,233, maxent_classifier:745,807,970 | `constraint_claim(C,_)` existence | MEMBER | invariant (overlay keeps one claim fact per C) |

**Downstream verdict vector scored per constraint** (the predicates the JSON writer and the
diagnostics consume; scored one step above `pipeline_output.json`, which is a declared limit):
`dr_type/3` at the four `standard_context/1` seats; `constraint_signature/2`;
`claimed_natural/2`, `appears_as_rope/2`, `nl_certification_chain/1` (gate readouts);
the set of `dr_claim_mismatch/4` (type, severity) over standard seats;
`signature_diagnostic_severity/3` for the story's signature.

## Design

- **Population:** every `C` with a `constraint_claim(C, T0)` fact in the live corpus (263).
- **Overlays per C:** self-diff (`T0 → T0`, the null control) plus each of the five other types
  in {mountain, rope, tangled_rope, snare, scaffold, piton} \ {T0}. 263 × 6 = 1,578 overlays.
- **Mechanics:** `probe_harness:with_overlay([narrative_ontology:constraint_claim(C,T0)],
  [narrative_ontology:constraint_claim(C,T1)], score(C))`, caches cleared before each score
  (`cache_registry:clear_all_caches`, as in the OQ-122 probe). Baseline vector taken before any
  overlay and again after the last one.
- **Output:** one JSON line per (C, overlay) → `results.jsonl`; analyzer `harness/analyze.py`.

## Controls (all must hold or the run is VOID)

1. **Self-diff / null:** for every C, the `T0 → T0` overlay vector equals the baseline vector.
2. **Restore:** post-run baseline equals pre-run baseline for every C.
3. **Positive control (a claim-gated verdict must be flagged):** `radiative_levitation_stratification`
   (present in the live corpus) under mountain → tangled_rope must reproduce OQ-122: `dr_type`
   unchanged at all four seats, `constraint_signature` unchanged (`false_summit_mountain`),
   `type_1_false_summit` stops firing. Plus, corpus-wide: every mountain-claimed C for which
   `type_1` fires at baseline must have it stop under any non-mountain overlay (S1 by construction).
4. **Negative control (an invariant must stay invariant):** S3 `type_5` firing set must be
   identical across all overlays for every C (it does not read the type claim).
5. **Capability:** the harness's install witness must pass for every overlay (it throws otherwise);
   the count of overlays executed must equal 1,578.

## Readings, stated before the run

- **K1 > 0:** the computed type follows the claim for N constraints via M distinct signature
  transitions → the one-directionality sentence is false for that population; record N, the
  seats, and the signature mechanism. This is a **finding about the engine**, adjudicable
  against the paper's text; not a security finding.
- **K1 = 0 and K2 > 0:** signatures follow the claim but the type does not — the override table
  absorbs it. The sentence holds for the published type; the signature layer is claim-coupled.
- **K1 = 0 and K2 = 0:** the engine is one-directional in code; the explicit-claim clauses are
  inert on this corpus (then check they are reachable at all — a Pattern-5 hazard).

## Attribution (P-003 discipline, ergo_logic)

S1–S7 are lens-**selected** (the grep is the lens), not lens-detected: a reader of the code finds
the same reads. OQ-122 found S1's gating without the frame. The lens owns the instrument (Test B
as an executed, controlled suite over the frozen enumeration) and the K1 question. Any K1 site is
a candidate for "found by the executed harness before anyone handed it over" only if it is not
already in ISSUES.md — to be searched before it is called new.

## Not claimed

Nothing about Test R (forge the reference, hold the claim) or Test S (perturb within the
reference's guarantee) — separate runs. Nothing about the temporal path (S8) or
`pipeline_output.json` itself (scored one step above it). Nothing about whether a K1 site is
*wrong* — that is an Ω_C design ruling, as OQ-122 already escalated.

## Amendments
(none — appended here, dated, before any affected capture)

### A1 — mechanics only (2026-09-15, before the full run; after a 5-constraint pilot)
The overlay template `constraint_claim(C, T0)` (the June OQ-122 shape) is refused by the harness's
2026-08-21 install witness (check 4′, `probe_overlay_reach_undecidable`: the template must cover
the replacement fact). Changed to `constraint_claim(C, _)` — second argument unbound; safe because
`constraint_claim/2` is a fact table (the documented hazard is an unbound FIRST argument on a
rule-bearing predicate). No prediction, class, or control changed. Pilot (5 constraints, 30
overlays): controls 1–4 clean, 0 errors; kept as `results_pilot.jsonl`.

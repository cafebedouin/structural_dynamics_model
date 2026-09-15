# Victim-gate census over the 18 same-seed legs — PRE-REGISTRATION

**Frozen before the script is run** (commit hash in WRITEUP.md). Zero spend: reads `json_*/`.
Follows from `audits/2026-09-15_seed_mutation_smoke/` (WRITEUP + Addendum A1), which found on
one route that the `victims` field is **type-gated** (present under tangled_rope, rare under
rope, absent under mountain) and that a plausible cost-bearer moves ε upward where the base
had no victim. This census asks whether those two signatures are visible as *natural*
cross-model divergence in the existing corpora, without any new generation.

## Scope and join

- Legs: every `json_*` directory (18 on 2026-09-15). Stories joined by filename stem; the
  analysis set is the ids present in **all** legs (871), so every seed has 18 readings.
- Fields read: `base_properties.{claimed_type, victims, beneficiaries, extractiveness}`,
  `provenance.model`. A story with a missing/non-list field is counted and excluded per test.
- **Positive control (field reading):** per-leg mean of |beneficiaries|+|victims| on
  `json_sonnet` must reproduce the five-leg audit's 5.90 (±0.1) and `json_kimi` its 3.50.

## Search 1 — the type gate

**Claim:** `victims` presence is conditional on the story's own `claimed_type` in the same
direction in every leg: P(victims ≠ ∅ | tangled_rope) high, P(… | mountain) low, rope between.
- **Prediction:** per leg, P(victims≠∅ | tangled_rope) ≥ 0.80 and P(victims≠∅ | mountain) ≤ 0.20.
- **Counts against:** any leg with P(victims≠∅ | mountain) > 0.50 or P(victims≠∅ | tangled_rope)
  < 0.50 — the gate is not a prompt effect but a per-model disposition.
- **Lockstep test (cross-model divergence):** over all within-seed leg pairs, the rate at which
  victims-presence differs when the two legs' `claimed_type` differs vs when it is the same
  (the control stratum). Prediction: the differing-type rate exceeds the same-type rate by
  ≥ 2×. Reported with counts, never as a bare ratio.
- **Recorded, not predicted:** P(beneficiaries≠∅ | mountain) per leg (the retype-discriminator
  red-cap population); per-model gate compliance as a new comparison axis.

## Search 3 — ε coupling to victim presence

**Claim:** on seeds where legs disagree about whether any victim exists, the victim-bearing
legs author higher ε than the victim-free legs — and this survives stratifying by
`claimed_type` (otherwise it is just the prompt's ε bands by type).
- **Unit:** seed × claimed_type stratum containing ≥ 1 victim-bearing and ≥ 1 victim-free leg.
  Statistic: mean ε(bearing) − mean ε(free) within the stratum.
- **Prediction:** median of the within-stratum difference > 0, and a within-stratum label
  permutation (shuffle victim-presence among the stratum's legs, 2000 permutations, seed
  20260915) gives p < 0.05 for the observed median.
- **Counts against:** median ≤ 0, or p ≥ 0.05, in the type-stratified analysis. The unstratified
  difference is reported as context only and licenses nothing (type confounds it by design).
- **Recorded:** the same statistic split by stratum type (rope vs tangled_rope) and by leg.

## What a reviewer without the frame finds
That a prompt which says "victims required for tangled rope, unnecessary for mountain"
produces victims under tangled rope and not under mountain. Search 1 confirming that is a
prompt-compliance measurement, not a discovery; its value is the per-model compliance spread
and the lockstep rate. Search 3 is the non-obvious one.

## Not claimed
Anything about the text being read or discarded (fixed text, model perturbation only). The
census nominates seeds/legs for the mutation harness; it does not adjudicate them.

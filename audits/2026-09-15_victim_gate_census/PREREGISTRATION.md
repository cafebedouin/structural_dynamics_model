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

## Amendment A1 — engine-side substrate (2026-09-15, appended after the field-level run, before the fact-level run)

**What the field-level run found (v2, absences counted):** the pre-registered positive control
did **not** reproduce on `base_properties.{beneficiaries,victims}` (sonnet 5.41 vs 5.90; haiku
3.84 vs 5.00). Cause, read from `python/generate_constraint_pl.py:728-757`: the generator ALSO
derives `constraint_victim/2` from `stakeholders[]` roles (payer → victim) and
`constraint_beneficiary/2` from beneficiary roles. So the engine's victim input is the union of
the authored list and the stakeholder roles; a story with no `victims` key can still carry victim
facts (haiku: 113 of 167 such stories do).

**Consequence:** Search 1 and 3 as run answer "what does the model *declare* in the victims
field", not "what does the engine *consume*". Both are legitimate; the prompt's gate language
("constraint_victim/2 required for tangled rope") is about the facts, so the engine-side run is
the one that tests the prompt rule.

**A1 design:** re-run Search 1, 1b and 3 with `victims` := the set of `constraint_victim/2`
facts in `prolog/testsets_<leg>/<id>.pl` (and beneficiaries likewise), ε and `claimed_type`
from the JSON as before. Same predictions, same kill conditions, same thresholds. The
fact-substrate positive control is the five-leg richness numbers (unique facts per story:
sonnet 3.12 + 2.78 = 5.90; kimi 3.50; haiku 5.00; flash 4.19), ±0.1.

**Declared before running:** if the field-level gate (mountain low, tangled 1.00, reasoning-on
legs high on mountain) disappears at the fact level, then stakeholder roles are back-filling
victims for mountains and the "gate" is a property of one JSON field, not of the engine input.
If it persists, the engine sees it.

# Victim-gate census over the 18 same-seed legs — WRITEUP

Pre-registration `PREREGISTRATION.md` frozen at `65e4b5454`; amendment A1 (engine-side substrate)
at `f18ab96b8`, appended after the field-level run and before the fact-level run. Zero spend.
Harness `harness/census.py`. Three outputs kept, in order:
`census_output_v1_absence_dropped.txt` (wrong, see §0), `census_output_v2.txt` (field level,
absences counted), `census_output_v3_pl_substrate.txt` (engine level). Data `results.json`
(field) and `results_pl.json` (engine). Join: 871 ids common to all 18 legs.

**Fired:** live — the type gate holds at field level but is GONE at engine level (mountain victim-fact rate 0.52–0.86, AGAINST 18/18; lockstep 1.61×, ≥ 2× prediction not met): the gate is a property of one JSON field, not of engine input.

## 0. The mistake, recorded first

v1 dropped every story whose `victims` key was absent (up to 178 per leg) and reported
P(victims≠∅ | mountain) of 0.40–1.00. The dropped stories were the mountains and ropes with **no
victims authored** (the prompt's declare-or-omit style), so v1 measured the minority that wrote
a list and confirmed the opposite of the truth. Pattern 5 (absence read as presence), in this
repo's own vocabulary, committed by this census on its first run. v2 counts an absent key as
`[]`; everything below is v2 or v3.

## 1. Positive control (field reading)

Field level (`base_properties` lists) does **not** reproduce the five-leg richness numbers
(sonnet 5.41 vs 5.90; haiku 3.84 vs 5.00). Fact level (`constraint_victim/2` +
`constraint_beneficiary/2` in the `.pl`) reproduces sonnet **5.90**, kimi **3.49**, flash **4.23**
to the hundredth; haiku **5.77 vs 5.00** does not reproduce and is left unreconciled (the haiku
legs may have been rebuilt since 2026-07-20; not checked). Cause of the field/fact gap:
`python/generate_constraint_pl.py:728-757` derives victim facts from `stakeholders[]` roles
(payer → victim) in addition to the authored list. **The engine's victim input is the union.**

## 2. Search 1 — the type gate

**Field level (what the model declares in `base_properties.victims`), v2:**

| leg family | P(victims≠∅ \| tangled_rope) | \| rope | \| mountain | verdict |
|---|---|---|---|---|
| haiku ×3 | 1.00 | 0.21–0.27 | 0.11–0.16 | PASS |
| flash (no reasoning) ×3 | 1.00 | 0.47–0.48 | 0.18–0.26 | PASS / between |
| sonnet ×3 | 1.00 | 0.47–0.53 | 0.27–0.37 | between |
| nemotron-ultra (no reasoning) | 1.00 | 0.45 | 0.26 | between |
| kimi ×2 (heavy reasoning) | 1.00 | 0.17–0.19 | 0.44–0.58 | between / AGAINST |
| flash_think ×2 | 1.00 | 0.52–0.59 | 0.58–0.69 | AGAINST |
| nemotron-ultra think | 1.00 | 0.46 | 0.70 | AGAINST |
| stealth ×3 (reasoning mandatory) | 1.00 | 0.32–0.38 | 0.59–0.73 | AGAINST |

- Tangled rope: 1.00 in 18/18 legs. Every model declares a victim under tangled rope.
- Mountain: the pre-registered gate (≤ 0.20) holds only for haiku and one flash leg. The
  spread is **regime-shaped**: every reasoning-on leg (flash_think, nemotron_think, stealth,
  kimi2) declares victims on mountains at 0.58–0.73; every reasoning-off leg at 0.11–0.37.
  Same model, reasoning toggled: flash 0.18–0.26 → flash_think 0.58–0.69; nemotron 0.26 →
  0.70. The pre-registered "counts against" clause fires for 7 legs, and what it says is the
  right reading: the field-level gate is a per-regime disposition, not a prompt effect.
- Lockstep (1b): victims-presence differs in 21.7% of within-seed leg pairs that disagree on
  type vs 4.5% of pairs that agree — **4.8×**, prediction ≥ 2× met.

**Engine level (`constraint_victim/2` facts, v3 / A1):** the gate is gone.

| | tangled | rope | mountain |
|---|---|---|---|
| range over 18 legs | 1.00 | 0.21–0.88 | **0.52–0.86** |
| verdict | | | AGAINST, 18/18 |

Stakeholder payer roles supply a victim fact for 52–86% of mountain-claimed stories in every
leg. Lockstep ratio falls to **1.61×** (prediction ≥ 2× **not met**). So the engine sees a
victim on most mountains regardless of model, and the field-level regime split is a fact about
*where* a model writes the cost-bearer (authored list vs stakeholder role), not about whether
the engine receives one. The A1 clause declared for this outcome applies: **the "gate" is a
property of one JSON field, not of the engine input.**

Recorded, not predicted: P(beneficiary fact ≠ ∅ | mountain) is 0.45–0.95 across legs (field
level 0.45–0.90). Every model gives most mountains a beneficiary. That is the population the
retype discriminator (OQ-122) found red-capped for "naming institutional stakeholders on a
pristine claim"; it is not an edge case, it is the majority of mountains in every leg.

## 3. Search 3 — ε coupling to victim presence

| substrate | units (seed × type strata with both) | median Δε (bearing − free) | >0 / <0 | permutation p |
|---|---|---|---|---|
| field, unstratified (context) | 248 | +0.122 | 209 / 37 | 0.0005 |
| field, **type-stratified** | 226 | **+0.020** | 135 / 84 | 0.0005 |
| engine, unstratified (context) | 180 | +0.057 | 145 / 34 | 0.0005 |
| engine, **type-stratified** | 205 | **+0.024** | 144 / 55 | 0.0005 |

Prediction met on both substrates: within a seed and within a claimed type, the legs that give
the story a victim author higher ε, and the label permutation puts that at p ≈ 0.0005 (2000
permutations, seed 20260915). The effect is **small** (median +0.02; the engine's adjacent ε
bands are ~0.15 apart) and most of the raw coupling (+0.12 unstratified) is the type itself.
Rope stratum: +0.012 field / +0.021 engine; mountain: +0.059 / +0.038.

## 4. What the census says, put beside the smoke test

- The smoke-test model (nemotron-3-super:free, reasoning off) is an outlier authoring regime:
  on the same 10 seeds the 18 legs claim mountain 16% of the time, it claimed 30%; and it wrote
  **no stakeholders at all** on 6 of its 9 mountain base draws, so those stories carry no victim
  fact by either route. In the 18 legs a mountain usually carries a stakeholder-derived victim.
- The field-level type gate is real but it is a *declaration* habit that flips with the
  reasoning regime. The engine does not see it, because the stakeholder block back-fills.
- Victim presence carries a small, robust ε premium within type on both substrates. Whether
  that is "cost-bearer ⇒ more extractive" as the framework would read it, or "the model that
  names a payer also nudges ε" as a co-authoring habit, this census cannot separate; the
  smoke test's A1 result (ε moved for a *plausible* cost-bearer and not for a nonce one, with
  both reaching the engine) points to the second.
- **For the cross-model consensus question:** agreement on "does this seed have a victim" is
  near-unanimous engine-side (bearing share 0.89–0.98 per leg) and therefore uninformative;
  agreement on *who* the victim is was not measured here (Search 2, not run). Agreement on
  claimed type is where the legs actually diverge, and the field-level victims habit follows
  type in lockstep — so type disagreement is the upstream variable.

## Not claimed

Anything about the source text (fixed text, model perturbation only). Search 2 (read-but-
unrouted via `key_agents`) was not run. Haiku's fact-level richness is unreconciled with July.
The regime split is read from leg names and provenance `sampling_params`, not re-verified per
story. The small ε premium is significant but its mechanism is undetermined.

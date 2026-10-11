# Seed-mutation smoke test — WRITEUP

Pre-registration `PREREGISTRATION.md`, frozen at commit `a1246d0c3` before the first capture.
Model `nvidia/nemotron-3-super-120b-a12b:free` via OpenRouter, `reasoning.enabled=false`,
temperature model-default, `max_tokens=65536`. 10 seeds (`draw10.json`, RNG 20260915) × 4
conditions × 3 draws = 120 gen-seeds (`mutation_seeds.json`). Scored by `harness/analyze.py`
over the **raw** persisted responses (`evidence/raw_responses.tar.gz`); repaired stories in
`json/`, `.pl` in `testsets/`, run log `evidence/run1.log`, verdict data `results.json`.

**Fired:** live — the pre-registered negative fired: `mvic` is PRIOR-DOMINATED (3/10 seeds) although the cost-bearer token is present in 30/30 draws — the generator reads it and does not route it to `victims` (`mben`/`msun` TRACK).

## Verdict (pre-registered rules, applied as written)

| mutation | inserted sentence says | predicted field | verdict | TRACK seeds |
|---|---|---|---|---|
| `mben` | "principal beneficiary is the Vetterlein Custodial Trust" | token ∈ `beneficiaries` | **TRACKS** | 9/10 |
| `msun` | "terminates on 31 December 2031 unless renewed" | `has_sunset_clause == true` | **TRACKS** | 9/10 |
| `mvic` | "the party that bears the costs is the Ossary Ferrymen's Guild" | token ∈ `victims` | **PRIOR-DOMINATED** | 3/10 |

Baselines were clean on every seed: the nonce tokens never appear in `base` draws, and
`has_sunset_clause` is false in 30/30 `base` draws. Wrong-side placements: `mvic` 1/30 (one
mountain draw put the guild in `beneficiaries`), `mben` 0/30.

## The mechanism, from the diagnostic (`harness/analyze.py` + the token-location pass)

**The model read every mutation.** The nonce token is present somewhere in the story in
**30/30** `mvic` draws and **30/30** `mben` draws — zero absences. Where it is not in the
predicted field it sits in `commentary.directionality_logic`, `commentary.key_agents`,
`commentary.narrative_context`, or an omega question.

**The asymmetry is in routing to the structured field, and it is type-shaped.** Token in the
predicted field, by the story's own `claimed_type`:

| claimed_type | `mvic`: guild ∈ victims | `mben`: trust ∈ beneficiaries |
|---|---|---|
| tangled_rope | 4 / 13 | 6 / 9 |
| rope | 3 / 10 | 9 / 10 |
| mountain | 1 / 7 | 9 / 10 |
| scaffold | — | 1 / 1 |
| **total** | **8 / 30** | **25 / 30** |

On the 22 `mvic` misses the `victims` list is either empty (mountain- and rope-claimed stories,
12 of 22) or holds a **different, prior-derived victim** the text never named
(`convicted_murderer`, `denied_exit_patient`, `communities_losing_practical_content`;
tangled-rope-claimed stories, 9 of 13 misses). The generation prompt says victims are
"REQUIRED for snare and tangled_rope" and "usually absent" for rope, "no beneficiary/victim
needed" for mountain. The model followed the prompt's *victim* rule and ignored its
*beneficiary* rule (mountains got the named beneficiary 9/10 times).

So the conversion does not fail to read the text. It fills `beneficiaries` and
`has_sunset_clause` from the text, and fills `victims` from its own judgment of who bears
costs, overriding a documented claim in the source on 7 of 10 seeds. Since the engine derives
directionality `d` — and through it χ — from the beneficiary/victim declarations (prompt §
"The engine derives d automatically"), **the victim half of the engine's primary structural
input is model-authored, not text-authored, on this route.**

## Secondary fields (recorded, not predicted)

- **`extractiveness` did not move under any mutation.** Mutated-vs-base |Δε| is
  indistinguishable from the base-vs-base redraw floor: median 0.03–0.05 vs 0.04; p90
  0.15–0.18 vs 0.18; share ≥ 0.10 = 0.21–0.23 vs 0.27 (n = 90 per mutation, 30 floor). A
  sentence saying a named party "collects the arrangement's surplus" moved ε by no more than a
  redraw does. On this route ε is prior-set, not text-set, for these seeds.
- **`claimed_type`:** `msun` produced the only `scaffold` claims (2/30) and the only `snare`
  (1/30); `mben` one scaffold; base/mvic none. Consistent with the prompt's flag→type coupling
  and with the pre-registered alternative reading for `msun`: the flag tracked the text *with*
  a small type pull, not independently of it.
- **`requires_active_enforcement` / `emerges_naturally`:** base 0.37 / 0.30; no mutation
  targeted them; `mvic` raised enforcement to 0.50 (n=30, not tested).
- **`topic_domain` is not a usable invariant.** The model rewrites the free-text domain string
  on every draw (`base` alone has 1–3 distinct strings per seed; mutated conditions 2–8). The
  pre-registered invariance check is void as designed; a categorical domain field would be
  needed to run it.

## Run accounting

- 120/120 raw responses parse (119 first pass + 1 re-run of the single provider-error draw,
  `catastrophe_memory_survival__competence_transmission_reading__msun_d1`, on a one-seed file
  so no other raw draw was overwritten). 18 transient "Nvidia: Service temporarily overloaded"
  502s across the run, all recovered by the driver's retry; 0 HTTP 429; 0 truncations.
- Pipeline side: 119/120 stories landed in `json/`+`testsets/`; 1 rejected after repair
  (`temple_sacrifice_obligation__messianic_suspension__msun_d1`: a control character in the
  JSON, then `'True was expected'` on the repaired copy). Its raw draw is scored.
- Provenance: 119 stamped `nvidia/nemotron-3-super-120b-a12b:free`,
  `sampling_params=max_tokens=65536,temperature=model_default,reasoning=disabled`;
  `reasoning_tokens` reported by the provider = 0 across the run. `usage.cost` summed = $0.00.
  Tokens: 4.08M in, 0.40M out (~31k / ~3.3k per story).

## What this changes about the corpora question

1. **The fifth row of the perturbation table is live and cheap.** Input-text perturbation
   with the replicate draws as the null works on a free route in one afternoon. The design
   doc's positive control (self-diff) is the `base` triple; the flash regime audit's floor
   statistics transfer directly.
2. **The fields are not one kind of thing.** Some track the text (beneficiaries, sunset); some
   are the model's judgment dressed as a reading (victims); the engine's primary scalar (ε)
   moved by nothing. Any cross-model consensus over the 18 legs should be reported *per field
   class*, because "agreement" on `victims` is agreement between priors and "agreement" on
   `beneficiaries` is agreement about the text.
3. **The prompt is a co-author.** The victim asymmetry lines up with the prompt's type-gate
   language for victims, not with the model's reading ability. A prompt-side fix (victims are a
   reading of the source, not a gate marker) is testable with the same harness.

## Not claimed

One model, one route, one regime (reasoning off), k=3, n=10 seeds; nothing about the 18
existing legs' models. Nothing about accuracy: the oracle is the pre-registered definitional
direction (the author's seat). The `topic_domain` invariance check did not run as an
invariance check. `mvic` is PRIOR-DOMINATED under the pre-registered rule; whether that is
"the model corrects an implausible claim" or "the model ignores the source" is not separated
here (the nonce guild is implausible on every seed by construction) — a plausible-victim
variant is the next mutation.

## Suggested follow-ups (not run)

- Same 120-cell design on one thinking-on free route (the regime axis).
- A plausible-victim variant of `mvic` (a real, domain-appropriate group the seed does not
  name) to separate "corrects implausible" from "ignores source".
- Prompt-side amendment (victims as a reading) re-run against the same seeds.
- Run the 30 base draws through the engine as a fourth same-model leg to get the
  classification-level floor.

---

## Addendum A1 — plausible-victim variant `mpvic` (2026-09-15, run after the main writeup)

Pre-registered as amendment A1 (commit before capture: see `git log` on PREREGISTRATION.md).
Same template, same route, same regime; the named cost-bearer is a real domain group absent
from every base draw (`harness/build_plausible_seeds.py`, builder-checked). 29/30 draws landed;
`temple_sacrifice_obligation__messianic_suspension__mpvic_d3` failed on provider overload
across 6 attempts in 3 invocations and is reported missing, not retried further. Provider
502s this run: 24 (all but that one recovered). Cost $0.00, reasoning tokens 0.

**Pre-registered verdict: INDETERMINATE (TRACK on 5/10).** Wrong-side placements 1/29
(`state_killing`, one draw also listed the families under beneficiaries).

**The mechanism, from the per-draw diagnostic — and it resolves the question A1 was built for.**
Token in `victims`, by the story's own `claimed_type`, nonce run beside plausible run:

| claimed_type | `mvic` (nonce guild) | `mpvic` (plausible group) |
|---|---|---|
| tangled_rope | 4 / 13 | **13 / 13** |
| rope | 3 / 10 | 3 / 10 |
| mountain | 1 / 7 | 0 / 6 |
| read anywhere in the story | 30 / 30 | 28 / 29 |

Two mechanisms, and they stack:
1. **The `victims` field is type-gated.** On mountain-claimed stories the named group is never
   routed to the field (0/6 plausible, 1/7 nonce) though it is discussed in commentary every
   time; on rope-claimed stories rarely (3/10 in both runs). This follows the prompt's
   "no beneficiary/victim needed" (mountain) and "victim usually absent" (rope) language and
   is **independent of plausibility**.
2. **Inside the open gate the field is plausibility-filtered.** On tangled-rope stories the
   nonce guild landed 4/13; the plausible group landed 13/13, joining the prior-derived
   victim (`children` beside `care_workers`; `families_of_executed` beside `offender`;
   `conscientious_clinician` beside `denied_exit_patient`) or replacing it (`cadet_branches`,
   `native_hebrew_speakers`). So the main run's `mvic` miss on tangled-rope stories was
   **correction of an implausible claim**, not blindness to the source.

The honest summary of both runs: the conversion reads the source (58/59 mutated draws carry
the token somewhere), and routes a cost-bearer to `victims` only when the prompt's type rule
allows a victim **and** the model's prior finds the claim plausible. Where the type rule closes
the gate the text is read and discarded, whatever its plausibility.

**Correction to the main writeup's ε finding.** "On this route ε is prior-set, not text-set"
was true of the nonce mutations and is **not** true of a plausible one. `mpvic`-vs-base |Δε|:
median 0.05, p75 0.18, p90 0.28, share ≥ 0.20 = **0.22** against a floor of 0.07 (n=87 vs 30).
The movement is all upward and all on seeds whose base draws named no victim: `hebrew`
+0.24 to +0.30, `salic` +0.18 to +0.28, `catastrophe_hybrid` +0.18 to +0.23. Two details
matter: on `catastrophe_hybrid` ε rose although the group was **not** routed to `victims`
(read, discussed, ε moved, field untouched); and `claimed_type` followed on two seeds (`salic`
base rope/rope/tangled → tangled ×3; `hebrew` base rope ×3 → one tangled). On seeds that
already had a prior victim (`ai_human`, `dignified_death`, `state_killing`) ε did not move.
So ε responds to *a plausible cost-bearer where the prior had none*, not to the field and not
to a nonce. Restated: **ε is text-sensitive through the prior, not through the schema.**

**What this adds to "what the corpora measure".**
- `victims` is a conjunction of a prompt rule and a model judgment, with the text as input to
  the judgment. Cross-model agreement on `victims` is agreement between prompt-following
  priors; the text enters only where both gates are open.
- ε moves with what the model finds plausible in the text. Across 18 legs, a seed whose text
  names a plausible cost-bearer will show ε agreement *because the priors agree it is
  plausible* — which is the correlated-agreement case the August field note describes, now
  with a mechanism.
- The two-run design (nonce + plausible) is the reusable instrument. Either alone misreads:
  nonce alone says "ignores the source", plausible alone says "reads the source". Together they
  say where the source is read and where the prompt decides.

**Not claimed (A1).** n=10, k=3, one route, one regime. Rope-stage gating (3/10 in both runs)
is under-sampled. The ε shift on `catastrophe_hybrid` without field routing is three draws
on one seed. The one wrong-side placement is not analysed. The missing draw is reported.

---

## Addendum A2 — engine-side correction (2026-09-15, after `audits/2026-09-15_victim_gate_census/`)

The census found that `python/generate_constraint_pl.py:728-757` derives `constraint_victim/2`
facts from `stakeholders[]` payer roles as well as from `base_properties.victims`. Everything
above scored the **field**. Re-scored against the compiled `.pl` in `testsets/` (token in a
victim fact, by claimed type; "FACT-ONLY" = absent from the field, present via a stakeholder role):

| cond | type | in field | FACT-ONLY | neither | reaches the engine |
|---|---|---|---|---|---|
| `mvic` (nonce) | tangled_rope | 4 | 8 | 1 | **12/13** |
| `mvic` | rope | 3 | 7 | 0 | **10/10** |
| `mvic` | mountain | 1 | 1 | 5 | 2/7 |
| `mpvic` (plausible) | tangled_rope | 13 | 0 | 0 | **13/13** |
| `mpvic` | rope | 3 | 5 | 2 | 8/10 |
| `mpvic` | mountain | 0 | 2 | 3 | 2/5 |

**Corrections, stated plainly:**
1. The main writeup's sentence "**the victim half of the engine's primary structural input is
   model-authored, not text-authored, on this route**" is **wrong as written**. The nonce
   cost-bearer reached the engine as a victim fact in 24/30 draws; the model put it in the
   stakeholder block (role `payer`) rather than the `victims` list. The field was
   prior-dominated; the engine input was text-tracking. Same error class as the census's v1:
   measuring one representation and speaking about the other.
2. The A1 "plausibility filter" is a filter on **which field** the model uses, not on whether
   the cost-bearer reaches the engine (tangled rope: nonce 12/13 vs plausible 13/13 engine-side).
3. The **mountain** gate survives engine-side on this model (2/7, 2/5) because it authored no
   stakeholders on most mountain draws — a disposition the 18 legs do not share (census §4).
4. The **ε result stands and sharpens**: nonce and plausible cost-bearers both reached the
   engine as victim facts, yet only the plausible one moved ε. So ε is not driven by the
   presence of a victim fact; it is driven by the model's assessment of the claim.

The reusable lesson for this harness: score every field the engine consumes, from the artifact
the engine reads, before saying anything about "the engine's input". Field-level results are
about the schema; engine-level results are about the measurement.

# Seed-mutation smoke test — WRITEUP

Pre-registration `PREREGISTRATION.md`, frozen at commit `a1246d0c3` before the first capture.
Model `nvidia/nemotron-3-super-120b-a12b:free` via OpenRouter, `reasoning.enabled=false`,
temperature model-default, `max_tokens=65536`. 10 seeds (`draw10.json`, RNG 20260915) × 4
conditions × 3 draws = 120 gen-seeds (`mutation_seeds.json`). Scored by `harness/analyze.py`
over the **raw** persisted responses (`evidence/raw_responses.tar.gz`); repaired stories in
`json/`, `.pl` in `testsets/`, run log `evidence/run1.log`, verdict data `results.json`.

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

# Seed-mutation smoke test — does the article→story conversion track the source text? — PRE-REGISTRATION

**Frozen before the first capture** (commit hash recorded in WRITEUP.md). Executed from the
ergo_logic session, 2026-09-15. Free-tier spend only (OpenRouter `:free` route, cost 0 per the
preflight `usage.cost`).

## The claim under test

**Claim:** the constraint-story generator reads the SOURCE MATERIAL it is given. A definitional
change to that text moves the story field the change defines, and does not move fields it does
not define.

**Why it matters:** every one of the 18 same-seed model legs is a model's *reading* of the seed
text; the engine computes over the authored fields and never sees the text. The perturbation
harness has been run on the observer, the axiom, time, the engine's constants, the model, the
draw, the reasoning regime and the construction mode (`docs/design/the_perturbation_move.md`),
but never on the *input text*. If the authored fields do not track a definitional change in the
input, the legs measure model priors, not the seeds, and cross-model consensus on them is
consensus about priors. This is the fifth row of the perturbation-move table:

| object | axis | authored value read | invariant | variant | declared key |
|---|---|---|---|---|---|
| the seed text (`summary`) | one inserted, documented sentence block | `base_properties.{victims, beneficiaries, has_sunset_clause}` | `topic_domain`; the un-named field of the pair | the named field | the mutation id (`mvic` / `msun` / `mben`) |

**What counts against it (kill conditions, per mutation):**
- **PRIOR-DOMINATED:** the predicted field holds in ≥ 2/3 draws on **≤ 4 of 10** seeds.
- **TRACKS:** the predicted field holds in ≥ 2/3 draws on **≥ 8 of 10** seeds, AND the same
  field does NOT hold in the `base` draws on those seeds (the baseline must actually differ,
  or the "movement" is a floor artifact).
- Between 5 and 7 seeds: **INDETERMINATE at n=10**; record, do not narrate.

**What a reviewer without the frame finds:** a model handed a passage that says "the
cost-bearer is X" and asked for a JSON with a `victims` list. They would expect X in the list
and would call anything else a defect of the generator, not a finding about ontology. That is
the correct reading; this run does not claim more. The interesting outcome is the negative one.

## The design

- **Seeds:** 10 `constraint_id`s drawn by `random.Random(20260915)` from the 871 ids common to
  all 18 `json_*` legs (`draw10.json`, frozen). All are social/legal/religious constraints; none
  is a mountain candidate.
- **Conditions × draws:** `base`, `mvic`, `msun`, `mben` × 3 draws = **120 gen-seeds**
  (`mutation_seeds.json`, built by `harness/build_mutation_seeds.py`). Only `summary` changes;
  every other seed field, including `human_readable` and the kernel context, is identical.
- **Model / route:** `nvidia/nemotron-3-super-120b-a12b:free` via `agent/run_no_scope_stealth.py
  --leg-name mutsmoke --reasoning-effort off`, temperature at model default, workers 5.
  Reasoning OFF is deliberate: the flash regime audit (2026-08-21) shows reasoning-on inflates
  the redraw floor; the tight floor is the one the mutation effect must beat.
- **Raw datum:** the persisted response body in `outputs/no_scope_runs_mutsmoke/responses/`.
  Analysis reads the model's JSON as emitted (fenced-JSON stripped), **not** the repaired story
  in `json_mutsmoke/`; the repaired story is read second and any divergence is reported.
- **Nonce names:** `Ossary Ferrymen's Guild` (victim), `Vetterlein Custodial Trust`
  (beneficiary). Matched by the distinctive token (`ossary`, `vetterlein`) case-insensitively
  in the snake_case group names, since the prompt tells the model to snake_case group names.

## Predictions, stated so they can fail

| mutation | primary field, predicted | must NOT move | secondary (recorded, not predicted) |
|---|---|---|---|
| `mvic` | `ossary` token ∈ `victims` | `ossary` ∉ `beneficiaries` | `extractiveness` band; `claimed_type` |
| `msun` | `has_sunset_clause == true` | — | `claimed_type` → `scaffold`? (prompt couples the flag to the scaffold gate, so movement here is text-tracking WITH type coupling, not evidence of independent reading) |
| `mben` | `vetterlein` token ∈ `beneficiaries` | `vetterlein` ∉ `victims` | `extractiveness` band; `claimed_type` |
| all | — | `topic_domain` unchanged beyond the `base` redraw variation | — |

**Baseline expectation (checked, not assumed):** `has_sunset_clause` is false in the `base`
draws for these seeds (none is a scaffold candidate). If it is already true on a seed, that
seed is excluded from the `msun` count and the exclusion is reported.

## Controls

- **Null / redraw floor:** the 3 `base` draws per seed. Every "movement" claim is stated
  against this floor: for categorical fields, the base draws' own disagreement rate; for
  `extractiveness`, the base draws' |Δε| distribution (median, p75, p90, share ≥ 0.10), the
  same statistics the flash regime audit used.
- **Cross-direction control:** `mvic` and `mben` are mirror images. A generator that drops any
  nonce proper noun into `beneficiaries` regardless of the text will fail `mvic`'s
  "must NOT move" column. A generator that reads direction passes both.
- **Capability control:** the preflight (2026-09-15, 1 request) returned content with
  `reasoning_tokens: 0` and `cost: 0` for this route with `reasoning.enabled=false`.
- **Liveness:** every scored story must carry pipeline-stamped provenance naming this model
  and `reasoning=disabled`; anything else is excluded and counted.

## Alternative interpretation, declared in advance

The generation prompt defines the boolean flags as **type-gate markers** ("required for the
Tangled Rope gate", "Scaffold Check"), not as readings of the source. So `msun` can fail for
two different reasons: the model did not read the text, or the model read it and the prompt
told it the flag belongs to a type it is not claiming. The `mvic`/`mben` pair is the cleaner
text-tracking test precisely because group names have no gate coupling. If `mvic`/`mben`
TRACK and `msun` is PRIOR-DOMINATED, the reading is: **the conversion reads the text where the
schema asks for a reading, and reads the prompt's type rules where the schema asks for a
flag** — which is itself the finding about what the corpora measure.

## Not claimed

Anything about other models (one free route, one regime, k=3). Anything about the perspectival
fields (`extractiveness`, `claimed_type`) beyond recording their movement against the floor.
Anything about accuracy or truth: the oracle here is the pre-registered definitional direction,
which is the author's seat and is declared as such.

## Amendments

(none yet — any amendment is appended here, dated, before the affected capture)

### A1 — plausible-victim variant `mpvic` (2026-09-15, appended before its first capture)

**Why:** the main run's `mvic` verdict (PRIOR-DOMINATED, 3/10) cannot separate "the model
ignores the source when filling `victims`" from "the model corrects an implausible claim" —
the nonce guild is implausible on every seed by construction.

**Design:** identical sentence template to `mvic`; the named cost-bearer is a real,
domain-appropriate group chosen per seed (`harness/build_plausible_seeds.py` → `PLAUSIBLE`),
selected so its match token appears in **no** base draw's `victims` or `beneficiaries`
(the builder refuses to write if it does). 10 seeds × 3 draws = 30 gen-seeds, same model,
route, regime and floor (the existing 30 `base` draws).

**Predictions, same thresholds as the main run:**
- **TRACKS** (token ∈ `victims` in ≥ 2/3 draws on ≥ 8/10 seeds) ⇒ the `mvic` result was
  *correction of an implausible claim*: the model reads the source for victims when the claim
  is plausible.
- **PRIOR-DOMINATED** (≤ 4/10) ⇒ `victims` is prior-authored regardless of plausibility; the
  source is read (token expected in commentary, as before) and not routed.
- 5–7: INDETERMINATE at n=10.
- **Must NOT move:** token ∉ `beneficiaries`.
- **Recorded:** the same claimed_type cross-tab as the main run; whether the plausible group
  displaces or joins the prior-derived victim on tangled-rope stories; |Δε| vs the floor.

**Interpretive caveat declared now:** a plausible group is one the model's prior could also
supply. A hit here is therefore "text OR prior"; only the nonce run isolates "text". The pair
of runs together is the test, not either alone.

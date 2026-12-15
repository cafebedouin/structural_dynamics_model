# The algebra of commitments: do commitment swaps travel between contests?

**Executed:** 2026-12-15
**OQ:** OQ-390
**Verdict (scoped to eight Claude/Gemini/stealth legs plus the SubQ leg, role labels and ε/suppression as authored):**
my four commitment axes do not predict unseen contests once giveaway seed wording is removed (rater-dependent, 2 of 3 fail).
Four axes proposed by an outside seat from anonymous numbers do, narrowly on ε and more clearly on suppression.
Swapping the reading flips the same-named party between payer and beneficiary far more often than a redraw does.
**Manifest cite:** `outputs/coherent_a3966e7/` (`code_commit_short` a3966e7, schema 3); SubQ leg read from `json_subq/` and
`prolog/testsets_subq/` (uncommitted, unregistered leg; handoff KNOWN_STATE 2026-12-07).
**Fired:** live — the leak control reversed the headline (r about 0.3 on all seeds, 0.01 to 0.21 on clean ones), and a base-rate check
withdrew the "institutions are harder to flip" reading.

## Evidence map
- `PREREGISTRATION.md`, `ADDENDUM_outside_seat.md`, `ADDENDUM_commutation.md`: each frozen and committed before its run; md5s in `audit_log.md`.
- `recon_partition.txt`: exploratory partition. `label_sheet.tsv`, `labels_{A,B,C}.tsv`: raters opus, sonnet, SubQ.
- `run_{A,B,C}.txt`: T0-T3. `run_seat.txt`: O1-O5. `seat_axes.json`, `seat_codes.tsv`: the seat's axes and held-out codes.
- `run_commutation.txt` (its P2 interval is INVALID, see below), `run_commutation_followup.txt` (repair and post-hoc checks).
- `run_reading_vs_model.txt`, `run_fixed_cells.txt`: tests the outside seats proposed, post hoc.
- `seat/`: prompts, slices, raw answers and metadata; `seat/INSIDE_SEATS.md` is the session's condensation, not verbatim.
- `ADDENDUM_incidence.md`, `incidence/` (prompts, answers, shared ground, `SOURCES.md`), `run_incidence.txt`, `run_incidence_followup.txt` (post hoc): the second pass.
- `SHARED_GROUND_DRAFT.md`: ten contests, drafted from claims only.
- Instruments: `python/audits/oq390_*.py`.

## Pre-registered results (clean stratum unless said)
| Test | Result | Outcome |
|---|---|---|
| T0 controls | suspicion fires, hash does not, all three raters | instrument usable |
| T1 transfer, ε | A +0.007 (null95 0.128), B +0.206 (0.128), C +0.083 (0.126) | RATER-DEPENDENT; two of three fail |
| T2 portability | `categorical` positive in every domain for A and B on all seeds; on clean its CI includes 0 for A, B and C | no axis keeps the name OPERATOR (O4) |
| T3 hybrid, ε | A -0.050, B -0.056, C -0.031; none beyond its null | UNDETERMINED |
| P1 flip, role-clean | swap 0.196, redraw 0.024, excess CI [0.121, 0.230], 4 of 4 models | commitment moves the same-named party |
| P2 trade places | repaired excess +0.322 CI [0.173, 0.448], but positive in only 2 of 4 models | UNDETERMINED |
| P3 direction across models | 44 of 45 agree | too few (floor was 50) |
| P4 standing | passed as frozen; difference is -0.018 CI [-0.309, 0.191] among parties on the ledger | WITHDRAWN: base rate, institutions are rarely payer or beneficiary |
| O2 unseen author | A +0.029 (0.132), B +0.126 (0.131) | neither reaches it |
| **O3 seat's axes, ε, 59 held-out contests** | signed prediction r +0.198 (null95 +0.171) | **PASS, narrow: about 4% of variance** |

## Secondary and post hoc: hypotheses only
- O3 on suppression: r +0.363 (null95 +0.182). Near-synonymy is a live alternative: "concentrated command" is close to what suppression means.
- Hybrids sit below their siblings on suppression for all three raters (T3 clean, beyond null). With the axes held fixed (O5)
  this survives for A only, so most of it may be milder wording.
- Same reading by two models is closer than two readings by two models (+0.047 [0.039, 0.055] role-clean): small reading effect.
- Cells that survive every reading of a contest do so no more than in unrelated readings, except the two observer cells.
- Drops off the ledger (0.236) are about as common as flips (0.196): the inside seats' "who counts, not who pays" is not supported.

Prior art: grepped `build_discipline.md` for seed-text and lexical leakage; see the close entry in `audit_log.md`.

## Incidence pilot (second pass, 2026-12-15; `ADDENDUM_incidence.md` frozen before any coding or role read)
Idea tested: a commitment is a condition on positions, so "what does this commitment do to you?" (BINDS / DECIDES / CREATES / UNTOUCHED),
answered blind from the claims, should predict how a party's authored role moves when the reading changes. Five one-swap contests, 26 neutral
parties, 77 scored cells, 7 model families. Raw: `run_incidence.txt`.

| Predictor, neutral parties | r | exact null95 |
|---|---|---|
| ceiling: some model families predicting the others | median 0.743 | |
| direct guess at the role, blind | 0.703 | 0.388 |
| authored power level | 0.592 | 0.356 |
| **the four-way table** | **0.519** | 0.384 |
| hash control | -0.035 | 0.227 |

- **Frozen verdict: FAIL.** The table beats chance for all three coders but not the power baseline, so the analogy "stays verbal at this size".
- With the direct guess partialled out the table's r is -0.012: the four-way question adds nothing a direct guess lacks.
- The power baseline was harder than the prereg described: it reads the power authored in the SAME record as the role, so it is not blind.
  With power partialled out the table keeps 0.42. This does not rescue the verdict; the direct guess, which is blind, beats the table anyway.
- What did hold: how a party moves between readings is well shared across model families (0.743), and the one-line claim is enough to
  recover much of it (0.703). Shared stereotype among language models explains this as well as structure does; nothing here separates them.
- Post hoc (`run_incidence_followup.txt`), hypothesis only: the mapping BINDS = pays looks wrong for strong parties. The Crown is bound under
  the partnership reading (3 of 3 coders) yet authors still have it running things (0.18); likewise the church leadership (0.26) and the courts
  under positivism (0.28). Within party, being bound moves the role number +0.17 for 8 mostly strong parties and +0.30 for 12 others: too few to claim.
  Conversely the plural families' position is CREATED by the immutable reading (3 of 3) while authors have them paying (0.72).
- Evidence for next step 3: under the rangatiratanga reading all coders say iwi DECIDE; authors still have them mostly paying (0.62). Coders were
  told to judge the reading as in force; authors may have described the world in which it is not honoured.

## Limits
- Raters and authors are all language models. A and B agree with each other (kappa 0.69-0.82) far more than with C (0.20-0.65).
- O3 rests on one proposing call and one coding pass. Discovery claims could contain giveaway words; the test readings could not.
- A shared name is not a shared identity (GAP-31), and a record may describe the arrangement its reading wants OR condemns,
  so some P1 flips may be a change of subject. No record states this.
- T2 printed only `all` in the frozen script although the prereg put claims on clean. O4 repairs that after the fact.
- P2's first interval was wrong: resampling merged duplicated contests, so one party drawn twice counted as two.

## Next
1. **Say which world the record describes** (item 3 below, now first): the incidence pilot's clearest misses are where it matters.
   Then ask two separate questions of each party, what the commitment does to it and what it gets or pays, instead of one mapped onto the other.
   Shared-ground lists: G1-G3 accepted 2026-12-15; extend past ten only after that.
2. **Replicate O3** with another vendor coding the same frozen `seat_axes.json`. No new axes.
3. Label each record "as in force" or "as condemned" from its prose with the stakeholder table hidden, then rerun P1.

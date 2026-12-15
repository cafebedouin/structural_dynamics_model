# PREREGISTRATION: the algebra of commitments (OQ-390)

**Frozen before any label exists.** Already seen: the recon (`recon_partition.txt`), i.e. that within-kernel
reading contrasts in ε replicate across models. NOT seen: any relation between a commitment label and a metric.

**Data.** `outputs/coherent_a3966e7/`, four pure same-model pairs (flash2/3, haiku2/3, sonnet2/3, stealth2/3), readings
present in all eight. Each outcome is averaged over draws, then models. Displacement = reading minus its kernel's mean.
Outcomes: ε (primary); suppression, payer share of stakeholders, ε drift (secondary). Drift shares its endpoint with ε.

**Labels.** Assigned to each reading from its one-line claim only, in shuffled order, with no metrics and no
`expected_structural_delta`. Two raters: A (opus, authored none of the eight legs; PRIMARY) and B (sonnet; sensitivity;
it shares a model with two legs). Axes in {-1,0,+1}:
fixity (+1 authority settled by origin, text, rule or nature; -1 evolves or is made), locus (+1 collective or
institution; -1 individual or particular group), categorical (+1 absolute; -1 balanced or conditional), continuity
(+1 the thing persists or works; -1 broken, decayed or superseded). CONTROL axis suspicion (+1 says the arrangement
serves hidden or captured interests; -1 takes it at its word): near-synonymous with extraction, so it must fire.
Also hybrid in {0,1}: the reading explicitly combines or conditions between rival positions. Also one domain.

**Clean stratum.** Readings whose whole seed text has no type word, extraction/suppression/coercion vocabulary or
literal decimal. Claims are made on this stratum; `all` is reported beside it.

| Test | Reading | Outcome |
|---|---|---|
| T0 instrument | suspicion fires on ε (r > null95) and hash does not, both strata | else T1/T2 UNINTERPRETABLE |
| T1 transfer | 4 axes, held-out kernels, clean, ε: r > null95 AND r >= 0.15 AND above its own null95 in >= 3 of 4 models | PASS: swaps carry across kernels |
| | r > null95 but a floor missed | WEAK: detectable, not useful |
| | r <= null95 | FAIL: contests are local on these axes |
| T2 portability, per axis | pooled CI excludes 0 AND same sign in every domain with >= 20 kernels | OPERATOR |
| | CI excludes 0, signs differ | SEAT-DEPENDENT: the same swap means different things in different domains |
| | CI includes 0 | NO EFFECT on ε |
| T3 hybrid law, ε, rater labels | CI of (hybrid minus mean of poles) inside ±0.05 AND between-poles rate > null95 | AVERAGES |
| | deviation beyond null95, positive / negative | TOLL / DISCOUNT |
| | anything else | UNDETERMINED |

T3 uses kernels with exactly one hybrid and at least two others; under 15 kernels = too few. If rater A and B
disagree on an outcome row, the row is reported as RATER-DEPENDENT. Secondary outcomes get the same numbers and no
verdict. No multiplicity correction on secondaries, so they generate hypotheses only.

**What a PASS would not show.** Raters and authors are all language models, so a pass is a regularity in how models
write about social relations. It says nothing yet about the relations themselves.

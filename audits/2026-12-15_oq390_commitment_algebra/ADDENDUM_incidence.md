# Addendum: the incidence pilot (frozen before any coder answers and before any role in these contests is read)

Origin: operator question 2026-12-15 (how did Descartes join geometry and algebra, and is that relevant here), then "Let's give it a go".
Rulings G1-G3 of SHARED_GROUND_DRAFT.md accepted by that go-ahead. The per-contest "rule on" items are unruled, so they are left out.

**Question.** A commitment is treated as a condition on positions. Four possible answers to "what does this commitment do to you?"
(BINDS / DECIDES / CREATES / UNTOUCHED) are given for every party x reading from the claims alone. Do they predict how a party's
authored role moves when the reading changes?

**Contests:** the five ONE SWAP ones. **Parties:** 33 (26 neutral, 7 partisan camps), grouped from names only.
Roles were never printed while building the list. Contamination: two repeated flips of contest 9's near-duplicate were seen earlier, so the
session does not code. **Coders:** opus, sonnet, SubQ, each seeing only `prompt_table.txt`; consensus = mean of the three mapped values.
**Rival:** `prompt_gut.txt`, three fresh calls that guess the role directly.

**Outcome.** Engine's role number (config `stakeholder_role_d_*`), averaged within then across 7 model families; a cell needs 2 families.
Both sides are centred within party over readings. Answers map to the role they most resemble: DECIDES .12, CREATES .25, UNTOUCHED .72, BINDS .85.
**Primary:** consensus r on NEUTRAL parties. Partisan camps are secondary: that a camp gains under its own reading is trivial.
**Null:** every re-labelling of readings within contests, exact (6^5 = 7776). **Baseline:** authored power level. **Ceiling:** half the families predicting the rest.
**Controls:** ceiling (same path, should be high); hash of the cell name (should not pass).

| Result on neutral parties | Verdict |
|---|---|
| ceiling median below 0.30 | UNANSWERABLE here: authors do not agree on how parties move |
| table r above null95 and above the power r | the table carries information about role change (pilot) |
| otherwise | the analogy stays verbal at this size |
| table passes, but the gut r is at least as high | it works, but the four-way question adds nothing over a direct guess |

Known limits, stated now: coders and authors are all language models, so shared stereotype is a live explanation of any pass; five hand-picked
contests; the four answers have no "shuts you out". A pass licenses a larger test, not the claim that commitments determine positions.

# WRITEUP — the conceded-point falsifier, run at the September consolidation pass

- **Executed:** 2026-09-13 (the pass was due 2026-09-10; run late, from the ergo_logic session)
- **OQ:** none. This discharges the falsifier attached at adoption in `docs/technical/build_discipline.md`
  → *A conceded point is not a research question*, and reads the same instrument across the six
  other synthesis-side moves (CLAUDE.md → *Over-confident moves*) plus paste-or-untag.
- **Verdict (scoped to named instances in on-disk top-level transcripts, 2026-08-13 → 2026-08-26):**
  **conceded-point: zero instances named by anyone → the pre-committed outcome fires: demoted from
  `CLAUDE.md`, body kept in `build_discipline.md`.** False-absence and fireable-falsifier are live on
  both sides, with routine unprompted model self-catches. Axis-swap and when-to-stop-verifying were
  never named by either party (demotion candidates by operator ruling, not demoted here).
  **Hedging-as-rigor is NOT a candidate:** it had no genuine instance, but the operator reports it
  lives mainly in essay/insight writing, which this code-and-audit transcript substrate barely
  exercises. Its zero is a fact about the corpus, not the rule (correction, 2026-09-13).

**Fired:** live — the adoption-time falsifier fired (zero instances of the move named by anyone in window), and its pre-committed outcome changed an always-loaded surface: move (7) removed from `CLAUDE.md`.

- **Substrate:** `~/.claude/projects/-home-scott-bin-structural-dynamics-model/*.jsonl` (84 files with
  in-window records; 130 MB). Subagent transcripts excluded: no operator types there.
- **HEAD stamps:** `audit_log.md` (OPEN / CLOSE).

## The pre-committed rule being executed

> This entry is load-bearing **iff the instances found between 2026-08-12 and the September
> consolidation pass are ones nobody flagged in conversation.** … At the pass: if the only instances
> on the ledger are operator-named, demote or retire — do not renew on the strength of the founding case.

## Method

`extract.py` takes operator-typed messages (tool results, system reminders and command caveats
excluded) and assistant text blocks, matches each rule by the names the docs use, and labels an
assistant hit UNPROMPTED when none of the operator's previous 3 messages named the same rule.
Keyword hits measure *vocabulary*, not catches, so every operator hit, every non-false-absence
UNPROMPTED model hit, and a seeded random 20 of the 68 false-absence UNPROMPTED hits (89 total)
were **read and classified by hand** (`classification.tsv`, categories defined in its header).

**Controls.**
- The planned control failed and is recorded as failed: the founding conceded-point diagnosis
  (2026-08-12) is **not on disk**, because the transcripts begin 2026-08-13.
- Substituted in-window control: the doc credits the operator with paste-or-untag on 2026-08-21, and
  the extractor returns 5 operator hits that day, so it detects operator naming.
- Volume control: 424 operator messages and ~4,100 assistant text messages in window, so a zero is
  a zero over real traffic, not over an empty channel.

## Results

Keyword counts (`rows.json`):

| rule | operator | model, prompted | model, UNPROMPTED |
|---|---:|---:|---:|
| false_absence | 23 | 8 | 68 |
| false_unification | 1 | 1 | 4 |
| axis_swap | 0 | 0 | 0 |
| hedging | 1 | 0 | 5 |
| stop_verifying | 0 | 0 | 0 |
| relocating / fireable | 4 | 1 | 5 |
| **conceded_point** | **0** | **0** | **0** |
| recap_witness | 15 | 5 | 11 |

Hand classification of the 89 read:

| speaker | CATCH / SELF | TEMPLATE | MISCLASS | MENTION |
|---|---:|---:|---:|---:|
| operator (44) | 13 catches | **12** | — | 19 |
| model (45) | **25 self** (9 of 25 non-false-absence; 16 of 20 false-absence sample) | — | 2 | 18 |

What the reading showed that the counts do not:

1. **The model self-catches on its own work, unprompted**, e.g. "My enumeration regex missed the
   rule's only positive. Fixing it and asserting a positive control" ([82]); "a line-wrap false
   absence, third instance" ([73]); "OQ-348's falsifier wasn't fireable across its own outcome
   space" ([47]). Five of the 20 sampled false-absence hits are the model catching its **own** error.
2. **The operator re-delivers paste-or-untag by prompt**: 12 of 15 operator paste-or-untag hits are
   the same handoff-template paragraph. The always-loaded copy is not being trusted to arrive on
   its own.
3. **Most operator "catches" read like pasted plan reviews** ("Two amendments.", "The amendment that
   matters: …"), which fits the Claude-web review seat in *How the operator works*. So "operator-
   flagged" often means *a second model in a different seat*, not unaided human attention.
   Authorship per message is **[UNVERIFIED]**.

## Limits (what this cannot say)

- **There is no untreated group.** Every session had these rules loaded, so an unprompted
  self-catch cannot be attributed to the rule rather than to model capability. This measures
  whether the moves *occur and get named*, not what caused them.
- **Named instances only.** An unnamed conceded-point move is invisible to this probe. That is
  exactly the evidence the falsifier asked for (instances "flagged in conversation"), but it is not
  a census of the behaviour.
- The window is 14 days (the project was active 08-13 → 08-26), and 08-12 is missing.
- False-absence was sampled (20/68), not read in full.

## Action taken

- `CLAUDE.md`: move (7) removed from *Over-confident moves*, per the pre-committed rule.
- `build_discipline.md`: the falsifier block records that it ran, what it found, and the demotion.
  The section body is kept: demotion is not deletion.
- **Not taken:** demoting axis-swap and when-to-stop-verifying. The evidence points one way (never
  named), but they carry no pre-committed rule, so that is a ruling. Hedging-as-rigor is excluded:
  the substrate does not exercise the register it occurs in (essays), per operator observation.

## Evidence map

| File | Witnesses |
|---|---|
| `extract.py` | the instrument (rule regexes, operator-message filter, prompted/unprompted window) |
| `rows.json` | all 152 keyword hits with timestamp, session, speaker, snippet |
| `to_classify.txt` | the 89 hits that were read (seeded sample, seed 13) |
| `classification.tsv` | the per-hit hand classification and its category definitions |
| `audit_log.md` | HEAD stamps at OPEN and CLOSE |

# Addendum: which world does the story describe? (frozen before any label, any new coder answer, or any role split by label)

Origin: operator, 2026-12-15 ("Yes, try it"), after the incidence pilot. It is a retrospective form of OQ-263's declared-referent field.
Known before design: since 685ed7cf (2026-08-04) the generation prompt tells authors to score the STANDING arrangement by the reading's lights,
OQ-258 found the wording did not force compliance, and at least one story states its referent outright. The incidence pilot's all-record
cell means HAVE been seen, including the strong parties in test A. What has not been seen is any split of them by world.

**Labels** (283 stories, 5 contests): FOLLOWED / DEPARTED / READING_ONLY / UNCLEAR, from `narrative_context` with every sentence containing a role, cost or
gain word removed, model hidden, order shuffled, deciding quote required. Opus, Sonnet, SubQ; consensus = 2 of 3.
**New question** (99 cells): GAINS / PAYS / NEITHER, asked twice from the claims alone: reading followed, reading not followed. Same three coders.
**Circularity guard.** A labeller who sees who suffers could infer the world from it. Hence the stripping, and hence test B compares stories
WITHIN one contest, reading and party. Residue: an author who picks a world also picks its roles in the same breath; B cannot show which came first.

**Usability gate, read from labels before any role:** median pairwise kappa >= 0.40, else the labels are UNUSABLE and nothing below is claimed.

| Test | Outcome rule |
|---|---|
| A. Six strong parties (fixed list in script), cells coded BINDS, FOLLOWED stories, mean role number | >= 0.60: the bound-but-not-paying mismatch was a labelling problem. <= 0.45: the gap stays. Between, or fewer than 15 party-records or 3 parties: UNDETERMINED |
| B. Crossover: FOLLOWED minus DEPARTED stories in the direction blind coders predicted; labels permuted within contest and reading (5000) | above null95: the world described moves the roles. Fewer than 4 cells: UNANSWERABLE |
| C. "What it does to you" and "what you get or pay", each with the other partialled out, FOLLOWED stories, neutral parties | TWO COORDINATES only if BOTH exceed their exact null95. If one does, that one carries it. Fewer than 30 cells: UNDETERMINED on FOLLOWED; the all-record line is then descriptive |

Limits: all coders and authors are language models; five contests; label may travel with author family, which B does not control (reported in coverage).

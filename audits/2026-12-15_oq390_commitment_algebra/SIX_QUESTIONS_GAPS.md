# What the six questions fail to see (2026-12-15)

## 1. Orpheus, my reading (written before the second reader answered and before opening `../ergo_logic`)
Text: `agent/analysis/originals/orpheus.md`; questions: `docs/six_questions.md` as revised today.

**What they catch.** Q4: nobody asks Eurydice whether she wants to go back. Q5: death holds; the condition "don't look" is only Pluto's. Q6: nobody ever says why the condition was set. Q1: the one who sets the test risks nothing.

**What they miss.**
- **G1, a good that isn't solving a problem.** The song and the marriage are what the story is about. Q1 asks who gains, Q3 what is coordinated, Q6 what problem it was built for. Nobody built the song for a problem.
- **G2, the one act that can't be taken back, and what people do after.** The questions look at standing arrangements. The story turns on one glance. Then Eurydice forgives him and Pluto will not hear him: two answers to a broken promise, and no question asks about either.
- **G3, the person who is present and content because they've forgotten.** The Shades drank Lethe and live content. Q4 looks for who is absent. Here everyone is in the room and nobody objects, because they no longer remember what they lost.
- **G4, the fact you can't get without breaking the thing.** The closing step asks for the smallest fact and who could produce it. Here it is "is she behind me?", he can get it at once, and getting it destroys what he wanted to know about.

**Test, fixed now.** A gap earns a change if it finds something central in at least two of the five other texts (`the-empty-pan`, `the_velveteen_rabbit`, `0303_on_reciprocity`, `accordion`, `china_blue_collar`) that the six do not reach, and has nothing to say in at least one. A fresh reader is asked what the six miss without seeing this list. I am both author and judge of G1 to G4, so agreement from that reader counts for more than my own reading.
A gap that an existing question can hold with a sentence becomes a rewording, not a seventh question.

## 2. Second reader (Opus, fresh, seven files only, not shown section 1)
Verdict: six is enough; every miss fits as a sentence or two. Found G1, G2 and G4 unprompted; did not find G3; added a forward look (what the arrangement does to people's futures). It also reports that questions mislead: Q1 and Q3 read gifts as ledgers (Reciprocity), Q1 to Q4 hunt for a payer who isn't there (Accordion), and the closing step is the very thing that ruins Orpheus.

## 3. `../ergo_logic` (read after sections 1 and the reader were set going; that repo is private, so only the method is described here)
Its review role built on these questions (`docs/method/standpoint-seat.md`, on trial since 2026-11-29) keeps Q1, 2, 4, 5, 6, folds Q3 into Q1, and adds two:
- **First: what is each party measuring against, and is this a factual dispute or one word used two ways?** Not in the six questions.
- **Last: one test whose result means the same thing to every party;** if there is none, whose decision it is. Stricter than our closing step, which never says the fact must count for both sides.
It also asks who pays *under each option*, accepts "none found" as an answer, and keeps the older Q5 ("what rearranges if it changes?").
Evidence is thin: its trial table shows one use with the outcome pending. Its other "six questions" (a checklist before posting a comment) are unrelated; only the name is shared.

## 4. Result against the test fixed in section 1
| Gap | Other texts where it is central | Silent in | Outcome |
|---|---|---|---|
| G1 the cost is part of the good | Velveteen, Reciprocity | Empty Pan, Accordion, China | passes: sentences in Q3 |
| G2 can't be taken back | Velveteen | the other four | fails the count; see the note on Q5 |
| G3 content because they've forgotten | none | all five | fails: Orpheus only |
| G4 checking breaks it | Empty Pan, Reciprocity | Velveteen, Accordion, China | passes: sentences in the closing step |
| Forward look (reader) | China; Accordion weakly | the rest | falls short; `ergo_logic`'s "under each option" points the same way. Held |
| One word, two meanings (`ergo_logic`) | Reciprocity ("a confusion lodged in the word itself"), Velveteen ("Real to the Boy" / "to every one"), Empty Pan ("true") | Accordion (and Orpheus) | passes, but added late and judged only by me: sentences in the closing step |

**No seventh question**, by the rule fixed beforehand: each gap that passes fits in an existing place. Closest to needing its own: G1 (the reader's view) and one word, two meanings (mine).

**Loss from today's Q5 rewrite.** Removing the people finds what is built, but the old wording also asked what now depends on it. Something nobody designed can become a rule because others rely on it. G2 belongs to the same point: built does not mean easily undone.

## 5. Proposed sentences (APPLIED 2026-12-15, operator: "do the revisions that seem right"; see section 6 for changes)
- **Q3, at the end:** "Not everything that flows one way is a transfer, though. A parent up at three in the morning isn't paying for something; the giving is part of what makes the bond. If the people inside would say that counting misses the point, take that seriously. Then check who's saying it, because "it's a labor of love" is also what people hear right before they don't get paid."
- **Q5, after "potentially changed":** "Potentially, not easily. Other things get built on top of built things, sometimes by accident, and some things people make, like a promise or a shared history, can't be unmade. So ask what would have to move if this did."
- **Closing step, after its first paragraph:** "First check that you're arguing about the same thing. Two people can use one word, like "fair" or "safe" or "works," and each be right by their own measure, and no amount of evidence for one will move the other. Look for a fact that would count for both of them."
- **Closing step, at the end:** "And now and then, getting the fact breaks the thing. Orpheus could find out whether Eurydice was behind him just by looking. Some trust is like that. Then the question isn't what would settle it, but whether you can go on without settling it, and who pays if you're wrong."

Limits: six texts, two readers, both models; no sentence here has been tested in writing.

## 6. What was applied, and why it differs from section 5
- **One word, two meanings** moved from the closing step to a new "Before you start". The theory's central claim is that a contentful verdict answers to some reference (seat theorem; v8 section 5.1), and the six questions never asked for it. `../ergo_logic` also puts it first.
- **Q2** now visits the best position too and asks where the views split. Comparing positions is the engine's main work and the questions sent the reader to only one.
- **Q6** asks whether anyone admitted the change and what admitting it would cost (v6 sketch: admitted against denied drift). Most of the commitment side is still not covered.
- **Blind spots listed** (G1, G3, the forward look). Seat theorem section 6.2 says a battery owes disclosure of what it cannot return; the document had none.
- **Closing step:** a fact that counts for everyone, and an expectation stated before looking (seat theorem Corollary 3, staking).
- **"Why this works"**, the theory in seven lines, with its fourth line marked as a bet.

**Engine against method.** Q1 feeds the engine's main input and Q2 is one of its four positions. Q3 and Q4 prose is kept only as comments (`python/generate_constraint_pl.py`, stakeholder layer); the engine infers Q3 from listed beneficiaries and victims and Q4 from listed excluded seats. Q5 and Q6 verdicts annotate and never set a type (`prolog/stakeholder_seats.pl` header).

**Left alone, needs a ruling.** The old Q5 and the same contradiction remain in `docs/seat-theorem-v1.md` section 6.2 item 5 (which calls it "the human form of the σ/seat distinction"), `docs/the-few-seats-worth-choosing-v2.md`, the schema and the generation prompts. Note that the engine pairs "founding problem dead" with `world_rearranges` (`has_mandatrophy_declaration/1`), a use the old question suits, so replacing it there would lose something.

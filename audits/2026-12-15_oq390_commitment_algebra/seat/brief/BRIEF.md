# The problem
We hold a corpus of contested social arrangements. Each contest (a "kernel": a covenant, a constitution, a drug law) has
two to five rival READINGS. A reading is a commitment: it fixes what the arrangement is and where its authority comes from.
Language models wrote every reading up as a structured record, several times over: 5 models, mostly 2 draws each.

A record holds: extraction (0-1), suppression (0-1), both also as short time series; and a list of named STAKEHOLDERS,
each with a role (beneficiary, payer, agenda_setter, excluded, observer), a power level (powerless, moderate, organized,
powerful, institutional, analytical), a time horizon, exit options, and a scope.

Two axes are deliberately kept apart in the engine:
- observer: the same arrangement looks different from different positions;
- committer: different readings of one kernel are different commitments, not different views of one thing.
A pope, a priest and a parishioner may each stand differently to each commitment. Folding the two axes into one score is
forbidden by design. Comparing them without folding is allowed.

The wish: early mathematics got far by finding what stays fixed when something else is changed, and by swapping one
assumption (the parallel postulate) and keeping the rest. Can something similar be found here about commitments,
the people who stand in different relations to them, and how both move over time?

# Known limits
- Names recur across sibling readings but no record asserts that they are the same party.
- The texts given to the authoring models often stated who wins and who pays. That can fake any regularity.
- All authors are language models. Findings are first of all about how they write about social relations.

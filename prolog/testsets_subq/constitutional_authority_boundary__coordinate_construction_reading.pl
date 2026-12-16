% ============================================================================
% CONSTRAINT STORY: constitutional_authority_boundary__coordinate_construction_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_constitutional_authority_boundary__coordinate_construction_reading, []).

:- use_module(constraint_indexing).
:- use_module(domain_priors).
:- use_module(narrative_ontology).

% --- Constraint Identity Rule (DP-001: ε-Invariance) ---
% Each constraint story must have a single, stable base extractiveness (ε).
% If changing the observable used to evaluate this constraint would change ε,
% you are looking at two distinct constraints. Write separate .pl files for
% each, link them with affects_constraint/2, and document the relationship
% in both files' narrative context sections.
%
% The context tuple is CLOSED at arity 4: (P, T, E, S).
% Do not add measurement_basis, beneficiary/victim, or any other arguments.
% Linter Rule 23 enforces context/4.
%
% See: epsilon_invariance_principle.md

% --- Namespace Hooks (Required for loading) ---
:- multifile
    domain_priors:base_extractiveness/2,
    domain_priors:suppression_score/2,
    domain_priors:theater_ratio/2,
    domain_priors:requires_active_enforcement/1,
    narrative_ontology:has_sunset_clause/1,
    narrative_ontology:interval/3,
    narrative_ontology:measurement/5,
    narrative_ontology:constraint_metric/3,
    narrative_ontology:constraint_beneficiary/2,
    narrative_ontology:constraint_victim/2,
    narrative_ontology:constraint_claim/2,
    narrative_ontology:affects_constraint/2,
    narrative_ontology:coordination_type/2,
    constraint_indexing:constraint_classification/3,
    narrative_ontology:constraint_stakeholder/7,
    narrative_ontology:disappearance_verdict/2,
    narrative_ontology:founding_problem_status/2,
    narrative_ontology:omega_variable/3,
    narrative_ontology:cs_story_uid/2,
    narrative_ontology:cs_kernel_codification/2,
    narrative_ontology:cs_authority_grounding/2,
    narrative_ontology:cs_kernel_id/2,
    narrative_ontology:cs_reading_relation/3,
    narrative_ontology:cs_axiom/3,
    narrative_ontology:cs_axiom_status/2,
    narrative_ontology:cs_axiom_grounding/3,
    narrative_ontology:cs_reference_frame/2,
    narrative_ontology:cs_drift_state/3,
    narrative_ontology:cs_created_at/2,
    narrative_ontology:epsilon_provenance/5,
    narrative_ontology:human_readable/2,
    narrative_ontology:topic_domain/2.

/* ==========================================================================
   1. NARRATIVE CONTEXT
   ========================================================================== */

/**
 * CONSTRAINT IDENTIFICATION
 *   constraint_id: constitutional_authority_boundary__coordinate_construction_reading
 *   human_readable: Distributed Constitutional Interpretation Among Three Co-Equal Branches
 *   domain: political/constitutional
 *
 * SUMMARY:
 *   A constitutional order in which the three branches are co-equal
 *   interpreters of one text: the legislature construes the constitution when
 *   it enacts law and shapes jurisdiction, the executive when it enforces or
 *   declines to enforce and asserts its own constitutional objections, the
 *   judiciary when it adjudicates cases, and no branch is authorized to
 *   settle the meaning of the others' constitutional judgments. The
 *   arrangement performs real coordination, settling meaning across branches
 *   that must act together without installing a sovereign interpreter, and it
 *   distributes the costs of unresolved meaning to those outside the
 *   branches: claimants with no final forum, minorities whose protection
 *   depends on which branch prevails, and residents with no interpretive
 *   seat. The authored metrics describe actual operation rather than the
 *   ideal: moderate extraction, moderate suppression, moderate theater.
 *
 * KEY AGENTS:
 *   - legislative_branch: co-interpreter controlling jurisdiction, procedure, and statutory meaning (institutional/constrained)
 *   - executive_branch: co-interpreter through enforcement discretion and non-acquiescence (institutional/constrained)
 *   - judicial_branch: co-interpreter through adjudication, dependent on the other branches for enforcement and jurisdiction (institutional/constrained)
 *   - governing_political_coalitions: select which branch's reading to advance; benefit from forum choice (organized/mobile)
 *   - rights_claimants_without_final_forum: bear the costs of unresolved constitutional meaning (powerless/trapped)
 *   - disfavored_minority_groups: depend on which branch hears their claim; no final arbiter guarantees protection (powerless/trapped)
 *   - movement_actors_outside_formal_branches: excluded from formal interpretation though they historically produce constitutional meaning (organized/constrained)
 *   - noncitizen_and_disenfranchised_residents: subject to the constitution but outside the interpretive conversation (powerless/trapped)
 *   - constitutional_scholars: analytical observers of the arrangement (analytical/analytical)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(constitutional_authority_boundary__coordinate_construction_reading, 0.42).
domain_priors:suppression_score(constitutional_authority_boundary__coordinate_construction_reading, 0.52).
domain_priors:theater_ratio(constitutional_authority_boundary__coordinate_construction_reading, 0.35).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(constitutional_authority_boundary__coordinate_construction_reading, extractiveness, 0.42).
narrative_ontology:constraint_metric(constitutional_authority_boundary__coordinate_construction_reading, suppression_requirement, 0.52).
narrative_ontology:constraint_metric(constitutional_authority_boundary__coordinate_construction_reading, theater_ratio, 0.35).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(constitutional_authority_boundary__coordinate_construction_reading, accessibility_collapse, 0.4).
narrative_ontology:constraint_metric(constitutional_authority_boundary__coordinate_construction_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(constitutional_authority_boundary__coordinate_construction_reading, tangled_rope).
narrative_ontology:human_readable(constitutional_authority_boundary__coordinate_construction_reading, "Distributed Constitutional Interpretation Among Three Co-Equal Branches").
narrative_ontology:topic_domain(constitutional_authority_boundary__coordinate_construction_reading, "political/constitutional").

domain_priors:requires_active_enforcement(constitutional_authority_boundary__coordinate_construction_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(constitutional_authority_boundary__coordinate_construction_reading, '39f8efe5-c667-4b07-acb2-ed0b09d8d927').
narrative_ontology:cs_kernel_codification('39f8efe5-c667-4b07-acb2-ed0b09d8d927', fixed_text).
narrative_ontology:cs_authority_grounding('39f8efe5-c667-4b07-acb2-ed0b09d8d927', distributed).
narrative_ontology:cs_reading_relation('39f8efe5-c667-4b07-acb2-ed0b09d8d927', constitutional_authority_boundary__judicial_supremacy_reading, forecloses).
narrative_ontology:cs_reading_relation('39f8efe5-c667-4b07-acb2-ed0b09d8d927', constitutional_authority_boundary__parliamentary_primacy_reading, coexists_with).
narrative_ontology:cs_axiom('39f8efe5-c667-4b07-acb2-ed0b09d8d927', foundational, no_branch_is_final_interpreter).
narrative_ontology:cs_axiom_status(no_branch_is_final_interpreter, holdable).
narrative_ontology:cs_axiom_grounding('39f8efe5-c667-4b07-acb2-ed0b09d8d927', no_branch_is_final_interpreter, conventional).
narrative_ontology:cs_axiom('39f8efe5-c667-4b07-acb2-ed0b09d8d927', secondary, interbranch_dialogue_generates_constitutional_meaning).
narrative_ontology:cs_axiom_status(interbranch_dialogue_generates_constitutional_meaning, holdable).
narrative_ontology:cs_axiom_grounding('39f8efe5-c667-4b07-acb2-ed0b09d8d927', interbranch_dialogue_generates_constitutional_meaning, empirically_contingent).
narrative_ontology:cs_reference_frame('39f8efe5-c667-4b07-acb2-ed0b09d8d927', three_branch_coordinate_interpretation).
narrative_ontology:cs_drift_state('39f8efe5-c667-4b07-acb2-ed0b09d8d927', contemporary_judicialized_practice, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('39f8efe5-c667-4b07-acb2-ed0b09d8d927', '').
narrative_ontology:cs_kernel_id(constitutional_authority_boundary__coordinate_construction_reading, constitutional_authority_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(constitutional_authority_boundary__coordinate_construction_reading, legislative_branch).
narrative_ontology:constraint_beneficiary(constitutional_authority_boundary__coordinate_construction_reading, executive_branch).
narrative_ontology:constraint_beneficiary(constitutional_authority_boundary__coordinate_construction_reading, judicial_branch).
narrative_ontology:constraint_victim(constitutional_authority_boundary__coordinate_construction_reading, rights_claimants_without_final_forum).
narrative_ontology:constraint_victim(constitutional_authority_boundary__coordinate_construction_reading, disfavored_minority_groups).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(constitutional_authority_boundary__coordinate_construction_reading, governing_political_coalitions).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Enacts the statutes that construe the constitution, controls the courts' jurisdiction, size, and budget, confirms or rejects judicial nominees, and can propose amendments. Its constitutional reading governs its own sphere but cannot bind the other branches' constitutional judgments. It cannot leave the order it helps constitute; its options are to press its reading, override another branch by statute, or acquiesce.
narrative_ontology:constraint_stakeholder(constitutional_authority_boundary__coordinate_construction_reading, legislative_branch, agenda_setter,
    institutional, generational, constrained, national).

% Enforces or declines to enforce constitutional judgments, issues signing statements and constitutional objections, and can refuse to acquiesce in another branch's interpretation. Because a ruling is only operative if the executive enforces it, the executive holds practical authority over whether an interpretation is real. It is bound by the same text and cannot exit; its options are escalation, compliance, or negotiated settlement.
narrative_ontology:constraint_stakeholder(constitutional_authority_boundary__coordinate_construction_reading, executive_branch, agenda_setter,
    institutional, generational, constrained, national).

% Adjudicates constitutional claims and can invalidate legislative and executive acts in the cases before it, but under this arrangement its rulings do not bind the other branches' independent constitutional judgment. It has the most developed interpretive apparatus and the least control over whether its interpretations are enforced; it depends on the other branches for jurisdiction, appointments, and compliance.
narrative_ontology:constraint_stakeholder(constitutional_authority_boundary__coordinate_construction_reading, judicial_branch, agenda_setter,
    institutional, generational, constrained, national).

% Organized coalitions that win control of branches and choose where to advance their constitutional reading. They benefit from the multiple-venue structure: a reading defeated in one branch can be pursued in another, and constitutional ambiguity gives them room to reward allies and punish opponents. Their mobility lets them shift forum as their control changes.
narrative_ontology:constraint_stakeholder(constitutional_authority_boundary__coordinate_construction_reading, governing_political_coalitions, beneficiary,
    organized, biographical, mobile, national).

% Individuals asserting constitutional rights who discover that no branch owes them a final answer: a favorable ruling can be undone by executive non-enforcement or legislative revision, and an unfavorable one can be ignored by a sympathetic executive. They bear the costs of forum uncertainty, delay, and unresolved meaning. Leaving the constitutional order is not a realistic option, so they must litigate where jurisdiction exists.
narrative_ontology:constraint_stakeholder(constitutional_authority_boundary__coordinate_construction_reading, rights_claimants_without_final_forum, payer,
    powerless, biographical, trapped, national).

% Groups whose constitutional protections depend on which branch prevails. Because no branch is final, a protective judicial interpretation can be left unenforced or trimmed by the legislature, and their claims have the fewest institutional sponsors. They bear the generational costs of unresolved meaning and face the highest costs of exit.
narrative_ontology:constraint_stakeholder(constitutional_authority_boundary__coordinate_construction_reading, disfavored_minority_groups, payer,
    powerless, generational, trapped, national).

% Organized movements that produce constitutional meaning through contestation outside the three branches. They would object that interpretation is coordinated only among officeholders, but they have no formal seat in the conversation; their influence runs through elections, pressure, and litigation sponsorship rather than through interpretation.
narrative_ontology:constraint_stakeholder(constitutional_authority_boundary__coordinate_construction_reading, movement_actors_outside_formal_branches, excluded,
    organized, generational, constrained, national).

% Persons subject to the constitutional order who have no formal voice in its interpretation: noncitizens, the disenfranchised, the institutionalized. They bear the constraints of the order without an interpretive seat and cannot leave it.
narrative_ontology:constraint_stakeholder(constitutional_authority_boundary__coordinate_construction_reading, noncitizen_and_disenfranchised_residents, excluded,
    powerless, biographical, trapped, national).

% Analytical observers who reconstruct the arrangement's structure, dispute whether it operates as coordinate construction or as judicial supremacy with a coordinate gloss, and supply the vocabulary in which the branches justify their readings. They neither collect the extraction nor bear its costs directly.
narrative_ontology:constraint_stakeholder(constitutional_authority_boundary__coordinate_construction_reading, constitutional_scholars, observer,
    analytical, generational, analytical, national).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Settles constitutional meaning across three branches that must act together on one legal order: each branch resolves the questions arising in its own function (legislation, execution, adjudication) and the others can respond, so a single branch's error is not final and constitutional meaning can be revised through inter-branch practice rather than a sovereign pronouncement.
% TRANSFER_FUNCTION: Moves interpretive authority over constitutional meaning from any single branch (or from the text alone) to the three branches jointly; in operation it moves the costs of unresolved meaning onto claimants, minorities, and persons without an interpretive seat, while the branches and the coalitions that control them retain the discretion.
% ABSENT_VOICES: Movement actors outside the formal branches, noncitizen and disenfranchised residents, and the institutionalized subject would object that interpretation is being coordinated among officeholders only. They are absent from the conversation by design: the arrangement gives interpretive authority to the three branches and to no one else.
% DISAPPEARANCE_RATIONALE: If the arrangement vanished overnight, some actor would immediately have to become final: courts, the legislature, or a new arbiter. Litigation strategy, executive enforcement, legislative drafting, and rights protection would all reorganize around the new locus of finality; jurisdiction, appointments, and enforcement relationships among the branches would be renegotiated.
% FOUNDING_PROBLEM: How to settle constitutional meaning without either a sovereign branch whose errors are unanswerable or perpetual uncoordinated disagreement among the branches.
% FOUNDING_PROBLEM_CORROBORATION: The branches attest that the problem is live and that their coordinate practice solves it; outside the branches, constitutional scholars are divided, and rights claimants and minorities attest that the arrangement has shifted the problem rather than solved it, since their claims are coordinated without being resolved. No source outside the benefiting set attests that the founding problem is solved.
narrative_ontology:disappearance_verdict(constitutional_authority_boundary__coordinate_construction_reading, world_rearranges).
narrative_ontology:founding_problem_status(constitutional_authority_boundary__coordinate_construction_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(constitutional_authority_boundary__coordinate_construction_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(constitutional_authority_boundary__coordinate_construction_reading, 'none', 1).
narrative_ontology:epsilon_provenance(constitutional_authority_boundary__coordinate_construction_reading, 0.42, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(constitutional_authority_boundary__coordinate_construction_reading_tests).
:- end_tests(constitutional_authority_boundary__coordinate_construction_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.42) because the arrangement's costs are real but shared, and the branches' interpretive gains rest on a genuine coordination function. Suppression is moderate (0.52): the arrangement does not need to crush interpretive alternatives, since the branches compete over the same text, but it polices who may interpret (standing, justiciability, political question, jurisdiction) and no subject of the order can exit it. Theater is 0.35: inter-branch dialogue is partly functional (statutory overrides, non-acquiescence, appointments, jurisdiction) and partly ritual (opinions no other branch is expected to answer). Accessibility collapse is 0.40: single-arbiter alternatives remain live. Resistance is 0.55: claimants, minorities, and dissenting branches actively contest the distribution. All three time series share one time grid (0, 40, 80, 120, 160, 200, 240); extraction accumulated as the branches jointly expanded constitutional authority, theater rose with judicialization, and suppression requirement hardened with justiciability doctrine before flattening.
 *
 * PERSPECTIVAL GAP:
 *   From the branches' seats the arrangement is coordination: each has a sphere, each is heard, none is dominated. From the claimant and minority seats the same structure is unresolved extraction: no branch owes them a final answer, and the branch that favors them may not be the branch that enforces. The engine computes the per-seat divergence from the structural data; the authored claim does not adjudicate between the seats.
 *
 * DIRECTIONALITY LOGIC:
 *   The three branches sit near the beneficiary end: the arrangement grants them interpretive authority and shields each from the others' finality. Governing coalitions sit near the beneficiary end as well, with mobility that lets them move to a favorable forum. Claimants and minorities sit near the target end: they bear the costs of unresolved meaning and cannot exit. Movement actors and disenfranchised residents sit outside the beneficiary structure, neither collecting nor formally heard, though they bear the order's costs. Scholars occupy the analytical seat.
 *
 * MANDATROPHY ANALYSIS:
 *   The tangled-rope classification blocks two misreadings. A pure rope reading would credit the coordination story without accounting for the costs that fall on those outside the branches. A snare reading would require a monopoly beneficiary, and there is none: interpretive authority is distributed and governing coalitions rotate. The tangled rope holds both facts, a genuine coordination function and asymmetric extraction maintained by active enforcement of the boundary of who may interpret. The arrangement is not inert: its function has not atrophied into theater (0.35), and inter-branch contestation remains real (resistance 0.55).
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    distributed_authority_vs_judicial_primacy,
    'Does the arrangement operate as designed, distributed interpretation, or has practice converged on judicial supremacy despite the coordinate reading?',
    'Measure executive non-acquiescence to judicial rulings, congressional overrides and jurisdiction-stripping attempts, and lower-court resistance across the interval.',
    'If practice is effectively judicial supremacy, the extraction concentrates in the judicial seat rather than being distributed, and the arrangement''s coordination story is largely theatrical.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(distributed_authority_vs_judicial_primacy, empirical, 'Whether distributed interpretation survives in practice or has collapsed into one branch''s primacy.').

omega_variable(
    rights_cost_of_no_final_arbiter,
    'Do rights claimants and disfavored minorities fare worse under distributed interpretation than under a single final arbiter?',
    'Comparative analysis of rights outcomes across systems with different finality structures, plus within-system study of cases where the branches disagreed.',
    'If worse, the extraction borne by the powerless is higher than the moderate base extractiveness suggests, and suppression is partly internalized by claimants who cannot obtain final relief.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(rights_cost_of_no_final_arbiter, empirical, 'Whether the absence of a final forum costs rights protection.').

omega_variable(
    coordination_or_cover,
    'Is distributed interpretation a genuine coordination mechanism for constitutional meaning, or a cover under which three institutions expand their collective authority?',
    'Compare outcomes for those outside the branches under distributed interpretation against outcomes under a single arbiter; if the coordination function is real, they should differ.',
    'If cover, the tangled rope is a snare with the branches as a collective beneficiary; if genuine, the moderate extraction is the price of a real coordination good.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(coordination_or_cover, conceptual, 'Whether the coordination story is genuine or cover.').

omega_variable(
    kernel_reading_location,
    'Where is the disagreement between this reading and its sibling readings located, and what would a sibling reading change structurally?',
    'Compare structural fields across the readings: the locus of final interpretive authority (none, courts, legislature) determines the beneficiary set and each branch''s directionality.',
    'Judicial supremacy would concentrate the beneficiary seat in the judiciary and raise extraction from the political branches; parliamentary primacy would concentrate it in the legislature. The kernel''s classification depends on which reading the institutional configuration instantiates.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Kernel contest location: the locus of final interpretive authority.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(constitutional_authority_boundary__coordinate_construction_reading, 0, 240).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(cons_tr_t0, constitutional_authority_boundary__coordinate_construction_reading, theater_ratio, 0, 0.15).
narrative_ontology:measurement(cons_tr_t40, constitutional_authority_boundary__coordinate_construction_reading, theater_ratio, 40, 0.2).
narrative_ontology:measurement(cons_tr_t80, constitutional_authority_boundary__coordinate_construction_reading, theater_ratio, 80, 0.26).
narrative_ontology:measurement(cons_tr_t120, constitutional_authority_boundary__coordinate_construction_reading, theater_ratio, 120, 0.31).
narrative_ontology:measurement(cons_tr_t160, constitutional_authority_boundary__coordinate_construction_reading, theater_ratio, 160, 0.34).
narrative_ontology:measurement(cons_tr_t200, constitutional_authority_boundary__coordinate_construction_reading, theater_ratio, 200, 0.36).
narrative_ontology:measurement(cons_tr_t240, constitutional_authority_boundary__coordinate_construction_reading, theater_ratio, 240, 0.35).

% Extraction over time
narrative_ontology:measurement(cons_be_t0, constitutional_authority_boundary__coordinate_construction_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(cons_be_t40, constitutional_authority_boundary__coordinate_construction_reading, base_extractiveness, 40, 0.34).
narrative_ontology:measurement(cons_be_t80, constitutional_authority_boundary__coordinate_construction_reading, base_extractiveness, 80, 0.38).
narrative_ontology:measurement(cons_be_t120, constitutional_authority_boundary__coordinate_construction_reading, base_extractiveness, 120, 0.41).
narrative_ontology:measurement(cons_be_t160, constitutional_authority_boundary__coordinate_construction_reading, base_extractiveness, 160, 0.43).
narrative_ontology:measurement(cons_be_t200, constitutional_authority_boundary__coordinate_construction_reading, base_extractiveness, 200, 0.43).
narrative_ontology:measurement(cons_be_t240, constitutional_authority_boundary__coordinate_construction_reading, base_extractiveness, 240, 0.42).

% Suppression requirement over time
narrative_ontology:measurement(cons_su_t0, constitutional_authority_boundary__coordinate_construction_reading, suppression_requirement, 0, 0.35).
narrative_ontology:measurement(cons_su_t40, constitutional_authority_boundary__coordinate_construction_reading, suppression_requirement, 40, 0.39).
narrative_ontology:measurement(cons_su_t80, constitutional_authority_boundary__coordinate_construction_reading, suppression_requirement, 80, 0.44).
narrative_ontology:measurement(cons_su_t120, constitutional_authority_boundary__coordinate_construction_reading, suppression_requirement, 120, 0.48).
narrative_ontology:measurement(cons_su_t160, constitutional_authority_boundary__coordinate_construction_reading, suppression_requirement, 160, 0.51).
narrative_ontology:measurement(cons_su_t200, constitutional_authority_boundary__coordinate_construction_reading, suppression_requirement, 200, 0.53).
narrative_ontology:measurement(cons_su_t240, constitutional_authority_boundary__coordinate_construction_reading, suppression_requirement, 240, 0.52).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(constitutional_authority_boundary__coordinate_construction_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(constitutional_authority_boundary__coordinate_construction_reading, judicial_supremacy_reading).
narrative_ontology:affects_constraint(constitutional_authority_boundary__coordinate_construction_reading, parliamentary_primacy_reading).

% DUAL FORMULATION NOTE:
% Family: constitutional_authority_boundary. This story is the coordinate_construction_reading; sibling readings locate final interpretive authority in courts or in the legislature. Edges record family membership, not causal influence.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

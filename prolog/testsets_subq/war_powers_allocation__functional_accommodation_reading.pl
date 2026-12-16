% ============================================================================
% CONSTRAINT STORY: war_powers_allocation__functional_accommodation_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_war_powers_allocation__functional_accommodation_reading, []).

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
    narrative_ontology:stakeholder_secondary_role/3,
    narrative_ontology:disappearance_verdict/2,
    narrative_ontology:founding_problem_status/2,
    narrative_ontology:stakeholder_gain_flow/2,
    narrative_ontology:fixing_cost_class/2,
    narrative_ontology:omega_variable/3,
    narrative_ontology:cs_story_uid/2,
    narrative_ontology:cs_kernel_codification/2,
    narrative_ontology:cs_authority_grounding/2,
    narrative_ontology:cs_interpretation_layer_present/1,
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
 *   constraint_id: war_powers_allocation__functional_accommodation_reading
 *   human_readable: War Powers Allocation: Functional Accommodation Reading
 *   domain: constitutional_law/separation_of_powers
 *
 * SUMMARY:
 *   The war powers kernel is the constitutional commitment that assigns the
 *   initiation and conduct of hostilities between Congress and the president.
 *   This story is the functional_accommodation_reading: the allocation is
 *   context-dependent, with unilateral executive action legitimate against
 *   imminent threats and congressional authorization required for prolonged
 *   campaigns. The reading treats the zone between those poles not as a
 *   defect but as the operative mechanism: both branches claim authority
 *   there, and the boundary is settled by accommodation rather than
 *   adjudication. The constraint's extractiveness is itself
 *   context-dependent: low where the classification is clear (a defensive
 *   response, a declared war), high where it is not, because in the ambiguous
 *   zone the branch that acts first sets the facts and the other branch must
 *   react. Per the epsilon-invariance principle this is one constraint of a
 *   three-member family (siblings: congressional_primacy_reading,
 *   inherent_executive_reading), each with its own epsilon; it is assessed
 *   against the standing arrangement, not against the reform it would
 *   recommend.
 *
 * KEY AGENTS:
 *   - executive_branch_presidency: Primary beneficiary and agenda setter (institutional/arbitrage) - administers the arrangement and collects discretion
 *   - incumbent_legislators: Beneficiary (powerful/constrained) - collect political flexibility from ambiguity
 *   - congress_as_institution: Payer and secondary agenda setter (institutional/constrained) - loses prerogative while remaining the authorizing body
 *   - deployed_service_members: Payer (powerless/constrained) - bear risk under a disputed legal basis
 *   - civilian_populations_in_theaters: Payer (powerless/trapped) - bear the costs with no seat and no exit
 *   - federal_courts: Excluded (institutional/analytical) - would adjudicate, but doctrine keeps them out
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(war_powers_allocation__functional_accommodation_reading, 0.58).
domain_priors:suppression_score(war_powers_allocation__functional_accommodation_reading, 0.64).
domain_priors:theater_ratio(war_powers_allocation__functional_accommodation_reading, 0.58).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(war_powers_allocation__functional_accommodation_reading, extractiveness, 0.58).
narrative_ontology:constraint_metric(war_powers_allocation__functional_accommodation_reading, suppression_requirement, 0.64).
narrative_ontology:constraint_metric(war_powers_allocation__functional_accommodation_reading, theater_ratio, 0.58).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(war_powers_allocation__functional_accommodation_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(war_powers_allocation__functional_accommodation_reading, resistance, 0.42).

% --- Constraint claim ---
narrative_ontology:constraint_claim(war_powers_allocation__functional_accommodation_reading, tangled_rope).
narrative_ontology:human_readable(war_powers_allocation__functional_accommodation_reading, "War Powers Allocation: Functional Accommodation Reading").
narrative_ontology:topic_domain(war_powers_allocation__functional_accommodation_reading, "constitutional_law/separation_of_powers").

domain_priors:requires_active_enforcement(war_powers_allocation__functional_accommodation_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(war_powers_allocation__functional_accommodation_reading, '1ec1ffe3-152e-4dea-a3bb-611cfba3a1a7').
narrative_ontology:cs_kernel_codification('1ec1ffe3-152e-4dea-a3bb-611cfba3a1a7', fixed_text).
narrative_ontology:cs_authority_grounding('1ec1ffe3-152e-4dea-a3bb-611cfba3a1a7', practice).
narrative_ontology:cs_interpretation_layer_present('1ec1ffe3-152e-4dea-a3bb-611cfba3a1a7').
narrative_ontology:cs_reading_relation('1ec1ffe3-152e-4dea-a3bb-611cfba3a1a7', war_powers_allocation__congressional_primacy_reading, influences).
narrative_ontology:cs_reading_relation('1ec1ffe3-152e-4dea-a3bb-611cfba3a1a7', war_powers_allocation__inherent_executive_reading, forecloses).
narrative_ontology:cs_axiom('1ec1ffe3-152e-4dea-a3bb-611cfba3a1a7', foundational, context_dependent_allocation_of_war_powers).
narrative_ontology:cs_axiom_status(context_dependent_allocation_of_war_powers, holdable).
narrative_ontology:cs_axiom_grounding('1ec1ffe3-152e-4dea-a3bb-611cfba3a1a7', context_dependent_allocation_of_war_powers, instrumental).
narrative_ontology:cs_axiom('1ec1ffe3-152e-4dea-a3bb-611cfba3a1a7', foundational, shared_authority_in_the_ambiguity_zone).
narrative_ontology:cs_axiom_status(shared_authority_in_the_ambiguity_zone, holdable).
narrative_ontology:cs_axiom_grounding('1ec1ffe3-152e-4dea-a3bb-611cfba3a1a7', shared_authority_in_the_ambiguity_zone, conventional).
narrative_ontology:cs_axiom('1ec1ffe3-152e-4dea-a3bb-611cfba3a1a7', secondary, political_question_bars_judicial_resolution).
narrative_ontology:cs_axiom_status(political_question_bars_judicial_resolution, overridden).
narrative_ontology:cs_axiom_grounding('1ec1ffe3-152e-4dea-a3bb-611cfba3a1a7', political_question_bars_judicial_resolution, conventional).
narrative_ontology:cs_reference_frame('1ec1ffe3-152e-4dea-a3bb-611cfba3a1a7', shared_branch_accommodation_framework).
narrative_ontology:cs_drift_state('1ec1ffe3-152e-4dea-a3bb-611cfba3a1a7', post_2001_operations_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('1ec1ffe3-152e-4dea-a3bb-611cfba3a1a7', '').
narrative_ontology:cs_kernel_id(war_powers_allocation__functional_accommodation_reading, war_powers_allocation).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(war_powers_allocation__functional_accommodation_reading, executive_branch_presidency).
narrative_ontology:constraint_beneficiary(war_powers_allocation__functional_accommodation_reading, incumbent_legislators).
narrative_ontology:constraint_victim(war_powers_allocation__functional_accommodation_reading, congress_as_institution).
narrative_ontology:constraint_victim(war_powers_allocation__functional_accommodation_reading, deployed_service_members).
narrative_ontology:constraint_victim(war_powers_allocation__functional_accommodation_reading, civilian_populations_in_theaters).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Orders deployments, signs the forty-eight-hour reports, and through the Office of Legal Counsel fixes the meaning of hostilities, imminence, and existing authorizations. In the zone between a defensive response and a sustained campaign it acts first and leaves Congress the burden of reacting. Discretion and legal latitude flow toward it; it cannot leave the arrangement, but it can interpret within it.
narrative_ontology:constraint_stakeholder(war_powers_allocation__functional_accommodation_reading, executive_branch_presidency, agenda_setter,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(war_powers_allocation__functional_accommodation_reading, executive_branch_presidency, beneficiary).

% Can authorize, fund, investigate, or stay silent. The ambiguous zone lets them support operations in rhetoric while avoiding a recorded authorization vote; when a vote is forced, they face electoral cost whichever way they vote. Political flexibility flows to them individually while the institution's collective authority erodes.
narrative_ontology:constraint_stakeholder(war_powers_allocation__functional_accommodation_reading, incumbent_legislators, beneficiary,
    powerful, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(war_powers_allocation__functional_accommodation_reading, incumbent_legislators, agenda_setter).

% Holds the declare-war, authorize, and fund powers, but in the ambiguous zone it is briefed after the fact, its sixty-day clock has never been enforced, and defunding requires veto-proof majorities against ongoing operations. It remains formally the authorizing body while carrying the loss of its constitutional position.
narrative_ontology:constraint_stakeholder(war_powers_allocation__functional_accommodation_reading, congress_as_institution, payer,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(war_powers_allocation__functional_accommodation_reading, congress_as_institution, agenda_setter).

% Execute operations whose legal basis is disputed between the branches. They bear the physical risk, repeated deployments, and legal uncertainty about whether a conflict counts as war for benefits, protections, and treaty purposes. They do not set the authorization question and cannot leave a deployment.
narrative_ontology:constraint_stakeholder(war_powers_allocation__functional_accommodation_reading, deployed_service_members, payer,
    powerless, biographical, constrained, global).

% Live under operations authorized somewhere between two branches and a decades-old statute. They have no standing in the domestic allocation dispute and no exit from the area of operations; the costs reach them as security, displacement, and death. Their voice in the question of who may authorize force is absent by construction.
narrative_ontology:constraint_stakeholder(war_powers_allocation__functional_accommodation_reading, civilian_populations_in_theaters, payer,
    powerless, generational, trapped, regional).

% Would be the natural forum to police the allocation, but standing doctrine, equitable discretion, and a residual political-question instinct keep them out. They signal limits in dicta and dismiss operational challenges, so they observe a structure they decline to adjudicate.
narrative_ontology:constraint_stakeholder(war_powers_allocation__functional_accommodation_reading, federal_courts, excluded,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(war_powers_allocation__functional_accommodation_reading, executive_branch_presidency).
narrative_ontology:fixing_cost_class(war_powers_allocation__functional_accommodation_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Solves a genuine collective-action problem: how to act against an imminent threat fast enough to matter while requiring collective deliberation before sustained war. The reading's claim is that one fixed rule (either branch always decides) performs worse at both tasks than a context-dependent allocation.
% TRANSFER_FUNCTION: Moves discretionary authority to initiate and continue hostilities from Congress toward the executive in the ambiguity zone, and moves the costs of those operations (physical risk, fiscal expense, legal exposure, institutional prerogative) onto service members, populations in the theaters, and the legislative branch.
% ABSENT_VOICES: Civilian populations in the theaters of operation, future generations bearing the fiscal and security consequences, and foreign governments would object to operations decided between two domestic branches; they hold no seat in the authorization conversation and are heard, if at all, through international-law channels. Federal courts are also absent, by their own doctrine.
% DISAPPEARANCE_RATIONALE: Overnight removal would leave either pure executive license or pure legislative paralysis; deployments, the authorization regime, funding patterns, and the legal opinions sustaining ongoing operations would all have to be reorganized immediately, and both branches would scramble to reconstitute a decision procedure.
% FOUNDING_PROBLEM: How to reconcile the need for immediate military response with the republican requirement of collective deliberation before war, in a constitutional text that gives Congress the declare-war power and the president the commander-in-chief role without specifying their boundary.
% FOUNDING_PROBLEM_CORROBORATION: The executive branch attests the problem is live (Office of Legal Counsel opinions continue to justify unilateral response and continued operations). Outside the beneficiary set, historians and constitutional scholars working on historical gloss, the Senate Foreign Relations Committee's war-powers hearings, and the courts' repeated dismissals of operational challenges attest the problem differently: some hold it remains live, others that the imminence exception has swallowed the rule. No resolution among them is recorded.
narrative_ontology:disappearance_verdict(war_powers_allocation__functional_accommodation_reading, world_rearranges).
narrative_ontology:founding_problem_status(war_powers_allocation__functional_accommodation_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(war_powers_allocation__functional_accommodation_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(war_powers_allocation__functional_accommodation_reading, 'none', 1).
narrative_ontology:epsilon_provenance(war_powers_allocation__functional_accommodation_reading, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(war_powers_allocation__functional_accommodation_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(war_powers_allocation__functional_accommodation_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(war_powers_allocation__functional_accommodation_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.58 at the end of the interval because the arrangement's operation in the ambiguous zone transfers discretion to the branch that acts first while the costs land on agents who cannot contest the allocation. Suppression is 0.64: categorical rules are suppressed not mainly by violence but by interpretation (Office of Legal Counsel readings of hostilities), classification, and the practical impossibility of assembling veto-proof majorities against ongoing operations. Theater is 0.58: forty-eight-hour reports, consultations, briefings, and authorization debates are real activities, but a growing share of them do not alter the operative decision, which the executive has already made. Resistance is 0.42: pushback is genuine and recurrent (repeal votes, war-powers litigation, committee hearings) yet has changed little. The three series share one grid (0,10,20,30,40,50, roughly 1973-2023) so no metric is sampled on a different time base: extractiveness rises as the 2001 authorization is stretched across countries and decades; theater rises as reporting multiplied while operative decisions stayed executive; suppression requirement rises as legal interpretation and information asymmetry narrowed Congress's options. This reading's own judgment is that the coordination function is real and the extraction is the price of the ambiguous zone; the metrics say the price has risen.
 *
 * PERSPECTIVAL GAP:
 *   The seats diverge structurally. From the presidency the arrangement is a working coordination mechanism it administers under genuine risk and legal constraint; from an individual member it is a shelter from accountability; from Congress as an institution it is an eroded prerogative; from service members and theater populations it is an imposed risk whose legal basis they cannot contest; from the courts it is a matter they are doctrinally barred from deciding. The sharpest split is inside the legislative branch: incumbent_legislators (powerful, beneficiary) and congress_as_institution (institutional, payer) share one nominal power level but experience the same constraint oppositely, which is exactly the same-level actor dynamic the corpus tracks. The engine computes these per-seat classifications from power and exit; the claim here does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   The presidency sits nearest the beneficiary end (d low): it collects discretion, and its arbitrage exit lets it choose the forum and timing of every legal question. Incumbent legislators sit low-to-moderate: they benefit politically but are exposed when votes are forced. Congress as an institution sits beyond symmetric (d high): it pays in prerogative and must spend enforcement capacity to act at all. Service members and theater populations sit nearest the full target end: costs without choice, with the populations held at the highest d because their exit is trapped rather than merely constrained. The courts carry the analytical seat. No per-agent override is authored: the derivation from declared roles and exits already differentiates the seats, and the override set is keyed by power atom, where an institutional override would wrongly collapse the presidency, Congress, and the courts into one value. If overrides were keyed per seat, the presidency's d would be raised modestly to reflect that it too is bound by the arrangement it administers.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate question is whether the founding problem (rapid response vs. deliberation) is still live. The stakeholders disagree, which is why founding_problem_status is contested rather than dead: the executive attests threats are ongoing and speed is decisive; members, scholars, and the courts' dismissals attest that the imminence exception has swallowed the rule. The classification is not piton: a piton has no concentrated beneficiary, and here both the presidency and individual members collect from the arrangement and are invested in maintaining it. Nor is it snare: the coordination function is genuine, not a cover story, even where extraction rides on it. The mismatch consumer should note that if the founding problem were ruled dead while the world would rearrange on disappearance, the arrangement would read as capture rather than accommodation; contested is the honest current state, not a hedge.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_identity,
    'This constraint is one reading (functional_accommodation_reading) of kernel war_powers_allocation; how much of its measured extractiveness belongs to the kernel itself rather than to this reading''s framing?',
    'Generate the sibling readings (congressional_primacy_reading, inherent_executive_reading) as separate epsilon-invariant stories and compare their extractiveness, beneficiary sets, and suppression metrics on the same interval.',
    'If the three readings converge on the same epsilon and beneficiary structure, the kernel contest is rhetorical rather than structural; if they diverge, the divergence locates the contested element.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_identity, conceptual, 'Reading-relative vs. kernel-relative extractiveness.').

omega_variable(
    sibling_structural_delta,
    'What would a sibling reading change structurally: the existence of the authorization requirement, the burden of proof between the branches, or only the boundary of the ambiguity zone?',
    'Axiom-level comparison across the family: check whether the disagreement is located in a boundary parameter (empirical) or in a foundational axiom (normative).',
    'A boundary-only disagreement is resolvable by case analysis; an axiom-level disagreement means the readings are not commensurable and the kernel contest has no empirical resolution.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(sibling_structural_delta, conceptual, 'Where the disagreement among readings is structurally located.').

omega_variable(
    gray_zone_boundary_indeterminacy,
    'Where is the legal boundary between an imminent-threat response and a prolonged campaign requiring authorization: a sixty-day clock, a ninety-day practice, the intensity of hostilities, or the geographic scope?',
    'Consistent case analysis of operations near the boundary (1999 Kosovo, 2011 Libya, 2014-present Syria) under each candidate test, comparing what each test classifies as unauthorized.',
    'A narrower boundary raises effective extractiveness (more operations fall in the unauthorized zone); a wider boundary lowers it and strengthens the reading''s coordination account.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(gray_zone_boundary_indeterminacy, empirical, 'Indeterminacy of the imminence/duration boundary.').

omega_variable(
    suppression_mechanism_ambiguity,
    'Is the suppression of Congress''s categorical authority structural (legal doctrine, classified information asymmetry, no enforceable remedies) or strategic (individual members rationally avoid accountability votes)?',
    'Compare member behavior when a vote is forced (authorization amendments, repeal votes) against behavior when it is not; if members vote to constrain when forced but never force votes, the mechanism is strategic.',
    'If structural, remedies are institutional (statutory reform, judicial review); if strategic, the paying institution imposes the arrangement on itself and the remedy is electoral.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_ambiguity, empirical, 'Structural vs. strategic sources of legislative suppression.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(war_powers_allocation__functional_accommodation_reading, 0, 50).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(war__tr_t0, war_powers_allocation__functional_accommodation_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(war__tr_t10, war_powers_allocation__functional_accommodation_reading, theater_ratio, 10, 0.28).
narrative_ontology:measurement(war__tr_t20, war_powers_allocation__functional_accommodation_reading, theater_ratio, 20, 0.36).
narrative_ontology:measurement(war__tr_t30, war_powers_allocation__functional_accommodation_reading, theater_ratio, 30, 0.44).
narrative_ontology:measurement(war__tr_t40, war_powers_allocation__functional_accommodation_reading, theater_ratio, 40, 0.52).
narrative_ontology:measurement(war__tr_t50, war_powers_allocation__functional_accommodation_reading, theater_ratio, 50, 0.58).

% Extraction over time
narrative_ontology:measurement(war__be_t0, war_powers_allocation__functional_accommodation_reading, base_extractiveness, 0, 0.32).
narrative_ontology:measurement(war__be_t10, war_powers_allocation__functional_accommodation_reading, base_extractiveness, 10, 0.38).
narrative_ontology:measurement(war__be_t20, war_powers_allocation__functional_accommodation_reading, base_extractiveness, 20, 0.44).
narrative_ontology:measurement(war__be_t30, war_powers_allocation__functional_accommodation_reading, base_extractiveness, 30, 0.5).
narrative_ontology:measurement(war__be_t40, war_powers_allocation__functional_accommodation_reading, base_extractiveness, 40, 0.55).
narrative_ontology:measurement(war__be_t50, war_powers_allocation__functional_accommodation_reading, base_extractiveness, 50, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(war__su_t0, war_powers_allocation__functional_accommodation_reading, suppression_requirement, 0, 0.36).
narrative_ontology:measurement(war__su_t10, war_powers_allocation__functional_accommodation_reading, suppression_requirement, 10, 0.44).
narrative_ontology:measurement(war__su_t20, war_powers_allocation__functional_accommodation_reading, suppression_requirement, 20, 0.5).
narrative_ontology:measurement(war__su_t30, war_powers_allocation__functional_accommodation_reading, suppression_requirement, 30, 0.56).
narrative_ontology:measurement(war__su_t40, war_powers_allocation__functional_accommodation_reading, suppression_requirement, 40, 0.6).
narrative_ontology:measurement(war__su_t50, war_powers_allocation__functional_accommodation_reading, suppression_requirement, 50, 0.64).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(war_powers_allocation__functional_accommodation_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(war_powers_allocation__functional_accommodation_reading, war_powers_allocation__congressional_primacy_reading).
narrative_ontology:affects_constraint(war_powers_allocation__functional_accommodation_reading, war_powers_allocation__inherent_executive_reading).

% DUAL FORMULATION NOTE:
% This story is one member of the war_powers_allocation kernel family. The kernel is a single constitutional commitment (the allocation of war powers) that the three readings instantiate differently: congressional primacy, functional accommodation, inherent executive authority. Under the epsilon-invariance principle they are separate constraints with separate epsilon values, linked here rather than averaged into one story.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

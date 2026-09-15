% ============================================================================
% CONSTRAINT STORY: temple_sacrifice_obligation__messianic_suspension__base_d3
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_temple_sacrifice_obligation__messianic_suspension__base_d3, []).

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
    narrative_ontology:constraint_vindicates/2,
    constraint_indexing:constraint_classification/3,
    narrative_ontology:disappearance_verdict/2,
    narrative_ontology:founding_problem_status/2,
    domain_priors:emerges_naturally/1,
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
 *   constraint_id: temple_sacrifice_obligation__messianic_suspension__base_d3
 *   human_readable: Temple Sacrifice Obligation: Messianic Suspension Reading
 *   domain: religious/halakhic
 *
 * SUMMARY:
 *   This constraint represents the halakhic position that the obligation to
 *   perform Temple sacrifices is suspended, not fulfilled or violated,
 *   pending the messianic restoration of the Temple. Under this reading,
 *   study of sacrificial law is neither compliance with the obligation nor
 *   preparation for its fulfillment, but an act of maintaining sacred
 *   knowledge in wait for a future restoration. The authority structure
 *   defers adjudication entirely to a future messianic event, resulting in
 *   negligible extraction and suppression in the present. The constraint
 *   functions as a doctrinal placeholder with no current operational impact
 *   on agents.
 *
 * KEY AGENTS:
 *   - analytical_observer: Traditional halakhic authorities who uphold the suspension doctrine as the correct interpretation of Torah in absence of Temple
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(temple_sacrifice_obligation__messianic_suspension__base_d3, 0.02).
domain_priors:suppression_score(temple_sacrifice_obligation__messianic_suspension__base_d3, 0.01).
domain_priors:theater_ratio(temple_sacrifice_obligation__messianic_suspension__base_d3, 0.05).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__base_d3, extractiveness, 0.02).
narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__base_d3, suppression_requirement, 0.01).
narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__base_d3, theater_ratio, 0.05).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__base_d3, accessibility_collapse, 0.92).
narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__base_d3, resistance, 0.03).

% --- Constraint claim ---
narrative_ontology:constraint_claim(temple_sacrifice_obligation__messianic_suspension__base_d3, mountain).
narrative_ontology:human_readable(temple_sacrifice_obligation__messianic_suspension__base_d3, "Temple Sacrifice Obligation: Messianic Suspension Reading").
narrative_ontology:topic_domain(temple_sacrifice_obligation__messianic_suspension__base_d3, "religious/halakhic").

domain_priors:emerges_naturally(temple_sacrifice_obligation__messianic_suspension__base_d3).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(temple_sacrifice_obligation__messianic_suspension__base_d3, '7b31203c-5d9c-4dc0-a9c8-53cd02ae9b54').
narrative_ontology:cs_kernel_codification('7b31203c-5d9c-4dc0-a9c8-53cd02ae9b54', fixed_text).
narrative_ontology:cs_authority_grounding('7b31203c-5d9c-4dc0-a9c8-53cd02ae9b54', lineage).
narrative_ontology:cs_interpretation_layer_present('7b31203c-5d9c-4dc0-a9c8-53cd02ae9b54').
narrative_ontology:cs_reading_relation('7b31203c-5d9c-4dc0-a9c8-53cd02ae9b54', temple_sacrifice_obligation__study_as_occupation, coexists_with).
narrative_ontology:cs_reading_relation('7b31203c-5d9c-4dc0-a9c8-53cd02ae9b54', temple_sacrifice_obligation__study_as_archiving, coexists_with).
narrative_ontology:cs_axiom('7b31203c-5d9c-4dc0-a9c8-53cd02ae9b54', foundational, obligation_suspended_pending_restoration).
narrative_ontology:cs_axiom_status(obligation_suspended_pending_restoration, holdable).
narrative_ontology:cs_axiom_grounding('7b31203c-5d9c-4dc0-a9c8-53cd02ae9b54', obligation_suspended_pending_restoration, deontological).
narrative_ontology:cs_axiom('7b31203c-5d9c-4dc0-a9c8-53cd02ae9b54', foundational, torah_study_as_knowledge_maintenance).
narrative_ontology:cs_axiom_status(torah_study_as_knowledge_maintenance, holdable).
narrative_ontology:cs_axiom_grounding('7b31203c-5d9c-4dc0-a9c8-53cd02ae9b54', torah_study_as_knowledge_maintenance, instrumental).
narrative_ontology:cs_reference_frame('7b31203c-5d9c-4dc0-a9c8-53cd02ae9b54', temple_intact_obligation_active).
narrative_ontology:cs_drift_state('7b31203c-5d9c-4dc0-a9c8-53cd02ae9b54', post_destruction_rabbinic_reformulation, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('7b31203c-5d9c-4dc0-a9c8-53cd02ae9b54', '').
narrative_ontology:cs_kernel_id(temple_sacrifice_obligation__messianic_suspension__base_d3, temple_sacrifice_obligation).

% --- Structural relationships ---
narrative_ontology:constraint_vindicates(temple_sacrifice_obligation__messianic_suspension__base_d3, messianic_restoration_doctrine).
narrative_ontology:constraint_vindicates(temple_sacrifice_obligation__messianic_suspension__base_d3, torah_study_as_sacred_maintenance).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Stakeholders authored EMPTY (Pattern-5: an explicit assertion that no
% entity's arrangements depend on this constraint — paired with the
% world_unchanged verdict below, enforced by the schema).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: None — the constraint does not coordinate any action in the present; it holds knowledge and intent in abeyance.
% TRANSFER_FUNCTION: No transfer occurs — the obligation is suspended, not transubstantiated into study or other activity.
% ABSENT_VOICES: None — there are no parties to the constraint; all agents are analytical observers of the doctrinal structure.
% DISAPPEARANCE_RATIONALE: If the constraint vanished overnight, no practical change would occur in religious practice or communal life, as no one is currently obligated to perform sacrifices or penalized for non-performance. The knowledge of sacrificial law would remain accessible in texts, but its suspension status would be unknown.
% FOUNDING_PROBLEM: The absence of the Temple renders the biblically mandated sacrificial service impossible to perform, creating a gap between divine command and material capacity.
% FOUNDING_PROBLEM_CORROBORATION: External corroboration comes from historical and archaeological consensus that the Temple in Jerusalem has not stood since 70 CE, and no functioning sacrificial service exists on the Temple Mount today.
narrative_ontology:disappearance_verdict(temple_sacrifice_obligation__messianic_suspension__base_d3, world_unchanged).
narrative_ontology:founding_problem_status(temple_sacrifice_obligation__messianic_suspension__base_d3, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(temple_sacrifice_obligation__messianic_suspension__base_d3, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(temple_sacrifice_obligation__messianic_suspension__base_d3, 'none', 1).
narrative_ontology:epsilon_provenance(temple_sacrifice_obligation__messianic_suspension__base_d3, 0.02, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(temple_sacrifice_obligation__messianic_suspension__base_d3_tests).

% OQ-194: diagnostic probe, NOT a gate. Failure here means the authored
% mountain claim diverges from the story's computed metrics (claim != actual
% is the DR core) -- contested/extractive territory, not a regression. Bars
% (E=<0.25, S=<0.05, AC>=0.85, R=<0.15) are hardcoded; recalibration -> OQ-48.
test(mountain_threshold_validation) :-
    config:param(extractiveness_metric_name, ExtMetricName),
    narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__base_d3, ExtMetricName, E),
    domain_priors:suppression_score(temple_sacrifice_obligation__messianic_suspension__base_d3, S),
    E =< 0.25,
    S =< 0.05.

test(nl_profile_validation) :-
    domain_priors:emerges_naturally(temple_sacrifice_obligation__messianic_suspension__base_d3),
    narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__base_d3, accessibility_collapse, AC),
    narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__base_d3, resistance, R),
    AC >= 0.85,
    R =< 0.15.

:- end_tests(temple_sacrifice_obligation__messianic_suspension__base_d3_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is near-zero (0.02) because no one bears costs or confers benefits from the constraint in the present — the obligation is suspended, not active. Suppression is minimal (0.01) as there are no enforced demands or penalties for non-performance. Theater ratio is low (0.05) because there is minimal performative activity around the constraint; study is pursued for its own sake, not as a proxy for sacrifice. Accessibility collapse is high (0.92) because the sacrificial system, as a divinely ordained structure, leaves no functional alternatives once its theological premises are accepted. Resistance is negligible (0.03) because the constraint imposes no active demands that would provoke opposition.
 *
 * PERSPECTIVAL GAP:
 *   There is no perspectival gap because the constraint has no active operation; all seats (analytical only) experience it identically as a dormant doctrinal claim with no present-day consequences.
 *
 * DIRECTIONALITY LOGIC:
 *   There are no beneficiaries or victims in the present — the constraint extracts nothing and imposes no costs. All agents are analytical observers with neutral directionality, as the constraint does not govern active behavior or resource flows.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint avoids mislabeling coordination as extraction by correctly identifying the absence of any coordination function in the present. It is not a Snare because there is no coercion or victim set, and not a Tangled Rope because there is no asymmetric extraction or active enforcement. Its classification as Mountain reflects its status as a structural feature of the halakhic system — a divinely ordained obligation whose applicability is contingent on metaphysical conditions beyond human control.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    messianic_timing_uncertainty,
    'When will the messianic restoration occur, and how will that affect the status of the sacrificial obligation?',
    'Historical or eschatological evidence pointing to a definite timeline for messianic arrival and Temple restoration.',
    'If restoration is imminent, the constraint may transition from suspended to active obligation, increasing extractiveness. If restoration is deemed non-literal or indefinitely deferred, the suspension may become permanent, reinforcing the mountain classification.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(messianic_timing_uncertainty, empirical, 'Uncertainty over the timing and nature of messianic restoration and its impact on halakhic obligation.').

omega_variable(
    study_vs_obligation_relationship,
    'Does study of sacrificial law in the absence of the Temple constitute fulfillment, preparation, or neither of the biblical obligation?',
    'Authoritative halakhic rulings that definitively classify the status of study in relation to the sacrificial obligation.',
    'If study is ruled as fulfillment or preparation, the constraint would gain a coordination or transfer function, increasing its extractiveness. If study is confirmed as neither, the suspension reading holds and the constraint remains inert.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(study_vs_obligation_relationship, conceptual, 'Debate over whether Torah study in the absence of the Temple serves as a substitute for sacrificial obligation.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(temple_sacrifice_obligation__messianic_suspension__base_d3, 70, 2026).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

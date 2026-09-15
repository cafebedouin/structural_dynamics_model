% ============================================================================
% CONSTRAINT STORY: temple_sacrifice_obligation__messianic_suspension__base_d2
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_temple_sacrifice_obligation__messianic_suspension__base_d2, []).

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
    narrative_ontology:suppression_profile/2,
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
 *   constraint_id: temple_sacrifice_obligation__messianic_suspension__base_d2
 *   human_readable: Temple Sacrifice Obligation Suspended Pending Messianic Restoration
 *   domain: religious_studies/halakhic_authority
 *
 * SUMMARY:
 *   The obligation to perform Temple sacrifices is suspended pending
 *   messianic restoration, meaning it is neither fulfilled nor violated. This
 *   reading holds that the suspension is a divinely decreed deferral, not a
 *   human construct, and that the authority structure defers adjudication to
 *   a future restoration event. Study of sacrificial laws is maintained not
 *   as compliance or preparation but as preservation of knowledge-in-waiting,
 *   with no current obligation binding practitioners.
 *
 * KEY AGENTS:
 *   - halakhic_authority_set: institutional/expertise — sets the suspension rule and defers to messianic restoration
 *   - torah_student: moderate/biographical — studies sacrificial law as knowledge-in-waiting, not as active obligation
 *   - messianic_believer: powerful/biographical — awaits restoration but bears no current obligation
 *   - analytical_seat: analytical — observes the structural suspension without identity lock
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(temple_sacrifice_obligation__messianic_suspension__base_d2, 0.05).
domain_priors:suppression_score(temple_sacrifice_obligation__messianic_suspension__base_d2, 0.1).
domain_priors:theater_ratio(temple_sacrifice_obligation__messianic_suspension__base_d2, 0.8).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__base_d2, extractiveness, 0.05).
narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__base_d2, suppression_requirement, 0.1).
narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__base_d2, theater_ratio, 0.8).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__base_d2, accessibility_collapse, 0.9).
narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__base_d2, resistance, 0.05).

% --- Constraint claim ---
narrative_ontology:constraint_claim(temple_sacrifice_obligation__messianic_suspension__base_d2, mountain).
narrative_ontology:human_readable(temple_sacrifice_obligation__messianic_suspension__base_d2, "Temple Sacrifice Obligation Suspended Pending Messianic Restoration").
narrative_ontology:topic_domain(temple_sacrifice_obligation__messianic_suspension__base_d2, "religious_studies/halakhic_authority").

domain_priors:emerges_naturally(temple_sacrifice_obligation__messianic_suspension__base_d2).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(temple_sacrifice_obligation__messianic_suspension__base_d2, '2bc33e23-26a5-4a66-9383-e04d08fca054').
narrative_ontology:cs_kernel_codification('2bc33e23-26a5-4a66-9383-e04d08fca054', fixed_text).
narrative_ontology:cs_authority_grounding('2bc33e23-26a5-4a66-9383-e04d08fca054', lineage).
narrative_ontology:cs_interpretation_layer_present('2bc33e23-26a5-4a66-9383-e04d08fca054').
narrative_ontology:cs_reading_relation('2bc33e23-26a5-4a66-9383-e04d08fca054', temple_sacrifice_obligation__study_as_occupation__base_d1, forecloses).
narrative_ontology:cs_reading_relation('2bc33e23-26a5-4a66-9383-e04d08fca054', temple_sacrifice_obligation__study_as_archiving__base_d3, coexists_with).
narrative_ontology:cs_axiom('2bc33e23-26a5-4a66-9383-e04d08fca054', foundational, obligation_suspended_pending_restoration).
narrative_ontology:cs_axiom_status(obligation_suspended_pending_restoration, holdable).
narrative_ontology:cs_axiom_grounding('2bc33e23-26a5-4a66-9383-e04d08fca054', obligation_suspended_pending_restoration, deontological).
narrative_ontology:cs_axiom('2bc33e23-26a5-4a66-9383-e04d08fca054', foundational, study_as_knowledge_in_waiting).
narrative_ontology:cs_axiom_status(study_as_knowledge_in_waiting, holdable).
narrative_ontology:cs_axiom_grounding('2bc33e23-26a5-4a66-9383-e04d08fca054', study_as_knowledge_in_waiting, instrumental).
narrative_ontology:cs_reference_frame('2bc33e23-26a5-4a66-9383-e04d08fca054', eternal_obligation_framework).
narrative_ontology:cs_drift_state('2bc33e23-26a5-4a66-9383-e04d08fca054', contemporary_halakhic_practice, gap(practice_drift, minor, false)).
narrative_ontology:cs_created_at('2bc33e23-26a5-4a66-9383-e04d08fca054', '').
narrative_ontology:cs_kernel_id(temple_sacrifice_obligation__messianic_suspension__base_d2, temple_sacrifice_obligation).

% --- Structural relationships ---
narrative_ontology:constraint_vindicates(temple_sacrifice_obligation__messianic_suspension__base_d2, future_restoration_of_temple_service).
narrative_ontology:constraint_vindicates(temple_sacrifice_obligation__messianic_suspension__base_d2, halakhic_continuity_principle).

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
% COORDINATION_FUNCTION: None — the obligation is suspended, not active.
% TRANSFER_FUNCTION: None — no transfer occurs while obligation is suspended.
% ABSENT_VOICES: No absent voices — the suspension is universally accepted within the tradition; there is no contested enforcement or beneficiary set to exclude dissent.
% DISAPPEARANCE_RATIONALE: If the suspension rule vanished overnight, no practical change would occur because the Temple does not exist and the obligation cannot be fulfilled; the world remains unchanged as the obligation is already inoperative.
% FOUNDING_PROBLEM: The absence of the Temple renders the biblically mandated sacrifice obligation impossible to fulfill, creating a risk of permanent discontinuity in halakhic practice and knowledge loss.
% FOUNDING_PROBLEM_CORROBORATION: Halakhic authorities across traditions attest that the problem of maintaining sacrificial law in the Temple's absence is live, citing the ongoing study and preservation of sacrificial laws as evidence of communal concern.
narrative_ontology:disappearance_verdict(temple_sacrifice_obligation__messianic_suspension__base_d2, world_unchanged).
narrative_ontology:founding_problem_status(temple_sacrifice_obligation__messianic_suspension__base_d2, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(temple_sacrifice_obligation__messianic_suspension__base_d2, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(temple_sacrifice_obligation__messianic_suspension__base_d2, 'none', 1).
narrative_ontology:epsilon_provenance(temple_sacrifice_obligation__messianic_suspension__base_d2, 0.05, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(temple_sacrifice_obligation__messianic_suspension__base_d2_tests).

% OQ-194: diagnostic probe, NOT a gate. Failure here means the authored
% mountain claim diverges from the story's computed metrics (claim != actual
% is the DR core) -- contested/extractive territory, not a regression. Bars
% (E=<0.25, S=<0.05, AC>=0.85, R=<0.15) are hardcoded; recalibration -> OQ-48.
test(mountain_threshold_validation) :-
    config:param(extractiveness_metric_name, ExtMetricName),
    narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__base_d2, ExtMetricName, E),
    domain_priors:suppression_score(temple_sacrifice_obligation__messianic_suspension__base_d2, S),
    E =< 0.25,
    S =< 0.05.

test(nl_profile_validation) :-
    domain_priors:emerges_naturally(temple_sacrifice_obligation__messianic_suspension__base_d2),
    narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__base_d2, accessibility_collapse, AC),
    narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__base_d2, resistance, R),
    AC >= 0.85,
    R =< 0.15.

:- end_tests(temple_sacrifice_obligation__messianic_suspension__base_d2_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is very low (0.05) because no obligation is currently active — no extraction occurs from practitioners. Suppression is low (0.10) because the suspension is not enforced coercively but accepted as a doctrinal deferral. Theater ratio is high (0.80) because the maintenance of study functions as performative preservation of knowledge-in-waiting rather than active compliance. Accessibility collapse is high (0.90) because the absence of the Temple makes sacrificial practice structurally impossible, collapsing alternatives nearly completely. Resistance is near-zero (0.05) because there is no active obligation to resist — the suspension is non-controversial within the tradition.
 *
 * PERSPECTIVAL GAP:
 *   There is no meaningful perspectival gap because the constraint imposes no active obligations or costs. All seats experience the same structural reality: a suspended obligation with no enforcement, no transfer, and no victim set. The authority structure does not extract; it merely defines the suspension.
 *
 * DIRECTIONALITY LOGIC:
 *   No agents bear costs or receive benefits from an active constraint because the obligation is suspended. The halakhic authority sets the rule but does not benefit from extraction; Torah students study without obligation; messianic believers await restoration without current burden. All agents are structurally neutral or beneficiaries of knowledge preservation, with directionality near the beneficiary end due to the lack of active imposition.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint avoids mislabeling coordination as extraction because there is no active coordination function to extract from — the suspension is a passive deferral, not an arranged exchange. The high theater ratio reflects performative knowledge preservation, not extractive coordination.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    messianic_timing_uncertainty,
    'When will messianic restoration occur, and how does uncertainty about timing affect the lived experience of the suspension?',
    'Historical analysis of messianic expectation cycles and their impact on halakhic practice; observational data on communal readiness and rhetorical emphasis across eras.',
    'If restoration is perceived as imminent, the suspension may feel like active preparation; if distant, it may harden into permanent discontinuity, altering the knowledge-in-waiting framing.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(messianic_timing_uncertainty, empirical, 'Uncertainty in messianic timing affecting the suspension''s experiential status').

omega_variable(
    knowledge_preservation_vs_oblivion,
    'Is the study of sacrificial law maintaining genuine knowledge-in-waiting, or is it gradually becoming archival knowledge with no expectation of future use?',
    'Longitudinal tracking of halakhic discourse: whether study emphasizes practical restoration readiness or historical/archival treatment of sacrificial laws.',
    'If study shifts to archival treatment, the suspension may evolve into a de facto permanent discontinuation, changing the constraint from a deferral to a Snare of forgotten obligation.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(knowledge_preservation_vs_oblivion, conceptual, 'Whether knowledge preservation reflects true future-orientation or archival disengagement').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(temple_sacrifice_obligation__messianic_suspension__base_d2, 0, 2000).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(temp_tr_t0, temple_sacrifice_obligation__messianic_suspension__base_d2, theater_ratio, 0, 0.75).
narrative_ontology:measurement(temp_tr_t500, temple_sacrifice_obligation__messianic_suspension__base_d2, theater_ratio, 500, 0.78).
narrative_ontology:measurement(temp_tr_t1000, temple_sacrifice_obligation__messianic_suspension__base_d2, theater_ratio, 1000, 0.8).
narrative_ontology:measurement(temp_tr_t1500, temple_sacrifice_obligation__messianic_suspension__base_d2, theater_ratio, 1500, 0.79).
narrative_ontology:measurement(temp_tr_t2000, temple_sacrifice_obligation__messianic_suspension__base_d2, theater_ratio, 2000, 0.8).

% Extraction over time
narrative_ontology:measurement(temp_be_t0, temple_sacrifice_obligation__messianic_suspension__base_d2, base_extractiveness, 0, 0.03).
narrative_ontology:measurement(temp_be_t500, temple_sacrifice_obligation__messianic_suspension__base_d2, base_extractiveness, 500, 0.04).
narrative_ontology:measurement(temp_be_t1000, temple_sacrifice_obligation__messianic_suspension__base_d2, base_extractiveness, 1000, 0.05).
narrative_ontology:measurement(temp_be_t1500, temple_sacrifice_obligation__messianic_suspension__base_d2, base_extractiveness, 1500, 0.05).
narrative_ontology:measurement(temp_be_t2000, temple_sacrifice_obligation__messianic_suspension__base_d2, base_extractiveness, 2000, 0.05).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(temple_sacrifice_obligation__messianic_suspension__base_d2, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

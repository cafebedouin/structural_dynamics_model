% ============================================================================
% CONSTRAINT STORY: temple_sacrifice_obligation__messianic_suspension__msun_d3
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_temple_sacrifice_obligation__messianic_suspension__msun_d3, []).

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
 *   constraint_id: temple_sacrifice_obligation__messianic_suspension__msun_d3
 *   human_readable: Temple Sacrifice Obligation - Messianic Suspension
 *   domain: religious_studies
 *
 * SUMMARY:
 *   In Jewish law, the obligation to perform Temple sacrifices is suspended,
 *   not abolished, pending the messianic era and divine restoration of the
 *   Temple. This suspension is not a violation or neglect but a divinely
 *   decreed deferral. Study of sacrifice law occupies a unique status: it is
 *   neither compliance with a current obligation nor preparation for imminent
 *   fulfillment, but the maintenance of a knowledge-in-waiting, preserving
 *   the system's integrity for a future that may never arrive in the
 *   believer's lifetime. The authority structure does not enforce the
 *   obligation; it acknowledges its current impossibility and deflects
 *   adjudication to a future divine act.
 *
 * KEY AGENTS:
 *   - Torah scholars: analytical observers maintaining knowledge-in-waiting
 *   - Observant laity: engaged in study as communal identity preservation, not compliance
 *   - Restorationist activists: advocate for immediate symbolic or structural substitutes
 *   - Radical reformers: reject the sacrificial system's relevance entirely
 *   - Divine authority: the ultimate agenda-setter whose restoration event terminates the suspension
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(temple_sacrifice_obligation__messianic_suspension__msun_d3, 0.03).
domain_priors:suppression_score(temple_sacrifice_obligation__messianic_suspension__msun_d3, 0.08).
domain_priors:theater_ratio(temple_sacrifice_obligation__messianic_suspension__msun_d3, 0.62).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__msun_d3, extractiveness, 0.03).
narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__msun_d3, suppression_requirement, 0.08).
narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__msun_d3, theater_ratio, 0.62).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__msun_d3, accessibility_collapse, 0.15).
narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__msun_d3, resistance, 0.05).

% --- Constraint claim ---
narrative_ontology:constraint_claim(temple_sacrifice_obligation__messianic_suspension__msun_d3, mountain).
narrative_ontology:human_readable(temple_sacrifice_obligation__messianic_suspension__msun_d3, "Temple Sacrifice Obligation - Messianic Suspension").
narrative_ontology:topic_domain(temple_sacrifice_obligation__messianic_suspension__msun_d3, "religious_studies").

domain_priors:emerges_naturally(temple_sacrifice_obligation__messianic_suspension__msun_d3).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(temple_sacrifice_obligation__messianic_suspension__msun_d3, 'fd02d402-949b-4d33-a0a9-eac1dcc75c11').
narrative_ontology:cs_kernel_codification('fd02d402-949b-4d33-a0a9-eac1dcc75c11', fixed_text).
narrative_ontology:cs_authority_grounding('fd02d402-949b-4d33-a0a9-eac1dcc75c11', lineage).
narrative_ontology:cs_interpretation_layer_present('fd02d402-949b-4d33-a0a9-eac1dcc75c11').
narrative_ontology:cs_reading_relation('fd02d402-949b-4d33-a0a9-eac1dcc75c11', temple_sacrifice_obligation__study_as_occupation, forecloses).
narrative_ontology:cs_reading_relation('fd02d402-949b-4d33-a0a9-eac1dcc75c11', temple_sacrifice_obligation__study_as_archiving, coexists_with).
narrative_ontology:cs_axiom('fd02d402-949b-4d33-a0a9-eac1dcc75c11', foundational, divine_suspension_pending_restoration).
narrative_ontology:cs_axiom_status(divine_suspension_pending_restoration, holdable).
narrative_ontology:cs_axiom_grounding('fd02d402-949b-4d33-a0a9-eac1dcc75c11', divine_suspension_pending_restoration, deontological).
narrative_ontology:cs_axiom('fd02d402-949b-4d33-a0a9-eac1dcc75c11', foundational, study_as_knowledge_in_waiting).
narrative_ontology:cs_axiom_status(study_as_knowledge_in_waiting, holdable).
narrative_ontology:cs_axiom_grounding('fd02d402-949b-4d33-a0a9-eac1dcc75c11', study_as_knowledge_in_waiting, deontological).
narrative_ontology:cs_reference_frame('fd02d402-949b-4d33-a0a9-eac1dcc75c11', divine_restoration_framework).
narrative_ontology:cs_drift_state('fd02d402-949b-4d33-a0a9-eac1dcc75c11', contemporary, gap(stable, minor, true)).
narrative_ontology:cs_created_at('fd02d402-949b-4d33-a0a9-eac1dcc75c11', '').
narrative_ontology:cs_kernel_id(temple_sacrifice_obligation__messianic_suspension__msun_d3, temple_sacrifice_obligation).

% --- Structural relationships ---
narrative_ontology:constraint_vindicates(temple_sacrifice_obligation__messianic_suspension__msun_d3, divine_restoration_doctrine).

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
% COORDINATION_FUNCTION: Preserves ritual knowledge and communal identity while awaiting divine restoration, preventing fragmentation of the tradition during prolonged absence of the Temple.
% TRANSFER_FUNCTION: Moves no substantive goods, labor, or status; maintains attention and study toward the sacrificial system without extracting resources from participants.
% ABSENT_VOICES: Radical reformers who reject the sacrificial system entirely and restorationists who demand immediate symbolic substitution are not represented in the maintenance-of-knowledge stance.
% DISAPPEARANCE_RATIONALE: If the suspension lapsed and the obligation reactivated overnight, only those preparing for immediate restoration would act; the broader community engaged in study-as-maintenance would see no change in daily practice, as the obligation remains suspended by divine decree, not human enforcement.
% FOUNDING_PROBLEM: Maintaining the sacrificial system's legal and conceptual integrity during centuries of Temple absence, when physical performance is impossible.
% FOUNDING_PROBLEM_CORROBORATION: External academic historians of religion confirm the problem of sustaining a defunct ritual system without loss of identity or legal continuity is a live concern in traditions with interrupted central shrines.
narrative_ontology:disappearance_verdict(temple_sacrifice_obligation__messianic_suspension__msun_d3, world_unchanged).
narrative_ontology:founding_problem_status(temple_sacrifice_obligation__messianic_suspension__msun_d3, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(temple_sacrifice_obligation__messianic_suspension__msun_d3, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(temple_sacrifice_obligation__messianic_suspension__msun_d3, 'none', 1).
narrative_ontology:epsilon_provenance(temple_sacrifice_obligation__messianic_suspension__msun_d3, 0.03, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(temple_sacrifice_obligation__messianic_suspension__msun_d3_tests).

% OQ-194: diagnostic probe, NOT a gate. Failure here means the authored
% mountain claim diverges from the story's computed metrics (claim != actual
% is the DR core) -- contested/extractive territory, not a regression. Bars
% (E=<0.25, S=<0.05, AC>=0.85, R=<0.15) are hardcoded; recalibration -> OQ-48.
test(mountain_threshold_validation) :-
    config:param(extractiveness_metric_name, ExtMetricName),
    narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__msun_d3, ExtMetricName, E),
    domain_priors:suppression_score(temple_sacrifice_obligation__messianic_suspension__msun_d3, S),
    E =< 0.25,
    S =< 0.05.

test(nl_profile_validation) :-
    domain_priors:emerges_naturally(temple_sacrifice_obligation__messianic_suspension__msun_d3),
    narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__msun_d3, accessibility_collapse, AC),
    narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__msun_d3, resistance, R),
    AC >= 0.85,
    R =< 0.15.

:- end_tests(temple_sacrifice_obligation__messianic_suspension__msun_d3_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is near-zero (0.03) because no resources are extracted from participants; the obligation is not currently binding, so there is no transfer of goods, labor, or status. Suppression is low (0.08) because alternatives to engagement (e.g., studying other topics) are not suppressed—disengagement carries no penalty. Theater ratio is high (0.62) because the study and ritual discourse are performative acts of maintaining readiness, not functional steps toward current compliance. Accessibility collapse is low (0.15) because alternatives to sacrificial study remain open and viable; resistance is minimal (0.05) because the suspension faces no meaningful opposition—it is accepted as divinely ordained.
 *
 * PERSPECTIVAL GAP:
 *   All agents experience the constraint similarly: as a suspended obligation awaiting divine action. There is no divergence between payer and beneficiary seats because no such seats exist—the constraint has no active operation to generate asymmetrical experience. The perspectival gap is between those who view the suspension as temporary (restorationists) and those who see it as potentially permanent (radical reformers), but this is a theological disagreement, not a structural asymmetry in the constraint's operation.
 *
 * DIRECTIONALITY LOGIC:
 *   No agent bears costs or benefits from the constraint as it currently operates: the obligation is suspended, so there is no extraction, no coordination of performance, and no enforcement. All agents are analytical observers with respect to the current constraint, as their engagement (study) is maintenance of preparatory knowledge, not participation in an active obligation. Directionality is universally near 0.5 (symmetric) due to the absence of active governance.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint avoids mandatrophy because its persistence is justified by its transitional nature: it exists solely to bridge the gap to a future restoration event. The explicit sunset clause (termination on 31 December 2031 unless renewed) reinforces its status as a temporary deferral, not a permanent substitute. Were the suspension to lose its connection to a future divine act and become a permanent replacement for performance, it would drift toward piton status—but the messianic framework preserves its transitional character.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    messianic_timeline_uncertainty,
    'Is the messianic restoration a imminent, distant, or uncertain event, and how does this affect the obligation''s status?',
    'Historical and theological analysis of messianic expectation patterns across Jewish traditions, combined with sociological data on belief persistence in deferred promises.',
    'If restoration is seen as imminent, the suspension may function as preparation (leaning toward study_as_occupation); if distant or uncertain, it reinforces knowledge-in-waiting (this reading).',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(messianic_timeline_uncertainty, empirical, 'Whether the messianic restoration is perceived as imminent, distant, or uncertain.').

omega_variable(
    knowledge_maintenance_vs_archiving,
    'Does the study of sacrifice law function as active maintenance of a viable system (knowledge-in-waiting) or as passive preservation of a defunct one (archiving)?',
    'Observational study of whether communities engaging in sacrifice law study also engage in preparatory activities (e.g., ritual training, artifact preparation) or treat the study as purely historical/archival.',
    'If study is coupled with preparatory activities, it supports knowledge-in-waiting; if isolated to historical treatment, it leans toward archiving.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(knowledge_maintenance_vs_archiving, conceptual, 'Whether sacrificial study maintains system viability or preserves historical knowledge.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(temple_sacrifice_obligation__messianic_suspension__msun_d3, 2024, 2031).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(temp_tr_t2024, temple_sacrifice_obligation__messianic_suspension__msun_d3, theater_ratio, 2024, 0.58).
narrative_ontology:measurement(temp_tr_t2026, temple_sacrifice_obligation__messianic_suspension__msun_d3, theater_ratio, 2026, 0.6).
narrative_ontology:measurement(temp_tr_t2028, temple_sacrifice_obligation__messianic_suspension__msun_d3, theater_ratio, 2028, 0.62).
narrative_ontology:measurement(temp_tr_t2030, temple_sacrifice_obligation__messianic_suspension__msun_d3, theater_ratio, 2030, 0.63).
narrative_ontology:measurement(temp_tr_t2031, temple_sacrifice_obligation__messianic_suspension__msun_d3, theater_ratio, 2031, 0.62).

% Extraction over time
narrative_ontology:measurement(temp_be_t2024, temple_sacrifice_obligation__messianic_suspension__msun_d3, base_extractiveness, 2024, 0.02).
narrative_ontology:measurement(temp_be_t2026, temple_sacrifice_obligation__messianic_suspension__msun_d3, base_extractiveness, 2026, 0.03).
narrative_ontology:measurement(temp_be_t2028, temple_sacrifice_obligation__messianic_suspension__msun_d3, base_extractiveness, 2028, 0.03).
narrative_ontology:measurement(temp_be_t2030, temple_sacrifice_obligation__messianic_suspension__msun_d3, base_extractiveness, 2030, 0.04).
narrative_ontology:measurement(temp_be_t2031, temple_sacrifice_obligation__messianic_suspension__msun_d3, base_extractiveness, 2031, 0.03).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(temple_sacrifice_obligation__messianic_suspension__msun_d3, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

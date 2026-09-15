% ============================================================================
% CONSTRAINT STORY: temple_sacrifice_obligation__messianic_suspension__base_d1
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_temple_sacrifice_obligation__messianic_suspension__base_d1, []).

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
 *   constraint_id: temple_sacrifice_obligation__messianic_suspension__base_d1
 *   human_readable: Temple Sacrifice Obligation Suspended Pending Messianic Restoration
 *   domain: religious_law/commitment_systems
 *
 * SUMMARY:
 *   This constraint describes the rabbinic principle that the obligation to
 *   perform Temple sacrifices is suspended (neither fulfilled nor violated)
 *   due to the absence of the Temple, pending messianic restoration. The
 *   authority structure does not extract any benefit from this suspension; it
 *   simply acknowledges the current impossibility of performance. Study of
 *   sacrificial laws is maintained as knowledge-in-waiting, not as compliance
 *   or preparation, but as preservation of divine instruction for a future
 *   restored order. There are no beneficiaries or victims because no
 *   sacrificial regime is currently operative.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(temple_sacrifice_obligation__messianic_suspension__base_d1, 0.05).
domain_priors:suppression_score(temple_sacrifice_obligation__messianic_suspension__base_d1, 0.03).
domain_priors:theater_ratio(temple_sacrifice_obligation__messianic_suspension__base_d1, 0.1).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__base_d1, extractiveness, 0.05).
narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__base_d1, suppression_requirement, 0.03).
narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__base_d1, theater_ratio, 0.1).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__base_d1, accessibility_collapse, 0.9).
narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__base_d1, resistance, 0.02).

% --- Constraint claim ---
narrative_ontology:constraint_claim(temple_sacrifice_obligation__messianic_suspension__base_d1, mountain).
narrative_ontology:human_readable(temple_sacrifice_obligation__messianic_suspension__base_d1, "Temple Sacrifice Obligation Suspended Pending Messianic Restoration").
narrative_ontology:topic_domain(temple_sacrifice_obligation__messianic_suspension__base_d1, "religious_law/commitment_systems").

domain_priors:emerges_naturally(temple_sacrifice_obligation__messianic_suspension__base_d1).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(temple_sacrifice_obligation__messianic_suspension__base_d1, '7c405ab1-3191-4d86-802e-dffb4ff02d11').
narrative_ontology:cs_kernel_codification('7c405ab1-3191-4d86-802e-dffb4ff02d11', fixed_text).
narrative_ontology:cs_authority_grounding('7c405ab1-3191-4d86-802e-dffb4ff02d11', lineage).
narrative_ontology:cs_interpretation_layer_present('7c405ab1-3191-4d86-802e-dffb4ff02d11').
narrative_ontology:cs_reading_relation('7c405ab1-3191-4d86-802e-dffb4ff02d11', temple_sacrifice_obligation__study_as_occupation, forecloses).
narrative_ontology:cs_reading_relation('7c405ab1-3191-4d86-802e-dffb4ff02d11', temple_sacrifice_obligation__study_as_archiving, influences).
narrative_ontology:cs_axiom('7c405ab1-3191-4d86-802e-dffb4ff02d11', foundational, obligation_suspended_by_objective_impossibility).
narrative_ontology:cs_axiom_status(obligation_suspended_by_objective_impossibility, holdable).
narrative_ontology:cs_axiom_grounding('7c405ab1-3191-4d86-802e-dffb4ff02d11', obligation_suspended_by_objective_impossibility, deontological).
narrative_ontology:cs_axiom('7c405ab1-3191-4d86-802e-dffb4ff02d11', foundational, study_as_knowledge_in_waiting).
narrative_ontology:cs_axiom_status(study_as_knowledge_in_waiting, holdable).
narrative_ontology:cs_axiom_grounding('7c405ab1-3191-4d86-802e-dffb4ff02d11', study_as_knowledge_in_waiting, instrumental).
narrative_ontology:cs_reference_frame('7c405ab1-3191-4d86-802e-dffb4ff02d11', temple_functional_framework).
narrative_ontology:cs_drift_state('7c405ab1-3191-4d86-802e-dffb4ff02d11', contemporary_era, gap(authority_erosion, minor, false)).
narrative_ontology:cs_created_at('7c405ab1-3191-4d86-802e-dffb4ff02d11', '').
narrative_ontology:cs_kernel_id(temple_sacrifice_obligation__messianic_suspension__base_d1, temple_sacrifice_obligation).

% --- Structural relationships ---
narrative_ontology:constraint_vindicates(temple_sacrifice_obligation__messianic_suspension__base_d1, torah_as_eternal_norm).
narrative_ontology:constraint_vindicates(temple_sacrifice_obligation__messianic_suspension__base_d1, divine_timing_sovereignty).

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
% COORDINATION_FUNCTION: None — no current obligation requiring coordination
% TRANSFER_FUNCTION: None — no transfer occurring
% ABSENT_VOICES: None — no parties excluded from a non-operational constraint
% DISAPPEARANCE_RATIONALE: If the suspension principle vanished overnight, no practical change would occur since no sacrifice is currently possible; the study of sacrificial law would continue as before.
% FOUNDING_PROBLEM: The absence of a functioning Temple creates a gap between divine command and material possibility
% FOUNDING_PROBLEM_CORROBORATION: External academic consensus in religious studies confirms the historical and ongoing absence of a Temple site suitable for sacrificial service
narrative_ontology:disappearance_verdict(temple_sacrifice_obligation__messianic_suspension__base_d1, world_unchanged).
narrative_ontology:founding_problem_status(temple_sacrifice_obligation__messianic_suspension__base_d1, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(temple_sacrifice_obligation__messianic_suspension__base_d1, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(temple_sacrifice_obligation__messianic_suspension__base_d1, 'none', 1).
narrative_ontology:epsilon_provenance(temple_sacrifice_obligation__messianic_suspension__base_d1, 0.05, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(temple_sacrifice_obligation__messianic_suspension__base_d1_tests).

% OQ-194: diagnostic probe, NOT a gate. Failure here means the authored
% mountain claim diverges from the story's computed metrics (claim != actual
% is the DR core) -- contested/extractive territory, not a regression. Bars
% (E=<0.25, S=<0.05, AC>=0.85, R=<0.15) are hardcoded; recalibration -> OQ-48.
test(mountain_threshold_validation) :-
    config:param(extractiveness_metric_name, ExtMetricName),
    narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__base_d1, ExtMetricName, E),
    domain_priors:suppression_score(temple_sacrifice_obligation__messianic_suspension__base_d1, S),
    E =< 0.25,
    S =< 0.05.

test(nl_profile_validation) :-
    domain_priors:emerges_naturally(temple_sacrifice_obligation__messianic_suspension__base_d1),
    narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__base_d1, accessibility_collapse, AC),
    narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__base_d1, resistance, R),
    AC >= 0.85,
    R =< 0.15.

:- end_tests(temple_sacrifice_obligation__messianic_suspension__base_d1_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The constraint exhibits near-zero extractiveness (0.05) because no one bears costs or gains benefits from a non-operative obligation. Suppression is minimal (0.03) as there is no enforcement mechanism for a suspended duty. Theater ratio is low (0.10) because study is pursued for its own sake, not as performative compliance. Accessibility collapse is very high (0.90) reflecting the inaccessibility of the sacrificial system due to objective material constraints (no Temple), and resistance is near-zero (0.02) because there is no active enforcement to resist.
 *
 * PERSPECTIVAL GAP:
 *   There is no perspectival gap because the constraint produces no differential effects — it is structurally inert for all parties due to the objective absence of the Temple.
 *
 * DIRECTIONALITY LOGIC:
 *   No agent has a structural relationship to this constraint that yields directionality away from 0.5, as there are no beneficiaries or victims to define poles of extraction or subsidy. All agents (scholars, students, lay Jews) experience the constraint symmetrically: they study the laws as preserved knowledge, with no cost or benefit attached to the suspension itself.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint is not afflicted by mandatrophy because it makes no claim to current applicability; its entire purpose is to defer adjudication to a future restoration event, and it contains no mechanism for self-perpetuation beyond passive preservation of texts.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    knowledge_preservation_vs_preparation,
    'Is the study of sacrificial law purely knowledge preservation, or does it implicitly function as preparation for future restoration?',
    'Historical analysis of Jewish communities during periods of Temple absence: if study patterns intensify proximate to messianic movements, it suggests preparatory function; if steady across eras, it supports pure preservation.',
    'If study functions as preparation, the constraint gains weak coordination properties and may shift toward rope classification; if pure preservation, it remains a mountain with knowledge-preservation function.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(knowledge_preservation_vs_preparation, empirical, 'Whether study of suspended obligations is preparatory or purely preservative').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(temple_sacrifice_obligation__messianic_suspension__base_d1, 0, 2000).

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

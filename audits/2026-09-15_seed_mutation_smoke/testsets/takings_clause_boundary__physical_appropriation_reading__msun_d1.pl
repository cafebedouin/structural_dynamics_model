% ============================================================================
% CONSTRAINT STORY: takings_clause_boundary__physical_appropriation_reading__msun_d1
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_takings_clause_boundary__physical_appropriation_reading__msun_d1, []).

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
    narrative_ontology:constraint_stakeholder/7,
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
 *   constraint_id: takings_clause_boundary__physical_appropriation_reading__msun_d1
 *   human_readable: Takings Clause Boundary: Physical Appropriation Reading
 *   domain: constitutional_law/property_rights
 *
 * SUMMARY:
 *   This constraint represents the reading of the Takings Clause that limits
 *   compensation requirements to cases of direct physical seizure or
 *   permanent physical occupation of private property. Under this reading,
 *   regulatory actions that diminish property value or restrict use do not
 *   trigger compensation obligations, preserving broad government regulatory
 *   power. The kernel is the Takings Clause boundary problem; this reading is
 *   the physical appropriation reading. The sunset clause reflects a
 *   documented expiry under the arrangement's own terms: termination on 31
 *   December 2031 unless affirmatively renewed.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(takings_clause_boundary__physical_appropriation_reading__msun_d1, 0.15).
domain_priors:suppression_score(takings_clause_boundary__physical_appropriation_reading__msun_d1, 0.1).
domain_priors:theater_ratio(takings_clause_boundary__physical_appropriation_reading__msun_d1, 0.05).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__msun_d1, extractiveness, 0.15).
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__msun_d1, suppression_requirement, 0.1).
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__msun_d1, theater_ratio, 0.05).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__msun_d1, accessibility_collapse, 0.1).
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__msun_d1, resistance, 0.05).

% --- Constraint claim ---
narrative_ontology:constraint_claim(takings_clause_boundary__physical_appropriation_reading__msun_d1, mountain).
narrative_ontology:human_readable(takings_clause_boundary__physical_appropriation_reading__msun_d1, "Takings Clause Boundary: Physical Appropriation Reading").
narrative_ontology:topic_domain(takings_clause_boundary__physical_appropriation_reading__msun_d1, "constitutional_law/property_rights").

narrative_ontology:has_sunset_clause(takings_clause_boundary__physical_appropriation_reading__msun_d1).
domain_priors:emerges_naturally(takings_clause_boundary__physical_appropriation_reading__msun_d1).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(takings_clause_boundary__physical_appropriation_reading__msun_d1, 'df9c6490-85eb-47b8-98fb-4b43e2185f67').
narrative_ontology:cs_kernel_codification('df9c6490-85eb-47b8-98fb-4b43e2185f67', formalized).
narrative_ontology:cs_authority_grounding('df9c6490-85eb-47b8-98fb-4b43e2185f67', lineage).
narrative_ontology:cs_interpretation_layer_present('df9c6490-85eb-47b8-98fb-4b43e2185f67').
narrative_ontology:cs_reading_relation('df9c6490-85eb-47b8-98fb-4b43e2185f67', takings_clause_boundary__regulatory_takings_reading__msun_d1, coexists_with).
narrative_ontology:cs_reading_relation('df9c6490-85eb-47b8-98fb-4b43e2185f67', takings_clause_boundary__categorical_takings_reading__msun_d1, coexists_with).
narrative_ontology:cs_axiom('df9c6490-85eb-47b8-98fb-4b43e2185f67', foundational, compensation_only_for_physical_appropriation).
narrative_ontology:cs_axiom_status(compensation_only_for_physical_appropriation, holdable).
narrative_ontology:cs_axiom_grounding('df9c6490-85eb-47b8-98fb-4b43e2185f67', compensation_only_for_physical_appropriation, deontological).
narrative_ontology:cs_reference_frame('df9c6490-85eb-47b8-98fb-4b43e2185f67', physical_appropriation_baseline).
narrative_ontology:cs_drift_state('df9c6490-85eb-47b8-98fb-4b43e2185f67', contemporary_regulatory_state, gap(authority_erosion, minor, false)).
narrative_ontology:cs_created_at('df9c6490-85eb-47b8-98fb-4b43e2185f67', '').
narrative_ontology:cs_kernel_id(takings_clause_boundary__physical_appropriation_reading__msun_d1, takings_clause_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(takings_clause_boundary__physical_appropriation_reading__msun_d1, government).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(takings_clause_boundary__physical_appropriation_reading__msun_d1, property_owners).
narrative_ontology:constraint_vindicates(takings_clause_boundary__physical_appropriation_reading__msun_d1, physical_appropriation_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Sets and enforces regulatory policy; bears no compensation obligation for regulatory actions that do not involve physical seizure or permanent occupation of private property. Retains broad power to regulate land use, zoning, and economic activity without triggering the Takings Clause.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__physical_appropriation_reading__msun_d1, government, agenda_setter,
    institutional, generational, arbitrage, national).

% Bear uncompensated losses when regulations diminish property value or restrict use, unless the regulation constitutes a physical appropriation (direct seizure or permanent physical occupation). Exit options are constrained by the high cost of litigation and jurisdictional barriers to challenging regulatory takings.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__physical_appropriation_reading__msun_d1, property_owners, payer,
    moderate, biographical, constrained, national).

% Adjudicates Takings Clause claims, distinguishing between physical appropriations (which trigger compensation) and regulatory actions (which generally do not, unless they meet Penn Central factors in other readings).
narrative_ontology:constraint_stakeholder(takings_clause_boundary__physical_appropriation_reading__msun_d1, judiciary, observer,
    institutional, generational, analytical, national).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Establishes a clear, administrable boundary for when government must compensate property owners for takings, reducing litigation and providing predictability for both government action and private investment.
% TRANSFER_FUNCTION: Shifts the risk of uncompensated loss from government to property owners for regulatory actions that diminish value but do not involve physical seizure or occupation; compensation flows only when government physically takes or permanently occupies property.
% ABSENT_VOICES: Property owners subject to regulatory takings that diminish value but do not involve physical appropriation would object if present; they are excluded from compensation under this reading but are vocal in other readings of the Takings Clause kernel.
% DISAPPEARANCE_RATIONALE: If the physical appropriation boundary vanished overnight, property owners would likely assert compensation claims for a broader range of regulatory actions, increasing litigation and uncertainty for government regulation; government would face greater constraints on its regulatory power, potentially rearranging land-use planning and economic regulation.
% FOUNDING_PROBLEM: Determining when government action constitutes a 'taking' requiring just compensation under the Fifth Amendment, particularly in cases where regulation diminishes property value without physical seizure.
% FOUNDING_PROBLEM_CORROBORATION: Legal scholars and judges outside the government-beneficiary reading (e.g., those advancing regulatory or categorical takings readings) attest that the problem of defining the takings boundary remains live and contested in constitutional doctrine.
narrative_ontology:disappearance_verdict(takings_clause_boundary__physical_appropriation_reading__msun_d1, world_rearranges).
narrative_ontology:founding_problem_status(takings_clause_boundary__physical_appropriation_reading__msun_d1, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(takings_clause_boundary__physical_appropriation_reading__msun_d1, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(takings_clause_boundary__physical_appropriation_reading__msun_d1, 'none', 1).
narrative_ontology:epsilon_provenance(takings_clause_boundary__physical_appropriation_reading__msun_d1, 0.15, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(takings_clause_boundary__physical_appropriation_reading__msun_d1_tests).

% OQ-194: diagnostic probe, NOT a gate. Failure here means the authored
% mountain claim diverges from the story's computed metrics (claim != actual
% is the DR core) -- contested/extractive territory, not a regression. Bars
% (E=<0.25, S=<0.05, AC>=0.85, R=<0.15) are hardcoded; recalibration -> OQ-48.
test(mountain_threshold_validation) :-
    config:param(extractiveness_metric_name, ExtMetricName),
    narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__msun_d1, ExtMetricName, E),
    domain_priors:suppression_score(takings_clause_boundary__physical_appropriation_reading__msun_d1, S),
    E =< 0.25,
    S =< 0.05.

test(nl_profile_validation) :-
    domain_priors:emerges_naturally(takings_clause_boundary__physical_appropriation_reading__msun_d1),
    narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__msun_d1, accessibility_collapse, AC),
    narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__msun_d1, resistance, R),
    AC >= 0.85,
    R =< 0.15.

:- end_tests(takings_clause_boundary__physical_appropriation_reading__msun_d1_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is low (0.15) because compensation is required only in narrow circumstances of physical appropriation, leaving most regulatory actions uncompensated. Suppression is low (0.10) as the constraint does not actively suppress alternatives; property owners retain exit options through litigation and political processes, albeit constrained. Theater ratio is minimal (0.05) as there is little performative activity—the constraint operates as a clear legal boundary. Accessibility collapse is low (0.10) because alternatives (e.g., regulatory challenges, political advocacy) remain largely open. Resistance is low (0.05) as the constraint faces little active opposition from those who benefit from broad regulatory power.
 *
 * PERSPECTIVAL GAP:
 *   From the government's perspective, the constraint enables broad regulatory power without compensation liability—a genuine coordination function providing clarity. From property owners' perspective, the same structure operates as a limitation on redress for regulatory losses, bearing costs without compensation in most cases. The engine computes this divergence from beneficiary/victim declarations and exit options.
 *
 * DIRECTIONALITY LOGIC:
 *   Government is the structural beneficiary (sets regulatory policy, avoids compensation obligations for most actions—d near beneficiary end). Property owners are the targets (bear uncompensated regulatory losses unless physical appropriation occurs—d near target end). The judiciary acts as an analytical observer, interpreting the boundary without extracting or bearing costs. Exit options for property owners are constrained by litigation costs and jurisdictional barriers, but not identity-locked.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint is not mandatrophy-resolved; it retains a clear function in defining the compensation boundary. Its sunset clause (expiry 2031) indicates it is meant to be transitional or subject to renewal, not a permanent fixture. The narrow victim set (only physical appropriation victims) and broad regulatory power for government reflect its design as a boundary rule, not a rent-extracting mechanism.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    natural_law_vs_constructed_boundary,
    'Is the physical appropriation boundary a natural limit of property rights (a Mountain of constitutional structure) or a constructed rule that benefits government by limiting compensation obligations?',
    'Historical analysis of founding-era takings jurisprudence and comparative constitutional analysis of property rights regimes.',
    'If constructed, the constraint''s low extractiveness may mask a beneficiary structure favoring government; if natural, the boundary reflects an inherent limit of governmental power over property.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(natural_law_vs_constructed_boundary, empirical, 'Whether the takings boundary is a natural law or a government-favoring construct').

omega_variable(
    regulatory_takings_pressure,
    'Does persistent regulatory pressure to compensate for value-diminishing actions erode the physical appropriation boundary over time, transforming it into a more extractive constraint?',
    'Longitudinal tracking of compensation claims, judicial interpretations, and legislative proposals expanding takings liability beyond physical appropriation.',
    'If pressure succeeds, the constraint''s extractiveness would rise as more regulatory actions trigger compensation, shifting the balance toward property owners and increasing government costs.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(regulatory_takings_pressure, empirical, 'Whether regulatory takings advocacy will expand compensation obligations').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(takings_clause_boundary__physical_appropriation_reading__msun_d1, 2024, 2031).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(takings_clause_boundary__physical_appropriation_reading__msun_d1_tr_t2024, takings_clause_boundary__physical_appropriation_reading__msun_d1, theater_ratio, 2024, 0.03).
narrative_ontology:measurement(takings_clause_boundary__physical_appropriation_reading__msun_d1_tr_t2026, takings_clause_boundary__physical_appropriation_reading__msun_d1, theater_ratio, 2026, 0.04).
narrative_ontology:measurement(takings_clause_boundary__physical_appropriation_reading__msun_d1_tr_t2028, takings_clause_boundary__physical_appropriation_reading__msun_d1, theater_ratio, 2028, 0.04).
narrative_ontology:measurement(takings_clause_boundary__physical_appropriation_reading__msun_d1_tr_t2030, takings_clause_boundary__physical_appropriation_reading__msun_d1, theater_ratio, 2030, 0.05).
narrative_ontology:measurement(takings_clause_boundary__physical_appropriation_reading__msun_d1_tr_t2031, takings_clause_boundary__physical_appropriation_reading__msun_d1, theater_ratio, 2031, 0.05).

% Extraction over time
narrative_ontology:measurement(takings_clause_boundary__physical_appropriation_reading__msun_d1_be_t2024, takings_clause_boundary__physical_appropriation_reading__msun_d1, base_extractiveness, 2024, 0.12).
narrative_ontology:measurement(takings_clause_boundary__physical_appropriation_reading__msun_d1_be_t2026, takings_clause_boundary__physical_appropriation_reading__msun_d1, base_extractiveness, 2026, 0.13).
narrative_ontology:measurement(takings_clause_boundary__physical_appropriation_reading__msun_d1_be_t2028, takings_clause_boundary__physical_appropriation_reading__msun_d1, base_extractiveness, 2028, 0.14).
narrative_ontology:measurement(takings_clause_boundary__physical_appropriation_reading__msun_d1_be_t2030, takings_clause_boundary__physical_appropriation_reading__msun_d1, base_extractiveness, 2030, 0.15).
narrative_ontology:measurement(takings_clause_boundary__physical_appropriation_reading__msun_d1_be_t2031, takings_clause_boundary__physical_appropriation_reading__msun_d1, base_extractiveness, 2031, 0.15).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(takings_clause_boundary__physical_appropriation_reading__msun_d1, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

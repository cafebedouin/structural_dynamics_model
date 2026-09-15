% ============================================================================
% CONSTRAINT STORY: takings_clause_boundary__physical_appropriation_reading__msun_d3
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-13
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_takings_clause_boundary__physical_appropriation_reading__msun_d3, []).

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
 *   constraint_id: takings_clause_boundary__physical_appropriation_reading__msun_d3
 *   human_readable: Physical Appropriation Reading of Takings Clause Boundary
 *   domain: constitutional_law/property_rights
 *
 * SUMMARY:
 *   This constraint story represents the physical appropriation reading of
 *   the Takings Clause boundary, which holds that only direct physical
 *   seizures or permanent physical occupations of private property trigger
 *   the compensation requirement under the Fifth Amendment. Under this
 *   reading, government regulations that diminish economic value but do not
 *   involve physical appropriation do not require compensation, and property
 *   owners bear such losses as background risk. The kernel is the Takings
 *   Clause boundary itself, with competing readings differing on what
 *   constitutes a taking requiring compensation.
 *
 * KEY AGENTS:
 *   - Government: agenda_setter (institutional/powerless/arbitrage/national) — sets and enforces regulations, pays compensation only for physical appropriation.
 *   - Property owner: payer (organized/biographical/constrained/national) — bears loss when property is physically seized or occupied, triggering compensation; bears regulatory losses as background risk.
 *   - Regulatory target: excluded (powerless/immediate/trapped/local) — subject to value-diminishing regulations without physical appropriation, would object to non-compensated loss but excluded from compensation trigger.
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(takings_clause_boundary__physical_appropriation_reading__msun_d3, 0.15).
domain_priors:suppression_score(takings_clause_boundary__physical_appropriation_reading__msun_d3, 0.2).
domain_priors:theater_ratio(takings_clause_boundary__physical_appropriation_reading__msun_d3, 0.1).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__msun_d3, extractiveness, 0.15).
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__msun_d3, suppression_requirement, 0.2).
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__msun_d3, theater_ratio, 0.1).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__msun_d3, accessibility_collapse, 0.85).
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__msun_d3, resistance, 0.1).

% --- Constraint claim ---
narrative_ontology:constraint_claim(takings_clause_boundary__physical_appropriation_reading__msun_d3, mountain).
narrative_ontology:human_readable(takings_clause_boundary__physical_appropriation_reading__msun_d3, "Physical Appropriation Reading of Takings Clause Boundary").
narrative_ontology:topic_domain(takings_clause_boundary__physical_appropriation_reading__msun_d3, "constitutional_law/property_rights").

narrative_ontology:has_sunset_clause(takings_clause_boundary__physical_appropriation_reading__msun_d3).
domain_priors:emerges_naturally(takings_clause_boundary__physical_appropriation_reading__msun_d3).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(takings_clause_boundary__physical_appropriation_reading__msun_d3, 'e0bf1c45-2794-4c59-8aab-f1981060c079').
narrative_ontology:cs_kernel_codification('e0bf1c45-2794-4c59-8aab-f1981060c079', formalized).
narrative_ontology:cs_authority_grounding('e0bf1c45-2794-4c59-8aab-f1981060c079', lineage).
narrative_ontology:cs_interpretation_layer_present('e0bf1c45-2794-4c59-8aab-f1981060c079').
narrative_ontology:cs_reading_relation('e0bf1c45-2794-4c59-8aab-f1981060c079', takings_clause_boundary__regulatory_takings_reading__msun_d3, influences).
narrative_ontology:cs_reading_relation('e0bf1c45-2794-4c59-8aab-f1981060c079', takings_clause_boundary__categorical_takings_reading__msun_d3, forecloses).
narrative_ontology:cs_axiom('e0bf1c45-2794-4c59-8aab-f1981060c079', foundational, compensation_required_only_for_physical_appropriation).
narrative_ontology:cs_axiom_status(compensation_required_only_for_physical_appropriation, holdable).
narrative_ontology:cs_axiom_grounding('e0bf1c45-2794-4c59-8aab-f1981060c079', compensation_required_only_for_physical_appropriation, deontological).
narrative_ontology:cs_axiom('e0bf1c45-2794-4c59-8aab-f1981060c079', foundational, regulatory_takings_non_compensable_as_background_risk).
narrative_ontology:cs_axiom_status(regulatory_takings_non_compensable_as_background_risk, holdable).
narrative_ontology:cs_axiom_grounding('e0bf1c45-2794-4c59-8aab-f1981060c079', regulatory_takings_non_compensable_as_background_risk, deontological).
narrative_ontology:cs_reference_frame('e0bf1c45-2794-4c59-8aab-f1981060c079', fifth_amendment_original_understanding).
narrative_ontology:cs_drift_state('e0bf1c45-2794-4c59-8aab-f1981060c079', contemporary_regulatory_state, gap(authority_erosion, minor, false)).
narrative_ontology:cs_created_at('e0bf1c45-2794-4c59-8aab-f1981060c079', '').
narrative_ontology:cs_kernel_id(takings_clause_boundary__physical_appropriation_reading__msun_d3, takings_clause_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(takings_clause_boundary__physical_appropriation_reading__msun_d3, government).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(takings_clause_boundary__physical_appropriation_reading__msun_d3, property_owner).
narrative_ontology:constraint_vindicates(takings_clause_boundary__physical_appropriation_reading__msun_d3, takings_clause_compensation_requirement).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Sets and enforces regulations affecting property use; pays compensation only when it directly seizes or permanently occupies private property. Retains broad power to regulate without compensation for regulations that diminish value but do not constitute physical appropriation.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__physical_appropriation_reading__msun_d3, government, agenda_setter,
    institutional, generational, arbitrage, national).

% Bears the loss when government directly seizes or permanently occupies their property, triggering compensation requirement. For regulatory actions that diminish economic value but do not involve physical appropriation, bears the loss as background risk without compensation entitlement.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__physical_appropriation_reading__msun_d3, property_owner, payer,
    organized, biographical, constrained, national).

% Subject to government regulation that diminishes economic value but does not constitute physical appropriation; would object to bearing the loss without compensation but is not included in the compensation-triggering set under this reading.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__physical_appropriation_reading__msun_d3, regulatory_target, excluded,
    powerless, immediate, trapped, local).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Establishes a clear boundary for when government must compensate private property owners for takings, reducing litigation and providing predictability.
% TRANSFER_FUNCTION: Moves the requirement to pay compensation from government to property owners only in cases of direct physical seizure or permanent physical occupation; regulatory takings that diminish value remain non-compensable.
% ABSENT_VOICES: Regulatory targets who suffer economic loss from regulations that do not involve physical appropriation would object to bearing the loss without compensation but are excluded from the compensation requirement under this reading.
% DISAPPEARANCE_RATIONALE: If the physical appropriation boundary vanished overnight, governments would face compensation claims for a much broader range of regulations, leading to significant fiscal exposure and likely causing a rollback of many regulatory programs or a shift to alternative policy instruments.
% FOUNDING_PROBLEM: Determining when government actions affecting private property require compensation under the Takings Clause of the Fifth Amendment.
% FOUNDING_PROBLEM_CORROBORATION: Property rights advocacy groups and economic analysts outside the government beneficiary set attest that the founding problem remains live, citing ongoing disputes over regulatory takings and compensation claims.
narrative_ontology:disappearance_verdict(takings_clause_boundary__physical_appropriation_reading__msun_d3, world_rearranges).
narrative_ontology:founding_problem_status(takings_clause_boundary__physical_appropriation_reading__msun_d3, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(takings_clause_boundary__physical_appropriation_reading__msun_d3, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(takings_clause_boundary__physical_appropriation_reading__msun_d3, 'none', 1).
narrative_ontology:epsilon_provenance(takings_clause_boundary__physical_appropriation_reading__msun_d3, 0.15, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(takings_clause_boundary__physical_appropriation_reading__msun_d3_tests).

% OQ-194: diagnostic probe, NOT a gate. Failure here means the authored
% mountain claim diverges from the story's computed metrics (claim != actual
% is the DR core) -- contested/extractive territory, not a regression. Bars
% (E=<0.25, S=<0.05, AC>=0.85, R=<0.15) are hardcoded; recalibration -> OQ-48.
test(mountain_threshold_validation) :-
    config:param(extractiveness_metric_name, ExtMetricName),
    narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__msun_d3, ExtMetricName, E),
    domain_priors:suppression_score(takings_clause_boundary__physical_appropriation_reading__msun_d3, S),
    E =< 0.25,
    S =< 0.05.

test(nl_profile_validation) :-
    domain_priors:emerges_naturally(takings_clause_boundary__physical_appropriation_reading__msun_d3),
    narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__msun_d3, accessibility_collapse, AC),
    narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__msun_d3, resistance, R),
    AC >= 0.85,
    R =< 0.15.

:- end_tests(takings_clause_boundary__physical_appropriation_reading__msun_d3_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is low (0.15) because compensation is required only in narrow cases of physical appropriation, leaving most regulatory actions non-compensable. Suppression is low (0.2) because alternatives to regulation (e.g., litigation, political action) remain largely available for those affected by non-compensable regulations. Theater ratio is low (0.1) because the constraint primarily serves a clear coordination function (defining compensable takings) with minimal performative element. Accessibility collapse is high (0.85) because the distinction between compensable and non-compensable takings is structurally rigid under this reading, leaving little room for alternative interpretations once the boundary is understood. Resistance is low (0.1) because the constraint faces little active opposition; disputes are typically resolved through litigation rather than broad resistance movements.
 *
 * PERSPECTIVAL GAP:
 *   From the government's perspective, the constraint is a coordination device that limits compensation liability to narrow cases of physical appropriation. From the property owner's perspective, the constraint provides clear compensation triggers for physical takings but leaves them exposed to uncompensated regulatory losses. From the regulatory target's perspective, the constraint creates an asymmetry where they bear losses without compensation or recourse. The engine computes these divergent experiences from the structural data.
 *
 * DIRECTIONALITY LOGIC:
 *   Government is the structural beneficiary (agenda_setter with arbitrage exit) because it avoids compensation costs for the broad range of regulatory actions that do not constitute physical appropriation. Property owners are the payer (constrained exit) because they bear the loss when physical appropriation occurs, triggering compensation. Regulatory targets are excluded (trapped exit) because they suffer economic loss from regulations but are not entitled to compensation under this reading, and lack effective exit options to avoid the loss.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint is not yet in mandatrophy; it retains a clear coordination function in defining compensable takings and has Beliau active enforcement or performative maintenance. The sunset clause (expiry 2031) provides a mechanism for reevaluation, preventing inertial persistence.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    physical_appropriation_boundary_definition,
    'What constitutes a ''direct physical seizure or permanent physical occupation'' for Takings Clause purposes, and how clear is this boundary in practice?',
    'Judicial clarification through case law defining the threshold for physical appropriation (e.g., degree of permanence, nature of occupation).',
    'If the boundary is clear and narrow, the physical appropriation reading remains descriptively accurate; if the boundary is vague or prone to expansion, the constraint may function more extractively than its metrics suggest.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(physical_appropriation_boundary_definition, empirical, 'Definitional clarity of the physical appropriation threshold').

omega_variable(
    regulatory_loss_background_risk,
    'To what extent should property owners bear regulatory losses as background risk without compensation, and is this allocation sustainable over time?',
    'Political and economic analysis of the incidence of regulatory losses and their impact on investment behavior and property values.',
    'If regulatory losses are found to be systematically burdensome or investment-deterrent, pressure may grow to expand compensation requirements beyond physical appropriation, challenging the reading''s narrow victim set.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(regulatory_loss_background_risk, preference, 'Sustainability of treating regulatory losses as background risk').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(takings_clause_boundary__physical_appropriation_reading__msun_d3, 0, 31).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(taki_tr_t0, takings_clause_boundary__physical_appropriation_reading__msun_d3, theater_ratio, 0, 0.05).
narrative_ontology:measurement(taki_tr_t15, takings_clause_boundary__physical_appropriation_reading__msun_d3, theater_ratio, 15, 0.08).
narrative_ontology:measurement(taki_tr_t31, takings_clause_boundary__physical_appropriation_reading__msun_d3, theater_ratio, 31, 0.1).

% Extraction over time
narrative_ontology:measurement(taki_be_t0, takings_clause_boundary__physical_appropriation_reading__msun_d3, base_extractiveness, 0, 0.12).
narrative_ontology:measurement(taki_be_t15, takings_clause_boundary__physical_appropriation_reading__msun_d3, base_extractiveness, 15, 0.13).
narrative_ontology:measurement(taki_be_t31, takings_clause_boundary__physical_appropriation_reading__msun_d3, base_extractiveness, 31, 0.15).

% Suppression requirement over time
narrative_ontology:measurement(taki_su_t0, takings_clause_boundary__physical_appropriation_reading__msun_d3, suppression_requirement, 0, 0.15).
narrative_ontology:measurement(taki_su_t15, takings_clause_boundary__physical_appropriation_reading__msun_d3, suppression_requirement, 15, 0.17).
narrative_ontology:measurement(taki_su_t31, takings_clause_boundary__physical_appropriation_reading__msun_d3, suppression_requirement, 31, 0.2).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

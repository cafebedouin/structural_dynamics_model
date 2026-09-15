% ============================================================================
% CONSTRAINT STORY: takings_clause_boundary__physical_appropriation_reading__base_d3
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-14
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_takings_clause_boundary__physical_appropriation_reading__base_d3, []).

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
    narrative_ontology:cs_created_at/2,
    narrative_ontology:epsilon_provenance/5,
    narrative_ontology:human_readable/2,
    narrative_ontology:topic_domain/2.

/* ==========================================================================
   1. NARRATIVE CONTEXT
   ========================================================================== */

/**
 * CONSTRAINT IDENTIFICATION
 *   constraint_id: takings_clause_boundary__physical_appropriation_reading__base_d3
 *   human_readable: Physical Appropriation Takings Boundary
 *   domain: constitutional_law/property_rights
 *
 * SUMMARY:
 *   This constraint reading of the takings clause boundary holds that only
 *   direct physical seizures or permanent physical occupations of private
 *   property trigger the Fifth Amendment's just compensation requirement.
 *   Regulatory actions that diminish economic value, even substantially, do
 *   not require compensation under this narrow interpretation. The government
 *   benefits from broad regulatory power without payment obligation, while
 *   property owners suffer uncompensated losses from regulation but receive
 *   compensation only in the rare case of physical appropriation. Property
 *   owners experiencing regulatory losses are excluded from the compensation
 *   framework.
 *
 * KEY AGENTS:
 *   - government_regulatory_power: Primary beneficiary (institutional/arbitrage) — retains regulatory power without compensation duty.
 *   - property_owners_physical_loss: Primary target (powerless/trapped) — bears physical dispossession but receives compensation.
 *   - property_owners_regulatory_loss: Excluded actor (organized/constrained) — suffers regulatory losses with no compensation remedy.
 *   - constitutional_theorists: Analytical seat — evaluates the doctrine's coherence and historical fidelity.
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(takings_clause_boundary__physical_appropriation_reading__base_d3, 0.25).
domain_priors:suppression_score(takings_clause_boundary__physical_appropriation_reading__base_d3, 0.15).
domain_priors:theater_ratio(takings_clause_boundary__physical_appropriation_reading__base_d3, 0.1).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__base_d3, extractiveness, 0.25).
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__base_d3, suppression_requirement, 0.15).
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__base_d3, theater_ratio, 0.1).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__base_d3, accessibility_collapse, 0.9).
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__base_d3, resistance, 0.05).

% --- Constraint claim ---
narrative_ontology:constraint_claim(takings_clause_boundary__physical_appropriation_reading__base_d3, mountain).
narrative_ontology:human_readable(takings_clause_boundary__physical_appropriation_reading__base_d3, "Physical Appropriation Takings Boundary").
narrative_ontology:topic_domain(takings_clause_boundary__physical_appropriation_reading__base_d3, "constitutional_law/property_rights").

domain_priors:emerges_naturally(takings_clause_boundary__physical_appropriation_reading__base_d3).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(takings_clause_boundary__physical_appropriation_reading__base_d3, 'f24d1c0c-e49d-430f-9979-b4b306095f4f').
narrative_ontology:cs_kernel_codification('f24d1c0c-e49d-430f-9979-b4b306095f4f', formalized).
narrative_ontology:cs_authority_grounding('f24d1c0c-e49d-430f-9979-b4b306095f4f', extraction).
narrative_ontology:cs_interpretation_layer_present('f24d1c0c-e49d-430f-9979-b4b306095f4f').
narrative_ontology:cs_reading_relation('f24d1c0c-e49d-430f-9979-b4b306095f4f', takings_clause_boundary__regulatory_takings_reading__base_d3, influences).
narrative_ontology:cs_reading_relation('f24d1c0c-e49d-430f-9979-b4b306095f4f', takings_clause_boundary__categorical_takings_reading__base_d3, forecloses).
narrative_ontology:cs_axiom('f24d1c0c-e49d-430f-9979-b4b306095f4f', foundational, compensation_trigger_limited_to_physical_appropriation).
narrative_ontology:cs_axiom_status(compensation_trigger_limited_to_physical_appropriation, holdable).
narrative_ontology:cs_axiom_grounding('f24d1c0c-e49d-430f-9979-b4b306095f4f', compensation_trigger_limited_to_physical_appropriation, deontological).
narrative_ontology:cs_axiom('f24d1c0c-e49d-430f-9979-b4b306095f4f', foundational, regulatory_takings_excluded_from_compensation).
narrative_ontology:cs_axiom_status(regulatory_takings_excluded_from_compensation, holdable).
narrative_ontology:cs_axiom_grounding('f24d1c0c-e49d-430f-9979-b4b306095f4f', regulatory_takings_excluded_from_compensation, deontological).
narrative_ontology:cs_created_at('f24d1c0c-e49d-430f-9979-b4b306095f4f', '').
narrative_ontology:cs_kernel_id(takings_clause_boundary__physical_appropriation_reading__base_d3, takings_clause_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(takings_clause_boundary__physical_appropriation_reading__base_d3, government_regulatory_power).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(takings_clause_boundary__physical_appropriation_reading__base_d3, property_owners_physical_loss).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Retains broad regulatory authority without compensation obligation; physical seizures/occupations trigger payment but are rare edge cases.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__physical_appropriation_reading__base_d3, government_regulatory_power, beneficiary,
    institutional, generational, arbitrage, national).

% Suffer direct physical seizure or permanent occupation of property; entitled to just compensation under this narrow rule.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__physical_appropriation_reading__base_d3, property_owners_physical_loss, payer,
    powerless, biographical, trapped, national).

% Bear economic losses from regulation that does not involve physical appropriation; no compensation required under this reading.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__physical_appropriation_reading__base_d3, property_owners_regulatory_loss, excluded,
    organized, biographical, constrained, national).

% Analyze the takings clause's meaning and application; note the divergence between physical-appropriation and regulatory readings.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__physical_appropriation_reading__base_d3, constitutional_theorists, observer,
    analytical, generational, analytical, national).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Establishes a clear, administrable line for when government must compensate property owners: only when it takes physical possession or permanently occupies the property.
% TRANSFER_FUNCTION: Moves compensation funds from government to property owners in cases of direct physical seizure or permanent physical occupation; no transfer for regulatory takings.
% ABSENT_VOICES: Property owners suffering regulatory takings would object if present; they are excluded from the compensation conversation under this reading.
% DISAPPEARANCE_RATIONALE: If the physical appropriation rule vanished overnight, government would face compensation claims for a wide range of regulations, altering fiscal behavior and potentially increasing compensation burdens significantly.
% FOUNDING_PROBLEM: Determine when government actions affecting private property require just compensation under the Fifth Amendment.
% FOUNDING_PROBLEM_CORROBORATION: Historical practice and early case law (e.g., Loretto v. Teleprompter Manhattan CATV Corp.) support the physical appropriation reading; modern regulatory state practitioners and scholars attest that the founding problem has evolved to include regulatory effects, corroborated by Penn Central Transportation Co. v. New York City and subsequent cases.
narrative_ontology:disappearance_verdict(takings_clause_boundary__physical_appropriation_reading__base_d3, world_rearranges).
narrative_ontology:founding_problem_status(takings_clause_boundary__physical_appropriation_reading__base_d3, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(takings_clause_boundary__physical_appropriation_reading__base_d3, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(takings_clause_boundary__physical_appropriation_reading__base_d3, 'none', 1).
narrative_ontology:epsilon_provenance(takings_clause_boundary__physical_appropriation_reading__base_d3, 0.25, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(takings_clause_boundary__physical_appropriation_reading__base_d3_tests).

% OQ-194: diagnostic probe, NOT a gate. Failure here means the authored
% mountain claim diverges from the story's computed metrics (claim != actual
% is the DR core) -- contested/extractive territory, not a regression. Bars
% (E=<0.25, S=<0.05, AC>=0.85, R=<0.15) are hardcoded; recalibration -> OQ-48.
test(mountain_threshold_validation) :-
    config:param(extractiveness_metric_name, ExtMetricName),
    narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__base_d3, ExtMetricName, E),
    domain_priors:suppression_score(takings_clause_boundary__physical_appropriation_reading__base_d3, S),
    E =< 0.25,
    S =< 0.05.

test(nl_profile_validation) :-
    domain_priors:emerges_naturally(takings_clause_boundary__physical_appropriation_reading__base_d3),
    narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__base_d3, accessibility_collapse, AC),
    narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__base_d3, resistance, R),
    AC >= 0.85,
    R =< 0.15.

:- end_tests(takings_clause_boundary__physical_appropriation_reading__base_d3_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is low (0.25) because compensation is triggered only in narrow cases of physical appropriation, leaving most regulatory impositions without payment. Suppression is low (0.15) as the constraint does not actively block alternatives; it simply does not pay for regulatory effects. Accessibility collapse is high (0.90) because the physical appropriation rule is seen as a fixed constitutional boundary, leaving little room for alternative interpretations within this reading. Resistance is minimal (0.05) as the rule faces little opposition from those who benefit (government) and the excluded regulatory-losers lack a unified remedy under this framework. Theater ratio is low (0.10) indicating minimal performative activity; the rule is applied as a clear, albeit narrow, boundary.
 *
 * PERSPECTIVAL GAP:
 *   The government beneficiary sees the rule as a clear limit on compensation duty, preserving regulatory freedom. The physically dispossessed payer sees a narrow remedy for severe loss. The regulatory-loss excluded payer sees no remedy at all for their losses, experiencing the rule as indifferent to their plight. These divergent experiences arise from the structural data — who pays, who benefits, and who is left without recourse.
 *
 * DIRECTIONALITY LOGIC:
 *   Government regulatory power is the structural beneficiary: it gains uncompensated regulatory authority (d near 0.0). Property owners suffering physical loss are the targets: they bear the cost of dispossession but receive payment (d near 0.5 due to compensation offset). Property owners suffering regulatory loss are excluded: they bear costs with no payment and no remedy under this rule (d near 1.0). The compensation payment for physical loss creates a beneficiary-like offset for those victims, moving them from full target toward symmetric.
 *
 * MANDATROPHY ANALYSIS:
 *   The physical appropriation reading resolves mandatrophy by focusing the compensation requirement on a narrow, administrable category (physical seizure/occupation) rather than attempting to compensate all regulatory effects, which would be fiscally unmanageable and administratively chaotic. It preserves the core function of the takings clause — preventing blatant confiscation — while acknowledging that modern regulation imposes burdens that fall outside compensation scope under this reading.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    narrow_vs_broad_takings_scope,
    'Is the takings clause best understood as requiring compensation only for physical appropriation, or does it extend to regulatory actions that substantially diminish economic value?',
    'Historical analysis of founding-era practices and judicial application; comparative study of constitutional property regimes.',
    'If resolved in favor of broad scope, this reading''s ε would increase significantly as regulatory takings would trigger compensation; if narrow scope is correct, ε remains low for regulatory impacts.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(narrow_vs_broad_takings_scope, empirical, 'Whether the takings clause''s compensation trigger is limited to physical appropriation or includes regulatory takings.').

omega_variable(
    compensation_offset_for_physical_loss,
    'Does the requirement to pay compensation for physical appropriation sufficiently offset the loss experienced by property owners, or does the payment fall short of full restitution?',
    'Empirical studies of compensation awards in eminent domain cases relative to proven market value and subjective loss; analysis of procedural delays and interest accrual.',
    'If compensation is found insufficient, the effective extraction from physical-loss victims would be higher than modeled; if adequate, the offset justifies the low extractiveness score for this victim group.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(compensation_offset_for_physical_loss, empirical, 'Whether compensation for physical appropriation constitutes full restitution for the property loss suffered.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(takings_clause_boundary__physical_appropriation_reading__base_d3, 0, 235).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(taki_tr_t0, takings_clause_boundary__physical_appropriation_reading__base_d3, theater_ratio, 0, 0.02).
narrative_ontology:measurement(taki_tr_t47, takings_clause_boundary__physical_appropriation_reading__base_d3, theater_ratio, 47, 0.04).
narrative_ontology:measurement(taki_tr_t94, takings_clause_boundary__physical_appropriation_reading__base_d3, theater_ratio, 94, 0.06).
narrative_ontology:measurement(taki_tr_t141, takings_clause_boundary__physical_appropriation_reading__base_d3, theater_ratio, 141, 0.08).
narrative_ontology:measurement(taki_tr_t188, takings_clause_boundary__physical_appropriation_reading__base_d3, theater_ratio, 188, 0.09).
narrative_ontology:measurement(taki_tr_t235, takings_clause_boundary__physical_appropriation_reading__base_d3, theater_ratio, 235, 0.1).

% Extraction over time
narrative_ontology:measurement(taki_be_t0, takings_clause_boundary__physical_appropriation_reading__base_d3, base_extractiveness, 0, 0.05).
narrative_ontology:measurement(taki_be_t47, takings_clause_boundary__physical_appropriation_reading__base_d3, base_extractiveness, 47, 0.1).
narrative_ontology:measurement(taki_be_t94, takings_clause_boundary__physical_appropriation_reading__base_d3, base_extractiveness, 94, 0.15).
narrative_ontology:measurement(taki_be_t141, takings_clause_boundary__physical_appropriation_reading__base_d3, base_extractiveness, 141, 0.2).
narrative_ontology:measurement(taki_be_t188, takings_clause_boundary__physical_appropriation_reading__base_d3, base_extractiveness, 188, 0.23).
narrative_ontology:measurement(taki_be_t235, takings_clause_boundary__physical_appropriation_reading__base_d3, base_extractiveness, 235, 0.25).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(takings_clause_boundary__physical_appropriation_reading__base_d3, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

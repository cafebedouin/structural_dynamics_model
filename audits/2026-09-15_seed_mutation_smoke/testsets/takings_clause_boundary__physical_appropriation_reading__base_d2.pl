% ============================================================================
% CONSTRAINT STORY: takings_clause_boundary__physical_appropriation_reading__base_d2
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_takings_clause_boundary__physical_appropriation_reading__base_d2, []).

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
 *   constraint_id: takings_clause_boundary__physical_appropriation_reading__base_d2
 *   human_readable: Physical Appropriation Reading of Takings Clause Boundary
 *   domain: legal/constitutional
 *
 * SUMMARY:
 *   This constraint story represents the physical appropriation reading of
 *   the Takings Clause boundary, which holds that only direct physical
 *   seizures or permanent physical occupations of private property by
 *   government trigger the constitutional requirement to pay just
 *   compensation. Under this reading, regulatory actions that diminish
 *   property value or utility—such as zoning, environmental restrictions, or
 *   development conditions—do not constitute takings requiring compensation,
 *   leaving owners to bear such losses as non-compensable background risk.
 *   The doctrine is framed as a clear-line rule that prevents governmental
 *   overreach while preserving broad regulatory flexibility, with
 *   compensation reserved for discrete, physically invasive actions.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(takings_clause_boundary__physical_appropriation_reading__base_d2, 0.25).
domain_priors:suppression_score(takings_clause_boundary__physical_appropriation_reading__base_d2, 0.15).
domain_priors:theater_ratio(takings_clause_boundary__physical_appropriation_reading__base_d2, 0.1).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__base_d2, extractiveness, 0.25).
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__base_d2, suppression_requirement, 0.15).
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__base_d2, theater_ratio, 0.1).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__base_d2, accessibility_collapse, 0.1).
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__base_d2, resistance, 0.3).

% --- Constraint claim ---
narrative_ontology:constraint_claim(takings_clause_boundary__physical_appropriation_reading__base_d2, rope).
narrative_ontology:human_readable(takings_clause_boundary__physical_appropriation_reading__base_d2, "Physical Appropriation Reading of Takings Clause Boundary").
narrative_ontology:topic_domain(takings_clause_boundary__physical_appropriation_reading__base_d2, "legal/constitutional").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(takings_clause_boundary__physical_appropriation_reading__base_d2, '5f47fc5c-d123-4fc7-b8b6-f113a2b8e2c1').
narrative_ontology:cs_kernel_codification('5f47fc5c-d123-4fc7-b8b6-f113a2b8e2c1', fixed_text).
narrative_ontology:cs_authority_grounding('5f47fc5c-d123-4fc7-b8b6-f113a2b8e2c1', lineage).
narrative_ontology:cs_interpretation_layer_present('5f47fc5c-d123-4fc7-b8b6-f113a2b8e2c1').
narrative_ontology:cs_reading_relation('5f47fc5c-d123-4fc7-b8b6-f113a2b8e2c1', takings_clause_boundary__regulatory_takings_reading__base_d2, coexists_with).
narrative_ontology:cs_reading_relation('5f47fc5c-d123-4fc7-b8b6-f113a2b8e2c1', takings_clause_boundary__categorical_takings_reading__base_d2, coexists_with).
narrative_ontology:cs_axiom('5f47fc5c-d123-4fc7-b8b6-f113a2b8e2c1', foundational, compensation_required_only_for_physical_appropriation).
narrative_ontology:cs_axiom_status(compensation_required_only_for_physical_appropriation, holdable).
narrative_ontology:cs_axiom_grounding('5f47fc5c-d123-4fc7-b8b6-f113a2b8e2c1', compensation_required_only_for_physical_appropriation, deontological).
narrative_ontology:cs_axiom('5f47fc5c-d123-4fc7-b8b6-f113a2b8e2c1', secondary, regulatory_burden_is_non_compensable_background_risk).
narrative_ontology:cs_axiom_status(regulatory_burden_is_non_compensable_background_risk, holdable).
narrative_ontology:cs_axiom_grounding('5f47fc5c-d123-4fc7-b8b6-f113a2b8e2c1', regulatory_burden_is_non_compensable_background_risk, deontological).
narrative_ontology:cs_reference_frame('5f47fc5c-d123-4fc7-b8b6-f113a2b8e2c1', founding_era_understanding).
narrative_ontology:cs_drift_state('5f47fc5c-d123-4fc7-b8b6-f113a2b8e2c1', contemporary_regulatory_state, gap(practice_drift, minor, false)).
narrative_ontology:cs_created_at('5f47fc5c-d123-4fc7-b8b6-f113a2b8e2c1', '').
narrative_ontology:cs_kernel_id(takings_clause_boundary__physical_appropriation_reading__base_d2, takings_clause_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(takings_clause_boundary__physical_appropriation_reading__base_d2, government).
narrative_ontology:constraint_victim(takings_clause_boundary__physical_appropriation_reading__base_d2, physically_dispossessed_owners).
narrative_ontology:constraint_vindicates(takings_clause_boundary__physical_appropriation_reading__base_d2, clear_line_rule_advantage).
narrative_ontology:constraint_vindicates(takings_clause_boundary__physical_appropriation_reading__base_d2, administrative_efficiency_of_physical_test).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Sets and enforces the boundary for when regulatory actions trigger compensation under the Takings Clause. Under this reading, government may regulate property use extensively without compensation obligation so long as it avoids direct physical seizure or permanent occupation. Bears no direct cost from the constraint's operation; benefits from regulatory flexibility and avoidance of compensation payouts.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__physical_appropriation_reading__base_d2, government, agenda_setter,
    institutional, generational, arbitrage, national).

% Suffer direct physical seizure or permanent physical occupation of their property by government action and are entitled to just compensation under this reading. Experience discrete, high-impact losses when the constraint triggers, but face low frequency of such events due to the narrow scope of compensable actions.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__physical_appropriation_reading__base_d2, physically_dispossessed_owners, payer,
    moderate, biographical, constrained, national).

% Experience diminution in property value or economic utility due to government regulation that falls short of physical appropriation (e.g., zoning, environmental restrictions). Under this reading, they bear these losses as non-compensable background risk and have no legal claim to compensation, placing them outside the conversation on Takings Clause protection.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__physical_appropriation_reading__base_d2, regulatory_loss_owners, excluded,
    moderate, biographical, constrained, national).

% Analyze the doctrinal coherence and historical fidelity of competing Takings Clause readings. Evaluate whether the physical appropriation standard provides a principled, administrable boundary or fails to capture modern regulatory burdens that resemble takings in effect if not in form.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__physical_appropriation_reading__base_d2, constitutional_scholars, observer,
    analytical, generational, analytical, national).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a clear, administrable rule for determining when government action triggers the constitutional obligation to pay just compensation for taken property, reducing litigation and uncertainty in property rights adjudication.
% TRANSFER_FUNCTION: Shifts the burden of compensation for property value loss from the government to individual property owners, but only in cases of direct physical seizure or permanent physical occupation; all other regulatory burdens remain on the owner as non-compensable risk.
% ABSENT_VOICES: Owners suffering non-compensable regulatory losses would object if present, arguing that functional equivalence to taking should trigger compensation; they are excluded by the doctrine's narrow focus on physical actions rather than economic effects.
% DISAPPEARANCE_RATIONALE: If the physical appropriation rule vanished overnight, government would face immediate compensation claims for a wide range of regulatory actions currently deemed non-compensable, potentially triggering massive fiscal liabilities and forcing a rapid shift toward either broad compensation payments or severe restriction of regulatory power.
% FOUNDING_PROBLEM: Early takings jurisprudence struggled to define the boundary between non-compensable regulation and compensable taking, leading to unpredictable outcomes and inadequate protection for property owners against arbitrary government interference.
% FOUNDING_PROBLEM_CORROBORATION: Historical legal scholars and originalist commentators outside the regulatory-takings-attorney coalition attest that the Founding-era understanding focused on physical invasions of property as the core concern of the Takings Clause, supporting the physical appropriation reading as historically grounded.
narrative_ontology:disappearance_verdict(takings_clause_boundary__physical_appropriation_reading__base_d2, world_rearranges).
narrative_ontology:founding_problem_status(takings_clause_boundary__physical_appropriation_reading__base_d2, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(takings_clause_boundary__physical_appropriation_reading__base_d2, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(takings_clause_boundary__physical_appropriation_reading__base_d2, 'none', 1).
narrative_ontology:epsilon_provenance(takings_clause_boundary__physical_appropriation_reading__base_d2, 0.25, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(takings_clause_boundary__physical_appropriation_reading__base_d2_tests).
:- end_tests(takings_clause_boundary__physical_appropriation_reading__base_d2_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is low (0.25) because compensation obligations arise infrequently and only in cases of direct physical appropriation, limiting the financial burden on government and the windfall to affected owners. Suppression is low (0.15) as the constraint does not actively prevent exit or alternatives; property owners remain free to use their property within regulatory bounds, and the doctrine does not coerce behavior beyond denying compensation for non-physical burdens. Theater ratio is minimal (0.10) because the rule is largely applied as written without significant performative deviation—its function aligns closely with its stated purpose of drawing a bright line between non-compensable regulation and compensable taking. Accessibility collapse is low (0.10) because regulatory alternatives remain largely open; owners can still pursue varied uses of their property subject to non-compensable restrictions. Resistance is moderate (0.30) due to ongoing doctrinal debate and occasional litigation from owners who argue that severe regulatory burdens should be compensated despite lacking physical appropriation.
 *
 * PERSPECTIVAL GAP:
 *   From the government's perspective, the constraint enables broad regulatory power without financial obligation, functioning as a coordination device that clarifies the compensation trigger. From the perspective of physically dispossessed owners, it provides a narrow but meaningful protection against overt seizures. From the perspective of regulatory loss owners, the same structure inflicts uncompensated losses, functioning as an uncompensated burden despite the absence of physical takeover—creating a perspectival gap where the constraint operates as protection for some and as a cost-shifting mechanism for others, depending on the nature of the government action.
 *
 * DIRECTIONALITY LOGIC:
 *   Government is the structural beneficiary (agenda_setter with arbitrage exit), as it gains regulatory freedom and avoids compensation costs under this reading—d near the beneficiary end. Physically dispossessed owners are the targets (payer with constrained exit), bearing discrete losses when compensation is triggered—d near the target end. Regulatory loss owners are excluded (moderate power, constrained exit), as they suffer real economic harm but are denied compensation and thus lack a voice in the doctrine's application—d near the target end but with different injury profile. Constitutional scholars observe analytically, assessing the rule's coherence and historical fidelity.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint does not exhibit mandatrophy because its narrow scope—limiting compensation to direct physical seizures or permanent occupations—continues to serve a coherent function: providing a clear, administrable rule that prevents ad hoc compensation claims while protecting against the most blatant forms of governmental overreach. It has not outlived its purpose, as physical appropriations still occur and require a principled boundary to determine compensation obligation. The reading remains administratively useful and doctrinally defensible, avoiding the inertia or theatricality characteristic of a piton.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    regulatory_loss_compensation_question,
    'Should compensation be required for regulatory actions that diminish property value or utility to a degree functionally equivalent to taking, even in the absence of physical appropriation?',
    'Doctrinal evolution through Supreme Court jurisprudence that either extends the Takings Clause to cover regulatory takings based on functional equivalence or reaffirms the physical appropriation boundary as the constitutional limit.',
    'If resolved in favor of compensation for regulatory losses, this reading would be seen as under-protective and functionally inadequate, potentially weakening its claim as the correct interpretation of the Takings Clause. If resolved against such compensation, the reading''s narrow scope would be affirmed as faithful to the clause''s historical and textual basis.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(regulatory_loss_compensation_question, conceptual, 'Whether the Takings Clause requires compensation for regulatory takings absent physical appropriation').

omega_variable(
    historical_fidelity_of_physical_test,
    'Does the historical record support the claim that the Takings Clause was originally understood to cover only physical appropriations, or is there evidence of broader concern with regulatory burdens at the Founding?',
    'In-depth historical analysis of Founding-era debates, state constitutional provisions, and early judicial interpretations to determine whether the physical appropriation standard aligns with original understanding or represents a later narrowing.',
    'If historical evidence supports a broader original understanding, this reading''s claim to fidelity would be undermined, suggesting it is a doctrinal construct rather than an authentic interpretation. If the historical record confirms a narrow focus on physical invasions, the reading would be strengthened as historically grounded.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(historical_fidelity_of_physical_test, empirical, 'Whether the physical appropriation reading aligns with the original understanding of the Takings Clause').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(takings_clause_boundary__physical_appropriation_reading__base_d2, 0, 50).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(taki_tr_t0, takings_clause_boundary__physical_appropriation_reading__base_d2, theater_ratio, 0, 0.08).
narrative_ontology:measurement(taki_tr_t10, takings_clause_boundary__physical_appropriation_reading__base_d2, theater_ratio, 10, 0.09).
narrative_ontology:measurement(taki_tr_t20, takings_clause_boundary__physical_appropriation_reading__base_d2, theater_ratio, 20, 0.09).
narrative_ontology:measurement(taki_tr_t30, takings_clause_boundary__physical_appropriation_reading__base_d2, theater_ratio, 30, 0.1).
narrative_ontology:measurement(taki_tr_t40, takings_clause_boundary__physical_appropriation_reading__base_d2, theater_ratio, 40, 0.1).
narrative_ontology:measurement(taki_tr_t50, takings_clause_boundary__physical_appropriation_reading__base_d2, theater_ratio, 50, 0.1).

% Extraction over time
narrative_ontology:measurement(taki_be_t0, takings_clause_boundary__physical_appropriation_reading__base_d2, base_extractiveness, 0, 0.2).
narrative_ontology:measurement(taki_be_t10, takings_clause_boundary__physical_appropriation_reading__base_d2, base_extractiveness, 10, 0.22).
narrative_ontology:measurement(taki_be_t20, takings_clause_boundary__physical_appropriation_reading__base_d2, base_extractiveness, 20, 0.23).
narrative_ontology:measurement(taki_be_t30, takings_clause_boundary__physical_appropriation_reading__base_d2, base_extractiveness, 30, 0.24).
narrative_ontology:measurement(taki_be_t40, takings_clause_boundary__physical_appropriation_reading__base_d2, base_extractiveness, 40, 0.25).
narrative_ontology:measurement(taki_be_t50, takings_clause_boundary__physical_appropriation_reading__base_d2, base_extractiveness, 50, 0.25).

% Suppression requirement over time
narrative_ontology:measurement(taki_su_t0, takings_clause_boundary__physical_appropriation_reading__base_d2, suppression_requirement, 0, 0.12).
narrative_ontology:measurement(taki_su_t10, takings_clause_boundary__physical_appropriation_reading__base_d2, suppression_requirement, 10, 0.13).
narrative_ontology:measurement(taki_su_t20, takings_clause_boundary__physical_appropriation_reading__base_d2, suppression_requirement, 20, 0.14).
narrative_ontology:measurement(taki_su_t30, takings_clause_boundary__physical_appropriation_reading__base_d2, suppression_requirement, 30, 0.15).
narrative_ontology:measurement(taki_su_t40, takings_clause_boundary__physical_appropriation_reading__base_d2, suppression_requirement, 40, 0.15).
narrative_ontology:measurement(taki_su_t50, takings_clause_boundary__physical_appropriation_reading__base_d2, suppression_requirement, 50, 0.15).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

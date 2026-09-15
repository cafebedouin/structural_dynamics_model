% ============================================================================
% CONSTRAINT STORY: takings_clause_boundary__physical_appropriation_reading__mpvic_d3
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-18
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_takings_clause_boundary__physical_appropriation_reading__mpvic_d3, []).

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
 *   constraint_id: takings_clause_boundary__physical_appropriation_reading__mpvic_d3
 *   human_readable: Physical Appropriation Reading of the Takings Clause Boundary
 *   domain: constitutional/property_rights
 *
 * SUMMARY:
 *   This constraint story represents the physical appropriation reading of
 *   the Takings Clause boundary, which holds that only direct physical
 *   seizures or permanent physical occupations of private property by
 *   government trigger the compensation requirement of the Fifth Amendment.
 *   Regulatory actions that diminish property value without physical
 *   appropriation do not require compensation under this view. The reading
 *   establishes a bright-line rule aimed at reducing judicial discretion and
 *   litigation in takings claims.
 *
 * KEY AGENTS:
 *   - government: Institutional agenda-setter with arbitrage exit — sets regulatory policy without compensation obligation for non-physical takings
 *   - dispossessed_property_owners: Powerless payer with trapped exit — bears permanent physical loss and receives compensation
 *   - regulated_property_owners: Moderate excluded actor with constrained exit — bears regulatory losses without compensation
 *   - land_use_planners: Organized beneficiary with mobile exit — benefits from regulatory flexibility
 *   - judicial_interpreters: Institutional observer with analytical exit — applies the physical appropriation test
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(takings_clause_boundary__physical_appropriation_reading__mpvic_d3, 0.3).
domain_priors:suppression_score(takings_clause_boundary__physical_appropriation_reading__mpvic_d3, 0.55).
domain_priors:theater_ratio(takings_clause_boundary__physical_appropriation_reading__mpvic_d3, 0.2).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__mpvic_d3, extractiveness, 0.3).
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__mpvic_d3, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__mpvic_d3, theater_ratio, 0.2).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__mpvic_d3, accessibility_collapse, 0.4).
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__mpvic_d3, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(takings_clause_boundary__physical_appropriation_reading__mpvic_d3, rope).
narrative_ontology:human_readable(takings_clause_boundary__physical_appropriation_reading__mpvic_d3, "Physical Appropriation Reading of the Takings Clause Boundary").
narrative_ontology:topic_domain(takings_clause_boundary__physical_appropriation_reading__mpvic_d3, "constitutional/property_rights").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(takings_clause_boundary__physical_appropriation_reading__mpvic_d3, 'eee803aa-973f-412f-8249-882855c3a39b').
narrative_ontology:cs_kernel_codification('eee803aa-973f-412f-8249-882855c3a39b', fixed_text).
narrative_ontology:cs_authority_grounding('eee803aa-973f-412f-8249-882855c3a39b', lineage).
narrative_ontology:cs_interpretation_layer_present('eee803aa-973f-412f-8249-882855c3a39b').
narrative_ontology:cs_reading_relation('eee803aa-973f-412f-8249-882855c3a39b', takings_clause_boundary__regulatory_takings_reading, coexists_with).
narrative_ontology:cs_reading_relation('eee803aa-973f-412f-8249-882855c3a39b', takings_clause_boundary__categorical_takings_reading, coexists_with).
narrative_ontology:cs_axiom('eee803aa-973f-412f-8249-882855c3a39b', foundational, physical_appropriation_as_touchstone).
narrative_ontology:cs_axiom_status(physical_appropriation_as_touchstone, holdable).
narrative_ontology:cs_axiom_grounding('eee803aa-973f-412f-8249-882855c3a39b', physical_appropriation_as_touchstone, deontological).
narrative_ontology:cs_reference_frame('eee803aa-973f-412f-8249-882855c3a39b', founding_era_takings_understanding).
narrative_ontology:cs_drift_state('eee803aa-973f-412f-8249-882855c3a39b', contemporary_regulatory_state, gap(practice_drift, minor, false)).
narrative_ontology:cs_created_at('eee803aa-973f-412f-8249-882855c3a39b', '').
narrative_ontology:cs_kernel_id(takings_clause_boundary__physical_appropriation_reading__mpvic_d3, takings_clause_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(takings_clause_boundary__physical_appropriation_reading__mpvic_d3, government).
narrative_ontology:constraint_victim(takings_clause_boundary__physical_appropriation_reading__mpvic_d3, dispossessed_property_owners).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(takings_clause_boundary__physical_appropriation_reading__mpvic_d3, land_use_planners).
narrative_ontology:constraint_vindicates(takings_clause_boundary__physical_appropriation_reading__mpvic_d3, clear_line_rule_for_takings).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Sets and enforces regulatory policy; bears no compensation obligation for regulations that fall short of physical seizure or permanent occupation; retains authority to impose land-use restrictions without payment.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__physical_appropriation_reading__mpvic_d3, government, agenda_setter,
    institutional, generational, arbitrage, national).

% Experience permanent physical seizure or occupation of land by government; entitled to just compensation under this reading; cannot avoid loss through market action.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__physical_appropriation_reading__mpvic_d3, dispossessed_property_owners, payer,
    powerless, biographical, trapped, local).

% Bear economic losses from regulations that diminish property value but do not constitute physical appropriation; receive no compensation; exit options limited by zoning and land-use laws.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__physical_appropriation_reading__mpvic_d3, regulated_property_owners, excluded,
    moderate, biographical, constrained, local).

% Design and implement zoning and land-use plans that shape development; benefit from regulatory flexibility unconstrained by compensation requirements for non-physical takings.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__physical_appropriation_reading__mpvic_d3, land_use_planners, beneficiary,
    organized, generational, mobile, regional).

% Apply the physical appropriation test to determine when compensation is required; distinguish between physical seizures and regulatory impacts.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__physical_appropriation_reading__mpvic_d3, judicial_interpreters, observer,
    institutional, generational, analytical, national).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Establishes a clear, administrable boundary for when government must compensate property owners for takings, reducing litigation and uncertainty in land-use regulation.
% TRANSFER_FUNCTION: Moves the burden of just compensation from the public to the government when direct physical seizure or permanent occupation occurs; otherwise, regulatory losses remain with property owners.
% ABSENT_VOICES: Regulated property owners bearing uncompensated regulatory losses would object if present; they are excluded from the compensation entitlement under this reading.
% DISAPPEARANCE_RATIONALE: If the physical appropriation rule vanished overnight, government would face compensation claims for a broad range of regulatory actions, significantly increasing the cost of land-use regulation and altering the balance of power in property rights disputes.
% FOUNDING_PROBLEM: Determine when government regulation of private property constitutes a taking requiring just compensation under the Fifth Amendment.
% FOUNDING_PROBLEM_CORROBORATION: Historical jurisprudence (e.g., Loretto v. Teleprompter Manhattan CATV Corp.) supports the physical appropriation rule for permanent physical occupations; legal scholars and property rights advocates outside the benefiting parties contend that the rule is too narrow and fails to address modern regulatory takings.
narrative_ontology:disappearance_verdict(takings_clause_boundary__physical_appropriation_reading__mpvic_d3, world_rearranges).
narrative_ontology:founding_problem_status(takings_clause_boundary__physical_appropriation_reading__mpvic_d3, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(takings_clause_boundary__physical_appropriation_reading__mpvic_d3, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(takings_clause_boundary__physical_appropriation_reading__mpvic_d3, 'none', 1).
narrative_ontology:epsilon_provenance(takings_clause_boundary__physical_appropriation_reading__mpvic_d3, 0.3, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(takings_clause_boundary__physical_appropriation_reading__mpvic_d3_tests).
:- end_tests(takings_clause_boundary__physical_appropriation_reading__mpvic_d3_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.3) because compensation is required only in narrow cases of physical appropriation, limiting the financial burden on government. Suppression is moderate (0.55) as regulatory constraints on property use persist without compensation, but exit options exist through legal challenges or political action. Theater ratio is low (0.2) indicating the constraint functions primarily as a coherent administrative rule rather than performative compliance. Accessibility collapse (0.4) reflects that alternatives to regulation are partially collapsed but not eliminated. Resistance (0.45) indicates moderate pushback from property owners affected by uncompensated regulations.
 *
 * PERSPECTIVAL GAP:
 *   Government and land_use_planners experience the constraint as enabling coordination through clear rules; dispossessed and regulated property owners experience costs differently — the former receive compensation for physical takings, the latter absorb regulatory losses without payment. This divergence in cost-bearing and benefit-receipt creates distinct structural relationships to the constraint.
 *
 * DIRECTIONALITY LOGIC:
 *   Government benefits from the constraint (d near 0) as it avoids compensation costs for most regulations; dispossessed property owners bear costs (d near 1) when physically deprived of land; regulated property owners experience costs without compensation (d > 0.5) but are not entitled to payment under this reading; land_use_planners benefit from regulatory freedom (d near 0). Directionality derives from beneficiary/victim declarations and exit options: beneficiaries have low d, victims high d.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint does not exhibit mandatrophy; it maintains a clear, administrable distinction between physical and regulatory takings that serves its original purpose of limiting compensation liability while providing redress for unambiguous seizures. No evidence suggests the rule has outlived its function or is maintained purely by inertia.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    narrow_vs_broad_takings_scope,
    'Is the physical appropriation reading''s narrow scope of compensation-triggering events structurally sound, or does it fail to capture modern forms of regulatory value destruction that resemble takings in effect?',
    'Empirical analysis of compensation claims and judicial outcomes under alternative readings; historical study of founding-era takings jurisprudence.',
    'If the narrow scope is inadequate, the constraint would need to evolve toward a broader takings reading; if sound, it supports administrability and judicial restraint.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(narrow_vs_broad_takings_scope, empirical, 'Whether the physical appropriation test correctly captures the boundary of compensable takings').

omega_variable(
    government_regulatory_power_vs_property_rights,
    'Does the physical appropriation reading correctly balance government''s need for regulatory flexibility with property owners'' protection against uncompensated loss, or does it tilt too far toward government power at the expense of property rights?',
    'Comparative analysis of property value outcomes and land-use efficiency under the physical appropriation rule versus broader takings doctrines; input from land-use planners and property rights advocates.',
    'If the balance is incorrect, the constraint would require recalibration to better protect property owners or allow more regulatory flexibility; if correct, it validates the current approach.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(government_regulatory_power_vs_property_rights, preference, 'Whether the constraint strikes the appropriate balance between government regulatory authority and property owner protections').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(takings_clause_boundary__physical_appropriation_reading__mpvic_d3, 0, 50).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(taki_tr_t0, takings_clause_boundary__physical_appropriation_reading__mpvic_d3, theater_ratio, 0, 0.15).
narrative_ontology:measurement(taki_tr_t10, takings_clause_boundary__physical_appropriation_reading__mpvic_d3, theater_ratio, 10, 0.16).
narrative_ontology:measurement(taki_tr_t20, takings_clause_boundary__physical_appropriation_reading__mpvic_d3, theater_ratio, 20, 0.17).
narrative_ontology:measurement(taki_tr_t30, takings_clause_boundary__physical_appropriation_reading__mpvic_d3, theater_ratio, 30, 0.18).
narrative_ontology:measurement(taki_tr_t40, takings_clause_boundary__physical_appropriation_reading__mpvic_d3, theater_ratio, 40, 0.19).
narrative_ontology:measurement(taki_tr_t50, takings_clause_boundary__physical_appropriation_reading__mpvic_d3, theater_ratio, 50, 0.2).

% Extraction over time
narrative_ontology:measurement(taki_be_t0, takings_clause_boundary__physical_appropriation_reading__mpvic_d3, base_extractiveness, 0, 0.25).
narrative_ontology:measurement(taki_be_t10, takings_clause_boundary__physical_appropriation_reading__mpvic_d3, base_extractiveness, 10, 0.27).
narrative_ontology:measurement(taki_be_t20, takings_clause_boundary__physical_appropriation_reading__mpvic_d3, base_extractiveness, 20, 0.28).
narrative_ontology:measurement(taki_be_t30, takings_clause_boundary__physical_appropriation_reading__mpvic_d3, base_extractiveness, 30, 0.29).
narrative_ontology:measurement(taki_be_t40, takings_clause_boundary__physical_appropriation_reading__mpvic_d3, base_extractiveness, 40, 0.3).
narrative_ontology:measurement(taki_be_t50, takings_clause_boundary__physical_appropriation_reading__mpvic_d3, base_extractiveness, 50, 0.3).

% Suppression requirement over time
narrative_ontology:measurement(taki_su_t0, takings_clause_boundary__physical_appropriation_reading__mpvic_d3, suppression_requirement, 0, 0.5).
narrative_ontology:measurement(taki_su_t10, takings_clause_boundary__physical_appropriation_reading__mpvic_d3, suppression_requirement, 10, 0.51).
narrative_ontology:measurement(taki_su_t20, takings_clause_boundary__physical_appropriation_reading__mpvic_d3, suppression_requirement, 20, 0.52).
narrative_ontology:measurement(taki_su_t30, takings_clause_boundary__physical_appropriation_reading__mpvic_d3, suppression_requirement, 30, 0.53).
narrative_ontology:measurement(taki_su_t40, takings_clause_boundary__physical_appropriation_reading__mpvic_d3, suppression_requirement, 40, 0.54).
narrative_ontology:measurement(taki_su_t50, takings_clause_boundary__physical_appropriation_reading__mpvic_d3, suppression_requirement, 50, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

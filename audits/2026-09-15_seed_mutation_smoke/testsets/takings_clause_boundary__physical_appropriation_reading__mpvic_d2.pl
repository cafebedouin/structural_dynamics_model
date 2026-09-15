% ============================================================================
% CONSTRAINT STORY: takings_clause_boundary__physical_appropriation_reading__mpvic_d2
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_takings_clause_boundary__physical_appropriation_reading__mpvic_d2, []).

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
 *   constraint_id: takings_clause_boundary__physical_appropriation_reading__mpvic_d2
 *   human_readable: Physical Appropriation Reading of Takings Clause Boundary
 *   domain: constitutional/property_rights
 *
 * SUMMARY:
 *   This constraint reading interprets the Takings Clause as requiring
 *   compensation only for direct physical seizures or permanent physical
 *   occupations of property. It emerged from early 20th-century jurisprudence
 *   seeking a clear line to limit government compensation liability. The
 *   reading benefits government and regulated property owners by shielding
 *   most regulatory actions from compensation claims, while imposing costs
 *   only on those experiencing physical appropriation. Small farmers affected
 *   by non-physical regulations bear losses without relief, creating an
 *   excluded group with identity-locked exit due to their occupational and
 *   cultural ties to the land.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(takings_clause_boundary__physical_appropriation_reading__mpvic_d2, 0.35).
domain_priors:suppression_score(takings_clause_boundary__physical_appropriation_reading__mpvic_d2, 0.25).
domain_priors:theater_ratio(takings_clause_boundary__physical_appropriation_reading__mpvic_d2, 0.15).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__mpvic_d2, extractiveness, 0.35).
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__mpvic_d2, suppression_requirement, 0.25).
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__mpvic_d2, theater_ratio, 0.15).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__mpvic_d2, accessibility_collapse, 0.65).
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__mpvic_d2, resistance, 0.4).

% --- Constraint claim ---
narrative_ontology:constraint_claim(takings_clause_boundary__physical_appropriation_reading__mpvic_d2, rope).
narrative_ontology:human_readable(takings_clause_boundary__physical_appropriation_reading__mpvic_d2, "Physical Appropriation Reading of Takings Clause Boundary").
narrative_ontology:topic_domain(takings_clause_boundary__physical_appropriation_reading__mpvic_d2, "constitutional/property_rights").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(takings_clause_boundary__physical_appropriation_reading__mpvic_d2, '117f4eea-c16d-49af-a84b-ddd6184fd150').
narrative_ontology:cs_kernel_codification('117f4eea-c16d-49af-a84b-ddd6184fd150', formalized).
narrative_ontology:cs_authority_grounding('117f4eea-c16d-49af-a84b-ddd6184fd150', lineage).
narrative_ontology:cs_interpretation_layer_present('117f4eea-c16d-49af-a84b-ddd6184fd150').
narrative_ontology:cs_reading_relation('117f4eea-c16d-49af-a84b-ddd6184fd150', takings_clause_boundary__regulatory_takings_reading__mpvic_d2, forecloses).
narrative_ontology:cs_reading_relation('117f4eea-c16d-49af-a84b-ddd6184fd150', takings_clause_boundary__categorical_takings_reading__mpvic_d2, influences).
narrative_ontology:cs_axiom('117f4eea-c16d-49af-a84b-ddd6184fd150', foundational, compensation_only_for_physical_appropriation).
narrative_ontology:cs_axiom_status(compensation_only_for_physical_appropriation, holdable).
narrative_ontology:cs_axiom_grounding('117f4eea-c16d-49af-a84b-ddd6184fd150', compensation_only_for_physical_appropriation, deontological).
narrative_ontology:cs_axiom('117f4eea-c16d-49af-a84b-ddd6184fd150', secondary, regulatory_losses_as_background_risk).
narrative_ontology:cs_axiom_status(regulatory_losses_as_background_risk, holdable).
narrative_ontology:cs_axiom_grounding('117f4eea-c16d-49af-a84b-ddd6184fd150', regulatory_losses_as_background_risk, conventional).
narrative_ontology:cs_reference_frame('117f4eea-c16d-49af-a84b-ddd6184fd150', physical_takings_paradigm).
narrative_ontology:cs_drift_state('117f4eea-c16d-49af-a84b-ddd6184fd150', contemporary_regulatory_state, gap(authority_erosion, minor, false)).
narrative_ontology:cs_created_at('117f4eea-c16d-49af-a84b-ddd6184fd150', '').
narrative_ontology:cs_kernel_id(takings_clause_boundary__physical_appropriation_reading__mpvic_d2, takings_clause_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(takings_clause_boundary__physical_appropriation_reading__mpvic_d2, government).
narrative_ontology:constraint_beneficiary(takings_clause_boundary__physical_appropriation_reading__mpvic_d2, regulated_property_owners).
narrative_ontology:constraint_victim(takings_clause_boundary__physical_appropriation_reading__mpvic_d2, physically_dispossessed_owners).
narrative_ontology:constraint_vindicates(takings_clause_boundary__physical_appropriation_reading__mpvic_d2, clear_line_rule_for_takings).
narrative_ontology:constraint_vindicates(takings_clause_boundary__physical_appropriation_reading__mpvic_d2, administrative_efficiency_in_land_use_regulation).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Sets and enforces the boundary of the Takings Clause; retains broad power to regulate property without compensation unless there is a direct physical seizure or permanent physical occupation. Benefits from regulatory flexibility and avoidance of compensation payouts for most land-use regulations.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__physical_appropriation_reading__mpvic_d2, government, agenda_setter,
    institutional, generational, arbitrage, national).

% Gain from the constraint's limitation on compensation liability, as most regulatory actions (even those diminishing economic value) do not trigger payment. They bear regulatory losses as background risk but avoid the uncertainty and cost of a broader takings definition.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__physical_appropriation_reading__mpvic_d2, regulated_property_owners, beneficiary,
    organized, biographical, constrained, national).

% Suffer direct physical seizures or permanent physical occupations of their property (e.g., government installation of permanent fixtures, military occupation, flooding) and receive just compensation. Their set is narrow—only those experiencing physical appropriation qualify for relief.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__physical_appropriation_reading__mpvic_d2, physically_dispossessed_owners, payer,
    powerless, biographical, trapped, local).

% Bear regulatory losses that render land unusable (e.g., wetlands restrictions, downzoning) but receive no compensation because no physical seizure occurred. They are excluded from the constraint's protection and cannot exit their identity as farmers tied to the land.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__physical_appropriation_reading__mpvic_d2, small_farmers_affected_by_regulation, excluded,
    powerless, biographical, identity_locked, regional).

% Analyze the Takings Clause and its interpretations; observe the structural asymmetry between physical appropriation and regulatory takings readings.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__physical_appropriation_reading__mpvic_d2, constitutional_scholars, observer,
    analytical, civilizational, analytical, national).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a clear, administrable rule for when the government must compensate property owners, reducing litigation and administrative burden by limiting compensation to physically invasive actions.
% TRANSFER_FUNCTION: Moves the cost of just compensation from the government to those who suffer direct physical seizures or permanent physical occupations of property, leaving regulatory losses uncompensated.
% ABSENT_VOICES: Small farmers and landowners affected by non-physical regulations that destroy economic value would object if present; they are excluded due to the constraint's narrow scope and regional/local exit options.
% DISAPPEARANCE_RATIONALE: If the physical appropriation rule vanished overnight, governments would face compensation claims for a wide range of regulations (e.g., environmental restrictions, zoning changes), altering fiscal behavior and increasing litigation; property owners would gain protection for regulatory losses, shifting the balance of land-use power.
% FOUNDING_PROBLEM: Early disputes over government takings required a clear standard to distinguish non-compensable regulation from compensable seizure, avoiding ad hoc determinations and ensuring predictable property rights.
% FOUNDING_PROBLEM_CORROBORATION: Historical legal scholars and early Supreme Court attest the founding problem was the need for a bright-line rule to prevent arbitrary compensation demands; modern property rights scholars outside the benefiting parties confirm the problem persists for those suffering non-compensable regulatory losses.
narrative_ontology:disappearance_verdict(takings_clause_boundary__physical_appropriation_reading__mpvic_d2, world_rearranges).
narrative_ontology:founding_problem_status(takings_clause_boundary__physical_appropriation_reading__mpvic_d2, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(takings_clause_boundary__physical_appropriation_reading__mpvic_d2, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(takings_clause_boundary__physical_appropriation_reading__mpvic_d2, 'none', 1).
narrative_ontology:epsilon_provenance(takings_clause_boundary__physical_appropriation_reading__mpvic_d2, 0.35, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(takings_clause_boundary__physical_appropriation_reading__mpvic_d2_tests).
:- end_tests(takings_clause_boundary__physical_appropriation_reading__mpvic_d2_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is low (0.35) because the constraint limits compensation to a narrow set of cases, keeping government costs low. Suppression is low (0.25) as the rule is generally accepted and enforced without significant coercion; alternatives exist for most regulatory actions. Theater ratio is low (0.15) indicating minimal performative activity—the rule functions as intended. Accessibility collapse (0.65) reflects that once the rule is understood, alternative interpretations (e.g., regulatory takings) are largely excluded from mainstream legal discourse. Resistance (0.4) indicates moderate pushback from those harmed by non-compensable regulations, but not enough to overturn the rule.
 *
 * PERSPECTIVAL GAP:
 *   From the government's and regulated owners' perspective, the constraint is a coordination device that prevents open-ended liability. From the perspective of physically dispossessed owners, it ensures compensation for clear losses. From the perspective of small farmers with regulatory losses, it functions as an extraction mechanism that denies relief despite severe harm, creating a perspectival gap between those inside and outside the compensation boundary.
 *
 * DIRECTIONALITY LOGIC:
 *   Government is a structural beneficiary (avoids compensation costs for most regulations, d near 0.0). Regulated property owners are beneficiaries (gain regulatory certainty without payment, d near 0.0). Physically dispossessed owners are full targets (bear costs of loss but receive compensation, d near 1.0). Small farmers affected by regulation are excluded and identity-locked (cannot exit their farming identity, bear uncompensated losses, d near 1.0 due to trapped exit despite beneficiary-like role in other contexts).
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate (compensation for takings) has not outlived its function; it remains physically grounded and administrable. No mandatrophy is present—the constraint's narrow scope serves its original purpose of limiting compensation to clear cases without becoming inertial or performative.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    regulatory_takings_boundary_ambiguity,
    'Should regulations that destroy economic value but involve no physical seizure trigger compensation under the Takings Clause?',
    'Supreme Court reconsideration of Penn Central factors or congressional legislation defining compensable regulatory losses.',
    'If resolved in favor of compensation for regulatory losses, this reading''s narrow victim set would expand, increasing extractiveness and potentially shifting classification toward tangled_rope or snare. If resolved against, the reading''s coordination function strengthens.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(regulatory_takings_boundary_ambiguity, empirical, 'Whether the Takings Clause extends beyond physical appropriation to regulatory takings').

omega_variable(
    identity_locked_farmer_exit_ambiguity,
    'Are small farmers affected by non-compensable regulations truly identity-locked, or could viable exit options exist with sufficient support?',
    'Longitudinal studies of farmers offered transition assistance (e.g., buyouts, retraining) to assess whether identity lock persists when material alternatives are provided.',
    'If identity lock is mitigable, the excluded group''s exit options would shift from identity_locked to constrained or mobile, reducing their effective directionality and lowering the constraint''s asymmetrical extraction profile. If identity lock is inherent, the current characterization stands.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(identity_locked_farmer_exit_ambiguity, conceptual, 'Whether the identity_locked exit option for small farmers is structurally fixed or amenable to intervention').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(takings_clause_boundary__physical_appropriation_reading__mpvic_d2, 1870, 2020).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(taki_tr_t1870, takings_clause_boundary__physical_appropriation_reading__mpvic_d2, theater_ratio, 1870, 0.05).
narrative_ontology:measurement(taki_tr_t1900, takings_clause_boundary__physical_appropriation_reading__mpvic_d2, theater_ratio, 1900, 0.07).
narrative_ontology:measurement(taki_tr_t1920, takings_clause_boundary__physical_appropriation_reading__mpvic_d2, theater_ratio, 1920, 0.09).
narrative_ontology:measurement(taki_tr_t1950, takings_clause_boundary__physical_appropriation_reading__mpvic_d2, theater_ratio, 1950, 0.11).
narrative_ontology:measurement(taki_tr_t1980, takings_clause_boundary__physical_appropriation_reading__mpvic_d2, theater_ratio, 1980, 0.12).
narrative_ontology:measurement(taki_tr_t2000, takings_clause_boundary__physical_appropriation_reading__mpvic_d2, theater_ratio, 2000, 0.13).
narrative_ontology:measurement(taki_tr_t2020, takings_clause_boundary__physical_appropriation_reading__mpvic_d2, theater_ratio, 2020, 0.15).

% Extraction over time
narrative_ontology:measurement(taki_be_t1870, takings_clause_boundary__physical_appropriation_reading__mpvic_d2, base_extractiveness, 1870, 0.1).
narrative_ontology:measurement(taki_be_t1900, takings_clause_boundary__physical_appropriation_reading__mpvic_d2, base_extractiveness, 1900, 0.15).
narrative_ontology:measurement(taki_be_t1920, takings_clause_boundary__physical_appropriation_reading__mpvic_d2, base_extractiveness, 1920, 0.2).
narrative_ontology:measurement(taki_be_t1950, takings_clause_boundary__physical_appropriation_reading__mpvic_d2, base_extractiveness, 1950, 0.25).
narrative_ontology:measurement(taki_be_t1980, takings_clause_boundary__physical_appropriation_reading__mpvic_d2, base_extractiveness, 1980, 0.3).
narrative_ontology:measurement(taki_be_t2000, takings_clause_boundary__physical_appropriation_reading__mpvic_d2, base_extractiveness, 2000, 0.33).
narrative_ontology:measurement(taki_be_t2020, takings_clause_boundary__physical_appropriation_reading__mpvic_d2, base_extractiveness, 2020, 0.35).

% Suppression requirement over time
narrative_ontology:measurement(taki_su_t1870, takings_clause_boundary__physical_appropriation_reading__mpvic_d2, suppression_requirement, 1870, 0.1).
narrative_ontology:measurement(taki_su_t1900, takings_clause_boundary__physical_appropriation_reading__mpvic_d2, suppression_requirement, 1900, 0.12).
narrative_ontology:measurement(taki_su_t1920, takings_clause_boundary__physical_appropriation_reading__mpvic_d2, suppression_requirement, 1920, 0.15).
narrative_ontology:measurement(taki_su_t1950, takings_clause_boundary__physical_appropriation_reading__mpvic_d2, suppression_requirement, 1950, 0.18).
narrative_ontology:measurement(taki_su_t1980, takings_clause_boundary__physical_appropriation_reading__mpvic_d2, suppression_requirement, 1980, 0.2).
narrative_ontology:measurement(taki_su_t2000, takings_clause_boundary__physical_appropriation_reading__mpvic_d2, suppression_requirement, 2000, 0.22).
narrative_ontology:measurement(taki_su_t2020, takings_clause_boundary__physical_appropriation_reading__mpvic_d2, suppression_requirement, 2020, 0.25).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

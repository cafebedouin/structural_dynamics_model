% ============================================================================
% CONSTRAINT STORY: takings_clause_boundary__physical_appropriation_reading__msun_d2
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_takings_clause_boundary__physical_appropriation_reading__msun_d2, []).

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
    narrative_ontology:stakeholder_gain_flow/2,
    narrative_ontology:fixing_cost_class/2,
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
 *   constraint_id: takings_clause_boundary__physical_appropriation_reading__msun_d2
 *   human_readable: Physical Appropriation Reading of the Takings Clause
 *   domain: legal/constitutional
 *
 * SUMMARY:
 *   This constraint story represents the physical appropriation reading of
 *   the Takings Clause, which holds that only direct physical seizures or
 *   permanent physical occupations of property trigger the constitutional
 *   requirement for just compensation. Regulatory actions that diminish
 *   property value, even substantially, do not constitute takings under this
 *   reading. The kernel is the Takings Clause itself, with competing readings
 *   differing on what kinds of government actions require compensation. This
 *   reading draws a bright line at physical appropriation, leaving regulatory
 *   losses as non-compensable background risk for property owners.
 *
 * KEY AGENTS:
 *   - property_owners: Primary beneficiary (organized/constrained) — bears regulatory losses as background risk, benefits from predictable rules and limited compensation obligation
 *   - government: Primary agenda_setter (institutional/arbitrage) — sets regulatory policy, pays compensation only for physical takings, retains broad regulatory power
 *   - general_public: Secondary beneficiary (organized/analytical) — benefits from uncompensated regulation for public goods, gains from infrastructure enabled by regulatory takings
 *   - Analytical observer: Sees the structural trade-off between predictability and compensation scope
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(takings_clause_boundary__physical_appropriation_reading__msun_d2, 0.35).
domain_priors:suppression_score(takings_clause_boundary__physical_appropriation_reading__msun_d2, 0.25).
domain_priors:theater_ratio(takings_clause_boundary__physical_appropriation_reading__msun_d2, 0.15).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__msun_d2, extractiveness, 0.35).
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__msun_d2, suppression_requirement, 0.25).
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__msun_d2, theater_ratio, 0.15).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__msun_d2, accessibility_collapse, 0.7).
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__msun_d2, resistance, 0.4).

% --- Constraint claim ---
narrative_ontology:constraint_claim(takings_clause_boundary__physical_appropriation_reading__msun_d2, rope).
narrative_ontology:human_readable(takings_clause_boundary__physical_appropriation_reading__msun_d2, "Physical Appropriation Reading of the Takings Clause").
narrative_ontology:topic_domain(takings_clause_boundary__physical_appropriation_reading__msun_d2, "legal/constitutional").

narrative_ontology:has_sunset_clause(takings_clause_boundary__physical_appropriation_reading__msun_d2).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(takings_clause_boundary__physical_appropriation_reading__msun_d2, '5d4903c6-3cbe-49ac-9b36-51c3c5e53d16').
narrative_ontology:cs_kernel_codification('5d4903c6-3cbe-49ac-9b36-51c3c5e53d16', formalized).
narrative_ontology:cs_authority_grounding('5d4903c6-3cbe-49ac-9b36-51c3c5e53d16', lineage).
narrative_ontology:cs_interpretation_layer_present('5d4903c6-3cbe-49ac-9b36-51c3c5e53d16').
narrative_ontology:cs_reading_relation('5d4903c6-3cbe-49ac-9b36-51c3c5e53d16', takings_clause_boundary__categorical_takings_reading__msun_d2, coexists_with).
narrative_ontology:cs_reading_relation('5d4903c6-3cbe-49ac-9b36-51c3c5e53d16', takings_clause_boundary__regulatory_takings_reading__msun_d2, influences).
narrative_ontology:cs_axiom('5d4903c6-3cbe-49ac-9b36-51c3c5e53d16', foundational, physical_appropriation_is_taking).
narrative_ontology:cs_axiom_status(physical_appropriation_is_taking, holdable).
narrative_ontology:cs_axiom_grounding('5d4903c6-3cbe-49ac-9b36-51c3c5e53d16', physical_appropriation_is_taking, deontological).
narrative_ontology:cs_axiom('5d4903c6-3cbe-49ac-9b36-51c3c5e53d16', foundational, regulatory_value_loss_is_not_taking).
narrative_ontology:cs_axiom_status(regulatory_value_loss_is_not_taking, holdable).
narrative_ontology:cs_axiom_grounding('5d4903c6-3cbe-49ac-9b36-51c3c5e53d16', regulatory_value_loss_is_not_taking, deontological).
narrative_ontology:cs_reference_frame('5d4903c6-3cbe-49ac-9b36-51c3c5e53d16', physical_appropriation_framework).
narrative_ontology:cs_drift_state('5d4903c6-3cbe-49ac-9b36-51c3c5e53d16', contemporary_regulatory_state, gap(practice_drift, minor, false)).
narrative_ontology:cs_created_at('5d4903c6-3cbe-49ac-9b36-51c3c5e53d16', '2026-06-12T10:30:00Z').
narrative_ontology:cs_kernel_id(takings_clause_boundary__physical_appropriation_reading__msun_d2, takings_clause_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(takings_clause_boundary__physical_appropriation_reading__msun_d2, property_owners).
narrative_ontology:constraint_beneficiary(takings_clause_boundary__physical_appropriation_reading__msun_d2, general_public).
narrative_ontology:constraint_vindicates(takings_clause_boundary__physical_appropriation_reading__msun_d2, physical_appropriation_doctrine).
narrative_ontology:constraint_vindicates(takings_clause_boundary__physical_appropriation_reading__msun_d2, clear_line_rule_favors_predictability).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hold title to real and personal property; bear regulatory losses as non-compensable background risk under this reading, but receive compensation only for direct physical seizures or permanent occupations by government.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__physical_appropriation_reading__msun_d2, property_owners, beneficiary,
    organized, generational, constrained, national).

% Sets and enforces regulatory policy; pays compensation only when it physically seizes or permanently occupies property; retains broad power to regulate use and value without triggering the Takings Clause.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__physical_appropriation_reading__msun_d2, government, agenda_setter,
    institutional, generational, arbitrage, national).

% Benefits from government's ability to regulate for health, safety, and welfare without compensation obligations; gains from infrastructure and public projects enabled by regulatory takings that do not require payment under this reading.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__physical_appropriation_reading__msun_d2, general_public, beneficiary,
    organized, civilizational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(takings_clause_boundary__physical_appropriation_reading__msun_d2, diffuse).
narrative_ontology:fixing_cost_class(takings_clause_boundary__physical_appropriation_reading__msun_d2, cheap).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Draws a clear line between non-compensable regulation and compensable physical appropriation, reducing litigation and providing predictable rules for government action and property investment.
% TRANSFER_FUNCTION: Moves the obligation to pay compensation from the government to the property owner only when government physically takes possession of property; regulatory actions that diminish value do not trigger this transfer.
% ABSENT_VOICES: Owners of property subjected to value-destroying but non-physical regulations would object if present; they are excluded because the rule draws the line at physical appropriation, not economic impact.
% DISAPPEARANCE_RATIONALE: If the physical appropriation rule vanished overnight, governments would face compensation claims for a wide range of regulatory actions, potentially chilling land-use and environmental regulation; property owners would gain new compensation rights for regulatory losses, altering the balance of power in land-use planning.
% FOUNDING_PROBLEM: Early republic faced ad hoc and unpredictable compensation claims for government actions affecting property, undermining investment and necessitating a clear rule to distinguish non-compensable regulation from compensable takings.
% FOUNDING_PROBLEM_CORROBORATION: Historical scholars and constitutional historians outside the judiciary attest that the founding problem of unpredictable takings claims was live in the founding era and remains relevant in debates over regulatory takings.
narrative_ontology:disappearance_verdict(takings_clause_boundary__physical_appropriation_reading__msun_d2, world_rearranges).
narrative_ontology:founding_problem_status(takings_clause_boundary__physical_appropriation_reading__msun_d2, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(takings_clause_boundary__physical_appropriation_reading__msun_d2, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(takings_clause_boundary__physical_appropriation_reading__msun_d2, 'none', 1).
narrative_ontology:epsilon_provenance(takings_clause_boundary__physical_appropriation_reading__msun_d2, 0.35, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(takings_clause_boundary__physical_appropriation_reading__msun_d2_tests).
:- end_tests(takings_clause_boundary__physical_appropriation_reading__msun_d2_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.35) because the constraint limits compensation to physical appropriations, leaving most regulatory burdens on property owners uncompensated; suppression is low (0.25) because the rule does not rely on coercion to maintain its line — it is a clear doctrinal boundary that governments generally follow to avoid litigation; theater ratio is low (0.15) because the rule is functionally applied in most jurisdictions, with little performative deviation; accessibility collapse is high (0.70) because once the physical line is understood, alternatives to compensation for regulatory losses are largely closed off; resistance is moderate (0.40) because property owners affected by value-destroying regulations often resist the rule, seeking expansion to regulatory takings.
 *
 * PERSPECTIVAL GAP:
 *   Property owners experience the constraint as a mixed bag: protected from sudden physical dispossession by the compensation requirement, but exposed to uncompensated regulatory losses. Government experiences it as a mostly enabling constraint that allows regulation without payment, except when it chooses to take property. The public sees it as enabling beneficial regulation. These divergent experiences arise from the structural asymmetry in who bears costs when the line is crossed.
 *
 * DIRECTIONALITY LOGIC:
 *   Government is the structural beneficiary in its role as regulator (avoids compensation costs for most actions, retains power — d near beneficiary end), but acts as payer when it physically appropriates property (d shifts toward target during such actions). Property owners are net beneficiaries overall: they avoid compensation for regulatory losses (beneficiary-leaning) but bear the cost when physically dispossessed (target-leaning), with the beneficiary side dominating due to the narrow scope of physical takings. The general public benefits from regulatory freedom without compensation obligations. Exit options reflect that property owners cannot exit ownership easily (constrained), government can exit regulatory roles via policy change (arbitrage), and the public has analytical exit via discourse.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint is not mandatrophic because it serves a genuine coordination function: providing a clear, predictable rule that reduces litigation and guides investment. Its sunset clause (expiry 2031-12-31) acknowledges that the rule may need re-evaluation, but its current function is active and not purely inertial. The theater ratio remains low, indicating minimal performative maintenance relative to function.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_physical_vs_regulatory_scope,
    'Is the Takings Clause best read as limited to physical appropriations, or should it extend to regulatory actions that destroy economic value?',
    'Historical analysis of founding-era compensation practices and judicial doctrine evolution; empirical study of investment effects under different readings.',
    'If the physical appropriation reading is correct, property owners bear regulatory losses as background risk and government regulation is less constrained; if the regulatory takings reading gains ground, compensation obligations expand significantly.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_physical_vs_regulatory_scope, empirical, 'Whether the Takings Clause''s compensation trigger is limited to physical takings or includes regulatory takings').

omega_variable(
    sunset_clause_relevance_2031,
    'Does the explicit sunset clause (expiry 2031-12-31) reflect a genuine need for re-evaluation, or is it a theatrical element with no functional impact?',
    'Legislative history of the clause''s enactment; tracking of renewal efforts as 2031 approaches; analysis of whether the rule has accumulated drift requiring revision.',
    'If the sunset clause reflects a real need, the constraint may evolve toward a broader or narrower reading after 2031; if theatrical, the rule persists unchanged despite the clause.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(sunset_clause_relevance_2031, conceptual, 'Whether the sunset clause indicates functional obsolescence or is merely procedural').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(takings_clause_boundary__physical_appropriation_reading__msun_d2, 2024, 2031).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(takings_clause_boundary__physical_appropriation_reading__msun_d2_tr_t2024, takings_clause_boundary__physical_appropriation_reading__msun_d2, theater_ratio, 2024, 0.12).
narrative_ontology:measurement(takings_clause_boundary__physical_appropriation_reading__msun_d2_tr_t2026, takings_clause_boundary__physical_appropriation_reading__msun_d2, theater_ratio, 2026, 0.13).
narrative_ontology:measurement(takings_clause_boundary__physical_appropriation_reading__msun_d2_tr_t2028, takings_clause_boundary__physical_appropriation_reading__msun_d2, theater_ratio, 2028, 0.14).
narrative_ontology:measurement(takings_clause_boundary__physical_appropriation_reading__msun_d2_tr_t2030, takings_clause_boundary__physical_appropriation_reading__msun_d2, theater_ratio, 2030, 0.15).
narrative_ontology:measurement(takings_clause_boundary__physical_appropriation_reading__msun_d2_tr_t2031, takings_clause_boundary__physical_appropriation_reading__msun_d2, theater_ratio, 2031, 0.15).

% Extraction over time
narrative_ontology:measurement(takings_clause_boundary__physical_appropriation_reading__msun_d2_be_t2024, takings_clause_boundary__physical_appropriation_reading__msun_d2, base_extractiveness, 2024, 0.3).
narrative_ontology:measurement(takings_clause_boundary__physical_appropriation_reading__msun_d2_be_t2026, takings_clause_boundary__physical_appropriation_reading__msun_d2, base_extractiveness, 2026, 0.32).
narrative_ontology:measurement(takings_clause_boundary__physical_appropriation_reading__msun_d2_be_t2028, takings_clause_boundary__physical_appropriation_reading__msun_d2, base_extractiveness, 2028, 0.34).
narrative_ontology:measurement(takings_clause_boundary__physical_appropriation_reading__msun_d2_be_t2030, takings_clause_boundary__physical_appropriation_reading__msun_d2, base_extractiveness, 2030, 0.35).
narrative_ontology:measurement(takings_clause_boundary__physical_appropriation_reading__msun_d2_be_t2031, takings_clause_boundary__physical_appropriation_reading__msun_d2, base_extractiveness, 2031, 0.35).

% Suppression requirement over time
narrative_ontology:measurement(takings_clause_boundary__physical_appropriation_reading__msun_d2_su_t2024, takings_clause_boundary__physical_appropriation_reading__msun_d2, suppression_requirement, 2024, 0.22).
narrative_ontology:measurement(takings_clause_boundary__physical_appropriation_reading__msun_d2_su_t2026, takings_clause_boundary__physical_appropriation_reading__msun_d2, suppression_requirement, 2026, 0.23).
narrative_ontology:measurement(takings_clause_boundary__physical_appropriation_reading__msun_d2_su_t2028, takings_clause_boundary__physical_appropriation_reading__msun_d2, suppression_requirement, 2028, 0.24).
narrative_ontology:measurement(takings_clause_boundary__physical_appropriation_reading__msun_d2_su_t2030, takings_clause_boundary__physical_appropriation_reading__msun_d2, suppression_requirement, 2030, 0.25).
narrative_ontology:measurement(takings_clause_boundary__physical_appropriation_reading__msun_d2_su_t2031, takings_clause_boundary__physical_appropriation_reading__msun_d2, suppression_requirement, 2031, 0.25).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

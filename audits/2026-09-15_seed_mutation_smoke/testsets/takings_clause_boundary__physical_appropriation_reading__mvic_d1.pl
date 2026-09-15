% ============================================================================
% CONSTRAINT STORY: takings_clause_boundary__physical_appropriation_reading__mvic_d1
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-13
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_takings_clause_boundary__physical_appropriation_reading__mvic_d1, []).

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
 *   constraint_id: takings_clause_boundary__physical_appropriation_reading__mvic_d1
 *   human_readable: Physical Appropriation Takings Clause Boundary
 *   domain: legal/constitutional
 *
 * SUMMARY:
 *   This constraint reading holds that only direct physical seizures or
 *   permanent physical occupations of property trigger the Fifth Amendment's
 *   just compensation requirement. Regulatory actions that diminish economic
 *   value but do not involve physical appropriation are not compensable
 *   takings under this reading. The Ossary Ferrymen's Guild bears costs
 *   through physical dispossession with no benefits, while government retains
 *   broad regulatory power and property owners suffer regulatory losses as
 *   background risk. The judiciary interprets and applies this boundary.
 *
 * KEY AGENTS:
 *   - ossary_ferrymen_guild: Primary target (powerless/trapped) — bears extraction through physical dispossession
 *   - government: Primary beneficiary (institutional/arbitrage) — benefits from retained regulatory power without compensation obligation
 *   - property_owners: Secondary beneficiary (moderate/constrained) — benefits from government's regulatory power but bears regulatory losses as background risk
 *   - judiciary: Analytical observer — sees full structure and applies the physical appropriation test
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(takings_clause_boundary__physical_appropriation_reading__mvic_d1, 0.25).
domain_priors:suppression_score(takings_clause_boundary__physical_appropriation_reading__mvic_d1, 0.15).
domain_priors:theater_ratio(takings_clause_boundary__physical_appropriation_reading__mvic_d1, 0.1).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__mvic_d1, extractiveness, 0.25).
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__mvic_d1, suppression_requirement, 0.15).
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__mvic_d1, theater_ratio, 0.1).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__mvic_d1, accessibility_collapse, 0.9).
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__mvic_d1, resistance, 0.05).

% --- Constraint claim ---
narrative_ontology:constraint_claim(takings_clause_boundary__physical_appropriation_reading__mvic_d1, mountain).
narrative_ontology:human_readable(takings_clause_boundary__physical_appropriation_reading__mvic_d1, "Physical Appropriation Takings Clause Boundary").
narrative_ontology:topic_domain(takings_clause_boundary__physical_appropriation_reading__mvic_d1, "legal/constitutional").

domain_priors:emerges_naturally(takings_clause_boundary__physical_appropriation_reading__mvic_d1).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(takings_clause_boundary__physical_appropriation_reading__mvic_d1, '72ed5d04-0b04-4d4a-b9bd-358128fc35ec').
narrative_ontology:cs_kernel_codification('72ed5d04-0b04-4d4a-b9bd-358128fc35ec', formalized).
narrative_ontology:cs_authority_grounding('72ed5d04-0b04-4d4a-b9bd-358128fc35ec', extraction).
narrative_ontology:cs_interpretation_layer_present('72ed5d04-0b04-4d4a-b9bd-358128fc35ec').
narrative_ontology:cs_reading_relation('72ed5d04-0b04-4d4a-b9bd-358128fc35ec', takings_clause_boundary__regulatory_takings_reading, coexists_with).
narrative_ontology:cs_reading_relation('72ed5d04-0b04-4d4a-b9bd-358128fc35ec', takings_clause_boundary__categorical_takings_reading, coexists_with).
narrative_ontology:cs_axiom('72ed5d04-0b04-4d4a-b9bd-358128fc35ec', foundational, compensation_required_only_for_physical_appropriation).
narrative_ontology:cs_axiom_status(compensation_required_only_for_physical_appropriation, holdable).
narrative_ontology:cs_axiom_grounding('72ed5d04-0b04-4d4a-b9bd-358128fc35ec', compensation_required_only_for_physical_appropriation, deontological).
narrative_ontology:cs_reference_frame('72ed5d04-0b04-4d4a-b9bd-358128fc35ec', founding_era_takings_understanding).
narrative_ontology:cs_drift_state('72ed5d04-0b04-4d4a-b9bd-358128fc35ec', contemporary_regulatory_state, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('72ed5d04-0b04-4d4a-b9bd-358128fc35ec', '').
narrative_ontology:cs_kernel_id(takings_clause_boundary__physical_appropriation_reading__mvic_d1, takings_clause_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_victim(takings_clause_boundary__physical_appropriation_reading__mvic_d1, ossary_ferrymen_guild).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(takings_clause_boundary__physical_appropriation_reading__mvic_d1, property_owners).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Receives no benefits from the constraint; bears direct burdens through physical dispossession with no exit options.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__physical_appropriation_reading__mvic_d1, ossary_ferrymen_guild, payer,
    powerless, biographical, trapped, local).

% Sets and administers the takings clause boundary; retains broad regulatory power without compensation obligation for non-physical takings.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__physical_appropriation_reading__mvic_d1, government, agenda_setter,
    institutional, generational, arbitrage, national).

% Benefit from government's retained regulatory power; bear regulatory losses as background risk without compensation entitlement under this reading.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__physical_appropriation_reading__mvic_d1, property_owners, beneficiary,
    moderate, biographical, constrained, national).

% Interprets the takings clause boundary; applies the physical appropriation test to determine compensation requirements.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__physical_appropriation_reading__mvic_d1, judiciary, observer,
    institutional, generational, analytical, national).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Establishes a clear, administrable boundary for when the government must provide just compensation for property takings under the Fifth Amendment.
% TRANSFER_FUNCTION: Moves the burden of loss from the government to the property owner when direct physical seizure or permanent physical occupation occurs; otherwise, regulatory losses remain with the property owner as background risk.
% ABSENT_VOICES: Regulatory takings advocates would object if present; they argue that regulations destroying economic value should trigger compensation but are excluded by the physical appropriation requirement.
% DISAPPEARANCE_RATIONALE: If the physical appropriation boundary vanished overnight, property owners would seek compensation for regulatory takings, leading to widespread litigation and uncertainty over government's regulatory power; the government would face increased compensation claims, potentially constraining its regulatory authority.
% FOUNDING_PROBLEM: Determining when government action constitutes a 'taking' requiring just compensation under the Fifth Amendment, particularly in cases of physical intrusion versus regulatory diminution of value.
% FOUNDING_PROBLEM_CORROBORATION: Legal scholars and historians outside the judiciary attest that the founding problem of defining compensable takings remains live and contested, with competing readings offering different solutions.
narrative_ontology:disappearance_verdict(takings_clause_boundary__physical_appropriation_reading__mvic_d1, world_rearranges).
narrative_ontology:founding_problem_status(takings_clause_boundary__physical_appropriation_reading__mvic_d1, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(takings_clause_boundary__physical_appropriation_reading__mvic_d1, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(takings_clause_boundary__physical_appropriation_reading__mvic_d1, 'none', 1).
narrative_ontology:epsilon_provenance(takings_clause_boundary__physical_appropriation_reading__mvic_d1, 0.25, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(takings_clause_boundary__physical_appropriation_reading__mvic_d1_tests).

% OQ-194: diagnostic probe, NOT a gate. Failure here means the authored
% mountain claim diverges from the story's computed metrics (claim != actual
% is the DR core) -- contested/extractive territory, not a regression. Bars
% (E=<0.25, S=<0.05, AC>=0.85, R=<0.15) are hardcoded; recalibration -> OQ-48.
test(mountain_threshold_validation) :-
    config:param(extractiveness_metric_name, ExtMetricName),
    narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__mvic_d1, ExtMetricName, E),
    domain_priors:suppression_score(takings_clause_boundary__physical_appropriation_reading__mvic_d1, S),
    E =< 0.25,
    S =< 0.05.

test(nl_profile_validation) :-
    domain_priors:emerges_naturally(takings_clause_boundary__physical_appropriation_reading__mvic_d1),
    narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__mvic_d1, accessibility_collapse, AC),
    narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__mvic_d1, resistance, R),
    AC >= 0.85,
    R =< 0.15.

:- end_tests(takings_clause_boundary__physical_appropriation_reading__mvic_d1_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is low (0.25) because compensation is required only in narrow cases of physical appropriation, leaving most regulatory actions without compensation obligation. Suppression is low (0.15) because the constraint relies on clear legal doctrine rather than coercion; alternatives (seeking compensation for regulatory takings) exist but are rejected by courts. Theater ratio is low (0.10) as the constraint's operation is primarily doctrinal and judicial, not performative. Accessibility collapse is high (0.90) because the physical appropriation rule is seen as a near-absolute boundary in constitutional law, leaving little room for alternative interpretations once understood. Resistance is low (0.05) because the constraint faces minimal active opposition; it is widely accepted as a valid interpretive framework.
 *
 * PERSPECTIVAL GAP:
 *   From the Ossary Ferrymen's Guild's perspective (powerless/trapped), the constraint operates as a harsh rule that extracts through physical dispossession with no recourse. From the government's perspective (institutional/arbitrage), it appears as a clear, administrable boundary that preserves regulatory flexibility. Property owners (moderate/constrained) see a mixed picture: they benefit from the government's regulatory power but absorb regulatory losses as background risk. The judiciary (institutional/analytical) views it as a coherent doctrinal test requiring application to specific facts.
 *
 * DIRECTIONALITY LOGIC:
 *   The Ossary Ferrymen's Guild is the structural target (powerless/trapped) — bears direct costs of physical dispossession with no exit. Government is the structural beneficiary (institutional/arbitrage) — sets the rule, retains regulatory power, and avoids compensation obligations for regulatory takings. Property owners are secondary beneficiaries (moderate/constrained) — they benefit from government's retained regulatory power but bear regulatory losses as background risk without compensation. The judiciary acts as an analytical observer (institutional/analytical) — interprets the constraint but does not bear costs or collect benefits.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint does not suffer from mandatrophy; its narrow focus on physical appropriation remains functionally aligned with its original purpose of providing a clear, administrable boundary for compensable takings. It has not atrophied into inert performance, as it continues to shape judicial outcomes and regulatory expectations.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    physical_vs_regulatory_boundary,
    'Is the boundary between physical appropriation and regulatory takings a clear, administrable line in practice, or does it collapse under complex government actions that blend physical and regulatory elements?',
    'Empirical study of takings claims involving hybrid government actions (e.g., physical invasions combined with regulatory restrictions) to determine whether courts consistently apply the physical appropriation test or show signs of doctrinal strain.',
    'If the boundary holds consistently, the physical appropriation reading is validated as a workable doctrine. If courts show inconsistency or strain in hybrid cases, it suggests the boundary is indeterminate, potentially supporting broader readings like regulatory takings.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(physical_vs_regulatory_boundary, empirical, 'Whether the physical appropriation/regulatory takings boundary is determinate in application').

omega_variable(
    historical_fidelity_of_physical_appropriation,
    'Does the physical appropriation reading accurately reflect the historical understanding and application of the takings clause, or is it a modern reconstruction that reads back contemporary distinctions into Founding-era law?',
    'Historical analysis of Founding-era debates, early state constitutions, and pre-20th century judicial interpretations to determine whether a physical appropriation requirement was understood as the boundary for compensable takings.',
    'If historical evidence supports a physical appropriation requirement as the original understanding, the reading is validated as fidelity to the kernel. If evidence shows Founding-era law permitted compensation for regulatory takings or lacked a clear boundary, it suggests the reading is a modern construction.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(historical_fidelity_of_physical_appropriation, empirical, 'Whether the physical appropriation reading is historically grounded in the takings clause''s original understanding').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(takings_clause_boundary__physical_appropriation_reading__mvic_d1, 0, 200).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(taki_tr_t0, takings_clause_boundary__physical_appropriation_reading__mvic_d1, theater_ratio, 0, 0.05).
narrative_ontology:measurement(taki_tr_t50, takings_clause_boundary__physical_appropriation_reading__mvic_d1, theater_ratio, 50, 0.07).
narrative_ontology:measurement(taki_tr_t100, takings_clause_boundary__physical_appropriation_reading__mvic_d1, theater_ratio, 100, 0.08).
narrative_ontology:measurement(taki_tr_t150, takings_clause_boundary__physical_appropriation_reading__mvic_d1, theater_ratio, 150, 0.09).
narrative_ontology:measurement(taki_tr_t200, takings_clause_boundary__physical_appropriation_reading__mvic_d1, theater_ratio, 200, 0.1).

% Extraction over time
narrative_ontology:measurement(taki_be_t0, takings_clause_boundary__physical_appropriation_reading__mvic_d1, base_extractiveness, 0, 0.2).
narrative_ontology:measurement(taki_be_t50, takings_clause_boundary__physical_appropriation_reading__mvic_d1, base_extractiveness, 50, 0.21).
narrative_ontology:measurement(taki_be_t100, takings_clause_boundary__physical_appropriation_reading__mvic_d1, base_extractiveness, 100, 0.22).
narrative_ontology:measurement(taki_be_t150, takings_clause_boundary__physical_appropriation_reading__mvic_d1, base_extractiveness, 150, 0.23).
narrative_ontology:measurement(taki_be_t200, takings_clause_boundary__physical_appropriation_reading__mvic_d1, base_extractiveness, 200, 0.25).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(takings_clause_boundary__physical_appropriation_reading__mvic_d1, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

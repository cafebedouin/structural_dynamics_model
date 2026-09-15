% ============================================================================
% CONSTRAINT STORY: price_formation_kernel__naturalist_reading__msun_d1
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_price_formation_kernel__naturalist_reading__msun_d1, []).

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
 *   constraint_id: price_formation_kernel__naturalist_reading__msun_d1
 *   human_readable: Price Formation Naturalist Reading
 *   domain: political_economy
 *
 * SUMMARY:
 *   Price formation is a natural equilibrium process reflecting objective
 *   scarcity and preference. This naturalist reading views prices as
 *   discovered signals in decentralized exchange, not as constructed
 *   instruments of power or policy. The constraint has no beneficiaries or
 *   victims because it describes a structural feature of reality under
 *   idealized conditions (complete information, atomistic agents, no
 *   externalities). Policy interventions such as rent control or zoning are
 *   seen as creating deadweight loss by preventing the equilibrium from
 *   forming.
 *
 * KEY AGENTS:
 *   - market_participants: Analytical observers — see prices as signals coordinating exchange without extraction or imposition
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(price_formation_kernel__naturalist_reading__msun_d1, 0.0).
domain_priors:suppression_score(price_formation_kernel__naturalist_reading__msun_d1, 0.1).
domain_priors:theater_ratio(price_formation_kernel__naturalist_reading__msun_d1, 0.05).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(price_formation_kernel__naturalist_reading__msun_d1, extractiveness, 0.0).
narrative_ontology:constraint_metric(price_formation_kernel__naturalist_reading__msun_d1, suppression_requirement, 0.1).
narrative_ontology:constraint_metric(price_formation_kernel__naturalist_reading__msun_d1, theater_ratio, 0.05).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(price_formation_kernel__naturalist_reading__msun_d1, accessibility_collapse, 0.95).
narrative_ontology:constraint_metric(price_formation_kernel__naturalist_reading__msun_d1, resistance, 0.02).

% --- Constraint claim ---
narrative_ontology:constraint_claim(price_formation_kernel__naturalist_reading__msun_d1, mountain).
narrative_ontology:human_readable(price_formation_kernel__naturalist_reading__msun_d1, "Price Formation Naturalist Reading").
narrative_ontology:topic_domain(price_formation_kernel__naturalist_reading__msun_d1, "political_economy").

domain_priors:emerges_naturally(price_formation_kernel__naturalist_reading__msun_d1).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(price_formation_kernel__naturalist_reading__msun_d1, '5ccbadee-0752-4b85-a798-fbe3d7c681ab').
narrative_ontology:cs_kernel_codification('5ccbadee-0752-4b85-a798-fbe3d7c681ab', formalized).
narrative_ontology:cs_authority_grounding('5ccbadee-0752-4b85-a798-fbe3d7c681ab', expertise).
narrative_ontology:cs_reading_relation('5ccbadee-0752-4b85-a798-fbe3d7c681ab', price_formation_kernel__institutional_reading__msun_d1, coexists_with).
narrative_ontology:cs_reading_relation('5ccbadee-0752-4b85-a798-fbe3d7c681ab', price_formation_kernel__georgist_reading__msun_d1, coexists_with).
narrative_ontology:cs_reading_relation('5ccbadee-0752-4b85-a798-fbe3d7c681ab', price_formation_kernel__financialization_reading__msun_d1, coexists_with).
narrative_ontology:cs_axiom('5ccbadee-0752-4b85-a798-fbe3d7c681ab', foundational, price_reflects_marginal_substitution).
narrative_ontology:cs_axiom_status(price_reflects_marginal_substitution, holdable).
narrative_ontology:cs_axiom_grounding('5ccbadee-0752-4b85-a798-fbe3d7c681ab', price_reflects_marginal_substitution, empirically_contingent).
narrative_ontology:cs_axiom('5ccbadee-0752-4b85-a798-fbe3d7c681ab', foundational, no_systematic_distortion_from_power).
narrative_ontology:cs_axiom_status(no_systematic_distortion_from_power, holdable).
narrative_ontology:cs_axiom_grounding('5ccbadee-0752-4b85-a798-fbe3d7c681ab', no_systematic_distortion_from_power, empirically_contingent).
narrative_ontology:cs_created_at('5ccbadee-0752-4b85-a798-fbe3d7c681ab', '').
narrative_ontology:cs_kernel_id(price_formation_kernel__naturalist_reading__msun_d1, price_formation_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_vindicates(price_formation_kernel__naturalist_reading__msun_d1, law_of_supply_and_demand).
narrative_ontology:constraint_vindicates(price_formation_kernel__naturalist_reading__msun_d1, marginal_utility_theory).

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
% COORDINATION_FUNCTION: Coordinates decentralized exchange through price signals that reflect relative scarcity and subjective valuations.
% TRANSFER_FUNCTION: Moves information about scarcity and preference from market participants to transaction decisions via price adjustments.
% ABSENT_VOICES: Critics who argue prices are systematically distorted by power, credit, or institutional design are not present in the naturalist framework; they contend that equilibrium prices require institutional preconditions not universally met.
% DISAPPEARANCE_RATIONALE: If price formation as a natural equilibrium process vanished overnight, the world would remain largely unchanged because the constraint describes a discovered regularity, not an imposed structure. Market participants would continue to trade based on perceived value and scarcity, and any coordination would emerge from bilateral bargaining rather than a systemic pricing mechanism.
% FOUNDING_PROBLEM: How to coordinate decentralized exchange in the presence of heterogeneous preferences and unevenly distributed resources without central direction.
% FOUNDING_PROBLEM_CORROBORATION: Classical economists from Smith to Walras attest that the problem of decentralized coordination remains live; modern general equilibrium theory and experimental markets corroborate that price-taking behavior emerges in decentralized settings with complete information and no market power.
narrative_ontology:disappearance_verdict(price_formation_kernel__naturalist_reading__msun_d1, world_unchanged).
narrative_ontology:founding_problem_status(price_formation_kernel__naturalist_reading__msun_d1, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(price_formation_kernel__naturalist_reading__msun_d1, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(price_formation_kernel__naturalist_reading__msun_d1, 'none', 1).
narrative_ontology:epsilon_provenance(price_formation_kernel__naturalist_reading__msun_d1, 0.0, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(price_formation_kernel__naturalist_reading__msun_d1_tests).

% OQ-194: diagnostic probe, NOT a gate. Failure here means the authored
% mountain claim diverges from the story's computed metrics (claim != actual
% is the DR core) -- contested/extractive territory, not a regression. Bars
% (E=<0.25, S=<0.05, AC>=0.85, R=<0.15) are hardcoded; recalibration -> OQ-48.
test(mountain_threshold_validation) :-
    config:param(extractiveness_metric_name, ExtMetricName),
    narrative_ontology:constraint_metric(price_formation_kernel__naturalist_reading__msun_d1, ExtMetricName, E),
    domain_priors:suppression_score(price_formation_kernel__naturalist_reading__msun_d1, S),
    E =< 0.25,
    S =< 0.05.

test(nl_profile_validation) :-
    domain_priors:emerges_naturally(price_formation_kernel__naturalist_reading__msun_d1),
    narrative_ontology:constraint_metric(price_formation_kernel__naturalist_reading__msun_d1, accessibility_collapse, AC),
    narrative_ontology:constraint_metric(price_formation_kernel__naturalist_reading__msun_d1, resistance, R),
    AC >= 0.85,
    R =< 0.15.

:- end_tests(price_formation_kernel__naturalist_reading__msun_d1_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.0 because the naturalist reading sees no transfer of value from one agent to another via the price mechanism itself — prices reflect marginal rates of substitution. Suppression is low (0.1) because the constraint describes a tendency, not an enforceable rule; deviations arise from friction, not coercion. Theater ratio is minimal (0.05) as there is no performative layer — the coordination function is the entirety of the phenomenon. Accessibility collapse is very high (0.95) because alternative coordination mechanisms (e.g., command allocation, bargaining without prices) are vastly less efficient under scarcity. Resistance is near-zero (0.02) as the constraint faces no active opposition — it is a descriptive tendency, not an enforceable rule.
 *
 * PERSPECTIVAL GAP:
 *   There is no perspectival gap in this reading because the constraint describes a natural law with no asymmetric impact. All market participants experience prices as neutral signals, and any disagreement arises from differing views on whether real-world markets approximate the idealized conditions — not from the constraint's operation.
 *
 * DIRECTIONALITY LOGIC:
 *   No agent benefits or bears costs from the constraint itself; all market participants are analytical observers with respect to the price formation process. Directionality derivation yields d = 0.5 for all seats, but since there are no beneficiaries or victims declared, the engine treats the constraint as having no parties and computes no effective extraction. The constraint is a Mountain from every seat.
 *
 * MANDATROPHY ANALYSIS:
 *   The naturalist reading sees no mandate to resolve because the constraint is not a policy or institution but a tendency of decentralized exchange. There is no function to atrophy or persist beyond its usefulness — it is either a description of how prices tend to form or it is not. The sunset clause (expiry 2031) is irrelevant to the naturalist reading, as it applies to a specific institutional arrangement, not to the natural tendency itself.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    natural_vs_constructed_price_formation,
    'Is price formation a natural equilibrium process reflecting objective scarcity and preference, or is it systematically shaped by power, institutions, or financialization?',
    'Empirical comparison of actual prices to predictions from supply-demand models under varying degrees of market power, institutional distortion, and financialization. If residuals are systematically correlated with power or credit variables, the naturalist reading is falsified.',
    'If resolved against the naturalist reading, the constraint would shift from Mountain to a constructed constraint (e.g., Tangled Rope or Snare) with identifiable beneficiaries and victims depending on the dominant distortion mechanism.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(natural_vs_constructed_price_formation, empirical, 'Whether price formation is natural or constructed.').

omega_variable(
    sunset_clause_relevance,
    'Does the explicit expiry date (2031) in the institutional arrangement affect the naturalist reading of price formation as a tendency?',
    'Theoretical analysis: if the sunset clause governs a specific policy framework (e.g., housing finance rules), its expiry does not alter the underlying tendency unless it changes market structure or information conditions. If the clause is misattributed to the natural tendency itself, it represents a category error.',
    'If the sunset clause is found to alter the structural conditions of exchange (e.g., by terminating a key market institution), the naturalist reading may require qualification — but the tendency itself remains unchanged; only its applicability shifts.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(sunset_clause_relevance, conceptual, 'Whether the sunset clause impacts the natural tendency or only a specific institutional arrangement.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(price_formation_kernel__naturalist_reading__msun_d1, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(pric_tr_t0, price_formation_kernel__naturalist_reading__msun_d1, theater_ratio, 0, 0.02).
narrative_ontology:measurement(pric_tr_t10, price_formation_kernel__naturalist_reading__msun_d1, theater_ratio, 10, 0.03).
narrative_ontology:measurement(pric_tr_t20, price_formation_kernel__naturalist_reading__msun_d1, theater_ratio, 20, 0.04).
narrative_ontology:measurement(pric_tr_t30, price_formation_kernel__naturalist_reading__msun_d1, theater_ratio, 30, 0.05).

% Extraction over time
narrative_ontology:measurement(pric_be_t0, price_formation_kernel__naturalist_reading__msun_d1, base_extractiveness, 0, 0.0).
narrative_ontology:measurement(pric_be_t10, price_formation_kernel__naturalist_reading__msun_d1, base_extractiveness, 10, 0.0).
narrative_ontology:measurement(pric_be_t20, price_formation_kernel__naturalist_reading__msun_d1, base_extractiveness, 20, 0.0).
narrative_ontology:measurement(pric_be_t30, price_formation_kernel__naturalist_reading__msun_d1, base_extractiveness, 30, 0.0).

% Suppression requirement over time
narrative_ontology:measurement(pric_su_t0, price_formation_kernel__naturalist_reading__msun_d1, suppression_requirement, 0, 0.05).
narrative_ontology:measurement(pric_su_t10, price_formation_kernel__naturalist_reading__msun_d1, suppression_requirement, 10, 0.06).
narrative_ontology:measurement(pric_su_t20, price_formation_kernel__naturalist_reading__msun_d1, suppression_requirement, 20, 0.08).
narrative_ontology:measurement(pric_su_t30, price_formation_kernel__naturalist_reading__msun_d1, suppression_requirement, 30, 0.1).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

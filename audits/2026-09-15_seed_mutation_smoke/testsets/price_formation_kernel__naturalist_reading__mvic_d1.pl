% ============================================================================
% CONSTRAINT STORY: price_formation_kernel__naturalist_reading__mvic_d1
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_price_formation_kernel__naturalist_reading__mvic_d1, []).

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
 *   constraint_id: price_formation_kernel__naturalist_reading__mvic_d1
 *   human_readable: Natural Price Formation in Housing Markets
 *   domain: economic/political/social
 *
 * SUMMARY:
 *   Price formation in housing markets is understood as a spontaneous
 *   equilibrium process where prices reflect the objective interaction of
 *   land scarcity, construction costs, and household preferences. This
 *   naturalist reading asserts that market prices are discovered, not
 *   constructed, and that deviations from equilibrium create arbitrage
 *   opportunities that restore balance. The Ossary Ferrymen's Guild bears
 *   costs through limited access to housing but receives no structural
 *   benefits from the price mechanism itself, as their exclusion stems from
 *   income constraints rather than the price formation process. Policy
 *   interventions like rent controls or subsidies are seen as creating
 *   deadweight loss by preventing the market-clearing function.
 *
 * KEY AGENTS:
 *   - Ossary Ferrymen's Guild: Primary target (powerless/identity_locked) — bears costs through exclusion from housing access
 *   - Homebuyers and renters: Moderate beneficiaries (moderate/mobile) — benefit from shelter allocation via price signals
 *   - Real estate developers: Moderate beneficiaries (moderate/mobile) — earn normal profits from construction aligned with demand
 *   - Landowners: Moderate beneficiaries (moderate/mobile) — receive ground rent reflecting location scarcity
 *   - Housing policy analysts: Analytical observer — sees full structure of price discovery
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(price_formation_kernel__naturalist_reading__mvic_d1, 0.02).
domain_priors:suppression_score(price_formation_kernel__naturalist_reading__mvic_d1, 0.01).
domain_priors:theater_ratio(price_formation_kernel__naturalist_reading__mvic_d1, 0.01).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(price_formation_kernel__naturalist_reading__mvic_d1, extractiveness, 0.02).
narrative_ontology:constraint_metric(price_formation_kernel__naturalist_reading__mvic_d1, suppression_requirement, 0.01).
narrative_ontology:constraint_metric(price_formation_kernel__naturalist_reading__mvic_d1, theater_ratio, 0.01).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(price_formation_kernel__naturalist_reading__mvic_d1, accessibility_collapse, 0.92).
narrative_ontology:constraint_metric(price_formation_kernel__naturalist_reading__mvic_d1, resistance, 0.03).

% --- Constraint claim ---
narrative_ontology:constraint_claim(price_formation_kernel__naturalist_reading__mvic_d1, mountain).
narrative_ontology:human_readable(price_formation_kernel__naturalist_reading__mvic_d1, "Natural Price Formation in Housing Markets").
narrative_ontology:topic_domain(price_formation_kernel__naturalist_reading__mvic_d1, "economic/political/social").

domain_priors:emerges_naturally(price_formation_kernel__naturalist_reading__mvic_d1).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(price_formation_kernel__naturalist_reading__mvic_d1, 'b8003354-aa70-4715-81d4-6f5b8e2dc463').
narrative_ontology:cs_kernel_codification('b8003354-aa70-4715-81d4-6f5b8e2dc463', formalized).
narrative_ontology:cs_authority_grounding('b8003354-aa70-4715-81d4-6f5b8e2dc463', expertise).
narrative_ontology:cs_interpretation_layer_present('b8003354-aa70-4715-81d4-6f5b8e2dc463').
narrative_ontology:cs_reading_relation('b8003354-aa70-4715-81d4-6f5b8e2dc463', price_formation_kernel__institutional_reading__mvic_d1, coexists_with).
narrative_ontology:cs_reading_relation('b8003354-aa70-4715-81d4-6f5b8e2dc463', price_formation_kernel__georgist_reading__mvic_d1, coexists_with).
narrative_ontology:cs_reading_relation('b8003354-aa70-4715-81d4-6f5b8e2dc463', price_formation_kernel__financialization_reading__mvic_d1, coexists_with).
narrative_ontology:cs_axiom('b8003354-aa70-4715-81d4-6f5b8e2dc463', foundational, price_equals_marginal_social_cost).
narrative_ontology:cs_axiom_status(price_equals_marginal_social_cost, holdable).
narrative_ontology:cs_axiom_grounding('b8003354-aa70-4715-81d4-6f5b8e2dc463', price_equals_marginal_social_cost, empirically_contingent).
narrative_ontology:cs_axiom('b8003354-aa70-4715-81d4-6f5b8e2dc463', foundational, markets_tend_toward_equilibrium).
narrative_ontology:cs_axiom_status(markets_tend_toward_equilibrium, holdable).
narrative_ontology:cs_axiom_grounding('b8003354-aa70-4715-81d4-6f5b8e2dc463', markets_tend_toward_equilibrium, empirically_contingent).
narrative_ontology:cs_created_at('b8003354-aa70-4715-81d4-6f5b8e2dc463', '').
narrative_ontology:cs_kernel_id(price_formation_kernel__naturalist_reading__mvic_d1, price_formation_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_vindicates(price_formation_kernel__naturalist_reading__mvic_d1, law_of_one_price).
narrative_ontology:constraint_vindicates(price_formation_kernel__naturalist_reading__mvic_d1, supply_and_demand_equilibrium).
narrative_ontology:constraint_vindicates(price_formation_kernel__naturalist_reading__mvic_d1, marginal_utility_theory).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(price_formation_kernel__naturalist_reading__mvic_d1, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(price_formation_kernel__naturalist_reading__mvic_d1, 'none', 1).
narrative_ontology:epsilon_provenance(price_formation_kernel__naturalist_reading__mvic_d1, 0.02, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(price_formation_kernel__naturalist_reading__mvic_d1_tests).

% OQ-194: diagnostic probe, NOT a gate. Failure here means the authored
% mountain claim diverges from the story's computed metrics (claim != actual
% is the DR core) -- contested/extractive territory, not a regression. Bars
% (E=<0.25, S=<0.05, AC>=0.85, R=<0.15) are hardcoded; recalibration -> OQ-48.
test(mountain_threshold_validation) :-
    config:param(extractiveness_metric_name, ExtMetricName),
    narrative_ontology:constraint_metric(price_formation_kernel__naturalist_reading__mvic_d1, ExtMetricName, E),
    domain_priors:suppression_score(price_formation_kernel__naturalist_reading__mvic_d1, S),
    E =< 0.25,
    S =< 0.05.

test(nl_profile_validation) :-
    domain_priors:emerges_naturally(price_formation_kernel__naturalist_reading__mvic_d1),
    narrative_ontology:constraint_metric(price_formation_kernel__naturalist_reading__mvic_d1, accessibility_collapse, AC),
    narrative_ontology:constraint_metric(price_formation_kernel__naturalist_reading__mvic_d1, resistance, R),
    AC >= 0.85,
    R =< 0.15.

:- end_tests(price_formation_kernel__naturalist_reading__mvic_d1_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is near-zero (0.02) because the price mechanism itself does not extract value; it merely reflects scarcity and preference. Any extractive outcomes stem from policy interventions (zoning, lending restrictions) that interfere with the natural process, not from price formation per se. Suppression is negligible (0.01) as the constraint does not actively block alternatives — it is the absence of interference that allows equilibration. Theater ratio is minimal (0.01) because there is no performative layer; the process is purely functional. Accessibility collapse is very high (0.92) because, once understood, the price mechanism leaves little room for alternative allocation methods that do not rely on scarcity and preference. Resistance is very low (0.03) because the constraint meets no active opposition — it is a description of equilibrium, not an enforced rule.
 *
 * PERSPECTIVAL GAP:
 *   The Ossary Ferrymen's Guild experiences the constraint as a source of exclusion (high effective extraction in their lived experience), but this stems from their powerless position in the income distribution, not from the price formation process. From the analyst's seat, the constraint is a neutral coordination device. The engine will compute low directionality for all parties engaged with the mechanism, reflecting that price formation subsidizes participation (via efficient allocation) rather than extracting from it. The Ferrymen's Guild's situation is correctly modeled as identity_locked due to income-based exclusion, but their d_value remains near 0.5 for the constraint itself — their hardship derives from lacking income, not from the price mechanism.
 *
 * DIRECTIONALITY LOGIC:
 *   The Ossary Ferrymen's Guild bears costs not from price formation but from their inability to pay equilibrium prices due to income constraints — the constraint itself does not target them. Homebuyers, developers, and landowners all benefit from the coordination function of price signals: buyers gain access to housing, developers earn returns on construction, landowners capture location-based value. No party is structurally positioned as a payer relative to the price formation constraint; costs arise from exogenous income distribution, not the mechanism. Thus, directionality is symmetric (d ≈ 0.5) for all engaged parties, with the Ferrymen's Guild experiencing costs from their powerless position in the broader economy, not from the constraint.
 *
 * MANDATROPHY ANALYSIS:
 *   The naturalist reading avoids mislabeling coordination as extraction by recognizing that price formation solves a genuine collective-action problem: allocating scarce housing to those who value it most. There is no asymmetric extraction within the mechanism itself; any observed inequality derives from pre-existing income distribution. The constraint persists because it works, not because it extracts — its function is transparent and its benefits are diffuse.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    natural_vs_constructed_price_formation,
    'Is price formation in housing markets a genuine natural equilibrium process, or is it fundamentally shaped by institutional design (zoning, lending standards, intermediaries)?',
    'Comparative study of housing markets with minimal intervention (e.g., informal settlements, unregulated land auctions) versus highly regulated markets, measuring deviation from predicted equilibrium based on income and scarcity.',
    'If price formation is largely constructed, the naturalist reading''s epsilon is inaccurate and the constraint should be modeled as tangled_rope or snare. If natural, interventions that distort equilibrium create measurable deadweight loss.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(natural_vs_constructed_price_formation, empirical, 'Whether price discovery is a structural feature of reality or a product of institutional choice').

omega_variable(
    ossary_ferrymen_guild_cost_attribution,
    'Do the Ossary Ferrymen''s Guild bear costs directly from the price formation constraint, or from their excluded position in the broader income distribution?',
    'Longitudinal tracking of Guild members'' housing outcomes following income supplements versus housing subsidies, isolating the effect of purchasing power vs. price level changes.',
    'If costs stem from income exclusion, the Guild''s situation does not reflect extractiveness in the constraint — it reflects exogenous inequality. If prices actively exclude them beyond income effects, the constraint has extractive properties.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(ossary_ferrymen_guild_cost_attribution, empirical, 'Whether the Ferrymen''s Guild''s costs are attributable to the price mechanism or to income constraints').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(price_formation_kernel__naturalist_reading__mvic_d1, 0, 100).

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

% ============================================================================
% CONSTRAINT STORY: price_formation_kernel__naturalist_reading__mvic_d2
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_price_formation_kernel__naturalist_reading__mvic_d2, []).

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
 *   constraint_id: price_formation_kernel__naturalist_reading__mvic_d2
 *   human_readable: Naturalist Reading of Price Formation Kernel
 *   domain: political_economy
 *
 * SUMMARY:
 *   Price formation is understood as a spontaneous equilibrium process
 *   reflecting objective scarcity and subjective preference, governed by the
 *   law of supply and demand. Prices emerge from decentralized exchange
 *   without central design, signaling relative scarcity and guiding resource
 *   allocation. Interventions such as price controls or subsidies disrupt
 *   this signaling function, creating deadweight loss by preventing mutually
 *   beneficial trades. The Ossary Ferrymen's Guild bears costs due to
 *   historical privilege erosion but receives no systemic benefits from the
 *   price mechanism itself; their situation reflects exit friction, not
 *   constraint design.
 *
 * KEY AGENTS:
 *   - Ossary Ferrymen's Guild: Secondary actor experiencing exit friction from technological change — bears costs of obsolescence but derives no benefit from the price mechanism — powerless/constrained
 *   - Market participants: Structural beneficiaries in the coordination sense — gain from trade enabled by price signals — moderate/mobile
 *   - Analytical observer: Sees the full structure of spontaneous order — analytical/analytical
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(price_formation_kernel__naturalist_reading__mvic_d2, 0.02).
domain_priors:suppression_score(price_formation_kernel__naturalist_reading__mvic_d2, 0.01).
domain_priors:theater_ratio(price_formation_kernel__naturalist_reading__mvic_d2, 0.0).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(price_formation_kernel__naturalist_reading__mvic_d2, extractiveness, 0.02).
narrative_ontology:constraint_metric(price_formation_kernel__naturalist_reading__mvic_d2, suppression_requirement, 0.01).
narrative_ontology:constraint_metric(price_formation_kernel__naturalist_reading__mvic_d2, theater_ratio, 0.0).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(price_formation_kernel__naturalist_reading__mvic_d2, accessibility_collapse, 0.92).
narrative_ontology:constraint_metric(price_formation_kernel__naturalist_reading__mvic_d2, resistance, 0.03).

% --- Constraint claim ---
narrative_ontology:constraint_claim(price_formation_kernel__naturalist_reading__mvic_d2, mountain).
narrative_ontology:human_readable(price_formation_kernel__naturalist_reading__mvic_d2, "Naturalist Reading of Price Formation Kernel").
narrative_ontology:topic_domain(price_formation_kernel__naturalist_reading__mvic_d2, "political_economy").

domain_priors:emerges_naturally(price_formation_kernel__naturalist_reading__mvic_d2).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(price_formation_kernel__naturalist_reading__mvic_d2, '4a87edf7-d62b-4f8c-91de-c7ab45b74a20').
narrative_ontology:cs_kernel_codification('4a87edf7-d62b-4f8c-91de-c7ab45b74a20', formalized).
narrative_ontology:cs_authority_grounding('4a87edf7-d62b-4f8c-91de-c7ab45b74a20', expertise).
narrative_ontology:cs_reading_relation('4a87edf7-d62b-4f8c-91de-c7ab45b74a20', price_formation_kernel__institutional_reading__mvic_d2, coexists_with).
narrative_ontology:cs_reading_relation('4a87edf7-d62b-4f8c-91de-c7ab45b74a20', price_formation_kernel__georgist_reading__mvic_d2, coexists_with).
narrative_ontology:cs_reading_relation('4a87edf7-d62b-4f8c-91de-c7ab45b74a20', price_formation_kernel__financialization_reading__mvic_d2, coexists_with).
narrative_ontology:cs_axiom('4a87edf7-d62b-4f8c-91de-c7ab45b74a20', foundational, spontaneous_order_price_formation).
narrative_ontology:cs_axiom_status(spontaneous_order_price_formation, holdable).
narrative_ontology:cs_axiom_grounding('4a87edf7-d62b-4f8c-91de-c7ab45b74a20', spontaneous_order_price_formation, empirically_contingent).
narrative_ontology:cs_created_at('4a87edf7-d62b-4f8c-91de-c7ab45b74a20', '').
narrative_ontology:cs_kernel_id(price_formation_kernel__naturalist_reading__mvic_d2, price_formation_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_vindicates(price_formation_kernel__naturalist_reading__mvic_d2, law_of_one_price).
narrative_ontology:constraint_vindicates(price_formation_kernel__naturalist_reading__mvic_d2, supply_and_demand_equilibrium).
narrative_ontology:constraint_vindicates(price_formation_kernel__naturalist_reading__mvic_d2, marginal_utility_theory).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(price_formation_kernel__naturalist_reading__mvic_d2, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(price_formation_kernel__naturalist_reading__mvic_d2, 'none', 1).
narrative_ontology:epsilon_provenance(price_formation_kernel__naturalist_reading__mvic_d2, 0.02, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(price_formation_kernel__naturalist_reading__mvic_d2_tests).

% OQ-194: diagnostic probe, NOT a gate. Failure here means the authored
% mountain claim diverges from the story's computed metrics (claim != actual
% is the DR core) -- contested/extractive territory, not a regression. Bars
% (E=<0.25, S=<0.05, AC>=0.85, R=<0.15) are hardcoded; recalibration -> OQ-48.
test(mountain_threshold_validation) :-
    config:param(extractiveness_metric_name, ExtMetricName),
    narrative_ontology:constraint_metric(price_formation_kernel__naturalist_reading__mvic_d2, ExtMetricName, E),
    domain_priors:suppression_score(price_formation_kernel__naturalist_reading__mvic_d2, S),
    E =< 0.25,
    S =< 0.05.

test(nl_profile_validation) :-
    domain_priors:emerges_naturally(price_formation_kernel__naturalist_reading__mvic_d2),
    narrative_ontology:constraint_metric(price_formation_kernel__naturalist_reading__mvic_d2, accessibility_collapse, AC),
    narrative_ontology:constraint_metric(price_formation_kernel__naturalist_reading__mvic_d2, resistance, R),
    AC >= 0.85,
    R =< 0.15.

:- end_tests(price_formation_kernel__naturalist_reading__mvic_d2_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is near-zero because the price mechanism itself does not extract value; it facilitates exchange where gains accrue to traders. Suppression is negligible as the constraint does not actively suppress alternatives — it is the absence of constraint that allows price formation. Accessibility collapse is very high because genuine price signals leave little room for persistent alternatives once understood; resistance is near-zero as the mechanism faces no active opposition — only frustration from those disadvantaged by its outcomes.
 *
 * PERSPECTIVAL GAP:
 *   The analytical seat sees price formation as a natural coordination enabler; the Ferrymen's Guild experiences personal loss from obsolescence but does not view the price mechanism as extractive — their grievance is with technological progress, not the signaling function. No seat experiences the constraint as extractive or suppressive because it performs no transfer function.
 *
 * DIRECTIONALITY LOGIC:
 *   No agent structurally benefits or bears costs from the price mechanism as a constraint; it is a coordination enabling condition. The Ossary Ferrymen's Guild experiences costs due to exit constraints from technological change, not from the price mechanism's operation — their situation reflects identity_locked exit from a fading profession, not extraction by the constraint.
 *
 * MANDATROPHY ANALYSIS:
 *   Not applicable — the constraint has no mandate to resolve; it is a descriptive equilibrium condition.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    natural_vs_constructed_ambiguity,
    'Is price formation a genuine natural equilibrium process, or a constructed outcome of institutions that benefits identifiable agents?',
    'Cross-cultural and historical comparison of price behavior in stateless or minimally regulated markets versus heavily intervened systems.',
    'If constructed, the constraint would show extractive patterns favoring intermediaries or asset owners; if natural, extraction remains negligible across contexts.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(natural_vs_constructed_ambiguity, empirical, 'Whether price formation reflects objective equilibrium or institutional design').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(price_formation_kernel__naturalist_reading__mvic_d2, 0, 100).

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

% ============================================================================
% CONSTRAINT STORY: price_formation_kernel__naturalist_reading__mvic_d3
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-13
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_price_formation_kernel__naturalist_reading__mvic_d3, []).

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
    narrative_ontology:suppression_profile/2,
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
 *   constraint_id: price_formation_kernel__naturalist_reading__mvic_d3
 *   human_readable: Price formation as natural equilibrium
 *   domain: political_economy/housing_markets/institutional_analysis
 *
 * SUMMARY:
 *   Price formation is asserted to be a natural equilibrium process
 *   reflecting objective scarcity and preference, not a constructed
 *   institutional arrangement. This reading views prices as discovered
 *   through voluntary exchange, not set by any actor. There are no
 *   beneficiaries or victims because the process is impersonal and emergent;
 *   policy interventions that distort price signals create deadweight loss,
 *   but the price mechanism itself extracts nothing. The constraint describes
 *   a feature of exchange, not a rule imposed by any party.
 *
 * KEY AGENTS:
 *   - Ossary Ferrymen's Guild: bears costs of the arrangement (receives no benefits, cannot exit) — but note: under the naturalist reading, the Guild's burden is not imposed by the price mechanism; it is a consequence of their specific position in the market, which the price mechanism merely reflects. Thus, the Guild is not a victim of the constraint but an observer of market conditions.
 *   - Buyers and sellers: participate in voluntary exchange; their actions constitute the price-discovery process.
 *   - Policy makers: may impose interventions (e.g., rent control, subsidies) that distort price signals, creating deadweight loss, but they do not set the natural price.
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(price_formation_kernel__naturalist_reading__mvic_d3, 0.02).
domain_priors:suppression_score(price_formation_kernel__naturalist_reading__mvic_d3, 0.03).
domain_priors:theater_ratio(price_formation_kernel__naturalist_reading__mvic_d3, 0.01).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(price_formation_kernel__naturalist_reading__mvic_d3, extractiveness, 0.02).
narrative_ontology:constraint_metric(price_formation_kernel__naturalist_reading__mvic_d3, suppression_requirement, 0.03).
narrative_ontology:constraint_metric(price_formation_kernel__naturalist_reading__mvic_d3, theater_ratio, 0.01).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(price_formation_kernel__naturalist_reading__mvic_d3, accessibility_collapse, 0.92).
narrative_ontology:constraint_metric(price_formation_kernel__naturalist_reading__mvic_d3, resistance, 0.01).

% --- Constraint claim ---
narrative_ontology:constraint_claim(price_formation_kernel__naturalist_reading__mvic_d3, mountain).
narrative_ontology:human_readable(price_formation_kernel__naturalist_reading__mvic_d3, "Price formation as natural equilibrium").
narrative_ontology:topic_domain(price_formation_kernel__naturalist_reading__mvic_d3, "political_economy/housing_markets/institutional_analysis").

domain_priors:emerges_naturally(price_formation_kernel__naturalist_reading__mvic_d3).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(price_formation_kernel__naturalist_reading__mvic_d3, 'ef68aa8a-02d2-4aa7-9655-5e6afb1cb8ae').
narrative_ontology:cs_kernel_codification('ef68aa8a-02d2-4aa7-9655-5e6afb1cb8ae', formalized).
narrative_ontology:cs_authority_grounding('ef68aa8a-02d2-4aa7-9655-5e6afb1cb8ae', expertise).
narrative_ontology:cs_reading_relation('ef68aa8a-02d2-4aa7-9655-5e6afb1cb8ae', price_formation_kernel__institutional_reading__mvic_d3, influences).
narrative_ontology:cs_reading_relation('ef68aa8a-02d2-4aa7-9655-5e6afb1cb8ae', price_formation_kernel__georgist_reading__mvic_d3, influences).
narrative_ontology:cs_reading_relation('ef68aa8a-02d2-4aa7-9655-5e6afb1cb8ae', price_formation_kernel__financialization_reading__mvic_d3, influences).
narrative_ontology:cs_axiom('ef68aa8a-02d2-4aa7-9655-5e6afb1cb8ae', foundational, price_reflects_scarcity_and_preference).
narrative_ontology:cs_axiom_status(price_reflects_scarcity_and_preference, holdable).
narrative_ontology:cs_axiom_grounding('ef68aa8a-02d2-4aa7-9655-5e6afb1cb8ae', price_reflects_scarcity_and_preference, empirically_contingent).
narrative_ontology:cs_created_at('ef68aa8a-02d2-4aa7-9655-5e6afb1cb8ae', '').
narrative_ontology:cs_kernel_id(price_formation_kernel__naturalist_reading__mvic_d3, price_formation_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_vindicates(price_formation_kernel__naturalist_reading__mvic_d3, law_of_one_price).
narrative_ontology:constraint_vindicates(price_formation_kernel__naturalist_reading__mvic_d3, supply_and_demand_equilibrium).
narrative_ontology:constraint_vindicates(price_formation_kernel__naturalist_reading__mvic_d3, marginal_utility_theory).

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
% COORDINATION_FUNCTION: No coordination function; prices emerge from decentralized buyer-seller interactions without central direction.
% TRANSFER_FUNCTION: No systematic transfer; prices reflect marginal rates of substitution in voluntary exchanges.
% ABSENT_VOICES: No absent voices; the naturalist reading describes a process that operates without institutional mediation, so all potential participants are inherently included in the price-discovery mechanism.
% DISAPPEARANCE_RATIONALE: If price formation ceased to reflect scarcity and preference, markets would cease to clear, leading to persistent shortages or gluts—but the constraint itself is the assertion that such a cessation is impossible under voluntary exchange; thus, its disappearance would not rearrange the world because it describes an inherent feature of exchange, not an imposed arrangement.
% FOUNDING_PROBLEM: The problem of how subjective valuations and objective scarcities are reconciled in decentralized exchange without central coordination.
% FOUNDING_PROBLEM_CORROBORATION: Classical economists (e.g., Walras, Marshall) and modern general equilibrium theory attest that the founding problem remains live; no institutional arrangement has solved the decentralized coordination problem, so price formation as natural equilibrium remains the descriptor of the unsolved problem.
narrative_ontology:disappearance_verdict(price_formation_kernel__naturalist_reading__mvic_d3, world_unchanged).
narrative_ontology:founding_problem_status(price_formation_kernel__naturalist_reading__mvic_d3, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(price_formation_kernel__naturalist_reading__mvic_d3, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(price_formation_kernel__naturalist_reading__mvic_d3, 'none', 1).
narrative_ontology:epsilon_provenance(price_formation_kernel__naturalist_reading__mvic_d3, 0.02, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(price_formation_kernel__naturalist_reading__mvic_d3_tests).

% OQ-194: diagnostic probe, NOT a gate. Failure here means the authored
% mountain claim diverges from the story's computed metrics (claim != actual
% is the DR core) -- contested/extractive territory, not a regression. Bars
% (E=<0.25, S=<0.05, AC>=0.85, R=<0.15) are hardcoded; recalibration -> OQ-48.
test(mountain_threshold_validation) :-
    config:param(extractiveness_metric_name, ExtMetricName),
    narrative_ontology:constraint_metric(price_formation_kernel__naturalist_reading__mvic_d3, ExtMetricName, E),
    domain_priors:suppression_score(price_formation_kernel__naturalist_reading__mvic_d3, S),
    E =< 0.25,
    S =< 0.05.

test(nl_profile_validation) :-
    domain_priors:emerges_naturally(price_formation_kernel__naturalist_reading__mvic_d3),
    narrative_ontology:constraint_metric(price_formation_kernel__naturalist_reading__mvic_d3, accessibility_collapse, AC),
    narrative_ontology:constraint_metric(price_formation_kernel__naturalist_reading__mvic_d3, resistance, R),
    AC >= 0.85,
    R =< 0.15.

:- end_tests(price_formation_kernel__naturalist_reading__mvic_d3_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is near-zero (0.02) because the price mechanism, as a natural equilibrium, does not extract value from any party; it merely reflects marginal valuations. Suppression is negligible (0.03) because the process imposes no barriers to entry or exit—any obstruction comes from external interventions, not the mechanism itself. Theater ratio is minimal (0.01) because there is no performative element; the process is purely functional. Accessibility collapse is high (0.92) because alternatives to price-mediated exchange (e.g., barter, command allocation) collapse almost completely once the efficiency of price signals is understood. Resistance is near-zero (0.01) because the constraint faces no active opposition as a descriptive claim; resistance only arises when actors seek to override the mechanism via policy.
 *
 * PERSPECTIVAL GAP:
 *   There is no perspectival gap because the constraint describes a universal feature of voluntary exchange. All agents, whether buyers, sellers, or intermediaries like the Ossary Ferrymen's Guild, experience the price mechanism as a reflection of their own marginal conditions, not as an imposition. The Guild's situation is a consequence of market forces, not a cost levied by the constraint.
 *
 * DIRECTIONALITY LOGIC:
 *   No agent benefits from or bears costs via the constraint itself, as it describes an emergent property of exchange. The Ossary Ferrymen's Guild bears market-specific burdens (e.g., low wages due to labor surplus), but these are not imposed by the price mechanism; they are reflections of supply and demand. Thus, no agent has a structural relationship to the constraint that would yield non-zero directionality—all are effectively analytical with respect to the constraint as a natural process.
 *
 * MANDATROPHY ANALYSIS:
 *   Not applicable; the constraint is a mountain with no mandate to resolve. It describes a natural process, not an institutional arrangement that could outlive its function.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    natural_vs_constructed_price,
    'Is price formation a genuine natural equilibrium (mountain) or a constructed constraint that benefits identifiable agents (e.g., property owners, lenders)?',
    'Empirical study of price formation in highly deregulated housing markets with minimal intermediation; if prices still reflect scarcity and preference without systematic extractive patterns, the naturalist reading is supported.',
    'If resolved as constructed, the constraint would reclassify as a snare or tangled rope depending on beneficiary/victim structure; if confirmed as natural, it remains a mountain.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(natural_vs_constructed_price, empirical, 'Whether price formation is natural or constructed').

omega_variable(
    ossary_ferrymen_burden,
    'Does the Ossary Ferrymen''s Guild bear costs from the price formation mechanism itself, or are their burdens a consequence of their market position that the mechanism merely reflects?',
    'Historical analysis of the Guild''s wages and employment relative to market-clearing wages in their sector; if their burdens persist even when price signals are undistorted, the burden is structural to their role, not imposed by the price mechanism.',
    'If the Guild''s burden is found to stem from the price mechanism, the naturalist reading would require re-evaluation; if it is market-positional, the reading holds.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(ossary_ferrymen_burden, empirical, 'Whether the Ossary Ferrymen''s Guild''s burden is imposed by or reflected in price formation').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(price_formation_kernel__naturalist_reading__mvic_d3, 0, 100).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(pric_tr_t0, price_formation_kernel__naturalist_reading__mvic_d3, theater_ratio, 0, 0.01).
narrative_ontology:measurement(pric_tr_t25, price_formation_kernel__naturalist_reading__mvic_d3, theater_ratio, 25, 0.01).
narrative_ontology:measurement(pric_tr_t50, price_formation_kernel__naturalist_reading__mvic_d3, theater_ratio, 50, 0.01).
narrative_ontology:measurement(pric_tr_t75, price_formation_kernel__naturalist_reading__mvic_d3, theater_ratio, 75, 0.01).
narrative_ontology:measurement(pric_tr_t100, price_formation_kernel__naturalist_reading__mvic_d3, theater_ratio, 100, 0.01).

% Extraction over time
narrative_ontology:measurement(pric_be_t0, price_formation_kernel__naturalist_reading__mvic_d3, base_extractiveness, 0, 0.02).
narrative_ontology:measurement(pric_be_t25, price_formation_kernel__naturalist_reading__mvic_d3, base_extractiveness, 25, 0.02).
narrative_ontology:measurement(pric_be_t50, price_formation_kernel__naturalist_reading__mvic_d3, base_extractiveness, 50, 0.02).
narrative_ontology:measurement(pric_be_t75, price_formation_kernel__naturalist_reading__mvic_d3, base_extractiveness, 75, 0.02).
narrative_ontology:measurement(pric_be_t100, price_formation_kernel__naturalist_reading__mvic_d3, base_extractiveness, 100, 0.02).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(price_formation_kernel__naturalist_reading__mvic_d3, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

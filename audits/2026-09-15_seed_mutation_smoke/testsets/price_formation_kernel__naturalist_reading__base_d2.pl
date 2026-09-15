% ============================================================================
% CONSTRAINT STORY: price_formation_kernel__naturalist_reading__base_d2
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_price_formation_kernel__naturalist_reading__base_d2, []).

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
 *   constraint_id: price_formation_kernel__naturalist_reading__base_d2
 *   human_readable: Price Formation as Natural Equilibrium Process
 *   domain: economic/political_economy/housing_markets
 *
 * SUMMARY:
 *   Price formation is a natural equilibrium process reflecting objective
 *   scarcity and preference. Prices emerge from the spontaneous interaction
 *   of buyers and sellers in competitive markets, revealing underlying
 *   scarcity and subjective valuations without central direction. This
 *   reading treats the price mechanism as a discovery process akin to a
 *   natural law, where observed prices reflect fundamental economic realities
 *   rather than constructed arrangements. Policy interventions such as rent
 *   control, price ceilings, or subsidies are seen as disruptive forces that
 *   create deadweight loss by interfering with this natural equilibration.
 *   The constraint has no identifiable beneficiaries or victims in its pure
 *   form, as gains and losses from price changes are incidental to the
 *   discovery process and not systematically extracted by any party. The
 *   analysis focuses on the price mechanism itself as a structural feature of
 *   exchange, not on any institutional overlay that might attempt to shape or
 *   capture its output.
 *
 * KEY AGENTS:
 *   - competitive_market_participants: buyers and sellers in unrestricted exchange (powerless/moderate, mobile, biographical) — experience prices as signals of scarcity and preference, with no systematic gain or loss from the price mechanism itself
 *   - analytical_economists: observers who model price formation as equilibrium outcome (analytical, analytical exit, civilizational horizon) — treat prices as data points revealing underlying fundamentals
 *   - policy_interveners: actors attempting to set or influence prices (institutional/organized power, constrained exit, generational horizon) — create distortions when interfering with natural price formation
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(price_formation_kernel__naturalist_reading__base_d2, 0.05).
domain_priors:suppression_score(price_formation_kernel__naturalist_reading__base_d2, 0.02).
domain_priors:theater_ratio(price_formation_kernel__naturalist_reading__base_d2, 0.01).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(price_formation_kernel__naturalist_reading__base_d2, extractiveness, 0.05).
narrative_ontology:constraint_metric(price_formation_kernel__naturalist_reading__base_d2, suppression_requirement, 0.02).
narrative_ontology:constraint_metric(price_formation_kernel__naturalist_reading__base_d2, theater_ratio, 0.01).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(price_formation_kernel__naturalist_reading__base_d2, accessibility_collapse, 0.9).
narrative_ontology:constraint_metric(price_formation_kernel__naturalist_reading__base_d2, resistance, 0.05).

% --- Constraint claim ---
narrative_ontology:constraint_claim(price_formation_kernel__naturalist_reading__base_d2, mountain).
narrative_ontology:human_readable(price_formation_kernel__naturalist_reading__base_d2, "Price Formation as Natural Equilibrium Process").
narrative_ontology:topic_domain(price_formation_kernel__naturalist_reading__base_d2, "economic/political_economy/housing_markets").

domain_priors:emerges_naturally(price_formation_kernel__naturalist_reading__base_d2).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(price_formation_kernel__naturalist_reading__base_d2, 'f93eab87-aa49-4898-85bf-fdafbb94f437').
narrative_ontology:cs_kernel_codification('f93eab87-aa49-4898-85bf-fdafbb94f437', formalized).
narrative_ontology:cs_authority_grounding('f93eab87-aa49-4898-85bf-fdafbb94f437', expertise).
narrative_ontology:cs_reading_relation('f93eab87-aa49-4898-85bf-fdafbb94f437', price_formation_kernel__institutional_reading__base_d2, coexists_with).
narrative_ontology:cs_reading_relation('f93eab87-aa49-4898-85bf-fdafbb94f437', price_formation_kernel__georgist_reading__base_d2, coexists_with).
narrative_ontology:cs_reading_relation('f93eab87-aa49-4898-85bf-fdafbb94f437', price_formation_kernel__financialization_reading__base_d2, coexists_with).
narrative_ontology:cs_axiom('f93eab87-aa49-4898-85bf-fdafbb94f437', foundational, price_reflects_scarcity_and_preference).
narrative_ontology:cs_axiom_status(price_reflects_scarcity_and_preference, holdable).
narrative_ontology:cs_axiom_grounding('f93eab87-aa49-4898-85bf-fdafbb94f437', price_reflects_scarcity_and_preference, empirically_contingent).
narrative_ontology:cs_axiom('f93eab87-aa49-4898-85bf-fdafbb94f437', foundational, policy_interventions_create_deadweight_loss).
narrative_ontology:cs_axiom_status(policy_interventions_create_deadweight_loss, holdable).
narrative_ontology:cs_axiom_grounding('f93eab87-aa49-4898-85bf-fdafbb94f437', policy_interventions_create_deadweight_loss, empirically_contingent).
narrative_ontology:cs_created_at('f93eab87-aa49-4898-85bf-fdafbb94f437', '').
narrative_ontology:cs_kernel_id(price_formation_kernel__naturalist_reading__base_d2, price_formation_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_vindicates(price_formation_kernel__naturalist_reading__base_d2, law_of_one_price).
narrative_ontology:constraint_vindicates(price_formation_kernel__naturalist_reading__base_d2, supply_and_demand_equilibrium).
narrative_ontology:constraint_vindicates(price_formation_kernel__naturalist_reading__base_d2, marginal_utility_theory).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Facilitates exchange by revealing scarcity and preference through competitive bidding, allowing buyers and sellers to transact at mutually agreeable prices without central direction.
% TRANSFER_FUNCTION: Moves no systematic value; price changes reflect shifts in underlying scarcity or preference, with gains and losses incidental to the discovery process.
% ABSENT_VOICES: No voices are structurally absent from the price discovery process itself; any absence arises from institutional overlays that restrict market participation, not from the natural mechanism.
% DISAPPEARANCE_RATIONALE: If the price mechanism as a natural equilibrium process vanished overnight, the world would not rearrange because the mechanism is not an active constraint that enforces behavior — it is a pattern that emerges from exchange. Its disappearance would mean no competitive markets exist to reveal scarcity and preference, but this is not a property of the mechanism itself; it is a precondition for its operation. Thus, the mechanism's absence would not change the world; it would merely indicate that the conditions for its operation are absent.
% FOUNDING_PROBLEM: Early exchange faced the problem of discovering mutually agreeable prices in the absence of central direction, relying on bilateral bargaining that could fail to reveal true scarcity and preference.
% FOUNDING_PROBLEM_CORROBORATION: Historical economists and anthropologists attest that the problem of price discovery in barter and early trade remains relevant in understanding the emergence of money and markets, based on cross-cultural studies of pre-monetary exchange systems.
narrative_ontology:disappearance_verdict(price_formation_kernel__naturalist_reading__base_d2, world_unchanged).
narrative_ontology:founding_problem_status(price_formation_kernel__naturalist_reading__base_d2, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(price_formation_kernel__naturalist_reading__base_d2, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(price_formation_kernel__naturalist_reading__base_d2, 'none', 1).
narrative_ontology:epsilon_provenance(price_formation_kernel__naturalist_reading__base_d2, 0.05, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(price_formation_kernel__naturalist_reading__base_d2_tests).

% OQ-194: diagnostic probe, NOT a gate. Failure here means the authored
% mountain claim diverges from the story's computed metrics (claim != actual
% is the DR core) -- contested/extractive territory, not a regression. Bars
% (E=<0.25, S=<0.05, AC>=0.85, R=<0.15) are hardcoded; recalibration -> OQ-48.
test(mountain_threshold_validation) :-
    config:param(extractiveness_metric_name, ExtMetricName),
    narrative_ontology:constraint_metric(price_formation_kernel__naturalist_reading__base_d2, ExtMetricName, E),
    domain_priors:suppression_score(price_formation_kernel__naturalist_reading__base_d2, S),
    E =< 0.25,
    S =< 0.05.

test(nl_profile_validation) :-
    domain_priors:emerges_naturally(price_formation_kernel__naturalist_reading__base_d2),
    narrative_ontology:constraint_metric(price_formation_kernel__naturalist_reading__base_d2, accessibility_collapse, AC),
    narrative_ontology:constraint_metric(price_formation_kernel__naturalist_reading__base_d2, resistance, R),
    AC >= 0.85,
    R =< 0.15.

:- end_tests(price_formation_kernel__naturalist_reading__base_d2_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is near zero (0.05) because the price mechanism, in this reading, does not systematically transfer value from one party to another; price changes reflect shifts in underlying scarcity or preference, not extractive transfers. Suppression is minimal (0.02) as the natural price mechanism imposes no barriers to entry or exit — participants are free to enter or leave markets based on their valuations. Theater ratio is negligible (0.01) since there is no performative element to the price discovery process itself; any theatricality would reside in institutional overlays, not in the natural mechanism. Accessibility collapse is high (0.9) because, once understood, the price mechanism leaves no room for alternative pricing processes in competitive markets — prices must reflect scarcity and preference or arbitrage occurs. Resistance is low (0.05) as the natural price mechanism encounters no meaningful opposition; resistance only arises when actors attempt to override it via policy, which is treated as external interference, not resistance to the mechanism itself.
 *
 * PERSPECTIVAL GAP:
 *   The analytical seat sees the price mechanism as a neutral discovery tool, while policy interveners may see it as a lever for redistribution. However, the naturalist reading maintains that any attempt to use the price mechanism for redistributive goals undermines its function and creates inefficiency. The gap arises not from differing experiences of the mechanism itself, but from differing views on whether the mechanism can or should be harnessed for extraneous purposes — a disagreement about the scope of the mechanism's proper function, not about its inherent distributional properties.
 *
 * DIRECTIONALITY LOGIC:
 *   No agent has a structural relationship to the price mechanism that yields consistent benefit or cost. Buyers and sellers gain or lose from price changes based on their positions, but these are incidental to the discovery process — no party systematically benefits from the mechanism's operation. Policy interveners may intend to benefit certain groups, but their actions are seen as distortions of the natural process, not as part of it. Thus, all agents sit near the symmetry point (d ≈ 0.5) in their structural relationship to the price mechanism itself, with directionality deriving from their roles in the underlying exchange, not from the price mechanism as a constraint.
 *
 * MANDATROPHY ANALYSIS:
 *   The naturalist reading views the price mechanism as a Mountain with no mandatrophy concern, as it has no function that can atrophy or become inertial — it simply is. Any observed devia tion from natural price formation is attributed to external constraints (e.g., zoning, lending standards) rather than to the price mechanism itself. Thus, there is no risk of the mechanism persisting performatively after its function is lost, because its function is not a service it provides but a pattern it exhibits. The constraint's persistence is not in question; what is questioned is whether observed prices reflect this natural process or are shaped by other forces.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    natural_vs_constructed_price_formation,
    'Is price formation fundamentally a natural equilibrium process reflecting scarcity and preference, or is it always shaped by institutional, political, or financial constructions?',
    'Cross-cultural and historical comparison of price behavior in markets with varying degrees of institutional intervention, controlling for scarcity and preference shocks.',
    'If price formation shows consistent patterns of natural equilibrium across diverse low-intervention contexts, the naturalist reading gains support. If prices consistently deviate from scarcity-preference predictions in ways traceable to specific constructions, the constructed readings gain support.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(natural_vs_constructed_price_formation, empirical, 'Whether price formation is natural or constructed').

omega_variable(
    deadweight_loss_magnitude,
    'How large are the deadweight losses from policy interventions that interfere with natural price formation, and do they systematically outweigh any intended redistributive benefits?',
    'Empirical studies measuring the welfare effects of price controls, subsidies, and similar interventions in housing markets, using both experimental and quasi-experimental designs.',
    'If deadweight losses are substantial and systematic, interventions are seen as net harmful regardless of intent. If losses are small or offset by large redistributive gains, interventions may be justified on welfare grounds.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(deadweight_loss_magnitude, empirical, 'Magnitude and welfare trade-offs of deadweight loss from price interventions').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(price_formation_kernel__naturalist_reading__base_d2, 0, 100).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(pric_tr_t0, price_formation_kernel__naturalist_reading__base_d2, theater_ratio, 0, 0.01).
narrative_ontology:measurement(pric_tr_t25, price_formation_kernel__naturalist_reading__base_d2, theater_ratio, 25, 0.01).
narrative_ontology:measurement(pric_tr_t50, price_formation_kernel__naturalist_reading__base_d2, theater_ratio, 50, 0.01).
narrative_ontology:measurement(pric_tr_t75, price_formation_kernel__naturalist_reading__base_d2, theater_ratio, 75, 0.01).
narrative_ontology:measurement(pric_tr_t100, price_formation_kernel__naturalist_reading__base_d2, theater_ratio, 100, 0.01).

% Extraction over time
narrative_ontology:measurement(pric_be_t0, price_formation_kernel__naturalist_reading__base_d2, base_extractiveness, 0, 0.05).
narrative_ontology:measurement(pric_be_t25, price_formation_kernel__naturalist_reading__base_d2, base_extractiveness, 25, 0.05).
narrative_ontology:measurement(pric_be_t50, price_formation_kernel__naturalist_reading__base_d2, base_extractiveness, 50, 0.05).
narrative_ontology:measurement(pric_be_t75, price_formation_kernel__naturalist_reading__base_d2, base_extractiveness, 75, 0.05).
narrative_ontology:measurement(pric_be_t100, price_formation_kernel__naturalist_reading__base_d2, base_extractiveness, 100, 0.05).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(price_formation_kernel__naturalist_reading__base_d2, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

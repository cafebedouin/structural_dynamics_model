% ============================================================================
% CONSTRAINT STORY: market_naturalization__lapsed_alternative_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_market_naturalization__lapsed_alternative_reading, []).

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
    narrative_ontology:affects_constraint/2,
    narrative_ontology:suppression_profile/2,
    narrative_ontology:coordination_type/2,
    constraint_indexing:constraint_classification/3,
    constraint_indexing:directionality_override/3,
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
 *   constraint_id: market_naturalization__lapsed_alternative_reading
 *   human_readable: Container-Regime Dominance in Global Ocean Freight
 *   domain: political_economy/economic_history
 *
 * SUMMARY:
 *   This constraint is one reading of the market_naturalization kernel: the
 *   lapsed_alternative_reading. Its subject is the dominance of the container
 *   regime in global ocean freight. The regime is the interlocking
 *   arrangement of standardized boxes, purpose-built vessels, terminal
 *   handling, documentation, and labor practices that replaced piece-by-piece
 *   general cargo. The reading holds that this dominance persists because the
 *   break-bulk alternative atrophied through non-use: after ports, ships,
 *   insurers, shipbuilders, and dock labor reorganized around the box, no
 *   rival general-cargo system remained to compete against, and no class had
 *   to defend the box against one. The reading does not claim carriers and
 *   terminal operators are passive; they invest heavily in ships, cranes, and
 *   automation. It claims that this investment operates an uncontested
 *   standard rather than maintaining dominance against a live alternative.
 *   Sibling readings disagree: beneficiary_maintained_reading locates active
 *   defense in incumbent capital, and hybrid_reading combines lapsed and
 *   maintained elements. The interval models roughly three decades of
 *   consolidation and maturity (c. 1968-1998).
 *
 * KEY AGENTS:
 *   - container_carriers: operate the regime and bear capital risk (organized, constrained exit)
 *   - cargo_shippers: receive the savings and cannot opt out (organized, constrained exit)
 *   - final_consumers: receive the savings indirectly (powerless, constrained exit)
 *   - port_terminal_operators: administer terminals with immovable capital (institutional, constrained exit)
 *   - customs_and_security_authorities: set the regime's friction (institutional, analytical exit)
 *   - alliance_regulators: observe and condition carrier cooperation (institutional, analytical exit)
 *   - longshore_workers_union: administer labor supply and automation terms (organized, constrained exit)
 *   - displaced_breakbulk_stevedores: bore the transition's costs (powerless, trapped)
 *   - breakbulk_and_multipurpose_operators: run the atrophied alternative (moderate, trapped)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(market_naturalization__lapsed_alternative_reading, 0.25).
domain_priors:suppression_score(market_naturalization__lapsed_alternative_reading, 0.15).
domain_priors:theater_ratio(market_naturalization__lapsed_alternative_reading, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(market_naturalization__lapsed_alternative_reading, extractiveness, 0.25).
narrative_ontology:constraint_metric(market_naturalization__lapsed_alternative_reading, suppression_requirement, 0.15).
narrative_ontology:constraint_metric(market_naturalization__lapsed_alternative_reading, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(market_naturalization__lapsed_alternative_reading, accessibility_collapse, 0.65).
narrative_ontology:constraint_metric(market_naturalization__lapsed_alternative_reading, resistance, 0.18).

% --- Constraint claim ---
narrative_ontology:constraint_claim(market_naturalization__lapsed_alternative_reading, rope).
narrative_ontology:human_readable(market_naturalization__lapsed_alternative_reading, "Container-Regime Dominance in Global Ocean Freight").
narrative_ontology:topic_domain(market_naturalization__lapsed_alternative_reading, "political_economy/economic_history").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(market_naturalization__lapsed_alternative_reading, '2e731d27-2dce-4bfa-9fc2-9a8d5e87d981').
narrative_ontology:cs_kernel_codification('2e731d27-2dce-4bfa-9fc2-9a8d5e87d981', implicit).
narrative_ontology:cs_authority_grounding('2e731d27-2dce-4bfa-9fc2-9a8d5e87d981', practice).
narrative_ontology:cs_interpretation_layer_present('2e731d27-2dce-4bfa-9fc2-9a8d5e87d981').
narrative_ontology:cs_reading_relation('2e731d27-2dce-4bfa-9fc2-9a8d5e87d981', market_naturalization__beneficiary_maintained_reading, coexists_with).
narrative_ontology:cs_reading_relation('2e731d27-2dce-4bfa-9fc2-9a8d5e87d981', market_naturalization__hybrid_reading, influences).
narrative_ontology:cs_axiom('2e731d27-2dce-4bfa-9fc2-9a8d5e87d981', foundational, atrophied_alternative_sustains_dominance).
narrative_ontology:cs_axiom_status(atrophied_alternative_sustains_dominance, holdable).
narrative_ontology:cs_axiom_grounding('2e731d27-2dce-4bfa-9fc2-9a8d5e87d981', atrophied_alternative_sustains_dominance, empirically_contingent).
narrative_ontology:cs_axiom('2e731d27-2dce-4bfa-9fc2-9a8d5e87d981', foundational, no_rent_capturing_maintainer_required).
narrative_ontology:cs_axiom_status(no_rent_capturing_maintainer_required, holdable).
narrative_ontology:cs_axiom_grounding('2e731d27-2dce-4bfa-9fc2-9a8d5e87d981', no_rent_capturing_maintainer_required, empirically_contingent).
narrative_ontology:cs_axiom('2e731d27-2dce-4bfa-9fc2-9a8d5e87d981', secondary, coordination_cost_is_residual_extraction).
narrative_ontology:cs_axiom_status(coordination_cost_is_residual_extraction, holdable).
narrative_ontology:cs_axiom_grounding('2e731d27-2dce-4bfa-9fc2-9a8d5e87d981', coordination_cost_is_residual_extraction, instrumental).
narrative_ontology:cs_reference_frame('2e731d27-2dce-4bfa-9fc2-9a8d5e87d981', self_sustaining_closure_without_maintainer).
narrative_ontology:cs_drift_state('2e731d27-2dce-4bfa-9fc2-9a8d5e87d981', contemporary_supply_chain_era, gap(practice_drift, minor, false)).
narrative_ontology:cs_created_at('2e731d27-2dce-4bfa-9fc2-9a8d5e87d981', '').
narrative_ontology:cs_kernel_id(market_naturalization__lapsed_alternative_reading, market_naturalization).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(market_naturalization__lapsed_alternative_reading, cargo_shippers).
narrative_ontology:constraint_beneficiary(market_naturalization__lapsed_alternative_reading, final_consumers).
narrative_ontology:constraint_victim(market_naturalization__lapsed_alternative_reading, displaced_breakbulk_stevedores).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Operate the vessel fleets and alliance schedules that move the world's boxed cargo, set freight rates and surcharges, and carry heavy fixed-capital risk on ships that only work in container ports. Their competition is among themselves, and they do not have to defeat a non-container general-cargo service because none operates at scale.
narrative_ontology:constraint_stakeholder(market_naturalization__lapsed_alternative_reading, container_carriers, agenda_setter,
    organized, biographical, constrained, global).

% Move manufactured goods and inputs across oceans at low per-unit cost and predictable schedules; they gain from the standardized box and the dense port network, and they cannot practically obtain general-cargo ocean service outside it. They bear rate volatility and congestion, and pass most of the cost into product prices.
narrative_ontology:constraint_stakeholder(market_naturalization__lapsed_alternative_reading, cargo_shippers, beneficiary,
    organized, biographical, constrained, global).

% Buy the imported goods the regime delivers cheaply; they receive the benefit as lower retail prices and have no direct voice in how freight is organized. Their only exit is to buy less or to buy locally produced goods at higher prices.
narrative_ontology:constraint_stakeholder(market_naturalization__lapsed_alternative_reading, final_consumers, beneficiary,
    powerless, biographical, constrained, global).

% Administer terminals, buy cranes and automation, and compete with neighboring ports for carrier calls. They hold long-lived, immovable assets that cannot be redeployed if traffic shifts, and they set the physical terms on which the box regime runs.
narrative_ontology:constraint_stakeholder(market_naturalization__lapsed_alternative_reading, port_terminal_operators, agenda_setter,
    institutional, generational, constrained, regional).

% Inspect manifests, scan cargo, and impose documentation and security requirements on every box that crosses a border. They do not profit from the traffic, but their rules define the friction and delay the regime must absorb, and they can stop any shipment.
narrative_ontology:constraint_stakeholder(market_naturalization__lapsed_alternative_reading, customs_and_security_authorities, agenda_setter,
    institutional, generational, analytical, national).

% Review carrier alliance agreements, terminal concessions, and rate practices; take testimony and economic studies from the other seats, and can impose conditions. They watch a market in which the older non-container alternative no longer supplies a competitive benchmark.
narrative_ontology:constraint_stakeholder(market_naturalization__lapsed_alternative_reading, alliance_regulators, observer,
    institutional, generational, analytical, national).

% Controls hiring halls and negotiates work rules, automation terms, and benefit funds. It administers an increasingly small workforce and bargains over the pace at which machines replace men; its members are well paid relative to the old stevedore gangs, but there are far fewer of them.
narrative_ontology:constraint_stakeholder(market_naturalization__lapsed_alternative_reading, longshore_workers_union, agenda_setter,
    organized, biographical, constrained, regional).

% Worked cargo piece by piece on the docks; their gangs were made redundant as boxes replaced loose freight. Many took buyouts or early retirement, and their skills and hiring halls no longer have a market; they bear the costs of the transition without a seat at the table that set its terms.
narrative_ontology:constraint_stakeholder(market_naturalization__lapsed_alternative_reading, displaced_breakbulk_stevedores, payer,
    powerless, biographical, trapped, local).

% Run the remaining loose-cargo and heavy-lift facilities for project cargo, machinery, and odd parcels. The general-cargo market they once served has moved to boxes and their facilities are underused; they would argue for a place in the logistics conversation but are not consulted on standards or rates.
narrative_ontology:constraint_stakeholder(market_naturalization__lapsed_alternative_reading, breakbulk_and_multipurpose_operators, excluded,
    moderate, biographical, trapped, regional).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(market_naturalization__lapsed_alternative_reading, diffuse).
narrative_ontology:fixing_cost_class(market_naturalization__lapsed_alternative_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: A single interoperable box, handling system, and documentation standard lets cargo move between truck, rail, and vessel without repacking, coordinating thousands of firms that never contract with each other.
% TRANSFER_FUNCTION: Moves freight-cost savings from the logistics system to shippers and retail consumers, while concentrating fixed-capital risk on carriers and terminal operators and taking headcount and bargaining position away from break-bulk stevedoring.
% ABSENT_VOICES: The displaced break-bulk stevedores and the bypassed small ports would object that the efficiency gains were financed by their livelihoods; they are outside the standard-setting and rate-setting conversations, represented only indirectly through the union that accepted mechanization.
% DISAPPEARANCE_RATIONALE: If the container regime vanished overnight, general cargo would have to be repacked and handled piece by piece; freight costs would rise sharply, ports would need different equipment and labor, and retail prices would move. Every seat's situation depends on the regime, so the world would rearrange rather than stay the same.
% FOUNDING_PROBLEM: Mid-century ocean freight was slow, labor-intensive, and theft-prone: cargo was handled piece by piece, port time and loading could cost more than the goods, and schedules were unpredictable.
% FOUNDING_PROBLEM_CORROBORATION: Freight-rate and loading-cost records from the 1950s and 1960s, port authority accounts, and independent transport economists attest the founding problem. Whether it is still live is corroborated by shippers and by carriers' continued investment in intermodal coordination; critics outside the benefiting parties argue that the residual friction is now institutional rather than physical.
narrative_ontology:disappearance_verdict(market_naturalization__lapsed_alternative_reading, world_rearranges).
narrative_ontology:founding_problem_status(market_naturalization__lapsed_alternative_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(market_naturalization__lapsed_alternative_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(market_naturalization__lapsed_alternative_reading, 'none', 1).
narrative_ontology:epsilon_provenance(market_naturalization__lapsed_alternative_reading, 0.25, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(market_naturalization__lapsed_alternative_reading_tests).
:- end_tests(market_naturalization__lapsed_alternative_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored low (0.25): the regime's main burdens are the coordination cost of running an interoperable system and the transitional displacement of the break-bulk workforce, not rents defended by exclusion. Suppression is 0.15: no rival general-cargo system is actively suppressed because none operates at scale, and customs and security rules are coercive but not aimed at alternatives to the box. Accessibility collapse is high (0.65) precisely because suppression is low: understanding the regime does not reopen the alternative, since the ecosystem of ships, ports, and skills is gone for general cargo, though project cargo retains a niche. Theater ratio is 0.30: alliance and terminal competition rituals are real but partly performative in a market without an older alternative benchmark. Resistance is 0.18: opposition is sporadic and comes mostly from labor and port communities. Both tracked metrics share one seven-point grid, so no end-state value is substituted into an earlier time; base_extractiveness falls as transition costs are absorbed while theater_ratio rises as the competitive apparatus becomes more formal.
 *
 * PERSPECTIVAL GAP:
 *   From the carriers' and terminal operators' seats the regime is ordinary infrastructure operated at competitive risk. From the shippers' and consumers' seats it is a low-cost service they cannot practically opt out of. From the displaced stevedores' seat the same regime is the disappearance of a livelihood. The engine computes per-seat classifications from these positions together with the declared roles, powers, and exits; this story does not adjudicate among them.
 *
 * DIRECTIONALITY LOGIC:
 *   The declared beneficiaries, cargo_shippers and final_consumers, receive the regime's savings and sit near the beneficiary end of the directionality axis. The declared victim group, displaced_breakbulk_stevedores, bears the transition's costs with no exit and sits near the full-target end. Carriers and terminal operators administer the regime with constrained capital, so they sit nearer the middle than their nominal power would suggest. The institutional override (d = 0.55) records that terminal operators, customs authorities, and regulators administer without capturing, which the default power-atom fallback would overstate as benefit. Regulators occupy analytical seats and are modeled accordingly.
 *
 * MANDATROPHY ANALYSIS:
 *   The reading separates a live founding problem from a possibly mandatrophied supervisory apparatus. Freight coordination remains a live problem, so the arrangement is not a zombie on that count. The competitive-oversight machinery, however, reviews alliances in a market where the older alternative no longer supplies a benchmark, so its mandate may have outlived its function even though the coordination function has not. If the founding problem were judged dead while the arrangement persisted, the status-by-verdict mismatch would raise a capture flag; this reading judges it live, so it does not.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_lapsed_vs_maintained_boundary,
    'Within the market_naturalization kernel, is container-regime dominance sustained by a lapsed alternative alone, or is it actively maintained by incumbent capital? This story instantiates the lapsed_alternative_reading.',
    'Observe entry attempts into non-container general-cargo service and the fate of multipurpose operators: if entry fails because the ecosystem is absent, the lapsed reading gains; if it fails because incumbents exclude or undercut it, the beneficiary_maintained_reading gains.',
    'Resolution would shift the constraint between the lapsed, maintained, and hybrid readings of the same kernel and would change the extractiveness and suppression assessment, not only the narrative.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(kernel_lapsed_vs_maintained_boundary, conceptual, 'Whether the dominance is lapsed or maintained at the same kernel.').

omega_variable(
    labor_displacement_incidence,
    'Was the collapse of break-bulk stevedoring a transition cost compensated in wages and benefits, or an extraction from a powerless class?',
    'Compare lifetime earnings, benefits, and retirement outcomes of retained versus displaced dockworkers against the productivity gains the regime generated.',
    'If it was extraction, effective extractiveness is higher than the authored value and the paying seat moves further toward full target; if compensated, the low-extraction reading is supported.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(labor_displacement_incidence, empirical, 'Incidence of the labor displacement.').

omega_variable(
    alternative_thickness,
    'Is the break-bulk alternative genuinely lapsed for general cargo, or merely subscale while still viable for project and heavy-lift cargo?',
    'Cargo-class data on non-containerized general-cargo volumes and prices across ports over the interval.',
    'If the alternative is thick, accessibility collapse is lower than authored and the dominance is less complete; if genuinely lapsed, the reading''s core premise is confirmed.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(alternative_thickness, empirical, 'Whether the alternative truly lapsed.').

omega_variable(
    alliance_rent_capture,
    'Do carrier alliances and terminal concessions concentrate rents on a class that the lapsed reading says does not exist?',
    'Freight-rate to marginal-cost margins across alliance regimes, and terminal concession margins, benchmarked against competitive periods.',
    'Persistent margins would identify a beneficiary class and push the constraint toward the maintained reading; thin margins would support diffuse gains.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(alliance_rent_capture, empirical, 'Whether any class captures the surplus.').

omega_variable(
    closure_function_attrition,
    'Has the dominance''s own function atrophied into an inertial leftover, or does the closure still deliver real coordination gains?',
    'Compare freight rates, reliability, and service availability under the regime against the counterfactual of a competitive general-cargo system.',
    'If the function has atrophied, the honest structural read is inertial persistence; if not, the closure is functional coordination and the reading''s rope-like assessment holds.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(closure_function_attrition, conceptual, 'Whether the closure still coordinates or merely persists.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(market_naturalization__lapsed_alternative_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(mark_tr_t0, market_naturalization__lapsed_alternative_reading, theater_ratio, 0, 0.12).
narrative_ontology:measurement(mark_tr_t5, market_naturalization__lapsed_alternative_reading, theater_ratio, 5, 0.15).
narrative_ontology:measurement(mark_tr_t10, market_naturalization__lapsed_alternative_reading, theater_ratio, 10, 0.18).
narrative_ontology:measurement(mark_tr_t15, market_naturalization__lapsed_alternative_reading, theater_ratio, 15, 0.22).
narrative_ontology:measurement(mark_tr_t20, market_naturalization__lapsed_alternative_reading, theater_ratio, 20, 0.25).
narrative_ontology:measurement(mark_tr_t25, market_naturalization__lapsed_alternative_reading, theater_ratio, 25, 0.28).
narrative_ontology:measurement(mark_tr_t30, market_naturalization__lapsed_alternative_reading, theater_ratio, 30, 0.3).

% Extraction over time
narrative_ontology:measurement(mark_be_t0, market_naturalization__lapsed_alternative_reading, base_extractiveness, 0, 0.38).
narrative_ontology:measurement(mark_be_t5, market_naturalization__lapsed_alternative_reading, base_extractiveness, 5, 0.35).
narrative_ontology:measurement(mark_be_t10, market_naturalization__lapsed_alternative_reading, base_extractiveness, 10, 0.32).
narrative_ontology:measurement(mark_be_t15, market_naturalization__lapsed_alternative_reading, base_extractiveness, 15, 0.29).
narrative_ontology:measurement(mark_be_t20, market_naturalization__lapsed_alternative_reading, base_extractiveness, 20, 0.27).
narrative_ontology:measurement(mark_be_t25, market_naturalization__lapsed_alternative_reading, base_extractiveness, 25, 0.26).
narrative_ontology:measurement(mark_be_t30, market_naturalization__lapsed_alternative_reading, base_extractiveness, 30, 0.25).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(market_naturalization__lapsed_alternative_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(market_naturalization__lapsed_alternative_reading, global_infrastructure).
narrative_ontology:affects_constraint(market_naturalization__lapsed_alternative_reading, market_naturalization__beneficiary_maintained_reading).
narrative_ontology:affects_constraint(market_naturalization__lapsed_alternative_reading, market_naturalization__hybrid_reading).

% DUAL FORMULATION NOTE:
% The market_naturalization kernel decomposes into three linked readings: lapsed_alternative_reading (this story), beneficiary_maintained_reading, and hybrid_reading. They share a referent, a market arrangement whose alternatives are absent, but differ in the structural account of persistence: lapsed non-use, active defense, or a combination. Each is a separate story with its own extractiveness because the persistence mechanism changes who bears costs and who can exit.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(market_naturalization__lapsed_alternative_reading, institutional, 0.55).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

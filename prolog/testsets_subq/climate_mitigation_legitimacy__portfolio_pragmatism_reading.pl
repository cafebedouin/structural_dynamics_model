% ============================================================================
% CONSTRAINT STORY: climate_mitigation_legitimacy__portfolio_pragmatism_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-05
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_climate_mitigation_legitimacy__portfolio_pragmatism_reading, []).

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
    narrative_ontology:coordination_type/2,
    constraint_indexing:constraint_classification/3,
    constraint_indexing:directionality_override/3,
    narrative_ontology:constraint_stakeholder/7,
    narrative_ontology:disappearance_verdict/2,
    narrative_ontology:founding_problem_status/2,
    narrative_ontology:fixing_cost_class/2,
    narrative_ontology:omega_variable/3,
    narrative_ontology:cs_story_uid/2,
    narrative_ontology:cs_kernel_codification/2,
    narrative_ontology:cs_authority_grounding/2,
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
 *   constraint_id: climate_mitigation_legitimacy__portfolio_pragmatism_reading
 *   human_readable: Technology-Neutral Decarbonization Portfolio Mandate
 *   domain: energy_policy/climate_mitigation/technology_governance
 *
 * SUMMARY:
 *   Over roughly three decades, decarbonization policy moved from
 *   technology-specific support toward portfolio-style mandates: clean-energy
 *   standards, technology-neutral tax credits, and capacity auctions that let
 *   nuclear, wind, solar, storage, geothermal, and hydro compete for the same
 *   support. The portfolio principle holds that optimal decarbonization
 *   privileges no technology a priori and includes both nuclear and
 *   renewables, with the mix varying by region. The constraint is the
 *   decision rule and the enforcement apparatus that allocates support,
 *   governs interconnection and siting, and sets who pays. Read structurally,
 *   it coordinates real planning problems (comparable cost metrics,
 *   reliability hedging, regional resource differences) and simultaneously
 *   transfers money from ratepayers to two politically powerful supply
 *   industries while concentrating siting and waste burdens on host
 *   communities. This story authors only one reading of the
 *   climate_mitigation_legitimacy kernel; the sibling readings (baseload
 *   necessity, renewable primacy, degrowth sufficiency) are separate
 *   constraints linked in the family network and are not folded into this
 *   one.
 *
 * KEY AGENTS:
 *   - - climate_policy_legislatures: agenda setter (institutional/mobile) â writes the mandate and the budget envelope
 *   - - energy_regulators_and_market_operators: agenda setter (institutional/constrained) â administers auctions, interconnection, and eligibility
 *   - - nuclear_vendors_and_operators: primary beneficiary (powerful/constrained) â collects support, bears construction and stranded-asset risk
 *   - - utility_scale_renewable_developers: primary beneficiary (powerful/constrained) â collects support, bears queue and offtake risk
 *   - - electricity_ratepayers: primary target (moderate/constrained) â pays the transfer through bills and levies
 *   - - host_communities_of_generation_and_waste_sites: primary target (powerless/trapped) â hosts siting and waste burdens
 *   - - energy_poor_households: primary target (powerless/trapped) â bears the bill burden with no capacity to absorb it
 *   - - demand_reduction_and_distributed_energy_advocates: excluded voice (moderate/constrained) â would contest the supply-portfolio frame
 *   - - energy_system_modelers: analytical observer (analytical/analytical) â defines 'optimal' through model assumptions
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(climate_mitigation_legitimacy__portfolio_pragmatism_reading, 0.58).
domain_priors:suppression_score(climate_mitigation_legitimacy__portfolio_pragmatism_reading, 0.55).
domain_priors:theater_ratio(climate_mitigation_legitimacy__portfolio_pragmatism_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(climate_mitigation_legitimacy__portfolio_pragmatism_reading, extractiveness, 0.58).
narrative_ontology:constraint_metric(climate_mitigation_legitimacy__portfolio_pragmatism_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(climate_mitigation_legitimacy__portfolio_pragmatism_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(climate_mitigation_legitimacy__portfolio_pragmatism_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(climate_mitigation_legitimacy__portfolio_pragmatism_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(climate_mitigation_legitimacy__portfolio_pragmatism_reading, tangled_rope).
narrative_ontology:human_readable(climate_mitigation_legitimacy__portfolio_pragmatism_reading, "Technology-Neutral Decarbonization Portfolio Mandate").
narrative_ontology:topic_domain(climate_mitigation_legitimacy__portfolio_pragmatism_reading, "energy_policy/climate_mitigation/technology_governance").

domain_priors:requires_active_enforcement(climate_mitigation_legitimacy__portfolio_pragmatism_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(climate_mitigation_legitimacy__portfolio_pragmatism_reading, '46017def-5562-421c-be0e-69e67ac6967a').
narrative_ontology:cs_kernel_codification('46017def-5562-421c-be0e-69e67ac6967a', formalized).
narrative_ontology:cs_authority_grounding('46017def-5562-421c-be0e-69e67ac6967a', distributed).
narrative_ontology:cs_reading_relation('46017def-5562-421c-be0e-69e67ac6967a', climate_mitigation_legitimacy__baseload_necessity_reading, influences).
narrative_ontology:cs_reading_relation('46017def-5562-421c-be0e-69e67ac6967a', climate_mitigation_legitimacy__renewable_primacy_reading, coexists_with).
narrative_ontology:cs_reading_relation('46017def-5562-421c-be0e-69e67ac6967a', climate_mitigation_legitimacy__degrowth_sufficiency_reading, influences).
narrative_ontology:cs_axiom('46017def-5562-421c-be0e-69e67ac6967a', foundational, technology_neutral_comparison_standard).
narrative_ontology:cs_axiom_status(technology_neutral_comparison_standard, holdable).
narrative_ontology:cs_axiom_grounding('46017def-5562-421c-be0e-69e67ac6967a', technology_neutral_comparison_standard, instrumental).
narrative_ontology:cs_axiom('46017def-5562-421c-be0e-69e67ac6967a', secondary, regional_heterogeneity_of_optimal_mix).
narrative_ontology:cs_axiom_status(regional_heterogeneity_of_optimal_mix, holdable).
narrative_ontology:cs_axiom_grounding('46017def-5562-421c-be0e-69e67ac6967a', regional_heterogeneity_of_optimal_mix, empirically_contingent).
narrative_ontology:cs_reference_frame('46017def-5562-421c-be0e-69e67ac6967a', technology_neutral_system_cost_comparison).
narrative_ontology:cs_drift_state('46017def-5562-421c-be0e-69e67ac6967a', contemporary_carveout_regime, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('46017def-5562-421c-be0e-69e67ac6967a', '').
narrative_ontology:cs_kernel_id(climate_mitigation_legitimacy__portfolio_pragmatism_reading, climate_mitigation_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(climate_mitigation_legitimacy__portfolio_pragmatism_reading, nuclear_vendors_and_operators).
narrative_ontology:constraint_beneficiary(climate_mitigation_legitimacy__portfolio_pragmatism_reading, utility_scale_renewable_developers).
narrative_ontology:constraint_victim(climate_mitigation_legitimacy__portfolio_pragmatism_reading, electricity_ratepayers).
narrative_ontology:constraint_victim(climate_mitigation_legitimacy__portfolio_pragmatism_reading, host_communities_of_generation_and_waste_sites).
narrative_ontology:constraint_victim(climate_mitigation_legitimacy__portfolio_pragmatism_reading, energy_poor_households).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Write the portfolio mandates, tax credits, and auction rules that define which technologies are eligible for support, and set the budget envelope that both nuclear and renewable projects draw on. They face competing lobbies from both industries and from ratepayer and environmental groups, and they answer to voters for electricity prices and for emissions outcomes. Their exit is to change the rules, but the coalition cost of doing so is high.
narrative_ontology:constraint_stakeholder(climate_mitigation_legitimacy__portfolio_pragmatism_reading, climate_policy_legislatures, agenda_setter,
    institutional, generational, mobile, national).

% Administer the auctions, interconnection queues, certification rules, and market products through which portfolio support reaches projects. They decide which resources count as eligible, how firm capacity is valued, and who bears the cost of grid upgrades. They are bound by statute, staffed by technical experts, and lobbied continuously by both industries; they can adjust details but not the mandate's existence.
narrative_ontology:constraint_stakeholder(climate_mitigation_legitimacy__portfolio_pragmatism_reading, energy_regulators_and_market_operators, agenda_setter,
    institutional, biographical, constrained, national).

% Sell and operate reactors and fuel-cycle services, and depend on the mandate's eligibility rules and on long-lived capital that takes a decade or more to build. They gain from being kept inside the portfolio, but carry construction overruns, schedule delays, and stranded-asset risk. Their exit from a domestic market is slow and expensive, though they can pursue other national programs.
narrative_ontology:constraint_stakeholder(climate_mitigation_legitimacy__portfolio_pragmatism_reading, nuclear_vendors_and_operators, beneficiary,
    powerful, generational, constrained, national).

% Develop, finance, and operate wind, solar, storage, and the transmission-linked projects that connect them. They depend on the same portfolio support, on interconnection queue position, and on offtake contracts. They gain from eligibility, but face queue delays, curtailment, and interest-rate exposure, and they can move capital across jurisdictions much faster than nuclear developers can.
narrative_ontology:constraint_stakeholder(climate_mitigation_legitimacy__portfolio_pragmatism_reading, utility_scale_renewable_developers, beneficiary,
    powerful, biographical, constrained, global).

% Pay for the portfolio through bills, levies, and taxes, and receive reliable electricity and the emissions benefits in return, with little direct choice over the mix. They can soften the burden through efficiency, tariffs, or political action, but cannot opt out of the grid. Bill increases are the most visible cost of the mandate to them.
narrative_ontology:constraint_stakeholder(climate_mitigation_legitimacy__portfolio_pragmatism_reading, electricity_ratepayers, payer,
    moderate, biographical, constrained, national).

% Host reactors, waste storage, solar and wind fields, transmission corridors, and the mining for fuels and materials. Some receive local employment and tax revenue; all bear land use, safety perception, and long-lived waste burdens. Their consent is sought through siting processes, but national policy can preempt or override local objection, and the site cannot move.
narrative_ontology:constraint_stakeholder(climate_mitigation_legitimacy__portfolio_pragmatism_reading, host_communities_of_generation_and_waste_sites, payer,
    powerless, generational, trapped, local).

% Spend a large share of income on electricity and heating, cannot absorb bill increases or invest in efficiency, and face disconnection if they fall behind. They see no visible portfolio benefit and have no voice in auction design; their options are arrears arrangements, subsidies, or going without.
narrative_ontology:constraint_stakeholder(climate_mitigation_legitimacy__portfolio_pragmatism_reading, energy_poor_households, payer,
    powerless, biographical, trapped, local).

% Argue that the portfolio frame, by asking which generation technologies to build, leaves out demand reduction, efficiency, rooftop generation, and community ownership. They would press for sufficiency and distributed options if they were seated in the auction-design conversation. They are heard in public comment but not in the allocation decisions.
narrative_ontology:constraint_stakeholder(climate_mitigation_legitimacy__portfolio_pragmatism_reading, demand_reduction_and_distributed_energy_advocates, excluded,
    moderate, generational, constrained, national).

% Build the capacity-expansion and dispatch models that define what counts as 'optimal': assumptions about discount rates, technology learning, weather years, reliability standards, and demand growth determine the recommended mix. They neither receive the subsidies nor bear the siting burdens, though their careers and funding are tied to the models they maintain. They see the whole structure, usually from a distance.
narrative_ontology:constraint_stakeholder(climate_mitigation_legitimacy__portfolio_pragmatism_reading, energy_system_modelers, observer,
    analytical, generational, analytical, global).

narrative_ontology:fixing_cost_class(climate_mitigation_legitimacy__portfolio_pragmatism_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a single comparison standard across heterogeneous generation technologies so that planners, regulators, and investors can rank projects on system cost and reliability rather than on political favor; hedges against a single technology's cost or schedule failure; and lets the mix vary with regional resource endowment, grid, and demand conditions.
% TRANSFER_FUNCTION: Moves above-market support payments and capacity value from electricity ratepayers and taxpayers to nuclear operators and utility-scale renewable developers, and passes siting, land-use, and waste burdens to host communities; delivers electricity and reliability in return.
% ABSENT_VOICES: Demand-reduction and sufficiency advocates, distributed-generation and community-energy groups, energy-poor households in the Global South, and future generations exposed to long-lived waste would all have something to say about the portfolio's size and composition. They are heard at the margins of public comment but are not seated in the auction-design and eligibility decisions, which is why the two industries' agreement on 'neutrality' should not be read as consensus.
% DISAPPEARANCE_RATIONALE: If the portfolio mandate and its enforcement vanished overnight, support would revert to technology-specific priorities or to none; capital flows, interconnection queue order, auction design, and siting contests would reorganize within a few planning cycles, and ratepayer bill trajectories would shift. Physical reliability services would eventually be procured by some other rule, but the distribution of costs and rents would change immediately.
% FOUNDING_PROBLEM: Decarbonize electricity reliably and affordably without betting on a single technology whose costs, build times, or resource availability might fail, in a political economy where the nuclear and renewable coalitions could each block the other's program.
% FOUNDING_PROBLEM_CORROBORATION: System operators and independent capacity-expansion modelers (IEA and IPCC WGIII scenario work) attest from outside the two industries that the reliable-decarbonization problem is live; ratepayer advocates and energy-justice groups attest the affordability and siting elements; historians of energy policy attest the coalition-deadlock element. The nuclear and renewable industries also attest the problem, but their attestation is self-interested and is not counted as corroboration.
narrative_ontology:disappearance_verdict(climate_mitigation_legitimacy__portfolio_pragmatism_reading, world_rearranges).
narrative_ontology:founding_problem_status(climate_mitigation_legitimacy__portfolio_pragmatism_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(climate_mitigation_legitimacy__portfolio_pragmatism_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(climate_mitigation_legitimacy__portfolio_pragmatism_reading, 'none', 1).
narrative_ontology:epsilon_provenance(climate_mitigation_legitimacy__portfolio_pragmatism_reading, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(climate_mitigation_legitimacy__portfolio_pragmatism_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(climate_mitigation_legitimacy__portfolio_pragmatism_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(climate_mitigation_legitimacy__portfolio_pragmatism_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored descriptively, independent of the tangled_rope claim. Extractiveness 0.58: support payments exceed the marginal cost of delivered energy and reliability services, and eligibility rules keep uneconomic resources on the revenue line; the transfer is real but not total because the portfolio also delivers genuine system benefits. Suppression 0.55: exits are constrained by interconnection queues, long-term contracts, siting preemption, and the absence of a retail alternative for most customers, not by force. Theater 0.42: 'neutrality' is partly performative; technology-specific carve-outs, grandfathering, and qualifying criteria continue to track political weight, though the comparison machinery is not empty. Accessibility collapse 0.45: demand reduction, distributed generation, and other jurisdictions remain available alternatives, though disadvantaged. Resistance 0.55: ratepayer, environmental-justice, anti-nuclear, and sufficiency movements contest the mandate. All three tracked metrics run on one shared time grid (0, 6, 12, 18, 24, 30) so no metric is sampled on a different time base; the series show gradual accumulation of extraction and of enforcement capacity rather than a cyclical pattern.
 *
 * PERSPECTIVAL GAP:
 *   The same arrangement reads differently by seat. From the industries' seats it is a level playing field finally extended to them; from host communities it is a siting and waste regime with no exit; from ratepayers it is a line on the bill; from energy-poor households it is the threat of disconnection; from modelers it is an optimization whose objective function already embeds choices. The engine computes per-seat classifications from the authored power and exit data; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiary declarations: nuclear vendors and renewable developers collect support and are unharmed by the mandate, so they sit toward the beneficiary end (low d). Victim declarations: ratepayers, host communities, and energy-poor households bear the transfer and the siting burdens, so they sit toward the target end (high d), with host communities and energy-poor households nearest the full-target end because their exit is trapped. Excluded advocates and modelers are neither beneficiaries nor victims; their d falls to the power-atom fallback. One override is authored: institutional seats (legislatures and regulators) appear as agenda setters and would derive near the beneficiary end, but they are partly captured by both industries and bear legitimacy and electoral costs for the mandate, so their d is set to 0.35. No other overrides: the structural derivation already distinguishes the remaining seats by beneficiary/victim status and exit options.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether the portfolio is coordination, extraction, or both. Pure extraction would misdescribe it: the comparison standard, reliability hedging, and regional differentiation do real work, and the industries are disciplined as well as subsidized by competition within the portfolio. Pure coordination would misdescribe it too: above-market transfers, siting burdens, and the exclusion of demand-side options are not incidental. Tangled rope names the fusion and requires active enforcement, which the subsidy, queue, and siting machinery supplies. The piton path is the live risk: if the neutrality function continues to decay into carve-out distribution while 'neutrality' language persists, theater_ratio would rise and the constraint would come to resemble an inertial arrangement. The R5 interview records the founding problem as live, so no zombie/capture mismatch is asserted here, but the omegas track the hedge-versus-rent-share question that would resolve it.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_identity,
    'This constraint is one reading of the climate_mitigation_legitimacy kernel: what would each sibling reading change structurally, and where is the disagreement located?',
    'Compare the four reading-constraints in the family network (baseload_necessity_reading, renewable_primacy_reading, degrowth_sufficiency_reading, portfolio_pragmatism_reading). Each authors its own epsilon, beneficiary/victim set, and stakeholder surface; no averaging across readings.',
    'If the readings share one standing arrangement but author different epsilon, the family documents reading-indexed epsilon over a fixed referent; if they describe different arrangements, they are separate constraints and must not be merged.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_identity, conceptual, 'Kernel/reading identity and the structural delta to sibling readings.').

omega_variable(
    disagreement_locus_neutrality_vs_primacy,
    'Is the disagreement between readings empirical (cost, build rate, firm capacity) or normative (what counts as ''optimal'' in the first place)?',
    'Separate each reading''s empirical claims from its comparison standard, and test whether readings change verdicts when given identical cost and reliability data.',
    'If normative, cost data cannot resolve the kernel and the portfolio reading''s neutrality is a procedural choice rather than a finding; if empirical, the neutrality standard is the correct adjudication and the flanking readings are hypotheses to be tested.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(disagreement_locus_neutrality_vs_primacy, conceptual, 'Whether the kernel contest is empirical or normative.').

omega_variable(
    marginal_value_of_firm_capacity,
    'What is the marginal system value of dispatchable firm capacity at high renewable shares, and how does it vary by region?',
    'Regional capacity-expansion and dispatch modeling with validated weather years, cross-checked against operating data on storage duration, curtailment, and reliability events in high-renewable systems.',
    'High marginal value supports the baseload reading inside the portfolio; low value supports renewable primacy; strong regional variation supports this reading''s claim that the optimal mix is region-indexed.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(marginal_value_of_firm_capacity, empirical, 'Marginal system value of firm capacity by region.').

omega_variable(
    hedge_function_vs_rent_sharing,
    'Is the technology-neutral portfolio a genuine hedging and diversification function, or a rent-sharing arrangement that keeps both industries'' support streams open?',
    'Compare actual portfolio allocations with least-cost portfolios from independent modeling, and audit whether eligibility criteria and carve-outs track levelized cost and reliability value or political contribution.',
    'If rent sharing dominates, extractiveness is higher than authored and the constraint sits closer to a snare; if hedging dominates, it sits closer to a coordination mechanism.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(hedge_function_vs_rent_sharing, empirical, 'Hedge function versus rent sharing in the portfolio.').

omega_variable(
    regional_heterogeneity_of_optimal_mix,
    'Is there a single optimal mix, or is ''optimal'' irreducibly region-indexed by resource endowment, grid, demand growth, and institutional capacity?',
    'Cross-regional modeling with harmonized assumptions, checking whether technology rankings reverse across regions and whether the reversals are robust to cost uncertainty.',
    'If rankings reverse, any global portfolio prescription is under-determined and the regional-variation axiom is strengthened; if not, a universal ranking is defensible and the baseload and renewable primacy readings become the real contest.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(regional_heterogeneity_of_optimal_mix, empirical, 'Regional indexing of the optimal mix.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(climate_mitigation_legitimacy__portfolio_pragmatism_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(clim_tr_t0, climate_mitigation_legitimacy__portfolio_pragmatism_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(clim_tr_t6, climate_mitigation_legitimacy__portfolio_pragmatism_reading, theater_ratio, 6, 0.25).
narrative_ontology:measurement(clim_tr_t12, climate_mitigation_legitimacy__portfolio_pragmatism_reading, theater_ratio, 12, 0.3).
narrative_ontology:measurement(clim_tr_t18, climate_mitigation_legitimacy__portfolio_pragmatism_reading, theater_ratio, 18, 0.35).
narrative_ontology:measurement(clim_tr_t24, climate_mitigation_legitimacy__portfolio_pragmatism_reading, theater_ratio, 24, 0.39).
narrative_ontology:measurement(clim_tr_t30, climate_mitigation_legitimacy__portfolio_pragmatism_reading, theater_ratio, 30, 0.42).

% Extraction over time
narrative_ontology:measurement(clim_be_t0, climate_mitigation_legitimacy__portfolio_pragmatism_reading, base_extractiveness, 0, 0.4).
narrative_ontology:measurement(clim_be_t6, climate_mitigation_legitimacy__portfolio_pragmatism_reading, base_extractiveness, 6, 0.45).
narrative_ontology:measurement(clim_be_t12, climate_mitigation_legitimacy__portfolio_pragmatism_reading, base_extractiveness, 12, 0.49).
narrative_ontology:measurement(clim_be_t18, climate_mitigation_legitimacy__portfolio_pragmatism_reading, base_extractiveness, 18, 0.53).
narrative_ontology:measurement(clim_be_t24, climate_mitigation_legitimacy__portfolio_pragmatism_reading, base_extractiveness, 24, 0.56).
narrative_ontology:measurement(clim_be_t30, climate_mitigation_legitimacy__portfolio_pragmatism_reading, base_extractiveness, 30, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(clim_su_t0, climate_mitigation_legitimacy__portfolio_pragmatism_reading, suppression_requirement, 0, 0.34).
narrative_ontology:measurement(clim_su_t6, climate_mitigation_legitimacy__portfolio_pragmatism_reading, suppression_requirement, 6, 0.39).
narrative_ontology:measurement(clim_su_t12, climate_mitigation_legitimacy__portfolio_pragmatism_reading, suppression_requirement, 12, 0.44).
narrative_ontology:measurement(clim_su_t18, climate_mitigation_legitimacy__portfolio_pragmatism_reading, suppression_requirement, 18, 0.48).
narrative_ontology:measurement(clim_su_t24, climate_mitigation_legitimacy__portfolio_pragmatism_reading, suppression_requirement, 24, 0.52).
narrative_ontology:measurement(clim_su_t30, climate_mitigation_legitimacy__portfolio_pragmatism_reading, suppression_requirement, 30, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(climate_mitigation_legitimacy__portfolio_pragmatism_reading, resource_allocation).
narrative_ontology:affects_constraint(climate_mitigation_legitimacy__portfolio_pragmatism_reading, baseload_necessity_reading).
narrative_ontology:affects_constraint(climate_mitigation_legitimacy__portfolio_pragmatism_reading, renewable_primacy_reading).
narrative_ontology:affects_constraint(climate_mitigation_legitimacy__portfolio_pragmatism_reading, degrowth_sufficiency_reading).

% DUAL FORMULATION NOTE:
% The climate_mitigation_legitimacy kernel decomposes into four reading-constraints that share a referent but not an epsilon: baseload necessity, renewable primacy, degrowth sufficiency, and portfolio pragmatism. Each is authored as a separate constraint with its own beneficiary/victim structure; the family links are declared in network.affects_constraints. They must not be averaged into one story.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(climate_mitigation_legitimacy__portfolio_pragmatism_reading, institutional, 0.35).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

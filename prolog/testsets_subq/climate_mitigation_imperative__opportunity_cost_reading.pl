% ============================================================================
% CONSTRAINT STORY: climate_mitigation_imperative__opportunity_cost_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_climate_mitigation_imperative__opportunity_cost_reading, []).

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
    narrative_ontology:constraint_stakeholder/7,
    narrative_ontology:stakeholder_secondary_role/3,
    narrative_ontology:disappearance_verdict/2,
    narrative_ontology:founding_problem_status/2,
    narrative_ontology:stakeholder_gain_flow/2,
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
 *   constraint_id: climate_mitigation_imperative__opportunity_cost_reading
 *   human_readable: Climate Mitigation Urgency Ranking (Carbon per Dollar-Year)
 *   domain: energy/climate/technology_governance
 *
 * SUMMARY:
 *   This constraint is the opportunity-cost reading of the
 *   climate_mitigation_imperative kernel. The standing arrangement under
 *   contest is the urgency-driven allocation of mitigation capital,
 *   permitting capacity, and political attention across low-carbon
 *   technologies; this reading holds that the correct ranking is carbon
 *   abated per dollar-year, under which nuclear's capital intensity and
 *   construction timeline make it net-harmful relative to faster modular
 *   alternatives. The reading does not deny the imperative (all three
 *   readings hold it) - it disputes the decision criterion. Its epsilon is
 *   assessed over the standing arrangement as this reading sees it: the
 *   arrangement has a genuine coordination core (a shared
 *   cumulative-emissions budget must be allocated somehow) and an asymmetric
 *   transfer (capital, grid access, and legitimacy move toward fast-deploying
 *   modular developers and away from capital-intensive ones and the
 *   communities attached to them). Sibling readings share the arrangement but
 *   author different epsilon: portfolio_optimization_reading sees nuclear as
 *   a necessary component serving reliability (a lower extraction reading
 *   from the nuclear seat), while systems_transition_reading reads the same
 *   flows through who controls the system rather than through speed. The
 *   three are linked via network.affects_constraints rather than merged, per
 *   the epsilon-invariance principle.
 *
 * KEY AGENTS:
 *   - climate_policy_authorities: agenda setter (institutional/constrained) - administers the ranking that allocates mitigation support
 *   - solar_wind_developers: primary beneficiary (organized/mobile) - capital, offtake, and grid access flow toward them under the ranking
 *   - nuclear_plant_developers: primary target (powerful/trapped) - capital-intensive, site- and license-bound, repriced as too slow
 *   - nuclear_host_communities: target (powerless/constrained) - local economy tied to a deprioritized technology, no exit
 *   - grid_and_storage_operators: beneficiary (organized/mobile) - complementary to fast modular build-out
 *   - climate_exposed_publics: beneficiary (powerless/trapped) - gain from faster abatement if the reading is right, bear the risk if it is wrong
 *   - grid_reliability_engineers: excluded (moderate/constrained) - need firm capacity, not seated in the ranking conversation
 *   - energy_system_economists: analytical observer (analytical/analytical) - supply the ranking's inputs, contest it from outside
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(climate_mitigation_imperative__opportunity_cost_reading, 0.55).
domain_priors:suppression_score(climate_mitigation_imperative__opportunity_cost_reading, 0.45).
domain_priors:theater_ratio(climate_mitigation_imperative__opportunity_cost_reading, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(climate_mitigation_imperative__opportunity_cost_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(climate_mitigation_imperative__opportunity_cost_reading, suppression_requirement, 0.45).
narrative_ontology:constraint_metric(climate_mitigation_imperative__opportunity_cost_reading, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(climate_mitigation_imperative__opportunity_cost_reading, accessibility_collapse, 0.65).
narrative_ontology:constraint_metric(climate_mitigation_imperative__opportunity_cost_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(climate_mitigation_imperative__opportunity_cost_reading, tangled_rope).
narrative_ontology:human_readable(climate_mitigation_imperative__opportunity_cost_reading, "Climate Mitigation Urgency Ranking (Carbon per Dollar-Year)").
narrative_ontology:topic_domain(climate_mitigation_imperative__opportunity_cost_reading, "energy/climate/technology_governance").

domain_priors:requires_active_enforcement(climate_mitigation_imperative__opportunity_cost_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(climate_mitigation_imperative__opportunity_cost_reading, '3c956cf0-8e04-4b97-a61c-0e698516e665').
narrative_ontology:cs_kernel_codification('3c956cf0-8e04-4b97-a61c-0e698516e665', distributed).
narrative_ontology:cs_authority_grounding('3c956cf0-8e04-4b97-a61c-0e698516e665', distributed).
narrative_ontology:cs_reading_relation('3c956cf0-8e04-4b97-a61c-0e698516e665', climate_mitigation_imperative__portfolio_optimization_reading, coexists_with).
narrative_ontology:cs_reading_relation('3c956cf0-8e04-4b97-a61c-0e698516e665', climate_mitigation_imperative__systems_transition_reading, influences).
narrative_ontology:cs_axiom('3c956cf0-8e04-4b97-a61c-0e698516e665', foundational, marginal_abatement_speed_dominates).
narrative_ontology:cs_axiom_status(marginal_abatement_speed_dominates, holdable).
narrative_ontology:cs_axiom_grounding('3c956cf0-8e04-4b97-a61c-0e698516e665', marginal_abatement_speed_dominates, empirically_contingent).
narrative_ontology:cs_axiom('3c956cf0-8e04-4b97-a61c-0e698516e665', foundational, nuclear_capital_intensity_is_net_harmful_under_urgency).
narrative_ontology:cs_axiom_status(nuclear_capital_intensity_is_net_harmful_under_urgency, holdable).
narrative_ontology:cs_axiom_grounding('3c956cf0-8e04-4b97-a61c-0e698516e665', nuclear_capital_intensity_is_net_harmful_under_urgency, instrumental).
narrative_ontology:cs_axiom('3c956cf0-8e04-4b97-a61c-0e698516e665', secondary, modular_learning_rates_favor_renewables).
narrative_ontology:cs_axiom_status(modular_learning_rates_favor_renewables, holdable).
narrative_ontology:cs_axiom_grounding('3c956cf0-8e04-4b97-a61c-0e698516e665', modular_learning_rates_favor_renewables, empirically_contingent).
narrative_ontology:cs_reference_frame('3c956cf0-8e04-4b97-a61c-0e698516e665', carbon_per_dollar_year_priority).
narrative_ontology:cs_drift_state('3c956cf0-8e04-4b97-a61c-0e698516e665', contemporary_demand_growth_era, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('3c956cf0-8e04-4b97-a61c-0e698516e665', '').
narrative_ontology:cs_kernel_id(climate_mitigation_imperative__opportunity_cost_reading, climate_mitigation_imperative).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(climate_mitigation_imperative__opportunity_cost_reading, solar_wind_developers).
narrative_ontology:constraint_beneficiary(climate_mitigation_imperative__opportunity_cost_reading, grid_and_storage_operators).
narrative_ontology:constraint_beneficiary(climate_mitigation_imperative__opportunity_cost_reading, climate_exposed_publics).
narrative_ontology:constraint_victim(climate_mitigation_imperative__opportunity_cost_reading, nuclear_plant_developers).
narrative_ontology:constraint_victim(climate_mitigation_imperative__opportunity_cost_reading, nuclear_host_communities).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(climate_mitigation_imperative__opportunity_cost_reading, nuclear_host_communities).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administer the ranking that decides which technologies receive tax credits, auction slots, interconnection priority, and loan guarantees. Work under statutory net-zero deadlines and an emissions budget they cannot observe directly, relying on modeled marginal abatement curves. Bound by legislation, litigation, and coalition politics; they can change the ranking rule, but only at a political price.
narrative_ontology:constraint_stakeholder(climate_mitigation_imperative__opportunity_cost_reading, climate_policy_authorities, agenda_setter,
    institutional, generational, constrained, national).

% Build the fastest-deploying modular capacity, so a ranking denominated in dollars per ton-year abated channels capital, offtake contracts, and grid access toward them. Highly mobile across jurisdictions: a project pipeline can be moved to whichever regime prices speed highest. They collect the transfer the ranking generates.
narrative_ontology:constraint_stakeholder(climate_mitigation_imperative__opportunity_cost_reading, solar_wind_developers, beneficiary,
    organized, biographical, mobile, global).

% Operate the complementary assets that make fast modular build-out usable: interconnection, firming, storage duration, and dispatch. Benefit when the ranking favors speed, because their services are the bottleneck speed requires. Capital is redeployable across markets even though the physical assets are sited.
narrative_ontology:constraint_stakeholder(climate_mitigation_imperative__opportunity_cost_reading, grid_and_storage_operators, beneficiary,
    organized, biographical, mobile, national).

% Carry capital intensity, multi-year licensing, and construction risk on assets that cannot be relocated or repurposed. Their cost of capital rises when the ranking treats delay as a cost, and their sunk sites and specialized workforce are not transferable to another business. They already collect support in some jurisdictions, so their position is mixed: repriced as slow while still holding political weight and an existing operating fleet.
narrative_ontology:constraint_stakeholder(climate_mitigation_imperative__opportunity_cost_reading, nuclear_plant_developers, payer,
    powerful, generational, trapped, national).

% Depend on plant payroll, the local tax base, and a specialized supply chain. They do not set the ranking and cannot move. They would gain from continued operation and new builds and lose from deprioritization, while also carrying long-lived waste storage and accident-risk exposure that the technology leaves behind in place.
narrative_ontology:constraint_stakeholder(climate_mitigation_imperative__opportunity_cost_reading, nuclear_host_communities, payer,
    powerless, generational, constrained, local).
narrative_ontology:stakeholder_secondary_role(climate_mitigation_imperative__opportunity_cost_reading, nuclear_host_communities, beneficiary).

% Bear the consequences of cumulative emissions: heat, flooding, crop failure, displacement. Cannot exit the climate system and have no seat at the ranking decision. If the ranking abates faster they gain; if it misallocates they pay the difference in warming they did not choose.
narrative_ontology:constraint_stakeholder(climate_mitigation_imperative__opportunity_cost_reading, climate_exposed_publics, beneficiary,
    powerless, generational, trapped, global).

% Responsible for keeping the lights on at high shares of variable generation, which requires firm dispatchable capacity, inertia, and transmission. Not seated in the allocation ranking, which is denominated in carbon per dollar-year and does not price loss-of-load events. Would argue for a multi-criterion rule if consulted, and are consulted only after a shortfall.
narrative_ontology:constraint_stakeholder(climate_mitigation_imperative__opportunity_cost_reading, grid_reliability_engineers, excluded,
    moderate, immediate, constrained, regional).

% Model levelized cost, system value, and marginal abatement curves for all of the above. Can see the full structure but neither collect the transfer nor bear the delay; their models supply the ranking's inputs and are contested by each side of the kernel.
narrative_ontology:constraint_stakeholder(climate_mitigation_imperative__opportunity_cost_reading, energy_system_economists, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(climate_mitigation_imperative__opportunity_cost_reading, solar_wind_developers).
narrative_ontology:fixing_cost_class(climate_mitigation_imperative__opportunity_cost_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Allocates a finite pool of mitigation capital, permitting capacity, interconnection, and political attention across competing low-carbon options against a shared cumulative-emissions budget, giving thousands of independent investment decisions a common ordering so effort is not duplicated or dead-ended in slow, capital-heavy paths.
% TRANSFER_FUNCTION: Moves tax credits, auction revenue, offtake contracts, grid access, and legitimacy from capital-intensive slow-to-deploy technologies and the ratepayers and communities attached to them, toward fast-deploying modular ones, denominated in dollars per ton-year abated.
% ABSENT_VOICES: Firm-capacity and reliability engineers, nuclear host communities, and future high-demand grid users are outside the ranking conversation. They would argue that carbon-per-dollar-year omits dispatchable value, local economic dependence, and demand growth. The reliability engineers are seated here as excluded; the host communities are seated as payers but hold no ranking authority.
% DISAPPEARANCE_RATIONALE: If the urgency ranking vanished overnight, capital would re-equilibrate toward whatever holds political weight: nuclear and firm low-carbon assets would regain access to finance, interconnection queues would be repriced, and the near-term modular build-out would slow while long-lived construction resumed. The physical emissions constraint would not vanish; only the allocation logic would.
% FOUNDING_PROBLEM: Energy transitions take decades while warming is driven by the cumulative stock of emissions; policymakers needed a way to compare options that differ in capital intensity, build time, and reliability value on one scale so that limited public support would abate the most carbon soonest.
% FOUNDING_PROBLEM_CORROBORATION: Physical climate assessment corroborates the urgency problem from outside the beneficiary set: cumulative emissions determine peak warming regardless of who builds what. But the narrower claim that carbon-per-dollar-year is the right operational metric is attested mainly by the renewables and modeling communities that gain from it; no independent seat corroborates that nuclear is net-harmful as a general matter, and developers with observed construction data, plus reliability engineers, contest it.
narrative_ontology:disappearance_verdict(climate_mitigation_imperative__opportunity_cost_reading, world_rearranges).
narrative_ontology:founding_problem_status(climate_mitigation_imperative__opportunity_cost_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(climate_mitigation_imperative__opportunity_cost_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(climate_mitigation_imperative__opportunity_cost_reading, 'none', 1).
narrative_ontology:epsilon_provenance(climate_mitigation_imperative__opportunity_cost_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(climate_mitigation_imperative__opportunity_cost_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(climate_mitigation_imperative__opportunity_cost_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(climate_mitigation_imperative__opportunity_cost_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Claimed type is tangled_rope: the urgency ranking solves a real allocation problem (finite subsidy, interconnection capacity, and political attention against a cumulative-emissions budget) while simultaneously transferring value asymmetrically. The claim is authored independently of the metrics. Extractiveness 0.55: the transfer is real but bounded - the ranking mostly redirects flows rather than confiscating existing assets, and the coordination core is genuine. Suppression 0.45: no one is jailed for building a reactor, but interconnection queues, permitting, state-aid rules, and procurement terms make the ranking hard for governed parties to opt out of. Theater 0.40: a substantial share of the discourse (net-zero pledges, technology-neutrality claims) is performative relative to the actual dollar allocation. Accessibility collapse 0.65: once the cumulative-emissions frame is accepted, do-nothing alternatives collapse almost completely, while the choice among technologies stays open - which is precisely why the kernel is contested. Resistance 0.55, mounted by nuclear advocates, host communities, reliability engineers, and ratepayer groups. Temporal series run on one shared grid (0, 6, 12, 18, 24, 30): base_extractiveness rises 0.38 to 0.55 as the ranking hardened into administered rules; theater rises 0.22 to 0.40 as pledges outran allocation; suppression requirement rises 0.30 to 0.45 as interconnection and permitting administration thickened. Receipt surface: gain_flow names solar_wind_developers because the transfer's receipt is most concentrated there; fixing_cost is prohibitive because removing the ranking requires repudiating a cumulative-emissions argument that no seated actor can bear the cost of being wrong about.
 *
 * PERSPECTIVAL GAP:
 *   From the agenda-setter seat the arrangement looks like disciplined triage under a hard deadline: a public-good allocation problem with an evidence-based ranking, in which the nuclear seat looks like an incumbent asking for a slower, costlier path. From the nuclear developer seat the same structure looks like a ratchet: once speed is the criterion, the criterion is set by whoever is already fast, the disfavored option's cost of capital rises because it is disfavored, and the ranking then confirms itself. The host-community seat sees neither framing - it experiences the plant as the local economy and the ranking as a distant decision with no local exit. The engine computes these per-seat divergences from the structural data; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are solar_wind_developers, grid_and_storage_operators, and climate_exposed_publics. The first two are organized and mobile, so they sit near the beneficiary end (low d). Climate-exposed publics are powerless and trapped but collect the abatement benefit, so they sit beneficiary-side with less damping. Victims are nuclear_plant_developers and nuclear_host_communities. The developers are powerful yet trapped (sunk sites, licenses, workforce), so they sit near the target end despite their power; the host communities are powerless, local, and constrained, so they sit at the full-target end. Grid reliability engineers are excluded rather than seated - no role in the ranking, constrained exit - so their directionality is ambiguous and best treated as symmetric. The policy authorities administer without collecting, so their d comes from the fallback rather than from beneficiary or victim declarations.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification guards against two mislabels. First, treating the urgency ranking as pure coordination (rope): if the ranking is administered by parties who gain from it and its metric omits unpriced values (firm capacity, local dependence, demand growth), the coordination story is doing extractive work, and the tangled_rope reading preserves both the genuine commons function and the asymmetric transfer. Second, treating it as pure extraction (snare): the cumulative-emissions problem is real and independent of who profits from it, so some allocation arrangement would still be needed with a different beneficiary set. The contested question is whether the ranking's mandate (abate fastest) is still served by its present operation or has atrophied into a coalition-serving metric; the R5 founding-problem interview and the firm-capacity omega carry that question rather than resolving it.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This constraint is one reading of the climate_mitigation_imperative kernel - where exactly do the sibling readings disagree with it?',
    'Compare the three readings'' decision criteria: this reading ranks by carbon abated per dollar-year; portfolio_optimization_reading ranks by aggregate system cost and reliability; systems_transition_reading ranks by who controls the energy system. Compare what each holds fixed (the imperative) against what each varies (the criterion).',
    'If the disagreement is only about the ranking criterion, the readings are commensurable and could be combined into a multi-criterion rule. If they disagree about what counts as mitigation at all, they are structurally distinct constraints rather than variants.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Locates the kernel disagreement: the decision criterion, not the imperative itself.').

omega_variable(
    nuclear_timeline_learning_curve,
    'Is nuclear''s capital intensity and construction timeline intrinsic to the technology, or an artifact of a particular regulatory and supply-chain regime?',
    'Compare median construction durations and overnight costs across jurisdictions with standardized designs against first-of-a-kind Western builds, and track factory-produced small modular reactor costs as they materialize.',
    'If the timeline is regime-dependent rather than intrinsic, this reading''s central empirical premise weakens substantially and the effective extraction it attributes to the nuclear seat would be overstated.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(nuclear_timeline_learning_curve, empirical, 'Whether nuclear''s slowness is intrinsic or institutional.').

omega_variable(
    firm_capacity_value_omitted,
    'Does carbon-per-dollar-year systematically omit the system value of firm dispatchable capacity, long-duration storage, and transmission savings?',
    'Capacity-adequacy modeling at high renewable shares with storage and transmission costs internalized; compare the marginal value of firm capacity across regions with different resource quality.',
    'If the omitted value is large, the metric overstates nuclear''s disadvantage and part of the measured extraction from the nuclear seat is an accounting artifact rather than a real transfer.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(firm_capacity_value_omitted, empirical, 'Whether the ranking metric undervalues firm capacity.').

omega_variable(
    capital_diversion_counterfactual,
    'When nuclear capital is deprioritized, does the released capital actually flow to faster low-carbon deployment, or to fossil incumbents, grid upgrades, or shareholder returns?',
    'Trace realized capital flows after nuclear cancellations into subsequent generation additions, and compare against the counterfactual mix.',
    'If diverted capital does not reach faster alternatives, the opportunity-cost argument loses its transfer mechanism and the arrangement becomes closer to extraction without a coordination payoff - shifting the classification toward the snare side.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(capital_diversion_counterfactual, empirical, 'Whether the opportunity-cost transfer actually happens.').

omega_variable(
    host_community_standing,
    'Are nuclear host communities victims of the urgency ranking (stranded local economy) or beneficiaries (jobs, tax base, grid stability)?',
    'Local economic and fiscal accounting across host communities under continued versus deprioritized operation, plus community self-assessment.',
    'Determines whether the host-community seat''s role is payer or beneficiary, shifting the directionality of a powerless seat and therefore the engine''s per-seat classification.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(host_community_standing, preference, 'Whether host communities bear or collect under the ranking.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(climate_mitigation_imperative__opportunity_cost_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(climate_mitigation_oppcost_tr_t0, climate_mitigation_imperative__opportunity_cost_reading, theater_ratio, 0, 0.22).
narrative_ontology:measurement(climate_mitigation_oppcost_tr_t6, climate_mitigation_imperative__opportunity_cost_reading, theater_ratio, 6, 0.26).
narrative_ontology:measurement(climate_mitigation_oppcost_tr_t12, climate_mitigation_imperative__opportunity_cost_reading, theater_ratio, 12, 0.3).
narrative_ontology:measurement(climate_mitigation_oppcost_tr_t18, climate_mitigation_imperative__opportunity_cost_reading, theater_ratio, 18, 0.34).
narrative_ontology:measurement(climate_mitigation_oppcost_tr_t24, climate_mitigation_imperative__opportunity_cost_reading, theater_ratio, 24, 0.37).
narrative_ontology:measurement(climate_mitigation_oppcost_tr_t30, climate_mitigation_imperative__opportunity_cost_reading, theater_ratio, 30, 0.4).

% Extraction over time
narrative_ontology:measurement(climate_mitigation_oppcost_be_t0, climate_mitigation_imperative__opportunity_cost_reading, base_extractiveness, 0, 0.38).
narrative_ontology:measurement(climate_mitigation_oppcost_be_t6, climate_mitigation_imperative__opportunity_cost_reading, base_extractiveness, 6, 0.43).
narrative_ontology:measurement(climate_mitigation_oppcost_be_t12, climate_mitigation_imperative__opportunity_cost_reading, base_extractiveness, 12, 0.47).
narrative_ontology:measurement(climate_mitigation_oppcost_be_t18, climate_mitigation_imperative__opportunity_cost_reading, base_extractiveness, 18, 0.5).
narrative_ontology:measurement(climate_mitigation_oppcost_be_t24, climate_mitigation_imperative__opportunity_cost_reading, base_extractiveness, 24, 0.53).
narrative_ontology:measurement(climate_mitigation_oppcost_be_t30, climate_mitigation_imperative__opportunity_cost_reading, base_extractiveness, 30, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(climate_mitigation_oppcost_su_t0, climate_mitigation_imperative__opportunity_cost_reading, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(climate_mitigation_oppcost_su_t6, climate_mitigation_imperative__opportunity_cost_reading, suppression_requirement, 6, 0.33).
narrative_ontology:measurement(climate_mitigation_oppcost_su_t12, climate_mitigation_imperative__opportunity_cost_reading, suppression_requirement, 12, 0.36).
narrative_ontology:measurement(climate_mitigation_oppcost_su_t18, climate_mitigation_imperative__opportunity_cost_reading, suppression_requirement, 18, 0.39).
narrative_ontology:measurement(climate_mitigation_oppcost_su_t24, climate_mitigation_imperative__opportunity_cost_reading, suppression_requirement, 24, 0.42).
narrative_ontology:measurement(climate_mitigation_oppcost_su_t30, climate_mitigation_imperative__opportunity_cost_reading, suppression_requirement, 30, 0.45).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(climate_mitigation_imperative__opportunity_cost_reading, resource_allocation).
narrative_ontology:affects_constraint(climate_mitigation_imperative__opportunity_cost_reading, climate_mitigation_imperative__portfolio_optimization_reading).
narrative_ontology:affects_constraint(climate_mitigation_imperative__opportunity_cost_reading, climate_mitigation_imperative__systems_transition_reading).

% DUAL FORMULATION NOTE:
% The climate_mitigation_imperative kernel decomposes into three readings that share the imperative but differ on the decision criterion: opportunity_cost_reading (carbon per dollar-year; nuclear net-harmful), portfolio_optimization_reading (aggregate system cost and reliability; nuclear necessary), systems_transition_reading (democratic control and decentralization; nuclear centralizing). Each reading authors its own epsilon over the same standing arrangement; the stories are linked, not merged.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

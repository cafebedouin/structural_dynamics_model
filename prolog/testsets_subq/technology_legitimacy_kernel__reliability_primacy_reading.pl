% ============================================================================
% CONSTRAINT STORY: technology_legitimacy_kernel__reliability_primacy_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_technology_legitimacy_kernel__reliability_primacy_reading, []).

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
 *   constraint_id: technology_legitimacy_kernel__reliability_primacy_reading
 *   human_readable: Dispatchable Baseload Legitimacy Criterion for Climate Mitigation Technologies (Reliability-Primacy Reading)
 *   domain: energy_policy/climate_mitigation/technology_governance
 *
 * SUMMARY:
 *   The reliability-primacy reading holds that a technology counts as climate
 *   mitigation only if it delivers dispatchable, baseload-capable generation.
 *   The abstract biconditional is administered in practice through capacity
 *   accreditation formulas, interconnection standards, and dispatch rules, so
 *   it becomes a set of institutional gates deciding which resources count as
 *   firm. The reading has a real object: an alternating-current grid must
 *   balance supply and demand instantaneously, and adequacy matters most in
 *   extreme weather. It also distributes: high-capacity-factor baseload
 *   owners collect the reliability premium, variable-output developers must
 *   buy firming in order to qualify, ratepayers pay capacity charges, and
 *   residents near peaking plants bear the local air-quality burden. The
 *   interval spans the capacity-market era in which accreditation rules
 *   hardened after successive adequacy scares, so extraction and enforcement
 *   capacity both rise together.
 *
 * KEY AGENTS:
 *   - - grid_reliability_authorities: agenda setter (institutional/constrained) â administers accreditation and dispatch rules under a statutory adequacy duty
 *   - - nuclear_operators: primary beneficiary (powerful/constrained) â high capacity factor, collects the baseload premium
 *   - - gas_peaking_operators: beneficiary (powerful/constrained) â cleared on firm capacity, runs few hours
 *   - - incumbent_baseload_utilities: beneficiary (institutional/constrained) â regulated return on adequacy capital
 *   - - ratepayers: primary target (powerless/constrained) â pay capacity and firming charges
 *   - - intermittent_renewable_developers: target (powerful/constrained) â must buy firming to qualify
 *   - - storage_developers: dual seat (moderate/constrained) â sells the firming, bears duration risk
 *   - - environmental_justice_communities: target (powerless/trapped) â local health burden from peaking plants
 *   - - distributed_flexibility_aggregators: excluded (organized/constrained) â provides dispatchable service that is not credited as generation
 *   - - energy_system_economists: analytical observer (analytical/analytical) â produces the loss-of-load estimates
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(technology_legitimacy_kernel__reliability_primacy_reading, 0.62).
domain_priors:suppression_score(technology_legitimacy_kernel__reliability_primacy_reading, 0.68).
domain_priors:theater_ratio(technology_legitimacy_kernel__reliability_primacy_reading, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(technology_legitimacy_kernel__reliability_primacy_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(technology_legitimacy_kernel__reliability_primacy_reading, suppression_requirement, 0.68).
narrative_ontology:constraint_metric(technology_legitimacy_kernel__reliability_primacy_reading, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(technology_legitimacy_kernel__reliability_primacy_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(technology_legitimacy_kernel__reliability_primacy_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(technology_legitimacy_kernel__reliability_primacy_reading, tangled_rope).
narrative_ontology:human_readable(technology_legitimacy_kernel__reliability_primacy_reading, "Dispatchable Baseload Legitimacy Criterion for Climate Mitigation Technologies (Reliability-Primacy Reading)").
narrative_ontology:topic_domain(technology_legitimacy_kernel__reliability_primacy_reading, "energy_policy/climate_mitigation/technology_governance").

domain_priors:requires_active_enforcement(technology_legitimacy_kernel__reliability_primacy_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(technology_legitimacy_kernel__reliability_primacy_reading, '630851ae-1ba8-4b52-841c-e39fe6ee75eb').
narrative_ontology:cs_kernel_codification('630851ae-1ba8-4b52-841c-e39fe6ee75eb', formalized).
narrative_ontology:cs_authority_grounding('630851ae-1ba8-4b52-841c-e39fe6ee75eb', expertise).
narrative_ontology:cs_interpretation_layer_present('630851ae-1ba8-4b52-841c-e39fe6ee75eb').
narrative_ontology:cs_reading_relation('630851ae-1ba8-4b52-841c-e39fe6ee75eb', technology_legitimacy_kernel__velocity_primacy_reading, influences).
narrative_ontology:cs_reading_relation('630851ae-1ba8-4b52-841c-e39fe6ee75eb', technology_legitimacy_kernel__precautionary_reading, coexists_with).
narrative_ontology:cs_axiom('630851ae-1ba8-4b52-841c-e39fe6ee75eb', foundational, firm_dispatchable_capacity_is_a_precondition_of_mitigation_legitimacy).
narrative_ontology:cs_axiom_status(firm_dispatchable_capacity_is_a_precondition_of_mitigation_legitimacy, holdable).
narrative_ontology:cs_axiom_grounding('630851ae-1ba8-4b52-841c-e39fe6ee75eb', firm_dispatchable_capacity_is_a_precondition_of_mitigation_legitimacy, empirically_contingent).
narrative_ontology:cs_axiom('630851ae-1ba8-4b52-841c-e39fe6ee75eb', secondary, intermittency_costs_are_attributed_to_the_intermittent_generator).
narrative_ontology:cs_axiom_status(intermittency_costs_are_attributed_to_the_intermittent_generator, holdable).
narrative_ontology:cs_axiom_grounding('630851ae-1ba8-4b52-841c-e39fe6ee75eb', intermittency_costs_are_attributed_to_the_intermittent_generator, instrumental).
narrative_ontology:cs_reference_frame('630851ae-1ba8-4b52-841c-e39fe6ee75eb', dispatchable_capacity_adequacy_frame).
narrative_ontology:cs_drift_state('630851ae-1ba8-4b52-841c-e39fe6ee75eb', post_inverter_based_resource_penetration, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('630851ae-1ba8-4b52-841c-e39fe6ee75eb', '').
narrative_ontology:cs_kernel_id(technology_legitimacy_kernel__reliability_primacy_reading, technology_legitimacy_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(technology_legitimacy_kernel__reliability_primacy_reading, nuclear_operators).
narrative_ontology:constraint_beneficiary(technology_legitimacy_kernel__reliability_primacy_reading, gas_peaking_operators).
narrative_ontology:constraint_beneficiary(technology_legitimacy_kernel__reliability_primacy_reading, incumbent_baseload_utilities).
narrative_ontology:constraint_victim(technology_legitimacy_kernel__reliability_primacy_reading, ratepayers).
narrative_ontology:constraint_victim(technology_legitimacy_kernel__reliability_primacy_reading, intermittent_renewable_developers).
narrative_ontology:constraint_victim(technology_legitimacy_kernel__reliability_primacy_reading, environmental_justice_communities).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(technology_legitimacy_kernel__reliability_primacy_reading, storage_developers).
narrative_ontology:constraint_victim(technology_legitimacy_kernel__reliability_primacy_reading, storage_developers).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Write and administer the capacity accreditation formulas, dispatch standards, and interconnection requirements that decide which resources count as firm. They hold a statutory adequacy duty: they carry outage risk if the mix fails in extreme weather and political cost if they over-procure. They own no generation themselves and cannot exit the balancing obligation, but their technical committees are populated by the companies their rules accredit.
narrative_ontology:constraint_stakeholder(technology_legitimacy_kernel__reliability_primacy_reading, grid_reliability_authorities, agenda_setter,
    institutional, generational, constrained, national).

% Run high-capacity-factor baseload units that can be dispatched at will. The baseload-capable language accredits their capacity near nameplate, supports zero-carbon baseload credits and capacity payments, and makes them the reference technology for what counts as legitimate mitigation. They carry large sunk capital costs and long licensing timelines, and they collect the reliability premium that the criterion defines.
narrative_ontology:constraint_stakeholder(technology_legitimacy_kernel__reliability_primacy_reading, nuclear_operators, beneficiary,
    powerful, generational, constrained, national).

% Operate fast-start combustion turbines that clear capacity auctions on accredited firm capacity and run few hours per year. They capture reliability-must-offer and capacity payments while their fuel cost and emissions are passed to ratepayers and their air-quality burden falls on nearby residents. Their assets are short-lived and their siting options are real, but their revenue depends on the accreditation rule.
narrative_ontology:constraint_stakeholder(technology_legitimacy_kernel__reliability_primacy_reading, gas_peaking_operators, beneficiary,
    powerful, biographical, constrained, regional).

% Own large dispatchable fleets and hold working-group seats where firmness is defined. Regulated cost-of-service treatment lets reliability-driven capital investment enter the rate base with an assured return, so adequacy spending grows both their asset stock and their revenue. They cannot leave the obligation to serve but they shape the standard that prices it.
narrative_ontology:constraint_stakeholder(technology_legitimacy_kernel__reliability_primacy_reading, incumbent_baseload_utilities, beneficiary,
    institutional, generational, constrained, national).

% Pay capacity charges, transmission upgrades, and firming costs through their monthly bills and receive reliable service in exchange. They cannot choose their supplier or the adequacy standard, and they hold no voting seat in the accreditation proceedings. The charge is regressive in incidence: a fixed per-kilowatt cost is a larger share of a small household budget.
narrative_ontology:constraint_stakeholder(technology_legitimacy_kernel__reliability_primacy_reading, ratepayers, payer,
    powerless, biographical, constrained, regional).

% Build solar and wind plants whose output varies with weather. To qualify they must procure storage or firming contracts, fund network upgrades, and accept capacity accreditation discounted to their effective load-carrying capability. They have capital and legal resources and can invest in other jurisdictions, but they cannot route around the standard within the market they are selling into.
narrative_ontology:constraint_stakeholder(technology_legitimacy_kernel__reliability_primacy_reading, intermittent_renewable_developers, payer,
    powerful, biographical, constrained, global).

% Sell the firming that variable-output generators must buy in order to qualify. The requirement creates their market while the duration and availability rules determine whether their product is credited at all; four-hour assets were credited generously and then discounted as longer durations became standard. They bear technology, supply-chain, and financing risk.
narrative_ontology:constraint_stakeholder(technology_legitimacy_kernel__reliability_primacy_reading, storage_developers, payer,
    moderate, biographical, constrained, regional).
narrative_ontology:stakeholder_secondary_role(technology_legitimacy_kernel__reliability_primacy_reading, storage_developers, beneficiary).

% Live adjacent to peaking plants and legacy baseload sites that reliability payments keep profitable. They bear respiratory and health costs, hold no formal seat in the proceedings, and cannot relocate the burden from where it was sited. Their costs are local and bodily while the benefits they receive are the same reliability every customer receives.
narrative_ontology:constraint_stakeholder(technology_legitimacy_kernel__reliability_primacy_reading, environmental_justice_communities, payer,
    powerless, generational, trapped, local).

% Bundle demand response, behind-the-meter batteries, and controllable loads that can supply the same dispatchable service as generators. The criterion credits generation capacity, so they are admitted only through limited and often capped products. They would argue for technology-neutral adequacy accounting but are not seated where firmness is defined.
narrative_ontology:constraint_stakeholder(technology_legitimacy_kernel__reliability_primacy_reading, distributed_flexibility_aggregators, excluded,
    organized, biographical, constrained, regional).

% Model the marginal reliability value of alternative resource mixes and produce the loss-of-load estimates that feed accreditation formulas. They take no position in the auction and bear no cost from the outcome, but their estimates are the technical currency in which the criterion is defended or revised.
narrative_ontology:constraint_stakeholder(technology_legitimacy_kernel__reliability_primacy_reading, energy_system_economists, observer,
    analytical, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(technology_legitimacy_kernel__reliability_primacy_reading, nuclear_operators).
narrative_ontology:fixing_cost_class(technology_legitimacy_kernel__reliability_primacy_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Keeping supply and demand balanced instantaneously on an alternating-current grid: frequency, inertia, voltage support, and operating reserves must be available in real time, and something must be dispatchable when weather-driven output falls or demand peaks in extreme cold or heat. The criterion encodes that physical coordination requirement into a test of which technologies count as climate mitigation.
% TRANSFER_FUNCTION: Moves money and standing from electricity ratepayers and variable-output developers to firm-capacity owners: capacity payments, zero-carbon baseload credits, and interconnection upgrade costs flow one direction, while the legitimacy label itself, which determines who may claim to be mitigating climate change at all, flows the same way.
% ABSENT_VOICES: Distributed flexibility providers, whose dispatchable service is real but is not counted as generation, would argue that adequacy can be procured without baseload accreditation. Residents of peaker-adjacent communities would argue that the reliability cost is not evenly shared. Both are outside the proceedings: the technical committees that define firmness are populated by the accredited generators themselves.
% DISAPPEARANCE_RATIONALE: If the baseload-capable criterion vanished overnight, capacity accreditation would become technology-neutral, interconnection queues for solar-plus-storage would shorten, peaker retirements would accelerate, and adequacy would have to be procured through storage, demand response, reserves, or overbuilding. Reliability would not disappear; the question of who pays for it and who is paid for it would reorganize immediately, and the generator fleets whose revenue depends on firm-capacity credit would be repriced within a single auction cycle.
% FOUNDING_PROBLEM: A power system must match generation to load continuously. As variable renewables grew and large baseload plants retired, operators faced declining inertia, steeper evening ramps, and thin reserve margins at peak, and needed a rule for which resources could be counted on when the weather fails.
% FOUNDING_PROBLEM_CORROBORATION: System operators and reliability councils, which do not own the accredited generators, attest the adequacy problem from their own outage-risk data: declining inertia, tight winter reserve margins, and near-miss events in extreme weather. No independent body corroborates the stronger claim that baseload-capable generation specifically is required. Storage developers, demand-side aggregators, and energy economists outside the beneficiary set attest that dispatchability is being supplied without baseload, and the capacity-factor economics that favor nuclear are contested by flexibility advocates.
narrative_ontology:disappearance_verdict(technology_legitimacy_kernel__reliability_primacy_reading, world_rearranges).
narrative_ontology:founding_problem_status(technology_legitimacy_kernel__reliability_primacy_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(technology_legitimacy_kernel__reliability_primacy_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(technology_legitimacy_kernel__reliability_primacy_reading, 'none', 1).
narrative_ontology:epsilon_provenance(technology_legitimacy_kernel__reliability_primacy_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(technology_legitimacy_kernel__reliability_primacy_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(technology_legitimacy_kernel__reliability_primacy_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(technology_legitimacy_kernel__reliability_primacy_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Claim and metrics are authored independently. The claim is tangled_rope because the criterion genuinely solves an adequacy coordination problem and simultaneously transfers value along the same structure: the accreditation rule that keeps the lights on is the rule that pays firm-capacity owners and charges everyone else. Extractiveness ends at 0.62: the reliability premium is real but is decoupled from the marginal cost of the firmness actually delivered. Suppression is 0.68 because persistence depends on actively controlling interconnection queues and credit formulas rather than on participant preference. Theater is 0.40: the adequacy work is genuine, but the baseload-specific clause defends more than adequacy requires, and an increasing share of committee activity maintains the accreditation distinction rather than the reliability outcome. Accessibility collapse is 0.45 because alternatives (storage, demand response, overbuilding, imports) exist and are partially admitted, and resistance is 0.60 because the excluded and charged parties are actively litigating and reforming the formulas. All three temporal series are authored on one shared six-point grid so no metric is sampled on a finer grid than another.
 *
 * PERSPECTIVAL GAP:
 *   From the agenda-setter seat the criterion is an adequacy duty discharged with engineering judgment. From the baseload operator seat it is recognition of a physical service fairly compensated. From the ratepayer and peaker-adjacent seats the same structure is a charge with no negotiating position and a health burden sited by others. From the variable-output developer seat it is a qualification cost that transfers value to competitors. The engine computes these divergences from the structural data; the authored claim does not adjudicate among them.
 *
 * DIRECTIONALITY LOGIC:
 *   Nuclear operators, peaking operators, and baseload utilities are the structural beneficiaries: they collect capacity and baseload credit and they shape the definition that generates it, so d sits near the beneficiary end. Ratepayers and environmental justice communities are targets: they pay the charges and bear the local burden with constrained or trapped exit, so d sits near the target end. Intermittent developers are targets with real market power: they pay firming and upgrade costs but can redirect capital elsewhere, which pulls their d away from the extreme. Storage developers are genuinely dual: the rule creates their demand and discounts their product. Distributed flexibility aggregators are excluded rather than coordinated, so their exclusion is the enforcement object rather than a cost they pay.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem, adequacy, is live, so this is not a mandatrophy in the strict sense and the criterion should not be read as vestigial theater. What has drifted is the inference from adequacy to baseload: the original problem was firmness at peak, and the administered rule increasingly protects capacity-factor advantage rather than reserve margin. Claiming rope would launder that transfer by treating the coordination story as the whole story; claiming snare would erase the physical constraint that makes some firmness genuinely necessary. Tangled rope keeps both visible, and the omega on baseload versus dispatchable necessity marks exactly where the classification would move if the empirical question resolved.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This constraint is one reading of technology_legitimacy_kernel: does legitimacy attach to firm capacity (this reading), to deployment speed, or to bounded worst-case risk?',
    'Cross-reading comparison: generate the sibling readings as separate constraints and compare their beneficiary sets and extractiveness values over the same technology portfolio.',
    'Where the readings differ structurally is the capacity-adequacy criterion itself: nuclear enters the beneficiary set here, enters the victim set under the precautionary reading, and is largely irrelevant under the velocity reading. If the kernel is better described as a portfolio test combining criteria, this reading''s iff-formulation overstates its exclusivity.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Committer structure: where the three readings of the legitimacy kernel structurally disagree.').

omega_variable(
    baseload_vs_dispatchable_necessity,
    'Does grid stability require baseload-capable generation specifically, or only flexible, dispatchable capacity plus inertia and reserve services?',
    'System-adequacy studies in high-renewable grids with storage, demand response, and synchronous condensers, compared against observed reliability outcomes in jurisdictions with low baseload share.',
    'If dispatchability without baseload suffices, the baseload clause is extraction rather than coordination, the nuclear beneficiary seat loses its structural justification, and the computed type moves toward snare.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(baseload_vs_dispatchable_necessity, empirical, 'Whether the baseload clause is load-bearing physics or incumbent advantage.').

omega_variable(
    storage_cost_attribution,
    'Are the firming costs imposed on intermittent generators a genuine system externality of their output, or an artifact of markets that under-procure flexibility?',
    'Compare firming costs borne by developers against the marginal system cost of their output under alternative market designs: effective load-carrying capability accreditation, dedicated flexibility markets, and capacity-deficit pricing.',
    'If the costs are an artifact, part of the measured extraction is market design rather than physical intermittency, and the ratepayer burden is a transfer rather than a reliability cost.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(storage_cost_attribution, empirical, 'Whether intermittency costs are physical or institutional.').

omega_variable(
    reliability_cost_incidence,
    'Do ratepayers bear reliability costs, or do they receive reliability benefits that exceed them?',
    'Value-of-lost-load analysis against capacity charges, segmented by household income and by proximity to peaking plants.',
    'If reliability benefits exceed costs on average while being regressive in incidence, the ratepayer seat is correct in distribution but wrong in aggregate, and its directionality would shift toward symmetric.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(reliability_cost_incidence, conceptual, 'Whether ratepayers are net payers or net beneficiaries of the reliability criterion.').

omega_variable(
    carbon_budget_tradeoff,
    'Does the reliability criterion''s slow-deployment effect cost more carbon than the reliability it buys?',
    'Integrated assessment of deployment rates under each legitimacy criterion against remaining carbon-budget timelines.',
    'If the deployment-speed reading is closer to the mitigation goal, the reliability criterion is defensible as engineering but not as a climate-mitigation test, and its extraction includes foregone abatement.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(carbon_budget_tradeoff, preference, 'Trade-off between near-term reliability and carbon-budget timeline.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(technology_legitimacy_kernel__reliability_primacy_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(tech_tr_t0, technology_legitimacy_kernel__reliability_primacy_reading, theater_ratio, 0, 0.25).
narrative_ontology:measurement(tech_tr_t6, technology_legitimacy_kernel__reliability_primacy_reading, theater_ratio, 6, 0.28).
narrative_ontology:measurement(tech_tr_t12, technology_legitimacy_kernel__reliability_primacy_reading, theater_ratio, 12, 0.31).
narrative_ontology:measurement(tech_tr_t18, technology_legitimacy_kernel__reliability_primacy_reading, theater_ratio, 18, 0.34).
narrative_ontology:measurement(tech_tr_t24, technology_legitimacy_kernel__reliability_primacy_reading, theater_ratio, 24, 0.37).
narrative_ontology:measurement(tech_tr_t30, technology_legitimacy_kernel__reliability_primacy_reading, theater_ratio, 30, 0.4).

% Extraction over time
narrative_ontology:measurement(tech_be_t0, technology_legitimacy_kernel__reliability_primacy_reading, base_extractiveness, 0, 0.45).
narrative_ontology:measurement(tech_be_t6, technology_legitimacy_kernel__reliability_primacy_reading, base_extractiveness, 6, 0.5).
narrative_ontology:measurement(tech_be_t12, technology_legitimacy_kernel__reliability_primacy_reading, base_extractiveness, 12, 0.54).
narrative_ontology:measurement(tech_be_t18, technology_legitimacy_kernel__reliability_primacy_reading, base_extractiveness, 18, 0.57).
narrative_ontology:measurement(tech_be_t24, technology_legitimacy_kernel__reliability_primacy_reading, base_extractiveness, 24, 0.6).
narrative_ontology:measurement(tech_be_t30, technology_legitimacy_kernel__reliability_primacy_reading, base_extractiveness, 30, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(tech_su_t0, technology_legitimacy_kernel__reliability_primacy_reading, suppression_requirement, 0, 0.5).
narrative_ontology:measurement(tech_su_t6, technology_legitimacy_kernel__reliability_primacy_reading, suppression_requirement, 6, 0.54).
narrative_ontology:measurement(tech_su_t12, technology_legitimacy_kernel__reliability_primacy_reading, suppression_requirement, 12, 0.58).
narrative_ontology:measurement(tech_su_t18, technology_legitimacy_kernel__reliability_primacy_reading, suppression_requirement, 18, 0.61).
narrative_ontology:measurement(tech_su_t24, technology_legitimacy_kernel__reliability_primacy_reading, suppression_requirement, 24, 0.65).
narrative_ontology:measurement(tech_su_t30, technology_legitimacy_kernel__reliability_primacy_reading, suppression_requirement, 30, 0.68).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(technology_legitimacy_kernel__reliability_primacy_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(technology_legitimacy_kernel__reliability_primacy_reading, technology_legitimacy_kernel__velocity_primacy_reading).
narrative_ontology:affects_constraint(technology_legitimacy_kernel__reliability_primacy_reading, technology_legitimacy_kernel__precautionary_reading).

% DUAL FORMULATION NOTE:
% Family decomposition of technology_legitimacy_kernel into three readings of a single legitimacy question. Each reading has its own extractiveness value, beneficiary set, and stakeholder surface; they are linked rather than merged because changing the criterion changes the extraction measured, which by the invariance principle means changing the constraint.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

% ============================================================================
% CONSTRAINT STORY: climate_mitigation_legitimacy__baseload_necessity_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_climate_mitigation_legitimacy__baseload_necessity_reading, []).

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
 *   constraint_id: climate_mitigation_legitimacy__baseload_necessity_reading
 *   human_readable: Baseload Necessity Doctrine in Decarbonization Planning
 *   domain: energy/political/technological
 *
 * SUMMARY:
 *   This story is one reading of the climate_mitigation_legitimacy kernel:
 *   the baseload-necessity reading, which holds that reliable decarbonization
 *   requires dispatchable baseload power that renewables cannot provide at
 *   scale. The constraint it instantiates is the reliability-and-capacity
 *   regime that institutionalizes that claim: reserve-margin standards,
 *   capacity accreditation, capacity auctions, cost-of-service recovery, and
 *   production credits for firm zero-carbon output. The kernel's sibling
 *   readings assess the same standing arrangement differently: the
 *   renewable-primacy reading sees it as a rent-preserving brake on a
 *   cheaper, faster path; the portfolio-pragmatism reading sees a
 *   technology-neutral portfolio as optimal; the degrowth-sufficiency reading
 *   sees demand reduction as making large-scale generation expansion
 *   unnecessary. Per the kernel-reading discipline this file authors only the
 *   baseload-necessity reading; epsilon refers to the standing
 *   reliability/decarbonization arrangement as this reading assesses it, not
 *   to the alternative the reading endorses.
 *
 * KEY AGENTS:
 *   - nuclear_generators: primary beneficiary (organized/constrained) â collect credits and capacity payments for firm zero-carbon output
 *   - firm_gas_generators: beneficiary (organized/constrained) â collect capacity payments from the same adequacy framework
 *   - institutional_capital: beneficiary (powerful/mobile) â underwritten returns on long-lived assets
 *   - electricity_ratepayers: primary payer (powerless/constrained) â pay capacity and cost-of-service charges, cannot exit
 *   - renewable_only_developers: payer (organized/constrained) â discounted capacity credit, integration costs
 *   - host_communities: payer (powerless/constrained) â local risk and waste legacy, no seat
 *   - grid_system_operators: agenda setter (institutional/constrained) â set adequacy rules, judged on reliability
 *   - energy_regulators_and_legislators: agenda setter (institutional/constrained) â allocate capital and cost
 *   - climate_vulnerable_populations_and_future_generations: excluded (powerless/trapped) â bear the pace of decarbonization
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(climate_mitigation_legitimacy__baseload_necessity_reading, 0.55).
domain_priors:suppression_score(climate_mitigation_legitimacy__baseload_necessity_reading, 0.5).
domain_priors:theater_ratio(climate_mitigation_legitimacy__baseload_necessity_reading, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(climate_mitigation_legitimacy__baseload_necessity_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(climate_mitigation_legitimacy__baseload_necessity_reading, suppression_requirement, 0.5).
narrative_ontology:constraint_metric(climate_mitigation_legitimacy__baseload_necessity_reading, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(climate_mitigation_legitimacy__baseload_necessity_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(climate_mitigation_legitimacy__baseload_necessity_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(climate_mitigation_legitimacy__baseload_necessity_reading, tangled_rope).
narrative_ontology:human_readable(climate_mitigation_legitimacy__baseload_necessity_reading, "Baseload Necessity Doctrine in Decarbonization Planning").
narrative_ontology:topic_domain(climate_mitigation_legitimacy__baseload_necessity_reading, "energy/political/technological").

domain_priors:requires_active_enforcement(climate_mitigation_legitimacy__baseload_necessity_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(climate_mitigation_legitimacy__baseload_necessity_reading, '5e677dd6-3ea4-42d1-8591-838453446b46').
narrative_ontology:cs_kernel_codification('5e677dd6-3ea4-42d1-8591-838453446b46', distributed).
narrative_ontology:cs_authority_grounding('5e677dd6-3ea4-42d1-8591-838453446b46', expertise).
narrative_ontology:cs_interpretation_layer_present('5e677dd6-3ea4-42d1-8591-838453446b46').
narrative_ontology:cs_reading_relation('5e677dd6-3ea4-42d1-8591-838453446b46', climate_mitigation_legitimacy__renewable_primacy_reading, forecloses).
narrative_ontology:cs_reading_relation('5e677dd6-3ea4-42d1-8591-838453446b46', climate_mitigation_legitimacy__portfolio_pragmatism_reading, influences).
narrative_ontology:cs_reading_relation('5e677dd6-3ea4-42d1-8591-838453446b46', climate_mitigation_legitimacy__degrowth_sufficiency_reading, coexists_with).
narrative_ontology:cs_axiom('5e677dd6-3ea4-42d1-8591-838453446b46', foundational, firm_dispatchable_capacity_is_non_substitutable_at_scale).
narrative_ontology:cs_axiom_status(firm_dispatchable_capacity_is_non_substitutable_at_scale, holdable).
narrative_ontology:cs_axiom_grounding('5e677dd6-3ea4-42d1-8591-838453446b46', firm_dispatchable_capacity_is_non_substitutable_at_scale, empirically_contingent).
narrative_ontology:cs_axiom('5e677dd6-3ea4-42d1-8591-838453446b46', secondary, long_lived_capital_concentration_is_legitimate_financing).
narrative_ontology:cs_axiom_status(long_lived_capital_concentration_is_legitimate_financing, holdable).
narrative_ontology:cs_axiom_grounding('5e677dd6-3ea4-42d1-8591-838453446b46', long_lived_capital_concentration_is_legitimate_financing, instrumental).
narrative_ontology:cs_reference_frame('5e677dd6-3ea4-42d1-8591-838453446b46', firm_capacity_adequacy_standard).
narrative_ontology:cs_drift_state('5e677dd6-3ea4-42d1-8591-838453446b46', contemporary_high_variable_renewable_share, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('5e677dd6-3ea4-42d1-8591-838453446b46', '').
narrative_ontology:cs_kernel_id(climate_mitigation_legitimacy__baseload_necessity_reading, climate_mitigation_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(climate_mitigation_legitimacy__baseload_necessity_reading, nuclear_generators).
narrative_ontology:constraint_beneficiary(climate_mitigation_legitimacy__baseload_necessity_reading, firm_gas_generators).
narrative_ontology:constraint_beneficiary(climate_mitigation_legitimacy__baseload_necessity_reading, institutional_capital).
narrative_ontology:constraint_victim(climate_mitigation_legitimacy__baseload_necessity_reading, electricity_ratepayers).
narrative_ontology:constraint_victim(climate_mitigation_legitimacy__baseload_necessity_reading, renewable_only_developers).
narrative_ontology:constraint_victim(climate_mitigation_legitimacy__baseload_necessity_reading, host_communities).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Operate the existing reactor fleet and the small set of new builds. Collect production credits, capacity payments, and cost-of-service recovery because their output is counted as firm zero-carbon capacity. Plants take a decade or more to build and cannot be relocated; their balance sheets depend on the planning framework continuing to treat baseload as necessary. They argue no other resource delivers firm carbon-free output at scale.
narrative_ontology:constraint_stakeholder(climate_mitigation_legitimacy__baseload_necessity_reading, nuclear_generators, beneficiary,
    organized, generational, constrained, national).

% Own combined-cycle and peaking gas plants that qualify as firm capacity. Collect capacity payments for standing ready, and run when weather-driven output falls short. They are not the doctrine's named justification â the doctrine is about zero-carbon baseload â but they are paid by the same adequacy framework and have an interest in it staying strict about firm capacity.
narrative_ontology:constraint_stakeholder(climate_mitigation_legitimacy__baseload_necessity_reading, firm_gas_generators, beneficiary,
    organized, biographical, constrained, national).

% Holds long-lived generation and grid assets through infrastructure funds, pension funds, and utility holding companies. Earns regulated or contracted returns underwritten by capacity payments and long-term offtake. Can move capital to other sectors if returns fall, which is why the framework is designed to make firm assets bankable; bears little of the outage risk that ratepayers carry.
narrative_ontology:constraint_stakeholder(climate_mitigation_legitimacy__baseload_necessity_reading, institutional_capital, beneficiary,
    powerful, generational, mobile, global).

% Pay capacity charges, transmission upgrades, and cost-of-service rates on monthly bills whether or not the capacity is ever called. Low-income households spend a larger share of income on the same charge. They cannot opt out of the grid and hold no seat in capacity auctions; exit means consuming less or moving.
narrative_ontology:constraint_stakeholder(climate_mitigation_legitimacy__baseload_necessity_reading, electricity_ratepayers, payer,
    powerless, biographical, constrained, regional).

% Build solar, wind, and storage projects that face multi-year interconnection queues, curtailment, and capacity accreditation rules assigning them little firm credit. They pay integration and standby costs while receiving a smaller share of capacity revenue. They argue their path is faster and cheaper, but the reliability framework discounts their contribution, so their projects depend on energy-only revenues and subsidies they do not control.
narrative_ontology:constraint_stakeholder(climate_mitigation_legitimacy__baseload_necessity_reading, renewable_only_developers, payer,
    organized, biographical, constrained, national).

% Live near reactors, waste storage sites, and gas plants. Bear accident risk, waste legacy, land use, and local environmental burden while the electricity is consumed elsewhere; receive some local tax revenue and employment. They cannot move the plant and are rarely party to the adequacy proceedings that decide its future.
narrative_ontology:constraint_stakeholder(climate_mitigation_legitimacy__baseload_necessity_reading, host_communities, payer,
    powerless, generational, constrained, local).

% Run balancing and adequacy functions: set reserve margins, accredit capacity, and call on dispatchable resources when weather-driven output falls short. They are judged on keeping the lights on rather than on minimizing cost, which makes them structurally conservative â the cost of a blackout is attributed to them, while the cost of overprocurement is spread across bills.
narrative_ontology:constraint_stakeholder(climate_mitigation_legitimacy__baseload_necessity_reading, grid_system_operators, agenda_setter,
    institutional, generational, constrained, national).

% Set procurement rules, credit subsidies, licensing timelines, and reliability standards. Respond to industry lobbying and to visible outages: a winter failure moves them toward firm capacity, a price shock moves them toward cheap renewables. Their decisions allocate the capital and the cost.
narrative_ontology:constraint_stakeholder(climate_mitigation_legitimacy__baseload_necessity_reading, energy_regulators_and_legislators, agenda_setter,
    institutional, generational, constrained, national).

% Bear the consequences of the pace of decarbonization: delay from expensive baseload build times or from inadequate firm capacity both raise cumulative emissions and climate damages. They cannot testify in capacity proceedings or vote; all sides invoke their interests and none can be held to account by them.
narrative_ontology:constraint_stakeholder(climate_mitigation_legitimacy__baseload_necessity_reading, climate_vulnerable_populations_and_future_generations, excluded,
    powerless, generational, trapped, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(climate_mitigation_legitimacy__baseload_necessity_reading, nuclear_generators).
narrative_ontology:fixing_cost_class(climate_mitigation_legitimacy__baseload_necessity_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains resource adequacy and instantaneous balance on an electrified grid: procures firm capacity for periods when weather-driven generation is low, coordinates investment in assets with decade-long build times, and provides frequency, voltage, and black-start services the system needs regardless of who owns the plants.
% TRANSFER_FUNCTION: Moves money from electricity ratepayers and taxpayers (production and investment credits) to owners of firm dispatchable assets and their financiers, and moves reliability risk in the opposite direction: asset owners are underwritten by capacity payments and cost-of-service recovery, while ratepayers absorb cost overruns, stranded-asset risk, and outage consequences not covered by penalties.
% ABSENT_VOICES: Climate-vulnerable populations and future generations, who bear the pace of decarbonization and cannot testify in capacity proceedings; ratepayer households without organized representation; host communities near waste sites. Renewable-primacy and degrowth advocates speak in the broader debate but are systematically outvoted in the technical bodies that set adequacy rules.
% DISAPPEARANCE_RATIONALE: Capacity auctions, accreditation rules, and reserve-margin standards would have to be rebuilt within a season; financing of long-lived assets would reprice immediately; interconnection queues would reopen. The physical need for firm capacity would not vanish, but the allocation of its costs and the identity of who pays would reorganize sharply.
% FOUNDING_PROBLEM: Grids need firm capacity when wind and solar output falls, and in the twentieth century baseload plants were the only proven way to provide it at scale; the framework was built to secure that capacity and share its cost.
% FOUNDING_PROBLEM_CORROBORATION: System operators' adequacy assessments corroborate that the firm-capacity need remains live, and they are structurally independent of the nuclear industry. Renewable-primacy analysts and operators of high-renewable grids corroborate that storage and overbuilding increasingly substitute for baseload. The nuclear industry attests the problem is unsolved, but it collects from that answer, so its testimony is discounted; no beneficiary-independent consensus exists.
narrative_ontology:disappearance_verdict(climate_mitigation_legitimacy__baseload_necessity_reading, world_rearranges).
narrative_ontology:founding_problem_status(climate_mitigation_legitimacy__baseload_necessity_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(climate_mitigation_legitimacy__baseload_necessity_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(climate_mitigation_legitimacy__baseload_necessity_reading, 'none', 1).
narrative_ontology:epsilon_provenance(climate_mitigation_legitimacy__baseload_necessity_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(climate_mitigation_legitimacy__baseload_necessity_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(climate_mitigation_legitimacy__baseload_necessity_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(climate_mitigation_legitimacy__baseload_necessity_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   epsilon = 0.55: the arrangement delivers a real coordination service (resource adequacy, frequency and voltage support, financing of assets with decade-long build times) while transferring substantial sums from ratepayers to owners of firm assets and concentrating decision rights among incumbents. Suppression = 0.50: interconnection queues, accreditation rules that assign variable resources low firm credit, and licensing asymmetry constrain alternatives without eliminating them. Theater = 0.30: the reliability argument is real, but a growing share of the capacity framework defends economically weak assets whose justification is retrospective. Accessibility collapse = 0.50: alternatives (storage, demand response, imports, overbuilding) exist and are being deployed, so the structure is not a closed trap. Resistance = 0.55: ratepayer advocates and renewable developers actively contest the framework. The three series share one time grid {0,5,10,15,20,25,30}; extraction rises, theater rises, and suppression requirement hardens as accreditation rules tighten.
 *
 * PERSPECTIVAL GAP:
 *   From the nuclear-generator and system-operator seats the regime reads as a hard-won adequacy framework that prevents blackouts; from the ratepayer seat it reads as a bill for capacity that may never run; from the renewable-developer seat it reads as a queue-and-accreditation filter that discounts workable alternatives; from the host-community seat it reads as a siting decision made elsewhere. The engine computes these divergences from the declared power/exit/scope data; the authored claim does not adjudicate among them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: nuclear_generators (collect production credits and capacity payments), firm_gas_generators (collect capacity payments for firm output the same framework rewards), institutional_capital (earns underwritten returns on long-lived assets with little outage exposure). Victims: electricity_ratepayers (pay capacity and cost-of-service charges, cannot exit), renewable_only_developers (pay integration and standby costs while receiving discounted capacity credit), host_communities (bear local risk and waste legacy without a seat). Agenda setters (grid operators, regulators) are neither beneficiaries nor victims in the receipt sense: their mandate is reliability and their cost of failure is political. Excluded: climate-vulnerable populations and future generations, who bear the pace of decarbonization but cannot testify.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem (firm capacity when weather-driven output fails) is not obviously dead, which is why this reading does not declare mandatrophy resolved. But the framework's institutional mandate has expanded beyond adequacy into preserving the balance sheets of long-lived assets, and the theater and suppression series track that expansion. Claiming tangled_rope rather than rope keeps the real coordination function visible; claiming it rather than snare keeps the extraction's dependence on that function visible. On the R5 mismatch consumer: founding_problem_status is contested, not dead, so contested plus world_rearranges should not be read as a capture/zombie flag â the rearranging world is real (capacity markets would reprice), and the mismatch indicates contested function, not an obsolete mandate.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_selection,
    'Which reading of the climate_mitigation_legitimacy kernel correctly characterizes what reliable decarbonization requires: baseload necessity, renewable primacy, portfolio pragmatism, or degrowth sufficiency?',
    'Comparative cost and reliability data from jurisdictions pursuing each path at scale (high-renewable-plus-storage systems versus baseload-heavy systems), holding climate outcome constant.',
    'If baseload necessity fails, the reliability framework is cover for capital concentration and the constraint moves toward snare; if it holds, the extraction is the price of reliable decarbonization and the constraint stays near rope.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(kernel_reading_selection, empirical, 'The kernel contest: this story instantiates the baseload-necessity reading; sibling readings would classify the same reliability regime differently.').

omega_variable(
    framing_under_determination,
    'Is the constraint the necessity doctrine itself (a claimed engineering limit) or the capacity-remuneration arrangement that institutionalizes it?',
    'Classify under both framings: the doctrine-only framing presents as natural law with beneficiaries (a false-summit candidate); the arrangement framing presents as an enforced market institution.',
    'Under the doctrine framing the constraint reads as a mountain whose beneficiary set exposes it; under the arrangement framing it is a tangled rope outright. The framings agree on the extraction but disagree on where it is located.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(framing_under_determination, conceptual, 'Framing under-determination between the doctrine and its institutional form.').

omega_variable(
    seasonal_storage_frontier,
    'Can long-duration and seasonal storage replace dispatchable baseload at system scale?',
    'Cost curves for multi-day and seasonal storage plus demonstrated reliability in high-renewable grids across a full seasonal cycle.',
    'If yes, the coordination function is achievable without baseload and the extraction is pure rent; if no, the firm-capacity requirement is a real physical floor.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(seasonal_storage_frontier, empirical, 'Whether storage substitutes for firm baseload.').

omega_variable(
    ratepayer_cost_rent_or_insurance,
    'Are capacity payments and cost-of-service recovery for long-lived assets extraction (rent) or an insurance premium for reliability?',
    'Compare capacity costs against the expected value of avoided outage losses, and against returns the same capital earns in competitive markets.',
    'If rent, effective extraction rises and the ratepayer seat moves toward full target; if insurance, the transfer is reciprocal and the constraint approaches rope.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(ratepayer_cost_rent_or_insurance, preference, 'Whether the ratepayer transfer is rent or insurance.').

omega_variable(
    capital_concentration_lock_in,
    'Is concentration of capital in long-lived assets an extraction mechanism or the only instrument for firm low-carbon power?',
    'Examine whether shorter-lived, more modular firm resources (storage, demand response, small modular units) provide the same adequacy at comparable cost.',
    'If alternatives exist, the long-lived concentration is a lock-in sustaining rents; if not, it is a structural requirement.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(capital_concentration_lock_in, conceptual, 'Whether long-lived capital concentration is extractive lock-in or structural necessity.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(climate_mitigation_legitimacy__baseload_necessity_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(clim_tr_t0, climate_mitigation_legitimacy__baseload_necessity_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement(clim_tr_t5, climate_mitigation_legitimacy__baseload_necessity_reading, theater_ratio, 5, 0.14).
narrative_ontology:measurement(clim_tr_t10, climate_mitigation_legitimacy__baseload_necessity_reading, theater_ratio, 10, 0.18).
narrative_ontology:measurement(clim_tr_t15, climate_mitigation_legitimacy__baseload_necessity_reading, theater_ratio, 15, 0.22).
narrative_ontology:measurement(clim_tr_t20, climate_mitigation_legitimacy__baseload_necessity_reading, theater_ratio, 20, 0.26).
narrative_ontology:measurement(clim_tr_t25, climate_mitigation_legitimacy__baseload_necessity_reading, theater_ratio, 25, 0.28).
narrative_ontology:measurement(clim_tr_t30, climate_mitigation_legitimacy__baseload_necessity_reading, theater_ratio, 30, 0.3).

% Extraction over time
narrative_ontology:measurement(clim_be_t0, climate_mitigation_legitimacy__baseload_necessity_reading, base_extractiveness, 0, 0.38).
narrative_ontology:measurement(clim_be_t5, climate_mitigation_legitimacy__baseload_necessity_reading, base_extractiveness, 5, 0.42).
narrative_ontology:measurement(clim_be_t10, climate_mitigation_legitimacy__baseload_necessity_reading, base_extractiveness, 10, 0.47).
narrative_ontology:measurement(clim_be_t15, climate_mitigation_legitimacy__baseload_necessity_reading, base_extractiveness, 15, 0.5).
narrative_ontology:measurement(clim_be_t20, climate_mitigation_legitimacy__baseload_necessity_reading, base_extractiveness, 20, 0.53).
narrative_ontology:measurement(clim_be_t25, climate_mitigation_legitimacy__baseload_necessity_reading, base_extractiveness, 25, 0.54).
narrative_ontology:measurement(clim_be_t30, climate_mitigation_legitimacy__baseload_necessity_reading, base_extractiveness, 30, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(clim_su_t0, climate_mitigation_legitimacy__baseload_necessity_reading, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(clim_su_t5, climate_mitigation_legitimacy__baseload_necessity_reading, suppression_requirement, 5, 0.34).
narrative_ontology:measurement(clim_su_t10, climate_mitigation_legitimacy__baseload_necessity_reading, suppression_requirement, 10, 0.39).
narrative_ontology:measurement(clim_su_t15, climate_mitigation_legitimacy__baseload_necessity_reading, suppression_requirement, 15, 0.43).
narrative_ontology:measurement(clim_su_t20, climate_mitigation_legitimacy__baseload_necessity_reading, suppression_requirement, 20, 0.46).
narrative_ontology:measurement(clim_su_t25, climate_mitigation_legitimacy__baseload_necessity_reading, suppression_requirement, 25, 0.48).
narrative_ontology:measurement(clim_su_t30, climate_mitigation_legitimacy__baseload_necessity_reading, suppression_requirement, 30, 0.5).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(climate_mitigation_legitimacy__baseload_necessity_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(climate_mitigation_legitimacy__baseload_necessity_reading, climate_mitigation_legitimacy__renewable_primacy_reading).
narrative_ontology:affects_constraint(climate_mitigation_legitimacy__baseload_necessity_reading, climate_mitigation_legitimacy__portfolio_pragmatism_reading).
narrative_ontology:affects_constraint(climate_mitigation_legitimacy__baseload_necessity_reading, climate_mitigation_legitimacy__degrowth_sufficiency_reading).

% DUAL FORMULATION NOTE:
% Family decomposition of the climate_mitigation_legitimacy kernel. All four stories share one referent (the standing reliability/decarbonization arrangement) and differ as readings of it: baseload necessity treats firm dispatchable capacity as non-substitutable; renewable primacy treats it as substitutable by renewables plus storage; portfolio pragmatism treats technology choice as endogenous; degrowth sufficiency treats demand reduction as prior. Per OQ-26 the referent is fixed and epsilon is reading-indexed, so the differing epsilon values are the family's data, not a measurement inconsistency.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

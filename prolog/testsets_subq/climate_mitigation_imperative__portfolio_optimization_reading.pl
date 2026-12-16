% ============================================================================
% CONSTRAINT STORY: climate_mitigation_imperative__portfolio_optimization_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_climate_mitigation_imperative__portfolio_optimization_reading, []).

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
 *   constraint_id: climate_mitigation_imperative__portfolio_optimization_reading
 *   human_readable: Low-Carbon Portfolio Mandate (Portfolio-Optimization Reading of the Climate Mitigation Imperative)
 *   domain: energy_policy/climate_mitigation/technology_governance
 *
 * SUMMARY:
 *   This story is one reading of the contested kernel
 *   climate_mitigation_imperative. The portfolio-optimization reading holds
 *   that mitigation requires maximizing every low-carbon source on a
 *   technology-neutral carbon-intensity criterion, and that nuclear is
 *   necessary for firm baseload. Its standing arrangement under contest is
 *   the support-and-enforcement regime that steers the electricity mix:
 *   production credits, loan guarantees, carbon pricing, emissions standards,
 *   capacity markets and interconnection rules. Read from this seat, nuclear
 *   operators land on the beneficiary side (support flows to them), fossil
 *   generators are the primary target of the constraint's costs, and the
 *   criterion is carbon intensity rather than ownership or cost per ton.
 *   Sibling readings instantiate different constraints from the same kernel:
 *   the opportunity-cost reading would put nuclear on the victim side
 *   (capital-intensive, slow, net harmful per dollar), and the
 *   systems-transition reading would cast nuclear as the extractive
 *   centralizer and decentralized communities as the beneficiaries. Because
 *   epsilon is a property of each reading, the three stories differ in
 *   extraction, beneficiary set and type rather than averaging into one.
 *
 * KEY AGENTS:
 *   - nuclear_fleet_operators: primary beneficiary (powerful/constrained) - receives the support the reading counts as legitimate firm-capacity policy
 *   - fossil_fuel_generators: primary cost bearer (powerful/constrained) - carbon prices and emissions rules squeeze dispatch and asset value
 *   - grid_system_operators: agenda setter (institutional/constrained) - administers the reliability criteria that determine which technologies count
 *   - renewable_developers: secondary beneficiary (organized/mobile) - draws on the same support pool and competes for it
 *   - electricity_ratepayers: cost bearer and diffuse beneficiary (powerless/constrained) - pays in bills, receives reliability and air quality
 *   - fossil_fuel_workers: concentrated cost bearer (powerless/trapped) - jobs tied to retiring assets
 *   - nuclear_host_communities: cost bearer (powerless/trapped) - hosts plants and waste without controlling decisions
 *   - climate_vulnerable_populations: ultimate beneficiary (powerless/trapped) - gains from mitigation but is absent from portfolio choice
 *   - nuclear_safety_regulators: analytical observer (institutional/analytical) - licenses and oversees reactors
 *   - anti_nuclear_advocates: excluded voice (organized/constrained) - opposes the portfolio reading but has no seat in subsidy design
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(climate_mitigation_imperative__portfolio_optimization_reading, 0.48).
domain_priors:suppression_score(climate_mitigation_imperative__portfolio_optimization_reading, 0.55).
domain_priors:theater_ratio(climate_mitigation_imperative__portfolio_optimization_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(climate_mitigation_imperative__portfolio_optimization_reading, extractiveness, 0.48).
narrative_ontology:constraint_metric(climate_mitigation_imperative__portfolio_optimization_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(climate_mitigation_imperative__portfolio_optimization_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(climate_mitigation_imperative__portfolio_optimization_reading, accessibility_collapse, 0.35).
narrative_ontology:constraint_metric(climate_mitigation_imperative__portfolio_optimization_reading, resistance, 0.62).

% --- Constraint claim ---
narrative_ontology:constraint_claim(climate_mitigation_imperative__portfolio_optimization_reading, tangled_rope).
narrative_ontology:human_readable(climate_mitigation_imperative__portfolio_optimization_reading, "Low-Carbon Portfolio Mandate (Portfolio-Optimization Reading of the Climate Mitigation Imperative)").
narrative_ontology:topic_domain(climate_mitigation_imperative__portfolio_optimization_reading, "energy_policy/climate_mitigation/technology_governance").

domain_priors:requires_active_enforcement(climate_mitigation_imperative__portfolio_optimization_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(climate_mitigation_imperative__portfolio_optimization_reading, '6f9ba2ef-b75d-4dd3-b0fb-bd64701a28b3').
narrative_ontology:cs_kernel_codification('6f9ba2ef-b75d-4dd3-b0fb-bd64701a28b3', formalized).
narrative_ontology:cs_authority_grounding('6f9ba2ef-b75d-4dd3-b0fb-bd64701a28b3', expertise).
narrative_ontology:cs_interpretation_layer_present('6f9ba2ef-b75d-4dd3-b0fb-bd64701a28b3').
narrative_ontology:cs_reading_relation('6f9ba2ef-b75d-4dd3-b0fb-bd64701a28b3', climate_mitigation_imperative__opportunity_cost_reading, coexists_with).
narrative_ontology:cs_reading_relation('6f9ba2ef-b75d-4dd3-b0fb-bd64701a28b3', climate_mitigation_imperative__systems_transition_reading, influences).
narrative_ontology:cs_axiom('6f9ba2ef-b75d-4dd3-b0fb-bd64701a28b3', foundational, carbon_intensity_is_the_mitigation_criterion).
narrative_ontology:cs_axiom_status(carbon_intensity_is_the_mitigation_criterion, holdable).
narrative_ontology:cs_axiom_grounding('6f9ba2ef-b75d-4dd3-b0fb-bd64701a28b3', carbon_intensity_is_the_mitigation_criterion, instrumental).
narrative_ontology:cs_axiom('6f9ba2ef-b75d-4dd3-b0fb-bd64701a28b3', foundational, firm_dispatchable_capacity_requires_nuclear_equivalent).
narrative_ontology:cs_axiom_status(firm_dispatchable_capacity_requires_nuclear_equivalent, holdable).
narrative_ontology:cs_axiom_grounding('6f9ba2ef-b75d-4dd3-b0fb-bd64701a28b3', firm_dispatchable_capacity_requires_nuclear_equivalent, empirically_contingent).
narrative_ontology:cs_reference_frame('6f9ba2ef-b75d-4dd3-b0fb-bd64701a28b3', technology_neutral_low_carbon_portfolio).
narrative_ontology:cs_drift_state('6f9ba2ef-b75d-4dd3-b0fb-bd64701a28b3', contemporary_subsidy_regime, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('6f9ba2ef-b75d-4dd3-b0fb-bd64701a28b3', '').
narrative_ontology:cs_kernel_id(climate_mitigation_imperative__portfolio_optimization_reading, climate_mitigation_imperative).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(climate_mitigation_imperative__portfolio_optimization_reading, nuclear_fleet_operators).
narrative_ontology:constraint_beneficiary(climate_mitigation_imperative__portfolio_optimization_reading, renewable_developers).
narrative_ontology:constraint_beneficiary(climate_mitigation_imperative__portfolio_optimization_reading, climate_vulnerable_populations).
narrative_ontology:constraint_victim(climate_mitigation_imperative__portfolio_optimization_reading, fossil_fuel_generators).
narrative_ontology:constraint_victim(climate_mitigation_imperative__portfolio_optimization_reading, fossil_fuel_workers).
narrative_ontology:constraint_victim(climate_mitigation_imperative__portfolio_optimization_reading, nuclear_host_communities).
narrative_ontology:constraint_victim(climate_mitigation_imperative__portfolio_optimization_reading, electricity_ratepayers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(climate_mitigation_imperative__portfolio_optimization_reading, grid_system_operators).
narrative_ontology:constraint_beneficiary(climate_mitigation_imperative__portfolio_optimization_reading, electricity_ratepayers).
narrative_ontology:constraint_vindicates(climate_mitigation_imperative__portfolio_optimization_reading, firm_capacity_reliability_doctrine).
narrative_ontology:constraint_vindicates(climate_mitigation_imperative__portfolio_optimization_reading, technology_neutral_carbon_accounting).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Owns and operates the existing reactor fleet. Receives production tax credits, loan guarantees and cost-recovery treatment that keep marginal plants running, and sells firm output into energy and capacity markets. Its assets are decades-long commitments it cannot abandon without writing off the fleet; it argues that without firm low-carbon output the grid would fall back on gas or storage, and it lobbies for both technology-neutral rules and targeted support.
narrative_ontology:constraint_stakeholder(climate_mitigation_imperative__portfolio_optimization_reading, nuclear_fleet_operators, beneficiary,
    powerful, generational, constrained, national).

% Operates coal, oil and gas plants whose running hours are squeezed by carbon prices, emissions standards and priority dispatch for low-carbon sources. Bears stranded-asset risk as policy tightens while still providing backup capacity the grid calls on in tight moments. It can litigate, lobby and shift capital to other jurisdictions, but it cannot relocate its physical plants or quickly recover their book value.
narrative_ontology:constraint_stakeholder(climate_mitigation_imperative__portfolio_optimization_reading, fossil_fuel_generators, payer,
    powerful, biographical, constrained, global).

% Builds and sells solar, wind and storage. Draws on the same support regime as nuclear, though a technology-neutral portfolio would redistribute part of the pool toward firm sources. Its projects are modular and its capital moves between jurisdictions, and competitive auctions compress its margins relative to incumbents with sunk assets.
narrative_ontology:constraint_stakeholder(climate_mitigation_imperative__portfolio_optimization_reading, renewable_developers, beneficiary,
    organized, biographical, mobile, national).

% Administers reliability standards, capacity markets and interconnection queues. Needs firm, dispatchable capacity to balance the system as variable output grows, so it values any low-carbon firm source, nuclear included, and sets the technical criteria that determine which technologies count. It answers publicly for outages but not for the cost of its criteria.
narrative_ontology:constraint_stakeholder(climate_mitigation_imperative__portfolio_optimization_reading, grid_system_operators, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(climate_mitigation_imperative__portfolio_optimization_reading, grid_system_operators, beneficiary).

% Pay for subsidies, carbon costs and reliability through their bills. They get cleaner air, lower long-run climate risk and service that stays on, but the cost is visible monthly while the benefit is diffuse and delayed. They cannot choose their grid; their options are efficiency, rooftop generation and political voice.
narrative_ontology:constraint_stakeholder(climate_mitigation_imperative__portfolio_optimization_reading, electricity_ratepayers, payer,
    powerless, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(climate_mitigation_imperative__portfolio_optimization_reading, electricity_ratepayers, beneficiary).

% Work in mines, wells and plants that decarbonization policy is deliberately retiring. Their jobs, pensions and towns are tied to assets being wound down, and retraining programs are thin relative to the scale of displacement. They bear a concentrated cost for a benefit spread across everyone.
narrative_ontology:constraint_stakeholder(climate_mitigation_imperative__portfolio_optimization_reading, fossil_fuel_workers, payer,
    powerless, biographical, trapped, regional).

% Host reactors, fuel facilities and waste sites. They receive jobs and tax revenue but also carry accident risk and a waste legacy that outlasts the plants. They cannot relocate the risk and have limited standing in decisions about storage, licensing or life extension.
narrative_ontology:constraint_stakeholder(climate_mitigation_imperative__portfolio_optimization_reading, nuclear_host_communities, payer,
    powerless, generational, trapped, local).

% Bear climate impacts and would gain from any mitigation success, but are not in the room where the technology portfolio is chosen. Their interest is in the speed and scale of decarbonization rather than in the mix, and they are represented at best by advocacy organizations.
narrative_ontology:constraint_stakeholder(climate_mitigation_imperative__portfolio_optimization_reading, climate_vulnerable_populations, beneficiary,
    powerless, generational, trapped, global).

% License and oversee reactors, weighing safety evidence against industry and government pressure. Their decisions determine whether support for nuclear turns into operating hours, and they take testimony from the other seats while being funded by the same government that promotes the portfolio.
narrative_ontology:constraint_stakeholder(climate_mitigation_imperative__portfolio_optimization_reading, nuclear_safety_regulators, observer,
    institutional, generational, analytical, national).

% Argue that nuclear support diverts money from faster, cheaper and more decentralized options and entrenches centralized authority. They intervene in licensing and subsidy proceedings but have no seat where the portfolio criteria are set.
narrative_ontology:constraint_stakeholder(climate_mitigation_imperative__portfolio_optimization_reading, anti_nuclear_advocates, excluded,
    organized, biographical, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(climate_mitigation_imperative__portfolio_optimization_reading, nuclear_fleet_operators).
narrative_ontology:fixing_cost_class(climate_mitigation_imperative__portfolio_optimization_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Matches firm, dispatchable supply to demand while lowering the carbon intensity of electricity, and pools the capital risk of long-lived, high-fixed-cost assets across many ratepayers so that technologies taking a decade to build can be financed at all.
% TRANSFER_FUNCTION: Moves money from electricity ratepayers and taxpayers to low-carbon generators through production credits, loan guarantees and cost recovery; moves costs onto fossil generators through carbon pricing and emissions rules; and moves reliable power back to consumers.
% ABSENT_VOICES: Future generations and climate-vulnerable populations bear the consequences of the pace of mitigation but are not in the room; nuclear host communities and waste-repository candidates are represented by regulators rather than by themselves; anti-nuclear and systems-transition advocates are heard in licensing but not in the design of the portfolio criteria.
% DISAPPEARANCE_RATIONALE: If the support regime vanished overnight, nuclear plants would close on economics in the near term, renewable buildout would stall, fossil generation would pick up the slack on the margin, and both emissions trajectories and reliability margins would shift within a few years; subsidy administration, capacity markets and a decade of investment plans would be reorganized.
% FOUNDING_PROBLEM: Electricity systems needed to cut emissions while keeping the lights on, and early decarbonization policy lacked a stable criterion for allocating support among low-carbon technologies, so support followed whichever technology was politically favored, leaving gaps in firm capacity and uneven costs.
% FOUNDING_PROBLEM_CORROBORATION: Grid operators and independent system planners attest the firm-capacity problem from outside the nuclear beneficiary set. Economists and competition authorities dispute whether current subsidy levels are proportionate to that problem, and anti-nuclear and systems-transition advocates attest that the founding problem has become a justification for centralized rent. The nuclear industry attests that it is still live.
narrative_ontology:disappearance_verdict(climate_mitigation_imperative__portfolio_optimization_reading, world_rearranges).
narrative_ontology:founding_problem_status(climate_mitigation_imperative__portfolio_optimization_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(climate_mitigation_imperative__portfolio_optimization_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(climate_mitigation_imperative__portfolio_optimization_reading, 'none', 1).
narrative_ontology:epsilon_provenance(climate_mitigation_imperative__portfolio_optimization_reading, 0.48, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(climate_mitigation_imperative__portfolio_optimization_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(climate_mitigation_imperative__portfolio_optimization_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(climate_mitigation_imperative__portfolio_optimization_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is authored at 0.48: the regime transfers real money (production credits, rate-based cost recovery, carbon costs) but much of that transfer finances a genuine public good (firm low-carbon supply and emissions reduction), so the reading's coordination story is not pure cover. Suppression is higher, at 0.55, because the constraint does not merely price alternatives: it actively retires fossil assets and licenses a small set of technologies, and the fossil sector's alternatives are being closed by policy rather than by cost. Theater is 0.42: a substantial share of the activity is performative (net-zero pledges, subsidy design that follows lobbying, safety review that doubles as industry promotion), but the physical function is real, which is why this is not a piton. Accessibility collapse is 0.35 because alternatives persist (other technologies, other jurisdictions, demand-side options), and resistance is 0.62 because both fossil incumbents and anti-nuclear factions actively contest it. The claimed type is tangled_rope: a real coordination function and asymmetric cost-bearing operate through the same structure, and persistence requires enforcement. The claim is authored independently of the metrics; if the engine computes something else from these numbers, that divergence is the measurement. All three tracked series share one five-year time grid so no metric is sampled on a grid its neighbors do not use; the suppression series is authored because the interval is precisely the era in which enforcement capacity (carbon markets, permitting, subsidy administration) matured, not a static enforcement picture.
 *
 * PERSPECTIVAL GAP:
 *   From the nuclear operator's seat the constraint is a coordination mechanism correcting a market failure: firm carbon-free power is underpaid, and support corrects it. From the fossil generator's seat the same rules are a planned devaluation of its assets. From the ratepayer's seat it is a monthly charge with a delayed, diffuse payoff. From the host community's seat it is a risk it did not choose. The engine computes each seat's classification from power, exit options and declared position; the authored claim does not settle that divergence.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: nuclear operators (support, constrained exit from sunk assets), renewable developers (support, mobile), climate-vulnerable populations (mitigation benefit, trapped). Victims: fossil generators (carbon costs, constrained), fossil workers (trapped), host communities (trapped), ratepayers (cost incidence, constrained). Derivation should place nuclear and renewables near the beneficiary end, fossil capital near the target end, and trapped cost bearers nearer the full-target end than their moderate political power would suggest. Ratepayers are the ambiguous case: they pay and they benefit, so their derived target position will overstate the net cost side; that ambiguity is carried as an omega rather than resolved by an override, because the override surface is per power atom and would misgrade the other powerless seats. No directionality override is authored for that reason.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate question is whether the mitigation imperative's support apparatus still serves its founding problem. Under this reading the imperative is live (emissions continue in many sectors and firm-capacity needs are real), but the specific allocation of support may have outlived its function: if nuclear support is inframarginal payment, the apparatus persists because concentrated beneficiaries defend it, not because it reduces emissions. Classifying the constraint as tangled_rope rather than snare preserves the genuine coordination half; classifying it as tangled_rope rather than rope preserves the asymmetric cost half. With founding_problem_status=live and disappearance_verdict=world_rearranges there is no mismatch flag, which records that the parties dispute the allocation, not the existence, of the problem.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    reading_contest_under_determination,
    'Is the mitigation imperative correctly read as portfolio optimization, as opportunity-cost ranking, or as a demand for systems transition?',
    'Compare the readings on their own criteria: deployment outcomes per dollar, reliability outcomes, and the distribution of authority in the resulting systems. No single empirical measurement adjudicates all three.',
    'The reading determines the beneficiary set (nuclear in or out), the primary victim set (fossil fuels vs centralized incumbents), and whether the constraint computes as coordination or extraction.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(reading_contest_under_determination, conceptual, 'Which reading of the mitigation kernel is structurally correct.').

omega_variable(
    baseload_necessity,
    'Is firm, dispatchable baseload from nuclear actually necessary for a reliable low-carbon grid, or can storage, transmission, demand flexibility and overbuilt variable renewables substitute at comparable cost?',
    'Capacity-expansion modeling with current storage and interconnection costs, plus empirical reliability data from high-variable-renewable systems.',
    'If nuclear is necessary, the coordination function is real and the measured extraction is partly the price of reliability. If it is not, nuclear support is rent and the constraint is more extractive than the reading claims.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(baseload_necessity, empirical, 'Whether nuclear baseload is technically necessary.').

omega_variable(
    subsidy_incidence,
    'How much of the support flowing to nuclear operators is inframarginal payment for output that would be produced anyway, rather than payment for firm-capacity services?',
    'Plant-level production costs, capacity-market clearing prices and counterfactual retirement analysis.',
    'High inframarginal incidence would make the receipt seat the nuclear operators and move the classification toward snare; low incidence supports the coordination reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(subsidy_incidence, empirical, 'Whether nuclear support pays for service or for rents.').

omega_variable(
    fossil_victim_baseline,
    'Are fossil fuel incumbents victims of this constraint, or holders of historical privileges the constraint is correcting?',
    'Incidence analysis comparing asset values and returns with and without the policy regime, including stranded-asset valuations and the counterfactual of unpriced emissions.',
    'If the baseline is privilege, fossil directionality shifts toward beneficiary of an uncorrected status quo and the victim set shrinks; if the baseline is prior legitimate investment, the victim claim stands.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(fossil_victim_baseline, conceptual, 'Baseline-dependence of fossil victimhood.').

omega_variable(
    ratepayer_net_position,
    'Is the net position of electricity ratepayers positive or negative under the support regime?',
    'Distributional analysis of bill impacts against monetized air-quality, reliability and climate benefits, by income group.',
    'If net positive, ratepayers belong with beneficiaries and directionality should shift accordingly; if net negative, the cost-bearer classification stands.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(ratepayer_net_position, empirical, 'Whether households net gain or net pay.').

omega_variable(
    waste_and_accident_externality,
    'Does the carbon-intensity criterion leave out nuclear waste and accident risk that falls on host communities and future generations?',
    'Probabilistic risk assessment, waste-repository cost accounting and comparison with the externalities of low-carbon alternatives.',
    'If the omitted externalities are large, nuclear''s position as a beneficiary overstates its social value and host communities'' paid costs should raise the constraint''s effective extraction.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(waste_and_accident_externality, empirical, 'Whether omitted nuclear externalities change the portfolio ranking.').

omega_variable(
    discount_rate_choice,
    'Which discount rate and risk attitude should rank the portfolio, given that nuclear''s costs are front-loaded and long-lived while renewables'' are the reverse?',
    'Sensitivity analysis across social discount rates; there is no fact that fixes the rate.',
    'Low discount rates favor capital-intensive, long-lived nuclear; high rates favor fast, modular deployment. The reading''s conclusion is rate-dependent.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(discount_rate_choice, preference, 'Value-dependence of the portfolio ranking on discounting.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(climate_mitigation_imperative__portfolio_optimization_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(clim_tr_t0, climate_mitigation_imperative__portfolio_optimization_reading, theater_ratio, 0, 0.15).
narrative_ontology:measurement(clim_tr_t5, climate_mitigation_imperative__portfolio_optimization_reading, theater_ratio, 5, 0.2).
narrative_ontology:measurement(clim_tr_t10, climate_mitigation_imperative__portfolio_optimization_reading, theater_ratio, 10, 0.24).
narrative_ontology:measurement(clim_tr_t15, climate_mitigation_imperative__portfolio_optimization_reading, theater_ratio, 15, 0.29).
narrative_ontology:measurement(clim_tr_t20, climate_mitigation_imperative__portfolio_optimization_reading, theater_ratio, 20, 0.34).
narrative_ontology:measurement(clim_tr_t25, climate_mitigation_imperative__portfolio_optimization_reading, theater_ratio, 25, 0.38).
narrative_ontology:measurement(clim_tr_t30, climate_mitigation_imperative__portfolio_optimization_reading, theater_ratio, 30, 0.42).

% Extraction over time
narrative_ontology:measurement(clim_be_t0, climate_mitigation_imperative__portfolio_optimization_reading, base_extractiveness, 0, 0.28).
narrative_ontology:measurement(clim_be_t5, climate_mitigation_imperative__portfolio_optimization_reading, base_extractiveness, 5, 0.33).
narrative_ontology:measurement(clim_be_t10, climate_mitigation_imperative__portfolio_optimization_reading, base_extractiveness, 10, 0.37).
narrative_ontology:measurement(clim_be_t15, climate_mitigation_imperative__portfolio_optimization_reading, base_extractiveness, 15, 0.41).
narrative_ontology:measurement(clim_be_t20, climate_mitigation_imperative__portfolio_optimization_reading, base_extractiveness, 20, 0.44).
narrative_ontology:measurement(clim_be_t25, climate_mitigation_imperative__portfolio_optimization_reading, base_extractiveness, 25, 0.46).
narrative_ontology:measurement(clim_be_t30, climate_mitigation_imperative__portfolio_optimization_reading, base_extractiveness, 30, 0.48).

% Suppression requirement over time
narrative_ontology:measurement(clim_su_t0, climate_mitigation_imperative__portfolio_optimization_reading, suppression_requirement, 0, 0.22).
narrative_ontology:measurement(clim_su_t5, climate_mitigation_imperative__portfolio_optimization_reading, suppression_requirement, 5, 0.3).
narrative_ontology:measurement(clim_su_t10, climate_mitigation_imperative__portfolio_optimization_reading, suppression_requirement, 10, 0.37).
narrative_ontology:measurement(clim_su_t15, climate_mitigation_imperative__portfolio_optimization_reading, suppression_requirement, 15, 0.43).
narrative_ontology:measurement(clim_su_t20, climate_mitigation_imperative__portfolio_optimization_reading, suppression_requirement, 20, 0.48).
narrative_ontology:measurement(clim_su_t25, climate_mitigation_imperative__portfolio_optimization_reading, suppression_requirement, 25, 0.52).
narrative_ontology:measurement(clim_su_t30, climate_mitigation_imperative__portfolio_optimization_reading, suppression_requirement, 30, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(climate_mitigation_imperative__portfolio_optimization_reading, resource_allocation).
narrative_ontology:affects_constraint(climate_mitigation_imperative__portfolio_optimization_reading, climate_mitigation_imperative__opportunity_cost_reading).
narrative_ontology:affects_constraint(climate_mitigation_imperative__portfolio_optimization_reading, climate_mitigation_imperative__systems_transition_reading).

% DUAL FORMULATION NOTE:
% The three readings share a kernel but not a constraint: the portfolio reading counts every low-carbon source by carbon intensity, the opportunity-cost reading ranks the same sources by marginal abatement cost, and the systems-transition reading judges them by who controls the resulting system. They are linked as a family rather than merged into one story because their epsilon values, beneficiary sets and primary victims differ.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

% ============================================================================
% CONSTRAINT STORY: market_naturalization__beneficiary_maintained_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_market_naturalization__beneficiary_maintained_reading, []).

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
 *   constraint_id: market_naturalization__beneficiary_maintained_reading
 *   human_readable: Beneficiary-Maintained Market Dominance
 *   domain: political_economy/economic_history/institutional_analysis
 *
 * SUMMARY:
 *   Concentrated market position persists, in this account, because incumbent
 *   capital holders defend it. The defense runs through channels that share
 *   one structure: merger clearance standards that permit successive
 *   acquisitions, contracts and technical standards that close distribution
 *   chokepoints, patent and copyright portfolios, trade-association lobbying
 *   and campaign finance, and a revolving labor market between the agencies
 *   and the firms they oversee. The arrangement does coordinate - it settles
 *   transactions, allocates capital, and enforces contracts at scale. It also
 *   transfers: prices, wages, supply terms, and forgone entry move surplus
 *   from consumers, workers, suppliers, and would-be competitors toward
 *   incumbents. Metrics are authored for the standing arrangement, not for a
 *   hypothetical competitive alternative. Extractiveness is high because the
 *   transfer is large and because the cost of maintaining it (legal,
 *   lobbying, compliance, enforcement) is real. Suppression is substantial
 *   because exits are made non-viable at scale rather than formally
 *   forbidden. Theater is moderate because the efficiency and
 *   consumer-welfare justifications do real work while increasingly diverging
 *   from outcomes.
 *
 * KEY AGENTS:
 *   - incumbent_capital_holders: beneficiary and agenda setter (institutional/arbitrage) - funds and staffs the defense, receives the surplus
 *   - dominant_incumbent_firms: beneficiary (organized/mobile) - operates the concentrated position and defends the rules that protect it
 *   - antitrust_enforcement_agencies: agenda setter (institutional/constrained) - administers the standards, partially captured
 *   - new_entrants: target (moderate/constrained) - faces exclusion, capital barriers, and acquisition
 *   - wage_earners: target (organized/constrained) - concentrated employers set terms, partial collective voice
 *   - dependent_suppliers: target (moderate/constrained) - terms set by dominant buyers
 *   - household_consumers: target with incidental benefit (moderate/constrained) - pays prices, receives scale
 *   - antimonopoly_public_interest_tradition: excluded voice (organized/constrained) - argues for structural remedies, does not set standards
 *   - economics_profession: analytical observer (analytical/analytical) - supplies the welfare standards used to judge the arrangement
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(market_naturalization__beneficiary_maintained_reading, 0.72).
domain_priors:suppression_score(market_naturalization__beneficiary_maintained_reading, 0.66).
domain_priors:theater_ratio(market_naturalization__beneficiary_maintained_reading, 0.5).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(market_naturalization__beneficiary_maintained_reading, extractiveness, 0.72).
narrative_ontology:constraint_metric(market_naturalization__beneficiary_maintained_reading, suppression_requirement, 0.66).
narrative_ontology:constraint_metric(market_naturalization__beneficiary_maintained_reading, theater_ratio, 0.5).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(market_naturalization__beneficiary_maintained_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(market_naturalization__beneficiary_maintained_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(market_naturalization__beneficiary_maintained_reading, tangled_rope).
narrative_ontology:human_readable(market_naturalization__beneficiary_maintained_reading, "Beneficiary-Maintained Market Dominance").
narrative_ontology:topic_domain(market_naturalization__beneficiary_maintained_reading, "political_economy/economic_history/institutional_analysis").

domain_priors:requires_active_enforcement(market_naturalization__beneficiary_maintained_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(market_naturalization__beneficiary_maintained_reading, '3c5fa69a-1c58-470a-8d6d-52c6e2f6e45c').
narrative_ontology:cs_kernel_codification('3c5fa69a-1c58-470a-8d6d-52c6e2f6e45c', implicit).
narrative_ontology:cs_authority_grounding('3c5fa69a-1c58-470a-8d6d-52c6e2f6e45c', extraction).
narrative_ontology:cs_interpretation_layer_present('3c5fa69a-1c58-470a-8d6d-52c6e2f6e45c').
narrative_ontology:cs_reading_relation('3c5fa69a-1c58-470a-8d6d-52c6e2f6e45c', market_naturalization__lapsed_alternative_reading, forecloses).
narrative_ontology:cs_reading_relation('3c5fa69a-1c58-470a-8d6d-52c6e2f6e45c', market_naturalization__hybrid_reading, influences).
narrative_ontology:cs_axiom('3c5fa69a-1c58-470a-8d6d-52c6e2f6e45c', foundational, dominance_persists_only_through_active_defense).
narrative_ontology:cs_axiom_status(dominance_persists_only_through_active_defense, holdable).
narrative_ontology:cs_axiom_grounding('3c5fa69a-1c58-470a-8d6d-52c6e2f6e45c', dominance_persists_only_through_active_defense, empirically_contingent).
narrative_ontology:cs_axiom('3c5fa69a-1c58-470a-8d6d-52c6e2f6e45c', foundational, incumbent_capital_holders_capture_the_maintained_surplus).
narrative_ontology:cs_axiom_status(incumbent_capital_holders_capture_the_maintained_surplus, holdable).
narrative_ontology:cs_axiom_grounding('3c5fa69a-1c58-470a-8d6d-52c6e2f6e45c', incumbent_capital_holders_capture_the_maintained_surplus, empirically_contingent).
narrative_ontology:cs_axiom('3c5fa69a-1c58-470a-8d6d-52c6e2f6e45c', secondary, consumer_welfare_standard_narrows_the_visible_transfer).
narrative_ontology:cs_axiom_status(consumer_welfare_standard_narrows_the_visible_transfer, holdable).
narrative_ontology:cs_axiom_grounding('3c5fa69a-1c58-470a-8d6d-52c6e2f6e45c', consumer_welfare_standard_narrows_the_visible_transfer, conventional).
narrative_ontology:cs_reference_frame('3c5fa69a-1c58-470a-8d6d-52c6e2f6e45c', contestable_market_order).
narrative_ontology:cs_drift_state('3c5fa69a-1c58-470a-8d6d-52c6e2f6e45c', contemporary_concentration_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('3c5fa69a-1c58-470a-8d6d-52c6e2f6e45c', '').
narrative_ontology:cs_kernel_id(market_naturalization__beneficiary_maintained_reading, market_naturalization).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(market_naturalization__beneficiary_maintained_reading, incumbent_capital_holders).
narrative_ontology:constraint_beneficiary(market_naturalization__beneficiary_maintained_reading, dominant_incumbent_firms).
narrative_ontology:constraint_victim(market_naturalization__beneficiary_maintained_reading, new_entrants).
narrative_ontology:constraint_victim(market_naturalization__beneficiary_maintained_reading, wage_earners).
narrative_ontology:constraint_victim(market_naturalization__beneficiary_maintained_reading, dependent_suppliers).
narrative_ontology:constraint_victim(market_naturalization__beneficiary_maintained_reading, household_consumers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(market_naturalization__beneficiary_maintained_reading, household_consumers).
narrative_ontology:constraint_vindicates(market_naturalization__beneficiary_maintained_reading, consumer_welfare_standard).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Own concentrated equity in dominant firms and can move capital across sectors, asset classes, and jurisdictions faster than any other seat. They finance trade associations, campaign contributions, and litigation, and their former executives and advisers staff the agencies and courts that define competition. The arrangement returns profits and asset appreciation to them; exiting any single market is routine, which is precisely why they can afford to stay inside the system that protects the position.
narrative_ontology:constraint_stakeholder(market_naturalization__beneficiary_maintained_reading, incumbent_capital_holders, agenda_setter,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(market_naturalization__beneficiary_maintained_reading, incumbent_capital_holders, beneficiary).

% Operate at scale in concentrated markets: they set prices and terms, control key inputs and distribution chokepoints, and use standards, contracts, and litigation to keep challengers small. They can diversify into new sectors and relocate operations, but the position they hold is itself a product of the rules they help shape, so they defend the rules as much as the market.
narrative_ontology:constraint_stakeholder(market_naturalization__beneficiary_maintained_reading, dominant_incumbent_firms, beneficiary,
    organized, generational, mobile, global).

% Review mergers, investigate conduct, and write the guidelines that decide what counts as competition. Their budgets come from legislatures, their leadership rotates through the industries they supervise, and their standards are shaped by the economics profession. They can block a dominant firm or clear it, and the choice is contested inside the agency, but they cannot exit the mandate: they must produce a decision under the standards that exist.
narrative_ontology:constraint_stakeholder(market_naturalization__beneficiary_maintained_reading, antitrust_enforcement_agencies, agenda_setter,
    institutional, generational, constrained, national).

% Try to build share against incumbents with pricing power, patents, platform access, and distribution control. They face capital costs, exclusive contracts, below-cost pricing, and the standing risk of acquisition or squeeze. They can sue, sell, or find a niche the incumbents have not closed, but they cannot scale without the access the incumbents control.
narrative_ontology:constraint_stakeholder(market_naturalization__beneficiary_maintained_reading, new_entrants, payer,
    moderate, biographical, constrained, national).

% Work for incumbents or their dependents and face concentrated employers in many local labor markets. Wages, benefits, and schedule terms shift with how concentrated their employers are. Unions and labor boards give partial voice, and some workers can move, but most cannot relocate the way capital relocates.
narrative_ontology:constraint_stakeholder(market_naturalization__beneficiary_maintained_reading, wage_earners, payer,
    organized, biographical, constrained, national).

% Sell into a small number of dominant buyers or platforms and must meet their terms on price, timing, exclusivity, and standards. They carry inventory and capital risk, and the loss of one contract can end a business. They can try to diversify customers, but the buyers' scale makes alternatives scarce.
narrative_ontology:constraint_stakeholder(market_naturalization__beneficiary_maintained_reading, dependent_suppliers, payer,
    moderate, biographical, constrained, regional).

% Buy from concentrated sellers and pay prices that reflect market power where it exists, while receiving real scale benefits: reliability, standardization, and lower unit costs in some sectors. They can substitute across products and can organize, but they cannot exit the structure of exchange; they can only choose within it.
narrative_ontology:constraint_stakeholder(market_naturalization__beneficiary_maintained_reading, household_consumers, payer,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(market_naturalization__beneficiary_maintained_reading, household_consumers, beneficiary).

% Lawyers, economists, historians, and organizers who argue for structural separation, open access, and enforced entry. They file comments, testify, publish, and litigate, but they do not set the standards that govern case selection or merger review. They would ask different questions first, and they are heard at the margins of proceedings rather than in the room where the standards are written.
narrative_ontology:constraint_stakeholder(market_naturalization__beneficiary_maintained_reading, antimonopoly_public_interest_tradition, excluded,
    organized, generational, constrained, national).

% Supplies the models and welfare standards that agencies and courts use to judge conduct and mergers. Its dominant framework treats price effects as the measure of harm, while empirical industrial organization and newer antitrust scholarship produce different readings of the same evidence. It holds no operational power over cases but substantial authority over what counts as a reason.
narrative_ontology:constraint_stakeholder(market_naturalization__beneficiary_maintained_reading, economics_profession, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(market_naturalization__beneficiary_maintained_reading, incumbent_capital_holders).
narrative_ontology:fixing_cost_class(market_naturalization__beneficiary_maintained_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Settles transactions, allocates capital and goods, and enforces contracts at scale; concentrated firms also supply standardization, reliability, and the scale that underlies long-horizon investment.
% TRANSFER_FUNCTION: Moves surplus from consumers (prices), workers (wage and schedule terms), suppliers (buyer terms), and would-be entrants (foregone entry) to incumbent capital holders and dominant firms, and moves the cost of maintaining the arrangement onto the same payers.
% ABSENT_VOICES: Would-be competitors who never obtain capital, workers in non-unionized concentrated labor markets, and consumers who do not organize. The antimonopoly tradition speaks for them but is itself a marginal seat; they are kept out less by formal exclusion than by the cost of being heard.
% DISAPPEARANCE_RATIONALE: If the defense apparatus vanished overnight - open distribution, enforced entry, no exclusionary contracts, structural separation - market shares would churn, markups would compress, the capital share of income would fall, incumbent valuations would reprice, and the labor and supplier seats would bargain under different terms. The coordination functions (allocation, contract enforcement) would not vanish with it; a different arrangement would supply them.
% FOUNDING_PROBLEM: How to keep the gains from large-scale enterprise while preventing private control over the terms of essential exchange - the trust-era problem of price-fixing, vertical foreclosure, and private governance over infrastructure on which others depend.
% FOUNDING_PROBLEM_CORROBORATION: Incumbent firms and their associations attest the problem is now scale competition from abroad and that breaking up successful firms would destroy the only entities able to compete. Independent economic historians, labor economists, and the antimonopoly legal tradition attest the problem has returned in a new form. No single body adjudicates the status, and the agencies that would have to are the same ones the incumbents help staff.
narrative_ontology:disappearance_verdict(market_naturalization__beneficiary_maintained_reading, world_rearranges).
narrative_ontology:founding_problem_status(market_naturalization__beneficiary_maintained_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(market_naturalization__beneficiary_maintained_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(market_naturalization__beneficiary_maintained_reading, 'none', 1).
narrative_ontology:epsilon_provenance(market_naturalization__beneficiary_maintained_reading, 0.72, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(market_naturalization__beneficiary_maintained_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(market_naturalization__beneficiary_maintained_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(market_naturalization__beneficiary_maintained_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Claim and metrics are authored independently. Claimed type is tangled_rope: the market order coordinates genuinely, and the dominance layer transfers asymmetrically through the same institutions, so the structure must be actively enforced. Metrics describe the operation. Extractiveness ends at 0.72: markups, buyer power over suppliers, employer concentration in labor markets, and acquisition of would-be rivals all move surplus to the same seats, and maintenance costs (litigation, lobbying, compliance) are largely socialized onto the payers. Suppression ends at 0.66: alternatives are not illegal but are made uneconomic at scale, which is why formal freedom coexists with effective closure. Theater ends at 0.50: roughly half of the doctrinal and public-relations activity is justification rather than protection, and the share rises as concentration rises because the gap between the efficiency story and observed outcomes widens. Accessibility collapse is 0.55: alternatives (cooperatives, mutuals, public options, open standards, structural separation) exist and are legally reachable but capital-intensive. Resistance is 0.55: antimonopoly lawyers, organized labor, independent business associations, and some regulators push back, and incumbents push back harder. All temporal series share one grid (0, 5, 10, 15, 20, 25, 30, indexing 1995-2025) so no metric is sampled at a point where another was not.
 *
 * PERSPECTIVAL GAP:
 *   From the capital-holder and firm seats the arrangement looks like stewardship: property rights, scale economies, reliability, and the defense of a successful enterprise against free-riders. From the entrant seat it looks like a closed door with a litigation budget attached. From the worker and supplier seats it looks like terms set in rooms they do not enter. From the agency seat it looks like a constrained mandate: the law it enforces was written by the same legislature the incumbents finance. The seats diverge chiefly on exit options - capital is arbitrage-mobile across jurisdictions and asset classes, while labor, suppliers, and entrants are constrained to the market in which the terms are set.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are declared where surplus lands: incumbent_capital_holders and dominant_incumbent_firms. Victims are declared where costs land: new_entrants, wage_earners, dependent_suppliers, household_consumers. The engine derives low d for the declared beneficiaries and high d for the declared victims, with trapped or identity-locked seats nearer the full-target end; here the constrained seats (entrants, workers, suppliers) sit nearer the target end than consumers, who can substitute across products and therefore retain partial mobility inside the structure. The antitrust agency is an agenda setter, neither declared beneficiary nor declared victim, so it falls to the power-atom fallback. I did not override institutional d because the override is keyed to the power atom and would also move the capital holders away from the beneficiary end - a worse error than leaving the agency at its fallback; the degree of agency capture is recorded as an omega instead. The receipt is named to the capital-holding seat rather than to the firm: the firm is the vehicle, ownership claims are where the surplus lands.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem was private governance of essential exchange by concentrated firms. Its status is contested: incumbents attest that the problem is now foreign scale competition and that the remedy would destroy the only firms able to compete; critics attest that the problem has returned in a new form. Because the status is contested rather than dead, the mismatch consumer should not flag a zombie here, and the theater ratio (0.50) is the measurement that would show inertial drift if defense expenditures fell while shares held. The classification also prevents the opposite mislabel: because the coordination function is real, calling the arrangement pure transfer would overstate the case and would make the payers' partial benefit (scale, reliability, lower unit prices in some sectors) invisible. Conversely, calling it pure coordination would erase the named payers and the enforcement budget.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    reading_discrimination_maintenance_vs_inertia,
    'Does concentrated market position persist because beneficiaries actively defend it, or because it is an inert closure that persists without maintenance?',
    'Measure defensive activity (lobbying outlays, merger challenges and settlements, exclusionary-contract litigation, standard-setting participation, revolving-door staffing) against share persistence over the same interval; if shares hold with negligible defensive activity the inert account gains, and if defensive activity tracks share stability this reading''s commitment is confirmed.',
    'If the inert account wins, the constraint should be re-read as a lapsed closure with a low maintenance budget; if maintenance tracks persistence, the active-defense reading stands and the suppression metric is the mechanism.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(reading_discrimination_maintenance_vs_inertia, empirical, 'Whether dominance persistence is actively maintained or inert.').

omega_variable(
    rent_versus_efficiency_source,
    'Are incumbent returns rents from market power or rewards for superior efficiency and scale economies?',
    'Decompose markups and profitability, study entry and exit after deregulation or structural separation, and estimate plant-level cost curves for the same products.',
    'If rents dominate, the measured extractiveness is real and the coordination justification is thin; if efficiency dominates, the extractiveness is overstated and the coordination function carries most of the arrangement.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(rent_versus_efficiency_source, empirical, 'Whether incumbent returns are monopoly rents or efficiency rewards.').

omega_variable(
    enforcement_agency_capture_degree,
    'How far is competition enforcement captured by the incumbents it supervises, versus constrained but independent?',
    'Audit case selection, settlement terms, staffing origins, and post-agency employment, and compare across jurisdictions with different appointment and funding rules.',
    'High capture would place the agency nearer the beneficiary end than its agenda-setter role suggests; low capture would leave it nearer symmetric and would attribute the suppression metric to the incumbents rather than to the state.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(enforcement_agency_capture_degree, empirical, 'Degree of capture of the enforcing agency.').

omega_variable(
    who_receives_the_surplus,
    'Do the gains of dominance accrue to a narrow capital-holding class, or are they spread through workers, pension funds, and consumers?',
    'Trace equity ownership through funds, account for labor share in the same firms, and estimate consumer price incidence in concentrated sectors.',
    'Narrow ownership supports naming the capital-holding seat as the receipt and sharpens the beneficiary/payer split; broad ownership would diffuse the receipt and weaken the class structure the reading asserts.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(who_receives_the_surplus, empirical, 'Distribution of the gains from concentrated market position.').

omega_variable(
    kernel_framing_naturalness_vs_legitimacy,
    'Is the kernel best framed as a naturalness claim (market outcomes are spontaneous) or as a legitimacy claim (what counts as a fair market is adjudicated by an authority)?',
    'Compare how each framing classifies the same evidence: a naturalness framing reads persistent concentration as equilibrium, while a legitimacy framing reads it as an administered outcome that requires justification.',
    'Under the naturalness framing the constraint would look like a fact of nature from the beneficiary seat; under the legitimacy framing it is a maintained authority structure. This story adopts the legitimacy framing and the classification follows from it.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(kernel_framing_naturalness_vs_legitimacy, conceptual, 'Framing choice for the market-naturalization kernel.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(market_naturalization__beneficiary_maintained_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(mark_tr_t0, market_naturalization__beneficiary_maintained_reading, theater_ratio, 0, 0.3).
narrative_ontology:measurement(mark_tr_t5, market_naturalization__beneficiary_maintained_reading, theater_ratio, 5, 0.33).
narrative_ontology:measurement(mark_tr_t10, market_naturalization__beneficiary_maintained_reading, theater_ratio, 10, 0.36).
narrative_ontology:measurement(mark_tr_t15, market_naturalization__beneficiary_maintained_reading, theater_ratio, 15, 0.4).
narrative_ontology:measurement(mark_tr_t20, market_naturalization__beneficiary_maintained_reading, theater_ratio, 20, 0.44).
narrative_ontology:measurement(mark_tr_t25, market_naturalization__beneficiary_maintained_reading, theater_ratio, 25, 0.48).
narrative_ontology:measurement(mark_tr_t30, market_naturalization__beneficiary_maintained_reading, theater_ratio, 30, 0.5).

% Extraction over time
narrative_ontology:measurement(mark_be_t0, market_naturalization__beneficiary_maintained_reading, base_extractiveness, 0, 0.55).
narrative_ontology:measurement(mark_be_t5, market_naturalization__beneficiary_maintained_reading, base_extractiveness, 5, 0.58).
narrative_ontology:measurement(mark_be_t10, market_naturalization__beneficiary_maintained_reading, base_extractiveness, 10, 0.62).
narrative_ontology:measurement(mark_be_t15, market_naturalization__beneficiary_maintained_reading, base_extractiveness, 15, 0.65).
narrative_ontology:measurement(mark_be_t20, market_naturalization__beneficiary_maintained_reading, base_extractiveness, 20, 0.68).
narrative_ontology:measurement(mark_be_t25, market_naturalization__beneficiary_maintained_reading, base_extractiveness, 25, 0.71).
narrative_ontology:measurement(mark_be_t30, market_naturalization__beneficiary_maintained_reading, base_extractiveness, 30, 0.72).

% Suppression requirement over time
narrative_ontology:measurement(mark_su_t0, market_naturalization__beneficiary_maintained_reading, suppression_requirement, 0, 0.48).
narrative_ontology:measurement(mark_su_t5, market_naturalization__beneficiary_maintained_reading, suppression_requirement, 5, 0.52).
narrative_ontology:measurement(mark_su_t10, market_naturalization__beneficiary_maintained_reading, suppression_requirement, 10, 0.56).
narrative_ontology:measurement(mark_su_t15, market_naturalization__beneficiary_maintained_reading, suppression_requirement, 15, 0.6).
narrative_ontology:measurement(mark_su_t20, market_naturalization__beneficiary_maintained_reading, suppression_requirement, 20, 0.63).
narrative_ontology:measurement(mark_su_t25, market_naturalization__beneficiary_maintained_reading, suppression_requirement, 25, 0.65).
narrative_ontology:measurement(mark_su_t30, market_naturalization__beneficiary_maintained_reading, suppression_requirement, 30, 0.66).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(market_naturalization__beneficiary_maintained_reading, resource_allocation).
narrative_ontology:affects_constraint(market_naturalization__beneficiary_maintained_reading, market_naturalization__lapsed_alternative_reading).
narrative_ontology:affects_constraint(market_naturalization__beneficiary_maintained_reading, market_naturalization__hybrid_reading).

% DUAL FORMULATION NOTE:
% The market-naturalization kernel decomposes into three readings sharing one referent (standing concentrated market position) but differing on persistence mechanism: active beneficiary maintenance (this story), lapsed closure (lapsed_alternative_reading), and mixed (hybrid_reading). They are separate constraints because the defense expenditure, suppression, and extractiveness each reading attributes differ substantially; folding them into one story with a maintenance parameter would violate epsilon-invariance.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

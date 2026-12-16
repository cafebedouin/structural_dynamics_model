% ============================================================================
% CONSTRAINT STORY: climate_mitigation_legitimacy__renewable_primacy_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_climate_mitigation_legitimacy__renewable_primacy_reading, []).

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
    narrative_ontology:measurement_basis/2,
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
 *   constraint_id: climate_mitigation_legitimacy__renewable_primacy_reading
 *   human_readable: Renewable-Primacy Decarbonization Pathway Regime
 *   domain: energy_policy/climate_mitigation
 *
 * SUMMARY:
 *   This constraint is the renewable_primacy_reading of the
 *   climate_mitigation_legitimacy kernel. The arrangement under assessment is
 *   the pathway-selection regime that privileges utility-scale and
 *   distributed renewables plus storage as the primary route to full
 *   decarbonization and correspondingly de-prioritizes nuclear. The regime is
 *   not one statute: it is the coupled set of production and investment tax
 *   credits, portfolio standards, interconnection-queue priority, capacity
 *   accreditation rules, storage procurement mandates, and planning
 *   conventions that together decide where electricity-sector capital goes.
 *   In this reading the arrangement is a genuine coordination success -
 *   modular siting, short capital cycles, and a steep learning curve let a
 *   jurisdiction decarbonize without waiting on a fifteen-year,
 *   multi-billion-dollar construction project - and nuclear capital appears
 *   as a sink that delays cheaper deployment, which is why the nuclear fleet
 *   sits on the cost-bearing side of this reading's ledger. Decomposition
 *   note: the four readings share the same referent but not the same epsilon.
 *   This reading measures moderate extractiveness (0.47) because it counts
 *   the credit and capacity transfers as bounded rent capture riding on real
 *   delivered energy. The baseload_necessity reading assesses the same regime
 *   as substantially more extractive, because it counts unpaid firm capacity
 *   and the suppressed alternative as the dominant cost. The
 *   portfolio_pragmatism reading sits between them. The degrowth_sufficiency
 *   reading contests the frame itself and would locate the extraction in the
 *   supply-expansion logic regardless of mix. The four are linked as a
 *   constraint family; none is a measurement parameter of another.
 *
 * KEY AGENTS:
 *   - renewable_energy_developers: Primary beneficiary and the seat the transfers accrue to (powerful/mobile) - receive credits, capacity payments, and queue positions
 *   - battery_storage_manufacturers: Beneficiary (powerful/arbitrage) - capture learning-curve subsidies and procurement mandates
 *   - grid_regulatory_commissions: Agenda setter (institutional/constrained) - administer the accreditation, queue, and eligibility rules that constitute the preference
 *   - nuclear_generating_utilities: Primary target (powerful/constrained) - firm output thinly compensated, credits and accreditation denied, sunk capital outlasted by obligations
 *   - nuclear_host_communities: Target (powerless/trapped) - host the plant and the spent fuel, no seat at the market-design table
 *   - residential_ratepayers: Dual seat (moderate/constrained) - pay the surcharges now, receive the cost benefit later only if the reading's claim holds
 *   - distributed_generation_owners: Beneficiary (moderate/constrained) - privileged in planning language, exposed to credit revisions after sunk investment
 *   - environmental_advocacy_coalitions: Beneficiary (organized/mobile) - organizational standing validated by the regime
 *   - critical_mineral_mining_communities: Excluded (powerless/trapped) - supply the material precondition without representation in the planning forums
 *   - energy_system_modelers: Analytical observer (analytical/analytical) - produce the cost comparisons every seat cites, with assumptions that decide the ranking
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(climate_mitigation_legitimacy__renewable_primacy_reading, 0.47).
domain_priors:suppression_score(climate_mitigation_legitimacy__renewable_primacy_reading, 0.42).
domain_priors:theater_ratio(climate_mitigation_legitimacy__renewable_primacy_reading, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(climate_mitigation_legitimacy__renewable_primacy_reading, extractiveness, 0.47).
narrative_ontology:constraint_metric(climate_mitigation_legitimacy__renewable_primacy_reading, suppression_requirement, 0.42).
narrative_ontology:constraint_metric(climate_mitigation_legitimacy__renewable_primacy_reading, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(climate_mitigation_legitimacy__renewable_primacy_reading, accessibility_collapse, 0.38).
narrative_ontology:constraint_metric(climate_mitigation_legitimacy__renewable_primacy_reading, resistance, 0.52).

% --- Constraint claim ---
narrative_ontology:constraint_claim(climate_mitigation_legitimacy__renewable_primacy_reading, tangled_rope).
narrative_ontology:human_readable(climate_mitigation_legitimacy__renewable_primacy_reading, "Renewable-Primacy Decarbonization Pathway Regime").
narrative_ontology:topic_domain(climate_mitigation_legitimacy__renewable_primacy_reading, "energy_policy/climate_mitigation").

domain_priors:requires_active_enforcement(climate_mitigation_legitimacy__renewable_primacy_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(climate_mitigation_legitimacy__renewable_primacy_reading, 'a605b782-8d2a-4fad-8574-4225d474960b').
narrative_ontology:cs_kernel_codification('a605b782-8d2a-4fad-8574-4225d474960b', distributed).
narrative_ontology:cs_authority_grounding('a605b782-8d2a-4fad-8574-4225d474960b', distributed).
narrative_ontology:cs_reading_relation('a605b782-8d2a-4fad-8574-4225d474960b', climate_mitigation_legitimacy__baseload_necessity_reading, forecloses).
narrative_ontology:cs_reading_relation('a605b782-8d2a-4fad-8574-4225d474960b', climate_mitigation_legitimacy__portfolio_pragmatism_reading, influences).
narrative_ontology:cs_reading_relation('a605b782-8d2a-4fad-8574-4225d474960b', climate_mitigation_legitimacy__degrowth_sufficiency_reading, coexists_with).
narrative_ontology:cs_axiom('a605b782-8d2a-4fad-8574-4225d474960b', foundational, storage_portfolio_displaces_baseload_requirement).
narrative_ontology:cs_axiom_status(storage_portfolio_displaces_baseload_requirement, holdable).
narrative_ontology:cs_axiom_grounding('a605b782-8d2a-4fad-8574-4225d474960b', storage_portfolio_displaces_baseload_requirement, empirically_contingent).
narrative_ontology:cs_axiom('a605b782-8d2a-4fad-8574-4225d474960b', foundational, shorter_capital_cycles_dominate_mitigation_timing).
narrative_ontology:cs_axiom_status(shorter_capital_cycles_dominate_mitigation_timing, holdable).
narrative_ontology:cs_axiom_grounding('a605b782-8d2a-4fad-8574-4225d474960b', shorter_capital_cycles_dominate_mitigation_timing, instrumental).
narrative_ontology:cs_axiom('a605b782-8d2a-4fad-8574-4225d474960b', secondary, distributed_siting_reduces_veto_and_lead_time).
narrative_ontology:cs_axiom_status(distributed_siting_reduces_veto_and_lead_time, holdable).
narrative_ontology:cs_axiom_grounding('a605b782-8d2a-4fad-8574-4225d474960b', distributed_siting_reduces_veto_and_lead_time, empirically_contingent).
narrative_ontology:cs_reference_frame('a605b782-8d2a-4fad-8574-4225d474960b', modular_learning_curve_least_cost).
narrative_ontology:cs_drift_state('a605b782-8d2a-4fad-8574-4225d474960b', high_penetration_reliability_era, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('a605b782-8d2a-4fad-8574-4225d474960b', '').
narrative_ontology:cs_kernel_id(climate_mitigation_legitimacy__renewable_primacy_reading, climate_mitigation_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(climate_mitigation_legitimacy__renewable_primacy_reading, renewable_energy_developers).
narrative_ontology:constraint_beneficiary(climate_mitigation_legitimacy__renewable_primacy_reading, battery_storage_manufacturers).
narrative_ontology:constraint_beneficiary(climate_mitigation_legitimacy__renewable_primacy_reading, distributed_generation_owners).
narrative_ontology:constraint_beneficiary(climate_mitigation_legitimacy__renewable_primacy_reading, environmental_advocacy_coalitions).
narrative_ontology:constraint_victim(climate_mitigation_legitimacy__renewable_primacy_reading, nuclear_generating_utilities).
narrative_ontology:constraint_victim(climate_mitigation_legitimacy__renewable_primacy_reading, nuclear_host_communities).
narrative_ontology:constraint_victim(climate_mitigation_legitimacy__renewable_primacy_reading, residential_ratepayers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(climate_mitigation_legitimacy__renewable_primacy_reading, residential_ratepayers).
narrative_ontology:constraint_vindicates(climate_mitigation_legitimacy__renewable_primacy_reading, storage_learning_curve_extrapolation).
narrative_ontology:constraint_vindicates(climate_mitigation_legitimacy__renewable_primacy_reading, modular_deployment_speed_advantage).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the rules that constitute the preference: capacity accreditation, interconnection queue order, credit eligibility, portfolio standards, and storage procurement mandates. Justifies the preference as correcting an unpriced carbon externality and as compensating for decades of baseload subsidies. Does not itself collect the transfers, but decides who is eligible for them and is bound by statutory mandates it cannot unilaterally rewrite.
narrative_ontology:constraint_stakeholder(climate_mitigation_legitimacy__renewable_primacy_reading, grid_regulatory_commissions, agenda_setter,
    institutional, generational, constrained, national).

% Develop, finance, and sell utility-scale wind and solar projects whose revenue depends on tax credits and on queue positions allocated by the rules. Can move capital between jurisdictions and between project classes, which gives them leverage over regulators that other seats lack. They argue their delivered energy is the cheapest new supply available and that the credits are a declining transitional transfer.
narrative_ontology:constraint_stakeholder(climate_mitigation_legitimacy__renewable_primacy_reading, renewable_energy_developers, beneficiary,
    powerful, biographical, mobile, national).

% Sell cells and integrated storage systems into markets where procurement mandates and capacity accreditation were written while storage was still expensive. They capture learning-curve subsidies, manufacturing incentives, and capacity payments, and they can shift production across continents. Their commercial case rests on the premise that duration costs keep falling.
narrative_ontology:constraint_stakeholder(climate_mitigation_legitimacy__renewable_primacy_reading, battery_storage_manufacturers, beneficiary,
    powerful, biographical, arbitrage, global).

% Households and small commercial sites with rooftop generation and batteries. They receive net-metering or net-billing credit and are privileged in planning language as the democratic, siting-cheap alternative to central plants. They bear interconnection costs, shifting compensation rates, and the risk that the export credit is reduced after their capital is already sunk.
narrative_ontology:constraint_stakeholder(climate_mitigation_legitimacy__renewable_primacy_reading, distributed_generation_owners, beneficiary,
    moderate, biographical, constrained, regional).

% Shape the coalition, endorse the primacy claim, and gain organizational standing and donor support from the regime's success. They collect no transfers directly, but their agenda is validated by the rules and their endorsement is a resource that regulators and developers both need. They can shift alignment between jurisdictions and between readings.
narrative_ontology:constraint_stakeholder(climate_mitigation_legitimacy__renewable_primacy_reading, environmental_advocacy_coalitions, beneficiary,
    organized, generational, mobile, global).

% Operate existing reactors whose firm output is thinly compensated in energy-only markets, and which face credit ineligibility, accreditation rules written around other resources, and moratoria in some jurisdictions. Their capital is sunk and their obligations (decommissioning, spent fuel) outlast their revenue. In this reading they are also a capital sink whose expansion would delay cheaper deployment; from their own seat, they deliver carbon-free firm capacity that the rules decline to value.
narrative_ontology:constraint_stakeholder(climate_mitigation_legitimacy__renewable_primacy_reading, nuclear_generating_utilities, payer,
    powerful, generational, constrained, national).

% Towns whose tax base, employment, and school funding depend on the plant. If it closes they absorb the transition cost, and the spent fuel stays on their land regardless. They have no seat at the table where accreditation and credit rules decide the plant's fate, and their geography does not move with them.
narrative_ontology:constraint_stakeholder(climate_mitigation_legitimacy__renewable_primacy_reading, nuclear_host_communities, payer,
    powerless, generational, trapped, local).

% Pay the surcharges, storage procurement costs, and transmission upgrades through their bills, and cannot switch provider or opt out of the system charge. They are supposed to receive the long-run benefit of cheaper energy if the reading's cost claim holds; the cost arrives on the bill first and the benefit later. Their aggregate position depends on which part of the claim is right.
narrative_ontology:constraint_stakeholder(climate_mitigation_legitimacy__renewable_primacy_reading, residential_ratepayers, payer,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(climate_mitigation_legitimacy__renewable_primacy_reading, residential_ratepayers, beneficiary).

% Host the cobalt, lithium, nickel, and graphite extraction that the pathway's storage and generation require. Their water, land, and labor are the physical precondition of the claim, but they are not represented in the planning forums where primacy is asserted. They would raise reclamation, labor, and contamination questions that currently enter the debate only through supply-chain reporting.
narrative_ontology:constraint_stakeholder(climate_mitigation_legitimacy__renewable_primacy_reading, critical_mineral_mining_communities, excluded,
    powerless, generational, trapped, local).

% Produce the levelized-cost and capacity-expansion studies that every seat cites. Their assumptions about discount rates, storage duration, capacity credit, and siting lead time determine which pathway appears cheaper and faster. They neither collect nor pay, but they set the terms on which the comparison is made, and different assumption sets support different readings of the same kernel.
narrative_ontology:constraint_stakeholder(climate_mitigation_legitimacy__renewable_primacy_reading, energy_system_modelers, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(climate_mitigation_legitimacy__renewable_primacy_reading, renewable_energy_developers).
narrative_ontology:fixing_cost_class(climate_mitigation_legitimacy__renewable_primacy_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Solves the sequencing problem of rapid electricity decarbonization with technologies that can be sited locally, financed in small increments, built in one to three years, and improved along a shared learning curve: it coordinates investment, interconnection, and dispatch around a generator class with zero fuel cost and no fuel-supply geography.
% TRANSFER_FUNCTION: Moves ratepayer and taxpayer money (credits, surcharges, capacity payments, transmission cost allocation) to renewable and storage developers, financiers, and equipment manufacturers; and moves planning attention and grid capital away from baseload construction toward modular generation and storage. It also transfers integration risk from developers, whose output is largely pre-sold, to ratepayers, who bear the system-level costs.
% ABSENT_VOICES: Future ratepayers who will fund long-duration storage and transmission if the cheap-storage premise fails; critical-mineral mining communities whose water and land carry the material cost; nuclear host communities facing closure without a seat in market design; and system dispatchers who must manage multi-day wind droughts and who speak through reliability standards rather than through the market rules. None of them is in the room where primacy is asserted.
% DISAPPEARANCE_RATIONALE: If the credits, queue priority, and accreditation preferences vanished overnight, the storage and renewables pipeline would re-price within a quarter, tax-equity markets would unwind, utility resource plans would reopen nuclear and long-duration alternatives, and retail rates would shift in both directions. The physical generators would keep running, but the investment order of the electricity system would reorganize.
% FOUNDING_PROBLEM: Rapid decarbonization of electricity without the long capital cycles, cost overruns, and siting lead times that nuclear construction exhibited - a response to the oil shocks and to a demand for fuel-free domestic generation that can be financed in increments.
% FOUNDING_PROBLEM_CORROBORATION: The cost-and-speed half is corroborated from outside the beneficiary set by independent levelized-cost analyses and by unsubsidized auction results in several markets. The firm-capacity half is corroborated only negatively: system operators' winter-storm and wind-drought assessments attest that the reliability problem is not yet solved at high penetration, and the baseload-necessity reading's advocates attest the same. Nuclear industry bodies attest the opposite of the founding claim. No party outside the beneficiary set attests that the founding problem is fully solved.
narrative_ontology:disappearance_verdict(climate_mitigation_legitimacy__renewable_primacy_reading, world_rearranges).
narrative_ontology:founding_problem_status(climate_mitigation_legitimacy__renewable_primacy_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(climate_mitigation_legitimacy__renewable_primacy_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(climate_mitigation_legitimacy__renewable_primacy_reading, 'none', 1).
narrative_ontology:epsilon_provenance(climate_mitigation_legitimacy__renewable_primacy_reading, 0.47, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(climate_mitigation_legitimacy__renewable_primacy_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(climate_mitigation_legitimacy__renewable_primacy_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(climate_mitigation_legitimacy__renewable_primacy_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.47: real cheap energy is delivered, and a substantial share of the transfer is rent captured through rules the regime itself writes rather than through marginal service cost. Suppression is 0.42 - lower than a coercive regime, higher than a pure standard - because nuclear's exclusion is partly structural (credit ineligibility, accreditation design, moratoria) and partly simply economic (lead time, cost overrun). Theater is 0.40: a growing fraction of compliance activity is certificate accounting and pledge language that does not track hourly physical delivery, even where the underlying deployment is real. Accessibility collapse is 0.38 because alternatives (nuclear, geothermal, hydro, long-duration storage, demand flexibility) remain technically available and only partly foreclosed; resistance is 0.52 from the nuclear fleet, some utilities, ratepayer advocates, and reliability engineers. The claim and the metrics are independent authored facts: the reading claims this is essentially coordination, and the metrics describe a hybrid with material rent capture. The measurement series share one time grid so every metric is authored at each examined point.
 *
 * PERSPECTIVAL GAP:
 *   From the developer's seat the regime is a functioning market that pays for delivered clean energy. From the nuclear operator's seat the same rules are an administrative exclusion that prices its firm output at zero. From the ratepayer's seat it is a bill that arrives before any benefit. From the host community's seat it is a decision made elsewhere about its tax base. The engine computes these per-seat divergences from power, exit options, and beneficiary/victim position; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   The developer, storage, distributed-owner, and advocacy seats are declared beneficiaries: transfers flow to them and their exit options range from mobile to arbitrage, so they sit near the beneficiary end. The nuclear utilities, host communities, and ratepayers are declared victims: they bear the transfers, the stranded capital, or the uncompensated capacity, and their exit options (constrained, trapped) push them toward the target end. The regulators are the agenda setter - they set the rules but do not collect, so their position is nearer symmetric. Mining communities and modelers neither collect nor pay through the regime's accounts directly, which is why they appear as excluded and observer rather than beneficiary or payer.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding mandate - decarbonize fast without nuclear's capital risk - is not declared dead here, and the regime's persistence is not attributed to inertia alone: deployment is real and continuing. What is contested is whether the mandate has been partially outlived in the firm-capacity dimension, where the storage-duration premise is doing work the demonstrated cost curve does not yet cover, while the institutional coalition and the credit pipeline persist. The founding_problem_status is therefore 'contested' rather than 'dead', and paired with a 'world_rearranges' disappearance verdict it does not trip the mismatch consumer: nothing here asserts that the problem is gone while the machinery keeps turning. If the firm-capacity premise is later falsified and the regime persists unchanged, the correct reclassification would be toward an inertial, theatrically maintained arrangement rather than a coordination one.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This constraint is one reading of the climate_mitigation_legitimacy kernel; where exactly do the four readings structurally disagree?',
    'Compare the readings'' firm-capacity valuations, discount rates, storage-duration assumptions, and siting lead times side by side; the disagreement is located in whichever parameter flips the ranking.',
    'If the disagreement collapses to a single parameter such as storage cost, the kernel is resolvable empirically and the readings are measurement variants; if it is spread across reliability valuation, cost of capital, and veto cost, the readings are genuinely coexisting commitments.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Committer structure: which reading this is and where the disagreement sits.').

omega_variable(
    firm_capacity_replacement_cost,
    'Can multi-day storage plus interconnection plus overbuild provide firm capacity at lower cost than baseload at very high renewable penetration?',
    'Observed costs of hundred-hour-plus storage, interconnection expansion, and reliability-event outcomes during wind droughts and winter storms in high-penetration systems.',
    'If firm capacity is cheaply replaceable, the arrangement is close to pure coordination and extractiveness should fall; if not, the arrangement''s de-prioritization of baseload alternatives is costly and extractiveness should rise.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(firm_capacity_replacement_cost, empirical, 'Whether storage portfolios actually replace firm capacity at acceptable cost.').

omega_variable(
    cost_advantage_rule_generated,
    'Is the measured renewable-plus-storage cost advantage intrinsic to learning curves, or partly an artifact of the subsidy, capacity-credit, and queue-priority rules the regime itself sets?',
    'Levelized comparison at symmetric cost of capital, with symmetric capacity valuation and symmetric siting burden across technologies.',
    'If the advantage is substantially rule-generated, the arrangement is a rent-capture mechanism riding on a real coordination function, and extractiveness is higher than the reading claims.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(cost_advantage_rule_generated, empirical, 'Whether the cost comparison is a property of the technologies or of the rules.').

omega_variable(
    suppression_mechanism_structural_or_economic,
    'Is nuclear''s exclusion from the pathway structural (moratoria, credit ineligibility, accreditation rules) or economic (cost overruns and lead times)?',
    'Jurisdictional comparison: where nuclear is credit-eligible and capacity-accredited, does its cost disadvantage persist?',
    'Structural exclusion raises suppression and pushes the arrangement toward extraction; purely economic disadvantage leaves suppression near zero and supports the reading''s own account.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_structural_or_economic, empirical, 'Whether the alternative is suppressed by rules or out-competed on cost.').

omega_variable(
    rec_accounting_theater,
    'How much of the regime''s claimed decarbonization is physical (hourly delivered clean energy) versus accounting (unbundled certificates, annual matching, net-metering offsets)?',
    'Compare credited renewable consumption against hourly physical matching and emissions outcomes in the same balancing authority.',
    'A large accounting share raises the theater ratio and supports an inertial, compliance-performance reading of the machinery even where deployment is genuine.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(rec_accounting_theater, empirical, 'Physical versus accounting share of claimed decarbonization.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(climate_mitigation_legitimacy__renewable_primacy_reading, 2000, 2030).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(clim_tr_t2000, climate_mitigation_legitimacy__renewable_primacy_reading, theater_ratio, 2000, 0.14).
narrative_ontology:measurement_basis(clim_tr_t2000, observed).
narrative_ontology:measurement(clim_tr_t2005, climate_mitigation_legitimacy__renewable_primacy_reading, theater_ratio, 2005, 0.19).
narrative_ontology:measurement_basis(clim_tr_t2005, observed).
narrative_ontology:measurement(clim_tr_t2010, climate_mitigation_legitimacy__renewable_primacy_reading, theater_ratio, 2010, 0.25).
narrative_ontology:measurement_basis(clim_tr_t2010, observed).
narrative_ontology:measurement(clim_tr_t2015, climate_mitigation_legitimacy__renewable_primacy_reading, theater_ratio, 2015, 0.3).
narrative_ontology:measurement_basis(clim_tr_t2015, observed).
narrative_ontology:measurement(clim_tr_t2020, climate_mitigation_legitimacy__renewable_primacy_reading, theater_ratio, 2020, 0.34).
narrative_ontology:measurement_basis(clim_tr_t2020, observed).
narrative_ontology:measurement(clim_tr_t2025, climate_mitigation_legitimacy__renewable_primacy_reading, theater_ratio, 2025, 0.38).
narrative_ontology:measurement_basis(clim_tr_t2025, observed).
narrative_ontology:measurement(clim_tr_t2030, climate_mitigation_legitimacy__renewable_primacy_reading, theater_ratio, 2030, 0.4).
narrative_ontology:measurement_basis(clim_tr_t2030, projected).

% Extraction over time
narrative_ontology:measurement(clim_be_t2000, climate_mitigation_legitimacy__renewable_primacy_reading, base_extractiveness, 2000, 0.18).
narrative_ontology:measurement_basis(clim_be_t2000, observed).
narrative_ontology:measurement(clim_be_t2005, climate_mitigation_legitimacy__renewable_primacy_reading, base_extractiveness, 2005, 0.24).
narrative_ontology:measurement_basis(clim_be_t2005, observed).
narrative_ontology:measurement(clim_be_t2010, climate_mitigation_legitimacy__renewable_primacy_reading, base_extractiveness, 2010, 0.31).
narrative_ontology:measurement_basis(clim_be_t2010, observed).
narrative_ontology:measurement(clim_be_t2015, climate_mitigation_legitimacy__renewable_primacy_reading, base_extractiveness, 2015, 0.37).
narrative_ontology:measurement_basis(clim_be_t2015, observed).
narrative_ontology:measurement(clim_be_t2020, climate_mitigation_legitimacy__renewable_primacy_reading, base_extractiveness, 2020, 0.42).
narrative_ontology:measurement_basis(clim_be_t2020, observed).
narrative_ontology:measurement(clim_be_t2025, climate_mitigation_legitimacy__renewable_primacy_reading, base_extractiveness, 2025, 0.45).
narrative_ontology:measurement_basis(clim_be_t2025, observed).
narrative_ontology:measurement(clim_be_t2030, climate_mitigation_legitimacy__renewable_primacy_reading, base_extractiveness, 2030, 0.47).
narrative_ontology:measurement_basis(clim_be_t2030, projected).

% Suppression requirement over time
narrative_ontology:measurement(clim_su_t2000, climate_mitigation_legitimacy__renewable_primacy_reading, suppression_requirement, 2000, 0.18).
narrative_ontology:measurement_basis(clim_su_t2000, observed).
narrative_ontology:measurement(clim_su_t2005, climate_mitigation_legitimacy__renewable_primacy_reading, suppression_requirement, 2005, 0.23).
narrative_ontology:measurement_basis(clim_su_t2005, observed).
narrative_ontology:measurement(clim_su_t2010, climate_mitigation_legitimacy__renewable_primacy_reading, suppression_requirement, 2010, 0.28).
narrative_ontology:measurement_basis(clim_su_t2010, observed).
narrative_ontology:measurement(clim_su_t2015, climate_mitigation_legitimacy__renewable_primacy_reading, suppression_requirement, 2015, 0.32).
narrative_ontology:measurement_basis(clim_su_t2015, observed).
narrative_ontology:measurement(clim_su_t2020, climate_mitigation_legitimacy__renewable_primacy_reading, suppression_requirement, 2020, 0.36).
narrative_ontology:measurement_basis(clim_su_t2020, observed).
narrative_ontology:measurement(clim_su_t2025, climate_mitigation_legitimacy__renewable_primacy_reading, suppression_requirement, 2025, 0.4).
narrative_ontology:measurement_basis(clim_su_t2025, observed).
narrative_ontology:measurement(clim_su_t2030, climate_mitigation_legitimacy__renewable_primacy_reading, suppression_requirement, 2030, 0.42).
narrative_ontology:measurement_basis(clim_su_t2030, projected).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(climate_mitigation_legitimacy__renewable_primacy_reading, resource_allocation).
narrative_ontology:affects_constraint(climate_mitigation_legitimacy__renewable_primacy_reading, climate_mitigation_legitimacy__baseload_necessity_reading).
narrative_ontology:affects_constraint(climate_mitigation_legitimacy__renewable_primacy_reading, climate_mitigation_legitimacy__portfolio_pragmatism_reading).
narrative_ontology:affects_constraint(climate_mitigation_legitimacy__renewable_primacy_reading, climate_mitigation_legitimacy__degrowth_sufficiency_reading).

% DUAL FORMULATION NOTE:
% The climate_mitigation_legitimacy kernel decomposes into four readings of one referent (the decarbonization pathway-selection regime). Each reading emits its own constraint with its own extractiveness, beneficiary/victim structure, and claimed type; they are linked as a family rather than averaged into a single story. This file is the renewable-primacy member.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

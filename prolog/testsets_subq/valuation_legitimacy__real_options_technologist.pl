% ============================================================================
% CONSTRAINT STORY: valuation_legitimacy__real_options_technologist
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_valuation_legitimacy__real_options_technologist, []).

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
 *   constraint_id: valuation_legitimacy__real_options_technologist
 *   human_readable: SpaceX Option-Portfolio Valuation Legitimacy (Real-Options Reading)
 *   domain: corporate_finance/technology_governance/space_economics
 *
 * SUMMARY:
 *   A valuation-legitimacy regime around a privately held, vertically
 *   integrated space company marked at $1.75T against roughly $7.2B of EBITDA
 *   from its satellite-broadband segment. Under this reading the mark is
 *   legitimate as a present-value claim on a portfolio of technological
 *   options: broadband (exercised, cash-generating), heavy lift (high
 *   variance, and the enabling option for every downstream segment), orbital
 *   compute (unproven, but aimed at a real 62 GW U.S. power constraint),
 *   lunar operations (speculative, first-mover), and Mars (a civilizational
 *   hedge). Vertical integration is the mechanism that makes the portfolio
 *   compound rather than merely diversify: success in launch lowers the cost
 *   of satellites, satellites lower the cost of compute, compute funds
 *   launch. The mark implies roughly a 6% joint probability of realizing a
 *   $28.5T addressable market across the portfolio. This is one reading of
 *   the valuation_legitimacy kernel; the sibling readings take the same facts
 *   and locate legitimacy elsewhere. The claim/metric gap is deliberate: the
 *   reading's own framing is coordination (investors understand risk and
 *   reward), while the authored metrics describe a hybrid in which the
 *   exercise decision sits with a control bloc and the price is struck
 *   without segment disclosure.
 *
 * KEY AGENTS:
 *   - musk_control_bloc: agenda setter and principal beneficiary (institutional power / arbitrage exit) â directs option exercise and influences the reference price
 *   - spacex_equity_holders: beneficiary (organized / constrained) â own the option portfolio but can exit only at permitted windows
 *   - growth_stage_investors: beneficiary (powerful / mobile) â set the marks that make the option narrative legible
 *   - employee_equity_holders: primary target (moderate / identity-locked) â convert option space into capability, settled afterward in illiquid equity
 *   - secondary_market_buyers: primary target (powerless / mobile) â pay the mark without segment data or a vote
 *   - nasa_and_defense_procurement: institutional counterpart (institutional / constrained) â anchor demand and transferred development risk
 *   - spectrum_and_launch_range_authorities: gatekeeper (institutional / constrained) â licenses are the precondition for exercise
 *   - short_sellers_and_skeptical_analysts: excluded critic (moderate / constrained) â no short channel and no data
 *   - astronomy_and_orbital_debris_communities: excluded affected party (moderate / trapped) â bear orbital footprint costs outside the pricing conversation
 *   - terrestrial_civilization: conditional beneficiary (powerless / trapped) â receives the hedge or nothing, and cannot consent
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(valuation_legitimacy__real_options_technologist, 0.6).
domain_priors:suppression_score(valuation_legitimacy__real_options_technologist, 0.45).
domain_priors:theater_ratio(valuation_legitimacy__real_options_technologist, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(valuation_legitimacy__real_options_technologist, extractiveness, 0.6).
narrative_ontology:constraint_metric(valuation_legitimacy__real_options_technologist, suppression_requirement, 0.45).
narrative_ontology:constraint_metric(valuation_legitimacy__real_options_technologist, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(valuation_legitimacy__real_options_technologist, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(valuation_legitimacy__real_options_technologist, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(valuation_legitimacy__real_options_technologist, tangled_rope).
narrative_ontology:human_readable(valuation_legitimacy__real_options_technologist, "SpaceX Option-Portfolio Valuation Legitimacy (Real-Options Reading)").
narrative_ontology:topic_domain(valuation_legitimacy__real_options_technologist, "corporate_finance/technology_governance/space_economics").

domain_priors:requires_active_enforcement(valuation_legitimacy__real_options_technologist).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(valuation_legitimacy__real_options_technologist, '30e281ff-16f8-42c1-adb2-2d8a3dfd9640').
narrative_ontology:cs_kernel_codification('30e281ff-16f8-42c1-adb2-2d8a3dfd9640', distributed).
narrative_ontology:cs_authority_grounding('30e281ff-16f8-42c1-adb2-2d8a3dfd9640', practice).
narrative_ontology:cs_interpretation_layer_present('30e281ff-16f8-42c1-adb2-2d8a3dfd9640').
narrative_ontology:cs_reading_relation('30e281ff-16f8-42c1-adb2-2d8a3dfd9640', valuation_legitimacy__dcf_fundamentalist, coexists_with).
narrative_ontology:cs_reading_relation('30e281ff-16f8-42c1-adb2-2d8a3dfd9640', valuation_legitimacy__governance_skeptic, influences).
narrative_ontology:cs_reading_relation('30e281ff-16f8-42c1-adb2-2d8a3dfd9640', valuation_legitimacy__musk_cult_believer, influences).
narrative_ontology:cs_axiom('30e281ff-16f8-42c1-adb2-2d8a3dfd9640', foundational, option_space_is_primary_valuation_referent).
narrative_ontology:cs_axiom_status(option_space_is_primary_valuation_referent, holdable).
narrative_ontology:cs_axiom_grounding('30e281ff-16f8-42c1-adb2-2d8a3dfd9640', option_space_is_primary_valuation_referent, empirically_contingent).
narrative_ontology:cs_axiom('30e281ff-16f8-42c1-adb2-2d8a3dfd9640', foundational, vertical_integration_compounds_joint_exercise_probability).
narrative_ontology:cs_axiom_status(vertical_integration_compounds_joint_exercise_probability, holdable).
narrative_ontology:cs_axiom_grounding('30e281ff-16f8-42c1-adb2-2d8a3dfd9640', vertical_integration_compounds_joint_exercise_probability, empirically_contingent).
narrative_ontology:cs_axiom('30e281ff-16f8-42c1-adb2-2d8a3dfd9640', secondary, unexercised_options_bear_full_valuation_weight).
narrative_ontology:cs_axiom_status(unexercised_options_bear_full_valuation_weight, holdable).
narrative_ontology:cs_axiom_grounding('30e281ff-16f8-42c1-adb2-2d8a3dfd9640', unexercised_options_bear_full_valuation_weight, instrumental).
narrative_ontology:cs_reference_frame('30e281ff-16f8-42c1-adb2-2d8a3dfd9640', option_exercise_as_valuation_anchor).
narrative_ontology:cs_drift_state('30e281ff-16f8-42c1-adb2-2d8a3dfd9640', contemporary_pre_ipo_markup, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('30e281ff-16f8-42c1-adb2-2d8a3dfd9640', '').
narrative_ontology:cs_kernel_id(valuation_legitimacy__real_options_technologist, valuation_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(valuation_legitimacy__real_options_technologist, spacex_equity_holders).
narrative_ontology:constraint_beneficiary(valuation_legitimacy__real_options_technologist, growth_stage_investors).
narrative_ontology:constraint_beneficiary(valuation_legitimacy__real_options_technologist, musk_control_bloc).
narrative_ontology:constraint_beneficiary(valuation_legitimacy__real_options_technologist, terrestrial_civilization).
narrative_ontology:constraint_victim(valuation_legitimacy__real_options_technologist, secondary_market_buyers).
narrative_ontology:constraint_victim(valuation_legitimacy__real_options_technologist, employee_equity_holders).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(valuation_legitimacy__real_options_technologist, employee_equity_holders).
narrative_ontology:constraint_beneficiary(valuation_legitimacy__real_options_technologist, nasa_and_defense_procurement).
narrative_ontology:constraint_victim(valuation_legitimacy__real_options_technologist, nasa_and_defense_procurement).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Holds roughly 42% of equity but 82.4% of voting power, decides which segments receive capital, and sets the public narrative that values the portfolio as a set of options. Can shift resources among Starlink, Starship, orbital compute, lunar, and Mars programs without external approval, and can sell or pledge shares in secondary transactions at prices the bloc materially influences. The exercise decision is not shared with the holders who bear the mark.
narrative_ontology:constraint_stakeholder(valuation_legitimacy__real_options_technologist, musk_control_bloc, agenda_setter,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(valuation_legitimacy__real_options_technologist, musk_control_bloc, beneficiary).

% Own claims on the whole portfolio, including the exercised broadband cash flow and every unexercised option. Value is marked by periodic tender offers and secondary sales rather than a public price, so exit happens only at windows the company permits and at prices lead investors and the control bloc effectively set. They collect if the joint probability resolves favorably and have no public market on which to act if it does not.
narrative_ontology:constraint_stakeholder(valuation_legitimacy__real_options_technologist, spacex_equity_holders, beneficiary,
    organized, generational, constrained, global).

% Lead and follow-on funds that price each round, mark holdings up as the valuation rises, and collect fees on those marks. They may decline the next round or sell in secondary markets. Their marks are the reference price that makes the compounding-optionality account legible to other allocators, so their participation is doing narrative work as well as capital work.
narrative_ontology:constraint_stakeholder(valuation_legitimacy__real_options_technologist, growth_stage_investors, beneficiary,
    powerful, biographical, mobile, global).

% Compensated partly in illiquid equity under transfer restrictions, with specialized skills that are worth most inside this portfolio. Their work converts option space into exercised capability, and their equity is settled at prices struck after they have absorbed the schedule pressure. Leaving means forfeiting unvested equity and a mission identity that many describe as central to why they stay.
narrative_ontology:constraint_stakeholder(valuation_legitimacy__real_options_technologist, employee_equity_holders, payer,
    moderate, biographical, identity_locked, regional).
narrative_ontology:stakeholder_secondary_role(valuation_legitimacy__real_options_technologist, employee_equity_holders, beneficiary).

% Accredited and employee-adjacent buyers who purchase shares at the prevailing tender price. They cannot audit segment economics, hold no vote, and bear the full downside of a joint probability they cannot independently estimate. Not buying is a genuine alternative, but the price they face is set elsewhere.
narrative_ontology:constraint_stakeholder(valuation_legitimacy__real_options_technologist, secondary_market_buyers, payer,
    powerless, biographical, mobile, global).

% Buys launch, crew, and satellite services, and has awarded fixed-price development contracts that moved development risk to the company while supplying anchor demand. Gets capability earlier and cheaper than under cost-plus procurement, pays with public funds, and has few assured-access alternatives, though competing providers now exist for some missions.
narrative_ontology:constraint_stakeholder(valuation_legitimacy__real_options_technologist, nasa_and_defense_procurement, beneficiary,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(valuation_legitimacy__real_options_technologist, nasa_and_defense_procurement, payer).

% Allocate spectrum, orbital slots, and launch ranges, and grant the licenses that convert the satellite segment from an option into a cash-generating asset. Their approval is a precondition for every downstream option, which puts them inside the portfolio's dependency structure; their leverage is bounded because denial is a visible industrial-policy decision.
narrative_ontology:constraint_stakeholder(valuation_legitimacy__real_options_technologist, spectrum_and_launch_range_authorities, agenda_setter,
    institutional, generational, constrained, national).

% Would argue that the option premium is unverifiable and that the mark reflects narrative momentum rather than a priced distribution; they have no public market to short and no access to segment-level data. Their view reaches the price only indirectly, through press and the small number of allocators who will listen, and they carry reputational cost for stating it.
narrative_ontology:constraint_stakeholder(valuation_legitimacy__real_options_technologist, short_sellers_and_skeptical_analysts, excluded,
    moderate, immediate, constrained, national).

% Document light pollution, radio interference, and collision risk from the satellite layer that the broadband cash flow depends on. Their objection concerns the orbital footprint rather than the valuation, and they have leverage over neither the pricing nor the launch cadence. Their evidence enters the record through filings and scientific publication, not through the valuation conversation.
narrative_ontology:constraint_stakeholder(valuation_legitimacy__real_options_technologist, astronomy_and_orbital_debris_communities, excluded,
    moderate, generational, trapped, global).

% Would receive the multiplanetary hedge if the portfolio resolves favorably, and cannot consent, pay, or refuse. Its members are also exposed to the concentration of capital and capability in a single organization. It has no seat at the pricing table and no mechanism to express which options should be exercised.
narrative_ontology:constraint_stakeholder(valuation_legitimacy__real_options_technologist, terrestrial_civilization, beneficiary,
    powerless, civilizational, trapped, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(valuation_legitimacy__real_options_technologist, musk_control_bloc).
narrative_ontology:fixing_cost_class(valuation_legitimacy__real_options_technologist, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Pools capital and engineering capacity for long-horizon, high-variance technology that private discount rates would otherwise underfund: launch, satellite manufacturing, spectrum, and orbital operations are internalized into one learning curve so that progress in one segment lowers the cost of exercising the rest.
% TRANSFER_FUNCTION: Moves capital, risk, and political cover: from secondary buyers and employees' illiquid equity toward early holders and the control bloc; from public procurement budgets into anchor demand that de-risks option exercise; and from the present into future generations, who receive either the hedge or nothing.
% ABSENT_VOICES: Short sellers cannot express a negative view in a private market; employees hold illiquid equity under transfer restrictions; future generations cannot consent to the capital allocation or to the orbital footprint it produces; radio astronomers and debris watchers object to the satellite layer but are outside the valuation conversation. Each would contest a different premise: price, control, consent, or footprint.
% DISAPPEARANCE_RATIONALE: If the option-portfolio valuation regime vanished overnight, capital for the unexercised high-variance segments would have to be justified by discounted broadband cash flow alone, which would re-scope the company to a telecom balance sheet. Starship cadence, orbital compute trials, and lunar programs would shrink to near-term revenue, and the employee equity and secondary markets would reprice immediately. The engineering capability would persist; the capital structure that directs it would not.
% FOUNDING_PROBLEM: Space launch and satellite economics were organized around cost-plus government procurement, in which each capability was funded as a discrete program with no compounding learning curve, and long-horizon space technology had no private capital channel at all.
% FOUNDING_PROBLEM_CORROBORATION: Corroborated from outside the beneficiary set by NASA's commercial cargo and crew procurement record, which documents that reusable commercial launch lowered cost to orbit, and by independent launch-market price data showing reusability-driven declines. Contested: the control bloc attests the problem is still live because no other channel funds Mars; skeptical analysts and governance critics attest that reusable launch is now a mature commercial market and that the option frame has become a vehicle for concentrating control.
narrative_ontology:disappearance_verdict(valuation_legitimacy__real_options_technologist, world_rearranges).
narrative_ontology:founding_problem_status(valuation_legitimacy__real_options_technologist, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(valuation_legitimacy__real_options_technologist, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(valuation_legitimacy__real_options_technologist, 'none', 1).
narrative_ontology:epsilon_provenance(valuation_legitimacy__real_options_technologist, 0.6, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(valuation_legitimacy__real_options_technologist_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(valuation_legitimacy__real_options_technologist, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(valuation_legitimacy__real_options_technologist_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.60 rather than near zero because the mark is a claim on unexercised options priced by parties without segment data, the exercise decisions are made by a bloc whose voting power is roughly double its equity share, and realization runs through markets where the seller sets the window and the reference price. It is not higher because the portfolio contains a genuinely exercised option with disclosed cash generation and because buyers are sophisticated and voluntary. Suppression is 0.45: nothing compels purchase, but employees face transfer restrictions and identity lock, critics have no short channel, and orbital-footprint objectors have no leverage at all. Theater is 0.40: option pricing is a real technique applied to real assets, but the TAM-to-probability arithmetic is not falsifiable inside the interval and performs narrative maintenance as much as measurement. Accessibility collapse is 0.45 and resistance 0.55, reflecting a live and vocal dispute rather than a settled frame. The measurement series runs on one shared grid (0, 2, 4, 6, 8, 10, 12) so every metric is authored at every examined point; the trajectory shows extraction and performative share rising together as the mark multiplies.
 *
 * PERSPECTIVAL GAP:
 *   From the control bloc's seat the arrangement is coordination: capital goes to the highest-variance public-good technology available and the bloc absorbs the reputational risk of failure. From the secondary buyer's seat the same structure is a price without a model: no segment data, no vote, no audit, and a joint probability only the seller can compute. From the employee's seat it is a compensation arrangement whose value is realized after the work and at a window someone else opens. From the excluded critic's seat it is unfalsifiable. The engine computes these divergences from power and exit; this commentary only names them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries by declaration are the equity holders, the growth-stage investors, the control bloc, and conditionally terrestrial civilization; the first three sit near the beneficiary end because the structure subsidizes their claims, while the fourth is a declared beneficiary with a trapped exit, whose derived directionality will be pulled toward the target end by that exit. That tension is real, and an omega questions whether a non-collecting beneficiary is a seat at all. Victims by declaration are the secondary-market buyers and employee equity holders; they sit near the target end because they pay the mark and bear the illiquidity. NASA and the range authorities hold institutional power but sit on opposite sides of the arrangement (anchor demand versus gatekeeping), which is why no institutional-level directionality override is authored: an override keyed to a power atom would apply to all three institutional seats at once and would be less accurate than the structural derivation. The excluded seats are declared for the record, not for directionality; per the role semantics, an authored absence never drives classification.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem is the absence of a private capital channel for long-horizon space technology under cost-plus procurement. That problem is now partly dead: reusable launch is a commercial market and broadband is cash-generating, so a portion of the portfolio no longer needs option-space legitimacy to attract capital. The open question is whether the option frame is still doing coordination work (funding genuinely uncommercial high-variance segments such as Mars) or whether it now keeps the exercise decision concentrated while the mark persists. That is why the constraint is authored as a hybrid rather than as pure coordination: there is a real coordination function and a real asymmetric concentration running through the same structure. If heavy-lift exercise stalls while the mark holds, the same structural data would compute toward extraction or inertia; the R5 mismatch consumer (founding_problem_status contested crossed with disappearance world_rearranges) keeps that question open rather than decided.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    option_space_probability_estimability,
    'Can the joint probability of the option portfolio be estimated independently of the addressable-market denominator that makes it look small?',
    'Decompose the $28.5T TAM into segment-level addressable markets with independent evidence, then compare the implied ~6% joint probability against base rates for comparable hardware portfolios.',
    'If the implied probability is an artifact of an inflated denominator, the $1.75T mark reflects narrative rather than option pricing and the extraction reading strengthens; if it survives decomposition, this reading''s own framework vindicates the mark.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(option_space_probability_estimability, empirical, 'Whether the implied joint probability is a measurement or a denominator artifact.').

omega_variable(
    vertical_integration_correlation_sign,
    'Does vertical integration make segment outcomes positively correlated (compounding optionality) or negatively correlated (shared failure modes)?',
    'Failure-mode analysis: does a heavy-lift stand-down or a launch failure propagate simultaneously to satellite replenishment, orbital compute deployment, and lunar cadence?',
    'If success and failure are both correlated, the compounding claim is a variance claim rather than an expected-value claim, and the portfolio should carry a correlation discount rather than a premium.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(vertical_integration_correlation_sign, empirical, 'Sign of the correlation that vertical integration induces across segment outcomes.').

omega_variable(
    civilizational_hedge_beneficiary_standing,
    'Does a conditional, non-collecting benefit to future generations constitute a beneficiary seat, or is ''humanity benefits'' a legitimacy device that transfers standing to present equity holders?',
    'Test whether the hedge''s beneficiaries could ever withhold consent or payment; if they cannot, the seat is a rhetorical warrant rather than an agent.',
    'If rhetorical, the beneficiary set narrows to present holders and the coordination case weakens relative to extraction.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(civilizational_hedge_beneficiary_standing, conceptual, 'Whether the civilizational hedge is an agent seat or a legitimacy warrant.').

omega_variable(
    control_bloc_value_capture_share,
    'What share of the portfolio''s realized value accrues to the control bloc relative to outside holders and employees?',
    'Post-IPO ownership disclosure plus exercise-decision records showing who chooses which options are exercised and when.',
    'High capture would move the classification toward extraction; broad distribution would support the coordination account.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(control_bloc_value_capture_share, empirical, 'Distribution of realized option value across seats.').

omega_variable(
    orbital_compute_power_gap_realization,
    'Does orbital compute actually address the 62 GW U.S. power gap given launch mass, thermal rejection, and downlink constraints?',
    'Engineering mass-and-thermal budget for a representative orbital datacenter, plus segmentation of latency-sensitive workloads.',
    'If unaddressable, the highest-variance option in the portfolio is a narrative rather than a real option and the joint probability falls sharply.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(orbital_compute_power_gap_realization, empirical, 'Whether the orbital compute option is exercisable against the stated power constraint.').

omega_variable(
    kernel_reading_framing_dependence,
    'Is the same fact set (82.4% voting control at 42% equity; a mark hundreds of times EBITDA) best framed as an option portfolio, a control-extraction structure, or a founder-track-record claim?',
    'No empirical resolution: the framings differ in what they take as the valuation referent, and each reading''s axioms decide which facts are load-bearing.',
    'Under this reading the control structure is what makes vertical integration executable; under the governance reading the same structure is the extraction. The classification of the valuation regime is framing-dependent at the level of the kernel.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_framing_dependence, conceptual, 'Kernel-level framing under-determination across the four readings.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(valuation_legitimacy__real_options_technologist, 0, 12).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(valu_tr_t0, valuation_legitimacy__real_options_technologist, theater_ratio, 0, 0.12).
narrative_ontology:measurement(valu_tr_t2, valuation_legitimacy__real_options_technologist, theater_ratio, 2, 0.18).
narrative_ontology:measurement(valu_tr_t4, valuation_legitimacy__real_options_technologist, theater_ratio, 4, 0.24).
narrative_ontology:measurement(valu_tr_t6, valuation_legitimacy__real_options_technologist, theater_ratio, 6, 0.29).
narrative_ontology:measurement(valu_tr_t8, valuation_legitimacy__real_options_technologist, theater_ratio, 8, 0.33).
narrative_ontology:measurement(valu_tr_t10, valuation_legitimacy__real_options_technologist, theater_ratio, 10, 0.37).
narrative_ontology:measurement(valu_tr_t12, valuation_legitimacy__real_options_technologist, theater_ratio, 12, 0.4).

% Extraction over time
narrative_ontology:measurement(valu_be_t0, valuation_legitimacy__real_options_technologist, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(valu_be_t2, valuation_legitimacy__real_options_technologist, base_extractiveness, 2, 0.36).
narrative_ontology:measurement(valu_be_t4, valuation_legitimacy__real_options_technologist, base_extractiveness, 4, 0.42).
narrative_ontology:measurement(valu_be_t6, valuation_legitimacy__real_options_technologist, base_extractiveness, 6, 0.48).
narrative_ontology:measurement(valu_be_t8, valuation_legitimacy__real_options_technologist, base_extractiveness, 8, 0.53).
narrative_ontology:measurement(valu_be_t10, valuation_legitimacy__real_options_technologist, base_extractiveness, 10, 0.57).
narrative_ontology:measurement(valu_be_t12, valuation_legitimacy__real_options_technologist, base_extractiveness, 12, 0.6).

% Suppression requirement over time
narrative_ontology:measurement(valu_su_t0, valuation_legitimacy__real_options_technologist, suppression_requirement, 0, 0.2).
narrative_ontology:measurement(valu_su_t2, valuation_legitimacy__real_options_technologist, suppression_requirement, 2, 0.24).
narrative_ontology:measurement(valu_su_t4, valuation_legitimacy__real_options_technologist, suppression_requirement, 4, 0.28).
narrative_ontology:measurement(valu_su_t6, valuation_legitimacy__real_options_technologist, suppression_requirement, 6, 0.33).
narrative_ontology:measurement(valu_su_t8, valuation_legitimacy__real_options_technologist, suppression_requirement, 8, 0.38).
narrative_ontology:measurement(valu_su_t10, valuation_legitimacy__real_options_technologist, suppression_requirement, 10, 0.42).
narrative_ontology:measurement(valu_su_t12, valuation_legitimacy__real_options_technologist, suppression_requirement, 12, 0.45).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(valuation_legitimacy__real_options_technologist, resource_allocation).
narrative_ontology:affects_constraint(valuation_legitimacy__real_options_technologist, valuation_legitimacy__dcf_fundamentalist).
narrative_ontology:affects_constraint(valuation_legitimacy__real_options_technologist, valuation_legitimacy__governance_skeptic).
narrative_ontology:affects_constraint(valuation_legitimacy__real_options_technologist, valuation_legitimacy__musk_cult_believer).

% DUAL FORMULATION NOTE:
% One constraint family: the valuation_legitimacy kernel decomposes into four readings that share a fact set (a $1.75T mark on a company with roughly $7.2B EBITDA, 82.4% voting control at 42% equity, and a portfolio of unexercised technology options) and differ in what they take as the legitimacy referent. This reading takes the present value of option space plus the compounding effect of vertical integration; dcf_fundamentalist takes discounted proven cash flows; governance_skeptic takes minority-protective governance; musk_cult_believer takes the founder's track record. They are separate constraints rather than one constraint viewed four ways because their base extractiveness differs: a valuation that is legitimate coordination under this reading is extraction under the governance reading.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

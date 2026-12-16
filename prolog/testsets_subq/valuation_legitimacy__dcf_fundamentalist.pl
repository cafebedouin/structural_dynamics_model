% ============================================================================
% CONSTRAINT STORY: valuation_legitimacy__dcf_fundamentalist
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_valuation_legitimacy__dcf_fundamentalist, []).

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
 *   constraint_id: valuation_legitimacy__dcf_fundamentalist
 *   human_readable: Option-Premium Space-Group Mark Against Proven Cash Flows
 *   domain: economic/technological
 *
 * SUMMARY:
 *   A space-launch and satellite-broadband group is marked at $1.75T against
 *   $18.7B of trailing revenue and $4.9B of net loss - 93x revenue with
 *   negative earnings. The broadband segment reports $4.4B of operating
 *   profit; at 10-20x earnings that business alone supports an enterprise
 *   value in the $44-88B range. The remaining majority of the mark
 *   capitalizes orbital AI, Mars colonization, and next-generation vehicle
 *   programs that have produced no revenue. The founder controls the votes
 *   while owning a minority of the equity and can sell into tender offers at
 *   the mark; late-stage funds, sovereign vehicles, retail secondary buyers,
 *   and employees receiving new grants transact at it. The valuation
 *   discipline applied here is discounted cash flow: prove the cash flow,
 *   discount it at a risk-appropriate rate, and treat unproven programs as
 *   options carrying explicit strike, failure probability, and expiry rather
 *   than as assets.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(valuation_legitimacy__dcf_fundamentalist, 0.7).
domain_priors:suppression_score(valuation_legitimacy__dcf_fundamentalist, 0.6).
domain_priors:theater_ratio(valuation_legitimacy__dcf_fundamentalist, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(valuation_legitimacy__dcf_fundamentalist, extractiveness, 0.7).
narrative_ontology:constraint_metric(valuation_legitimacy__dcf_fundamentalist, suppression_requirement, 0.6).
narrative_ontology:constraint_metric(valuation_legitimacy__dcf_fundamentalist, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(valuation_legitimacy__dcf_fundamentalist, accessibility_collapse, 0.4).
narrative_ontology:constraint_metric(valuation_legitimacy__dcf_fundamentalist, resistance, 0.4).

% --- Constraint claim ---
narrative_ontology:constraint_claim(valuation_legitimacy__dcf_fundamentalist, tangled_rope).
narrative_ontology:human_readable(valuation_legitimacy__dcf_fundamentalist, "Option-Premium Space-Group Mark Against Proven Cash Flows").
narrative_ontology:topic_domain(valuation_legitimacy__dcf_fundamentalist, "economic/technological").

domain_priors:requires_active_enforcement(valuation_legitimacy__dcf_fundamentalist).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(valuation_legitimacy__dcf_fundamentalist, 'ca163fb2-a856-40d1-9a47-9c9f53a5380b').
narrative_ontology:cs_kernel_codification('ca163fb2-a856-40d1-9a47-9c9f53a5380b', formalized).
narrative_ontology:cs_authority_grounding('ca163fb2-a856-40d1-9a47-9c9f53a5380b', expertise).
narrative_ontology:cs_interpretation_layer_present('ca163fb2-a856-40d1-9a47-9c9f53a5380b').
narrative_ontology:cs_reading_relation('ca163fb2-a856-40d1-9a47-9c9f53a5380b', valuation_legitimacy__real_options_technologist, influences).
narrative_ontology:cs_reading_relation('ca163fb2-a856-40d1-9a47-9c9f53a5380b', valuation_legitimacy__musk_cult_believer, forecloses).
narrative_ontology:cs_reading_relation('ca163fb2-a856-40d1-9a47-9c9f53a5380b', valuation_legitimacy__governance_skeptic, coexists_with).
narrative_ontology:cs_axiom('ca163fb2-a856-40d1-9a47-9c9f53a5380b', foundational, proven_cash_flow_primacy).
narrative_ontology:cs_axiom_status(proven_cash_flow_primacy, holdable).
narrative_ontology:cs_axiom_grounding('ca163fb2-a856-40d1-9a47-9c9f53a5380b', proven_cash_flow_primacy, empirically_contingent).
narrative_ontology:cs_axiom('ca163fb2-a856-40d1-9a47-9c9f53a5380b', foundational, unproven_capability_priced_as_option_not_asset).
narrative_ontology:cs_axiom_status(unproven_capability_priced_as_option_not_asset, holdable).
narrative_ontology:cs_axiom_grounding('ca163fb2-a856-40d1-9a47-9c9f53a5380b', unproven_capability_priced_as_option_not_asset, instrumental).
narrative_ontology:cs_reference_frame('ca163fb2-a856-40d1-9a47-9c9f53a5380b', proven_cash_flow_discounting).
narrative_ontology:cs_drift_state('ca163fb2-a856-40d1-9a47-9c9f53a5380b', contemporary_ai_capex_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('ca163fb2-a856-40d1-9a47-9c9f53a5380b', '').
narrative_ontology:cs_kernel_id(valuation_legitimacy__dcf_fundamentalist, valuation_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(valuation_legitimacy__dcf_fundamentalist, founder_control_holder).
narrative_ontology:constraint_beneficiary(valuation_legitimacy__dcf_fundamentalist, early_stage_investors).
narrative_ontology:constraint_victim(valuation_legitimacy__dcf_fundamentalist, late_stage_equity_buyers).
narrative_ontology:constraint_victim(valuation_legitimacy__dcf_fundamentalist, retail_secondary_buyers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(valuation_legitimacy__dcf_fundamentalist, employee_equity_holders).
narrative_ontology:constraint_victim(valuation_legitimacy__dcf_fundamentalist, employee_equity_holders).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Owns a minority of the equity but controls the votes and authors the public story about what the company will become. Can sell portions of the stake into tender offers while the mark holds, and the same mark sets the terms of employee compensation and future fundraising. Both the largest holder of the position and the seat that produces the narrative supporting it.
narrative_ontology:constraint_stakeholder(valuation_legitimacy__dcf_fundamentalist, founder_control_holder, agenda_setter,
    powerful, generational, mobile, global).
narrative_ontology:stakeholder_secondary_role(valuation_legitimacy__dcf_fundamentalist, founder_control_holder, beneficiary).

% Entered at valuations orders of magnitude below the current mark. Can realize the appreciation in secondary sales or wait for a listing. They do not operate the company; they collect the gain that the narrative and the absence of a public price make available.
narrative_ontology:constraint_stakeholder(valuation_legitimacy__dcf_fundamentalist, early_stage_investors, beneficiary,
    institutional, biographical, mobile, global).

% Funds and sovereign vehicles that bought at recent marks. Their positions are illiquid, carried at the last round, and cannot be hedged by selling short. They pay the premium for exposure to a company whose operating profit would support a small fraction of the price; their exit is a future listing or sale at a price they do not set.
narrative_ontology:constraint_stakeholder(valuation_legitimacy__dcf_fundamentalist, late_stage_equity_buyers, payer,
    institutional, biographical, constrained, global).

% Individuals buying through secondary platforms and feeder vehicles at the top of the narrative, with high fees and lockups. They have the least information and the least ability to negotiate terms, and no way to express a negative view. Their only alternative is not to own the asset, which few channels present as a choice.
narrative_ontology:constraint_stakeholder(valuation_legitimacy__dcf_fundamentalist, retail_secondary_buyers, payer,
    powerless, biographical, trapped, global).

% Paid partly in restricted stock at the current mark. Older grants are far above their strike and have appreciated; new grants are struck at the top and create tax liability on paper gains they cannot sell. Tender offers are periodic and rationed, and departure forfeits unvested equity.
narrative_ontology:constraint_stakeholder(valuation_legitimacy__dcf_fundamentalist, employee_equity_holders, payer,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(valuation_legitimacy__dcf_fundamentalist, employee_equity_holders, beneficiary).

% Would contest the mark if they could borrow shares and sell them. There is no borrow, no listed option chain, and no continuous market, so the negative view can only be voiced, not traded. Their absence is what lets the mark stand without a counter-bidder.
narrative_ontology:constraint_stakeholder(valuation_legitimacy__dcf_fundamentalist, short_sellers, excluded,
    organized, biographical, constrained, global).

% Publish sum-of-the-parts valuations grounded in segment cash flows and explicit discount rates. They hold no position and collect nothing from the mark; their work supplies the outside number the mark is compared against. They argue for segment disclosure, a stated discount rate, and explicit failure probabilities for the speculative programs.
narrative_ontology:constraint_stakeholder(valuation_legitimacy__dcf_fundamentalist, dcf_skeptic_analysts, observer,
    analytical, biographical, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(valuation_legitimacy__dcf_fundamentalist, founder_control_holder).
narrative_ontology:fixing_cost_class(valuation_legitimacy__dcf_fundamentalist, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared pricing convention through which many investors, employees, and lenders can hold and transact an illiquid, long-horizon hardware company without individually auditing rockets; it also channels capital into capability that debt markets and conventional equity would not fund while it is unproven.
% TRANSFER_FUNCTION: Moves present value from new equity buyers (late-stage funds, retail secondary buyers, employees receiving new grants) to the founder and early holders who can sell at the embedded premium, and converts claims about future capability into present balance-sheet value.
% ABSENT_VOICES: Short sellers cannot express a negative view in a private, unborrowable security; the broadband segment's own operating profit has no direct seat at the pricing table; employees who would prefer cash compensation at a lower mark are represented only by the tender process. Those excluded would argue for segment-level disclosure and a cash-flow-based mark.
% DISAPPEARANCE_RATIONALE: If the option premium vanished overnight and the group were priced at 10-20x broadband operating profit, financing rounds, employee compensation, founder control, and every carried LP mark would have to be restructured. The engineering would persist; the capital structure and the incentives built on it would not.
% FOUNDING_PROBLEM: Space launch and satellite broadband are capital-intensive, high-risk ventures that private capital would not fund on conventional cash-flow terms while the capability was unproven; a convention that capitalizes option space let development proceed before revenues existed.
% FOUNDING_PROBLEM_CORROBORATION: The founder attests the problem is live, citing the capital needs of Mars and orbital infrastructure. Outside the benefiting seats, the broadband segment's disclosed operating profit corroborates that the operating business no longer needs option-value funding, and independent analysts corroborate the reading that the premium now funds wealth transfer rather than development. The founder's version has no corroboration from anyone who does not hold the equity.
narrative_ontology:disappearance_verdict(valuation_legitimacy__dcf_fundamentalist, world_rearranges).
narrative_ontology:founding_problem_status(valuation_legitimacy__dcf_fundamentalist, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(valuation_legitimacy__dcf_fundamentalist, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(valuation_legitimacy__dcf_fundamentalist, 'none', 1).
narrative_ontology:epsilon_provenance(valuation_legitimacy__dcf_fundamentalist, 0.7, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(valuation_legitimacy__dcf_fundamentalist_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(valuation_legitimacy__dcf_fundamentalist, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(valuation_legitimacy__dcf_fundamentalist_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.70 rather than higher because buyers do receive real assets: a profitable broadband business and a launch business with genuine cost leadership. It is 0.70 rather than lower because roughly ninety-five percent of the mark is not grounded in those cash flows, and the seats that set the mark are the seats that can realize it. Suppression is 0.60: purchases are not coerced, but the negative view is unavailable (no borrow, no listed options, no continuous market), positions are locked by tender rationing and listing uncertainty, and employees forfeit on departure. Theater ratio is 0.45: engineering is real, but a large share of the activity supporting the mark is narrative production - Mars timelines, orbital-AI framing, addressable-market expansion - rather than cash generation. Accessibility collapse is 0.40: the structure is legible from the financial statements and declining to buy remains possible, so alternatives have not fully closed. Resistance is 0.40: skeptical analysis exists and is published, but it cannot be converted into a trade. The claim and the metrics are authored independently: the claim is that a real capital-formation function and an asymmetric transfer are both present, and the metrics describe how much of each.
 *
 * PERSPECTIVAL GAP:
 *   From the founder's seat the mark is the market's own price for capability not yet monetized, and illiquidity is the feature that lets long-horizon bets survive quarterly pressure. From the late-stage buyer's seat the same number is a price set by a seller with better information and no need to sell, on a security that cannot be hedged. From the retail secondary buyer's seat it is the only channel to the asset, entered at the top of the narrative, with fees and lockups attached. From the employee's seat it is compensation real on paper and untouchable in practice. The engine computes each seat from power and exit; the authored metrics are shared across all of them.
 *
 * DIRECTIONALITY LOGIC:
 *   The founder sits toward the beneficiary end: he sets the narrative, controls the votes, and can realize the mark in tender offers. Early-stage investors are beneficiaries with mobile exit, since their cost basis is far below the mark. Late-stage equity buyers and retail secondary buyers are targets: they pay the premium, hold illiquid positions, and cannot express the opposite view. Employees are genuinely dual: older grants have appreciated while new grants are struck at the top and taxed on unrealized gains. Short sellers are excluded rather than targeted - the mechanism keeping the mark uncontested is precisely their inability to participate. The DCF analyst is an observer who collects nothing from the mark.
 *
 * MANDATROPHY ANALYSIS:
 *   The capital-formation mandate has not fully atrophied: Starship and constellation deployment still require investors willing to fund capability before it earns. But the premium has outlived its funding function for the operating business, which now generates operating profit and can fund further deployment internally. What remains is a mark sustained by narrative and by the absence of any mechanism to contest it. Treating the arrangement as pure coordination would miss the transfer from late buyers to early holders; treating it as pure extraction would miss the genuine funding of long-horizon hardware that no debt market would have financed. The omegas carry what cannot be settled from the outside: whether the option space has a defensible present value, and whether the mark is a clearing price or a round convention.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    reading_locus_legitimacy_criterion,
    'This constraint is one reading of the valuation_legitimacy kernel: is the legitimacy criterion the discounted value of proven cash flows, or something else - option space, founder track record, or minority-protection governance?',
    'Compare the readings'' predictions against realized outcomes: if cash-flow-based valuations predicted subsequent returns, financing terms, and repricing events better than track-record or option-space valuations, the cash-flow criterion is vindicated.',
    'If the criterion is not discounted cash flow, the measured transfer is smaller because buyers received what they paid for; if it is, the premium is a transfer from late buyers to early holders.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(reading_locus_legitimacy_criterion, conceptual, 'Which legitimacy criterion the kernel should be read against; the sibling readings differ here.').

omega_variable(
    option_space_present_value,
    'Does the unproven program portfolio - vehicle reusability, orbital AI, Mars settlement - have a defensible present value, or is it an unpriceable narrative?',
    'Milestone-contingent evidence: demonstrated reuse cadence, per-kilogram cost curves, and probability-weighted payoff estimates with explicit failure probabilities and discount rates.',
    'If a defensible option value exists, extractiveness falls and the arrangement moves toward coordination; if not, the premium is pure transfer.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(option_space_present_value, empirical, 'Whether the option premium is priceable or narrative.').

omega_variable(
    mark_price_discovery_quality,
    'Is the $1.75T mark a genuine clearing price or a stale last-round artifact, given no continuous market and the spread between common-stock appraisals and preferred round prices?',
    'Secondary transaction data, tender-offer clearing prices, and comparison of common-stock valuations with preferred round prices over successive rounds.',
    'If stale, the transfer from late buyers is larger than the quoted price suggests; if repeatedly cleared in secondaries, the market is collectively asserting the option value.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(mark_price_discovery_quality, empirical, 'Whether the mark reflects a clearing price or a round-price convention.').

omega_variable(
    suppression_mechanism_ambiguity,
    'Is the measured suppression structural - illiquidity, no borrow, lockups, mandate-driven exposure - or internalized, with investors believing the mission justifies any price?',
    'Post-listing trajectory: if demand collapses once continuous markets and shorting exist, suppression was mainly structural; if the premium persists against open market mechanics, it is internalized narrative capture.',
    'If internalized, effective suppression is higher than the structural measure and the arrangement sits closer to capture than to coordination.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_ambiguity, empirical, 'Structural versus internalized suppression in the valuation regime.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(valuation_legitimacy__dcf_fundamentalist, 0, 24).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(valu_tr_t0, valuation_legitimacy__dcf_fundamentalist, theater_ratio, 0, 0.18).
narrative_ontology:measurement(valu_tr_t5, valuation_legitimacy__dcf_fundamentalist, theater_ratio, 5, 0.24).
narrative_ontology:measurement(valu_tr_t10, valuation_legitimacy__dcf_fundamentalist, theater_ratio, 10, 0.3).
narrative_ontology:measurement(valu_tr_t15, valuation_legitimacy__dcf_fundamentalist, theater_ratio, 15, 0.36).
narrative_ontology:measurement(valu_tr_t20, valuation_legitimacy__dcf_fundamentalist, theater_ratio, 20, 0.41).
narrative_ontology:measurement(valu_tr_t24, valuation_legitimacy__dcf_fundamentalist, theater_ratio, 24, 0.45).

% Extraction over time
narrative_ontology:measurement(valu_be_t0, valuation_legitimacy__dcf_fundamentalist, base_extractiveness, 0, 0.26).
narrative_ontology:measurement(valu_be_t5, valuation_legitimacy__dcf_fundamentalist, base_extractiveness, 5, 0.38).
narrative_ontology:measurement(valu_be_t10, valuation_legitimacy__dcf_fundamentalist, base_extractiveness, 10, 0.5).
narrative_ontology:measurement(valu_be_t15, valuation_legitimacy__dcf_fundamentalist, base_extractiveness, 15, 0.58).
narrative_ontology:measurement(valu_be_t20, valuation_legitimacy__dcf_fundamentalist, base_extractiveness, 20, 0.65).
narrative_ontology:measurement(valu_be_t24, valuation_legitimacy__dcf_fundamentalist, base_extractiveness, 24, 0.7).

% Suppression requirement over time
narrative_ontology:measurement(valu_su_t0, valuation_legitimacy__dcf_fundamentalist, suppression_requirement, 0, 0.28).
narrative_ontology:measurement(valu_su_t5, valuation_legitimacy__dcf_fundamentalist, suppression_requirement, 5, 0.36).
narrative_ontology:measurement(valu_su_t10, valuation_legitimacy__dcf_fundamentalist, suppression_requirement, 10, 0.44).
narrative_ontology:measurement(valu_su_t15, valuation_legitimacy__dcf_fundamentalist, suppression_requirement, 15, 0.5).
narrative_ontology:measurement(valu_su_t20, valuation_legitimacy__dcf_fundamentalist, suppression_requirement, 20, 0.56).
narrative_ontology:measurement(valu_su_t24, valuation_legitimacy__dcf_fundamentalist, suppression_requirement, 24, 0.6).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(valuation_legitimacy__dcf_fundamentalist, resource_allocation).
narrative_ontology:affects_constraint(valuation_legitimacy__dcf_fundamentalist, valuation_legitimacy__real_options_technologist).
narrative_ontology:affects_constraint(valuation_legitimacy__dcf_fundamentalist, valuation_legitimacy__musk_cult_believer).
narrative_ontology:affects_constraint(valuation_legitimacy__dcf_fundamentalist, valuation_legitimacy__governance_skeptic).

% DUAL FORMULATION NOTE:
% valuation_legitimacy decomposes into four readings of one kernel, each written as a separate constraint with its own extractiveness: dcf_fundamentalist (proven cash flows), real_options_technologist (option space), musk_cult_believer (track record), governance_skeptic (minority protection). The referent - the company's mark and the practice of setting it - is shared; the legitimacy criterion is not, so the readings must not be averaged into a single story.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

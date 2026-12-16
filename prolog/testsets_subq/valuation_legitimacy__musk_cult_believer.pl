% ============================================================================
% CONSTRAINT STORY: valuation_legitimacy__musk_cult_believer
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-18
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_valuation_legitimacy__musk_cult_believer, []).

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
 *   constraint_id: valuation_legitimacy__musk_cult_believer
 *   human_readable: Founder Track-Record Valuation Legitimacy (Musk Believer Reading)
 *   domain: corporate finance / technology governance / space economics
 *
 * SUMMARY:
 *   The standing arrangement under contest is the legitimacy of Musk-company
 *   valuations. This story is one reading of that kernel: the believer
 *   reading, in which legitimacy flows from a founder's demonstrated delivery
 *   of goals that conventional analysis called impossible, and in which
 *   accounting metrics are lagging indicators rather than arbiters. It is
 *   generated as a single eps-invariant reading: the siblings
 *   (dcf_fundamentalist, real_options_technologist, governance_skeptic) are
 *   not described inside this constraint and their eps values are not
 *   averaged with this one. The reading's own beneficiary set is believers
 *   who buy and hold; its own victim set is shorts and skeptics. The authored
 *   structural data also records the concentrated insider seat and the
 *   involuntary passive-holder seat, because the extraction path runs through
 *   them whether or not the reading names them. Claimed type is tangled_rope:
 *   a genuine capital-allocation function and an asymmetric extraction path
 *   held together by active enforcement (board ratification, control-block
 *   voting, index mechanics, litigation).
 *
 * KEY AGENTS:
 *   - - musk_and_founder_insiders: agenda setter and concentrated beneficiary (institutional / arbitrage)
 *   - - board_and_compensation_committee: agenda setter by capture (institutional / identity_locked)
 *   - - believer_retail_holders: declared beneficiary who also bears downside (moderate / constrained)
 *   - - short_sellers: target whose forced exit is the ascent mechanism (organized / trapped)
 *   - - passive_index_holders: involuntary target (powerless / constrained)
 *   - - valuation_skeptics: target by professional delegitimation (moderate / constrained)
 *   - - courts_and_regulators: analytical observer (institutional / analytical)
 *   - - departing_technical_staff: absent voice (moderate / mobile)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(valuation_legitimacy__musk_cult_believer, 0.52).
domain_priors:suppression_score(valuation_legitimacy__musk_cult_believer, 0.4).
domain_priors:theater_ratio(valuation_legitimacy__musk_cult_believer, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(valuation_legitimacy__musk_cult_believer, extractiveness, 0.52).
narrative_ontology:constraint_metric(valuation_legitimacy__musk_cult_believer, suppression_requirement, 0.4).
narrative_ontology:constraint_metric(valuation_legitimacy__musk_cult_believer, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(valuation_legitimacy__musk_cult_believer, accessibility_collapse, 0.48).
narrative_ontology:constraint_metric(valuation_legitimacy__musk_cult_believer, resistance, 0.52).

% --- Constraint claim ---
narrative_ontology:constraint_claim(valuation_legitimacy__musk_cult_believer, tangled_rope).
narrative_ontology:human_readable(valuation_legitimacy__musk_cult_believer, "Founder Track-Record Valuation Legitimacy (Musk Believer Reading)").
narrative_ontology:topic_domain(valuation_legitimacy__musk_cult_believer, "corporate finance / technology governance / space economics").

domain_priors:requires_active_enforcement(valuation_legitimacy__musk_cult_believer).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(valuation_legitimacy__musk_cult_believer, '52a740a1-3265-4f09-82f5-a416ac71d76f').
narrative_ontology:cs_kernel_codification('52a740a1-3265-4f09-82f5-a416ac71d76f', distributed).
narrative_ontology:cs_authority_grounding('52a740a1-3265-4f09-82f5-a416ac71d76f', distributed).
narrative_ontology:cs_reading_relation('52a740a1-3265-4f09-82f5-a416ac71d76f', valuation_legitimacy__dcf_fundamentalist, coexists_with).
narrative_ontology:cs_reading_relation('52a740a1-3265-4f09-82f5-a416ac71d76f', valuation_legitimacy__real_options_technologist, influences).
narrative_ontology:cs_reading_relation('52a740a1-3265-4f09-82f5-a416ac71d76f', valuation_legitimacy__governance_skeptic, forecloses).
narrative_ontology:cs_axiom('52a740a1-3265-4f09-82f5-a416ac71d76f', foundational, demonstrated_execution_legitimates_valuation).
narrative_ontology:cs_axiom_status(demonstrated_execution_legitimates_valuation, holdable).
narrative_ontology:cs_axiom_grounding('52a740a1-3265-4f09-82f5-a416ac71d76f', demonstrated_execution_legitimates_valuation, instrumental).
narrative_ontology:cs_axiom('52a740a1-3265-4f09-82f5-a416ac71d76f', foundational, concentrated_founder_control_creates_value).
narrative_ontology:cs_axiom_status(concentrated_founder_control_creates_value, holdable).
narrative_ontology:cs_axiom_grounding('52a740a1-3265-4f09-82f5-a416ac71d76f', concentrated_founder_control_creates_value, empirically_contingent).
narrative_ontology:cs_axiom('52a740a1-3265-4f09-82f5-a416ac71d76f', secondary, accounting_metrics_lag_technological_value).
narrative_ontology:cs_axiom_status(accounting_metrics_lag_technological_value, holdable).
narrative_ontology:cs_axiom_grounding('52a740a1-3265-4f09-82f5-a416ac71d76f', accounting_metrics_lag_technological_value, empirically_contingent).
narrative_ontology:cs_reference_frame('52a740a1-3265-4f09-82f5-a416ac71d76f', execution_backed_valuation).
narrative_ontology:cs_drift_state('52a740a1-3265-4f09-82f5-a416ac71d76f', post_compensation_ratification, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('52a740a1-3265-4f09-82f5-a416ac71d76f', '').
narrative_ontology:cs_kernel_id(valuation_legitimacy__musk_cult_believer, valuation_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(valuation_legitimacy__musk_cult_believer, musk_and_founder_insiders).
narrative_ontology:constraint_beneficiary(valuation_legitimacy__musk_cult_believer, believer_retail_holders).
narrative_ontology:constraint_victim(valuation_legitimacy__musk_cult_believer, short_sellers).
narrative_ontology:constraint_victim(valuation_legitimacy__musk_cult_believer, passive_index_holders).
narrative_ontology:constraint_victim(valuation_legitimacy__musk_cult_believer, valuation_skeptics).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(valuation_legitimacy__musk_cult_believer, believer_retail_holders).
narrative_ontology:constraint_vindicates(valuation_legitimacy__musk_cult_believer, execution_over_forecast).
narrative_ontology:constraint_vindicates(valuation_legitimacy__musk_cult_believer, founder_led_capital_allocation).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Sets the terms of valuation legitimacy: the founder's delivery record is treated as primary evidence and accounting metrics as backward-looking. Holds 82.4% of voting power on roughly 42% of the equity, staffs the board and compensation committee, and holds performance-share tranches whose vesting is tied to operational milestones and a Mars colony. Can sell, pledge, hold, or move the company to a friendlier corporate jurisdiction when a court voids a pay package.
narrative_ontology:constraint_stakeholder(valuation_legitimacy__musk_cult_believer, musk_and_founder_insiders, agenda_setter,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(valuation_legitimacy__musk_cult_believer, musk_and_founder_insiders, beneficiary).

% Designs, prices, and ratifies the performance-share packages that turn the track-record thesis into a compensation schedule. Its members' standing is tied to the founder remaining in place, and its deliberations are framed as retaining a uniquely capable leader rather than as negotiating a price. It can amend the package but has no credible outside candidate against which to benchmark it.
narrative_ontology:constraint_stakeholder(valuation_legitimacy__musk_cult_believer, board_and_compensation_committee, agenda_setter,
    institutional, generational, identity_locked, national).

% Buy and hold on the conviction that the founder delivers what conventional analysis calls impossible, so drawdowns read as entry points rather than as evidence against the thesis. They capture the upside if the record generalizes and absorb dilution and drawdowns when it does not. Exit is available but costly: selling means conceding the thesis, and tax and conviction both hold the position in place.
narrative_ontology:constraint_stakeholder(valuation_legitimacy__musk_cult_believer, believer_retail_holders, beneficiary,
    moderate, biographical, constrained, global).
narrative_ontology:stakeholder_secondary_role(valuation_legitimacy__musk_cult_believer, believer_retail_holders, payer).

% Bet that the valuation outruns the cash flows and are marked to market daily. In the believing account their losses are the proof of strength and their covering rallies the mechanism of ascent. Exit exists but is forced by price: rising margin requirements convert their exit into further ascent.
narrative_ontology:constraint_stakeholder(valuation_legitimacy__musk_cult_believer, short_sellers, payer,
    organized, immediate, trapped, global).

% Pension beneficiaries and index-fund participants who hold the stock because its index weight is large, not because they endorsed the thesis. Concentration risk and correlated drawdown arrive without consent, and their proxies are voted by managers with different incentives. Exiting means leaving the broad market, not leaving this position.
narrative_ontology:constraint_stakeholder(valuation_legitimacy__musk_cult_believer, passive_index_holders, payer,
    powerless, generational, constrained, global).

% Sell-side analysts, financial journalists, and governance researchers who apply cash-flow and related-party analysis. Their objections are answered by the delivery record rather than by the accounts, and their professional credibility is spent in the attempt. They cannot opt out of the valuation serving as a benchmark for the sector they cover.
narrative_ontology:constraint_stakeholder(valuation_legitimacy__musk_cult_believer, valuation_skeptics, payer,
    moderate, biographical, constrained, national).

% Delaware Chancery, federal securities regulators, and state corporate law adjudicate whether the compensation process was fair and disclosures accurate. They can void a package, and management can reincorporate elsewhere. They see the process clearly but do not price the technology, so their findings leave the valuation thesis itself untouched.
narrative_ontology:constraint_stakeholder(valuation_legitimacy__musk_cult_believer, courts_and_regulators, observer,
    institutional, generational, analytical, national).

% Leave or are pushed out, usually bound by nondisclosure and non-disparagement. They hold the most direct evidence about execution risk inside the ventures, and that evidence does not reach the market. Their departure is the one exit in this story that is actually open, which is exactly why their silence carries structural weight.
narrative_ontology:constraint_stakeholder(valuation_legitimacy__musk_cult_believer, departing_technical_staff, excluded,
    moderate, biographical, mobile, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(valuation_legitimacy__musk_cult_believer, musk_and_founder_insiders).
narrative_ontology:fixing_cost_class(valuation_legitimacy__musk_cult_believer, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Aggregates dispersed, non-computable judgment about whether a technically uncertain venture will work into a single investable signal: a founder whose demonstrated delivery substitutes for cash-flow evidence at the stage where cash-flow evidence cannot exist. It coordinates capital, engineering labor, suppliers, and customers around long-horizon projects that discounted cash flow would underprice at inception.
% TRANSFER_FUNCTION: Moves capital from retail believers, passive index participants, and short sellers toward founder insiders and early holders; moves control rights from dispersed shareholders to the founder bloc; and moves credibility earned in engineering (booster reuse, satellite broadband, EV manufacturing at scale) onto financial claims those achievements do not directly measure.
% ABSENT_VOICES: Engineers bound by nondisclosure, employees with equity locked in one correlated basket, pension beneficiaries who never chose the exposure, and the future customers or taxpayers who would bear the cost if the unexecuted ventures fail. They are outside the shareholder conversation, and the believing account reads their absence as consent.
% DISAPPEARANCE_RATIONALE: If track-record legitimacy vanished overnight, the valuations would have to be rebuilt from cash flows and option models, the compensation packages would lose their justification, financing costs for the unexecuted ventures would rise sharply, index weights would reprice, and the short positions that are currently forced would clear. The ventures that already earn revenue would survive; the price support for the rest would not.
% FOUNDING_PROBLEM: How to finance and staff capital-intensive ventures whose payoff cannot be estimated from current cash flows, in public markets that demand near-term accounting evidence and in a capital environment that punishes unpriceable uncertainty.
% FOUNDING_PROBLEM_CORROBORATION: The founder and the believer community attest that the problem is live and that only track-record legitimacy can solve it. Outside the beneficiary set, launch-industry data corroborate the delivery record itself (booster reuse, cadence, cost per kilogram), while sell-side and academic finance attest the opposite conclusion about the valuation: that the executed businesses have passed the stage the criterion was built for and the criterion now functions as price support. Courts and regulators corroborate neither; they adjudicate process, not pricing. No party outside the believer set corroborates the claim that financial metrics are lagging indicators for the current valuation.
narrative_ontology:disappearance_verdict(valuation_legitimacy__musk_cult_believer, world_rearranges).
narrative_ontology:founding_problem_status(valuation_legitimacy__musk_cult_believer, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(valuation_legitimacy__musk_cult_believer, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(valuation_legitimacy__musk_cult_believer, 'none', 1).
narrative_ontology:epsilon_provenance(valuation_legitimacy__musk_cult_believer, 0.52, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(valuation_legitimacy__musk_cult_believer_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(valuation_legitimacy__musk_cult_believer, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(valuation_legitimacy__musk_cult_believer_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is 0.52: substantial but not dominant, because the executed ventures genuinely produced value while the control rights and the performance-share schedule concentrate the gains at one seat. Suppression is 0.40: nobody is contractually forced to hold, but board capture, control-block voting, nondisclosure, index mechanics, and the squeeze on shorts leave most seats with no practical alternative. Theater is 0.42 and rising fastest of the three series: governance rituals (board review, shareholder ratification, jurisdictional reincorporation) have increasingly performed the form of oversight while the substantive pricing decision is settled elsewhere. Accessibility collapse is 0.48 because rival valuation methods remain widely understood and available, only socially delegitimated; resistance is 0.52 because shorts, skeptics, and some regulators push back continuously. All three series share the grid 0, 6, 12, 18, 24, 30, so no metric is sampled at a point another metric lacks. Claim and metrics are independent: the reading claims tangled_rope and the numbers are what I take to be descriptively true, not tuned to that claim.
 *
 * PERSPECTIVAL GAP:
 *   From the founder and insider seat the same structure reads as coordination it built and maintains: capital is raised, talent is assembled, and hard things get done. From the short seat it reads as a squeeze; from the passive holder seat as uncompensated concentration; from the skeptic seat as an unfalsifiable claim structure; from the board seat as an unavoidable retention problem. The engine computes these per-seat divergences from power and exit; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   musk_and_founder_insiders is the concentrated beneficiary and administers the criterion, so its directionality sits near the beneficiary end. believer_retail_holders is declared beneficiary because the reading's own account places them there, but their exit is constrained and they absorb drawdowns, so the secondary payer role records a genuinely dual position and their directionality is nearer symmetric than a pure beneficiary's. short_sellers, passive_index_holders, and valuation_skeptics are targets: they bear costs without collecting, and their exits are respectively trapped, constrained, and constrained, which pushes them toward the full-target end. No override is authored, because the beneficiary and victim declarations plus the differing exit options already produce the qualitative ordering; the one place a per-atom override would be needed is the powerless atom, and its two occupants here point in opposite directions, so an override would be wrong for one of them.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem was financing ventures whose payoff cannot be computed from current cash flows. For launch and broadband it is substantially solved: those units have revenue, cadence, and cost data, and their valuation no longer needs the track-record criterion. The criterion persists as price support for the parts that remain unexecuted (robotaxi, humanoid robots, Mars), and the R5 mismatch is the signature: status is contested, but if it were declared dead while disappearance_verdict is world_rearranges, the engine would raise the capture or zombie flag. I decline to declare it dead because the unexecuted ventures genuinely remain pre-cash-flow; I mark it contested rather than live because the believer's own evidence is drawn from businesses that have already passed the stage the criterion was built for.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    track_record_vs_survivorship,
    'Is the founder''s delivery record evidence of a repeatable estimator, or the visible survivor of a base rate that includes many founder-led ventures which attempted the same class of projects and failed?',
    'Base-rate comparison across comparable founder-led capital-intensive ventures with pre-registered success criteria, rather than selection on the visible cases.',
    'If survivorship dominates, the track-record criterion carries no valuation information and the arrangement is a narrative transfer rather than a coordination device; if repeatable, the reading''s legitimacy claim survives.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(track_record_vs_survivorship, empirical, 'Whether the delivery record is a repeatable estimator or a survivorship artifact.').

omega_variable(
    metric_immunization,
    'Is ''financial metrics are lagging indicators'' a correct statement about early-stage capital-intensive ventures, or an unfalsifiable immunization that defers every disconfirmation indefinitely?',
    'Out-of-sample test of whether track-record-justified valuations predict realized returns better than cash-flow-based valuations over a full cycle including a drawdown.',
    'If unfalsifiable, the suppression of alternative valuation methods is extraction and effective extraction rises; if correct, part of the measured extraction is the price of genuinely long-horizon coordination.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(metric_immunization, empirical, 'Whether the lagging-indicator claim is a horizon fact or an immunization.').

omega_variable(
    kernel_reading_location,
    'This is one reading of the kernel valuation_legitimacy (reading: musk_cult_believer); the siblings are dcf_fundamentalist, real_options_technologist, and governance_skeptic. Where exactly do the readings disagree?',
    'Cross-reading comparison of authored structural elements: the disagreement is located at the legitimacy criterion (track record vs. discounted cash flow vs. option space vs. governance protection) and at the beneficiary/victim assignment, not at the underlying facts about the company.',
    'A sibling reading would change the claimed type, the beneficiary set, and eps for the same referent: dcf_fundamentalist would author low coordination and high extraction of price from fundamentals; governance_skeptic would name minority shareholders as the primary victims; real_options_technologist would keep the option value but drop the founder as the unit of analysis.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Reading location within the valuation_legitimacy kernel.').

omega_variable(
    performance_share_credibility,
    'Is a performance-share package vesting on a Mars colony a credible commitment device aligning the founder with long-horizon value, or a claim on value that no board can price?',
    'Independent valuation of each tranche''s operational triggers against the board''s alternative of cash compensation, plus the dilution cost to non-controlling holders.',
    'If credible commitment, the package is coordination cost and sits near the Boltzmann floor; if unmeasurable, it is extraction routed through an unfalsifiable milestone set.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(performance_share_credibility, conceptual, 'Credible commitment or unmeasurable claim.').

omega_variable(
    belief_coordination_vs_manufactured_narrative,
    'Is believer conviction independent information that coordinates capital, or a manufactured narrative amplified by media and index flows?',
    'Decompose retail flows and sentiment against independently sourced engineering milestones, and test whether belief leads or follows price.',
    'If manufactured, the coordination function is thinner than the reading claims and the directionality of believer holders moves toward the target end.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(belief_coordination_vs_manufactured_narrative, empirical, 'Whether belief is information or manufactured narrative.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(valuation_legitimacy__musk_cult_believer, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(vlm_believer_tr_t0, valuation_legitimacy__musk_cult_believer, theater_ratio, 0, 0.1).
narrative_ontology:measurement(vlm_believer_tr_t6, valuation_legitimacy__musk_cult_believer, theater_ratio, 6, 0.14).
narrative_ontology:measurement(vlm_believer_tr_t12, valuation_legitimacy__musk_cult_believer, theater_ratio, 12, 0.2).
narrative_ontology:measurement(vlm_believer_tr_t18, valuation_legitimacy__musk_cult_believer, theater_ratio, 18, 0.27).
narrative_ontology:measurement(vlm_believer_tr_t24, valuation_legitimacy__musk_cult_believer, theater_ratio, 24, 0.35).
narrative_ontology:measurement(vlm_believer_tr_t30, valuation_legitimacy__musk_cult_believer, theater_ratio, 30, 0.42).

% Extraction over time
narrative_ontology:measurement(vlm_believer_be_t0, valuation_legitimacy__musk_cult_believer, base_extractiveness, 0, 0.2).
narrative_ontology:measurement(vlm_believer_be_t6, valuation_legitimacy__musk_cult_believer, base_extractiveness, 6, 0.27).
narrative_ontology:measurement(vlm_believer_be_t12, valuation_legitimacy__musk_cult_believer, base_extractiveness, 12, 0.34).
narrative_ontology:measurement(vlm_believer_be_t18, valuation_legitimacy__musk_cult_believer, base_extractiveness, 18, 0.41).
narrative_ontology:measurement(vlm_believer_be_t24, valuation_legitimacy__musk_cult_believer, base_extractiveness, 24, 0.47).
narrative_ontology:measurement(vlm_believer_be_t30, valuation_legitimacy__musk_cult_believer, base_extractiveness, 30, 0.52).

% Suppression requirement over time
narrative_ontology:measurement(vlm_believer_su_t0, valuation_legitimacy__musk_cult_believer, suppression_requirement, 0, 0.12).
narrative_ontology:measurement(vlm_believer_su_t6, valuation_legitimacy__musk_cult_believer, suppression_requirement, 6, 0.17).
narrative_ontology:measurement(vlm_believer_su_t12, valuation_legitimacy__musk_cult_believer, suppression_requirement, 12, 0.23).
narrative_ontology:measurement(vlm_believer_su_t18, valuation_legitimacy__musk_cult_believer, suppression_requirement, 18, 0.29).
narrative_ontology:measurement(vlm_believer_su_t24, valuation_legitimacy__musk_cult_believer, suppression_requirement, 24, 0.35).
narrative_ontology:measurement(vlm_believer_su_t30, valuation_legitimacy__musk_cult_believer, suppression_requirement, 30, 0.4).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(valuation_legitimacy__musk_cult_believer, resource_allocation).
narrative_ontology:affects_constraint(valuation_legitimacy__musk_cult_believer, valuation_legitimacy__dcf_fundamentalist).
narrative_ontology:affects_constraint(valuation_legitimacy__musk_cult_believer, valuation_legitimacy__real_options_technologist).
narrative_ontology:affects_constraint(valuation_legitimacy__musk_cult_believer, valuation_legitimacy__governance_skeptic).

% DUAL FORMULATION NOTE:
% Constraint family: valuation_legitimacy. One kernel, four readings. This reading (musk_cult_believer) grounds legitimacy in a founder's delivery record; dcf_fundamentalist grounds it in discounted proven cash flows; real_options_technologist grounds it in technological option space; governance_skeptic grounds it in minority-shareholder protection. The readings share a referent and differ in eps, beneficiary/victim assignment, and claimed type, so they are separate constraints linked by network edges rather than one story with a measurement parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

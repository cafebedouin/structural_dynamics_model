% ============================================================================
% CONSTRAINT STORY: dual_class_legitimacy__minority_extraction
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_dual_class_legitimacy__minority_extraction, []).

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
 *   constraint_id: dual_class_legitimacy__minority_extraction
 *   human_readable: Minority Governance Entitlement Under Dual-Class Structures
 *   domain: corporate_governance/securities_law/organizational_economics
 *
 * SUMMARY:
 *   This story is the minority_extraction reading of the
 *   dual_class_legitimacy kernel: the standing arrangement in which public
 *   Class A shares carry one vote while founder-held Class B shares carry
 *   many, and controlled companies are exempt from board-independence
 *   requirements. The reading holds that governance is an entitlement
 *   proportional to capital committed and risk borne, and therefore that a
 *   controller who has contributed a fraction of the equity while the public
 *   absorbs most of the residual risk receives governance value that has not
 *   been earned. The referent is the standing arrangement, not the
 *   alternative the reading would put in its place: extractiveness is
 *   authored for the dual-class/controlled-company regime as it operates,
 *   assessed from this reading's seat. Sibling readings (founder_stewardship,
 *   disclosure_consent) are other constraints on the same kernel, linked via
 *   network.affects_constraints, and are not folded into this one's epsilon.
 *
 * KEY AGENTS:
 *   - - founder_controllers: agenda setter and beneficiary (powerful/arbitrage) â sets charter terms and collects governance value at a fraction of the risk capital
 *   - - class_a_public_shareholders: primary target (moderate/constrained) â bears residual risk without proportional voice
 *   - - index_fund_minority_holders: organized target (organized/constrained) â aggregates minority stakes but cannot bind
 *   - - ipo_new_public_investors: excluded party (moderate/constrained) â buys terms already fixed
 *   - - controlled_company_board: secondary agenda setter (institutional/constrained) â administers the exemption
 *   - - listing_authority: rule setter (institutional/constrained) â permits the structure and the exemption
 *   - - proxy_advisory_firms: advocacy observer (organized/constrained)
 *   - - securities_regulator: analytical observer (institutional/analytical)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(dual_class_legitimacy__minority_extraction, 0.62).
domain_priors:suppression_score(dual_class_legitimacy__minority_extraction, 0.55).
domain_priors:theater_ratio(dual_class_legitimacy__minority_extraction, 0.44).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(dual_class_legitimacy__minority_extraction, extractiveness, 0.62).
narrative_ontology:constraint_metric(dual_class_legitimacy__minority_extraction, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(dual_class_legitimacy__minority_extraction, theater_ratio, 0.44).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(dual_class_legitimacy__minority_extraction, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(dual_class_legitimacy__minority_extraction, resistance, 0.42).

% --- Constraint claim ---
narrative_ontology:constraint_claim(dual_class_legitimacy__minority_extraction, tangled_rope).
narrative_ontology:human_readable(dual_class_legitimacy__minority_extraction, "Minority Governance Entitlement Under Dual-Class Structures").
narrative_ontology:topic_domain(dual_class_legitimacy__minority_extraction, "corporate_governance/securities_law/organizational_economics").

domain_priors:requires_active_enforcement(dual_class_legitimacy__minority_extraction).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(dual_class_legitimacy__minority_extraction, '92946f9f-6b7f-4792-ad8c-f5f1aa7fe90d').
narrative_ontology:cs_kernel_codification('92946f9f-6b7f-4792-ad8c-f5f1aa7fe90d', formalized).
narrative_ontology:cs_authority_grounding('92946f9f-6b7f-4792-ad8c-f5f1aa7fe90d', extraction).
narrative_ontology:cs_interpretation_layer_present('92946f9f-6b7f-4792-ad8c-f5f1aa7fe90d').
narrative_ontology:cs_reading_relation('92946f9f-6b7f-4792-ad8c-f5f1aa7fe90d', dual_class_legitimacy__founder_stewardship, forecloses).
narrative_ontology:cs_reading_relation('92946f9f-6b7f-4792-ad8c-f5f1aa7fe90d', dual_class_legitimacy__disclosure_consent, influences).
narrative_ontology:cs_axiom('92946f9f-6b7f-4792-ad8c-f5f1aa7fe90d', foundational, proportional_governance_entitlement).
narrative_ontology:cs_axiom_status(proportional_governance_entitlement, holdable).
narrative_ontology:cs_axiom_grounding('92946f9f-6b7f-4792-ad8c-f5f1aa7fe90d', proportional_governance_entitlement, deontological).
narrative_ontology:cs_axiom('92946f9f-6b7f-4792-ad8c-f5f1aa7fe90d', secondary, control_concentration_imposes_agency_costs).
narrative_ontology:cs_axiom_status(control_concentration_imposes_agency_costs, holdable).
narrative_ontology:cs_axiom_grounding('92946f9f-6b7f-4792-ad8c-f5f1aa7fe90d', control_concentration_imposes_agency_costs, empirically_contingent).
narrative_ontology:cs_reference_frame('92946f9f-6b7f-4792-ad8c-f5f1aa7fe90d', proportional_governance_entitlement).
narrative_ontology:cs_drift_state('92946f9f-6b7f-4792-ad8c-f5f1aa7fe90d', post_ipo_dual_class_normalization, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('92946f9f-6b7f-4792-ad8c-f5f1aa7fe90d', '').
narrative_ontology:cs_kernel_id(dual_class_legitimacy__minority_extraction, dual_class_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(dual_class_legitimacy__minority_extraction, founder_controllers).
narrative_ontology:constraint_victim(dual_class_legitimacy__minority_extraction, class_a_public_shareholders).
narrative_ontology:constraint_victim(dual_class_legitimacy__minority_extraction, index_fund_minority_holders).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hold high-vote Class B stock that elects a board majority and controls charter amendments; their voting power exceeds their equity stake by design. They can convert to Class A and sell at will while retaining control, and they must consent to any sunset, so the arrangement's continuation is their decision.
narrative_ontology:constraint_stakeholder(dual_class_legitimacy__minority_extraction, founder_controllers, agenda_setter,
    powerful, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(dual_class_legitimacy__minority_extraction, founder_controllers, beneficiary).

% Provide most of the equity capital and absorb most of the residual risk, but elect a minority of directors and cannot initiate charter changes. Selling is the only real lever, and selling forfeits exposure to a company they may still want to own; their votes cannot bind the controller.
narrative_ontology:constraint_stakeholder(dual_class_legitimacy__minority_extraction, class_a_public_shareholders, payer,
    moderate, biographical, constrained, global).

% Aggregate large minority stakes through index and active funds. They cannot exit a name without tracking error against an index, vote against controller-favored proposals with predictable defeats, and rely on private engagement whose only sanction is public criticism. Aggregation gives them a voice but not a binding vote.
narrative_ontology:constraint_stakeholder(dual_class_legitimacy__minority_extraction, index_fund_minority_holders, payer,
    organized, biographical, constrained, global).

% Buy Class A shares at or after the IPO on terms set before they arrived: the dual-class charter, the controlled-company elections, and any sunset (or its absence) are already fixed. They can decline to subscribe, but they have no seat in the negotiation and no way to condition their capital on governance terms.
narrative_ontology:constraint_stakeholder(dual_class_legitimacy__minority_extraction, ipo_new_public_investors, excluded,
    moderate, biographical, constrained, global).

% Sits on a board that is exempt, as a controlled company, from majority-independent and independent-committee requirements. Directors administer the charter, review related-party transactions with conflicted majorities, and serve at the controller's pleasure; their independence is a matter of personal posture, not structural position.
narrative_ontology:constraint_stakeholder(dual_class_legitimacy__minority_extraction, controlled_company_board, agenda_setter,
    institutional, biographical, constrained, national).

% Administers listing standards that permit dual-class capital structures and grant controlled-company exemptions. It could require sunsets or independent-committee conditions but competes with rival venues for listings and has declined to impose them; investor petitions are heard and deferred.
narrative_ontology:constraint_stakeholder(dual_class_legitimacy__minority_extraction, listing_authority, agenda_setter,
    institutional, generational, constrained, national).

% Publish voting recommendations that shape minority votes. They can recommend against controller-preferred directors and say-on-pay proposals, but those votes are advisory or unwinnable; their influence runs through persuasion and public scoring, not through any binding authority.
narrative_ontology:constraint_stakeholder(dual_class_legitimacy__minority_extraction, proxy_advisory_firms, observer,
    organized, biographical, constrained, global).

% Enforces disclosure and can write securities rules. It has deliberated dual-class and control-premium questions and largely left them to exchanges and state law; its investor advisory committee presses for action while issuers and exchanges resist. It can change the disclosure regime without touching the structure.
narrative_ontology:constraint_stakeholder(dual_class_legitimacy__minority_extraction, securities_regulator, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(dual_class_legitimacy__minority_extraction, founder_controllers).
narrative_ontology:fixing_cost_class(dual_class_legitimacy__minority_extraction, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Pools dispersed public capital into firms that controllers can run on a long horizon without short-term displacement, on standardized listing and disclosure terms that let strangers price the shares they buy.
% TRANSFER_FUNCTION: Moves voting control, board seats, and agenda authority from dispersed capital providers to founder-controllers. Residual economic risk flows the opposite way: public holders absorb the downside of decisions they cannot authorize, while the control premium accrues to the controller.
% ABSENT_VOICES: Class A holders as a class have no seat where the charter is negotiated; minority-backed director nominees are structurally excluded; IPO purchasers arrive after the terms are fixed. They would object to permanent voting asymmetry, but no organized body can speak for them with binding force.
% DISAPPEARANCE_RATIONALE: If dual-class charters and controlled-company exemptions vanished overnight, control would become contestable within a proxy cycle: activists and acquirers could assemble votes, board turnover and takeover bids would rise, IPO and founder-compensation terms would reprice, and the venture-to-public transition would renegotiate around explicit sunsets. The market would rearrange around a one-share-one-vote default with negotiated deviations rather than a permanent controller carve-out.
% FOUNDING_PROBLEM: How to let founders of high-growth companies raise public capital without being displaced from a long-horizon strategy, while giving public investors standard terms to price concentrated control.
% FOUNDING_PROBLEM_CORROBORATION: Founder-controllers and their advisors attest that the problem is live. Outside the beneficiary set, proxy advisors, public pension funds, and the academic finance literature on dual-class valuation discounts attest that the justification is largely spent or that the remedy costs more than the problem it solves. Class A holders themselves corroborate nothing: they have no organized voice that could attest either way.
narrative_ontology:disappearance_verdict(dual_class_legitimacy__minority_extraction, world_rearranges).
narrative_ontology:founding_problem_status(dual_class_legitimacy__minority_extraction, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(dual_class_legitimacy__minority_extraction, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(dual_class_legitimacy__minority_extraction, 'none', 1).
narrative_ontology:epsilon_provenance(dual_class_legitimacy__minority_extraction, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(dual_class_legitimacy__minority_extraction_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(dual_class_legitimacy__minority_extraction, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(dual_class_legitimacy__minority_extraction_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is 0.62: a substantial share of governance value (board control, charter control, related-party approval) flows to a controller whose capital contribution is a small fraction of the total risk capital. Suppression is 0.55 rather than higher: there is no coercion in the classic sense, but voice is suppressed structurally through super-voting shares, controlled-company exemptions, and charter provisions that make change require controller consent. Theater is 0.44 and rising: independent directors, advisory say-on-pay votes, and independent-committee process on related-party transactions supply the form of minority protection while the controller retains the substance. Accessibility collapse is 0.45: alternatives exist (sell, engage, litigate) but each is partial. Resistance is 0.42: proxy advisors, pension funds, and litigation mount real opposition, but they cannot bind. All three tracked metrics share one seven-point grid so no metric is sampled on a different time basis.
 *
 * PERSPECTIVAL GAP:
 *   From the founder_controllers' seat the arrangement is the deliberate price of long-horizon mission execution and is legitimately earned by creating the enterprise; from the Class A seat the same structure is a transfer of voice to a party bearing less risk. The engine computes the seat divergence from the structural data; this story does not adjudicate it. The board seat is genuinely dual-positioned: it administers the structure while serving at the controller's pleasure.
 *
 * DIRECTIONALITY LOGIC:
 *   founder_controllers are the declared beneficiaries: they collect governance value and the control premium at low capital cost, and their exit options are arbitrage-grade (they can sell while retaining control). Class A holders and index funds are the declared victims and payers: they bear the risk and are constrained to exit without voice. Because derivation runs per power atom and both institutional agenda setters and institutional payers exist here, no directionality override is authored: an override on 'institutional' would apply to seats on both sides and would be wrong for one of them.
 *
 * MANDATROPHY ANALYSIS:
 *   The tangled_rope claim is doing real work: the arrangement has a live coordination function (capital formation without displacement pressure) and asymmetric extraction (governance value to the controller) through the same structure. If the coordination function were shown to have atrophied (the founder departed but control passed to heirs, no sunset, exemptions retained), the structure would drift toward a snare or a piton, and the engine's temporal and theater measures are the instruments for detecting that. Reading it as pure rope would mislabel the extraction; reading it as pure snare would erase the genuine coordination problem the structure solves at IPO.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_contest_location,
    'Where is the disagreement among the readings located: on the legitimacy of control concentration itself, on whether disclosure cures it, or on whether it produces good strategy?',
    'Compare the structural deltas of the three readings on the same referent; if founder_stewardship and disclosure_consent agree that concentration is permissible and differ only in justification, the contest is normative rather than structural.',
    'If the contest is purely normative, the extraction measured here is contested as a conclusion but not as a fact; if it is structural, the sibling readings should compute materially different seat classifications.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_contest_location, conceptual, 'Locates the kernel contest for this reading.').

omega_variable(
    control_premium_vs_stewardship_benefit,
    'Does the dual-class valuation discount measure extraction, or is it offset by founder-specific returns that accrue to all holders?',
    'Long-run matched event studies of dual-class versus single-class firms, plus natural experiments from voluntary sunsets and index-inclusion rule changes.',
    'A discount driven by agency costs supports the extraction reading and raises epsilon; evidence that dual-class firms outperform under founder tenure would lower epsilon and support founder_stewardship.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(control_premium_vs_stewardship_benefit, empirical, 'Whether the control premium is a transfer or a priced benefit.').

omega_variable(
    exit_quality_under_index_membership,
    'Is market exit a genuine alternative for Class A holders, or does index membership make exit self-defeating?',
    'Measure tracking constraints, tax friction, and the share of minority holdings held by index vehicles that cannot exit a constituent.',
    'If exit is nominal, the target seats sit closer to the trapped end and effective extraction rises; if exit is real, directionality moves toward symmetric.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(exit_quality_under_index_membership, empirical, 'Whether selling shares is a real exit.').

omega_variable(
    exemption_versus_vote_extraction,
    'How much of the measured extraction comes from the super-voting shares themselves versus the controlled-company exemptions?',
    'Compare controlled companies that keep majority-independent boards and committees against those that take the full exemption, holding voting structure constant.',
    'If the exemption carries most of the extraction, the fix is regulatory and cheap relative to charter amendment; if the votes carry it, only controller consent can change the structure.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(exemption_versus_vote_extraction, empirical, 'Which mechanism carries the extraction.').

omega_variable(
    sunset_efficacy,
    'Do sunset provisions convert dual-class structures into proportional governance, or do controllers renegotiate around them?',
    'Track post-sunset recapitalizations and control transfers at companies whose charters included time- or ownership-based sunsets.',
    'If sunsets reliably convert, the transitory characterization of founder control becomes defensible and the extraction is bounded; if they are renegotiated, the tangled_rope reading holds and may degrade toward snare.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(sunset_efficacy, empirical, 'Whether sunsets actually transfer control.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(dual_class_legitimacy__minority_extraction, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(dual_tr_t0, dual_class_legitimacy__minority_extraction, theater_ratio, 0, 0.18).
narrative_ontology:measurement(dual_tr_t5, dual_class_legitimacy__minority_extraction, theater_ratio, 5, 0.22).
narrative_ontology:measurement(dual_tr_t10, dual_class_legitimacy__minority_extraction, theater_ratio, 10, 0.26).
narrative_ontology:measurement(dual_tr_t15, dual_class_legitimacy__minority_extraction, theater_ratio, 15, 0.31).
narrative_ontology:measurement(dual_tr_t20, dual_class_legitimacy__minority_extraction, theater_ratio, 20, 0.35).
narrative_ontology:measurement(dual_tr_t25, dual_class_legitimacy__minority_extraction, theater_ratio, 25, 0.4).
narrative_ontology:measurement(dual_tr_t30, dual_class_legitimacy__minority_extraction, theater_ratio, 30, 0.44).

% Extraction over time
narrative_ontology:measurement(dual_be_t0, dual_class_legitimacy__minority_extraction, base_extractiveness, 0, 0.42).
narrative_ontology:measurement(dual_be_t5, dual_class_legitimacy__minority_extraction, base_extractiveness, 5, 0.46).
narrative_ontology:measurement(dual_be_t10, dual_class_legitimacy__minority_extraction, base_extractiveness, 10, 0.5).
narrative_ontology:measurement(dual_be_t15, dual_class_legitimacy__minority_extraction, base_extractiveness, 15, 0.54).
narrative_ontology:measurement(dual_be_t20, dual_class_legitimacy__minority_extraction, base_extractiveness, 20, 0.57).
narrative_ontology:measurement(dual_be_t25, dual_class_legitimacy__minority_extraction, base_extractiveness, 25, 0.6).
narrative_ontology:measurement(dual_be_t30, dual_class_legitimacy__minority_extraction, base_extractiveness, 30, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(dual_su_t0, dual_class_legitimacy__minority_extraction, suppression_requirement, 0, 0.33).
narrative_ontology:measurement(dual_su_t5, dual_class_legitimacy__minority_extraction, suppression_requirement, 5, 0.36).
narrative_ontology:measurement(dual_su_t10, dual_class_legitimacy__minority_extraction, suppression_requirement, 10, 0.4).
narrative_ontology:measurement(dual_su_t15, dual_class_legitimacy__minority_extraction, suppression_requirement, 15, 0.44).
narrative_ontology:measurement(dual_su_t20, dual_class_legitimacy__minority_extraction, suppression_requirement, 20, 0.48).
narrative_ontology:measurement(dual_su_t25, dual_class_legitimacy__minority_extraction, suppression_requirement, 25, 0.52).
narrative_ontology:measurement(dual_su_t30, dual_class_legitimacy__minority_extraction, suppression_requirement, 30, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(dual_class_legitimacy__minority_extraction, resource_allocation).
narrative_ontology:affects_constraint(dual_class_legitimacy__minority_extraction, dual_class_legitimacy__founder_stewardship).
narrative_ontology:affects_constraint(dual_class_legitimacy__minority_extraction, dual_class_legitimacy__disclosure_consent).

% DUAL FORMULATION NOTE:
% The dual_class_legitimacy kernel decomposes into three readings that share the referent (the standing dual-class/controlled-company arrangement) but differ in epsilon and beneficiary structure: founder_stewardship reads it as coordination (low extraction, benefit across all holders), disclosure_consent reads it as a consent regime (moderate extraction, cured by disclosure), minority_extraction reads it as asymmetric extraction (higher extraction, controller beneficiaries, Class A victims). The stories are linked, not merged: each carries its own epsilon per the epsilon-invariance principle.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

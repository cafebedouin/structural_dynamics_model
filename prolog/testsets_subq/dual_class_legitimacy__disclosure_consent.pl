% ============================================================================
% CONSTRAINT STORY: dual_class_legitimacy__disclosure_consent
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_dual_class_legitimacy__disclosure_consent, []).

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
    narrative_ontology:suppression_profile/2,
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
 *   constraint_id: dual_class_legitimacy__disclosure_consent
 *   human_readable: Dual-Class Share Structure Legitimated by Securities Act Disclosure and Informed Consent
 *   domain: corporate_governance/securities_law/organizational_economics
 *
 * SUMMARY:
 *   A company sells Class A shares to the public while founders and insiders
 *   hold Class B shares carrying multiple votes each, so a small equity stake
 *   controls a majority of votes; the charter, the board, and the agenda
 *   follow the supervoting bloc. This constraint is the disclosure_consent
 *   reading of dual-class governance: legitimacy rests on informed consent
 *   under the Securities Act disclosure regime, not on control parity. The
 *   registration statement discloses the share-class structure, the control
 *   consequences, and the risk factors; investors choose at a price; and the
 *   governance disparity is treated as a contractual term rather than a
 *   defect. The claim/metric gap is deliberate: the reading claims rope
 *   (contractual choice among informed parties, alternatives intact), while
 *   the authored metrics record moderate extraction, a rising performative
 *   component, and the resistance the structure actually meets. The engine
 *   measures that divergence; the authored claim does not adjudicate it.
 *
 * KEY AGENTS:
 *   - founder_class_b_holders: Primary beneficiary and agenda setter (powerful/constrained) - majority voting power on a minority of equity
 *   - public_class_a_institutional_holders: Primary cost bearer (organized/constrained) - majority of capital, minority of votes
 *   - retail_class_a_holders: Secondary cost bearer (powerless/mobile) - pays the governance price but exits cheaply
 *   - board_of_directors: Agenda administrator (institutional/constrained) - elected by the supervoting bloc
 *   - index_providers: External agenda setter (organized/mobile) - controls passive access
 *   - proxy_advisory_firms: Analytical observer (organized/analytical)
 *   - securities_and_exchange_commission: Regulatory observer (institutional/analytical)
 *   - nonequity_employees: Excluded voice (powerless/constrained)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(dual_class_legitimacy__disclosure_consent, 0.32).
domain_priors:suppression_score(dual_class_legitimacy__disclosure_consent, 0.22).
domain_priors:theater_ratio(dual_class_legitimacy__disclosure_consent, 0.38).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(dual_class_legitimacy__disclosure_consent, extractiveness, 0.32).
narrative_ontology:constraint_metric(dual_class_legitimacy__disclosure_consent, suppression_requirement, 0.22).
narrative_ontology:constraint_metric(dual_class_legitimacy__disclosure_consent, theater_ratio, 0.38).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(dual_class_legitimacy__disclosure_consent, accessibility_collapse, 0.3).
narrative_ontology:constraint_metric(dual_class_legitimacy__disclosure_consent, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(dual_class_legitimacy__disclosure_consent, rope).
narrative_ontology:human_readable(dual_class_legitimacy__disclosure_consent, "Dual-Class Share Structure Legitimated by Securities Act Disclosure and Informed Consent").
narrative_ontology:topic_domain(dual_class_legitimacy__disclosure_consent, "corporate_governance/securities_law/organizational_economics").

domain_priors:requires_active_enforcement(dual_class_legitimacy__disclosure_consent).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(dual_class_legitimacy__disclosure_consent, '609bc0cb-57cb-4083-9667-352175b60172').
narrative_ontology:cs_kernel_codification('609bc0cb-57cb-4083-9667-352175b60172', formalized).
narrative_ontology:cs_authority_grounding('609bc0cb-57cb-4083-9667-352175b60172', practice).
narrative_ontology:cs_interpretation_layer_present('609bc0cb-57cb-4083-9667-352175b60172').
narrative_ontology:cs_reading_relation('609bc0cb-57cb-4083-9667-352175b60172', dual_class_legitimacy__founder_stewardship, influences).
narrative_ontology:cs_reading_relation('609bc0cb-57cb-4083-9667-352175b60172', dual_class_legitimacy__minority_extraction, coexists_with).
narrative_ontology:cs_axiom('609bc0cb-57cb-4083-9667-352175b60172', foundational, informed_consent_legitimates_governance_terms).
narrative_ontology:cs_axiom_status(informed_consent_legitimates_governance_terms, holdable).
narrative_ontology:cs_axiom_grounding('609bc0cb-57cb-4083-9667-352175b60172', informed_consent_legitimates_governance_terms, deontological).
narrative_ontology:cs_axiom('609bc0cb-57cb-4083-9667-352175b60172', foundational, disclosed_control_disparity_is_priced_at_offering).
narrative_ontology:cs_axiom_status(disclosed_control_disparity_is_priced_at_offering, holdable).
narrative_ontology:cs_axiom_grounding('609bc0cb-57cb-4083-9667-352175b60172', disclosed_control_disparity_is_priced_at_offering, empirically_contingent).
narrative_ontology:cs_reference_frame('609bc0cb-57cb-4083-9667-352175b60172', informed_consent_disclosure_framework).
narrative_ontology:cs_drift_state('609bc0cb-57cb-4083-9667-352175b60172', contemporary_index_exclusion_era, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('609bc0cb-57cb-4083-9667-352175b60172', '').
narrative_ontology:cs_kernel_id(dual_class_legitimacy__disclosure_consent, dual_class_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(dual_class_legitimacy__disclosure_consent, founder_class_b_holders).
narrative_ontology:constraint_victim(dual_class_legitimacy__disclosure_consent, public_class_a_institutional_holders).
narrative_ontology:constraint_victim(dual_class_legitimacy__disclosure_consent, retail_class_a_holders).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(dual_class_legitimacy__disclosure_consent, retail_class_a_holders).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hold supervoting shares that carry a majority of votes while representing a minority of the equity. They set the board, control charter amendments, and shape the agenda, and they defend the structure as the condition of long-horizon strategy. Selling converts their shares and forfeits control, so their position is maintained by staying rather than by bargaining.
narrative_ontology:constraint_stakeholder(dual_class_legitimacy__disclosure_consent, founder_class_b_holders, agenda_setter,
    powerful, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(dual_class_legitimacy__disclosure_consent, founder_class_b_holders, beneficiary).

% Mutual funds, pension funds, and index managers hold the economic majority of the equity but can elect few or no directors against the supervoting bloc. They vote on proposals, engage privately, and are often bound by index or mandate rules to hold the stock; exit means selling at a price set by the structure they object to.
narrative_ontology:constraint_stakeholder(dual_class_legitimacy__disclosure_consent, public_class_a_institutional_holders, payer,
    organized, generational, constrained, global).

% Buy small positions at market prices, often without reading the governance terms. They receive liquidity and the economic return of the company and lose any practical influence over it. Exit is cheap and individual, so dissatisfaction shows up as selling rather than voice.
narrative_ontology:constraint_stakeholder(dual_class_legitimacy__disclosure_consent, retail_class_a_holders, payer,
    powerless, biographical, mobile, national).
narrative_ontology:stakeholder_secondary_role(dual_class_legitimacy__disclosure_consent, retail_class_a_holders, beneficiary).

% Elected effectively by the supervoting bloc, the board nominates its successors and administers the charter. Independent directors perform a monitoring function that the share structure limits in practice; an individual director can resign, but the board as a seat cannot alter the structure without the controlling holders' consent.
narrative_ontology:constraint_stakeholder(dual_class_legitimacy__disclosure_consent, board_of_directors, agenda_setter,
    institutional, generational, constrained, global).

% Decide whether dual-class companies enter or leave flagship indices, which determines whether passive money can buy them at all. They neither collect from the structure nor are bound by it; their eligibility rules are one of the few levers outside the charter that changes its economic environment.
narrative_ontology:constraint_stakeholder(dual_class_legitimacy__disclosure_consent, index_providers, agenda_setter,
    organized, generational, mobile, global).

% Issue voting recommendations on director elections and shareholder proposals. They hold no shares and collect nothing from the structure; their influence depends on institutional clients following their advice, which issuers contest as formulaic.
narrative_ontology:constraint_stakeholder(dual_class_legitimacy__disclosure_consent, proxy_advisory_firms, observer,
    organized, generational, analytical, global).

% Administers the disclosure regime and reviews registration statements, but does not mandate control parity; a parity rule it once issued was struck down by a federal court as beyond its authority. It can take testimony, hold roundtables, and change disclosure requirements without touching the governance structure itself.
narrative_ontology:constraint_stakeholder(dual_class_legitimacy__disclosure_consent, securities_and_exchange_commission, observer,
    institutional, generational, analytical, national).

% Bear the consequences of concentrated control decisions over strategy, staffing, and culture, but hold no vote and are no party to the disclosure bargain. Leaving means changing jobs, not changing the structure.
narrative_ontology:constraint_stakeholder(dual_class_legitimacy__disclosure_consent, nonequity_employees, excluded,
    powerless, biographical, constrained, local).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(dual_class_legitimacy__disclosure_consent, founder_class_b_holders).
narrative_ontology:fixing_cost_class(dual_class_legitimacy__disclosure_consent, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Allocates decision rights between dispersed capital and firm-specific human capital, standardizes share classes, and gives the governance bundle a disclosed price at the offering so issuers and investors can contract over it.
% TRANSFER_FUNCTION: Moves voting control, and the option value of control, from Class A capital providers to Class B holders at and after the offering, while moving capital from public investors to the company and economic returns from the company to all shareholders.
% ABSENT_VOICES: Class B heirs who will inherit control without having founded anything, employees who bear concentrated-control decisions without a vote, and secondary-market buyers who inherit the governance terms without participating in the offering bargain are not in the conversation. The SEC speaks to disclosure standards but not to control parity.
% DISAPPEARANCE_RATIONALE: If the dual-class structure vanished overnight, supervoting blocs at family firms, media companies, and founder-led technology firms would lose majority control; proxy contests and takeover pressure would increase; index-exclusion rules and proxy-advisor policies would lose their object; and the pricing of governance at the offering would be renegotiated. Dependence is real, so the world rearranges rather than staying the same.
% FOUNDING_PROBLEM: Public issuers needed to raise dispersed capital while founders and controlling families needed protection from removal by short-horizon market pressure during and after the transition to public ownership; the disclosure regime was extended to these structures so buyers could evaluate them.
% FOUNDING_PROBLEM_CORROBORATION: Founders and issuers attest the short-termism problem from inside the benefiting set. Outside it, corroboration is mixed at best: academic finance has tested whether dual-class founder control helps or hurts value with results pointing both ways, proxy advisors and index providers treat the control benefit as unproven, and the SEC's roundtable record shows no consensus that perpetual control solves the problem it was invoked for. No independent party attests that the structure, as opposed to disclosure of it, is necessary.
narrative_ontology:disappearance_verdict(dual_class_legitimacy__disclosure_consent, world_rearranges).
narrative_ontology:founding_problem_status(dual_class_legitimacy__disclosure_consent, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(dual_class_legitimacy__disclosure_consent, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(dual_class_legitimacy__disclosure_consent, 'none', 1).
narrative_ontology:epsilon_provenance(dual_class_legitimacy__disclosure_consent, 0.32, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(dual_class_legitimacy__disclosure_consent_tests).
:- end_tests(dual_class_legitimacy__disclosure_consent_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The metrics describe the structure's actual operation, not the reading's normative hope. Extractiveness is moderate (0.32): control disproportionate to capital is transferred to Class B holders, but the transfer is disclosed, contestably priced, and bounded by fiduciary duties. Suppression is low (0.22) and is a raw structural property here, not scaled by the reading's interpretation: no one is coerced into buying Class A shares, secondary-market exit exists, and the charter is enforced as a contract. Theater is moderate and rising to 0.38: proxy statements, risk-factor boilerplate, independent-director process, and investor-engagement calls present a monitoring apparatus that rarely changes the structure. Accessibility collapse is moderate (0.30): alternatives to holding exist (single-class issuers, index exclusion, litigation, proposals), but the alternative of amending the charter is nearly closed. Resistance is 0.45: advisory firms recommend against, index providers exclude, and Class A majorities have supported sunset proposals at some issuers. The series run on one shared grid (0, 6, 12, 18, 24, 30) so no metric is silently backfilled; suppression is left to its scalar because this story does not track enforcement-capacity change.
 *
 * PERSPECTIVAL GAP:
 *   The same structure computes differently by seat. From the founder seat it is a commitment device: mission continuity is protected and the founders' own capital and reputation are exposed. From the institutional Class A seat it is a governance tax with no remedy: they hold the economic majority, can elect few directors, and are constrained by index mandates from simply leaving. From the retail seat it is nearly invisible: cheap individual exit makes voice unnecessary, so their experience is closer to symmetric than the institutions' despite identical formal rights. Two agents at the same nominal power level, asset managers and advisory firms, experience the constraint oppositely: the advisers have influence without capital, the index providers have capital-shaping rules without exposure, and the asset managers have capital without influence. The board sits inside the structure it nominally monitors, and employees are absent from the conversation entirely.
 *
 * DIRECTIONALITY LOGIC:
 *   The beneficiary is the founder Class B seat: it collects control over the board, charter, and agenda disproportionate to its capital, and its exit is constrained because selling converts shares and forfeits control, which places d near the beneficiary end. The cost-bearing seats are the two Class A holders, and in stakeholders they carry the payer role: the institutional seat is constrained by index and mandate rules, so its d is nearer the full-target end, while the retail seat is mobile, so its d is moderated by cheap exit. This reading would add that Class A holders are also beneficiaries of a fair bargain, but the structural authorization records only the cost-bearing; the pricing question is left to the price_of_control_disparity omega rather than asserted. No directionality overrides are declared because beneficiary/victim declarations plus exit options already differentiate the seats.
 *
 * MANDATROPHY ANALYSIS:
 *   The disclosure mandate was to make securities offerings honest so buyers could price what they bought. Whether that mandate has outlived its function for governance terms is exactly what the kernel contests, so the story declares no resolution. Classification matters because it prevents two symmetric errors: treating the structure as pure coordination because disclosure exists, and treating it as pure extraction because control is unequal. The authored data keep both in view: a real coordination function (standardized classes, disclosure, liquidity), a real asymmetric transfer (control beyond capital), and a suppression question the metrics answer mildly (exit available, no coercion). A pure-extraction account must therefore rest on defective or uncompensated consent, not on coercion, and that is what the omegas test.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Which premise settles the legitimacy of dual-class control: informed consent through disclosure, or governance proportional to capital and risk?',
    'Legal-doctrinal analysis of whether shareholder governance terms are waivable contract terms (the default-plus-charter model) or inalienable entitlements, combined with evidence on whether investors can and do price the terms.',
    'If control parity is held inalienable, this reading collapses into a proportionality reading; if governance terms are held contractible, the contest shifts to whether consent was defective or uncompensated rather than to disparity itself.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'This constraint is the disclosure_consent reading of kernel dual_class_legitimacy; the disagreement is located at consent-versus-parity as the legitimacy source.').

omega_variable(
    price_of_control_disparity,
    'Is the governance disparity actually priced into Class A shares at and after the offering, as the consent reading asserts?',
    'Event studies around dual-class unification and recapitalization; comparison of dual-class offering prices with matched single-class offerings; measurement of index-exclusion price effects.',
    'If the disparity is not priced, consent is informed but uncompensated, which strengthens the extraction account; if it is priced, the bargain is real even though control is unequal.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(price_of_control_disparity, empirical, 'Whether informed consent is also compensated consent.').

omega_variable(
    consent_comprehension,
    'Does reading an S-1 risk factor constitute informed consent when retail buyers do not comprehend the governance terms and institutional buyers set the offering price?',
    'Investor comprehension studies, survey evidence on knowledge of share-class terms, and analysis of which buyers actually set the offering price.',
    'If comprehension is low for retail holders, disclosure is formal rather than substantive for that seat and the consent claim holds only for price-setting institutions.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(consent_comprehension, empirical, 'Whether disclosure produces comprehension or only its documentation.').

omega_variable(
    sunset_resolution,
    'Would mandatory time-based or ownership-threshold sunsets satisfy the proportionality objection without requiring control parity?',
    'Comparative policy evidence from issuers and exchanges with sunset provisions, and observed behavior of dual-class firms whose sunsets triggered.',
    'If sunsets resolve the contest, the structure may be transitional support rather than a permanent arrangement; if not, the contest between consent and parity remains.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(sunset_resolution, preference, 'Whether sunsets are the structural middle path.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(dual_class_legitimacy__disclosure_consent, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(dual_tr_t0, dual_class_legitimacy__disclosure_consent, theater_ratio, 0, 0.14).
narrative_ontology:measurement(dual_tr_t6, dual_class_legitimacy__disclosure_consent, theater_ratio, 6, 0.19).
narrative_ontology:measurement(dual_tr_t12, dual_class_legitimacy__disclosure_consent, theater_ratio, 12, 0.24).
narrative_ontology:measurement(dual_tr_t18, dual_class_legitimacy__disclosure_consent, theater_ratio, 18, 0.29).
narrative_ontology:measurement(dual_tr_t24, dual_class_legitimacy__disclosure_consent, theater_ratio, 24, 0.34).
narrative_ontology:measurement(dual_tr_t30, dual_class_legitimacy__disclosure_consent, theater_ratio, 30, 0.38).

% Extraction over time
narrative_ontology:measurement(dual_be_t0, dual_class_legitimacy__disclosure_consent, base_extractiveness, 0, 0.18).
narrative_ontology:measurement(dual_be_t6, dual_class_legitimacy__disclosure_consent, base_extractiveness, 6, 0.21).
narrative_ontology:measurement(dual_be_t12, dual_class_legitimacy__disclosure_consent, base_extractiveness, 12, 0.24).
narrative_ontology:measurement(dual_be_t18, dual_class_legitimacy__disclosure_consent, base_extractiveness, 18, 0.27).
narrative_ontology:measurement(dual_be_t24, dual_class_legitimacy__disclosure_consent, base_extractiveness, 24, 0.3).
narrative_ontology:measurement(dual_be_t30, dual_class_legitimacy__disclosure_consent, base_extractiveness, 30, 0.32).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(dual_class_legitimacy__disclosure_consent, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(dual_class_legitimacy__disclosure_consent, resource_allocation).
narrative_ontology:affects_constraint(dual_class_legitimacy__disclosure_consent, dual_class_legitimacy__founder_stewardship).
narrative_ontology:affects_constraint(dual_class_legitimacy__disclosure_consent, dual_class_legitimacy__minority_extraction).

% DUAL FORMULATION NOTE:
% This story is one of a constraint family generated from the kernel dual_class_legitimacy. Each reading is authored as a separate epsilon-invariant constraint (one reading, one epsilon) and linked here so contamination and comparison analyses can traverse the family; the readings differ in beneficiaries, victims, and claimed type, not in the underlying charter structure.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

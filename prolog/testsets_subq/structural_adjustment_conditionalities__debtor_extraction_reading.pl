% ============================================================================
% CONSTRAINT STORY: structural_adjustment_conditionalities__debtor_extraction_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_structural_adjustment_conditionalities__debtor_extraction_reading, []).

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
 *   constraint_id: structural_adjustment_conditionalities__debtor_extraction_reading
 *   human_readable: Structural Adjustment Conditionality Regime (Debtor-Extraction Reading)
 *   domain: international_political_economy/development_finance
 *
 * SUMMARY:
 *   The International Monetary Fund and creditor governments disburse
 *   balance-of-payments support only against prior actions: subsidy removal,
 *   tariff liberalization, public-sector retrenchment, privatization,
 *   labor-market flexibilization, and central-bank independence. This story
 *   is the debtor-extraction reading of that arrangement. It holds that the
 *   package transfers public capacity away from debtor populations and toward
 *   debt service, that the 'country ownership' and poverty-reduction
 *   apparatus is a participatory layer that does not bind the enforceable
 *   conditions, and that the arrangement persists because the alternative to
 *   compliance is loss of external finance. It is one reading of the kernel
 *   structural_adjustment_conditionalities; the creditor-coordination and
 *   hybrid-selectivity readings describe the same package as
 *   fiscal-sustainability coordination or as selectively applied discipline.
 *   Following the epsilon-invariance principle, the readings are separate
 *   constraints: the same observable package yields a different epsilon when
 *   evaluated as a transfer than when evaluated as coordination, so each gets
 *   its own beneficiary/victim structure and its own story rather than one
 *   story with a measurement parameter.
 *
 * KEY AGENTS:
 *   - imf_and_official_creditors: agenda setter (institutional/arbitrage) - writes, reviews, and enforces the prior actions
 *   - transnational_creditor_banks: beneficiary (organized/mobile) - holds the claims repaid out of the adjusted budget
 *   - debtor_finance_ministry: agenda setter (institutional/constrained) - signs the letter of intent and implements the cuts
 *   - debtor_populations: payer (powerless/trapped) - lose subsidies, services, and public employment
 *   - public_sector_workers: payer (moderate/constrained) - bear wage-bill compression and privatization
 *   - civil_society_organizations: excluded (organized/constrained) - would object but are outside the negotiation
 *   - un_independent_experts: analytical observer (analytical/analytical) - document effects without a stake in the gains
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(structural_adjustment_conditionalities__debtor_extraction_reading, 0.82).
domain_priors:suppression_score(structural_adjustment_conditionalities__debtor_extraction_reading, 0.78).
domain_priors:theater_ratio(structural_adjustment_conditionalities__debtor_extraction_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(structural_adjustment_conditionalities__debtor_extraction_reading, extractiveness, 0.82).
narrative_ontology:constraint_metric(structural_adjustment_conditionalities__debtor_extraction_reading, suppression_requirement, 0.78).
narrative_ontology:constraint_metric(structural_adjustment_conditionalities__debtor_extraction_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(structural_adjustment_conditionalities__debtor_extraction_reading, accessibility_collapse, 0.75).
narrative_ontology:constraint_metric(structural_adjustment_conditionalities__debtor_extraction_reading, resistance, 0.65).

% --- Constraint claim ---
narrative_ontology:constraint_claim(structural_adjustment_conditionalities__debtor_extraction_reading, snare).
narrative_ontology:human_readable(structural_adjustment_conditionalities__debtor_extraction_reading, "Structural Adjustment Conditionality Regime (Debtor-Extraction Reading)").
narrative_ontology:topic_domain(structural_adjustment_conditionalities__debtor_extraction_reading, "international_political_economy/development_finance").

domain_priors:requires_active_enforcement(structural_adjustment_conditionalities__debtor_extraction_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(structural_adjustment_conditionalities__debtor_extraction_reading, '5412f79f-16fa-4490-8238-f978b4d44874').
narrative_ontology:cs_kernel_codification('5412f79f-16fa-4490-8238-f978b4d44874', formalized).
narrative_ontology:cs_authority_grounding('5412f79f-16fa-4490-8238-f978b4d44874', extraction).
narrative_ontology:cs_interpretation_layer_present('5412f79f-16fa-4490-8238-f978b4d44874').
narrative_ontology:cs_reading_relation('5412f79f-16fa-4490-8238-f978b4d44874', structural_adjustment_conditionalities__creditor_coordination_reading, coexists_with).
narrative_ontology:cs_reading_relation('5412f79f-16fa-4490-8238-f978b4d44874', structural_adjustment_conditionalities__hybrid_selectivity_reading, influences).
narrative_ontology:cs_axiom('5412f79f-16fa-4490-8238-f978b4d44874', foundational, conditionality_transfers_public_capacity_to_creditor_repayment).
narrative_ontology:cs_axiom_status(conditionality_transfers_public_capacity_to_creditor_repayment, holdable).
narrative_ontology:cs_axiom_grounding('5412f79f-16fa-4490-8238-f978b4d44874', conditionality_transfers_public_capacity_to_creditor_repayment, empirically_contingent).
narrative_ontology:cs_axiom('5412f79f-16fa-4490-8238-f978b4d44874', foundational, policy_conditionality_overrides_debtor_democratic_choice).
narrative_ontology:cs_axiom_status(policy_conditionality_overrides_debtor_democratic_choice, holdable).
narrative_ontology:cs_axiom_grounding('5412f79f-16fa-4490-8238-f978b4d44874', policy_conditionality_overrides_debtor_democratic_choice, deontological).
narrative_ontology:cs_reference_frame('5412f79f-16fa-4490-8238-f978b4d44874', debtor_sovereign_policy_space).
narrative_ontology:cs_drift_state('5412f79f-16fa-4490-8238-f978b4d44874', contemporary_debt_distress_era, gap(practice_drift, severe, false)).
narrative_ontology:cs_created_at('5412f79f-16fa-4490-8238-f978b4d44874', '').
narrative_ontology:cs_kernel_id(structural_adjustment_conditionalities__debtor_extraction_reading, structural_adjustment_conditionalities).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(structural_adjustment_conditionalities__debtor_extraction_reading, transnational_creditor_banks).
narrative_ontology:constraint_victim(structural_adjustment_conditionalities__debtor_extraction_reading, debtor_populations).
narrative_ontology:constraint_victim(structural_adjustment_conditionalities__debtor_extraction_reading, public_sector_workers).
narrative_ontology:constraint_vindicates(structural_adjustment_conditionalities__debtor_extraction_reading, debt_service_priority_over_social_provision).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Drafts the prior actions, reviews compliance, and releases tranches. Chooses which policies are non-negotiable and which are 'country-owned', and can waive a condition when creditor exposure requires it. Faces no external enforcement itself: it can suspend a program or move to another borrower.
narrative_ontology:constraint_stakeholder(structural_adjustment_conditionalities__debtor_extraction_reading, imf_and_official_creditors, agenda_setter,
    institutional, generational, arbitrage, global).

% Hold sovereign claims whose repayment depends on the debtor budget being opened to debt service and on continued official balance-of-payments support. They do not administer the program; they price the debt and can sell the position at will, while the debtor cannot exit the adjustment.
narrative_ontology:constraint_stakeholder(structural_adjustment_conditionalities__debtor_extraction_reading, transnational_creditor_banks, beneficiary,
    organized, biographical, mobile, global).

% Signs the letter of intent and implements the prior actions: cuts subsidies, sets the wage ceiling, drafts the privatization schedule. Bears the political cost of the measures and the cost of non-compliance, and treats default or loss of market access as worse than compliance.
narrative_ontology:constraint_stakeholder(structural_adjustment_conditionalities__debtor_extraction_reading, debtor_finance_ministry, agenda_setter,
    institutional, biographical, constrained, national).

% Lose consumption subsidies, clinic and school funding, and public employment as the budget is reallocated to debt service and to the program targets. They did not negotiate the terms and cannot exit the country's fiscal position; their voice enters through elections that are themselves constrained by the same external financing pressure.
narrative_ontology:constraint_stakeholder(structural_adjustment_conditionalities__debtor_extraction_reading, debtor_populations, payer,
    powerless, biographical, trapped, national).

% Bear wage-bill compression, hiring freezes, and the transfer of their workplaces through privatization. They can organize, strike, or migrate, but each exit carries real costs and none alters the prior actions.
narrative_ontology:constraint_stakeholder(structural_adjustment_conditionalities__debtor_extraction_reading, public_sector_workers, payer,
    moderate, biographical, constrained, national).

% Would contest the distributional content of the program in the negotiation, but are consulted only after the macroeconomic framework is fixed. Their participation is solicited in participatory documents while the enforceable conditions remain outside their reach.
narrative_ontology:constraint_stakeholder(structural_adjustment_conditionalities__debtor_extraction_reading, civil_society_organizations, excluded,
    organized, biographical, constrained, national).

% Document the human-rights and debt-sustainability effects of conditionality from outside any seat in the negotiation. They hold no enforcement power and no share of the gains; their findings enter the record through reports and treaty-body reviews.
narrative_ontology:constraint_stakeholder(structural_adjustment_conditionalities__debtor_extraction_reading, un_independent_experts, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(structural_adjustment_conditionalities__debtor_extraction_reading, transnational_creditor_banks).
narrative_ontology:fixing_cost_class(structural_adjustment_conditionalities__debtor_extraction_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Coordinates claims on a distressed sovereign across many creditors: a standardized policy package gives dispersed lenders a common, auditable basis for disbursement decisions, reduces holdout risk, and produces a single fiscal framework that official and private creditors can price.
% TRANSFER_FUNCTION: Moves public expenditure capacity, tariff protection, labor protections, and public assets from debtor populations and public-sector workers toward debt-service payments and creditor balance sheets; converts negotiated political concessions into tranche releases.
% ABSENT_VOICES: Debtor populations, public-sector workers, and civil-society organizations would object to the distributional content of the prior actions, but they are outside the negotiating room. Their objections reach the process only through post-hoc participatory documents, elections constrained by the same financing pressure, and protests that do not alter the conditions.
% DISAPPEARANCE_RATIONALE: If the conditionality regime vanished overnight, debtor budgets would no longer be opened to debt service on the current schedule: creditors would face restructurings and losses, debtor governments would regain policy space while losing external finance at the current price, and the domestic distributional conflict would shift to the national arena. The creditor banks, the finance ministry, and the populations all have arrangements that depend on the constraint's existence.
% FOUNDING_PROBLEM: Sovereign external imbalance and default risk: a debtor cannot repay in the face of a balance-of-payments crisis, and dispersed creditors lack a mechanism to enforce adjustment or collective repayment.
% FOUNDING_PROBLEM_CORROBORATION: The IMF and creditor governments attest the solvency problem is live and cite continuing default risk; UN independent experts, debt-justice researchers, and domestic civil-society organizations attest that the arrangement now functions as creditor repayment and that the adjustment burden has shifted onto populations. Debtor-population representatives attest nothing from inside the negotiation because they are not seated in it.
narrative_ontology:disappearance_verdict(structural_adjustment_conditionalities__debtor_extraction_reading, world_rearranges).
narrative_ontology:founding_problem_status(structural_adjustment_conditionalities__debtor_extraction_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(structural_adjustment_conditionalities__debtor_extraction_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(structural_adjustment_conditionalities__debtor_extraction_reading, 'none', 1).
narrative_ontology:epsilon_provenance(structural_adjustment_conditionalities__debtor_extraction_reading, 0.82, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(structural_adjustment_conditionalities__debtor_extraction_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(structural_adjustment_conditionalities__debtor_extraction_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(structural_adjustment_conditionalities__debtor_extraction_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The metrics are authored from this reading's seat, and the claimed type is stated independently of them. Extractiveness is high (0.82 at T=40) because the conditions reallocate public expenditure to debt service and open assets and labor markets to creditor and investor claims, with the policy content set outside the debtor's electorate. Suppression is 0.78: the constraint's force is not persuasion but the foreclosure of external finance, enforced through prior actions, review missions, and tranche releases. Theater is 0.45: participatory documents, poverty and social impact analyses, and 'ownership' language are real activity that does not bind the conditions. Accessibility collapse is 0.75: default, arrears, and alternative bilateral financing exist as alternatives but are costly and were foreclosed for most borrowers over the interval. Resistance is 0.65: strikes, riots, electoral backlash, and civil-society campaigns are recurrent, though they rarely alter the prior actions. The temporal series runs on one shared grid: the debt-relief and PRSP turn (T=24) lowers measured extraction and suppression while raising theater, followed by renewed hardening after the financial crisis and the pandemic lending surge.
 *
 * PERSPECTIVAL GAP:
 *   The creditor seat and the debtor-population seat experience different constraints. For the creditor banks and the IMF, the arrangement is a coordination and monitoring device that protects claim value and fiscal credibility. For the debtor population it is a coerced reallocation of public capacity. The finance ministry sits between them, administering the program while bearing its political cost. The engine computes per-seat classifications from role, power, and exit; this commentary does not adjudicate which seat is right.
 *
 * DIRECTIONALITY LOGIC:
 *   transnational_creditor_banks are beneficiaries with mobile exit and global scope, so d is near the beneficiary end. Debtor populations are powerless and trapped, so d is near the target end; public-sector workers are constrained rather than trapped and sit slightly lower. The IMF is the agenda setter and enforcer with arbitrage exit, so it also sits near the beneficiary end. The finance ministry is an agenda setter with constrained exit and lands mid-range: it administers the constraint but cannot exit the financing relationship. Civil-society organizations are excluded rather than paying, and the UN experts are analytical with no stake.
 *
 * MANDATROPHY ANALYSIS:
 *   The decomposition keeps separate two things a single story would blur: the genuine creditor-side collective-action function (which the creditor-coordination reading classifies as coordination) and the transfer to those creditors (which this reading classifies as extraction). Because the kernel is one commitment read differently, the pair is not a contradiction but a measurement: each reading is epsilon-invariant on its own, and the divergence between them localizes the dispute in the direction of the transfer and in whether the coordination serves the debtor or the creditors. Within this reading the arrangement shows mandatrophy pressure: the founding solvency problem is contested while the institutional apparatus persists.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This story is one reading of kernel structural_adjustment_conditionalities (reading: debtor_extraction_reading). Where is the disagreement with the sibling readings located structurally?',
    'Compare this reading against creditor_coordination_reading and hybrid_selectivity_reading on the same structural elements: the direction of the net resource transfer, whether the coordination function is separable from the repayment function, and whether selectivity changes the beneficiary set or only the distribution of enforcement.',
    'If the coordination function is separable from repayment, this reading''s snare classification holds for the repayment component while the coordination component may classify as rope; if selectivity is the dominant pattern, the hybrid_selectivity_reading''s account displaces part of the victim set.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Committer-axis omega: location of the kernel disagreement for this reading.').

omega_variable(
    net_transfer_direction,
    'Does the arrangement produce a net resource transfer from debtor populations to creditors, or a net inflow to the debtor?',
    'Comprehensive capital-flow accounting over the program interval: disbursements, debt service, reserve accumulation, and capital flight, netted across official and private creditors.',
    'A sustained net outflow would support the extraction reading and the snare classification; a sustained net inflow would support the creditor_coordination_reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(net_transfer_direction, empirical, 'Direction of the net resource transfer under conditionality.').

omega_variable(
    counterfactual_without_conditionality,
    'What would debtor populations have faced without the program: default, inflation, arrears, or alternative adjustment with a different distribution?',
    'Comparison with defaulting or non-program sovereigns in the same period, and with countries that adjusted under regional or bilateral financing instead.',
    'If the no-program counterfactual was worse for the same populations, part of the measured extraction is the cost of the crisis rather than of the constraint; if alternatives existed and were foreclosed, the suppression measure stands.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(counterfactual_without_conditionality, empirical, 'Counterfactual baseline for the extraction measure.').

omega_variable(
    consent_under_pressure,
    'Is the debtor government''s signature a voluntary agreement (''ownership'') or a coerced acceptance given the absence of alternative financing?',
    'Evidence on available alternative financing at the moment of negotiation and on the consequences of refusal for market access and for the government''s own survival.',
    'If refusal was a viable option, the constraint''s suppression is lower and part of the transfer is a negotiated price; if not, the agreement is formal rather than substantive consent.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(consent_under_pressure, conceptual, 'Whether program ''ownership'' is substantive consent.').

omega_variable(
    gain_capture_private_vs_official,
    'Which creditor seat captures the extraction: private banks, official bilateral creditors, or the multilateral institution itself?',
    'Decomposition of debt-service flows by creditor class and of the terms at which claims were acquired (secondary-market discounts, official rescheduling).',
    'Determines whether gain_flow should name private creditor banks or official creditors; if no seat captures, the receipt is diffuse and the piton-side reading becomes available.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(gain_capture_private_vs_official, empirical, 'Which creditor class receives the transfer.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(structural_adjustment_conditionalities__debtor_extraction_reading, 0, 40).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(stru_tr_t0, structural_adjustment_conditionalities__debtor_extraction_reading, theater_ratio, 0, 0.25).
narrative_ontology:measurement(stru_tr_t8, structural_adjustment_conditionalities__debtor_extraction_reading, theater_ratio, 8, 0.32).
narrative_ontology:measurement(stru_tr_t16, structural_adjustment_conditionalities__debtor_extraction_reading, theater_ratio, 16, 0.48).
narrative_ontology:measurement(stru_tr_t24, structural_adjustment_conditionalities__debtor_extraction_reading, theater_ratio, 24, 0.58).
narrative_ontology:measurement(stru_tr_t32, structural_adjustment_conditionalities__debtor_extraction_reading, theater_ratio, 32, 0.5).
narrative_ontology:measurement(stru_tr_t40, structural_adjustment_conditionalities__debtor_extraction_reading, theater_ratio, 40, 0.45).

% Extraction over time
narrative_ontology:measurement(stru_be_t0, structural_adjustment_conditionalities__debtor_extraction_reading, base_extractiveness, 0, 0.6).
narrative_ontology:measurement(stru_be_t8, structural_adjustment_conditionalities__debtor_extraction_reading, base_extractiveness, 8, 0.72).
narrative_ontology:measurement(stru_be_t16, structural_adjustment_conditionalities__debtor_extraction_reading, base_extractiveness, 16, 0.76).
narrative_ontology:measurement(stru_be_t24, structural_adjustment_conditionalities__debtor_extraction_reading, base_extractiveness, 24, 0.69).
narrative_ontology:measurement(stru_be_t32, structural_adjustment_conditionalities__debtor_extraction_reading, base_extractiveness, 32, 0.75).
narrative_ontology:measurement(stru_be_t40, structural_adjustment_conditionalities__debtor_extraction_reading, base_extractiveness, 40, 0.82).

% Suppression requirement over time
narrative_ontology:measurement(stru_su_t0, structural_adjustment_conditionalities__debtor_extraction_reading, suppression_requirement, 0, 0.66).
narrative_ontology:measurement(stru_su_t8, structural_adjustment_conditionalities__debtor_extraction_reading, suppression_requirement, 8, 0.74).
narrative_ontology:measurement(stru_su_t16, structural_adjustment_conditionalities__debtor_extraction_reading, suppression_requirement, 16, 0.72).
narrative_ontology:measurement(stru_su_t24, structural_adjustment_conditionalities__debtor_extraction_reading, suppression_requirement, 24, 0.6).
narrative_ontology:measurement(stru_su_t32, structural_adjustment_conditionalities__debtor_extraction_reading, suppression_requirement, 32, 0.7).
narrative_ontology:measurement(stru_su_t40, structural_adjustment_conditionalities__debtor_extraction_reading, suppression_requirement, 40, 0.78).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(structural_adjustment_conditionalities__debtor_extraction_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(structural_adjustment_conditionalities__debtor_extraction_reading, creditor_coordination_reading).
narrative_ontology:affects_constraint(structural_adjustment_conditionalities__debtor_extraction_reading, hybrid_selectivity_reading).

% DUAL FORMULATION NOTE:
% Family: structural_adjustment_conditionalities. This reading (debtor extraction) shares its referent with creditor_coordination_reading and hybrid_selectivity_reading but authors a different epsilon: the same policy package is a transfer under this reading and a coordination device under the creditor reading. The readings are separate constraints because epsilon is reading-indexed over a fixed referent, so they are linked here rather than averaged into one story.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

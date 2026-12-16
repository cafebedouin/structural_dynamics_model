% ============================================================================
% CONSTRAINT STORY: structural_adjustment_conditionalities__creditor_coordination_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_structural_adjustment_conditionalities__creditor_coordination_reading, []).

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
 *   constraint_id: structural_adjustment_conditionalities__creditor_coordination_reading
 *   human_readable: Structural Adjustment Conditionalities as Creditor Coordination
 *   domain: international_political_economy/development_finance
 *
 * SUMMARY:
 *   Structural adjustment conditionalities are the policy conditions attached
 *   to IMF and World Bank lending: fiscal deficit ceilings, subsidy reform,
 *   privatization, wage-bill limits, and structural benchmarks whose release
 *   gates successive tranches. This story is the creditor-coordination
 *   reading of that kernel. On this reading, conditionality solves a real
 *   collective-action problem: dispersed creditors cannot easily lend into a
 *   balance-of-payments crisis without assurances that the borrower will
 *   adjust rather than dissipate the funds; the borrower cannot credibly
 *   commit to politically costly reform without an external device; and
 *   capital markets cannot price reform credibility without a monitor.
 *   Conditionality supplies the commitment, the monitoring, and a
 *   burden-sharing rule. The reading's own extractiveness is assessed over
 *   the standing arrangement, not over an imagined alternative: even if the
 *   coordination function is genuine, the arrangement moves real resources
 *   and policy sovereignty from debtor budgets to creditor claims, and the
 *   metrics record that. The disagreement with the sibling readings is not
 *   about whether conditionality exists; it is about the incidence of its
 *   costs and the identity of its beneficiaries.
 *
 * KEY AGENTS:
 *   - international_creditors: primary beneficiary (powerful/mobile) - hold protected claims and receive the transfer
 *   - future_taxpayers: beneficiary (powerless/constrained) - inherit fiscal sustainability but are absent from the negotiation
 *   - low_income_households: primary target (powerless/trapped) - bear consolidation costs with the least exit
 *   - state_enterprise_incumbents: target (organized/constrained) - lose rents and protected positions
 *   - creditor_governments: agenda setter and secondary beneficiary (institutional/mobile)
 *   - imf_world_bank_staff: agenda setter (institutional/arbitrage) - designs and reviews the program
 *   - debtor_finance_ministry: dual seat (moderate/constrained) - financing recipient and political cost bearer
 *   - debt_justice_civil_society: excluded voice (moderate/constrained)
 *   - imf_independent_evaluation_office: analytical observer (institutional/analytical)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(structural_adjustment_conditionalities__creditor_coordination_reading, 0.42).
domain_priors:suppression_score(structural_adjustment_conditionalities__creditor_coordination_reading, 0.52).
domain_priors:theater_ratio(structural_adjustment_conditionalities__creditor_coordination_reading, 0.36).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(structural_adjustment_conditionalities__creditor_coordination_reading, extractiveness, 0.42).
narrative_ontology:constraint_metric(structural_adjustment_conditionalities__creditor_coordination_reading, suppression_requirement, 0.52).
narrative_ontology:constraint_metric(structural_adjustment_conditionalities__creditor_coordination_reading, theater_ratio, 0.36).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(structural_adjustment_conditionalities__creditor_coordination_reading, accessibility_collapse, 0.46).
narrative_ontology:constraint_metric(structural_adjustment_conditionalities__creditor_coordination_reading, resistance, 0.54).

% --- Constraint claim ---
narrative_ontology:constraint_claim(structural_adjustment_conditionalities__creditor_coordination_reading, rope).
narrative_ontology:human_readable(structural_adjustment_conditionalities__creditor_coordination_reading, "Structural Adjustment Conditionalities as Creditor Coordination").
narrative_ontology:topic_domain(structural_adjustment_conditionalities__creditor_coordination_reading, "international_political_economy/development_finance").

domain_priors:requires_active_enforcement(structural_adjustment_conditionalities__creditor_coordination_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(structural_adjustment_conditionalities__creditor_coordination_reading, '4751f163-347c-42a6-b782-e49d59973f5d').
narrative_ontology:cs_kernel_codification('4751f163-347c-42a6-b782-e49d59973f5d', formalized).
narrative_ontology:cs_authority_grounding('4751f163-347c-42a6-b782-e49d59973f5d', expertise).
narrative_ontology:cs_interpretation_layer_present('4751f163-347c-42a6-b782-e49d59973f5d').
narrative_ontology:cs_reading_relation('4751f163-347c-42a6-b782-e49d59973f5d', structural_adjustment_conditionalities__debtor_extraction_reading, coexists_with).
narrative_ontology:cs_reading_relation('4751f163-347c-42a6-b782-e49d59973f5d', structural_adjustment_conditionalities__hybrid_selectivity_reading, influences).
narrative_ontology:cs_axiom('4751f163-347c-42a6-b782-e49d59973f5d', foundational, conditionality_supplies_commitment_creditors_cannot_supply_bilaterally).
narrative_ontology:cs_axiom_status(conditionality_supplies_commitment_creditors_cannot_supply_bilaterally, holdable).
narrative_ontology:cs_axiom_grounding('4751f163-347c-42a6-b782-e49d59973f5d', conditionality_supplies_commitment_creditors_cannot_supply_bilaterally, instrumental).
narrative_ontology:cs_axiom('4751f163-347c-42a6-b782-e49d59973f5d', foundational, fiscal_sustainability_is_a_shared_creditor_debtor_good).
narrative_ontology:cs_axiom_status(fiscal_sustainability_is_a_shared_creditor_debtor_good, holdable).
narrative_ontology:cs_axiom_grounding('4751f163-347c-42a6-b782-e49d59973f5d', fiscal_sustainability_is_a_shared_creditor_debtor_good, empirically_contingent).
narrative_ontology:cs_axiom('4751f163-347c-42a6-b782-e49d59973f5d', secondary, adjustment_costs_are_transitional_and_compensable).
narrative_ontology:cs_axiom_status(adjustment_costs_are_transitional_and_compensable, holdable).
narrative_ontology:cs_axiom_grounding('4751f163-347c-42a6-b782-e49d59973f5d', adjustment_costs_are_transitional_and_compensable, empirically_contingent).
narrative_ontology:cs_reference_frame('4751f163-347c-42a6-b782-e49d59973f5d', creditor_coordination_fiscal_discipline).
narrative_ontology:cs_drift_state('4751f163-347c-42a6-b782-e49d59973f5d', contemporary_conditionality_review_era, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('4751f163-347c-42a6-b782-e49d59973f5d', '').
narrative_ontology:cs_kernel_id(structural_adjustment_conditionalities__creditor_coordination_reading, structural_adjustment_conditionalities).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(structural_adjustment_conditionalities__creditor_coordination_reading, international_creditors).
narrative_ontology:constraint_beneficiary(structural_adjustment_conditionalities__creditor_coordination_reading, future_taxpayers).
narrative_ontology:constraint_victim(structural_adjustment_conditionalities__creditor_coordination_reading, low_income_households).
narrative_ontology:constraint_victim(structural_adjustment_conditionalities__creditor_coordination_reading, state_enterprise_incumbents).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(structural_adjustment_conditionalities__creditor_coordination_reading, creditor_governments).
narrative_ontology:constraint_beneficiary(structural_adjustment_conditionalities__creditor_coordination_reading, debtor_finance_ministry).
narrative_ontology:constraint_victim(structural_adjustment_conditionalities__creditor_coordination_reading, debtor_finance_ministry).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Designs the program, drafts prior actions and structural benchmarks, and reviews whether tranches are released. Its leverage is the borrower's need for financing and for the Fund's seal of approval; its discretion is bounded by the Executive Board and the major shareholders who set institutional direction. It can waive conditions and renegotiate timelines, so its own position is far more mobile than the borrower's.
narrative_ontology:constraint_stakeholder(structural_adjustment_conditionalities__creditor_coordination_reading, imf_world_bank_staff, agenda_setter,
    institutional, generational, arbitrage, global).

% Hold sovereign claims and control the Fund's governance through quotas and board seats. They press for conditions that protect repayment and open debtor economies, and they can override technical judgment when strategic interests point elsewhere. Their exposure is diversified across many borrowers, so a single restructuring is absorbable.
narrative_ontology:constraint_stakeholder(structural_adjustment_conditionalities__creditor_coordination_reading, creditor_governments, agenda_setter,
    institutional, generational, mobile, global).
narrative_ontology:stakeholder_secondary_role(structural_adjustment_conditionalities__creditor_coordination_reading, creditor_governments, beneficiary).

% Hold bonds, syndicated loans, and official claims that conditionality makes more likely to be serviced. They do not run the program and rarely negotiate its terms directly, but the adjustment path it imposes protects the value of their claims and lowers their default risk. They can sell the paper in secondary markets.
narrative_ontology:constraint_stakeholder(structural_adjustment_conditionalities__creditor_coordination_reading, international_creditors, beneficiary,
    powerful, biographical, mobile, global).

% Inherit the fiscal position the adjustment produces: a lower deficit, less inflation, and cheaper access to credit if the program succeeds. They are not in the room, have no organized voice in the negotiation, and experience the benefit only decades later. Their stake is real but represented entirely by others.
narrative_ontology:constraint_stakeholder(structural_adjustment_conditionalities__creditor_coordination_reading, future_taxpayers, beneficiary,
    powerless, generational, constrained, national).

% Bear the most direct costs of fiscal consolidation: subsidy removal, user fees for health and education, higher prices for basic goods, and compressed public wages. They have little ability to exit or renegotiate, and their resistance is mediated by unions, parties, and protest rather than by a seat at the table. Social-protection provisions may cushion some of the cost without restoring their bargaining position.
narrative_ontology:constraint_stakeholder(structural_adjustment_conditionalities__creditor_coordination_reading, low_income_households, payer,
    powerless, immediate, trapped, national).

% Lose protected positions, subsidies, and rents when state enterprises are restructured, privatized, or closed. They are organized enough to resist through unions and political allies, and their losses are concentrated and visible. Defenders describe these losses as the removal of inefficiency; incumbents describe them as the destruction of livelihoods and public capacity.
narrative_ontology:constraint_stakeholder(structural_adjustment_conditionalities__creditor_coordination_reading, state_enterprise_incumbents, payer,
    organized, biographical, constrained, national).

% Negotiates the program, implements the conditions, and bears the political blame for the resulting austerity. It gains financing, a seal of approval, and sometimes useful cover for reforms it wanted anyway. Its exit is constrained: default is possible but costly, and alternative lenders are limited.
narrative_ontology:constraint_stakeholder(structural_adjustment_conditionalities__creditor_coordination_reading, debtor_finance_ministry, payer,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(structural_adjustment_conditionalities__creditor_coordination_reading, debtor_finance_ministry, beneficiary).

% Would contest both the distribution of adjustment costs and the priority of creditor claims, and pushes for debt cancellation, audits, and human-rights safeguards. It is consulted at the margins in some programs and excluded from bargaining over tranches. Its power is discursive and transnational rather than fiscal.
narrative_ontology:constraint_stakeholder(structural_adjustment_conditionalities__creditor_coordination_reading, debt_justice_civil_society, excluded,
    moderate, biographical, constrained, global).

% Evaluates whether programs achieved their stated objectives and whether conditions were justified, drawing on program documents, country data, and interviews. It neither lends nor borrows, and its recommendations are advisory. Its position is analytical: it can name the gap between coordination rhetoric and outcomes without bearing the costs of either.
narrative_ontology:constraint_stakeholder(structural_adjustment_conditionalities__creditor_coordination_reading, imf_independent_evaluation_office, observer,
    institutional, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(structural_adjustment_conditionalities__creditor_coordination_reading, international_creditors).
narrative_ontology:fixing_cost_class(structural_adjustment_conditionalities__creditor_coordination_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Coordinates sovereign crisis lending: it gives dispersed creditors assurance that the borrower will adjust, gives the borrower a credible external commitment to otherwise time-inconsistent reform, monitors compliance through tranche reviews, and produces a public signal that lets the country re-enter capital markets. It also coordinates burden-sharing among creditors who would otherwise race to exit.
% TRANSFER_FUNCTION: Moves adjustment costs onto the debtor state and its households through fiscal consolidation, subsidy removal, and policy conditions, while securing debt service and claim value for international creditors; the financing itself moves the other way, in tranches conditioned on compliance.
% ABSENT_VOICES: Low-income households, trade unions, and debt-justice organizations are largely absent from program design and tranche bargaining; they would contest the distribution of costs and the priority of creditor claims if seated. Their objections reach the process indirectly through the borrowing government, protest, and transnational advocacy.
% DISAPPEARANCE_RATIONALE: If conditionalities vanished overnight, official and private lending into crises would lose their monitoring and commitment device: creditors would lend less, price risk much higher, or fall back on ad hoc bilateral bargains. Debt restructuring and default would become more frequent, and debtor governments would lose an external commitment technology, for better and worse. The distributional conflict over adjustment would not disappear; it would move into domestic politics and alternative lending relationships.
% FOUNDING_PROBLEM: Sovereign borrowers in a balance-of-payments crisis cannot credibly commit to adjustment, dispersed creditors cannot coordinate lending or burden-sharing, and capital markets cannot price reform credibility without a monitor. Conditionality was built to supply that commitment, coordination, and signal.
% FOUNDING_PROBLEM_CORROBORATION: Creditor governments and Fund staff attest that the problem is live, citing recurrent crises from Mexico 1982 through Argentina 2001, the euro area, and the COVID shock. Debt-justice analysts and some debtor governments attest that the coordination problem is now partly solved by other means, including collective action clauses, the Fund's lending capacity, and central-bank swap lines, and that conditionality persists for creditor advantage. The IMF's Independent Evaluation Office and academic studies corroborate a mixed verdict from outside the benefiting set.
narrative_ontology:disappearance_verdict(structural_adjustment_conditionalities__creditor_coordination_reading, world_rearranges).
narrative_ontology:founding_problem_status(structural_adjustment_conditionalities__creditor_coordination_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(structural_adjustment_conditionalities__creditor_coordination_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(structural_adjustment_conditionalities__creditor_coordination_reading, 'none', 1).
narrative_ontology:epsilon_provenance(structural_adjustment_conditionalities__creditor_coordination_reading, 0.42, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(structural_adjustment_conditionalities__creditor_coordination_reading_tests).
:- end_tests(structural_adjustment_conditionalities__creditor_coordination_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.42: substantial but not maximal. The arrangement's core transfers are real, including debt service prioritized over social spending, policy space surrendered, and adjustment costs concentrated on the least mobile, yet much of what it finances is coordination the parties could not produce bilaterally: tranche monitoring, creditor burden-sharing, and a credible external commitment device. Suppression is 0.52: no force is used; the coercive edge is the withholding of financing and the borrower's thin alternatives, which is real but bounded by default, domestic financing, and alternative creditors. Theater is 0.36: the technical rationale is genuine in many programs, but the apparatus also performs ownership and structural reform for donors and markets, and some conditions are waived or are signaling rather than binding. Accessibility collapse is 0.46: the borrower cannot easily replace the Fund's seal of approval, but alternatives are not fully closed. Resistance is 0.54: debtor governments negotiate and sometimes refuse, populations protest, and civil society contests the distribution, so the arrangement must be actively maintained. The measurement series share one time grid, with every metric authored at every examined point so no end-state value is silently projected backward.
 *
 * PERSPECTIVAL GAP:
 *   The same arrangement computes very differently by seat. From the creditor and Fund seats it is coordination: a credible plan, a monitor, and a repayment path. From low-income households it is a mechanism that removes subsidies and imposes fees with little voice. From state-enterprise incumbents it is rent destruction. From the debtor finance ministry it is simultaneously financing and blame. The engine derives these seat-level differences from power, exit, and directionality; the authored coordination claim does not settle them.
 *
 * DIRECTIONALITY LOGIC:
 *   International creditors are structural beneficiaries: their claims are protected and their exit is mobile, so directionality sits near the beneficiary end. Future taxpayers are beneficiaries too, but they are absent and constrained; their directionality is beneficiary-side without any ability to shape the arrangement. Low-income households and state-enterprise incumbents are target seats: they bear the adjustment and have the least exit, so directionality sits near the target end. The debtor finance ministry is genuinely dual: it receives financing and recognition while bearing the political cost of implementation, so its derived directionality should land intermediate. Creditor governments and Fund staff are agenda setters whose own exposure is diversified.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding coordination problem is contested, not clearly dead: sovereign debt crises recur and creditor coordination remains hard. But the specific toolkit has drifted. The 1980s programs attached many binding structural conditions; the later shift to Poverty Reduction Strategy Papers and ownership language, and then toward prior actions and fewer structural benchmarks, suggests that part of the apparatus was maintained for signaling and institutional reasons after its original rationale was questioned. The conditionality review literature and the Fund's own evaluations document both genuine monitoring value and conditions that were poorly justified. That mixed record is why this story is authored as a coordination arrangement with substantial extraction rather than as either pure coordination or pure extraction. Fixing the arrangement is costly because no substitute commitment device or sovereign insolvency mechanism is available at scale; that is also what keeps it in place for creditors even where it imposes large costs on debtors.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_position,
    'Is the conditionalities arrangement best read as creditor coordination, debtor extraction, or selective discipline?',
    'Comparative classification of the three readings against a common evidentiary record: incidence studies of adjustment costs, creditor recovery rates, and case comparisons of enforced versus waived programs.',
    'If the debtor-extraction reading is better supported, extractiveness rises and the principal victims shift from rent-holding sectors toward the general debtor population; if the coordination reading holds, the arrangement''s extraction is mostly the price of a genuine commitment technology.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_position, conceptual, 'This story is one reading (creditor_coordination_reading) of kernel structural_adjustment_conditionalities; sibling readings locate the same arrangement differently.').

omega_variable(
    coordination_extraction_boundary,
    'How much of the conditionality package is a genuine commitment device producing coordination gains, and how much is rent transfer to creditors?',
    'Counterfactual comparison of program countries against comparable non-program borrowers, plus estimates of the interest-rate and default-risk benefit creditors receive from conditionality.',
    'A large rent component would push the arrangement toward extraction and raise extractiveness; a small one would support the coordination reading and lower it.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(coordination_extraction_boundary, empirical, 'Whether the arrangement''s coordination function and its extraction are structurally separable.').

omega_variable(
    incidence_of_adjustment_costs,
    'Do the costs of adjustment fall mainly on inefficient state sectors, as the coordination reading holds, or on low-income households with little political voice?',
    'Household survey and subsidy-incidence data before and after programs, disaggregated by income group, plus public-sector wage and employment records.',
    'If the poor bear most of the cost, the victim set expands and the inefficient-sectors account becomes a distributive cover story; directionality toward powerless agents rises.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(incidence_of_adjustment_costs, empirical, 'Who actually bears the fiscal consolidation.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(structural_adjustment_conditionalities__creditor_coordination_reading, 1980, 2020).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(stru_tr_t1980, structural_adjustment_conditionalities__creditor_coordination_reading, theater_ratio, 1980, 0.2).
narrative_ontology:measurement(stru_tr_t1987, structural_adjustment_conditionalities__creditor_coordination_reading, theater_ratio, 1987, 0.26).
narrative_ontology:measurement(stru_tr_t1994, structural_adjustment_conditionalities__creditor_coordination_reading, theater_ratio, 1994, 0.32).
narrative_ontology:measurement(stru_tr_t2001, structural_adjustment_conditionalities__creditor_coordination_reading, theater_ratio, 2001, 0.38).
narrative_ontology:measurement(stru_tr_t2008, structural_adjustment_conditionalities__creditor_coordination_reading, theater_ratio, 2008, 0.4).
narrative_ontology:measurement(stru_tr_t2015, structural_adjustment_conditionalities__creditor_coordination_reading, theater_ratio, 2015, 0.38).
narrative_ontology:measurement(stru_tr_t2020, structural_adjustment_conditionalities__creditor_coordination_reading, theater_ratio, 2020, 0.36).

% Extraction over time
narrative_ontology:measurement(stru_be_t1980, structural_adjustment_conditionalities__creditor_coordination_reading, base_extractiveness, 1980, 0.3).
narrative_ontology:measurement(stru_be_t1987, structural_adjustment_conditionalities__creditor_coordination_reading, base_extractiveness, 1987, 0.38).
narrative_ontology:measurement(stru_be_t1994, structural_adjustment_conditionalities__creditor_coordination_reading, base_extractiveness, 1994, 0.46).
narrative_ontology:measurement(stru_be_t2001, structural_adjustment_conditionalities__creditor_coordination_reading, base_extractiveness, 2001, 0.5).
narrative_ontology:measurement(stru_be_t2008, structural_adjustment_conditionalities__creditor_coordination_reading, base_extractiveness, 2008, 0.46).
narrative_ontology:measurement(stru_be_t2015, structural_adjustment_conditionalities__creditor_coordination_reading, base_extractiveness, 2015, 0.42).
narrative_ontology:measurement(stru_be_t2020, structural_adjustment_conditionalities__creditor_coordination_reading, base_extractiveness, 2020, 0.42).

% Suppression requirement over time
narrative_ontology:measurement(stru_su_t1980, structural_adjustment_conditionalities__creditor_coordination_reading, suppression_requirement, 1980, 0.58).
narrative_ontology:measurement(stru_su_t1987, structural_adjustment_conditionalities__creditor_coordination_reading, suppression_requirement, 1987, 0.66).
narrative_ontology:measurement(stru_su_t1994, structural_adjustment_conditionalities__creditor_coordination_reading, suppression_requirement, 1994, 0.64).
narrative_ontology:measurement(stru_su_t2001, structural_adjustment_conditionalities__creditor_coordination_reading, suppression_requirement, 2001, 0.6).
narrative_ontology:measurement(stru_su_t2008, structural_adjustment_conditionalities__creditor_coordination_reading, suppression_requirement, 2008, 0.55).
narrative_ontology:measurement(stru_su_t2015, structural_adjustment_conditionalities__creditor_coordination_reading, suppression_requirement, 2015, 0.52).
narrative_ontology:measurement(stru_su_t2020, structural_adjustment_conditionalities__creditor_coordination_reading, suppression_requirement, 2020, 0.52).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(structural_adjustment_conditionalities__creditor_coordination_reading, resource_allocation).
narrative_ontology:affects_constraint(structural_adjustment_conditionalities__creditor_coordination_reading, structural_adjustment_conditionalities__debtor_extraction_reading).
narrative_ontology:affects_constraint(structural_adjustment_conditionalities__creditor_coordination_reading, structural_adjustment_conditionalities__hybrid_selectivity_reading).

% DUAL FORMULATION NOTE:
% Kernel decomposition: each reading emits an independent constraint with its own extractiveness and beneficiary structure; the edges record the shared kernel, not a shared classification.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

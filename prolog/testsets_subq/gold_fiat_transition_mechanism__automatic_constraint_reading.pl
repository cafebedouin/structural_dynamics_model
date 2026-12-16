% ============================================================================
% CONSTRAINT STORY: gold_fiat_transition_mechanism__automatic_constraint_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_gold_fiat_transition_mechanism__automatic_constraint_reading, []).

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
 *   constraint_id: gold_fiat_transition_mechanism__automatic_constraint_reading
 *   human_readable: Gold-to-Fiat Transition: Automatic Convertibility Replaced by Discretionary Monetary Authority
 *   domain: monetary_economics/political_economy
 *
 * SUMMARY:
 *   One reading of the gold-fiat transition kernel: the abandonment of gold
 *   convertibility removed an automatic, material limit on money creation and
 *   replaced it with discretionary central bank authority, so the constraint
 *   changed from a reserve stock to an institutional mandate. On this reading
 *   the post-transition order is a tangled rope: it solves a real
 *   coordination problem (elastic liquidity, lender of last resort,
 *   settlement) while transferring purchasing power from holders of nominal
 *   claims to the issuer and debtors, and it is maintained by active
 *   enforcement rather than consent. The reading is authored as one
 *   epsilon-invariant constraint; the sibling readings (creditor discipline,
 *   composite overdetermination) are separate constraints linked through the
 *   network, not alternative perspectives folded into this file.
 *   Extractiveness is indexed to the standing arrangement under contest, the
 *   discretionary monetary order, assessed by the automatic-constraint
 *   reading's own lights.
 *
 * KEY AGENTS:
 *   - monetary_authorities: agenda-setter and beneficiary (institutional/arbitrage) - administer the fiat system and gain discretion plus seigniorage
 *   - creditor_class: primary target (organized/constrained) - lost the convertibility veto and bears debasement risk
 *   - wage_earners_and_savers: target (powerless/constrained) - bear the inflation tax without a seat
 *   - commercial_banking_system: beneficiary (organized/constrained) - creates deposit money on elastic reserves
 *   - fiscal_authorities: beneficiary (institutional/constrained) - gains fiscal space no longer bounded by gold parity
 *   - gold_standard_constituency: excluded (moderate/constrained) - advocates convertibility but sits outside decision-making
 *   - economic_historians: observer (analytical/analytical) - reconstruct how binding the old constraint actually was
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(gold_fiat_transition_mechanism__automatic_constraint_reading, 0.72).
domain_priors:suppression_score(gold_fiat_transition_mechanism__automatic_constraint_reading, 0.58).
domain_priors:theater_ratio(gold_fiat_transition_mechanism__automatic_constraint_reading, 0.44).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(gold_fiat_transition_mechanism__automatic_constraint_reading, extractiveness, 0.72).
narrative_ontology:constraint_metric(gold_fiat_transition_mechanism__automatic_constraint_reading, suppression_requirement, 0.58).
narrative_ontology:constraint_metric(gold_fiat_transition_mechanism__automatic_constraint_reading, theater_ratio, 0.44).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(gold_fiat_transition_mechanism__automatic_constraint_reading, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(gold_fiat_transition_mechanism__automatic_constraint_reading, resistance, 0.36).

% --- Constraint claim ---
narrative_ontology:constraint_claim(gold_fiat_transition_mechanism__automatic_constraint_reading, tangled_rope).
narrative_ontology:human_readable(gold_fiat_transition_mechanism__automatic_constraint_reading, "Gold-to-Fiat Transition: Automatic Convertibility Replaced by Discretionary Monetary Authority").
narrative_ontology:topic_domain(gold_fiat_transition_mechanism__automatic_constraint_reading, "monetary_economics/political_economy").

domain_priors:requires_active_enforcement(gold_fiat_transition_mechanism__automatic_constraint_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(gold_fiat_transition_mechanism__automatic_constraint_reading, '0a25ddb2-45a4-4c08-9687-f0eb37863368').
narrative_ontology:cs_kernel_codification('0a25ddb2-45a4-4c08-9687-f0eb37863368', formalized).
narrative_ontology:cs_authority_grounding('0a25ddb2-45a4-4c08-9687-f0eb37863368', expertise).
narrative_ontology:cs_interpretation_layer_present('0a25ddb2-45a4-4c08-9687-f0eb37863368').
narrative_ontology:cs_reading_relation('0a25ddb2-45a4-4c08-9687-f0eb37863368', gold_fiat_transition_mechanism__creditor_discipline_reading, influences).
narrative_ontology:cs_reading_relation('0a25ddb2-45a4-4c08-9687-f0eb37863368', gold_fiat_transition_mechanism__composite_overdetermination_reading, coexists_with).
narrative_ontology:cs_axiom('0a25ddb2-45a4-4c08-9687-f0eb37863368', foundational, convertibility_functioned_as_an_automatic_binding_constraint).
narrative_ontology:cs_axiom_status(convertibility_functioned_as_an_automatic_binding_constraint, holdable).
narrative_ontology:cs_axiom_grounding('0a25ddb2-45a4-4c08-9687-f0eb37863368', convertibility_functioned_as_an_automatic_binding_constraint, empirically_contingent).
narrative_ontology:cs_axiom('0a25ddb2-45a4-4c08-9687-f0eb37863368', secondary, institutional_mandate_is_the_only_remaining_anchor).
narrative_ontology:cs_axiom_status(institutional_mandate_is_the_only_remaining_anchor, holdable).
narrative_ontology:cs_axiom_grounding('0a25ddb2-45a4-4c08-9687-f0eb37863368', institutional_mandate_is_the_only_remaining_anchor, conventional).
narrative_ontology:cs_reference_frame('0a25ddb2-45a4-4c08-9687-f0eb37863368', classical_gold_standard_automaticity).
narrative_ontology:cs_drift_state('0a25ddb2-45a4-4c08-9687-f0eb37863368', contemporary_fiat_regime, gap(codification_collapse, severe, true)).
narrative_ontology:cs_created_at('0a25ddb2-45a4-4c08-9687-f0eb37863368', '').
narrative_ontology:cs_kernel_id(gold_fiat_transition_mechanism__automatic_constraint_reading, gold_fiat_transition_mechanism).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(gold_fiat_transition_mechanism__automatic_constraint_reading, monetary_authorities).
narrative_ontology:constraint_beneficiary(gold_fiat_transition_mechanism__automatic_constraint_reading, commercial_banking_system).
narrative_ontology:constraint_beneficiary(gold_fiat_transition_mechanism__automatic_constraint_reading, fiscal_authorities).
narrative_ontology:constraint_victim(gold_fiat_transition_mechanism__automatic_constraint_reading, creditor_class).
narrative_ontology:constraint_victim(gold_fiat_transition_mechanism__automatic_constraint_reading, wage_earners_and_savers).
narrative_ontology:constraint_vindicates(gold_fiat_transition_mechanism__automatic_constraint_reading, lender_of_last_resort_doctrine).
narrative_ontology:constraint_vindicates(gold_fiat_transition_mechanism__automatic_constraint_reading, fiat_money_functionality).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the monetary system: sets policy rates, creates and destroys reserve money, and decides the terms of convertibility, if any. Since gold redemption was suspended, its decisions are bounded by legislative mandates, credibility, and the consequences of inflation rather than by a fixed reserve stock. Collects seigniorage and gains crisis-management discretion.
narrative_ontology:constraint_stakeholder(gold_fiat_transition_mechanism__automatic_constraint_reading, monetary_authorities, agenda_setter,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(gold_fiat_transition_mechanism__automatic_constraint_reading, monetary_authorities, beneficiary).

% Holds nominal claims in fiat units: government and corporate bonds, deposits, pension entitlements. Under convertibility it could demand gold and thereby veto monetary expansion; now it can only price expected inflation into nominal yields, lobby, or shift into real assets and foreign currency. Its protection is institutional (central bank mandate, independence) rather than automatic.
narrative_ontology:constraint_stakeholder(gold_fiat_transition_mechanism__automatic_constraint_reading, creditor_class, payer,
    organized, generational, constrained, global).

% Holds cash, deposits, and unindexed wages or pensions. Bears the inflation tax directly and depends on the monetary regime's tolerance for unemployment in bargaining. Under gold it bore the deflationary adjustment burden; under discretion it bears the debasement burden, without having voted on either rule.
narrative_ontology:constraint_stakeholder(gold_fiat_transition_mechanism__automatic_constraint_reading, wage_earners_and_savers, payer,
    powerless, biographical, constrained, national).

% Creates deposit money on top of central bank reserves and profits from the spread between assets and the central bank's liabilities. Gains from an elastic system in which reserves can be supplied in a crisis, and is simultaneously the transmission mechanism for policy and a beneficiary of the safety net that discretion makes possible.
narrative_ontology:constraint_stakeholder(gold_fiat_transition_mechanism__automatic_constraint_reading, commercial_banking_system, beneficiary,
    organized, biographical, constrained, national).

% Borrows in the currency the monetary authority issues. Under convertibility, deficits were disciplined by the risk of a gold drain; under discretion, financing is constrained by inflation and bond-market pricing rather than by a fixed reserve. Gains fiscal space while bearing the political cost of inflation.
narrative_ontology:constraint_stakeholder(gold_fiat_transition_mechanism__automatic_constraint_reading, fiscal_authorities, beneficiary,
    institutional, generational, constrained, national).

% Advocates a binding convertibility rule or commodity anchor, holds gold and hard-money positions, and testifies before legislatures. Argues that the automatic constraint was the only credible protection against debasement. Is not represented in central bank decision-making; its objections are treated as outside the technocratic consensus.
narrative_ontology:constraint_stakeholder(gold_fiat_transition_mechanism__automatic_constraint_reading, gold_standard_constituency, excluded,
    moderate, generational, constrained, national).

% Reconstructs what actually constrained money creation before and after the transition: central bank gold operations, international coordination, political bargaining. Their accounts disagree about how automatic the gold standard ever was and how much of the post-1971 regime is disciplined by markets rather than by discretion.
narrative_ontology:constraint_stakeholder(gold_fiat_transition_mechanism__automatic_constraint_reading, economic_historians, observer,
    analytical, civilizational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(gold_fiat_transition_mechanism__automatic_constraint_reading, monetary_authorities).
narrative_ontology:fixing_cost_class(gold_fiat_transition_mechanism__automatic_constraint_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Supplies an elastic monetary base that can expand with output, accommodate panic-driven liquidity demand, settle payments, and act as lender of last resort. Under convertibility the base was tied to the gold stock, so liquidity demand during panics forced deflation or suspension; the fiat arrangement solves the elasticity problem by making the base a policy variable.
% TRANSFER_FUNCTION: Moves purchasing power and discretion from holders of nominal claims toward the money issuer and net debtors: seigniorage accrues to the central bank and treasury, inflation erodes the real value of nominal claims, and interest-rate policy redistributes between borrowers and savers and between asset holders and wage earners. Convertibility transferred control the other way, letting claim holders veto expansion by demanding gold.
% ABSENT_VOICES: The creditor class and ordinary savers were not parties to the 1933 suspension, the 1944 Bretton Woods agreement, or the 1971 closing of the gold window; they learned of each change as policy. Gold-standard advocates were excluded from the technocratic consensus that designed the postwar system. Future holders of the currency, who bear whatever debasement occurs, cannot be present at all.
% DISAPPEARANCE_RATIONALE: If the fiat money arrangement vanished overnight, payment settlement, deposit banking, sovereign debt markets, and price formation would all have to reorganize around a commodity or foreign anchor. The banking system depends on central bank reserves, and governments could not fund themselves in their own currencies. The gold standard's disappearance rearranged the world; the fiat system's disappearance would rearrange it again.
% FOUNDING_PROBLEM: Gold convertibility made the money supply inelastic and transmitted financial panics into deflation, bank failures, and unemployment. The interwar gold standard in particular is credited with deepening the Great Depression, and governments facing war or mass unemployment had no monetary room without abandoning parity.
% FOUNDING_PROBLEM_CORROBORATION: Economic historians outside the monetary authority (Friedman and Schwartz on the money-stock contraction; Eichengreen on the interwar gold standard) attest the rigidity problem was real. Hard-money economists and creditor representatives attest that the problem was solved at the cost of a new one: discretion without an anchor. Central banks attest the elasticity problem remains live in crisis management. The parties do not agree on whether the founding problem is dead or transformed.
narrative_ontology:disappearance_verdict(gold_fiat_transition_mechanism__automatic_constraint_reading, world_rearranges).
narrative_ontology:founding_problem_status(gold_fiat_transition_mechanism__automatic_constraint_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(gold_fiat_transition_mechanism__automatic_constraint_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(gold_fiat_transition_mechanism__automatic_constraint_reading, 'none', 1).
narrative_ontology:epsilon_provenance(gold_fiat_transition_mechanism__automatic_constraint_reading, 0.72, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(gold_fiat_transition_mechanism__automatic_constraint_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(gold_fiat_transition_mechanism__automatic_constraint_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(gold_fiat_transition_mechanism__automatic_constraint_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The reading is claimed as a tangled rope because the fiat arrangement genuinely coordinates (elastic liquidity, lender of last resort, payment settlement) while concentrating discretion and transferring purchasing power from nominal-claim holders to the issuer and debtors, and it is held in place by active enforcement (legal tender, tax-driven money demand, regulation) rather than by participant preference. Extractiveness is authored high (0.72) because the reading's structural claim is that an automatic limit was replaced by discretionary authority, not that extraction vanished. The temporal series tracks the interwar suspension (T=0), the Bretton Woods partial convertibility (T=15-30), the closing of the gold window (T=40), the Volcker disinflation and its high real-rate compensation to creditors (T=55), the Great Moderation (T=70), and the post-2008 and post-2020 large-balance-sheet regime (T=90). Theater rises as credibility machinery (targets, projections, independence rituals, gold-vault pageantry) substitutes for convertibility, from 0.08 at the interwar gold-exchange period to 0.44 today. Both metrics are authored on one shared seven-point grid so every value is asserted at every examined time point; no metric is imputed.
 *
 * PERSPECTIVAL GAP:
 *   From the monetary authority's seat the arrangement is a hard-won coordination technology that ended deflationary panics and enabled countercyclical and wartime finance. From the creditor's seat it is a license to dilute claims that no longer requires consent. From the wage earner's seat it is one more rule whose adjustment costs are borne by those without a seat. The engine computes per-seat classifications from power, exit, and role; the authored claim does not adjudicate among them.
 *
 * DIRECTIONALITY LOGIC:
 *   monetary_authorities are declared agenda_setter with secondary beneficiary: they administer the system and collect its gains (seigniorage, discretion), so their directionality sits near the beneficiary end. creditor_class and wage_earners_and_savers are declared victims and therefore carry role payer: they bear the transfer, and their constrained exit keeps them near the target end. commercial_banking_system and fiscal_authorities are declared beneficiaries: they collect elastic liquidity and fiscal space respectively. gold_standard_constituency is excluded rather than targeted: it has no seat in the decision. No directionality overrides are authored because the beneficiary/victim declarations plus exit options already differentiate the seats; an override keyed on a power atom would apply to both organized creditors and organized banks, whose structural relationships are opposite.
 *
 * MANDATROPHY ANALYSIS:
 *   The kernel structure prevents mandatrophic collapse of the analysis: without it the transition could be mislabeled as pure extraction (the creditor reading alone) or as pure coordination (a central-bank apologetic reading). The convertibility rule's own mandate is plausibly exhausted, since its interwar operation coincided with depression, but that finding belongs to the gold-standard constraint, not to the fiat arrangement that replaced it, and importing it would confuse the successor's classification. The fiat arrangement's mandate is contested in the opposite direction: it was built for elasticity and crisis response, and its critics argue the founding problem is dead while the arrangement persists for the benefit of issuers and debtors.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    degree_of_classical_gold_automaticity,
    'Was the gold standard ever an automatic, non-discretionary constraint, or was it managed throughout by central banks through discount-rate policy, gold devices, and suspension?',
    'Central bank operating records and balance sheets from the classical and interwar periods: frequency of suspension, use of gold devices, discount-rate discretion, and international cooperation among central banks.',
    'If the gold standard was already managed, the transition changed the degree of discretion rather than its kind, lowering the extractiveness attributable to the transition and weakening the material-to-institutional frame; if it was genuinely automatic, the reading''s high-extractiveness claim is strengthened.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(degree_of_classical_gold_automaticity, empirical, 'Whether the automatic constraint was ever truly automatic.').

omega_variable(
    reading_location_of_disagreement,
    'Where do the kernel readings actually diverge: on the mechanism (automatic rule replaced by discretion), on the distributional consequence (creditor veto eliminated, debtor flexibility gained), or on the causal structure (single swap versus overdetermined convergence)?',
    'Comparative analysis of the readings'' claims against the same historical record, identifying which claims are jointly holdable and which are exclusive.',
    'If the readings are complementary descriptions rather than rivals, the kernel decomposes into separate constraints linked by network edges instead of contested readings of one constraint, changing which epsilon values are comparable.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(reading_location_of_disagreement, conceptual, 'What the sibling readings of this kernel disagree about.').

omega_variable(
    institutional_substitute_anchor_effectiveness,
    'Does the institutional constraint that replaced convertibility - central bank independence, mandates, inflation targets, credibility - actually constrain money creation, or is it discretionary authorization presented as constraint?',
    'Long-run inflation and money-growth comparisons across fiat regimes with different institutional arrangements (independent versus captured central banks, targeters versus non-targeters, reserve issuers versus periphery), including high-inflation episodes.',
    'If the institutional anchor is weak, the arrangement is closer to pure extraction and effective extractiveness rises; if strong, part of the measured extraction is the price of genuine coordination and the arrangement sits closer to rope.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(institutional_substitute_anchor_effectiveness, empirical, 'Whether the institutional constraint substitutes for the material one.').

omega_variable(
    incidence_of_debasement_cost,
    'Who actually bears the cost of fiat discretion: bondholders and creditors, unindexed wage earners and cash holders, or the whole population during inflation episodes?',
    'Distributional accounts of inflation and seigniorage: real returns by asset class, indexation coverage, wage lags, and household balance-sheet composition across inflation episodes.',
    'If nominal yields compensate creditors for expected inflation, creditor_class moves toward symmetric and the primary targets are cash holders and wage earners; if creditors are systematically surprised, they are the primary targets and the reading''s victim structure is confirmed.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(incidence_of_debasement_cost, empirical, 'The incidence of extraction across creditor and saver classes.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(gold_fiat_transition_mechanism__automatic_constraint_reading, 0, 90).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(gold_fiat_auto_tr_t0, gold_fiat_transition_mechanism__automatic_constraint_reading, theater_ratio, 0, 0.08).
narrative_ontology:measurement(gold_fiat_auto_tr_t15, gold_fiat_transition_mechanism__automatic_constraint_reading, theater_ratio, 15, 0.14).
narrative_ontology:measurement(gold_fiat_auto_tr_t30, gold_fiat_transition_mechanism__automatic_constraint_reading, theater_ratio, 30, 0.22).
narrative_ontology:measurement(gold_fiat_auto_tr_t40, gold_fiat_transition_mechanism__automatic_constraint_reading, theater_ratio, 40, 0.3).
narrative_ontology:measurement(gold_fiat_auto_tr_t55, gold_fiat_transition_mechanism__automatic_constraint_reading, theater_ratio, 55, 0.34).
narrative_ontology:measurement(gold_fiat_auto_tr_t70, gold_fiat_transition_mechanism__automatic_constraint_reading, theater_ratio, 70, 0.4).
narrative_ontology:measurement(gold_fiat_auto_tr_t90, gold_fiat_transition_mechanism__automatic_constraint_reading, theater_ratio, 90, 0.44).

% Extraction over time
narrative_ontology:measurement(gold_fiat_auto_be_t0, gold_fiat_transition_mechanism__automatic_constraint_reading, base_extractiveness, 0, 0.42).
narrative_ontology:measurement(gold_fiat_auto_be_t15, gold_fiat_transition_mechanism__automatic_constraint_reading, base_extractiveness, 15, 0.48).
narrative_ontology:measurement(gold_fiat_auto_be_t30, gold_fiat_transition_mechanism__automatic_constraint_reading, base_extractiveness, 30, 0.55).
narrative_ontology:measurement(gold_fiat_auto_be_t40, gold_fiat_transition_mechanism__automatic_constraint_reading, base_extractiveness, 40, 0.63).
narrative_ontology:measurement(gold_fiat_auto_be_t55, gold_fiat_transition_mechanism__automatic_constraint_reading, base_extractiveness, 55, 0.61).
narrative_ontology:measurement(gold_fiat_auto_be_t70, gold_fiat_transition_mechanism__automatic_constraint_reading, base_extractiveness, 70, 0.67).
narrative_ontology:measurement(gold_fiat_auto_be_t90, gold_fiat_transition_mechanism__automatic_constraint_reading, base_extractiveness, 90, 0.72).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(gold_fiat_transition_mechanism__automatic_constraint_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(gold_fiat_transition_mechanism__automatic_constraint_reading, resource_allocation).
narrative_ontology:affects_constraint(gold_fiat_transition_mechanism__automatic_constraint_reading, gold_fiat_transition_mechanism__creditor_discipline_reading).
narrative_ontology:affects_constraint(gold_fiat_transition_mechanism__automatic_constraint_reading, gold_fiat_transition_mechanism__composite_overdetermination_reading).

% DUAL FORMULATION NOTE:
% The gold_fiat_transition_mechanism kernel decomposes into three readings authored as separate epsilon-invariant constraints. This file is the automatic_constraint_reading: material convertibility replaced by institutional discretion. The creditor_discipline_reading indexes to the distributional/geopolitical shift the same transition enabled, and the composite_overdetermination_reading indexes to the multi-causal convergence account that disputes single-node periodization. The readings share the referent (the transition) but differ in what they hold the transition to have done, so their epsilon values are not interchangeable.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

% ============================================================================
% CONSTRAINT STORY: transition_causality__contingent_choice_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_transition_causality__contingent_choice_reading, []).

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
 *   constraint_id: transition_causality__contingent_choice_reading
 *   human_readable: Dollar Inconvertibility Order and Post-Bretton Woods Monetary Discretion
 *   domain: economic/political/international finance
 *
 * SUMMARY:
 *   The post-1971 monetary order, read through the contingent-choice lens. On
 *   15 August 1971 the U.S. executive closed the gold window, levied a 10
 *   percent import surcharge and froze wages and prices, all announced from a
 *   weekend meeting at Camp David. This reading treats that decision as the
 *   primary causal node in the move from Bretton Woods convertibility to
 *   generalized floating, and holds that other courses (raising the gold
 *   price, negotiating a parity realignment, deflating) remained reachable.
 *   The standing arrangement the reading is about is what followed: a dollar
 *   not redeemable in metal, monetary discretion in the issuing country, and
 *   reserve holdings that foreign central banks can no longer convert. From
 *   this reading's seat the arrangement does genuine coordination work (a
 *   common payments standard, deep reserve markets, crisis liquidity) while
 *   distributing costs asymmetrically (inflation on nominal holders,
 *   closed-off reserve claims for foreign central banks, incomes-policy
 *   burdens on wage earners) and requiring active enforcement (capital
 *   controls, the surcharge, legal tender rules, the freeze).
 *
 * KEY AGENTS:
 *   - us_executive_branch: Primary agenda setter (institutional/arbitrage) - made and announced the decision; captured unilateral room to act.
 *   - federal_reserve_system: Administering agenda setter (institutional/arbitrage) - released monetary policy from the parity.
 *   - us_treasury: Primary beneficiary (institutional/arbitrage) - gained financing room in a non-redeemable currency.
 *   - foreign_central_banks: Primary target (organized/constrained) - held reserve claims that could no longer be redeemed.
 *   - us_fixed_income_savers: Target (powerless/constrained) - bore the inflation that followed on nominal savings.
 *   - us_export_industries: Beneficiary (organized/mobile) - gained from depreciation and the surcharge.
 *   - organized_labor: Target (organized/constrained) - wages administered while prices rose.
 *   - gold_standard_advocates: Excluded (moderate/constrained) - argued for a gold price increase; not adopted.
 *   - monetary_historians: Analytical observer (analytical/analytical) - reconstructs the causal record and disputes the weight of the decision.
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(transition_causality__contingent_choice_reading, 0.6).
domain_priors:suppression_score(transition_causality__contingent_choice_reading, 0.55).
domain_priors:theater_ratio(transition_causality__contingent_choice_reading, 0.5).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(transition_causality__contingent_choice_reading, extractiveness, 0.6).
narrative_ontology:constraint_metric(transition_causality__contingent_choice_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(transition_causality__contingent_choice_reading, theater_ratio, 0.5).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(transition_causality__contingent_choice_reading, accessibility_collapse, 0.4).
narrative_ontology:constraint_metric(transition_causality__contingent_choice_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(transition_causality__contingent_choice_reading, tangled_rope).
narrative_ontology:human_readable(transition_causality__contingent_choice_reading, "Dollar Inconvertibility Order and Post-Bretton Woods Monetary Discretion").
narrative_ontology:topic_domain(transition_causality__contingent_choice_reading, "economic/political/international finance").

domain_priors:requires_active_enforcement(transition_causality__contingent_choice_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(transition_causality__contingent_choice_reading, '87c21632-2f9d-4103-b9f5-39b1213ceabd').
narrative_ontology:cs_kernel_codification('87c21632-2f9d-4103-b9f5-39b1213ceabd', distributed).
narrative_ontology:cs_authority_grounding('87c21632-2f9d-4103-b9f5-39b1213ceabd', distributed).
narrative_ontology:cs_reading_relation('87c21632-2f9d-4103-b9f5-39b1213ceabd', transition_causality__overdetermined_collapse_reading, forecloses).
narrative_ontology:cs_reading_relation('87c21632-2f9d-4103-b9f5-39b1213ceabd', transition_causality__hybrid_trigger_reading, coexists_with).
narrative_ontology:cs_axiom('87c21632-2f9d-4103-b9f5-39b1213ceabd', foundational, nixon_decision_primary_causal_node).
narrative_ontology:cs_axiom_status(nixon_decision_primary_causal_node, holdable).
narrative_ontology:cs_axiom_grounding('87c21632-2f9d-4103-b9f5-39b1213ceabd', nixon_decision_primary_causal_node, empirically_contingent).
narrative_ontology:cs_axiom('87c21632-2f9d-4103-b9f5-39b1213ceabd', foundational, counterfactual_realignment_viable).
narrative_ontology:cs_axiom_status(counterfactual_realignment_viable, holdable).
narrative_ontology:cs_axiom_grounding('87c21632-2f9d-4103-b9f5-39b1213ceabd', counterfactual_realignment_viable, empirically_contingent).
narrative_ontology:cs_reference_frame('87c21632-2f9d-4103-b9f5-39b1213ceabd', decision_node_primacy).
narrative_ontology:cs_drift_state('87c21632-2f9d-4103-b9f5-39b1213ceabd', post_1971_structuralist_historiography, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('87c21632-2f9d-4103-b9f5-39b1213ceabd', '').
narrative_ontology:cs_kernel_id(transition_causality__contingent_choice_reading, transition_causality).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(transition_causality__contingent_choice_reading, us_treasury).
narrative_ontology:constraint_beneficiary(transition_causality__contingent_choice_reading, federal_reserve_system).
narrative_ontology:constraint_beneficiary(transition_causality__contingent_choice_reading, us_export_industries).
narrative_ontology:constraint_victim(transition_causality__contingent_choice_reading, foreign_central_banks).
narrative_ontology:constraint_victim(transition_causality__contingent_choice_reading, us_fixed_income_savers).
narrative_ontology:constraint_victim(transition_causality__contingent_choice_reading, organized_labor).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Chose and announced the August 1971 package that closed the gold window, imposed the import surcharge and froze wages and prices. It acted without consulting allied governments and presented the move as a defense of the dollar against speculators. Under this reading it had real alternatives: raise the gold price, negotiate a parity realignment, or deflate. It carries the political cost of the decision but keeps the room to act unilaterally again.
narrative_ontology:constraint_stakeholder(transition_causality__contingent_choice_reading, us_executive_branch, agenda_setter,
    institutional, biographical, arbitrage, global).

% Administered the monetary side of the arrangement. Before August 1971 it had to defend the 35-dollar parity; afterward it could pursue domestic objectives without a convertibility rule, while also living with the inflation that followed. It runs the dollar payment system the other seats depend on.
narrative_ontology:constraint_stakeholder(transition_causality__contingent_choice_reading, federal_reserve_system, agenda_setter,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(transition_causality__contingent_choice_reading, federal_reserve_system, beneficiary).

% Issues the debt and manages the dollar's international role. After convertibility ended it could finance deficits in a currency it does not have to redeem in metal, and foreign central banks had to hold or recycle what it issued. The gains of the transition land most directly here as financing capacity.
narrative_ontology:constraint_stakeholder(transition_causality__contingent_choice_reading, us_treasury, beneficiary,
    institutional, generational, arbitrage, global).

% Held dollar reserves as backing for their own currencies and, under the parities, had to keep absorbing dollars or revalue. They learned of the decision after it was made. Their claims to gold were closed off and their holdings kept losing purchasing power. They can diversify only slowly because no alternative reserve asset has comparable depth.
narrative_ontology:constraint_stakeholder(transition_causality__contingent_choice_reading, foreign_central_banks, payer,
    organized, generational, constrained, global).

% Hold nominal bonds, pensions and savings accounts. They receive fixed dollars whose real value fell with the inflation that followed 1971. They have no seat at the table and can move into real assets only if they already have capital and access.
narrative_ontology:constraint_stakeholder(transition_causality__contingent_choice_reading, us_fixed_income_savers, payer,
    powerless, biographical, constrained, national).

% Sell abroad and compete with imports. Dollar depreciation and the surcharge improve their position, and they support the policy mix that produced them. They can relocate production if the exchange-rate regime turns against them.
narrative_ontology:constraint_stakeholder(transition_causality__contingent_choice_reading, us_export_industries, beneficiary,
    organized, biographical, mobile, national).

% Its members' wages were covered by the freeze and then by Pay Board controls while consumer prices kept rising. Unions could bargain, strike, or walk off the boards, but each exit carried costs and the controls applied to them regardless.
narrative_ontology:constraint_stakeholder(transition_causality__contingent_choice_reading, organized_labor, payer,
    organized, biographical, constrained, national).

% Economists and central bankers who argued that the right remedy was to raise the gold price or to deflate. Their proposal was discussed and rejected in the decision. They have no operational power over the outcome and their position survives mainly in academic and journalistic channels.
narrative_ontology:constraint_stakeholder(transition_causality__contingent_choice_reading, gold_standard_advocates, excluded,
    moderate, generational, constrained, national).

% Reconstruct the causal record from archives, tapes and balance-of-payments data. They neither gain nor lose materially from the arrangement, but reputations and research funding attach to which explanation prevails. Their exit is analytical: they can hold whichever reading the evidence supports.
narrative_ontology:constraint_stakeholder(transition_causality__contingent_choice_reading, monetary_historians, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(transition_causality__contingent_choice_reading, us_treasury).
narrative_ontology:fixing_cost_class(transition_causality__contingent_choice_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a common international money and payments standard: one unit of account for trade and debt, deep markets for reserves, and a central bank able to supply liquidity in a crisis. The post-1971 version keeps this function while dropping the metal-convertibility rule.
% TRANSFER_FUNCTION: Moves real purchasing power from holders of nominal dollar claims (foreign central banks, domestic savers, wage earners) toward the issuer and toward dollar debtors, through seigniorage, inflation, and the depreciation of the dollar against goods and other currencies between 1971 and 1980.
% ABSENT_VOICES: Allied central banks (Bundesbank, Banque de France, Bank of Japan) were informed after the fact and would have argued for a negotiated realignment or a gold price increase; gold-standard economists who favored a different remedy were excluded from the decision; congressional gold advocates were not in the room; and the public that bore the freeze was never consulted.
% DISAPPEARANCE_RATIONALE: Reserve holdings, trade invoicing, debt contracts and central bank operations all reference the dollar. If the arrangement disappeared overnight, contracts would have to be re-denominated, a new reserve architecture would be improvised (as the reform negotiations of the 1970s attempted), and relative prices would be re-set. Arrangements depend on it, so something would reorganize around its absence.
% FOUNDING_PROBLEM: The dollar-gold system faced the Triffin dilemma: supplying the world's reserve asset through U.S. deficits eroded confidence in 35-dollar convertibility, while stopping the deficits starved world liquidity.
% FOUNDING_PROBLEM_CORROBORATION: U.S. officials attest the dilemma was at a breaking point, citing the 1971 gold run and the low gold coverage of official liabilities. Outside the benefiting parties, Bundesbank and Banque de France officials attest the problem was a U.S. financing problem that parity changes or gold revaluation could have addressed, and the Camp David transcripts themselves show several options on the table. No source outside the U.S. government attests that no alternative existed.
narrative_ontology:disappearance_verdict(transition_causality__contingent_choice_reading, world_rearranges).
narrative_ontology:founding_problem_status(transition_causality__contingent_choice_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(transition_causality__contingent_choice_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(transition_causality__contingent_choice_reading, 'none', 1).
narrative_ontology:epsilon_provenance(transition_causality__contingent_choice_reading, 0.6, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(transition_causality__contingent_choice_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(transition_causality__contingent_choice_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(transition_causality__contingent_choice_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is authored at 0.60 because, from this reading's seat, the arrangement transfers real purchasing power from nominal dollar holders to the issuer, and the transfer is attributable to a decision rather than to an unavoidable process. Suppression is 0.55 because the package was enforced: the surcharge, the freeze, capital controls and the closing of the redemption window restricted the options of every other seat. Theater is 0.50: the suspension was announced as 90 days and became permanent, and the reform negotiations of 1972-74 produced a rhetoric of a new system while the dollar's role persisted unchanged. Accessibility collapse is 0.40, lower than for a natural law, precisely because this reading holds that alternatives remained reachable. Resistance is 0.45: foreign creditors, gold advocates and labor all pushed back. The claim (tangled rope) and the metrics are authored independently - the dollar standard does genuine coordination work and also distributes costs asymmetrically, held together by active enforcement - and the engine, not the author, decides each seat's type. The three tracked metrics share one six-point grid (0, 10, 20, 30, 40, 50) so no metric is sampled at a time point another lacks.
 *
 * PERSPECTIVAL GAP:
 *   The agenda-setter seats (executive, central bank, treasury) experience the arrangement as a rescue of a system they administer, with the cost reappearing later as inflation they must manage. The payer seats experience the same arrangement as an imposed change: foreign central banks lose a redemption claim they held as reserve backing, savers lose real value through a decision they did not participate in, and labor sees its wages administered while prices rise. The analytical seat experiences it as a contested causal claim. The engine computes these per-seat differences from role, power and exit options; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are declared where the transition's gains land: the Treasury (financing in a non-redeemable currency, and the seat where seigniorage ultimately arrives), the central bank (release from the parity), and export industries (depreciation and the surcharge). Targets are declared where the costs land: foreign central banks (reserve claims closed off), fixed-income savers (inflation on nominal holdings), and organized labor (incomes policy). Exit options differentiate within each group: the Treasury and the foreign central banks are both institutional-scale actors, but the Treasury can act unilaterally while a central bank can only convert, hold, or revalue. That asymmetry, not the nominal power level, produces the directionality gap.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification guards against two errors. Calling the arrangement pure coordination would ignore that reserve losses and inflation are real transfers to identifiable seats. Calling it pure extraction would ignore that the dollar system supplies a payments standard and crisis liquidity that the paying seats also use. Tangled rope holds both and pushes the question of proportion into the omega variables rather than into a label. The temporary suspension that became permanent is the mandatrophy signal to watch: if the coordination function atrophies further while enforcement persists, the theater ratio rises and the classification drifts toward piton.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_causal_node_location,
    'This constraint is one reading of the transition_causality kernel: is the 1971 transition located at a contingent decision node, or is the decision epiphenomenal to an accumulated dollar overhang that forced adjustment?',
    'Counterfactual reconstruction from the Camp David transcripts and the Nixon tapes: enumerate the options actually presented (no action, gold price increase, negotiated parity realignment, closing the window with a surcharge) and test each against the 1971 balance-of-payments position and the behavior of foreign central banks.',
    'If the alternatives were non-viable, this reading collapses into the overdetermined sibling and the centered beneficiary shifts from U.S. policy autonomy to structural adjustment. If they were viable, the autonomy gain is a captured benefit and the creditor losses are contingent transfers rather than unavoidable ones.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_causal_node_location, empirical, 'Where the kernel readings disagree: the location of the causal node.').

omega_variable(
    convertibility_actuality_at_decision,
    'Was the gold window a binding constraint in August 1971, or already a fiction whose closing merely formalized an existing fiat practice?',
    'Compare foreign official dollar liabilities against U.S. gold stock, and examine how often foreign central banks actually requested conversion and what deterred them - political limits rather than economic ones.',
    'If convertibility was already a fiction, the decision transferred little at the moment and the extractive content grew afterward; if it was binding, the decision transferred substantial value from creditors at a stroke and the suppression score should be read as higher.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(convertibility_actuality_at_decision, empirical, 'Whether the convertibility rule constrained anything at the moment of decision.').

omega_variable(
    policy_autonomy_net_gain,
    'Did releasing monetary policy from convertibility deliver net autonomy to U.S. policymakers, or exchange one discipline for another (inflation expectations, bond markets, exchange rates)?',
    'Compare the 1970s outcome (inflation, dollar depreciation, IMF and foreign pressure) with the counterfactual Bretton Woods path, and measure fiscal space gained against the inflation cost paid by the declared targets.',
    'If net autonomy was small or negative, the beneficiary structure of this reading is misattributed, the Treasury''s capture of gains shrinks, and the losses of savers and creditors dominate the ledger.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(policy_autonomy_net_gain, empirical, 'Whether the autonomy gain that centers this reading''s beneficiary structure is real.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(transition_causality__contingent_choice_reading, 0, 50).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(tran_tr_t0, transition_causality__contingent_choice_reading, theater_ratio, 0, 0.28).
narrative_ontology:measurement(tran_tr_t10, transition_causality__contingent_choice_reading, theater_ratio, 10, 0.33).
narrative_ontology:measurement(tran_tr_t20, transition_causality__contingent_choice_reading, theater_ratio, 20, 0.4).
narrative_ontology:measurement(tran_tr_t30, transition_causality__contingent_choice_reading, theater_ratio, 30, 0.45).
narrative_ontology:measurement(tran_tr_t40, transition_causality__contingent_choice_reading, theater_ratio, 40, 0.48).
narrative_ontology:measurement(tran_tr_t50, transition_causality__contingent_choice_reading, theater_ratio, 50, 0.5).

% Extraction over time
narrative_ontology:measurement(tran_be_t0, transition_causality__contingent_choice_reading, base_extractiveness, 0, 0.4).
narrative_ontology:measurement(tran_be_t10, transition_causality__contingent_choice_reading, base_extractiveness, 10, 0.58).
narrative_ontology:measurement(tran_be_t20, transition_causality__contingent_choice_reading, base_extractiveness, 20, 0.48).
narrative_ontology:measurement(tran_be_t30, transition_causality__contingent_choice_reading, base_extractiveness, 30, 0.45).
narrative_ontology:measurement(tran_be_t40, transition_causality__contingent_choice_reading, base_extractiveness, 40, 0.52).
narrative_ontology:measurement(tran_be_t50, transition_causality__contingent_choice_reading, base_extractiveness, 50, 0.6).

% Suppression requirement over time
narrative_ontology:measurement(tran_su_t0, transition_causality__contingent_choice_reading, suppression_requirement, 0, 0.6).
narrative_ontology:measurement(tran_su_t10, transition_causality__contingent_choice_reading, suppression_requirement, 10, 0.4).
narrative_ontology:measurement(tran_su_t20, transition_causality__contingent_choice_reading, suppression_requirement, 20, 0.35).
narrative_ontology:measurement(tran_su_t30, transition_causality__contingent_choice_reading, suppression_requirement, 30, 0.38).
narrative_ontology:measurement(tran_su_t40, transition_causality__contingent_choice_reading, suppression_requirement, 40, 0.45).
narrative_ontology:measurement(tran_su_t50, transition_causality__contingent_choice_reading, suppression_requirement, 50, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(transition_causality__contingent_choice_reading, global_infrastructure).
narrative_ontology:affects_constraint(transition_causality__contingent_choice_reading, transition_causality__overdetermined_collapse_reading).
narrative_ontology:affects_constraint(transition_causality__contingent_choice_reading, transition_causality__hybrid_trigger_reading).

% DUAL FORMULATION NOTE:
% The transition_causality kernel decomposes into three readings of one event: contingent_choice (decision node primary), overdetermined_collapse (structural inevitability), and hybrid_trigger (accumulated contradictions actualized by contingent triggers). Each reading is a separate constraint with its own epsilon over the same referent - the post-1971 monetary arrangement; this file is the contingent-choice member.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

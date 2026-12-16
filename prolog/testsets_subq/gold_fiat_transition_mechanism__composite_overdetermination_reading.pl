% ============================================================================
% CONSTRAINT STORY: gold_fiat_transition_mechanism__composite_overdetermination_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_gold_fiat_transition_mechanism__composite_overdetermination_reading, []).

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
 *   constraint_id: gold_fiat_transition_mechanism__composite_overdetermination_reading
 *   human_readable: Gold-to-Fiat Transition as Composite Structural Convergence
 *   domain: economic/political/historical
 *
 * SUMMARY:
 *   A monetary order in which the settlement asset is issued by a sovereign
 *   central bank without a fixed commodity anchor, having emerged over
 *   several decades from the erosion of gold convertibility. The constraint
 *   is not an event but a standing arrangement: legal-tender and
 *   tax-acceptance rules, central bank reserve management, bank licensing and
 *   the global dollar system together determine who receives new money, when,
 *   and on what terms. The authored account treats the 1971 suspension of
 *   convertibility as a marker of a reorganization already under way, so
 *   extraction is moderate and distributed rather than the product of one
 *   decision. Metrics describe the arrangement's actual operation; the
 *   claimed type is what the structure appears to be; the engine decides the
 *   classification. Legal-tender foundations laid in the 1933 to 1934 period
 *   precede the modeled interval and are treated as inherited structure.
 *
 * KEY AGENTS:
 *   - reserve_currency_issuer: primary beneficiary and administrator (institutional/arbitrage) - issues the settlement asset, collects seigniorage
 *   - commercial_bank_intermediaries: licensed money creators and beneficiaries (powerful/constrained) - hold the reserve franchise, absorb crisis losses
 *   - fiscal_authorities: beneficiaries and co-administrators (institutional/mobile) - borrow in their own currency
 *   - wage_earners: primary targets (organized/constrained) - late receivers of new money, bear real-wage erosion
 *   - fixed_income_savers: targets (moderate/constrained) - nominal creditors eroded by issuance
 *   - peripheral_dollar_debtor_economies: targets (organized/constrained) - dollar liabilities, imported inflation, sudden stops
 *   - foreign_dollar_claimants: excluded (institutional/trapped) - held convertible claims, lost redemption without a seat
 *   - monetary_historians_and_policy_interpreters: analytical observers (analytical/analytical) - produce the competing accounts
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(gold_fiat_transition_mechanism__composite_overdetermination_reading, 0.55).
domain_priors:suppression_score(gold_fiat_transition_mechanism__composite_overdetermination_reading, 0.55).
domain_priors:theater_ratio(gold_fiat_transition_mechanism__composite_overdetermination_reading, 0.32).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(gold_fiat_transition_mechanism__composite_overdetermination_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(gold_fiat_transition_mechanism__composite_overdetermination_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(gold_fiat_transition_mechanism__composite_overdetermination_reading, theater_ratio, 0.32).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(gold_fiat_transition_mechanism__composite_overdetermination_reading, accessibility_collapse, 0.62).
narrative_ontology:constraint_metric(gold_fiat_transition_mechanism__composite_overdetermination_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(gold_fiat_transition_mechanism__composite_overdetermination_reading, tangled_rope).
narrative_ontology:human_readable(gold_fiat_transition_mechanism__composite_overdetermination_reading, "Gold-to-Fiat Transition as Composite Structural Convergence").
narrative_ontology:topic_domain(gold_fiat_transition_mechanism__composite_overdetermination_reading, "economic/political/historical").

domain_priors:requires_active_enforcement(gold_fiat_transition_mechanism__composite_overdetermination_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(gold_fiat_transition_mechanism__composite_overdetermination_reading, '14de6557-abdb-4473-b489-0946b338d5d7').
narrative_ontology:cs_kernel_codification('14de6557-abdb-4473-b489-0946b338d5d7', distributed).
narrative_ontology:cs_authority_grounding('14de6557-abdb-4473-b489-0946b338d5d7', expertise).
narrative_ontology:cs_interpretation_layer_present('14de6557-abdb-4473-b489-0946b338d5d7').
narrative_ontology:cs_reading_relation('14de6557-abdb-4473-b489-0946b338d5d7', gold_fiat_transition_mechanism__automatic_constraint_reading, influences).
narrative_ontology:cs_reading_relation('14de6557-abdb-4473-b489-0946b338d5d7', gold_fiat_transition_mechanism__creditor_discipline_reading, coexists_with).
narrative_ontology:cs_axiom('14de6557-abdb-4473-b489-0946b338d5d7', foundational, transition_is_multi_causal_convergence).
narrative_ontology:cs_axiom_status(transition_is_multi_causal_convergence, holdable).
narrative_ontology:cs_axiom_grounding('14de6557-abdb-4473-b489-0946b338d5d7', transition_is_multi_causal_convergence, empirically_contingent).
narrative_ontology:cs_axiom('14de6557-abdb-4473-b489-0946b338d5d7', foundational, convertibility_closure_is_marker_not_causal_node).
narrative_ontology:cs_axiom_status(convertibility_closure_is_marker_not_causal_node, holdable).
narrative_ontology:cs_axiom_grounding('14de6557-abdb-4473-b489-0946b338d5d7', convertibility_closure_is_marker_not_causal_node, empirically_contingent).
narrative_ontology:cs_reference_frame('14de6557-abdb-4473-b489-0946b338d5d7', multi_causal_structural_convergence).
narrative_ontology:cs_drift_state('14de6557-abdb-4473-b489-0946b338d5d7', contemporary_policy_discourse, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('14de6557-abdb-4473-b489-0946b338d5d7', '').
narrative_ontology:cs_kernel_id(gold_fiat_transition_mechanism__composite_overdetermination_reading, gold_fiat_transition_mechanism).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(gold_fiat_transition_mechanism__composite_overdetermination_reading, reserve_currency_issuer).
narrative_ontology:constraint_beneficiary(gold_fiat_transition_mechanism__composite_overdetermination_reading, commercial_bank_intermediaries).
narrative_ontology:constraint_beneficiary(gold_fiat_transition_mechanism__composite_overdetermination_reading, fiscal_authorities).
narrative_ontology:constraint_victim(gold_fiat_transition_mechanism__composite_overdetermination_reading, wage_earners).
narrative_ontology:constraint_victim(gold_fiat_transition_mechanism__composite_overdetermination_reading, fixed_income_savers).
narrative_ontology:constraint_victim(gold_fiat_transition_mechanism__composite_overdetermination_reading, peripheral_dollar_debtor_economies).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(gold_fiat_transition_mechanism__composite_overdetermination_reading, peripheral_dollar_debtor_economies).
narrative_ontology:constraint_vindicates(gold_fiat_transition_mechanism__composite_overdetermination_reading, lender_of_last_resort_necessity).
narrative_ontology:constraint_vindicates(gold_fiat_transition_mechanism__composite_overdetermination_reading, monetary_sovereignty_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Consolidated treasury and central bank of the reserve-currency country. Issues the unit in which global trade, commodity pricing and much sovereign debt are denominated, sets collateral and reserve rules for the dealers who intermediate it, and extends swap lines to allied central banks. Receives seigniorage on notes and reserves, captures the fiscal benefit when nominal debt is eroded, and enjoys the deepest safe-asset market. In exchange it must supply the world's safe assets, which means persistent external deficits and a policy that trades domestic employment against global demand for its liabilities. It cannot exit its own currency, but it can redesign the terms of the arrangement more freely than any other seat.
narrative_ontology:constraint_stakeholder(gold_fiat_transition_mechanism__composite_overdetermination_reading, reserve_currency_issuer, agenda_setter,
    institutional, generational, arbitrage, global).

% Large banks and dealers that create deposits when they lend and hold reserves at the central bank. They gain from elastic liquidity, from crisis backstops, and from the licensed franchise of creating most of the money stock. They bear capital requirements, supervision, resolution exposure, and the losses when credit they created turns bad. Leaving the reserve network would forfeit access to the backstop and to settlement itself, so no major bank can exit.
narrative_ontology:constraint_stakeholder(gold_fiat_transition_mechanism__composite_overdetermination_reading, commercial_bank_intermediaries, beneficiary,
    powerful, biographical, constrained, global).

% Treasuries and finance ministries that borrow in a currency they issue. They can run deficits, finance wars and cushion recessions without redeeming in metal, and can let inflation erode outstanding nominal debt. They are disciplined by bond markets, ratings and electoral accountability for inflation, and they bear the risk that over-issuance destroys the market that funds them. Their freedom lies in the mix of taxing, borrowing and inflating; they cannot leave the currency.
narrative_ontology:constraint_stakeholder(gold_fiat_transition_mechanism__composite_overdetermination_reading, fiscal_authorities, beneficiary,
    institutional, generational, mobile, national).
narrative_ontology:stakeholder_secondary_role(gold_fiat_transition_mechanism__composite_overdetermination_reading, fiscal_authorities, agenda_setter).

% Workers who sell labor for money whose purchasing power is set by the issuance arrangement. They receive new money later than banks and treasuries do, and their claim on the wage share weakened over the interval as unemployment discipline, union decline and cross-border capital mobility shifted the balance toward employers. They absorb the real-wage erosion of inflationary episodes. They cannot opt out of the unit of account or the tax obligation; collective action through unions and parties is their only route to changing terms.
narrative_ontology:constraint_stakeholder(gold_fiat_transition_mechanism__composite_overdetermination_reading, wage_earners, payer,
    organized, biographical, constrained, national).

% Pensioners, bondholders and households holding nominal claims. They lend at nominal rates and are repaid in money whose value depends on future issuance, so every unanticipated inflation transfers real wealth from them to the issuer and to debtors. They can index, shorten duration or move to equity, but only inside markets that price the same risk they face.
narrative_ontology:constraint_stakeholder(gold_fiat_transition_mechanism__composite_overdetermination_reading, fixed_income_savers, payer,
    moderate, biographical, constrained, national).

% Sovereigns and firms outside the reserve currency that borrow in dollars because trade and cross-border credit are dollar-denominated. They get deep capital-market access in booms and cheap import finance; they bear imported inflation, valuation effects on their liabilities, and sudden-stop adjustment when funding reverses, with domestic autonomy bounded by dollar obligations. Borrowing in local currency is costly and matching assets to liabilities is hard, so exit is constrained.
narrative_ontology:constraint_stakeholder(gold_fiat_transition_mechanism__composite_overdetermination_reading, peripheral_dollar_debtor_economies, payer,
    organized, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(gold_fiat_transition_mechanism__composite_overdetermination_reading, peripheral_dollar_debtor_economies, beneficiary).

% Central banks and dollar-balance holders whose claims were convertible into gold under the Bretton Woods gold-exchange arrangement and who were told in August 1971 that convertibility was suspended without their consent. They would have objected to losing redemption rights and to bearing the adjustment costs of reserve-country deficits. They hold institutional standing but no seat in the issuance decision, and they are trapped because their claims must be held somewhere and alternative reserve assets are thinner.
narrative_ontology:constraint_stakeholder(gold_fiat_transition_mechanism__composite_overdetermination_reading, foreign_dollar_claimants, excluded,
    institutional, biographical, trapped, global).

% Economists, historians and central bank researchers who reconstruct the causal structure of the transition from archival, econometric and diplomatic evidence. They produce the competing accounts that this constraint is one of; they gain standing from the accounts they advance and lose it when their causal attributions fail on the evidence. They neither collect seigniorage nor pay the inflation tax, though their accounts shape how the other seats understand their own positions.
narrative_ontology:constraint_stakeholder(gold_fiat_transition_mechanism__composite_overdetermination_reading, monetary_historians_and_policy_interpreters, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(gold_fiat_transition_mechanism__composite_overdetermination_reading, diffuse).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides one unit of account, a final settlement asset, and a lender-of-last-resort backstop so that payments, contracts and tax obligations clear without each party assaying metal, and so that liquidity can be supplied countercyclically when private credit contracts.
% TRANSFER_FUNCTION: Moves purchasing power from money holders, wage earners and nominal creditors toward the issuing sovereign and the banks that create credit first, through seigniorage, inflation erosion of nominal claims and the deposit-creation franchise, partly offset by the stabilization the same institutions supply.
% ABSENT_VOICES: Foreign dollar claimants, who held redemption rights under Bretton Woods and were not consulted when convertibility was suspended, are still structurally excluded from the issuance arrangement. Working populations whose bargaining position the shift eroded are present only through national politics, never through the money-creation apparatus.
% DISAPPEARANCE_RATIONALE: Credit contracts, tax systems, bank balance sheets and global trade settlement are all denominated in what the arrangement issues; its overnight removal would force re-denomination, a return to commodity or private settlement, and the loss of the lender-of-last-resort function. By contrast, the disappearance of the 1971 marker alone would change little, which is precisely the reading's point: the marker is not the constraint.
% FOUNDING_PROBLEM: Under a commodity anchor the money supply was hostage to the physical availability of the reserve asset and to foreign holders' redemption claims, producing recurring deflationary panics and gold drains that forced pro-cyclical contraction; the arrangement was meant to reconcile fixed external prices with domestic stabilization.
% FOUNDING_PROBLEM_CORROBORATION: No single authority attests it. Central bank histories and treasury records attest the drain-and-contraction problem from the policy side; independent monetary historians and international political economy scholars attest that convertibility had already eroded before 1971; hard-money economists dispute that the problem was solved at all, arguing it was relocated rather than resolved. The Nixon-era official justification is the least reliable attestation because it is the benefiting party's account.
narrative_ontology:disappearance_verdict(gold_fiat_transition_mechanism__composite_overdetermination_reading, world_rearranges).
narrative_ontology:founding_problem_status(gold_fiat_transition_mechanism__composite_overdetermination_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(gold_fiat_transition_mechanism__composite_overdetermination_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(gold_fiat_transition_mechanism__composite_overdetermination_reading, 'none', 1).
narrative_ontology:epsilon_provenance(gold_fiat_transition_mechanism__composite_overdetermination_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(gold_fiat_transition_mechanism__composite_overdetermination_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(gold_fiat_transition_mechanism__composite_overdetermination_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(gold_fiat_transition_mechanism__composite_overdetermination_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.55: the arrangement demonstrably transfers real resources (seigniorage, inflation erosion of nominal claims, first-receiver advantage in credit creation) while also supplying settlement, liquidity and backstop services that would be costly to reproduce. An account finding no extraction would have to ignore the transfer evidence; one finding near-total extraction would have to ignore the settlement function. Suppression is 0.55 because compliance is secured by law and tax rather than force: legal-tender status, the requirement that taxes be paid in the issued unit, prudential and capital regulation, and the exclusion of rival settlement media. Theater is 0.32: the ritual retelling of a discrete 1971 break does real legitimating work, but the underlying enforcement is functional. Accessibility collapse (0.62) records that commodity settlement, private competing currencies and dollarization are heavily but not fully foreclosed; resistance (0.45) records hard-money movements, crypto, labor and peripheral protest, and heterodox economics. All temporal series share one grid (1944, 1960, 1971, 1980, 2000, 2024) so no metric is sampled on a different schedule: extractiveness rises from 0.30 at Bretton Woods to 0.58 at the peak of financialization and settles at 0.55; the theater ratio peaks at 0.42 in 1971, exactly where the marker claim predicts the ritual event should concentrate, then declines as the arrangement becomes ordinary; suppression requirement peaks at 0.65 in 1971 (wage-price controls, capital controls, convertibility crisis management), falls to 0.45 by 2000 as capital-account liberalization replaced direct controls with market discipline, and rises to 0.55 after 2008 as macroprudential regulation, sanctions infrastructure and digital-payment surveillance matured. The pattern is drift with a mid-period suppression trough, not a cycle: enforcement technology changed from administrative controls to market-based and prudential mechanisms rather than oscillating.
 *
 * PERSPECTIVAL GAP:
 *   From the issuer's seat the arrangement is a public good supplied at the cost of external deficits and political constraint; from the wage earner's and saver's seats the same arrangement is an inflation conveyor that pays them late; from the peripheral borrower's seat it is a liability machine whose terms tighten exactly when they cannot be met. The foreign claimant seat is the sharp case: institutional standing with no exit and no voice, so its computed position will look targeted despite its formal power. The engine computes these per-seat readings from power and exit; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   The issuer is the structural beneficiary (seigniorage, debt erosion) with arbitrage-grade freedom to redesign terms, so its d sits near the beneficiary end. Commercial banks are beneficiaries too but constrained inside the reserve network, so they sit nearer the middle than the issuer. Fiscal authorities benefit and are mobile across the tax-borrow-inflate mix. Wage earners, nominal savers and peripheral dollar borrowers are targets: they receive money late, hold liabilities denominated in the issuer's unit, and face constrained exit, so their d sits near the target end. Foreign dollar claimants separate power from directionality: institutional capacity, trapped exit, no seat in the decision, so effective extraction is high despite standing. The observer seat is analytical and should not receive a directional value. Beneficiary and victim declarations are the structural source; the derivation is the engine's. The receipt surface is authored as diffuse because each strand of the transition delivered its gains to a different seat - naming one would smuggle the unified-transition account back in. Fixing cost is omitted because, on this account, there is no single constraint to fix, so no single cost class is established.
 *
 * MANDATROPHY ANALYSIS:
 *   The risk this constraint is built to avoid is mislabeling: calling the fiat order pure coordination because money works, or pure extraction because inflation transfers wealth. The structural facts cut both ways inside one arrangement: active enforcement is required, real settlement services are delivered, beneficiaries and victims are both identifiable, and their positions differ by seat. That is the hybrid case, and the classification should record a coordination function with asymmetric extraction rather than resolve it by rhetoric. The genealogy interview is where mandatrophy is exposed: the founding problem is contested rather than live or dead. The reserve issuer's drain problem is solved; the discipline problem is not. A dead status with a world-rearranging verdict would have flagged a zombie arrangement, and the honest answer being contested is itself the measurement: the parties cannot agree what the arrangement was for, because on this account there was never one founding problem but several.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_singularity,
    'Does a single constraint, the gold-fiat transition mechanism, exist at all, or is the label an aggregate over structurally distinct changes (convertibility closure, telecom-driven capital mobility, labor bargaining shift, legal-tender maturation) that each have their own beneficiaries and their own epsilon?',
    'Process-tracing decomposition: measure each strand''s independent effect and beneficiary set; if changing the observable changes epsilon for a strand, apply the epsilon-invariance test and write separate constraints linked in one family.',
    'If the kernel is an aggregate, all three readings are readings of different objects, and the sibling readings misattribute causality to a non-existent unified transition; if a single mechanism survives decomposition, this reading is falsified and the siblings are vindicated.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_singularity, conceptual, 'Whether the transition is one constraint or an aggregate label over several.').

omega_variable(
    causal_weight_of_convertibility_closure,
    'What independent causal contribution did the 15 August 1971 suspension of gold convertibility make, net of pre-existing capital flows, peg erosion and legal-tender enforcement?',
    'Event study around 1971 on eurodollar growth, cross-rate realignments, capital-control changes and reserve composition; compare against counterfactual revaluation scenarios that preserved a nominal peg.',
    'Near-zero weight supports this reading and undercuts accounts that locate the transition at the closure; substantial weight restores those accounts.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(causal_weight_of_convertibility_closure, empirical, 'Where the readings disagree: causal weight of the 1971 decision versus gradual structure.').

omega_variable(
    distributional_incidence_heterogeneity,
    'Did the converging changes have offsetting distributional effects (workers losing bargaining power while debtor states gained fiscal room and banks gained franchise value), so that no single seat captures the transition?',
    'Incidence accounting across real wages, seigniorage receipts, bank profits and sovereign fiscal space, attributed strand by strand rather than to the transition as a whole.',
    'Determines directionality and whether receipt of gains is genuinely diffuse; if one seat dominates on every strand, the no-single-beneficiary claim weakens toward an extraction account.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(distributional_incidence_heterogeneity, empirical, 'Whether the strands'' distributional effects cancel or concentrate.').

omega_variable(
    legal_tender_vs_convention,
    'How much of the post-1971 order rests on legal-tender and tax-acceptance enforcement versus network convention and habit?',
    'Natural experiments: demonetization episodes, dollarization, crypto adoption and tax-refusal cases where the legal requirement was tested against convention.',
    'Sets suppression''s true level and decides whether the arrangement is enforced or merely accepted; a high convention share would lower effective suppression and raise the accessibility of alternatives.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(legal_tender_vs_convention, empirical, 'Enforcement versus convention as the source of monetary compliance.').

omega_variable(
    authority_framing_ambiguity,
    'Is authority over this kernel best framed as expertise (a credentialled profession adjudicating evidence) or as distributed (no adjudicating authority, competing schools producing incompatible readings)?',
    'Examine whether the profession''s consensus mechanisms resolve causal disputes about 1971 or merely coexist; the two framings yield different commitment-system structure (an interpretive layer present versus structurally brittle).',
    'Under expertise framing an interpretive layer absorbs drift; under distributed framing each reading stands or falls on its own evidence with no buffer.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(authority_framing_ambiguity, conceptual, 'Commitment-system framing under-determination: expertise versus distributed authority.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(gold_fiat_transition_mechanism__composite_overdetermination_reading, 1944, 2024).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(gold_tr_t1944, gold_fiat_transition_mechanism__composite_overdetermination_reading, theater_ratio, 1944, 0.2).
narrative_ontology:measurement(gold_tr_t1960, gold_fiat_transition_mechanism__composite_overdetermination_reading, theater_ratio, 1960, 0.28).
narrative_ontology:measurement(gold_tr_t1971, gold_fiat_transition_mechanism__composite_overdetermination_reading, theater_ratio, 1971, 0.42).
narrative_ontology:measurement(gold_tr_t1980, gold_fiat_transition_mechanism__composite_overdetermination_reading, theater_ratio, 1980, 0.35).
narrative_ontology:measurement(gold_tr_t2000, gold_fiat_transition_mechanism__composite_overdetermination_reading, theater_ratio, 2000, 0.3).
narrative_ontology:measurement(gold_tr_t2024, gold_fiat_transition_mechanism__composite_overdetermination_reading, theater_ratio, 2024, 0.32).

% Extraction over time
narrative_ontology:measurement(gold_be_t1944, gold_fiat_transition_mechanism__composite_overdetermination_reading, base_extractiveness, 1944, 0.3).
narrative_ontology:measurement(gold_be_t1960, gold_fiat_transition_mechanism__composite_overdetermination_reading, base_extractiveness, 1960, 0.38).
narrative_ontology:measurement(gold_be_t1971, gold_fiat_transition_mechanism__composite_overdetermination_reading, base_extractiveness, 1971, 0.45).
narrative_ontology:measurement(gold_be_t1980, gold_fiat_transition_mechanism__composite_overdetermination_reading, base_extractiveness, 1980, 0.55).
narrative_ontology:measurement(gold_be_t2000, gold_fiat_transition_mechanism__composite_overdetermination_reading, base_extractiveness, 2000, 0.58).
narrative_ontology:measurement(gold_be_t2024, gold_fiat_transition_mechanism__composite_overdetermination_reading, base_extractiveness, 2024, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(gold_su_t1944, gold_fiat_transition_mechanism__composite_overdetermination_reading, suppression_requirement, 1944, 0.55).
narrative_ontology:measurement(gold_su_t1960, gold_fiat_transition_mechanism__composite_overdetermination_reading, suppression_requirement, 1960, 0.58).
narrative_ontology:measurement(gold_su_t1971, gold_fiat_transition_mechanism__composite_overdetermination_reading, suppression_requirement, 1971, 0.65).
narrative_ontology:measurement(gold_su_t1980, gold_fiat_transition_mechanism__composite_overdetermination_reading, suppression_requirement, 1980, 0.52).
narrative_ontology:measurement(gold_su_t2000, gold_fiat_transition_mechanism__composite_overdetermination_reading, suppression_requirement, 2000, 0.45).
narrative_ontology:measurement(gold_su_t2024, gold_fiat_transition_mechanism__composite_overdetermination_reading, suppression_requirement, 2024, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(gold_fiat_transition_mechanism__composite_overdetermination_reading, global_infrastructure).
narrative_ontology:affects_constraint(gold_fiat_transition_mechanism__composite_overdetermination_reading, gold_fiat_transition_mechanism__automatic_constraint_reading).
narrative_ontology:affects_constraint(gold_fiat_transition_mechanism__composite_overdetermination_reading, gold_fiat_transition_mechanism__creditor_discipline_reading).

% DUAL FORMULATION NOTE:
% Kernel gold_fiat_transition_mechanism decomposes into readings that share a referent but differ in epsilon, beneficiary structure and causal location: automatic_constraint_reading (material to institutional swap), creditor_discipline_reading (creditor veto to reserve-issuer power), composite_overdetermination_reading (multi-causal convergence with the closure as marker). These are not one constraint seen from three angles: if the composite reading holds, the kernel is itself an aggregate label (see omega kernel_singularity) and each sibling's epsilon is measured over a partly different object.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

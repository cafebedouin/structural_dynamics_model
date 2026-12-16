% ============================================================================
% CONSTRAINT STORY: dollar_gold_convertibility__strict_convertibility_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_dollar_gold_convertibility__strict_convertibility_reading, []).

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
 *   constraint_id: dollar_gold_convertibility__strict_convertibility_reading
 *   human_readable: Article IV Gold Convertibility Obligation (Strict Reading)
 *   domain: international political economy / monetary history / international law
 *
 * SUMMARY:
 *   Under the strict convertibility reading, Article IV of the IMF Articles
 *   of Agreement is not a policy convenience but a binding legal obligation:
 *   the United States, as reserve issuer, must redeem foreign monetary
 *   authorities' dollar balances in gold at $35 an ounce on demand, and must
 *   therefore order domestic monetary and fiscal policy to that obligation
 *   rather than the reverse. On this reading the United States is the
 *   constrained party rather than the privileged one: creditor central banks
 *   hold enforceable claims, and each increment of U.S. inflation is a
 *   partial default on them. The obligation is administered by the very
 *   authority it binds, which is why its interpretation and its enforcement
 *   cannot be separated.
 *
 * KEY AGENTS:
 *   - us_monetary_authorities: Primary target and administrator (institutional/constrained) â runs the gold window and bears the obligation
 *   - gold_creditor_central_banks: Primary beneficiary (institutional/arbitrage) â holds enforceable conversion claims and exercises them at discretion
 *   - bundesbank_reserve_holders: Secondary beneficiary (institutional/constrained) â holds dollars for security reasons and does not exercise the claim
 *   - us_domestic_labor: Target (powerless/trapped) â bears the deflationary adjustment the obligation requires
 *   - private_dollar_holders: Excluded (moderate/constrained) â no conversion right; the window is open only to monetary authorities
 *   - imf_legal_interpreters: Analytical observer (analytical/analytical) â interprets Article IV and fixes the obligation's meaning
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(dollar_gold_convertibility__strict_convertibility_reading, 0.72).
domain_priors:suppression_score(dollar_gold_convertibility__strict_convertibility_reading, 0.68).
domain_priors:theater_ratio(dollar_gold_convertibility__strict_convertibility_reading, 0.55).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(dollar_gold_convertibility__strict_convertibility_reading, extractiveness, 0.72).
narrative_ontology:constraint_metric(dollar_gold_convertibility__strict_convertibility_reading, suppression_requirement, 0.68).
narrative_ontology:constraint_metric(dollar_gold_convertibility__strict_convertibility_reading, theater_ratio, 0.55).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(dollar_gold_convertibility__strict_convertibility_reading, accessibility_collapse, 0.52).
narrative_ontology:constraint_metric(dollar_gold_convertibility__strict_convertibility_reading, resistance, 0.64).

% --- Constraint claim ---
narrative_ontology:constraint_claim(dollar_gold_convertibility__strict_convertibility_reading, tangled_rope).
narrative_ontology:human_readable(dollar_gold_convertibility__strict_convertibility_reading, "Article IV Gold Convertibility Obligation (Strict Reading)").
narrative_ontology:topic_domain(dollar_gold_convertibility__strict_convertibility_reading, "international political economy / monetary history / international law").

domain_priors:requires_active_enforcement(dollar_gold_convertibility__strict_convertibility_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(dollar_gold_convertibility__strict_convertibility_reading, '9d19b104-3dde-40c3-bb5f-209545c6d944').
narrative_ontology:cs_kernel_codification('9d19b104-3dde-40c3-bb5f-209545c6d944', fixed_text).
narrative_ontology:cs_authority_grounding('9d19b104-3dde-40c3-bb5f-209545c6d944', lineage).
narrative_ontology:cs_interpretation_layer_present('9d19b104-3dde-40c3-bb5f-209545c6d944').
narrative_ontology:cs_reading_relation('9d19b104-3dde-40c3-bb5f-209545c6d944', dollar_gold_convertibility__policy_flexible_reading, forecloses).
narrative_ontology:cs_reading_relation('9d19b104-3dde-40c3-bb5f-209545c6d944', dollar_gold_convertibility__triffin_structural_reading, coexists_with).
narrative_ontology:cs_axiom('9d19b104-3dde-40c3-bb5f-209545c6d944', foundational, redemption_right_unconditional_on_issuer_domestic_conditions).
narrative_ontology:cs_axiom_status(redemption_right_unconditional_on_issuer_domestic_conditions, holdable).
narrative_ontology:cs_axiom_grounding('9d19b104-3dde-40c3-bb5f-209545c6d944', redemption_right_unconditional_on_issuer_domestic_conditions, conventional).
narrative_ontology:cs_axiom('9d19b104-3dde-40c3-bb5f-209545c6d944', foundational, legal_obligation_survives_systemic_unsustainability).
narrative_ontology:cs_axiom_status(legal_obligation_survives_systemic_unsustainability, holdable).
narrative_ontology:cs_axiom_grounding('9d19b104-3dde-40c3-bb5f-209545c6d944', legal_obligation_survives_systemic_unsustainability, deontological).
narrative_ontology:cs_reference_frame('9d19b104-3dde-40c3-bb5f-209545c6d944', article_iv_par_value_redemption).
narrative_ontology:cs_drift_state('9d19b104-3dde-40c3-bb5f-209545c6d944', post_second_amendment_fiat_era, gap(codification_collapse, severe, true)).
narrative_ontology:cs_created_at('9d19b104-3dde-40c3-bb5f-209545c6d944', '').
narrative_ontology:cs_kernel_id(dollar_gold_convertibility__strict_convertibility_reading, dollar_gold_convertibility).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(dollar_gold_convertibility__strict_convertibility_reading, gold_creditor_central_banks).
narrative_ontology:constraint_beneficiary(dollar_gold_convertibility__strict_convertibility_reading, bundesbank_reserve_holders).
narrative_ontology:constraint_victim(dollar_gold_convertibility__strict_convertibility_reading, us_monetary_authorities).
narrative_ontology:constraint_victim(dollar_gold_convertibility__strict_convertibility_reading, us_domestic_labor).
narrative_ontology:constraint_vindicates(dollar_gold_convertibility__strict_convertibility_reading, article_iv_redemption_right_doctrine).
narrative_ontology:constraint_vindicates(dollar_gold_convertibility__strict_convertibility_reading, reserve_currency_discipline_thesis).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the gold window at $35 an ounce and sets monetary policy in the shadow of that window. Every increment of domestic credit expansion is a partial claim on the gold stock, and every creditor conversion is a visible reserve loss. They hold the pen that interprets the obligation while also bearing it, which is the tension at the center of their position. Their exit is constrained rather than open: they can devalue against gold, deflate, or abrogate, and each route is costly in a different currency.
narrative_ontology:constraint_stakeholder(dollar_gold_convertibility__strict_convertibility_reading, us_monetary_authorities, payer,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(dollar_gold_convertibility__strict_convertibility_reading, us_monetary_authorities, agenda_setter).

% Hold dollar balances they can present for gold at par, and use that option as leverage over U.S. policy. They set no policy themselves, but their conversion decisions discipline the issuer. They are simultaneously dependent on the dollar system for their own export markets and reserve stability, so full exercise of the claim is self-undermining. Their exit into gold is genuinely available, which is what makes them the seat that collects.
narrative_ontology:constraint_stakeholder(dollar_gold_convertibility__strict_convertibility_reading, gold_creditor_central_banks, beneficiary,
    institutional, generational, arbitrage, global).

% Accumulate dollar reserves through trade surpluses but are constrained from converting them by security dependence and by fear of destroying the reserve system they sit inside. They benefit from the discipline on U.S. inflation without exercising the claim, and their benefit is contingent on someone else exercising it. Their exit is constrained, unlike the creditor central banks that convert.
narrative_ontology:constraint_stakeholder(dollar_gold_convertibility__strict_convertibility_reading, bundesbank_reserve_holders, beneficiary,
    institutional, generational, constrained, global).

% Bears the adjustment the obligation requires: when convertibility binds, demand growth slows and unemployment rises before wages do. It has no seat at the gold window, no conversion right, and no formal voice in the obligation's interpretation. Its exit options are effectively none within the currency, and its time horizon is a working life rather than the system's duration.
narrative_ontology:constraint_stakeholder(dollar_gold_convertibility__strict_convertibility_reading, us_domestic_labor, payer,
    powerless, biographical, trapped, national).

% Hold dollar claims with no conversion right at all: the gold window is open only to foreign monetary authorities. They bear the depreciation risk of the reserve currency without holding the option that protects official holders. They would object to the asymmetry of the conversion right, but they are not in the room where it is interpreted.
narrative_ontology:constraint_stakeholder(dollar_gold_convertibility__strict_convertibility_reading, private_dollar_holders, excluded,
    moderate, biographical, constrained, global).

% Read Article IV and its predecessor provisions and issue interpretations that member states treat as authoritative. They neither collect from nor pay into the system, but their interpretation is where the obligation's meaning lives. Their exit is analytical: they can adopt a different reading within the same text.
narrative_ontology:constraint_stakeholder(dollar_gold_convertibility__strict_convertibility_reading, imf_legal_interpreters, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(dollar_gold_convertibility__strict_convertibility_reading, gold_creditor_central_banks).
narrative_ontology:fixing_cost_class(dollar_gold_convertibility__strict_convertibility_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a single, legally anchored unit of account and settlement asset for cross-border trade and payments, so that contracts, reserves, and exchange rates do not have to be renegotiated bilaterally for every transaction.
% TRANSFER_FUNCTION: Moves adjustment discipline from creditor surplus nations to the reserve issuer: the United States is expected to restrain domestic credit creation to preserve the gold value of dollar balances held abroad, while creditor central banks accumulate claims convertible into U.S. gold reserves.
% ABSENT_VOICES: Private dollar holders and the populations of non-reserve, non-creditor countries have no conversion right and no seat at the gold window; U.S. domestic labor bears the adjustment without being party to the obligation; the U.S. Congress fixes the gold price but is not part of day-to-day enforcement. If present, they would demand a symmetric adjustment mechanism, which the system did not contain.
% DISAPPEARANCE_RATIONALE: If the convertibility obligation vanished, creditor central banks would lose the enforceable claim that anchors their reserve policy, the United States would regain domestic policy discretion, and the par-value system that priced cross-border trade would have to be replaced by floating rates or a new reserve asset. The 1971-1973 transition is the natural experiment: rates floated, the gold price rose severalfold, and the IMF's role shifted from par-value administration to surveillance.
% FOUNDING_PROBLEM: The 1930s monetary disorder: competitive devaluations, exchange controls, bilateral clearing arrangements, and the collapse of the gold bloc, which together strangled trade and blocked postwar reconstruction finance.
% FOUNDING_PROBLEM_CORROBORATION: Creditor central banks and the French Treasury attest that the problem is live and that convertibility is the only enforceable check on reserve-currency inflation. U.S. Treasury and Federal Reserve officials attest that the problem was solved by other means and that the obligation has become a constraint on legitimate domestic policy. Independent testimony (Triffin's Yale lectures, the IMF's own 1969 SDR work) supports the view that the gold-anchor solution was obsolete by the late 1960s. No party outside the creditor beneficiary set attests that gold redemption itself remains the appropriate solution.
narrative_ontology:disappearance_verdict(dollar_gold_convertibility__strict_convertibility_reading, world_rearranges).
narrative_ontology:founding_problem_status(dollar_gold_convertibility__strict_convertibility_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(dollar_gold_convertibility__strict_convertibility_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(dollar_gold_convertibility__strict_convertibility_reading, 'none', 1).
narrative_ontology:epsilon_provenance(dollar_gold_convertibility__strict_convertibility_reading, 0.72, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(dollar_gold_convertibility__strict_convertibility_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(dollar_gold_convertibility__strict_convertibility_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(dollar_gold_convertibility__strict_convertibility_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Claimed type is tangled_rope: the obligation does real coordination work (one par-value system for trade and payments) while distributing its costs asymmetrically, and it cannot persist without active enforcement (gold-window operations, the London Gold Pool, capital controls, moral suasion). The metrics are authored independently of that claim. Extractiveness is 0.72 because the obligation's cost lands on U.S. policy space and, through it, on U.S. labor. Suppression is 0.68 because the constraint forecloses alternatives (devaluation, fiscal expansion) rather than merely pricing them. Theater ratio is 0.55 at the end of the interval because after the 1968 two-tier market the window's continued operation was largely ceremonial while the legal obligation remained formally intact. Accessibility collapse 0.52 and resistance 0.64 describe a constraint with real but eroding alternatives (the United States could and did abrogate) and real opposition (U.S. officials publicly rejected the discipline while French officials demanded it). All temporal series share one time grid so each metric is authored at every examined point.
 *
 * PERSPECTIVAL GAP:
 *   From the creditor central bank's seat the obligation is a property right, a contract the issuer must perform. From the U.S. Treasury's seat the same obligation is a constraint on the only instrument capable of managing domestic employment, and performance is discretionary in practice even where it is mandatory in law. From U.S. labor's seat the obligation is invisible as law and visible only as the unemployment rate. The engine computes these per-seat divergences from the structural data; this story does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   The beneficiary and victim declarations do the work. Creditor central banks hold claims that cost them nothing to hold and can be exercised at their discretion, so they sit near the beneficiary end, pulled toward symmetric only by their dependence on the dollar system's continued function. The U.S. monetary authorities are named as victims because the obligation binds the policy they administer, and their exit is constrained rather than open, so they sit near the target end. U.S. domestic labor is furthest toward the target end: no conversion right, no seat at the window, and the adjustment borne as slower demand growth and higher unemployment. No directionality overrides are declared: the derivation already separates the two institutional seats by exit options (arbitrage versus constrained), which is the structural difference an override would otherwise have to supply.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate question is whether the convertibility obligation still serves the problem it was created for, or whether it persists as a discipline device whose beneficiaries are no longer the participants it coordinates. Under the strict reading it is the former: the obligation is the system's anchor, and its beneficiaries are the parties whose claims make the anchor credible. The classification prevents mislabeling in both directions. Reading the gold window as pure extraction would ignore that it coordinated a real payments system for a generation. Reading it as pure coordination would ignore that its costs were assigned to a party that had not consented to bear them and that eventually repudiated them. The receipt surface is authored accordingly: gain_flow names gold_creditor_central_banks, the seat the discipline accrues to, and fixing_cost is prohibitive, because restoring an enforceable gold obligation would require the issuer to accept the deflation it rejected, which is why the constraint ended by abrogation rather than reform.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location_strict_vs_flexible,
    'Does Article IV''s convertibility obligation bind the issuer unconditionally, or is it conditioned on domestic economic stability?',
    'Textual and preparatory-work analysis of Article IV, plus the record of IMF Legal Department interpretations and member-state practice at the gold window from 1947 to 1971.',
    'If the conditional reading is correct, the United States is a discretionary liquidity provider rather than a constrained issuer, it leaves the victim set, and extractiveness from U.S. policy space is substantially lower.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location_strict_vs_flexible, conceptual, 'Where the disagreement among readings of this kernel is located: the conditionality of the redemption obligation.').

omega_variable(
    structural_unsustainability_of_the_obligation,
    'Could any policy mix have sustained the obligation, given that reserve supply required U.S. deficits that necessarily outran gold cover?',
    'Ratios of U.S. gold stock to short-term foreign dollar liabilities from 1950 to 1971, plus counterfactuals with a higher gold price or an SDR-based reserve asset.',
    'If no policy mix could have sustained it, the extractiveness measured here is a design property rather than a party''s choice, and assigning the cost to the United States is structurally arbitrary rather than a fair allocation of an obligation.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(structural_unsustainability_of_the_obligation, empirical, 'Whether the obligation was sustainable under any feasible policy.').

omega_variable(
    legal_bindingness_without_remedy,
    'How binding was the obligation in fact, given that only foreign monetary authorities could convert, no court could enforce the right, and the IMF had no sanction short of the issuer''s own consent?',
    'Comparative study of conversion requests (France 1965-1968, Switzerland), IMF consultations under Article VIII, and the absence of any adjudication.',
    'If the obligation bound through reciprocity and reputation rather than legal remedy, suppression is lower than the strict reading asserts, and the constraint is closer to a coordination equilibrium than to legal coercion.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(legal_bindingness_without_remedy, empirical, 'The gap between the obligation''s legal formality and its enforceability.').

omega_variable(
    creditor_net_benefit_ambiguity,
    'Did creditor nations benefit on net from the discipline imposed on the United States, given that U.S. deflation would have contracted their export markets and that their dollar holdings were themselves at risk?',
    'Counterfactual analysis of creditor export performance under U.S. adjustment in 1968-1971, plus the revealed preference of creditor central banks that did not cash out their claims even when they could.',
    'If creditors were net-constrained too, the beneficiary set is smaller than the strict reading asserts and the creditor seat''s directionality moves toward symmetric.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(creditor_net_benefit_ambiguity, empirical, 'Whether creditors actually collected from the obligation or merely held it.').

omega_variable(
    us_policy_constraint_attribution,
    'Did convertibility actually bind U.S. domestic policy, or was U.S. policy expansionary throughout, with the obligation servicing only balance-of-payments accounting?',
    'Federal Reserve records and FOMC minutes from 1965 to 1971, plus comparison of U.S. inflation with that of other reserve-holding nations over the same period.',
    'If the obligation did not bind, the high extractiveness authored for U.S. policy space is a claim about what was foreclosed rather than what was chosen, and the U.S. victim declaration is weaker than it reads.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(us_policy_constraint_attribution, empirical, 'Whether the constraint actually constrained the policy it is said to extract from.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(dollar_gold_convertibility__strict_convertibility_reading, 1944, 1971).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(dollar_gold_convertibility_tr_t1944, dollar_gold_convertibility__strict_convertibility_reading, theater_ratio, 1944, 0.08).
narrative_ontology:measurement(dollar_gold_convertibility_tr_t1950, dollar_gold_convertibility__strict_convertibility_reading, theater_ratio, 1950, 0.12).
narrative_ontology:measurement(dollar_gold_convertibility_tr_t1958, dollar_gold_convertibility__strict_convertibility_reading, theater_ratio, 1958, 0.2).
narrative_ontology:measurement(dollar_gold_convertibility_tr_t1962, dollar_gold_convertibility__strict_convertibility_reading, theater_ratio, 1962, 0.28).
narrative_ontology:measurement(dollar_gold_convertibility_tr_t1968, dollar_gold_convertibility__strict_convertibility_reading, theater_ratio, 1968, 0.44).
narrative_ontology:measurement(dollar_gold_convertibility_tr_t1971, dollar_gold_convertibility__strict_convertibility_reading, theater_ratio, 1971, 0.55).

% Extraction over time
narrative_ontology:measurement(dollar_gold_convertibility_be_t1944, dollar_gold_convertibility__strict_convertibility_reading, base_extractiveness, 1944, 0.34).
narrative_ontology:measurement(dollar_gold_convertibility_be_t1950, dollar_gold_convertibility__strict_convertibility_reading, base_extractiveness, 1950, 0.42).
narrative_ontology:measurement(dollar_gold_convertibility_be_t1958, dollar_gold_convertibility__strict_convertibility_reading, base_extractiveness, 1958, 0.5).
narrative_ontology:measurement(dollar_gold_convertibility_be_t1962, dollar_gold_convertibility__strict_convertibility_reading, base_extractiveness, 1962, 0.58).
narrative_ontology:measurement(dollar_gold_convertibility_be_t1968, dollar_gold_convertibility__strict_convertibility_reading, base_extractiveness, 1968, 0.66).
narrative_ontology:measurement(dollar_gold_convertibility_be_t1971, dollar_gold_convertibility__strict_convertibility_reading, base_extractiveness, 1971, 0.72).

% Suppression requirement over time
narrative_ontology:measurement(dollar_gold_convertibility_su_t1944, dollar_gold_convertibility__strict_convertibility_reading, suppression_requirement, 1944, 0.22).
narrative_ontology:measurement(dollar_gold_convertibility_su_t1950, dollar_gold_convertibility__strict_convertibility_reading, suppression_requirement, 1950, 0.3).
narrative_ontology:measurement(dollar_gold_convertibility_su_t1958, dollar_gold_convertibility__strict_convertibility_reading, suppression_requirement, 1958, 0.4).
narrative_ontology:measurement(dollar_gold_convertibility_su_t1962, dollar_gold_convertibility__strict_convertibility_reading, suppression_requirement, 1962, 0.52).
narrative_ontology:measurement(dollar_gold_convertibility_su_t1968, dollar_gold_convertibility__strict_convertibility_reading, suppression_requirement, 1968, 0.62).
narrative_ontology:measurement(dollar_gold_convertibility_su_t1971, dollar_gold_convertibility__strict_convertibility_reading, suppression_requirement, 1971, 0.68).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(dollar_gold_convertibility__strict_convertibility_reading, resource_allocation).
narrative_ontology:affects_constraint(dollar_gold_convertibility__strict_convertibility_reading, dollar_gold_convertibility__policy_flexible_reading).
narrative_ontology:affects_constraint(dollar_gold_convertibility__strict_convertibility_reading, dollar_gold_convertibility__triffin_structural_reading).

% DUAL FORMULATION NOTE:
% The kernel dollar_gold_convertibility decomposes into three structurally distinct readings that differ in extractiveness, beneficiary/victim assignment, and type: the strict reading (binding obligation; the United States as constrained issuer; creditor claims enforceable), the policy-flexible reading (conditional obligation; the United States as discretionary provider), and the Triffin structural reading (unsustainable design; extraction as a systemic property rather than a party's choice). Each is authored as its own constraint per the epsilon-invariance principle; this file asserts only the strict reading.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

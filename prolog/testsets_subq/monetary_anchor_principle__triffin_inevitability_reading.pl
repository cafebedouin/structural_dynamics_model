% ============================================================================
% CONSTRAINT STORY: monetary_anchor_principle__triffin_inevitability_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_monetary_anchor_principle__triffin_inevitability_reading, []).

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
    narrative_ontology:measurement_basis/2,
    narrative_ontology:coordination_type/2,
    constraint_indexing:constraint_classification/3,
    narrative_ontology:constraint_stakeholder/7,
    narrative_ontology:stakeholder_non_agent/2,
    narrative_ontology:disappearance_verdict/2,
    narrative_ontology:founding_problem_status/2,
    narrative_ontology:stakeholder_gain_flow/2,
    narrative_ontology:fixing_cost_class/2,
    domain_priors:emerges_naturally/1,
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
 *   constraint_id: monetary_anchor_principle__triffin_inevitability_reading
 *   human_readable: The Triffin Dilemma: A Gold-Convertible Reserve Currency Is Structurally Self-Undermining
 *   domain: economic/political/international_finance
 *
 * SUMMARY:
 *   The Bretton Woods gold-exchange standard made the US dollar the world's
 *   reserve asset, convertible into gold at $35 an ounce. In 1960 Robert
 *   Triffin argued that the arrangement has no sustainable position: world
 *   reserve demand grows with trade, gold production cannot supply it, so the
 *   reserve center must run deficits that place more dollar claims abroad
 *   than it holds gold. Supply liquidity and convertibility becomes
 *   incredible; restrain the deficits and world liquidity contracts. This
 *   story is the inevitability reading of the monetary_anchor_principle
 *   kernel: the anchor was not abandoned because a policy was chosen badly,
 *   but because a commodity-convertible national reserve currency has no
 *   fixed point. The reading does not claim that August 15, 1971 was the only
 *   possible form of the break, only that some break was forced. The claim
 *   and the metrics are authored independently: extraction is low because the
 *   arrangement provided a genuine coordination service at modest direct cost
 *   while transferring real resources to the reserve center; suppression is
 *   substantial because the parity was defended with capital controls,
 *   gold-pool operations, and swap lines; and the type is claimed as mountain
 *   because no seat had power over the arithmetic.
 *
 * KEY AGENTS:
 *   - us_monetary_authorities: reserve issuer and defender of the parity (institutional/constrained) - receives seigniorage, carries the gold loss
 *   - dollar_reserve_holders: creditor central banks holding the claims (organized/constrained) - bear the devaluation risk and the collective-action trap
 *   - non_reserve_deficit_economies: adjustment bearers outside the center (moderate/constrained)
 *   - imf_par_value_administration: administrator and would-be reformer (institutional/constrained)
 *   - bretton_woods_parity_regime: the arrangement itself, non-agent payer (institutional/trapped)
 *   - triffin_analytical_seat: analytical observer seeing the full structure (analytical/analytical)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(monetary_anchor_principle__triffin_inevitability_reading, 0.18).
domain_priors:suppression_score(monetary_anchor_principle__triffin_inevitability_reading, 0.4).
domain_priors:theater_ratio(monetary_anchor_principle__triffin_inevitability_reading, 0.35).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(monetary_anchor_principle__triffin_inevitability_reading, extractiveness, 0.18).
narrative_ontology:constraint_metric(monetary_anchor_principle__triffin_inevitability_reading, suppression_requirement, 0.4).
narrative_ontology:constraint_metric(monetary_anchor_principle__triffin_inevitability_reading, theater_ratio, 0.35).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(monetary_anchor_principle__triffin_inevitability_reading, accessibility_collapse, 0.82).
narrative_ontology:constraint_metric(monetary_anchor_principle__triffin_inevitability_reading, resistance, 0.3).

% --- Constraint claim ---
narrative_ontology:constraint_claim(monetary_anchor_principle__triffin_inevitability_reading, mountain).
narrative_ontology:human_readable(monetary_anchor_principle__triffin_inevitability_reading, "The Triffin Dilemma: A Gold-Convertible Reserve Currency Is Structurally Self-Undermining").
narrative_ontology:topic_domain(monetary_anchor_principle__triffin_inevitability_reading, "economic/political/international_finance").

domain_priors:emerges_naturally(monetary_anchor_principle__triffin_inevitability_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(monetary_anchor_principle__triffin_inevitability_reading, 'f2a70a47-3a2a-48d7-a0a0-b7c8bc05f8de').
narrative_ontology:cs_kernel_codification('f2a70a47-3a2a-48d7-a0a0-b7c8bc05f8de', formalized).
narrative_ontology:cs_authority_grounding('f2a70a47-3a2a-48d7-a0a0-b7c8bc05f8de', practice).
narrative_ontology:cs_interpretation_layer_present('f2a70a47-3a2a-48d7-a0a0-b7c8bc05f8de').
narrative_ontology:cs_reading_relation('f2a70a47-3a2a-48d7-a0a0-b7c8bc05f8de', monetary_anchor_principle__punctuated_swap_reading, coexists_with).
narrative_ontology:cs_reading_relation('f2a70a47-3a2a-48d7-a0a0-b7c8bc05f8de', monetary_anchor_principle__overdetermined_composite_reading, influences).
narrative_ontology:cs_axiom('f2a70a47-3a2a-48d7-a0a0-b7c8bc05f8de', foundational, reserve_liquidity_and_gold_convertibility_are_incompatible).
narrative_ontology:cs_axiom_status(reserve_liquidity_and_gold_convertibility_are_incompatible, holdable).
narrative_ontology:cs_axiom_grounding('f2a70a47-3a2a-48d7-a0a0-b7c8bc05f8de', reserve_liquidity_and_gold_convertibility_are_incompatible, empirically_contingent).
narrative_ontology:cs_axiom('f2a70a47-3a2a-48d7-a0a0-b7c8bc05f8de', foundational, every_available_policy_traded_one_horn_for_the_other).
narrative_ontology:cs_axiom_status(every_available_policy_traded_one_horn_for_the_other, holdable).
narrative_ontology:cs_axiom_grounding('f2a70a47-3a2a-48d7-a0a0-b7c8bc05f8de', every_available_policy_traded_one_horn_for_the_other, instrumental).
narrative_ontology:cs_reference_frame('f2a70a47-3a2a-48d7-a0a0-b7c8bc05f8de', convertible_commodity_anchor).
narrative_ontology:cs_drift_state('f2a70a47-3a2a-48d7-a0a0-b7c8bc05f8de', post_1971_fiat_era, gap(practice_drift, severe, true)).
narrative_ontology:cs_created_at('f2a70a47-3a2a-48d7-a0a0-b7c8bc05f8de', '').
narrative_ontology:cs_kernel_id(monetary_anchor_principle__triffin_inevitability_reading, monetary_anchor_principle).

% --- Structural relationships ---
narrative_ontology:constraint_victim(monetary_anchor_principle__triffin_inevitability_reading, dollar_reserve_holders).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(monetary_anchor_principle__triffin_inevitability_reading, non_reserve_deficit_economies).
narrative_ontology:constraint_vindicates(monetary_anchor_principle__triffin_inevitability_reading, triffin_dilemma_hypothesis).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Issues the reserve currency, holds gold at $35 an ounce, and runs the payments deficits the rest of the world needs for reserves. It defends the parity with swap lines, foreign-currency bonds, capital controls, and pressure on allies while its gold stock falls relative to liabilities abroad. Every tool it has trades one failure mode for the other: adjust and world liquidity contracts, do not adjust and convertibility loses credibility. It receives whatever seigniorage the reserve role yields and carries the gold loss and the blame when the promise fails.
narrative_ontology:constraint_stakeholder(monetary_anchor_principle__triffin_inevitability_reading, us_monetary_authorities, agenda_setter,
    institutional, generational, constrained, global).

% Central banks in Europe and Japan hold dollar claims as reserves. They cannot all convert: the gold stock covers only a fraction of their combined claims. Asking for gold turns shared confidence into a run and accelerates the collapse; holding dollars means absorbing the devaluation risk. They are creditors whose only individual exit destroys the asset they hold, which is why conversion is a collective-action problem rather than a remedy.
narrative_ontology:constraint_stakeholder(monetary_anchor_principle__triffin_inevitability_reading, dollar_reserve_holders, payer,
    organized, generational, constrained, global).

% Countries outside the reserve center, such as the United Kingdom, France, and Italy in different phases, run payments deficits and are pressed by the system to deflate or devalue rather than to be financed. They hold reserves in the currency they compete against. Each parity change is negotiated under IMF scrutiny and market pressure, and the adjustment burden falls on them while the center runs the deficits that supply world liquidity.
narrative_ontology:constraint_stakeholder(monetary_anchor_principle__triffin_inevitability_reading, non_reserve_deficit_economies, payer,
    moderate, biographical, constrained, national).

% Administers par values, approves devaluations, and lends to deficit members. In 1969 it creates the SDR, an explicit attempt to supply reserves without depending on one country's deficits, conceding the dilemma in institutional form. Its own reserve asset is allocated in quantities too small to displace dollars, so it presupposes the anchor it cannot itself supply.
narrative_ontology:constraint_stakeholder(monetary_anchor_principle__triffin_inevitability_reading, imf_par_value_administration, agenda_setter,
    institutional, generational, constrained, global).

% The gold-exchange standard itself: par values, the $35 parity, the IMF charter. It is the arrangement that carries the contradiction, and it has no capacity to act or choose, which is why it is recorded as a non-agent. What it loses is its own legitimacy when conversion is suspended.
narrative_ontology:constraint_stakeholder(monetary_anchor_principle__triffin_inevitability_reading, bretton_woods_parity_regime, payer,
    institutional, generational, trapped, global).
narrative_ontology:stakeholder_non_agent(monetary_anchor_principle__triffin_inevitability_reading, bretton_woods_parity_regime).

% Tests reserve adequacy, models the liquidity-confidence tradeoff, and argues whether the 1971 break was arithmetic or policy. Triffin's 1960 warning, the gold-pool debates, and later economic history are produced from this seat. It can see the structure and cannot act on it.
narrative_ontology:constraint_stakeholder(monetary_anchor_principle__triffin_inevitability_reading, triffin_analytical_seat, observer,
    analytical, biographical, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(monetary_anchor_principle__triffin_inevitability_reading, us_monetary_authorities).
narrative_ontology:fixing_cost_class(monetary_anchor_principle__triffin_inevitability_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Supplied a growing world reserve base and a common unit of account for trade and payments after the war, when gold production alone could not meet reserve demand, and held parities stable enough to make long-distance trade, lending, and price quotation predictable.
% TRANSFER_FUNCTION: Moved real resources toward the reserve center: the United States financed deficits with liabilities redeemable at a fixed gold price while deficit countries outside the center absorbed adjustment through deflation and reserve loss. Reserve holders financed the center's liquidity provision and carried the devaluation risk of the claims that financed it.
% ABSENT_VOICES: Keynes's bancor plan is the structurally excluded alternative: it would have put liquidity creation in a multilateral institution and disciplined surplus as well as deficit countries, and it argued that a national-currency reserve base distributes adjustment unjustly. It lost at Bretton Woods and is not represented in the Articles. Also absent: developing economies trading in inconvertible currencies with no reserve-issuing seat, and future reserve holders whose claims the system was effectively pledging to more than one party at once.
% DISAPPEARANCE_RATIONALE: The anchor did vanish in stages, from the 1968 two-tier gold market to the August 1971 window closure and generalized floating in 1973, and the world rearranged: exchange rates floated, the eurodollar market expanded rapidly, the SDR survived as a minor asset, and the inflation and oil-price dynamics of the 1970s replaced parity discipline. Reserve holders revalued their claims, and the IMF charter was amended in 1976 to legalize the floating the anchor had prohibited.
% FOUNDING_PROBLEM: How to restore convertibility and multilateral trade after the war while providing enough reserves for a growing world economy, when gold alone could not supply them and no supranational money existed.
% FOUNDING_PROBLEM_CORROBORATION: The IMF's own 1969 SDR decision attests the liquidity half from inside the institutional structure but outside the reserve-center seat; Triffin's 1960 analysis and later economic history attest the structural diagnosis; the French central bank's gold demands attest the confidence half from a hostile seat. The reserve center attests that the problem was managed rather than dead, and whether floating rates plus elastic dollar reserves have solved it or merely relocated it is disputed among economists outside the benefiting parties.
narrative_ontology:disappearance_verdict(monetary_anchor_principle__triffin_inevitability_reading, world_rearranges).
narrative_ontology:founding_problem_status(monetary_anchor_principle__triffin_inevitability_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(monetary_anchor_principle__triffin_inevitability_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(monetary_anchor_principle__triffin_inevitability_reading, 'none', 1).
narrative_ontology:epsilon_provenance(monetary_anchor_principle__triffin_inevitability_reading, 0.18, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(monetary_anchor_principle__triffin_inevitability_reading_tests).

% OQ-194: diagnostic probe, NOT a gate. Failure here means the authored
% mountain claim diverges from the story's computed metrics (claim != actual
% is the DR core) -- contested/extractive territory, not a regression. Bars
% (E=<0.25, S=<0.05, AC>=0.85, R=<0.15) are hardcoded; recalibration -> OQ-48.
test(mountain_threshold_validation) :-
    config:param(extractiveness_metric_name, ExtMetricName),
    narrative_ontology:constraint_metric(monetary_anchor_principle__triffin_inevitability_reading, ExtMetricName, E),
    domain_priors:suppression_score(monetary_anchor_principle__triffin_inevitability_reading, S),
    E =< 0.25,
    S =< 0.05.

test(nl_profile_validation) :-
    domain_priors:emerges_naturally(monetary_anchor_principle__triffin_inevitability_reading),
    narrative_ontology:constraint_metric(monetary_anchor_principle__triffin_inevitability_reading, accessibility_collapse, AC),
    narrative_ontology:constraint_metric(monetary_anchor_principle__triffin_inevitability_reading, resistance, R),
    AC >= 0.85,
    R =< 0.15.

:- end_tests(monetary_anchor_principle__triffin_inevitability_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is 0.18 at the end of the interval: modest in absolute terms but rising steadily as foreign dollar liabilities grew from rough parity with the US gold stock around 1960 to several multiples of it by 1971, so reserve holders financed more of the center's deficits each year. Suppression is 0.40: the parity was maintained by US capital controls from 1963-65, the London Gold Pool from 1961-68, the two-tier gold market after 1968, swap lines and Roosa bonds, exchange controls abroad, and the August 1971 wage-price measures. Theater is 0.35: repeated official certitude about the $35 parity, gold-pool operations that publicized the vulnerability they defended, and the SDR as a substitute too small to matter. Accessibility collapse is 0.82: once the liabilities-to-gold ratio is understood, the sustainable policy set is nearly empty; raising the gold price, deflating, and creating a world central bank were all thinkable, and none simultaneously satisfied reserve demand and convertibility. Resistance is 0.30: almost nobody in 1960 advocated abandoning the anchor, and the French gold campaign, the SDR reformers, and Triffin himself resisted the dollar form rather than anchoring as such, which is why the resistance never proposed a workable alternative.
 *
 * PERSPECTIVAL GAP:
 *   From the issuer seat the arrangement is a burden: deficits forced on it, gold draining away, and the 'dollar overhang' blamed on it, so its own account is one of constraint rather than gain. From the reserve-holder seat the same arrangement is a promise that cannot be kept and a transfer of real resources that has already occurred. From the IMF seat it is a coordination success needing reform, and from the analytical seat it is a dilemma with no interior solution. The payer and agenda-setter seats therefore experience opposite valences of one structure, and the engine computes each seat's type from power and exit rather than from the authored claim.
 *
 * DIRECTIONALITY LOGIC:
 *   The issuer is the agenda setter with constrained exit: it is neither a declared beneficiary nor a declared victim, and its structural position is genuinely mixed, receiving seigniorage while bearing the gold loss and the credibility cost, so the derivation should place it near the middle rather than at either pole. Reserve holders are declared victims, pay the transfer, and hold constrained exit, which pushes them toward the target end; their inability to convert collectively without destroying the asset keeps them nearer the full-target end than their nominal power would suggest. Deficit economies are payers with constrained exit and moderate power. The IMF is an agenda setter whose exit is constrained by the membership it serves. The analytical seat is directionality-neutral by construction.
 *
 * MANDATROPHY ANALYSIS:
 *   The arrangement's mandate was to supply reserves and keep parities stable. By 1971 the reserve-supply half was no longer scarce and the parity half was unsustainable, yet the gold window survived on institutional inertia as a promise. Triffin diagnosed the mandate's death in 1960, eleven years before the formal end, which is exactly what a mandatrophy reading predicts. Classifying it as mountain rather than snare keeps the structural contradiction from being mislabeled as extraction, and rather than piton because the arrangement genuinely coordinated trade and payments until it broke, so its persistence was not merely theatrical. The R5 mismatch consumer is the relevant check: with the founding problem contested and the disappearance verdict world_rearranges there is no zombie/capture flag, since the arrangement did not persist after its problem was dead but was abandoned when the contradiction became undeniable.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    seigniorage_beneficiary_ambiguity,
    'Did the reserve-currency role make this a hybrid (the United States as beneficiary of seigniorage and cheap financing) rather than a no-beneficiary structural contradiction?',
    'Measure the yield spread between US foreign liabilities and US foreign assets, the seigniorage estimates in the economic-history literature, and the gold-pool transfers of official gold to private holders at below-market prices during 1961-68.',
    'If the reserve center captured substantial gains, the false-summit signature applies and the constraint would reclassify toward a coordination-plus-extraction reading; if the gains were small relative to the confidence costs, the structural reading stands.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(seigniorage_beneficiary_ambiguity, empirical, 'Whether structural necessity or reserve-center rent is the better account of the gold-exchange standard.').

omega_variable(
    counterfactual_policy_space,
    'Was there any feasible policy path (raising the gold price, coordinated adjustment, a world central bank, early floating) that could have sustained the anchor past 1971?',
    'Counterfactual economic-history modelling, plus the SDR experience as the world''s one natural experiment in supranational reserve creation.',
    'If a feasible path existed, the inevitability claim weakens and this reading drifts toward the overdetermined composite reading; if none did, the structural claim is strengthened.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(counterfactual_policy_space, conceptual, 'Whether the dilemma was genuinely binding or merely unaddressed.').

omega_variable(
    triffin_vs_composite_attribution,
    'How much of the 1971 break is attributable to the gold-exchange arithmetic versus the Vietnam-era fiscal expansion and rising capital mobility?',
    'Decompose 1965-71 outflows into inflationary and structural components, and compare with the 1958-60 outflows that occurred before the fiscal expansion.',
    'If the arithmetic alone generated the crisis, the inevitability reading stands; if the war deficits were decisive, the composite reading dominates.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(triffin_vs_composite_attribution, empirical, 'Causal attribution between the structural dilemma and contingent fiscal shocks.').

omega_variable(
    kernel_reading_identity,
    'Which reading of the monetary_anchor_principle kernel does this constraint instantiate, and what do sibling readings change?',
    'Compare against monetary_anchor_principle__punctuated_swap_reading and monetary_anchor_principle__overdetermined_composite_reading: each locates the transition in a different structure (a discrete decision, a multi-cause composite).',
    'The disagreement is located at the level of causal attribution to the transition, not at the level of observed facts (the window closed; gold convertibility ended).',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_identity, conceptual, 'Kernel-reading identity: triffin_inevitability_reading of monetary_anchor_principle.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(monetary_anchor_principle__triffin_inevitability_reading, 0, 27).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(mone_tr_t0, monetary_anchor_principle__triffin_inevitability_reading, theater_ratio, 0, 0.06).
narrative_ontology:measurement_basis(mone_tr_t0, observed).
narrative_ontology:measurement(mone_tr_t5, monetary_anchor_principle__triffin_inevitability_reading, theater_ratio, 5, 0.09).
narrative_ontology:measurement_basis(mone_tr_t5, observed).
narrative_ontology:measurement(mone_tr_t10, monetary_anchor_principle__triffin_inevitability_reading, theater_ratio, 10, 0.13).
narrative_ontology:measurement_basis(mone_tr_t10, observed).
narrative_ontology:measurement(mone_tr_t15, monetary_anchor_principle__triffin_inevitability_reading, theater_ratio, 15, 0.19).
narrative_ontology:measurement_basis(mone_tr_t15, observed).
narrative_ontology:measurement(mone_tr_t20, monetary_anchor_principle__triffin_inevitability_reading, theater_ratio, 20, 0.25).
narrative_ontology:measurement_basis(mone_tr_t20, observed).
narrative_ontology:measurement(mone_tr_t25, monetary_anchor_principle__triffin_inevitability_reading, theater_ratio, 25, 0.3).
narrative_ontology:measurement_basis(mone_tr_t25, observed).
narrative_ontology:measurement(mone_tr_t27, monetary_anchor_principle__triffin_inevitability_reading, theater_ratio, 27, 0.35).
narrative_ontology:measurement_basis(mone_tr_t27, observed).

% Extraction over time
narrative_ontology:measurement(mone_be_t0, monetary_anchor_principle__triffin_inevitability_reading, base_extractiveness, 0, 0.04).
narrative_ontology:measurement_basis(mone_be_t0, observed).
narrative_ontology:measurement(mone_be_t5, monetary_anchor_principle__triffin_inevitability_reading, base_extractiveness, 5, 0.06).
narrative_ontology:measurement_basis(mone_be_t5, observed).
narrative_ontology:measurement(mone_be_t10, monetary_anchor_principle__triffin_inevitability_reading, base_extractiveness, 10, 0.08).
narrative_ontology:measurement_basis(mone_be_t10, observed).
narrative_ontology:measurement(mone_be_t15, monetary_anchor_principle__triffin_inevitability_reading, base_extractiveness, 15, 0.11).
narrative_ontology:measurement_basis(mone_be_t15, observed).
narrative_ontology:measurement(mone_be_t20, monetary_anchor_principle__triffin_inevitability_reading, base_extractiveness, 20, 0.14).
narrative_ontology:measurement_basis(mone_be_t20, observed).
narrative_ontology:measurement(mone_be_t25, monetary_anchor_principle__triffin_inevitability_reading, base_extractiveness, 25, 0.16).
narrative_ontology:measurement_basis(mone_be_t25, observed).
narrative_ontology:measurement(mone_be_t27, monetary_anchor_principle__triffin_inevitability_reading, base_extractiveness, 27, 0.18).
narrative_ontology:measurement_basis(mone_be_t27, observed).

% Suppression requirement over time
narrative_ontology:measurement(mone_su_t0, monetary_anchor_principle__triffin_inevitability_reading, suppression_requirement, 0, 0.15).
narrative_ontology:measurement_basis(mone_su_t0, observed).
narrative_ontology:measurement(mone_su_t5, monetary_anchor_principle__triffin_inevitability_reading, suppression_requirement, 5, 0.18).
narrative_ontology:measurement_basis(mone_su_t5, observed).
narrative_ontology:measurement(mone_su_t10, monetary_anchor_principle__triffin_inevitability_reading, suppression_requirement, 10, 0.22).
narrative_ontology:measurement_basis(mone_su_t10, observed).
narrative_ontology:measurement(mone_su_t15, monetary_anchor_principle__triffin_inevitability_reading, suppression_requirement, 15, 0.3).
narrative_ontology:measurement_basis(mone_su_t15, observed).
narrative_ontology:measurement(mone_su_t20, monetary_anchor_principle__triffin_inevitability_reading, suppression_requirement, 20, 0.4).
narrative_ontology:measurement_basis(mone_su_t20, observed).
narrative_ontology:measurement(mone_su_t25, monetary_anchor_principle__triffin_inevitability_reading, suppression_requirement, 25, 0.48).
narrative_ontology:measurement_basis(mone_su_t25, observed).
narrative_ontology:measurement(mone_su_t27, monetary_anchor_principle__triffin_inevitability_reading, suppression_requirement, 27, 0.4).
narrative_ontology:measurement_basis(mone_su_t27, observed).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(monetary_anchor_principle__triffin_inevitability_reading, global_infrastructure).
narrative_ontology:affects_constraint(monetary_anchor_principle__triffin_inevitability_reading, monetary_anchor_principle__punctuated_swap_reading).
narrative_ontology:affects_constraint(monetary_anchor_principle__triffin_inevitability_reading, monetary_anchor_principle__overdetermined_composite_reading).

% DUAL FORMULATION NOTE:
% Constraint family under the monetary_anchor_principle kernel. This reading asserts structural inevitability from the reserve-currency arithmetic; the punctuated reading asserts a discrete institutional swap; the composite reading asserts multiple jointly sufficient pressures. They share the same observable facts and differ on causal attribution, so they are linked as a family rather than merged into one story.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

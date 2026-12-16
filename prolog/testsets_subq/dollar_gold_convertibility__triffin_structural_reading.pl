% ============================================================================
% CONSTRAINT STORY: dollar_gold_convertibility__triffin_structural_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-05
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_dollar_gold_convertibility__triffin_structural_reading, []).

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
    narrative_ontology:stakeholder_non_agent/2,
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
 *   constraint_id: dollar_gold_convertibility__triffin_structural_reading
 *   human_readable: Dollar-Gold Convertibility under the Bretton Woods Gold-Exchange Standard
 *   domain: economic/political/international_monetary
 *
 * SUMMARY:
 *   This is one reading of the dollar_gold_convertibility kernel. Under the
 *   Bretton Woods gold-exchange standard the United States stood ready to
 *   redeem foreign official dollar holdings in gold at $35 an ounce while the
 *   rest of the world held dollars as reserves and settlement balances. The
 *   Triffin structural reading (Triffin, Gold and the Dollar Crisis, 1960) is
 *   that the arrangement was inherently unsustainable: supplying the world's
 *   growing liquidity required the reserve issuer to run persistent
 *   balance-of-payments deficits, and those deficits necessarily eroded
 *   confidence in the gold parity, while eliminating them would starve world
 *   trade of reserves. The constraint under assessment is the standing
 *   convertibility arrangement of 1958-1971, and this reading assesses it as
 *   a design flaw requiring systemic revision (a supranational reserve asset,
 *   a world central bank) rather than as a binding legal obligation
 *   (strict_convertibility_reading) or a conditional policy instrument
 *   (policy_flexible_reading). The three readings emit structurally different
 *   constraints from one kernel and are linked as a family; each has its own
 *   epsilon, victim set, and claimed type.
 *
 * KEY AGENTS:
 *   - us_treasury_and_federal_reserve: agenda setter and dual-positioned payer (institutional/constrained)
 *   - banque_de_france: creditor target converting dollars to gold (institutional/constrained)
 *   - bundesbank: creditor target absorbing dollars (institutional/constrained)
 *   - us_commercial_banks_and_eurodollar_market: gainer from offshore dollar intermediation (organized/mobile)
 *   - post_bretton_woods_floating_regime: successor arrangement that captures released autonomy (institutional/analytical)
 *   - gold_producers_and_bullion_dealers: gainer from the official gold price (organized/arbitrage)
 *   - us_domestic_labor_and_consumers: bearers of adjustment and inflation (moderate/constrained)
 *   - imf_secretariat: administrator and observer (institutional/analytical)
 *   - floating_rate_economists: excluded advocates of flexible rates (moderate/analytical)
 *   - g77_primary_commodity_exporters: excluded peripheral states (moderate/constrained)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(dollar_gold_convertibility__triffin_structural_reading, 0.78).
domain_priors:suppression_score(dollar_gold_convertibility__triffin_structural_reading, 0.66).
domain_priors:theater_ratio(dollar_gold_convertibility__triffin_structural_reading, 0.7).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(dollar_gold_convertibility__triffin_structural_reading, extractiveness, 0.78).
narrative_ontology:constraint_metric(dollar_gold_convertibility__triffin_structural_reading, suppression_requirement, 0.66).
narrative_ontology:constraint_metric(dollar_gold_convertibility__triffin_structural_reading, theater_ratio, 0.7).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(dollar_gold_convertibility__triffin_structural_reading, accessibility_collapse, 0.62).
narrative_ontology:constraint_metric(dollar_gold_convertibility__triffin_structural_reading, resistance, 0.58).

% --- Constraint claim ---
narrative_ontology:constraint_claim(dollar_gold_convertibility__triffin_structural_reading, tangled_rope).
narrative_ontology:human_readable(dollar_gold_convertibility__triffin_structural_reading, "Dollar-Gold Convertibility under the Bretton Woods Gold-Exchange Standard").
narrative_ontology:topic_domain(dollar_gold_convertibility__triffin_structural_reading, "economic/political/international_monetary").

domain_priors:requires_active_enforcement(dollar_gold_convertibility__triffin_structural_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(dollar_gold_convertibility__triffin_structural_reading, 'e96e730a-e496-49a1-9128-72602498d544').
narrative_ontology:cs_kernel_codification('e96e730a-e496-49a1-9128-72602498d544', formalized).
narrative_ontology:cs_authority_grounding('e96e730a-e496-49a1-9128-72602498d544', extraction).
narrative_ontology:cs_interpretation_layer_present('e96e730a-e496-49a1-9128-72602498d544').
narrative_ontology:cs_reading_relation('e96e730a-e496-49a1-9128-72602498d544', dollar_gold_convertibility__strict_convertibility_reading, influences).
narrative_ontology:cs_reading_relation('e96e730a-e496-49a1-9128-72602498d544', dollar_gold_convertibility__policy_flexible_reading, coexists_with).
narrative_ontology:cs_axiom('e96e730a-e496-49a1-9128-72602498d544', foundational, reserve_currency_confidence_liquidity_dilemma).
narrative_ontology:cs_axiom_status(reserve_currency_confidence_liquidity_dilemma, holdable).
narrative_ontology:cs_axiom_grounding('e96e730a-e496-49a1-9128-72602498d544', reserve_currency_confidence_liquidity_dilemma, empirically_contingent).
narrative_ontology:cs_axiom('e96e730a-e496-49a1-9128-72602498d544', foundational, international_reserve_asset_substitution_required).
narrative_ontology:cs_axiom_status(international_reserve_asset_substitution_required, holdable).
narrative_ontology:cs_axiom_grounding('e96e730a-e496-49a1-9128-72602498d544', international_reserve_asset_substitution_required, instrumental).
narrative_ontology:cs_axiom('e96e730a-e496-49a1-9128-72602498d544', secondary, unilateral_gold_window_closure_is_not_systemic_revision).
narrative_ontology:cs_axiom_status(unilateral_gold_window_closure_is_not_systemic_revision, holdable).
narrative_ontology:cs_axiom_grounding('e96e730a-e496-49a1-9128-72602498d544', unilateral_gold_window_closure_is_not_systemic_revision, empirically_contingent).
narrative_ontology:cs_reference_frame('e96e730a-e496-49a1-9128-72602498d544', gold_parity_discipline).
narrative_ontology:cs_drift_state('e96e730a-e496-49a1-9128-72602498d544', post_1971_gold_window_closure, gap(codification_collapse, severe, true)).
narrative_ontology:cs_created_at('e96e730a-e496-49a1-9128-72602498d544', '').
narrative_ontology:cs_kernel_id(dollar_gold_convertibility__triffin_structural_reading, dollar_gold_convertibility).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(dollar_gold_convertibility__triffin_structural_reading, post_bretton_woods_floating_regime).
narrative_ontology:constraint_beneficiary(dollar_gold_convertibility__triffin_structural_reading, us_commercial_banks_and_eurodollar_market).
narrative_ontology:constraint_beneficiary(dollar_gold_convertibility__triffin_structural_reading, gold_producers_and_bullion_dealers).
narrative_ontology:constraint_victim(dollar_gold_convertibility__triffin_structural_reading, us_treasury_and_federal_reserve).
narrative_ontology:constraint_victim(dollar_gold_convertibility__triffin_structural_reading, banque_de_france).
narrative_ontology:constraint_victim(dollar_gold_convertibility__triffin_structural_reading, bundesbank).
narrative_ontology:constraint_victim(dollar_gold_convertibility__triffin_structural_reading, us_domestic_labor_and_consumers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(dollar_gold_convertibility__triffin_structural_reading, bundesbank).
narrative_ontology:constraint_vindicates(dollar_gold_convertibility__triffin_structural_reading, triffin_dilemma).
narrative_ontology:constraint_vindicates(dollar_gold_convertibility__triffin_structural_reading, reserve_asset_substitution_necessity).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the gold window at $35 an ounce for foreign official holders, manages the balance of payments, negotiates swap lines and gold-pool operations, and imposes capital controls. Collects the seigniorage of dollar issuance while short-term liabilities run to several times the gold stock by 1971. It cannot both defend the parity and pursue full-employment domestic policy; closing the window ends the obligation but destroys the reserve system it administers.
narrative_ontology:constraint_stakeholder(dollar_gold_convertibility__triffin_structural_reading, us_treasury_and_federal_reserve, agenda_setter,
    institutional, biographical, constrained, global).
narrative_ontology:stakeholder_secondary_role(dollar_gold_convertibility__triffin_structural_reading, us_treasury_and_federal_reserve, payer).

% Holds dollar reserves it treats as claims on gold, converts dollars at the window, and withdrew from the London Gold Pool in 1967. Its conversion policy is the sharpest available exit from dollar holdings, but converting too fast would force the system's collapse and hurt French exporters; holding dollars means importing U.S. inflation. The de Gaulle-era stance frames convertibility as a legal claim the United States is failing to honor, while the Triffin reading frames it as a claim no system could honor.
narrative_ontology:constraint_stakeholder(dollar_gold_convertibility__triffin_structural_reading, banque_de_france, payer,
    institutional, biographical, constrained, national).

% Accumulates dollar reserves from export surpluses, sterilizes the resulting Deutsche Mark liquidity, and resists revaluation because the export economy depends on the peg; it revalued in 1961 and 1969 under inflationary pressure. Holding dollars is a low-return, inflation-exposed position it cannot unwind without appreciating the currency, and converting to gold would be a politically hostile act inside the alliance framework.
narrative_ontology:constraint_stakeholder(dollar_gold_convertibility__triffin_structural_reading, bundesbank, payer,
    institutional, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(dollar_gold_convertibility__triffin_structural_reading, bundesbank, beneficiary).

% Intermediates offshore dollar deposits and loans outside U.S. capital controls; the eurodollar market grows as dollar balances held abroad seek higher yields than official reserve holdings. It profits from the very asymmetry that strains the parity: offshore dollars earn interest and expand credit while official holders still hold a claim on gold. It has little stake in preserving the parity and no exposure to the gold price.
narrative_ontology:constraint_stakeholder(dollar_gold_convertibility__triffin_structural_reading, us_commercial_banks_and_eurodollar_market, beneficiary,
    organized, biographical, mobile, global).

% The successor monetary order - floating rates, fiat reserve holdings, SDRs as a secondary asset - that the collapse of convertibility made possible. It is an arrangement rather than an actor: it captures the released policy autonomy that the parity had constrained, and it inherits rather than resolves the reserve-privilege structure the Triffin reading identifies. It is listed because the reading treats the collapse as producing a beneficiary rather than a pure loss.
narrative_ontology:constraint_stakeholder(dollar_gold_convertibility__triffin_structural_reading, post_bretton_woods_floating_regime, beneficiary,
    institutional, generational, analytical, global).
narrative_ontology:stakeholder_non_agent(dollar_gold_convertibility__triffin_structural_reading, post_bretton_woods_floating_regime).

% Sell newly mined and existing gold at the official $35 floor while the free-market price runs higher; South African and Soviet production find a guaranteed official market, and dealers arbitrage the gap between the pool and the private market after 1968. The parity underwrites the value of their commodity, and any dollar devaluation against gold is a windfall.
narrative_ontology:constraint_stakeholder(dollar_gold_convertibility__triffin_structural_reading, gold_producers_and_bullion_dealers, beneficiary,
    organized, biographical, arbitrage, global).

% Bear whichever adjustment the parity imposes: tight money and slower growth when the dollar is defended (1960, 1969-70), accelerating inflation when it is not (1966-70), and the loss of real wages and savings after the 1971-73 devaluations. They have no seat at the gold window or in the central-bank negotiations that decide which adjustment happens, and their exposure is immediate while the system's gainers operate on longer horizons.
narrative_ontology:constraint_stakeholder(dollar_gold_convertibility__triffin_structural_reading, us_domestic_labor_and_consumers, payer,
    moderate, biographical, constrained, national).

% Administers par values, approves parity changes, and lends short-term funds; in 1969 it issues the first SDRs as the systemic revision Triffin had proposed, but far too small to substitute for dollar reserves. It sits between the issuer and the creditors, interprets the Articles, and has no power to compel the United States to defend the gold parity.
narrative_ontology:constraint_stakeholder(dollar_gold_convertibility__triffin_structural_reading, imf_secretariat, observer,
    institutional, generational, analytical, global).

% Argue (Friedman 1953, Meade, Johnson) that flexible exchange rates would resolve the trilemma by letting monetary policy serve domestic goals while markets price external balance. They are outside official negotiation until the system collapses, and their position becomes policy after 1971. They would object to the whole convertibility apparatus, not to how it is administered.
narrative_ontology:constraint_stakeholder(dollar_gold_convertibility__triffin_structural_reading, floating_rate_economists, excluded,
    moderate, biographical, analytical, global).

% Hold little of the reserves at stake but bear the inflation and terms-of-trade swings of the gold-dollar system, and demand that SDR creation be linked to development finance. Both the United States and the European creditors reject the link. They would object that reserve policy is settled among the industrial powers whose currencies constitute the reserves.
narrative_ontology:constraint_stakeholder(dollar_gold_convertibility__triffin_structural_reading, g77_primary_commodity_exporters, excluded,
    moderate, biographical, constrained, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(dollar_gold_convertibility__triffin_structural_reading, us_treasury_and_federal_reserve).
narrative_ontology:fixing_cost_class(dollar_gold_convertibility__triffin_structural_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Supplies a common nominal anchor and a liquid reserve asset for post-war trade and payments: par values reduce exchange-rate uncertainty, dollar balances settle transactions and hold reserves, and the IMF administers parity changes and short-term financing. The coordination problem is real - a growing world economy needs reserves that no single country's gold stock can supply.
% TRANSFER_FUNCTION: Moves real resources to the reserve issuer (goods, foreign assets, and military expenditure in exchange for dollar liabilities held as reserves) and allocates adjustment pressure to deficit countries while surplus countries accumulate claims they cannot convert without destabilizing the system. It also transfers inflation from the reserve center to reserve holders.
% ABSENT_VOICES: The floating-rate economists (Friedman, Meade, Johnson) argued for the alternative that official negotiations excluded until 1971; the G-77 commodity exporters, with small IMF quotas, demanded a link between reserve creation and development finance and were rebuffed; U.S. wage earners had no seat at the gold window although they bore the adjustment. Gold producers had a guaranteed market but no voice in setting the parity.
% DISAPPEARANCE_RATIONALE: If convertibility vanished overnight - as it did in August 1971 - par values would float, the official gold price would become a vestige, the IMF's par-value jurisdiction would suspend (formalized in the 1976 Jamaica accords and the 1978 Second Amendment), creditors' dollar reserves would become fiat claims, and the eurodollar market would become the core reserve-pooling mechanism. The monetary order would reorganize around floating rates and fiat reserve assets, which is what happened.
% FOUNDING_PROBLEM: The interwar breakdown of the gold standard, competitive devaluations, and a reserve shortage that threatened post-war trade with deflation; the 1944 design sought fixed but adjustable parities, with the dollar convertible into gold as the nominal anchor and the IMF supplying liquidity.
% FOUNDING_PROBLEM_CORROBORATION: The IMF's 1969 SDR creation and the early-1970s Committee of Twenty negotiations attest, from outside the reserve-issuer's seat, that the liquidity problem remained live; the creditor central banks' conversion and revaluation demands attest that the parity problem remained live. The U.S. Treasury attests from the gain-capturing seat that the dollar system remains the only workable reserve mechanism, while Triffinites and creditor nations attest that the problem is live but the convertibility solution is not.
narrative_ontology:disappearance_verdict(dollar_gold_convertibility__triffin_structural_reading, world_rearranges).
narrative_ontology:founding_problem_status(dollar_gold_convertibility__triffin_structural_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(dollar_gold_convertibility__triffin_structural_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(dollar_gold_convertibility__triffin_structural_reading, 'none', 1).
narrative_ontology:epsilon_provenance(dollar_gold_convertibility__triffin_structural_reading, 0.78, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(dollar_gold_convertibility__triffin_structural_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(dollar_gold_convertibility__triffin_structural_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(dollar_gold_convertibility__triffin_structural_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.78) is high because the reserve role moves real resources to the issuer and imposes adjustment asymmetry on creditors and on U.S. wage earners; suppression (0.66) is moderate-high because parities were held by capital controls (Interest Equalization Tax 1963, voluntary restraint 1965, mandatory controls 1968), gold-pool operations (1961-68), and central-bank cooperation; theater_ratio (0.70) is high at the end because after the 1968 two-tier gold agreement convertibility was administered as ritual while the working system ran on dollar-denominated credit. Accessibility collapse (0.62): the exits (gold conversion, revaluation, floating) existed but were politically costly and available mainly to central banks; resistance (0.58): France's gold policy and the German revaluation demands are real opposition. The measurement grid is shared - t=0 is 1958 (European convertibility restored) and t=13 is 1971 (gold window closed), one unit per year - so every metric is authored at every point. The claim and the metrics are authored independently: the claim is tangled_rope (real liquidity coordination plus asymmetric extraction requiring enforcement); the engine computes what the metrics imply.
 *
 * PERSPECTIVAL GAP:
 *   Seats diverge sharply. The U.S. Treasury and Federal Reserve experience a self-undermining privilege: they collect seigniorage while their liabilities outrun gold. Banque de France and Bundesbank, at the same institutional power level, experience the constraint differently: France holds dollar claims it regards as dishonored and converts to gold, Germany absorbs dollars from export surplus and revalues under duress - France's exit path is confrontational conversion, Germany's is reluctant appreciation. Eurodollar banks experience opportunity, gold producers a price floor, and U.S. wage earners the adjustment whichever way policy turns. The floating regime is a successor seat that exists only because the others failed.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiary declarations (eurodollar intermediaries, the successor floating regime, gold producers) derive low d - the arrangement subsidizes them. Victim declarations (U.S. monetary authorities, Banque de France, Bundesbank, U.S. labor and consumers) derive high d - the arrangement extracts from them. The reserve issuer is dual-positioned: it sits in the victim set for the convertibility obligation yet it is the seat that receives the seigniorage (gain_flow). No directionality override is declared: overrides apply per power atom, and an 'institutional' override would hit the Treasury, both central banks, and the IMF identically, destroying exactly the France/Germany and issuer/creditor distinctions the story turns on. The derivation's high d for the issuer is accurate to its administrative role and understates its capture, which is documented here rather than corrected numerically.
 *
 * MANDATROPHY ANALYSIS:
 *   The reading blocks both simple mislabels. Treating the system as pure rope would ignore that coordination rode on asymmetric extraction and active enforcement; treating it as pure snare would ignore that both the issuer and the creditors lost and no single seat captured the whole surplus (gains were split among the U.S. Treasury, offshore banks, gold producers, and the successor regime). Between tangled_rope and piton: by 1968-71 the convertibility mandate had outlived its function while the machinery persisted - the high theater_ratio records this - but the coordination function migrated to the eurodollar market and the post-1971 regime rather than disappearing, so the arrangement as a whole is claimed tangled_rope, with the late interval approaching a piton-like ritual administration. The SDR of 1969 is the systemic revision that arrived too small.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_commitment,
    'This constraint instantiates the triffin_structural_reading of the dollar_gold_convertibility kernel; what would the sibling readings change structurally?',
    'Compare the three readings'' authored epsilon, victim sets, and claimed types on the same kernel: strict_convertibility_reading treats convertibility as a binding Article IV obligation, policy_flexible_reading treats it as a conditional obligation subordinate to domestic stability, triffin_structural_reading treats it as an inherently unsustainable design flaw.',
    'Adopting the strict reading would shift the victim set toward the reserve issuer alone and lower epsilon (the obligation is treated as enforceable); adopting the policy-flexible reading would center the domestic economy as victim with intermediate epsilon; this reading keeps both the United States and creditor nations in the victim set with high epsilon.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_commitment, conceptual, 'The disagreement is located at the convertibility obligation''s status: binding law, conditional policy instrument, or unsustainable structure.').

omega_variable(
    collapse_cause_structural_vs_contingent,
    'Was the collapse of dollar-gold convertibility driven by Triffin''s inherent liquidity-confidence dilemma, or by contingent fiscal shocks (Vietnam War, Great Society spending) and creditor intransigence?',
    'Counterfactual reserve-growth accounting: whether a large-scale international reserve asset (SDRs) introduced in 1965 rather than 1969 would have stabilized the system, plus decomposition of U.S. deficit sources and gold-pool losses.',
    'If the collapse was mostly contingent, the arrangement is better modeled as a workable standard under stress and the ''inherently unsustainable'' claim weakens; if mostly structural, the high-epsilon reading holds and the post-1971 regime is the necessary successor.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(collapse_cause_structural_vs_contingent, empirical, 'Structural necessity versus contingent policy failure in the 1971 collapse.').

omega_variable(
    beneficiary_identity,
    'Does the post-Bretton Woods floating regime truly capture the gains, or did the extraction simply re-route to financial intermediaries and the inflation tax after 1971?',
    'Distributional accounting of the post-1973 period: reserve-currency seigniorage, inflation incidence, and financial-sector profits before and after the collapse.',
    'If floating merely changed the form of extraction, the beneficiary declaration shifts and the collapse is not a resolution of the dilemma; if floating genuinely dissolved the convertibility constraint, the successor regime is the beneficiary and the revision thesis is vindicated.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(beneficiary_identity, conceptual, 'Whether the successor regime gains or merely inherits the extraction.').

omega_variable(
    suppression_mechanism_ambiguity,
    'Is the suppression exercised by legal controls structural (capital restrictions, central-bank cooperation) or market-based (gold losses and speculative pressure that force policy)?',
    'Trace which instruments actually held the parity: capital-control tightening dates (1963 Interest Equalization Tax, 1965 voluntary restraint, 1968 mandatory controls) versus market events (1960 gold spike, 1967-68 gold pool collapse).',
    'If market pressure was primary, suppression is lower than measured and the arrangement''s persistence was more fragile; if controls were primary, suppression is higher and the extractive structure was more actively maintained.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_ambiguity, empirical, 'Legal controls versus market pressure as the real enforcement mechanism.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(dollar_gold_convertibility__triffin_structural_reading, 0, 13).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(doll_tr_t0, dollar_gold_convertibility__triffin_structural_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(doll_tr_t2, dollar_gold_convertibility__triffin_structural_reading, theater_ratio, 2, 0.24).
narrative_ontology:measurement(doll_tr_t4, dollar_gold_convertibility__triffin_structural_reading, theater_ratio, 4, 0.29).
narrative_ontology:measurement(doll_tr_t6, dollar_gold_convertibility__triffin_structural_reading, theater_ratio, 6, 0.35).
narrative_ontology:measurement(doll_tr_t8, dollar_gold_convertibility__triffin_structural_reading, theater_ratio, 8, 0.43).
narrative_ontology:measurement(doll_tr_t10, dollar_gold_convertibility__triffin_structural_reading, theater_ratio, 10, 0.55).
narrative_ontology:measurement(doll_tr_t12, dollar_gold_convertibility__triffin_structural_reading, theater_ratio, 12, 0.64).
narrative_ontology:measurement(doll_tr_t13, dollar_gold_convertibility__triffin_structural_reading, theater_ratio, 13, 0.7).

% Extraction over time
narrative_ontology:measurement(doll_be_t0, dollar_gold_convertibility__triffin_structural_reading, base_extractiveness, 0, 0.48).
narrative_ontology:measurement(doll_be_t2, dollar_gold_convertibility__triffin_structural_reading, base_extractiveness, 2, 0.53).
narrative_ontology:measurement(doll_be_t4, dollar_gold_convertibility__triffin_structural_reading, base_extractiveness, 4, 0.57).
narrative_ontology:measurement(doll_be_t6, dollar_gold_convertibility__triffin_structural_reading, base_extractiveness, 6, 0.62).
narrative_ontology:measurement(doll_be_t8, dollar_gold_convertibility__triffin_structural_reading, base_extractiveness, 8, 0.66).
narrative_ontology:measurement(doll_be_t10, dollar_gold_convertibility__triffin_structural_reading, base_extractiveness, 10, 0.71).
narrative_ontology:measurement(doll_be_t12, dollar_gold_convertibility__triffin_structural_reading, base_extractiveness, 12, 0.75).
narrative_ontology:measurement(doll_be_t13, dollar_gold_convertibility__triffin_structural_reading, base_extractiveness, 13, 0.78).

% Suppression requirement over time
narrative_ontology:measurement(doll_su_t0, dollar_gold_convertibility__triffin_structural_reading, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(doll_su_t2, dollar_gold_convertibility__triffin_structural_reading, suppression_requirement, 2, 0.36).
narrative_ontology:measurement(doll_su_t4, dollar_gold_convertibility__triffin_structural_reading, suppression_requirement, 4, 0.42).
narrative_ontology:measurement(doll_su_t6, dollar_gold_convertibility__triffin_structural_reading, suppression_requirement, 6, 0.47).
narrative_ontology:measurement(doll_su_t8, dollar_gold_convertibility__triffin_structural_reading, suppression_requirement, 8, 0.52).
narrative_ontology:measurement(doll_su_t10, dollar_gold_convertibility__triffin_structural_reading, suppression_requirement, 10, 0.58).
narrative_ontology:measurement(doll_su_t12, dollar_gold_convertibility__triffin_structural_reading, suppression_requirement, 12, 0.63).
narrative_ontology:measurement(doll_su_t13, dollar_gold_convertibility__triffin_structural_reading, suppression_requirement, 13, 0.66).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(dollar_gold_convertibility__triffin_structural_reading, global_infrastructure).
narrative_ontology:affects_constraint(dollar_gold_convertibility__triffin_structural_reading, dollar_gold_convertibility__strict_convertibility_reading).
narrative_ontology:affects_constraint(dollar_gold_convertibility__triffin_structural_reading, dollar_gold_convertibility__policy_flexible_reading).

% DUAL FORMULATION NOTE:
% Kernel decomposition: dollar_gold_convertibility emits three readings - strict legal obligation, policy-flexible conditionality, and Triffin structural unsustainability. This reading assesses the same standing arrangement with a different victim set (issuer and creditors together), a different claimed type, and a higher epsilon; the siblings are linked so contamination analysis can trace how the strict reading's legal framing supports the arrangement's persistence.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

% ============================================================================
% CONSTRAINT STORY: monetary_anchor_principle__punctuated_swap_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_monetary_anchor_principle__punctuated_swap_reading, []).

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
 *   constraint_id: monetary_anchor_principle__punctuated_swap_reading
 *   human_readable: Dollar-Gold Convertibility Anchor and the August 1971 Suspension
 *   domain: monetary/political_economy/international_finance
 *
 * SUMMARY:
 *   On August 15, 1971 the United States suspended the dollar's
 *   convertibility into gold, imposed a 10 percent import surcharge, and
 *   froze wages and prices for ninety days. This story treats that moment as
 *   a discrete institutional choice - a swap of the anchor rule from a
 *   gold-parity commitment to a discretionary dollar standard - made by the
 *   issuer of the reserve currency and ratified in stages through the
 *   Smithsonian parity set of December 1971, generalized floating in 1973,
 *   the Jamaica Accords, and the 1978 Second Amendment. The arrangement under
 *   contest has a genuine coordination function: it supplies a common nominal
 *   anchor, an exchange-rate grid for payments, contracts, and reserves, and
 *   elastic liquidity that gold alone could not provide for a growing world
 *   economy. The same structure carries an asymmetric extraction: the reserve
 *   issuer finances deficits in its own liabilities, sets the adjustment
 *   burden for other countries, and in 1971 repriced its obligations to
 *   foreign holders by unilateral decision rather than negotiation. Claimed
 *   type is tangled rope; the metrics are authored independently of that
 *   claim.
 *
 * KEY AGENTS:
 *   - us_treasury_federal_reserve: agenda setter and beneficiary (institutional/arbitrage) - issues the reserve liability, controls the gold window, collects seigniorage
 *   - foreign_central_banks: primary target (organized/constrained) - hold conversion claims, bear the devaluation
 *   - private_dollar_creditors: target (moderate/trapped) - hold dollar claims with no conversion seat
 *   - developing_country_primary_exporters: peripheral target and excluded voice (powerless/trapped) - no seat, dollar-denominated reserves
 *   - eurodollar_banking_centers: structural beneficiary (organized/mobile) - intermediate dollars offshore without administering the system
 *   - imf_secretariat: analytical observer (institutional/analytical) - administers the Articles and the aftermath, no lever over the issuer
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(monetary_anchor_principle__punctuated_swap_reading, 0.42).
domain_priors:suppression_score(monetary_anchor_principle__punctuated_swap_reading, 0.36).
domain_priors:theater_ratio(monetary_anchor_principle__punctuated_swap_reading, 0.28).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(monetary_anchor_principle__punctuated_swap_reading, extractiveness, 0.42).
narrative_ontology:constraint_metric(monetary_anchor_principle__punctuated_swap_reading, suppression_requirement, 0.36).
narrative_ontology:constraint_metric(monetary_anchor_principle__punctuated_swap_reading, theater_ratio, 0.28).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(monetary_anchor_principle__punctuated_swap_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(monetary_anchor_principle__punctuated_swap_reading, resistance, 0.5).

% --- Constraint claim ---
narrative_ontology:constraint_claim(monetary_anchor_principle__punctuated_swap_reading, tangled_rope).
narrative_ontology:human_readable(monetary_anchor_principle__punctuated_swap_reading, "Dollar-Gold Convertibility Anchor and the August 1971 Suspension").
narrative_ontology:topic_domain(monetary_anchor_principle__punctuated_swap_reading, "monetary/political_economy/international_finance").

domain_priors:requires_active_enforcement(monetary_anchor_principle__punctuated_swap_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(monetary_anchor_principle__punctuated_swap_reading, 'f836efc1-0e1c-4eba-bb9c-d536d3ff7571').
narrative_ontology:cs_kernel_codification('f836efc1-0e1c-4eba-bb9c-d536d3ff7571', formalized).
narrative_ontology:cs_authority_grounding('f836efc1-0e1c-4eba-bb9c-d536d3ff7571', practice).
narrative_ontology:cs_interpretation_layer_present('f836efc1-0e1c-4eba-bb9c-d536d3ff7571').
narrative_ontology:cs_reading_relation('f836efc1-0e1c-4eba-bb9c-d536d3ff7571', monetary_anchor_principle__overdetermined_composite_reading, coexists_with).
narrative_ontology:cs_reading_relation('f836efc1-0e1c-4eba-bb9c-d536d3ff7571', monetary_anchor_principle__triffin_inevitability_reading, influences).
narrative_ontology:cs_axiom('f836efc1-0e1c-4eba-bb9c-d536d3ff7571', foundational, decision_point_primacy).
narrative_ontology:cs_axiom_status(decision_point_primacy, holdable).
narrative_ontology:cs_axiom_grounding('f836efc1-0e1c-4eba-bb9c-d536d3ff7571', decision_point_primacy, empirically_contingent).
narrative_ontology:cs_axiom('f836efc1-0e1c-4eba-bb9c-d536d3ff7571', secondary, convertibility_obligation_binds_issuer).
narrative_ontology:cs_axiom_status(convertibility_obligation_binds_issuer, overridden).
narrative_ontology:cs_axiom_grounding('f836efc1-0e1c-4eba-bb9c-d536d3ff7571', convertibility_obligation_binds_issuer, conventional).
narrative_ontology:cs_reference_frame('f836efc1-0e1c-4eba-bb9c-d536d3ff7571', convertibility_commitment_anchor).
narrative_ontology:cs_drift_state('f836efc1-0e1c-4eba-bb9c-d536d3ff7571', contemporary_fiat_era, gap(codification_collapse, substantial, true)).
narrative_ontology:cs_created_at('f836efc1-0e1c-4eba-bb9c-d536d3ff7571', '').
narrative_ontology:cs_kernel_id(monetary_anchor_principle__punctuated_swap_reading, monetary_anchor_principle).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(monetary_anchor_principle__punctuated_swap_reading, us_treasury_federal_reserve).
narrative_ontology:constraint_beneficiary(monetary_anchor_principle__punctuated_swap_reading, eurodollar_banking_centers).
narrative_ontology:constraint_victim(monetary_anchor_principle__punctuated_swap_reading, foreign_central_banks).
narrative_ontology:constraint_victim(monetary_anchor_principle__punctuated_swap_reading, private_dollar_creditors).
narrative_ontology:constraint_victim(monetary_anchor_principle__punctuated_swap_reading, developing_country_primary_exporters).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Issues the dollar liabilities the world holds as reserves, administers the gold window, and on August 15, 1971 chose to suspend convertibility rather than adjust domestic policy or the parity. It collects seigniorage and gains fiscal room from the reserve role, and it can redefine the terms of the arrangement unilaterally; its exit from the constraint's obligations is the strongest in the system because it sets them.
narrative_ontology:constraint_stakeholder(monetary_anchor_principle__punctuated_swap_reading, us_treasury_federal_reserve, agenda_setter,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(monetary_anchor_principle__punctuated_swap_reading, us_treasury_federal_reserve, beneficiary).

% Hold dollar reserves that were nominally convertible into gold and, after August 15, were not. They can protest, present conversion claims, diversify into other currencies or gold, or keep holding because the dollar market is the deepest. Fast diversification would destroy the value of their remaining holdings, so exit is self-limiting and coordinated exit is difficult.
narrative_ontology:constraint_stakeholder(monetary_anchor_principle__punctuated_swap_reading, foreign_central_banks, payer,
    organized, generational, constrained, global).

% Banks, firms, and households holding dollar-denominated claims - offshore deposits, trade credits, bonds. They have no conversion right and no seat at the decision; their claims are repriced by the issuer's choices. Their options are to hold, to hedge at a cost, or to move into other assets at a cost, all under capital controls that limit the third.
narrative_ontology:constraint_stakeholder(monetary_anchor_principle__punctuated_swap_reading, private_dollar_creditors, payer,
    moderate, biographical, trapped, global).

% Commodity exporters and poor reserve-holding countries that held dollar balances, imported dollar-priced goods, and had no voice in the August decision or in the parity negotiations that followed. Their reserves lost real value, their terms of trade swung with the dollar, and they had no conversion right even before the window closed.
narrative_ontology:constraint_stakeholder(monetary_anchor_principle__punctuated_swap_reading, developing_country_primary_exporters, payer,
    powerless, biographical, trapped, global).
narrative_ontology:stakeholder_secondary_role(monetary_anchor_principle__punctuated_swap_reading, developing_country_primary_exporters, excluded).

% Offshore banking centers that intermediate dollar balances outside US regulation. The suspension removed the gold constraint on dollar creation, and the oil shocks later flooded them with deposits; they earn spreads on a dollar system they do not administer and can relocate or adapt quickly.
narrative_ontology:constraint_stakeholder(monetary_anchor_principle__punctuated_swap_reading, eurodollar_banking_centers, beneficiary,
    organized, generational, mobile, global).

% Administers the Articles of Agreement - par values, surveillance, liquidity facilities. It was not consulted before the announcement, manages the aftermath (Smithsonian parities, the SDR link, legalized floating, the 1978 Second Amendment), and has no independent lever over the reserve issuer.
narrative_ontology:constraint_stakeholder(monetary_anchor_principle__punctuated_swap_reading, imf_secretariat, observer,
    institutional, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(monetary_anchor_principle__punctuated_swap_reading, us_treasury_federal_reserve).
narrative_ontology:fixing_cost_class(monetary_anchor_principle__punctuated_swap_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a common nominal anchor and an exchange-rate grid for payments, contracts, and reserve holding, and supplies reserve liquidity that gold alone cannot expand with a growing world economy; a single convertible reserve asset gives participants a shared unit of account and a central market for liquidity.
% TRANSFER_FUNCTION: Moves real resources and adjustment costs: seigniorage and deficit financing from reserve holders and the periphery to the US Treasury. After August 1971 the devaluation transferred purchasing power from dollar creditors to US exporters and debtors, and the adjustment burden shifted onto surplus and reserve-holding countries.
% ABSENT_VOICES: Foreign finance ministries were not consulted before the August 15 announcement, and neither was the IMF; private dollar creditors and developing-country exporters had no seat at all. They would have argued for prior consultation, gold settlement at a realistic parity, or an SDR-based anchor with symmetric adjustment obligations.
% DISAPPEARANCE_RATIONALE: If the dollar anchor had vanished, trade invoicing, reserve portfolios, the offshore dollar market, and US fiscal capacity would all reorganize; every named seat's arrangements depend on the dollar being the unit of account and reserve asset, even where they bear its costs.
% FOUNDING_PROBLEM: The interwar breakdown of the gold standard - competitive devaluations, exchange controls, collapsed trade - and the 1944 aim of stable exchange rates, convertible currencies, and a liquidity mechanism that gold alone could not provide.
% FOUNDING_PROBLEM_CORROBORATION: Economists outside the beneficiary set documented the liquidity-confidence problem and the falling gold cover ratio; the Bundesbank and Banque de France attested reserve losses; IMF and central bank records corroborate the run on reserves. The US Treasury attests that the founding problem (liquidity shortage and adjustment rigidities) is still live, while foreign holders attest that convertibility was ended rather than solved. No beneficiary attests that the convertibility commitment itself is still honored.
narrative_ontology:disappearance_verdict(monetary_anchor_principle__punctuated_swap_reading, world_rearranges).
narrative_ontology:founding_problem_status(monetary_anchor_principle__punctuated_swap_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(monetary_anchor_principle__punctuated_swap_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(monetary_anchor_principle__punctuated_swap_reading, 'none', 1).
narrative_ontology:epsilon_provenance(monetary_anchor_principle__punctuated_swap_reading, 0.42, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(monetary_anchor_principle__punctuated_swap_reading_tests).
:- end_tests(monetary_anchor_principle__punctuated_swap_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The scope manifest's starting hypothesis was rope, a pure coordination problem. The authored structure refines that to tangled rope: the anchor did solve a real coordination problem (shared unit of account, stable parities, reserve liquidity), and the same structure ran an asymmetric transfer - seigniorage to the reserve issuer, adjustment costs to surplus and reserve-holding countries - that depended on active enforcement (capital controls, the gold window, pressure on central banks not to convert). Extraction is 0.42 at the end of the interval: moderate, because the arrangement delivered liquidity and trade benefits holders could not easily obtain elsewhere, but not negligible, because the 1971 suspension transferred real purchasing power from dollar creditors. Suppression is 0.36: administrative rather than violent - capital controls, limited conversion access, and the self-limiting character of fast diversification. Theater is 0.28: by 1968 gold convertibility was already largely performative, the London Gold Pool having collapsed and a two-tier gold market having separated official from private prices, so the announcement formalized a ratio that had drifted rather than a functioning rule. Accessibility collapse is 0.45 (alternatives existed - gold, marks, SDRs - but were illiquid or politically constrained) and resistance is 0.50 (France and others pressed conversion claims; surplus countries resisted financing US deficits). The three measurement series share one time grid (1960, 1965, 1968, 1971, 1973, 1976, 1980). Extractiveness rises as the gold cover ratio falls, spikes at the suspension, dips as the Smithsonian restored a nominal parity, then rises again with the 1970s inflation tax on holders. Theater peaks in 1971, when the convertibility rule was formalized at the moment it became fictional. Suppression requirement peaks in 1968 with the gold pool collapse and tighter capital controls, falls after 1971 because the need to defend conversion vanished with conversion, and rises again by 1980 as high interest rates and swap arrangements became the new enforcement of dollar demand.
 *
 * PERSPECTIVAL GAP:
 *   From the US seat the 1971 decision was a necessary correction: the gold obligation had become a run on a finite stock and a promise no issuer could keep while also supplying the world's liquidity. From the foreign holder seat the same act is a unilateral repricing of claims: holders had accepted dollar liabilities under a stated conversion rule and woke to fiat balances with no compensation. The same structure is coordination from one seat and expropriation from another; the engine computes that divergence from the declared roles and exits, not from the authored claim.
 *
 * DIRECTIONALITY LOGIC:
 *   The US Treasury and Federal Reserve seat is beneficiary and agenda setter: it issues the liabilities, controls the window, and can redefine the terms, so its directionality sits near the beneficiary end. Foreign central banks and private creditors are targets: they hold claims they cannot convert and cannot exit quickly without destroying their own value, sitting near the target end. Developing-country exporters have the weakest position - no conversion right, no negotiation seat, reserves denominated in the issuer's liability - and sit nearest full target. Offshore banking centers are beneficiaries of dollar centrality without administering it, near the beneficiary end. The IMF administers the legal framework but controls no lever over the issuer, so its seat is analytical rather than bearing or collecting.
 *
 * MANDATROPHY ANALYSIS:
 *   The convertibility component has visibly atrophied: the gold window closed in 1971, official gold was demonetized in 1978, and the par-value machinery is vestigial. The institutional apparatus persists and expanded - IMF surveillance, reserve management, swap lines. So the arrangement as a whole is not inert: the anchor function is still live and the extraction still concentrated, which is why it reads as a hybrid rather than as a purely theatrical remnant. The classification guards against two errors: reading the coordination function (dollar liquidity) as pure cover for extraction, and reading the extraction (seigniorage, adjustment asymmetry) as a neutral service fee. The convertibility promise itself is the atrophied part, maintained for older legitimacy claims - gold as residual reserve asset - rather than as a functioning rule.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where does this reading actually disagree with its sibling readings of the monetary_anchor_principle kernel: in the fact of the August 1971 decision, in its causal weight, or in its normative character?',
    'Counterfactual archival analysis of the Camp David transcripts, Treasury and Federal Reserve records, and foreign central bank archives: were parity change with gold devaluation, negotiated IMF reform, or deflation seriously considered and implementable?',
    'If live alternatives existed and were implementable, the punctuated reading gains weight and inevitability readings lose; if every alternative was politically or economically infeasible, this reading shades toward the composite and Triffin siblings. The classification of the transition as choice versus structure turns on this.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, empirical, 'Locating the disagreement between the punctuated_swap_reading and its sibling readings of the monetary_anchor_principle kernel.').

omega_variable(
    anchor_function_priority,
    'Was the gold anchor primarily a coordination device (nominal discipline and exchange stability) or a distributional arrangement (reserve seigniorage and adjustment asymmetry)?',
    'Compare the gold cover ratio against outstanding dollar liabilities over the interval, and measure the adjustment burden borne by deficit versus surplus countries from IMF and central bank data.',
    'If discipline was the dominant function the arrangement computes closer to pure coordination; if seigniorage and asymmetry dominate it computes closer to extraction. The authored middle position rests on both being real, and this omega records that the weighting is not settled.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(anchor_function_priority, conceptual, 'Which function of the monetary anchor dominates.').

omega_variable(
    reversibility_of_the_swap,
    'Was the swap reversible in principle, as this reading asserts, or did the re-anchoring attempts after 1971 (Smithsonian, the European snake, the EMS, the Plaza) show that it was one-way?',
    'Assess each re-anchoring attempt for whether it restored an enforceable convertibility commitment or only adjusted parities inside the dollar system.',
    'If no attempt restored convertibility, the reversibility claim weakens and the permanence of the extraction is higher than authored; if some attempt restored rule-bound pegging at acceptable cost, the reading''s choice framing strengthens.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(reversibility_of_the_swap, empirical, 'Whether post-1971 re-anchoring attempts support the reversibility claim.').

omega_variable(
    victim_boundary,
    'Are foreign central banks, private creditors, and developing-country exporters properly counted as victims, given that they also captured liquidity, security, and market-access benefits from the dollar system?',
    'Value their dollar holdings against a feasible counterfactual portfolio (gold or alternative reserves) over 1971-1980, and compare against the benefits they drew from dollar liquidity.',
    'If they would have been worse off outside the dollar system, the victim classification softens and the arrangement moves toward pure coordination; if they were clear losers against a feasible counterfactual, it holds.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(victim_boundary, conceptual, 'Whether the declared victim groups were net losers from the arrangement.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(monetary_anchor_principle__punctuated_swap_reading, 1960, 1980).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(mone_tr_t1960, monetary_anchor_principle__punctuated_swap_reading, theater_ratio, 1960, 0.12).
narrative_ontology:measurement(mone_tr_t1965, monetary_anchor_principle__punctuated_swap_reading, theater_ratio, 1965, 0.2).
narrative_ontology:measurement(mone_tr_t1968, monetary_anchor_principle__punctuated_swap_reading, theater_ratio, 1968, 0.34).
narrative_ontology:measurement(mone_tr_t1971, monetary_anchor_principle__punctuated_swap_reading, theater_ratio, 1971, 0.48).
narrative_ontology:measurement(mone_tr_t1973, monetary_anchor_principle__punctuated_swap_reading, theater_ratio, 1973, 0.36).
narrative_ontology:measurement(mone_tr_t1976, monetary_anchor_principle__punctuated_swap_reading, theater_ratio, 1976, 0.3).
narrative_ontology:measurement(mone_tr_t1980, monetary_anchor_principle__punctuated_swap_reading, theater_ratio, 1980, 0.28).

% Extraction over time
narrative_ontology:measurement(mone_be_t1960, monetary_anchor_principle__punctuated_swap_reading, base_extractiveness, 1960, 0.14).
narrative_ontology:measurement(mone_be_t1965, monetary_anchor_principle__punctuated_swap_reading, base_extractiveness, 1965, 0.22).
narrative_ontology:measurement(mone_be_t1968, monetary_anchor_principle__punctuated_swap_reading, base_extractiveness, 1968, 0.3).
narrative_ontology:measurement(mone_be_t1971, monetary_anchor_principle__punctuated_swap_reading, base_extractiveness, 1971, 0.46).
narrative_ontology:measurement(mone_be_t1973, monetary_anchor_principle__punctuated_swap_reading, base_extractiveness, 1973, 0.4).
narrative_ontology:measurement(mone_be_t1976, monetary_anchor_principle__punctuated_swap_reading, base_extractiveness, 1976, 0.44).
narrative_ontology:measurement(mone_be_t1980, monetary_anchor_principle__punctuated_swap_reading, base_extractiveness, 1980, 0.42).

% Suppression requirement over time
narrative_ontology:measurement(mone_su_t1960, monetary_anchor_principle__punctuated_swap_reading, suppression_requirement, 1960, 0.22).
narrative_ontology:measurement(mone_su_t1965, monetary_anchor_principle__punctuated_swap_reading, suppression_requirement, 1965, 0.3).
narrative_ontology:measurement(mone_su_t1968, monetary_anchor_principle__punctuated_swap_reading, suppression_requirement, 1968, 0.44).
narrative_ontology:measurement(mone_su_t1971, monetary_anchor_principle__punctuated_swap_reading, suppression_requirement, 1971, 0.38).
narrative_ontology:measurement(mone_su_t1973, monetary_anchor_principle__punctuated_swap_reading, suppression_requirement, 1973, 0.3).
narrative_ontology:measurement(mone_su_t1976, monetary_anchor_principle__punctuated_swap_reading, suppression_requirement, 1976, 0.26).
narrative_ontology:measurement(mone_su_t1980, monetary_anchor_principle__punctuated_swap_reading, suppression_requirement, 1980, 0.36).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(monetary_anchor_principle__punctuated_swap_reading, global_infrastructure).
narrative_ontology:affects_constraint(monetary_anchor_principle__punctuated_swap_reading, monetary_anchor_principle__overdetermined_composite_reading).
narrative_ontology:affects_constraint(monetary_anchor_principle__punctuated_swap_reading, monetary_anchor_principle__triffin_inevitability_reading).

% DUAL FORMULATION NOTE:
% This constraint is one reading of the monetary_anchor_principle kernel. The punctuated reading holds the 1971 transition to be a discrete institutional choice; the composite reading distributes causation across structural pressures; the Triffin reading locates the cause in the reserve-currency gold drain. The readings share a referent - the standing arrangement of dollar-gold convertibility and its suspension - but differ in attribution, and therefore in authored extractiveness: this reading sees a reversible institutional choice with moderate epsilon, while an inevitability reading sees a structural trap with differently distributed epsilon.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

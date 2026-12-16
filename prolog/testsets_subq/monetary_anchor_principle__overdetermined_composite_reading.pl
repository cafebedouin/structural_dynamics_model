% ============================================================================
% CONSTRAINT STORY: monetary_anchor_principle__overdetermined_composite_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [HISTORICAL]
% ============================================================================

:- module(constraint_monetary_anchor_principle__overdetermined_composite_reading, []).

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
    narrative_ontology:cs_created_at/2,
    narrative_ontology:epsilon_provenance/5,
    narrative_ontology:human_readable/2,
    narrative_ontology:topic_domain/2.

/* ==========================================================================
   1. NARRATIVE CONTEXT
   ========================================================================== */

/**
 * CONSTRAINT IDENTIFICATION
 *   constraint_id: monetary_anchor_principle__overdetermined_composite_reading
 *   human_readable: Bretton Woods Gold-Exchange Monetary Anchor (Overdetermined Composite Reading)
 *   domain: economic/political/international_finance
 *
 * SUMMARY:
 *   This constraint is the Bretton Woods gold-exchange anchor as read by the
 *   overdetermined-composite reading: the dollar's convertibility into gold
 *   at $35 per ounce committed the United States to an external parity while
 *   the system's liquidity needs, the fiscal demands of the Vietnam era, an
 *   entrenched Keynesian policy consensus, and rapidly improving capital
 *   mobility each independently eroded the anchor's feasibility. On this
 *   reading the collapse was structural and effectively determined by the
 *   late 1960s; the August 1971 suspension of convertibility formalized an
 *   outcome the causal streams had already produced. It is one of three
 *   readings of the monetary_anchor_principle kernel, alongside
 *   punctuated_swap_reading and triffin_inevitability_reading. Epsilon is
 *   assessed against the standing convertible-anchor arrangement itself, not
 *   against the fiat alternative the reading's proponents prefer.
 *
 * KEY AGENTS:
 *   - us_fiscal_authority: primary beneficiary and administrator (institutional/arbitrage) - issues the reserve liability, sets the gold price, runs the deficits financed by reserve accumulation
 *   - federal_reserve_system: administrator under constraint (institutional/constrained) - manages the parity and domestic policy simultaneously
 *   - dollar_reserve_holding_central_banks: primary target (institutional/constrained) - hold dollar claims inconvertible in aggregate
 *   - keynesian_policy_establishment: beneficiary (organized/mobile) - the demand-management consensus subsidized by the managed economy
 *   - commercial_dollar_banks: beneficiary (powerful/arbitrage) - grow dollar liabilities offshore from the peg's rigidity
 *   - fixed_nominal_creditors: target (powerless/constrained) - carry the removal of the inflation constraint
 *   - eurodollar_market_participants: excluded (organized/arbitrage) - the capital mobility that outruns the controls
 *   - economic_historians_of_monetary_regimes: analytical observer (analytical/analytical) - reconstruct the causal streams
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(monetary_anchor_principle__overdetermined_composite_reading, 0.68).
domain_priors:suppression_score(monetary_anchor_principle__overdetermined_composite_reading, 0.58).
domain_priors:theater_ratio(monetary_anchor_principle__overdetermined_composite_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(monetary_anchor_principle__overdetermined_composite_reading, extractiveness, 0.68).
narrative_ontology:constraint_metric(monetary_anchor_principle__overdetermined_composite_reading, suppression_requirement, 0.58).
narrative_ontology:constraint_metric(monetary_anchor_principle__overdetermined_composite_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(monetary_anchor_principle__overdetermined_composite_reading, accessibility_collapse, 0.42).
narrative_ontology:constraint_metric(monetary_anchor_principle__overdetermined_composite_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(monetary_anchor_principle__overdetermined_composite_reading, tangled_rope).
narrative_ontology:human_readable(monetary_anchor_principle__overdetermined_composite_reading, "Bretton Woods Gold-Exchange Monetary Anchor (Overdetermined Composite Reading)").
narrative_ontology:topic_domain(monetary_anchor_principle__overdetermined_composite_reading, "economic/political/international_finance").

domain_priors:requires_active_enforcement(monetary_anchor_principle__overdetermined_composite_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(monetary_anchor_principle__overdetermined_composite_reading, '2ca8ad24-16e5-4dbb-8dcc-cbecde187f04').
narrative_ontology:cs_kernel_codification('2ca8ad24-16e5-4dbb-8dcc-cbecde187f04', formalized).
narrative_ontology:cs_authority_grounding('2ca8ad24-16e5-4dbb-8dcc-cbecde187f04', extraction).
narrative_ontology:cs_interpretation_layer_present('2ca8ad24-16e5-4dbb-8dcc-cbecde187f04').
narrative_ontology:cs_reading_relation('2ca8ad24-16e5-4dbb-8dcc-cbecde187f04', monetary_anchor_principle__punctuated_swap_reading, influences).
narrative_ontology:cs_reading_relation('2ca8ad24-16e5-4dbb-8dcc-cbecde187f04', monetary_anchor_principle__triffin_inevitability_reading, coexists_with).
narrative_ontology:cs_axiom('2ca8ad24-16e5-4dbb-8dcc-cbecde187f04', foundational, composite_overdetermination_primary).
narrative_ontology:cs_axiom_status(composite_overdetermination_primary, holdable).
narrative_ontology:cs_axiom_grounding('2ca8ad24-16e5-4dbb-8dcc-cbecde187f04', composite_overdetermination_primary, empirically_contingent).
narrative_ontology:cs_axiom('2ca8ad24-16e5-4dbb-8dcc-cbecde187f04', secondary, single_stream_insufficiency).
narrative_ontology:cs_axiom_status(single_stream_insufficiency, holdable).
narrative_ontology:cs_axiom_grounding('2ca8ad24-16e5-4dbb-8dcc-cbecde187f04', single_stream_insufficiency, empirically_contingent).
narrative_ontology:cs_created_at('2ca8ad24-16e5-4dbb-8dcc-cbecde187f04', '').
narrative_ontology:cs_kernel_id(monetary_anchor_principle__overdetermined_composite_reading, monetary_anchor_principle).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(monetary_anchor_principle__overdetermined_composite_reading, us_fiscal_authority).
narrative_ontology:constraint_beneficiary(monetary_anchor_principle__overdetermined_composite_reading, keynesian_policy_establishment).
narrative_ontology:constraint_beneficiary(monetary_anchor_principle__overdetermined_composite_reading, commercial_dollar_banks).
narrative_ontology:constraint_victim(monetary_anchor_principle__overdetermined_composite_reading, dollar_reserve_holding_central_banks).
narrative_ontology:constraint_victim(monetary_anchor_principle__overdetermined_composite_reading, fixed_nominal_creditors).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Issues the dollar liabilities the world holds as reserves, sets the dollar price of gold, and operates the gold window. Runs the deficits that the reserve system finances and decides when convertibility is honored. Its exit is arbitrage-grade: it can change the parity, suspend convertibility, or renegotiate, and it did all three. It experiences the anchor as an administrative dial rather than a binding limit.
narrative_ontology:constraint_stakeholder(monetary_anchor_principle__overdetermined_composite_reading, us_fiscal_authority, agenda_setter,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(monetary_anchor_principle__overdetermined_composite_reading, us_fiscal_authority, beneficiary).

% Manages the money stock and the parity at the same time. Under the anchor, domestic expansion is a claim on the gold stock, so its operating space is written by the convertibility commitment. It organizes swaps and the gold pool, absorbing the contradiction between full-employment commitments and external parity.
narrative_ontology:constraint_stakeholder(monetary_anchor_principle__overdetermined_composite_reading, federal_reserve_system, agenda_setter,
    institutional, biographical, constrained, national).

% The community of economists and policy officials whose framework prioritized demand management over external balance. Its authority grew with the managed economy the anchor permitted; the anchor's discipline was the practical constraint its theories were built to soften. Individual members move freely across institutions, but the consensus itself is what the arrangement subsidized.
narrative_ontology:constraint_stakeholder(monetary_anchor_principle__overdetermined_composite_reading, keynesian_policy_establishment, beneficiary,
    organized, generational, mobile, national).

% Hold and create dollar liabilities outside the convertibility window, operate the growing Eurodollar market, and earn spreads that the fixed parity stabilizes. They move wherever the peg creates a spread; the anchor's rigidity is their margin.
narrative_ontology:constraint_stakeholder(monetary_anchor_principle__overdetermined_composite_reading, commercial_dollar_banks, beneficiary,
    powerful, immediate, arbitrage, global).

% Accumulate dollar claims as reserves against a gold convertibility that cannot be honored in aggregate. They bear the overhang risk: demanding gold destabilizes the system, holding absorbs dollar depreciation. Germany, Japan, and France face different political choices but the same structural position. Their exit is constrained by their own holdings.
narrative_ontology:constraint_stakeholder(monetary_anchor_principle__overdetermined_composite_reading, dollar_reserve_holding_central_banks, payer,
    institutional, biographical, constrained, global).

% Hold nominal claims and unindexed wages. Once the external anchor loosens, adjustment is carried by the erosion of their nominal claims. They have no seat in the negotiations and no route to convertibility; their exit is bounded by savings and labor contracts. They carry the removal of the inflation constraint.
narrative_ontology:constraint_stakeholder(monetary_anchor_principle__overdetermined_composite_reading, fixed_nominal_creditors, payer,
    powerless, biographical, constrained, national).

% Operate the offshore dollar market and move capital across borders faster than controls can be written or enforced. They are outside the official negotiations, but their movement is why the controls fail; their arbitrage is the practical measurement of the anchor's credibility.
narrative_ontology:constraint_stakeholder(monetary_anchor_principle__overdetermined_composite_reading, eurodollar_market_participants, excluded,
    organized, immediate, arbitrage, global).

% Reconstruct the collapse from archives, central-bank records, and price data. They take no part in the transfer, but their readings (event, Triffin, composite) constitute the kernel contest of which this constraint is one reading.
narrative_ontology:constraint_stakeholder(monetary_anchor_principle__overdetermined_composite_reading, economic_historians_of_monetary_regimes, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(monetary_anchor_principle__overdetermined_composite_reading, us_fiscal_authority).
narrative_ontology:fixing_cost_class(monetary_anchor_principle__overdetermined_composite_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provided a common nominal anchor and fixed-but-adjustable parities so international trade, lending, and reserve holding could be contracted without exchange-rate uncertainty, and supplied reserve liquidity through the dollar.
% TRANSFER_FUNCTION: Moved seigniorage and adjustment burden from dollar reserve holders and domestic nominal creditors to the US fiscal authority and its policy coalition: the world financed US deficits by holding dollar claims at a fixed gold price, while adjustment discipline fell asymmetrically on surplus countries and fixed-income holders.
% ABSENT_VOICES: Developing-country commodity exporters and unindexed wage earners had no seat at the Treasury, central-bank, or IMF tables that set parities; future claim holders inherited the inflation constraint once it was removed. They would object to the asymmetry, but the institutions that decided parities did not include them.
% DISAPPEARANCE_RATIONALE: Parities, reserve management, central-bank operating procedures, and inflation outcomes were organized around the anchor; its removal in 1971-1973 reorganized exchange-rate regimes and monetary policy worldwide.
% FOUNDING_PROBLEM: Reconstruct a stable international payments system after the interwar breakdown: fixed-but-adjustable parities with a gold-convertible dollar, so trade could expand without competitive devaluation or deflationary rigidity.
% FOUNDING_PROBLEM_CORROBORATION: The US Treasury and Federal Reserve attest the anchor's continuing legitimacy, but attestation from the benefiting seat is not corroboration. From outside the benefiting parties: gold demands by the Banque de France, Bundesbank reserve testimony, IMF archival histories, and the economic-history literature (Eichengreen, Bordo, James, Garber) document that the convertible anchor's founding problem was exhausted by the late 1960s and that the arrangement was superseded rather than solved.
narrative_ontology:disappearance_verdict(monetary_anchor_principle__overdetermined_composite_reading, world_rearranges).
narrative_ontology:founding_problem_status(monetary_anchor_principle__overdetermined_composite_reading, dead).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(monetary_anchor_principle__overdetermined_composite_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(monetary_anchor_principle__overdetermined_composite_reading, 'none', 1).
narrative_ontology:epsilon_provenance(monetary_anchor_principle__overdetermined_composite_reading, 0.68, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(monetary_anchor_principle__overdetermined_composite_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(monetary_anchor_principle__overdetermined_composite_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(monetary_anchor_principle__overdetermined_composite_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored descriptively and independently of the claimed type. Extractiveness is 0.68 at the end of the interval: the anchor transferred real resources (seigniorage, deficit financing) from reserve holders and nominal creditors to the issuer and its policy coalition while still delivering a genuine payments-coordination function. Suppression is 0.58: capital controls, gold clauses, central-bank swaps, and cooperative gold-pool operations held the parity, but market evasion grew through the 1960s. Theater is 0.45 and rising: by the late 1960s the defense of the parity was increasingly performative, sustaining the appearance of convertibility rather than its substance. Accessibility collapse is 0.42 because reform alternatives (wider bands, a higher gold price, SDR liquidity, floating) were genuinely available and discussed; resistance is 0.60 from gold-demanding governments, creditors, and speculative flows. The temporal series uses one shared grid so every metric is authored at every point: suppression peaks just before the 1971 closure and then falls, because the convertibility-defense apparatus was retired while the extraction continued. Claim and metrics are independent authored facts: the claim is tangled_rope, and the metrics record what the historical sequence shows.
 *
 * PERSPECTIVAL GAP:
 *   Seats experience the same anchor differently. The issuing fiscal authority experiences it as an administrative dial it can turn (arbitrage-grade exit). Reserve-holding central banks experience it as a one-way option: gold convertibility is promised but cannot be honored in aggregate, so their exit is constrained by their own holdings. Fixed nominal creditors experience the discipline as something enforced on them and relaxed for the issuer. Commercial banks experience the peg as a spread to arbitrage. The engine computes these per-seat classifications from the declared structural data; the divergence is structural, not a difference of opinion.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: us_fiscal_authority collects seigniorage and financing capacity (d near the beneficiary end); the Keynesian policy establishment and dollar banks collect policy authority and spreads (low d). Victims: reserve-holding central banks and fixed nominal creditors bear the transfer (d near the target end). The excluded Eurodollar participants are neither beneficiary nor victim in the declared transfer; they are arbitrageurs whose mobility measures the anchor's credibility.
 *
 * MANDATROPHY ANALYSIS:
 *   The convertibility mandate outlived its function: the gold parity ceased to be a workable discipline by the late 1960s while the reserve-currency arrangement kept delivering seigniorage, which is why the R5 founding-problem status is dead while the world would still rearrange if the constraint vanished. The cost of restoring credible convertibility was prohibitive relative to the benefit, while the cost of abolition was cheap - which is why abolition happened. Classification is tangled_rope rather than snare because the payments-coordination function was real and continued to be demanded after the anchor's death; rather than piton because the extraction remained concentrated and actively administered by a beneficiary with the power to change the rule, not diffuse theatrical inertia. Coordination and extraction ride the same structure: the reserve role that provided liquidity also captured the adjustment burden.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement between the three readings of monetary_anchor_principle actually located?',
    'Structural comparison of the readings: same actors and dates, different causal weights; resolve by counterfactual analysis of which pressures were independently sufficient.',
    'If the punctuated reading better fits the record, this constraint''s inevitability claim weakens and its extraction is more attributable to a contingent decision; if the Triffin reading fits, the other causal streams are epiphenomenal and this reading collapses into it.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Committer-axis under-determination: event vs. single structural cause vs. composite.').

omega_variable(
    single_cause_sufficiency,
    'Was the Triffin liquidity-confidence dilemma alone sufficient to force the transition, making the fiscal, ideological, and technological streams redundant?',
    'Archival counterfactual: whether a reserve-currency issuer could have sustained convertibility with a different gold price or SDR liquidity absent the fiscal and capital-mobility pressures.',
    'If sufficient, this reading reduces to triffin_inevitability_reading and the tangled-rope account narrows to reserve-issuer extraction alone.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(single_cause_sufficiency, empirical, 'Whether the composite is genuinely overdetermined or Triffin is doing all the work.').

omega_variable(
    counterfactual_policy_space,
    'Could a higher gold price, wider bands, SDR liquidity, and coordinated adjustment have sustained the anchor past 1971?',
    'Analysis of contemporaneous reform proposals (Rueff, Stamp, Bernstein) and their political feasibility in the 1965-1971 records.',
    'If yes, the inevitability claim weakens and the US refusal to adjust becomes the larger extraction component; if no, structural overdetermination is confirmed.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(counterfactual_policy_space, empirical, 'Whether the policy space was genuinely closed by the late 1960s.').

omega_variable(
    beneficiary_structure_ambiguity,
    'Did the reserve-currency arrangement primarily serve US fiscal capacity, or did it provide a widely shared global liquidity good?',
    'Distributional accounting of seigniorage gains, liquidity benefits, and adjustment costs across holders and issuers.',
    'If the liquidity benefit was widely shared, d for the fiscal authority rises toward symmetric and the claim moves from tangled_rope toward rope; if gains concentrated, toward snare.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(beneficiary_structure_ambiguity, conceptual, 'Whether the reserve role was extraction or collective liquidity provision.').

omega_variable(
    gold_scarcity_naturalness,
    'Is gold scarcity a natural constraint (mining limits) or a constructed one (the political choice to anchor to gold)?',
    'Comparison with commodity-reserve and fiat alternatives available at the time; whether the scarcity bound was binding independently of the anchor choice.',
    'If constructed, one of the reading''s upstream ''mountain'' streams is itself a policy artifact, lowering the overdetermination claim''s naturalness.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(gold_scarcity_naturalness, conceptual, 'Whether the gold constraint is natural or chosen.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(monetary_anchor_principle__overdetermined_composite_reading, 1958, 1971).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(mone_tr_t1958, monetary_anchor_principle__overdetermined_composite_reading, theater_ratio, 1958, 0.14).
narrative_ontology:measurement(mone_tr_t1961, monetary_anchor_principle__overdetermined_composite_reading, theater_ratio, 1961, 0.19).
narrative_ontology:measurement(mone_tr_t1964, monetary_anchor_principle__overdetermined_composite_reading, theater_ratio, 1964, 0.26).
narrative_ontology:measurement(mone_tr_t1967, monetary_anchor_principle__overdetermined_composite_reading, theater_ratio, 1967, 0.34).
narrative_ontology:measurement(mone_tr_t1970, monetary_anchor_principle__overdetermined_composite_reading, theater_ratio, 1970, 0.41).
narrative_ontology:measurement(mone_tr_t1971, monetary_anchor_principle__overdetermined_composite_reading, theater_ratio, 1971, 0.45).

% Extraction over time
narrative_ontology:measurement(mone_be_t1958, monetary_anchor_principle__overdetermined_composite_reading, base_extractiveness, 1958, 0.5).
narrative_ontology:measurement(mone_be_t1961, monetary_anchor_principle__overdetermined_composite_reading, base_extractiveness, 1961, 0.54).
narrative_ontology:measurement(mone_be_t1964, monetary_anchor_principle__overdetermined_composite_reading, base_extractiveness, 1964, 0.58).
narrative_ontology:measurement(mone_be_t1967, monetary_anchor_principle__overdetermined_composite_reading, base_extractiveness, 1967, 0.62).
narrative_ontology:measurement(mone_be_t1970, monetary_anchor_principle__overdetermined_composite_reading, base_extractiveness, 1970, 0.66).
narrative_ontology:measurement(mone_be_t1971, monetary_anchor_principle__overdetermined_composite_reading, base_extractiveness, 1971, 0.68).

% Suppression requirement over time
narrative_ontology:measurement(mone_su_t1958, monetary_anchor_principle__overdetermined_composite_reading, suppression_requirement, 1958, 0.34).
narrative_ontology:measurement(mone_su_t1961, monetary_anchor_principle__overdetermined_composite_reading, suppression_requirement, 1961, 0.43).
narrative_ontology:measurement(mone_su_t1964, monetary_anchor_principle__overdetermined_composite_reading, suppression_requirement, 1964, 0.5).
narrative_ontology:measurement(mone_su_t1967, monetary_anchor_principle__overdetermined_composite_reading, suppression_requirement, 1967, 0.56).
narrative_ontology:measurement(mone_su_t1970, monetary_anchor_principle__overdetermined_composite_reading, suppression_requirement, 1970, 0.61).
narrative_ontology:measurement(mone_su_t1971, monetary_anchor_principle__overdetermined_composite_reading, suppression_requirement, 1971, 0.58).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(monetary_anchor_principle__overdetermined_composite_reading, global_infrastructure).
narrative_ontology:affects_constraint(monetary_anchor_principle__overdetermined_composite_reading, monetary_anchor_principle__punctuated_swap_reading).
narrative_ontology:affects_constraint(monetary_anchor_principle__overdetermined_composite_reading, monetary_anchor_principle__triffin_inevitability_reading).

% DUAL FORMULATION NOTE:
% Family decomposition of monetary_anchor_principle: overdetermined_composite_reading (this story) treats the transition as the convergence of four streams; triffin_inevitability_reading reduces it to the liquidity-confidence dilemma; punctuated_swap_reading locates it in the 1971 decision. All three share the same referent arrangement but differ in epsilon because they locate different amounts of structural determination - this reading's epsilon is high because the arrangement is not reversible without addressing every stream, while the punctuated reading implies a more decision-contingent epsilon.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

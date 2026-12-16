% ============================================================================
% CONSTRAINT STORY: bitcoin_whitepaper__digital_gold_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_bitcoin_whitepaper__digital_gold_reading, []).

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
 *   constraint_id: bitcoin_whitepaper__digital_gold_reading
 *   human_readable: Bitcoin as Scarce Digital Store of Value (Digital Gold Reading)
 *   domain: cryptocurrency_economics/monetary_systems
 *
 * SUMMARY:
 *   This constraint is the digital_gold_reading of the bitcoin_whitepaper
 *   kernel: the reading under which Bitcoin's product is a fixed-supply
 *   savings asset and settlement is the service that protects it. The same
 *   whitepaper text supports a p2p_cash_reading (cheap, censorship-resistant
 *   exchange) and a protocol_ossification_reading (change is illegitimate
 *   absent near-universal consensus). These are structurally distinct
 *   constraints, not one constraint seen from three angles: the digital gold
 *   reading's beneficiary set is early holders, hashrate providers, and
 *   custodial intermediaries, and its victim set is late entrants priced out
 *   by appreciation and small transactors priced out by the fee market; the
 *   p2p cash reading locates the cost in the exclusion of cheap payments and
 *   its victims among censored transactors. Their epsilon values differ for
 *   that reason. This story is one reading with one epsilon; the family is
 *   linked through network.affects_constraints.
 *
 * KEY AGENTS:
 *   - long_term_holders: primary beneficiary (powerful/mobile) â capture appreciation
 *   - hashrate_providers: agenda-setter and beneficiary (organized/mobile) â collect subsidy and fees
 *   - custodial_intermediaries: beneficiary (institutional/mobile) â collect custody and trading fees
 *   - protocol_maintainers: agenda-setter (organized/constrained) â preserve the issuance schedule
 *   - late_entrants: primary target (powerless/constrained) â buy at prices set by earlier holders
 *   - low_value_transactors: target (powerless/trapped) â excluded from base-layer settlement
 *   - medium_of_exchange_advocates: excluded (moderate/constrained) â would object that savings use has subordinated payments
 *   - monetary_authorities: observer (institutional/analytical) â the inflation reference the hedge is measured against
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(bitcoin_whitepaper__digital_gold_reading, 0.55).
domain_priors:suppression_score(bitcoin_whitepaper__digital_gold_reading, 0.25).
domain_priors:theater_ratio(bitcoin_whitepaper__digital_gold_reading, 0.32).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(bitcoin_whitepaper__digital_gold_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(bitcoin_whitepaper__digital_gold_reading, suppression_requirement, 0.25).
narrative_ontology:constraint_metric(bitcoin_whitepaper__digital_gold_reading, theater_ratio, 0.32).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(bitcoin_whitepaper__digital_gold_reading, accessibility_collapse, 0.3).
narrative_ontology:constraint_metric(bitcoin_whitepaper__digital_gold_reading, resistance, 0.4).

% --- Constraint claim ---
narrative_ontology:constraint_claim(bitcoin_whitepaper__digital_gold_reading, tangled_rope).
narrative_ontology:human_readable(bitcoin_whitepaper__digital_gold_reading, "Bitcoin as Scarce Digital Store of Value (Digital Gold Reading)").
narrative_ontology:topic_domain(bitcoin_whitepaper__digital_gold_reading, "cryptocurrency_economics/monetary_systems").

domain_priors:requires_active_enforcement(bitcoin_whitepaper__digital_gold_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(bitcoin_whitepaper__digital_gold_reading, 'd61e0782-3993-4477-b135-172d42d66096').
narrative_ontology:cs_kernel_codification('d61e0782-3993-4477-b135-172d42d66096', fixed_text).
narrative_ontology:cs_authority_grounding('d61e0782-3993-4477-b135-172d42d66096', practice).
narrative_ontology:cs_interpretation_layer_present('d61e0782-3993-4477-b135-172d42d66096').
narrative_ontology:cs_reading_relation('d61e0782-3993-4477-b135-172d42d66096', bitcoin_whitepaper__p2p_cash_reading, influences).
narrative_ontology:cs_reading_relation('d61e0782-3993-4477-b135-172d42d66096', bitcoin_whitepaper__protocol_ossification_reading, coexists_with).
narrative_ontology:cs_axiom('d61e0782-3993-4477-b135-172d42d66096', foundational, scarce_supply_is_the_primary_monetary_product).
narrative_ontology:cs_axiom_status(scarce_supply_is_the_primary_monetary_product, holdable).
narrative_ontology:cs_axiom_grounding('d61e0782-3993-4477-b135-172d42d66096', scarce_supply_is_the_primary_monetary_product, instrumental).
narrative_ontology:cs_axiom('d61e0782-3993-4477-b135-172d42d66096', secondary, fee_market_is_the_legitimate_block_space_allocator).
narrative_ontology:cs_axiom_status(fee_market_is_the_legitimate_block_space_allocator, holdable).
narrative_ontology:cs_axiom_grounding('d61e0782-3993-4477-b135-172d42d66096', fee_market_is_the_legitimate_block_space_allocator, empirically_contingent).
narrative_ontology:cs_reference_frame('d61e0782-3993-4477-b135-172d42d66096', self_custodial_hard_money_savings).
narrative_ontology:cs_drift_state('d61e0782-3993-4477-b135-172d42d66096', contemporary_custodial_fund_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('d61e0782-3993-4477-b135-172d42d66096', '').
narrative_ontology:cs_kernel_id(bitcoin_whitepaper__digital_gold_reading, bitcoin_whitepaper).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(bitcoin_whitepaper__digital_gold_reading, long_term_holders).
narrative_ontology:constraint_beneficiary(bitcoin_whitepaper__digital_gold_reading, hashrate_providers).
narrative_ontology:constraint_beneficiary(bitcoin_whitepaper__digital_gold_reading, custodial_intermediaries).
narrative_ontology:constraint_victim(bitcoin_whitepaper__digital_gold_reading, late_entrants).
narrative_ontology:constraint_victim(bitcoin_whitepaper__digital_gold_reading, low_value_transactors).
narrative_ontology:constraint_vindicates(bitcoin_whitepaper__digital_gold_reading, credible_scarcity_without_issuer).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hold the asset as savings against depreciating currencies. They gain from every later buyer because supply cannot expand, they set the public narrative that the asset is savings rather than payment, and they can sell at any time, so their commitment is voluntary.
narrative_ontology:constraint_stakeholder(bitcoin_whitepaper__digital_gold_reading, long_term_holders, beneficiary,
    powerful, generational, mobile, global).

% Operate mining hardware that orders the ledger and enforces the consensus rules. They receive the block subsidy and transaction fees; as the subsidy halves, fee revenue becomes their income, which aligns them with high-value settlement over cheap payments. They can redeploy hardware or shut it down.
narrative_ontology:constraint_stakeholder(bitcoin_whitepaper__digital_gold_reading, hashrate_providers, agenda_setter,
    organized, biographical, mobile, global).
narrative_ontology:stakeholder_secondary_role(bitcoin_whitepaper__digital_gold_reading, hashrate_providers, beneficiary).

% Exchanges, fund sponsors, and custodians hold coins for clients and take fees on entry, exit, and holding. They widen access for those who cannot self-custody, concentrate ownership, and mediate the savings function through regulated rails that policy can close.
narrative_ontology:constraint_stakeholder(bitcoin_whitepaper__digital_gold_reading, custodial_intermediaries, beneficiary,
    institutional, biographical, mobile, global).

% Core developers and full-node operators who maintain the consensus rules. Under this reading their mandate is to preserve the fixed issuance schedule and refuse changes that would weaken the scarcity property; their work is conservative and socially enforced, and a fork is the only route around them.
narrative_ontology:constraint_stakeholder(bitcoin_whitepaper__digital_gold_reading, protocol_maintainers, agenda_setter,
    organized, generational, constrained, global).

% Buy into a fixed supply after most of the appreciation has already happened. Every purchase pays earlier holders the difference between their cost and the current price; the alternatives are to stay out and forgo the hedge, or to buy anyway. Holding for years is required to avoid regret, and the price is set by those already positioned.
narrative_ontology:constraint_stakeholder(bitcoin_whitepaper__digital_gold_reading, late_entrants, payer,
    powerless, biographical, constrained, global).

% Need cheap settlement for small payments or remittances and cannot outbid high-value transfers for block space. They are pushed toward custodial or off-chain layers where they take counterparty risk, or they are excluded; under this reading their exclusion is an acceptable cost of securing the settlement layer.
narrative_ontology:constraint_stakeholder(bitcoin_whitepaper__digital_gold_reading, low_value_transactors, payer,
    powerless, immediate, trapped, global).

% Hold the view, expressed in the p2p cash reading, that the asset should prioritize cheap, censorship-resistant payments. They would argue against optimizing for savings, but block space is allocated by fee bids rather than debate, so their objection has no channel inside the arrangement.
narrative_ontology:constraint_stakeholder(bitcoin_whitepaper__digital_gold_reading, medium_of_exchange_advocates, excluded,
    moderate, biographical, constrained, global).

% Central banks and treasuries whose issuance and inflation record is the reference against which the hedge claim is judged. They do not participate in the arrangement, but their policy determines whether the hedge works, and their banking and regulatory rules shape who can reach it.
narrative_ontology:constraint_stakeholder(bitcoin_whitepaper__digital_gold_reading, monetary_authorities, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(bitcoin_whitepaper__digital_gold_reading, long_term_holders).
narrative_ontology:fixing_cost_class(bitcoin_whitepaper__digital_gold_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a single agreed ledger with a fixed issuance schedule enforced by open-source rules rather than an issuer, so any participant can verify scarcity and settle ownership transfers without trusting a central party not to inflate or reverse them.
% TRANSFER_FUNCTION: Moves purchasing power from later buyers to earlier holders through appreciation; moves block space from low-fee to high-fee transactions; moves block subsidy and fees to hashrate providers; moves custody, trading, and access fees to intermediaries.
% ABSENT_VOICES: People who need a cheap, censorship-resistant medium of exchange rather than a savings asset: remittance senders, unbanked households, merchants accepting small payments. They appear here only as the excluded medium_of_exchange_advocates seat; the p2p cash reading is where their objection would live.
% DISAPPEARANCE_RATIONALE: If the arrangement vanished overnight, holders' balance sheets, mining infrastructure, custody and fund businesses, and the inflation-hedge narrative would all have to reorganize; the underlying demand for a non-sovereign savings asset would migrate to substitutes rather than disappear. The world would not be unchanged for the seats that depend on it.
% FOUNDING_PROBLEM: Electronic money needed an issuer, and an issuer can inflate, censor, and fail; two parties transacting online also needed to agree on ownership without a trusted third party.
% FOUNDING_PROBLEM_CORROBORATION: The holder community attests the inflation problem as live, which is self-serving. Outside the beneficiary set, hard-money economists and central-bank researchers accept that credible scarcity is a real monetary problem, while payments researchers and Lightning developers attest that the exchange problem remains unsolved on the base layer and has been pushed to layered or custodial rails. No one outside the holder set attests that the present arrangement is the best available answer to both halves.
narrative_ontology:disappearance_verdict(bitcoin_whitepaper__digital_gold_reading, world_rearranges).
narrative_ontology:founding_problem_status(bitcoin_whitepaper__digital_gold_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(bitcoin_whitepaper__digital_gold_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(bitcoin_whitepaper__digital_gold_reading, 'none', 1).
narrative_ontology:epsilon_provenance(bitcoin_whitepaper__digital_gold_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(bitcoin_whitepaper__digital_gold_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(bitcoin_whitepaper__digital_gold_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(bitcoin_whitepaper__digital_gold_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.55) is substantial but not dominant: the arrangement coordinates something real (credible scarcity and settlement finality without an issuer) while moving value from later buyers to earlier holders and from transactors to block-space winners. Suppression (0.25) is low by the standards of most constraints because exit by selling is always available and no one is coerced into holding; the residual is gatekeeping at on-ramps and the exclusion of low-fee transactions. Theater (0.32) reflects that part of the savings function is delivered (verifiable scarcity) and part is narrative (the inflation hedge is weak in short samples). Accessibility collapse (0.30) is low: alternatives are abundant, so the constraint must compete rather than foreclose. Resistance (0.40) comes from payment-oriented holders, regulators, and critics. The measurement series share one time grid (0, 4, 8, 12, 16) so every tracked metric has an authored value at every point.
 *
 * PERSPECTIVAL GAP:
 *   From the holder seat this is sound money with a bright adoption curve; from the late entrant seat it is an asset whose entry price already contains other people's gains; from the small transactor seat it is a queue they cannot afford; from the miner seat it is a business whose margin depends on fee pressure; from the custodian seat it is a fee stream mediated by regulators. The engine computes each seat's classification from power, exit, and beneficiary/victim position; the authored claim does not adjudicate among them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries get low d: long_term_holders (mobile exit, powerful), hashrate_providers (organized, mobile: hash can be redeployed or switched off), custodial_intermediaries (institutional, mobile). Targets get high d: late_entrants (constrained: the exits are to buy anyway or to forgo the hedge), low_value_transactors (trapped: their use case has no base-layer path). late_entrants sit nearer the target end than a purely voluntary buyer would because the alternative is exclusion from the asset class rather than an equivalent substitute. No directionality overrides are declared: the structural declarations already distinguish the seats.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem has two halves with different status. The payments half (a trusted third party in electronic transactions) is at best partially addressed on the base layer, and the fee market addresses it less over time. The savings half (issuer inflation) remains live for anyone holding a depreciating currency. The R5 status is contested for that reason, and the disappearance verdict is world_rearranges because holders, miners, and custodians actually depend on the arrangement. A pure snare classification would ignore the genuine coordination: open participation, verifiable supply, finality without an issuer. A pure rope classification would ignore the asymmetric transfer to early holders and the fee-market exclusion. Tangled rope records both, and the claim is authored independently of the metrics so the engine can measure any divergence.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_locus_digital_gold,
    'This constraint is the digital_gold_reading of the bitcoin_whitepaper kernel: what structural element distinguishes it from the p2p_cash_reading and the protocol_ossification_reading?',
    'Compare the compiled stories: the readings differ in the purpose assigned to block space (savings settlement vs. cheap exchange) and in what legitimizes protocol change (market adoption vs. near-universal consensus).',
    'If the readings turn out to differ only in rhetoric, they should be merged into one constraint; if they differ in beneficiary and victim sets, as the fee market suggests, they are distinct constraints linked by network edges.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_locus_digital_gold, conceptual, 'Where the three whitepaper readings structurally diverge.').

omega_variable(
    inflation_hedge_empirical_status,
    'Does the scarce-supply property actually deliver an inflation hedge, or is the hedge narrative doing work the correlation data does not support?',
    'Long-horizon correlation of returns with realized inflation and with liquidity conditions across multiple monetary regimes.',
    'If the hedge fails empirically, part of the savings function is narrative rather than delivered service, raising the theater ratio and weakening the coordination half.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(inflation_hedge_empirical_status, empirical, 'Whether digital gold delivers the hedge it promises.').

omega_variable(
    fee_market_security_sustainability,
    'Can transaction fees sustain the security budget as the block subsidy halves, without fees rising so high that only large settlements remain viable?',
    'Track fee revenue as a share of miner income across halving epochs and observe settlement demand elasticity.',
    'If fees cannot sustain security at accessible levels, the arrangement either takes more from transactors or degrades its security property; either outcome shifts the extraction balance.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(fee_market_security_sustainability, empirical, 'Whether the fee market can fund security without excluding small payments.').

omega_variable(
    late_entrant_cost_voluntary_or_structural,
    'Is the late entrant''s cost a voluntary market price, or a structural exclusion from the hedge at any reasonable price?',
    'Compare wealth-adjusted participation rates and entry cost across income groups; measure the share of supply held by cohorts by entry date.',
    'If entry is genuinely voluntary and the asset is one option among many, the victim status weakens and the arrangement moves toward rope; if entrants are priced out structurally, the snare-ward reading strengthens.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(late_entrant_cost_voluntary_or_structural, conceptual, 'Whether late entrants are priced out or merely pay a market price.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(bitcoin_whitepaper__digital_gold_reading, 0, 16).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(bitc_tr_t0, bitcoin_whitepaper__digital_gold_reading, theater_ratio, 0, 0.04).
narrative_ontology:measurement(bitc_tr_t4, bitcoin_whitepaper__digital_gold_reading, theater_ratio, 4, 0.1).
narrative_ontology:measurement(bitc_tr_t8, bitcoin_whitepaper__digital_gold_reading, theater_ratio, 8, 0.17).
narrative_ontology:measurement(bitc_tr_t12, bitcoin_whitepaper__digital_gold_reading, theater_ratio, 12, 0.25).
narrative_ontology:measurement(bitc_tr_t16, bitcoin_whitepaper__digital_gold_reading, theater_ratio, 16, 0.32).

% Extraction over time
narrative_ontology:measurement(bitc_be_t0, bitcoin_whitepaper__digital_gold_reading, base_extractiveness, 0, 0.08).
narrative_ontology:measurement(bitc_be_t4, bitcoin_whitepaper__digital_gold_reading, base_extractiveness, 4, 0.2).
narrative_ontology:measurement(bitc_be_t8, bitcoin_whitepaper__digital_gold_reading, base_extractiveness, 8, 0.34).
narrative_ontology:measurement(bitc_be_t12, bitcoin_whitepaper__digital_gold_reading, base_extractiveness, 12, 0.46).
narrative_ontology:measurement(bitc_be_t16, bitcoin_whitepaper__digital_gold_reading, base_extractiveness, 16, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(bitc_su_t0, bitcoin_whitepaper__digital_gold_reading, suppression_requirement, 0, 0.05).
narrative_ontology:measurement(bitc_su_t4, bitcoin_whitepaper__digital_gold_reading, suppression_requirement, 4, 0.1).
narrative_ontology:measurement(bitc_su_t8, bitcoin_whitepaper__digital_gold_reading, suppression_requirement, 8, 0.16).
narrative_ontology:measurement(bitc_su_t12, bitcoin_whitepaper__digital_gold_reading, suppression_requirement, 12, 0.21).
narrative_ontology:measurement(bitc_su_t16, bitcoin_whitepaper__digital_gold_reading, suppression_requirement, 16, 0.25).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(bitcoin_whitepaper__digital_gold_reading, resource_allocation).
narrative_ontology:affects_constraint(bitcoin_whitepaper__digital_gold_reading, bitcoin_whitepaper__p2p_cash_reading).
narrative_ontology:affects_constraint(bitcoin_whitepaper__digital_gold_reading, bitcoin_whitepaper__protocol_ossification_reading).

% DUAL FORMULATION NOTE:
% The whitepaper label covers at least three structurally distinct claims. The digital gold reading treats scarcity as the product; the p2p cash reading treats cheap exchange as the product; the ossification reading concerns the legitimacy of change rather than the purpose of the asset. They share a kernel and a text but not an epsilon, a beneficiary set, or a victim set, so they are authored as separate constraints linked by network edges rather than as one constraint with a measurement parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

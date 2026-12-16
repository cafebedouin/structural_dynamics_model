% ============================================================================
% CONSTRAINT STORY: bitcoin_whitepaper_purpose__electronic_cash_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_bitcoin_whitepaper_purpose__electronic_cash_reading, []).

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
 *   constraint_id: bitcoin_whitepaper_purpose__electronic_cash_reading
 *   human_readable: Binding Cash Telos: Everyday Payments with Low Fees
 *   domain: distributed systems / monetary theory / technology governance
 *
 * SUMMARY:
 *   This constraint is the electronic-cash reading of the bitcoin
 *   whitepaper's purpose kernel: the claim that the title's 'cash' is a
 *   binding design commitment, so the system must remain usable for everyday
 *   transactions at low fees. The same text is read differently by different
 *   parties; this story instantiates one reading and does not average over
 *   the others. The arrangement it describes coordinates real exchange (a
 *   shared settlement medium without a trusted mint) while distributing costs
 *   unevenly: payment processors and low-value transactors gain from cheap
 *   payment flow, while node operators absorb the storage and bandwidth costs
 *   of the capacity that makes it possible. The metrics describe how the
 *   arrangement has actually operated, not the reading's ideal: extraction
 *   rose as block space became scarce and payment intermediation matured. The
 *   claimed type is authored independently of the metrics and of any
 *   predicted engine output.
 *
 * KEY AGENTS:
 *   - core_protocol_developers: agenda setter (organized/constrained) â maintains consensus rules and decides capacity and fee policy
 *   - payment_processors: primary beneficiary (organized/mobile) â captures merchant payment flow and settlement spreads
 *   - low_value_transactors: beneficiary (powerless/constrained) â everyday spenders priced out when fees rise
 *   - merchant_payment_adopters: beneficiary and secondary payer (moderate/mobile) â gains cheap settlement, pays processing fees
 *   - node_operators: primary target (moderate/constrained) â bears storage and bandwidth costs with no transfer back
 *   - miners: payer and secondary beneficiary (organized/mobile) â per-transaction fee revenue compressed, total volume expanded
 *   - remittance_dependent_households: excluded (powerless/constrained) â would gain most from cheap cash, absent from governance
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(bitcoin_whitepaper_purpose__electronic_cash_reading, 0.58).
domain_priors:suppression_score(bitcoin_whitepaper_purpose__electronic_cash_reading, 0.45).
domain_priors:theater_ratio(bitcoin_whitepaper_purpose__electronic_cash_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(bitcoin_whitepaper_purpose__electronic_cash_reading, extractiveness, 0.58).
narrative_ontology:constraint_metric(bitcoin_whitepaper_purpose__electronic_cash_reading, suppression_requirement, 0.45).
narrative_ontology:constraint_metric(bitcoin_whitepaper_purpose__electronic_cash_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(bitcoin_whitepaper_purpose__electronic_cash_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(bitcoin_whitepaper_purpose__electronic_cash_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(bitcoin_whitepaper_purpose__electronic_cash_reading, tangled_rope).
narrative_ontology:human_readable(bitcoin_whitepaper_purpose__electronic_cash_reading, "Binding Cash Telos: Everyday Payments with Low Fees").
narrative_ontology:topic_domain(bitcoin_whitepaper_purpose__electronic_cash_reading, "distributed systems / monetary theory / technology governance").

domain_priors:requires_active_enforcement(bitcoin_whitepaper_purpose__electronic_cash_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(bitcoin_whitepaper_purpose__electronic_cash_reading, '35c2d105-d671-4f6a-9783-c78bef8da39d').
narrative_ontology:cs_kernel_codification('35c2d105-d671-4f6a-9783-c78bef8da39d', fixed_text).
narrative_ontology:cs_authority_grounding('35c2d105-d671-4f6a-9783-c78bef8da39d', distributed).
narrative_ontology:cs_reading_relation('35c2d105-d671-4f6a-9783-c78bef8da39d', bitcoin_whitepaper_purpose__store_of_value_reading, coexists_with).
narrative_ontology:cs_axiom('35c2d105-d671-4f6a-9783-c78bef8da39d', foundational, cash_telos_binds_protocol_design).
narrative_ontology:cs_axiom_status(cash_telos_binds_protocol_design, holdable).
narrative_ontology:cs_axiom_grounding('35c2d105-d671-4f6a-9783-c78bef8da39d', cash_telos_binds_protocol_design, conventional).
narrative_ontology:cs_axiom('35c2d105-d671-4f6a-9783-c78bef8da39d', secondary, low_fee_everyday_use_is_the_success_test).
narrative_ontology:cs_axiom_status(low_fee_everyday_use_is_the_success_test, holdable).
narrative_ontology:cs_axiom_grounding('35c2d105-d671-4f6a-9783-c78bef8da39d', low_fee_everyday_use_is_the_success_test, instrumental).
narrative_ontology:cs_reference_frame('35c2d105-d671-4f6a-9783-c78bef8da39d', peer_to_peer_electronic_cash_payment_network).
narrative_ontology:cs_drift_state('35c2d105-d671-4f6a-9783-c78bef8da39d', post_capacity_wars_settlement_era, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('35c2d105-d671-4f6a-9783-c78bef8da39d', '').
narrative_ontology:cs_kernel_id(bitcoin_whitepaper_purpose__electronic_cash_reading, bitcoin_whitepaper_purpose).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(bitcoin_whitepaper_purpose__electronic_cash_reading, payment_processors).
narrative_ontology:constraint_beneficiary(bitcoin_whitepaper_purpose__electronic_cash_reading, low_value_transactors).
narrative_ontology:constraint_beneficiary(bitcoin_whitepaper_purpose__electronic_cash_reading, merchant_payment_adopters).
narrative_ontology:constraint_victim(bitcoin_whitepaper_purpose__electronic_cash_reading, node_operators).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(bitcoin_whitepaper_purpose__electronic_cash_reading, miners).
narrative_ontology:constraint_victim(bitcoin_whitepaper_purpose__electronic_cash_reading, merchant_payment_adopters).
narrative_ontology:constraint_victim(bitcoin_whitepaper_purpose__electronic_cash_reading, miners).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Maintain the consensus rules and the review process that decides which changes are considered. The cash reading makes them the seat that must weigh capacity, fee policy, and payment usability against validation costs, and the 2015-2017 capacity conflict showed that even a large industry coalition could not force a rule change past them. Exit means leaving the project; the code and the social consensus around it persist without any one maintainer.
narrative_ontology:constraint_stakeholder(bitcoin_whitepaper_purpose__electronic_cash_reading, core_protocol_developers, agenda_setter,
    organized, generational, constrained, global).

% Operate merchant checkout, instant conversion to local currency, and settlement. They earn a spread or fee on every payment, so both cheap settlement and growing merchant acceptance expand their business. They support many assets and can route around any single chain, which makes them the most mobile party in the arrangement.
narrative_ontology:constraint_stakeholder(bitcoin_whitepaper_purpose__electronic_cash_reading, payment_processors, beneficiary,
    organized, biographical, mobile, global).

% Spend small amounts: purchases, tips, remittances to family. They compete for block space with larger and more urgent transfers, so their payments are the first to become uneconomic when fees rise. Low fees and expanded capacity serve them directly, but they have no governance channel and depend on whatever rail their counterparty accepts.
narrative_ontology:constraint_stakeholder(bitcoin_whitepaper_purpose__electronic_cash_reading, low_value_transactors, beneficiary,
    powerless, immediate, constrained, global).

% Accept bitcoin through a processor for goods and services. Cheap settlement widens their margin and attracts payment-focused customers, but they pay processing fees and absorb the operational work of supporting an extra rail. Their exit is easy: many merchants simply stopped accepting bitcoin when fees spiked.
narrative_ontology:constraint_stakeholder(bitcoin_whitepaper_purpose__electronic_cash_reading, merchant_payment_adopters, beneficiary,
    moderate, biographical, mobile, global).
narrative_ontology:stakeholder_secondary_role(bitcoin_whitepaper_purpose__electronic_cash_reading, merchant_payment_adopters, payer).

% Run full nodes that validate every block and transaction, paying for storage, bandwidth, and upkeep themselves. Larger blocks and higher payment volume scale those costs without any payment flowing back to them. They can stop validating or prune, but that gives up the independent verification they run the node for; many treat it as a non-negotiable part of using bitcoin without an intermediary.
narrative_ontology:constraint_stakeholder(bitcoin_whitepaper_purpose__electronic_cash_reading, node_operators, payer,
    moderate, biographical, constrained, global).

% Produce blocks and collect the subsidy plus transaction fees. The low-fee program compresses their revenue per transaction, while higher payment volume increases the number of fees collected; the block subsidy still dominates their income. They can redirect hashrate to another chain, but their hardware and energy contracts are sunk.
narrative_ontology:constraint_stakeholder(bitcoin_whitepaper_purpose__electronic_cash_reading, miners, payer,
    organized, biographical, mobile, global).
narrative_ontology:stakeholder_secondary_role(bitcoin_whitepaper_purpose__electronic_cash_reading, miners, beneficiary).

% Send and receive cross-border payments that cost several percent through banks and money-transfer operators. They would gain the most from cheap, reliable electronic cash, but they have no presence in developer review, miner signaling, or merchant adoption decisions. The debate over block size and fees happens among people who are already served.
narrative_ontology:constraint_stakeholder(bitcoin_whitepaper_purpose__electronic_cash_reading, remittance_dependent_households, excluded,
    powerless, biographical, constrained, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(bitcoin_whitepaper_purpose__electronic_cash_reading, payment_processors).
narrative_ontology:fixing_cost_class(bitcoin_whitepaper_purpose__electronic_cash_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared settlement medium and unit of account for exchange, so that buyers, sellers, and intermediaries can transact without bilateral credit or a trusted mint; everyday payment use is the coordination problem the whitepaper names.
% TRANSFER_FUNCTION: Moves value from payer to payee, and with it moves fee revenue from transactors to miners, merchant-flow spreads to payment processors, and validation costs onto node operators; capacity policy decides which of those flows grows.
% ABSENT_VOICES: Households that depend on remittances and unbanked small-value users would press hardest for cheap everyday payments, but they have no seat in developer review, miner signaling, or merchant adoption decisions. The store-of-value reading's holders are present and argue the opposite: that cheap on-chain payments are not the point. The absent ones are the users the cash telos is supposed to serve.
% DISAPPEARANCE_RATIONALE: If the cash-telos mandate vanished overnight, capacity policy would default to fee-market scarcity, payment processors would keep their merchant relationships but lose the narrative of bitcoin as a payment rail, low-value transactors would be priced out further, and node operators would be relieved of the storage and bandwidth costs the mandate implies. Merchant checkout and remittance flows would migrate to other rails.
% FOUNDING_PROBLEM: Online commerce depended on trusted third parties (banks and card networks), producing reversal and chargeback costs, settlement latency, intermediation rents, and exclusion of people without bank access. The whitepaper proposed peer-to-peer electronic cash that removes the trusted mint while remaining usable for everyday payments.
% FOUNDING_PROBLEM_CORROBORATION: The whitepaper itself attests the payment problem, but that is the kernel's self-attestation. Outside the benefiting parties, remittance-cost data from the World Bank, merchant survey data, and mempool fee data corroborate that everyday payment cost and exclusion persist; node operators and store-of-value advocates contest that the founding problem remains the system's binding mission, arguing that settlement without a trusted mint is the problem that was actually solved.
narrative_ontology:disappearance_verdict(bitcoin_whitepaper_purpose__electronic_cash_reading, world_rearranges).
narrative_ontology:founding_problem_status(bitcoin_whitepaper_purpose__electronic_cash_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(bitcoin_whitepaper_purpose__electronic_cash_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(bitcoin_whitepaper_purpose__electronic_cash_reading, 'none', 1).
narrative_ontology:epsilon_provenance(bitcoin_whitepaper_purpose__electronic_cash_reading, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(bitcoin_whitepaper_purpose__electronic_cash_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(bitcoin_whitepaper_purpose__electronic_cash_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(bitcoin_whitepaper_purpose__electronic_cash_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.58) is substantial because the payment arrangement collects fees from transactors, spreads from merchants, and uncompensated validation costs from node operators while still delivering a genuine coordination benefit: final settlement without a trusted mint. Suppression (0.45) is moderate: node operators can refuse or fork but cannot opt out of consensus, merchants depend on processors, and small transactors have no governance channel. Theater (0.42) is moderate-high: much merchant 'adoption' is instant conversion rather than bitcoin circulation, and adoption announcements outrun measured payment volume. Accessibility collapse (0.50) reflects strong network effects that bind users to whichever rail counterparties accept, while competing chains and custodial rails remain available. Resistance (0.60) is real and documented: node operators, store-of-value advocates, and small users all pushed back against capacity expansion. The measurement series share one time grid (0, 3, 6, 9, 12, 16 years from genesis) so every metric is authored at every examined point. Claim and metrics are independent: a reader could argue the arrangement is closer to rope if node costs are trivial, or closer to snare if processor rents are the real function; those alternatives live in the omegas rather than being reconciled into the claim.
 *
 * PERSPECTIVAL GAP:
 *   From the payment processor's seat the arrangement is a service and a business: it converts volatile money into completed sales. From the low-value transactor's seat it is the difference between being able to spend and being priced out. From the node operator's seat the same capacity is uncompensated cost that erodes independent validation. From the developer's seat it is a consensus problem with no clean answer. The store-of-value reading's holders experience the identical protocol as a savings technology and see the fees as a feature, not a failure. The engine computes each seat's classification from the authored power and exit data; the divergence is structural, not editorial.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: payment_processors, low_value_transactors, and merchant_payment_adopters sit near the beneficiary end (low d) because the arrangement's capacity and payment focus subsidizes their activity. node_operators are the declared targets (high d): they bear storage and bandwidth costs with no transfer flowing back. miners are genuinely dual: fee recipients on the beneficiary side whose per-transaction revenue falls under the low-fee mandate. remittance_dependent_households are structurally absent: they would be beneficiaries, but they hold no exit option that the derivation can read, so their position is carried by the excluded role rather than by a derived directionality.
 *
 * MANDATROPHY ANALYSIS:
 *   The cash mandate's founding problem is contested rather than dead: settlement without a trusted mint has been achieved, while cheap everyday payment has not. That distinction keeps the reading from collapsing into either a snare or a rope. If the coordination story were cover for processor rents, transactors and merchants would be victims alongside node operators and suppression would be higher; if the coordination were pure, node operators would not be bearing uncompensated costs. The tangled_rope claim records both, and the metrics are authored to describe the mix rather than to land on a category. Mandatrophy is not declared: the payment problem is still empirically live for the users the reading names, even though the dominant interpretation has stopped treating it as binding. Fixing cost is prohibitive because changing base-layer capacity requires near-universal consensus, as the capacity conflict and the resulting fork demonstrated.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where exactly do the readings of bitcoin_whitepaper_purpose disagree: is the title''s ''cash'' a binding telos, or a descriptor of a settlement layer whose verifiability requirements dominate?',
    'Textual and historical analysis of the whitepaper''s title, abstract, and sections 1, 7, 8, and 10 against the protocol''s evolution and the public positions taken in the 2015-2017 capacity conflict.',
    'If the disagreement is only a priority ordering, the readings coexist as different aspects of one system; if ''cash'' is a strict design constraint, this reading structurally pressures the store-of-value reading''s capacity stance and the classification of the same protocol shifts.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Committer structure: this constraint is one reading of the whitepaper-purpose kernel; the disagreement is located in whether the cash descriptor binds the base layer.').

omega_variable(
    layered_vs_base_layer_payments,
    'Can the cash telos be satisfied by layered payment systems (Lightning, custodial processors) rather than base-layer capacity expansion?',
    'Layer-2 routing and capacity data, merchant settlement behavior, and fee data during base-layer congestion periods.',
    'If layered payments satisfy the telos, the capacity-expansion program is not mandated and the node-operator victim set shrinks toward layer-2 and processor operators; if they do not, the 8MB+ block position is the reading''s structural implication.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(layered_vs_base_layer_payments, conceptual, 'Whether everyday transactional use must be base-layer.').

omega_variable(
    node_cost_centralization_threshold,
    'At what block size and transaction volume do storage and bandwidth costs actually exclude independent node operators enough to matter for validation decentralization?',
    'Measured node hardware and bandwidth distributions, pruning and simplified-payment-verification adoption, and node counts observed on chains that expanded block size.',
    'If the threshold is far above 8MB, the node-operator victim claim weakens and the constraint moves toward rope; if it is at or below present usage, the tangled extraction is confirmed.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(node_cost_centralization_threshold, empirical, 'Whether node-operator costs are material or trivial.').

omega_variable(
    merchant_adoption_causality,
    'Does merchant acceptance create genuine transactional use, or does it mostly produce conversion services whose ''adoption'' is performative?',
    'Payment-volume data per merchant, processor disclosures separating conversion from holding, and comparison of on-chain and layer-2 payment volumes.',
    'If adoption is largely performative, the theater ratio should be revised upward and payment processors are confirmed as the primary capturer rather than a coordination partner.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(merchant_adoption_causality, empirical, 'Whether merchant adoption is functional or theatrical.').

omega_variable(
    sibling_reading_structural_delta,
    'What would change structurally if the store_of_value_reading were the operative reading of the same kernel?',
    'Side-by-side comparison of the readings'' beneficiary and victim declarations, exit options, and metrics.',
    'Under the store-of-value reading, scarce block space is a feature rather than a defect, fee-paying transactors become the payers, and node operators become beneficiaries of low capacity; the same protocol would classify differently with an inverted victim set.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(sibling_reading_structural_delta, conceptual, 'Committer structure: the sibling reading would invert the victim set.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(bitcoin_whitepaper_purpose__electronic_cash_reading, 0, 16).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(bitc_tr_t0, bitcoin_whitepaper_purpose__electronic_cash_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement(bitc_tr_t3, bitcoin_whitepaper_purpose__electronic_cash_reading, theater_ratio, 3, 0.18).
narrative_ontology:measurement(bitc_tr_t6, bitcoin_whitepaper_purpose__electronic_cash_reading, theater_ratio, 6, 0.25).
narrative_ontology:measurement(bitc_tr_t9, bitcoin_whitepaper_purpose__electronic_cash_reading, theater_ratio, 9, 0.32).
narrative_ontology:measurement(bitc_tr_t12, bitcoin_whitepaper_purpose__electronic_cash_reading, theater_ratio, 12, 0.38).
narrative_ontology:measurement(bitc_tr_t16, bitcoin_whitepaper_purpose__electronic_cash_reading, theater_ratio, 16, 0.42).

% Extraction over time
narrative_ontology:measurement(bitc_be_t0, bitcoin_whitepaper_purpose__electronic_cash_reading, base_extractiveness, 0, 0.15).
narrative_ontology:measurement(bitc_be_t3, bitcoin_whitepaper_purpose__electronic_cash_reading, base_extractiveness, 3, 0.28).
narrative_ontology:measurement(bitc_be_t6, bitcoin_whitepaper_purpose__electronic_cash_reading, base_extractiveness, 6, 0.42).
narrative_ontology:measurement(bitc_be_t9, bitcoin_whitepaper_purpose__electronic_cash_reading, base_extractiveness, 9, 0.55).
narrative_ontology:measurement(bitc_be_t12, bitcoin_whitepaper_purpose__electronic_cash_reading, base_extractiveness, 12, 0.6).
narrative_ontology:measurement(bitc_be_t16, bitcoin_whitepaper_purpose__electronic_cash_reading, base_extractiveness, 16, 0.58).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(bitcoin_whitepaper_purpose__electronic_cash_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(bitcoin_whitepaper_purpose__electronic_cash_reading, resource_allocation).
narrative_ontology:affects_constraint(bitcoin_whitepaper_purpose__electronic_cash_reading, bitcoin_whitepaper_purpose__store_of_value_reading).

% DUAL FORMULATION NOTE:
% This story is one member of the bitcoin_whitepaper_purpose constraint family. The electronic_cash_reading and the store_of_value_reading share one kernel but instantiate different constraints: the cash reading's extraction is driven by payment flow and node-operator capacity costs, while the store-of-value reading's is driven by scarcity and settlement rents with an inverted victim set. The interpretation-authority reading (nakamoto_oracle_opacity) is upstream of both: it concerns who may interpret the text at all.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

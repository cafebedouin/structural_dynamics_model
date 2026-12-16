% ============================================================================
% CONSTRAINT STORY: bitcoin_whitepaper__p2p_cash_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_bitcoin_whitepaper__p2p_cash_reading, []).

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
 *   constraint_id: bitcoin_whitepaper__p2p_cash_reading
 *   human_readable: Bitcoin as Peer-to-Peer Electronic Cash (p2p_cash_reading)
 *   domain: economic/technological/monetary
 *
 * SUMMARY:
 *   The bitcoin network is a proof-of-work settlement ledger whose consensus
 *   rules are enforced by full nodes and whose block space is limited by a
 *   size cap. This story is the p2p_cash_reading of the bitcoin_whitepaper
 *   kernel: it holds that the network's purpose is direct electronic
 *   exchange, that the size cap was an anti-spam parameter rather than a
 *   monetary policy, and that the fee market which emerged has priced out the
 *   small-value and remittance use cases for which the system was built. The
 *   reading does not deny the coordination achievement (permissionless,
 *   censorship-resistant settlement without a trusted intermediary); it
 *   denies that the achieved arrangement still delivers the cash function it
 *   claims. The measured extraction is the block-space and fee rent; the
 *   measured suppression is the consensus and social-layer enforcement that
 *   holds the cap in place. The claim is tangled_rope because both halves are
 *   structurally present: a real settlement coordination and a real
 *   administered scarcity riding on it.
 *
 * KEY AGENTS:
 *   - core_protocol_maintainers: agenda setter (organized/constrained) - hold merge authority and the consensus-change agenda, including the block size cap
 *   - mining_pools: primary beneficiary (institutional/constrained) - collect the fees that clear the block space auction
 *   - full_node_operators: beneficiary (moderate/mobile) - enforce the cap and get cheap validation from a small chain
 *   - large_holders_and_custodians: beneficiary (powerful/mobile) - benefit from the scarcity narrative, rarely pay fees
 *   - layer2_and_custodial_intermediaries: beneficiary (organized/mobile) - absorb users priced off-chain
 *   - small_value_transactors: primary target (powerless/constrained) - bear fees with no voice in governance
 *   - merchants_and_payment_processors: target (moderate/constrained) - bear fee costs and depend on the settlement property
 *   - unbanked_remittance_users: target (powerless/trapped) - excluded from on-chain access by fee levels
 *   - big_block_advocates: excluded (organized/identity_locked) - lost the 2017 consensus fight and forked
 *   - nation_state_regulators: analytical observer (institutional/analytical) - shape the legal perimeter around the network's edges
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(bitcoin_whitepaper__p2p_cash_reading, 0.68).
domain_priors:suppression_score(bitcoin_whitepaper__p2p_cash_reading, 0.6).
domain_priors:theater_ratio(bitcoin_whitepaper__p2p_cash_reading, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(bitcoin_whitepaper__p2p_cash_reading, extractiveness, 0.68).
narrative_ontology:constraint_metric(bitcoin_whitepaper__p2p_cash_reading, suppression_requirement, 0.6).
narrative_ontology:constraint_metric(bitcoin_whitepaper__p2p_cash_reading, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(bitcoin_whitepaper__p2p_cash_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(bitcoin_whitepaper__p2p_cash_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(bitcoin_whitepaper__p2p_cash_reading, tangled_rope).
narrative_ontology:human_readable(bitcoin_whitepaper__p2p_cash_reading, "Bitcoin as Peer-to-Peer Electronic Cash (p2p_cash_reading)").
narrative_ontology:topic_domain(bitcoin_whitepaper__p2p_cash_reading, "economic/technological/monetary").

domain_priors:requires_active_enforcement(bitcoin_whitepaper__p2p_cash_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(bitcoin_whitepaper__p2p_cash_reading, 'a9608ede-516a-42fb-8cc8-52ad73bb6ba1').
narrative_ontology:cs_kernel_codification('a9608ede-516a-42fb-8cc8-52ad73bb6ba1', fixed_text).
narrative_ontology:cs_authority_grounding('a9608ede-516a-42fb-8cc8-52ad73bb6ba1', lineage).
narrative_ontology:cs_interpretation_layer_present('a9608ede-516a-42fb-8cc8-52ad73bb6ba1').
narrative_ontology:cs_reading_relation('a9608ede-516a-42fb-8cc8-52ad73bb6ba1', bitcoin_whitepaper__digital_gold_reading, coexists_with).
narrative_ontology:cs_reading_relation('a9608ede-516a-42fb-8cc8-52ad73bb6ba1', bitcoin_whitepaper__protocol_ossification_reading, influences).
narrative_ontology:cs_axiom('a9608ede-516a-42fb-8cc8-52ad73bb6ba1', foundational, transactional_access_primary_function).
narrative_ontology:cs_axiom_status(transactional_access_primary_function, holdable).
narrative_ontology:cs_axiom_grounding('a9608ede-516a-42fb-8cc8-52ad73bb6ba1', transactional_access_primary_function, conventional).
narrative_ontology:cs_axiom('a9608ede-516a-42fb-8cc8-52ad73bb6ba1', foundational, low_fees_required_for_cash_function).
narrative_ontology:cs_axiom_status(low_fees_required_for_cash_function, holdable).
narrative_ontology:cs_axiom_grounding('a9608ede-516a-42fb-8cc8-52ad73bb6ba1', low_fees_required_for_cash_function, instrumental).
narrative_ontology:cs_reference_frame('a9608ede-516a-42fb-8cc8-52ad73bb6ba1', peer_to_peer_electronic_cash).
narrative_ontology:cs_drift_state('a9608ede-516a-42fb-8cc8-52ad73bb6ba1', post_blocksize_wars, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('a9608ede-516a-42fb-8cc8-52ad73bb6ba1', '').
narrative_ontology:cs_kernel_id(bitcoin_whitepaper__p2p_cash_reading, bitcoin_whitepaper).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(bitcoin_whitepaper__p2p_cash_reading, mining_pools).
narrative_ontology:constraint_beneficiary(bitcoin_whitepaper__p2p_cash_reading, full_node_operators).
narrative_ontology:constraint_beneficiary(bitcoin_whitepaper__p2p_cash_reading, large_holders_and_custodians).
narrative_ontology:constraint_beneficiary(bitcoin_whitepaper__p2p_cash_reading, layer2_and_custodial_intermediaries).
narrative_ontology:constraint_victim(bitcoin_whitepaper__p2p_cash_reading, small_value_transactors).
narrative_ontology:constraint_victim(bitcoin_whitepaper__p2p_cash_reading, merchants_and_payment_processors).
narrative_ontology:constraint_victim(bitcoin_whitepaper__p2p_cash_reading, unbanked_remittance_users).
narrative_ontology:constraint_vindicates(bitcoin_whitepaper__p2p_cash_reading, nakamoto_consensus_without_trusted_third_party).
narrative_ontology:constraint_vindicates(bitcoin_whitepaper__p2p_cash_reading, permissionless_utxo_verification).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hold merge authority over the reference implementation and set the practical agenda for consensus changes. They declined block size increases between 2015 and 2017, adopted SegWit in 2017, and treat the layered architecture (on-chain settlement plus Lightning) as the legitimate scaling path. Their stated position is that consensus changes require near-universal agreement, which they judged absent. They pay no transaction fees and hold no block space, but their authority depends on continuing to be seen as neutral stewards of the protocol.
narrative_ontology:constraint_stakeholder(bitcoin_whitepaper__p2p_cash_reading, core_protocol_maintainers, agenda_setter,
    organized, generational, constrained, global).

% Produce blocks and collect both the block subsidy and the transaction fees that clear the block space auction. A capped block size converts congestion into fee revenue, and pool concentration plus regulated-pool template filtering also determine whose transactions get confirmed and when. Capital is sunk in ASICs and facilities, so they must keep mining to recover it; they cannot idle without losing the race for blocks.
narrative_ontology:constraint_stakeholder(bitcoin_whitepaper__p2p_cash_reading, mining_pools, beneficiary,
    institutional, biographical, constrained, global).

% Run validating nodes that enforce the consensus rules, including the block size cap. A smaller chain keeps validation within consumer hardware and bandwidth, so the cap lowers their ongoing cost and makes the self-sovereign verification story easier to sustain. They can stop running a node at any time with no loss of funds, which makes their participation voluntary.
narrative_ontology:constraint_stakeholder(bitcoin_whitepaper__p2p_cash_reading, full_node_operators, beneficiary,
    moderate, biographical, mobile, global).

% Hold large balances, often through custodial intermediaries, and benefit from the scarcity narrative that block space restriction supports. They transact rarely enough that fees are a small cost of their position, and they can liquidate or rotate into other assets whenever they choose.
narrative_ontology:constraint_stakeholder(bitcoin_whitepaper__p2p_cash_reading, large_holders_and_custodians, beneficiary,
    powerful, generational, mobile, global).

% Operate payment channels, custodial wallets, and exchange settlement that absorb users priced out of on-chain block space. Their business grows with congestion: customers reach them precisely because on-chain fees are high, and they can shift to other networks or services if the demand moves.
narrative_ontology:constraint_stakeholder(bitcoin_whitepaper__p2p_cash_reading, layer2_and_custodial_intermediaries, beneficiary,
    organized, biographical, mobile, global).

% Pay per-transaction fees set by the block space auction, often a large fraction of a small transfer. They have no vote in protocol decisions and no way to expand capacity themselves; their options are paying the fee, waiting for a quiet block, routing through a custodian or Lightning, or not transacting at all.
narrative_ontology:constraint_stakeholder(bitcoin_whitepaper__p2p_cash_reading, small_value_transactors, payer,
    powerless, immediate, constrained, global).

% Accept bitcoin and settle to fiat or hold it. They bear fees on customer payments and on consolidation of received coins, and they depend on finality and censorship resistance for the value proposition they sell. Leaving means dropping a payment rail whose customer base is small but real, and staying means absorbing a cost that fluctuates with congestion.
narrative_ontology:constraint_stakeholder(bitcoin_whitepaper__p2p_cash_reading, merchants_and_payment_processors, payer,
    moderate, biographical, constrained, global).

% Live where banking access is poor or the local currency is unstable, and would use direct transfers if the cost were low enough. At prevailing fee levels a remittance-sized transfer is often uneconomic on-chain, so they reach bitcoin through custodians or not at all. Their local alternatives are cash, informal transfer networks, or nothing, and they have no seat in any of the decisions that set the fee level.
narrative_ontology:constraint_stakeholder(bitcoin_whitepaper__p2p_cash_reading, unbanked_remittance_users, payer,
    powerless, biographical, trapped, global).
narrative_ontology:stakeholder_secondary_role(bitcoin_whitepaper__p2p_cash_reading, unbanked_remittance_users, excluded).

% Argued that the block size cap should be raised and that on-chain fees threatened the cash function. Their proposals were not merged into the reference implementation, and the 2017 fork gave them a separate chain but not the network effect. Their position is fused with a vision of what bitcoin is for, so returning to the main chain means abandoning the commitment that made them advocates, while leaving the ecosystem means abandoning bitcoin altogether.
narrative_ontology:constraint_stakeholder(bitcoin_whitepaper__p2p_cash_reading, big_block_advocates, excluded,
    organized, generational, identity_locked, global).

% Set the legal perimeter around exchanges, custodians, and mining, including sanctions compliance that shapes which transactions pools will template into blocks. They do not decide consensus rules, but they shape who can touch the network's edges and under what conditions, and they analyze the network from outside rather than transacting or paying fees within it.
narrative_ontology:constraint_stakeholder(bitcoin_whitepaper__p2p_cash_reading, nation_state_regulators, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(bitcoin_whitepaper__p2p_cash_reading, mining_pools).
narrative_ontology:fixing_cost_class(bitcoin_whitepaper__p2p_cash_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a single permissionless ledger of value transfers: a shared ordering that no party can unilaterally rewrite or exclude, verifiable by anyone without a trusted intermediary, and producing finality without a central issuer.
% TRANSFER_FUNCTION: Moves value from transactors to block producers as transaction fees (alongside the block subsidy), and moves control over settlement ordering from transactors to miners; block space is rationed by price rather than by queue position or identity.
% ABSENT_VOICES: Small-value transactors in the fee queue and would-be users in remittance and weak-currency economies have no seat in protocol governance. Big-block advocates, who would argue for capacity expansion, were kept out of the reference implementation's decision process and forked away in 2017; their objection is recorded on another chain rather than in this one.
% DISAPPEARANCE_RATIONALE: If the network vanished overnight, miners would lose fee and subsidy revenue, custodians and channel operators would lose their settlement anchor, holders would lose a scarcity asset, and transactors would fall back to card networks, custodial rails, and other chains. The property that would not be trivially replaced is permissionless finality without an issuer, which is why the arrangement is not simply redundant infrastructure.
% FOUNDING_PROBLEM: Online payments depended on trusted third parties. The whitepaper's problem was double-spending without an intermediary, plus the cost and irreversibility limits of the chargeback model.
% FOUNDING_PROBLEM_CORROBORATION: The founding text attests the problem, and the maintenance layer attests it is solved and now scales through layers. Outside the beneficiary set, big-block advocates, payments-first researchers, and merchants priced off-chain attest that the exchange half of the problem has been displaced by the fee market rather than solved. No party outside the beneficiary set attests that the founding problem is dead.
narrative_ontology:disappearance_verdict(bitcoin_whitepaper__p2p_cash_reading, world_rearranges).
narrative_ontology:founding_problem_status(bitcoin_whitepaper__p2p_cash_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(bitcoin_whitepaper__p2p_cash_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(bitcoin_whitepaper__p2p_cash_reading, 'none', 1).
narrative_ontology:epsilon_provenance(bitcoin_whitepaper__p2p_cash_reading, 0.68, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(bitcoin_whitepaper__p2p_cash_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(bitcoin_whitepaper__p2p_cash_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(bitcoin_whitepaper__p2p_cash_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.68 for the standing arrangement: block space is administratively capped, demand exceeds supply, and the clearing fee is a price paid by transactors to block producers, with the cap maintained by consensus rules rather than by a physical limit. Suppression is 0.60: the cap is held by node consensus plus the social-layer norm that a consensus change requires near-universal agreement, and the 2017 outcome showed that exit to a forked chain did not restore the cash function at the network-effect center. Theater is 0.40: settlement coordination is real and functioning, but 'peer-to-peer cash' is increasingly performed at the edge by custodial and channel intermediaries while on-chain settlement operates as a wholesale market. Accessibility collapse is 0.55 because alternatives (other chains, Lightning, custodians, fiat rails) exist and are used, though none replicates the settlement assurance. Resistance is 0.55 because of the continuing payments-first constituency, the forked chain, and users routing around fees. All three series are authored on one shared grid (2009, 2012, 2015, 2018, 2021, 2024) so no metric is sampled at a point where another is absent.
 *
 * PERSPECTIVAL GAP:
 *   From the maintainer and large-holder seats the arrangement looks like a successful settlement network whose fee market funds security and whose scarcity is a feature. From the small-transactor and remittance seats the same rules look like a priced gate on the only permissionless rail they can reach. From the mining seat the cap is inventory. The engine computes these seats from the declared power and exit data rather than from the claim, and that divergence is the measurement this story exists to take.
 *
 * DIRECTIONALITY LOGIC:
 *   Maintainers, miners, node operators, holders, and intermediaries are declared beneficiaries: each collects something from the arrangement as it stands (agenda control, fees, cheap validation, scarcity premium, congestion-driven demand). Small transactors, merchants, and unbanked remittance users are declared victims: each pays the fee or is shut out by it. This is not a moral ranking. Miners are beneficiaries who also carry capital risk, and merchants are victims who also benefit from censorship-resistant settlement. Because the derivation keys on beneficiary/victim declarations plus exit options, the trapped remittance seat sits nearest the full-target end and the mobile holder seat nearest the beneficiary end.
 *
 * MANDATROPHY ANALYSIS:
 *   The block size cap began as an anti-spam and denial-of-service limit when bandwidth was scarce. Bandwidth and storage costs fell by orders of magnitude while the cap remained, and the fee market it produces became both a revenue stream and, for many participants, a monetary-policy instrument. That is the mandatrophy shape: the founding rationale is dead or contested, but the cost to change the rule across miners, nodes, maintainers, and holders exceeds what any single party bears, so it persists. Classifying this as tangled_rope rather than snare keeps the genuine coordination achievement in view: no trusted intermediary, no unilateral rewrite, permissionless verification. Classifying it as rope would absorb the fee rent into coordination cost and hide the administered scarcity.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Which reading of the bitcoin_whitepaper kernel is being classified, and what would the sibling readings change structurally?',
    'Compare this story against the digital_gold_reading and protocol_ossification_reading stories of the same kernel: the readings differ on the purpose clause (medium of exchange vs store of value) and on the legitimacy of protocol change, which shifts the beneficiary and victim sets and the epsilon of the standing arrangement.',
    'Under the digital gold reading the fee market is the security budget rather than an extraction mechanism and the victim set largely collapses; under the ossification reading the block size cap is a legitimate constitutional constraint rather than administered scarcity.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'This story is one reading of the bitcoin_whitepaper kernel; siblings are digital_gold_reading and protocol_ossification_reading.').

omega_variable(
    block_size_cap_naturalness,
    'Is the block size limit a technical anti-spam necessity or a policy choice that manufactures block space scarcity?',
    'Engineering analysis of bandwidth, storage, and validation costs over time, plus archival evidence of the stated intent when the limit was introduced in 2010.',
    'If it is a necessity, much of the measured extraction is inherent coordination cost and the arrangement approaches rope; if it is policy, the fee market is a rent on an administered scarcity and the arrangement is snare-flavored.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(block_size_cap_naturalness, empirical, 'Whether the block space limit is a technical limit or an administered one.').

omega_variable(
    custodial_settlement_ratio,
    'What fraction of economic transactions is settled on-chain by the transacting user directly, versus through custodians and layer-2 intermediaries?',
    'Chain analysis combined with exchange and custodian reserve data, comparing self-custodied UTXO movement against internal ledger transfers.',
    'If most settlement is custodial or channel-mediated, the direct peer-to-peer claim is performed rather than operative, which raises the theater ratio and weakens the coordination half of the classification.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(custodial_settlement_ratio, empirical, 'Share of transactions actually peer-to-peer versus intermediary-settled.').

omega_variable(
    censorship_resistance_effectiveness,
    'Is transaction-level censorship resistance operational, or has it been eroded by mining concentration and relay-level filtering?',
    'Measurement of sanctions-compliant block templates, relay policy filtering, and time-to-confirmation for flagged UTXOs.',
    'If flagged transactions are reliably delayed, the coordination function is weaker than claimed and the extraction is less offset by real censorship resistance, shifting the seat classification toward the target end.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(censorship_resistance_effectiveness, empirical, 'Whether the censorship-resistance function survives at the transaction level.').

omega_variable(
    fee_market_incidence,
    'Who ultimately bears the fee burden: transactors, or holders whose asset value depends on the security budget that fees fund?',
    'Incidence analysis of fee revenue against the block subsidy, and the relationship between fee levels and holding-period behavior.',
    'If fees are largely a transfer from transactors to miners and holders, the beneficiary set is concentrated; if fees are the shared cost of security, the directionality of the holder seat shifts toward symmetric.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(fee_market_incidence, empirical, 'Incidence of the fee burden across transactors, miners, and holders.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(bitcoin_whitepaper__p2p_cash_reading, 2009, 2024).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(bitc_tr_t2009, bitcoin_whitepaper__p2p_cash_reading, theater_ratio, 2009, 0.05).
narrative_ontology:measurement(bitc_tr_t2012, bitcoin_whitepaper__p2p_cash_reading, theater_ratio, 2012, 0.12).
narrative_ontology:measurement(bitc_tr_t2015, bitcoin_whitepaper__p2p_cash_reading, theater_ratio, 2015, 0.2).
narrative_ontology:measurement(bitc_tr_t2018, bitcoin_whitepaper__p2p_cash_reading, theater_ratio, 2018, 0.3).
narrative_ontology:measurement(bitc_tr_t2021, bitcoin_whitepaper__p2p_cash_reading, theater_ratio, 2021, 0.35).
narrative_ontology:measurement(bitc_tr_t2024, bitcoin_whitepaper__p2p_cash_reading, theater_ratio, 2024, 0.4).

% Extraction over time
narrative_ontology:measurement(bitc_be_t2009, bitcoin_whitepaper__p2p_cash_reading, base_extractiveness, 2009, 0.12).
narrative_ontology:measurement(bitc_be_t2012, bitcoin_whitepaper__p2p_cash_reading, base_extractiveness, 2012, 0.25).
narrative_ontology:measurement(bitc_be_t2015, bitcoin_whitepaper__p2p_cash_reading, base_extractiveness, 2015, 0.38).
narrative_ontology:measurement(bitc_be_t2018, bitcoin_whitepaper__p2p_cash_reading, base_extractiveness, 2018, 0.55).
narrative_ontology:measurement(bitc_be_t2021, bitcoin_whitepaper__p2p_cash_reading, base_extractiveness, 2021, 0.62).
narrative_ontology:measurement(bitc_be_t2024, bitcoin_whitepaper__p2p_cash_reading, base_extractiveness, 2024, 0.68).

% Suppression requirement over time
narrative_ontology:measurement(bitc_su_t2009, bitcoin_whitepaper__p2p_cash_reading, suppression_requirement, 2009, 0.05).
narrative_ontology:measurement(bitc_su_t2012, bitcoin_whitepaper__p2p_cash_reading, suppression_requirement, 2012, 0.12).
narrative_ontology:measurement(bitc_su_t2015, bitcoin_whitepaper__p2p_cash_reading, suppression_requirement, 2015, 0.22).
narrative_ontology:measurement(bitc_su_t2018, bitcoin_whitepaper__p2p_cash_reading, suppression_requirement, 2018, 0.42).
narrative_ontology:measurement(bitc_su_t2021, bitcoin_whitepaper__p2p_cash_reading, suppression_requirement, 2021, 0.52).
narrative_ontology:measurement(bitc_su_t2024, bitcoin_whitepaper__p2p_cash_reading, suppression_requirement, 2024, 0.6).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(bitcoin_whitepaper__p2p_cash_reading, resource_allocation).
narrative_ontology:affects_constraint(bitcoin_whitepaper__p2p_cash_reading, bitcoin_whitepaper__digital_gold_reading).
narrative_ontology:affects_constraint(bitcoin_whitepaper__p2p_cash_reading, bitcoin_whitepaper__protocol_ossification_reading).

% DUAL FORMULATION NOTE:
% Constraint family for the bitcoin_whitepaper kernel: this story is the p2p_cash_reading, siblings are digital_gold_reading and protocol_ossification_reading. Same referent (the bitcoin network's standing arrangement), different purpose clauses and change-legitimacy premises, therefore different epsilon values, different beneficiary and victim sets, and different seat classifications. The readings are linked rather than merged, per the epsilon-invariance principle.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

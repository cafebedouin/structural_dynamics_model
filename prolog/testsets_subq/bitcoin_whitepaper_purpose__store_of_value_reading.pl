% ============================================================================
% CONSTRAINT STORY: bitcoin_whitepaper_purpose__store_of_value_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_bitcoin_whitepaper_purpose__store_of_value_reading, []).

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
 *   constraint_id: bitcoin_whitepaper_purpose__store_of_value_reading
 *   human_readable: Bitcoin Base-Layer Capacity Cap Under the Store-of-Value Reading
 *   domain: technology/monetary/distributed_systems
 *
 * SUMMARY:
 *   Bitcoin's base layer keeps a hard cap on block size, and under the
 *   store-of-value reading that cap is not an engineering residue to be
 *   lifted when demand rises but the expression of the whitepaper's actual
 *   commitment: a chain every participant can validate on ordinary hardware,
 *   with decentralized verification as the binding constraint and throughput
 *   subordinated to it. This is one reading of the bitcoin_whitepaper_purpose
 *   kernel. The sibling electronic_cash_reading takes the title's 'cash'
 *   telos as binding and assesses the same code as a payments system whose
 *   fees defeat its stated use; its beneficiary set is merchants and
 *   transactors rather than holders and node operators, and its
 *   extractiveness against the same referent is higher because it reads the
 *   fee market as a failure rather than a feature. The two stories share a
 *   referent but not an Îµ, which is why they are authored separately and
 *   linked in network.affects_constraints rather than merged with a
 *   measurement parameter.
 *
 * KEY AGENTS:
 *   - full_node_operators: Rule enforcers (moderate/constrained) - validate every block, hold the cap, receive no protocol revenue
 *   - bitcoin_core_maintainers: Code curators (organized/constrained) - propose changes that node operators may or may not adopt
 *   - long_term_self_custodial_holders: Primary beneficiaries (moderate/mobile) - collect the scarcity premium, fully exit-capable
 *   - institutional_custodians_and_etf_issuers: Beneficiaries (institutional/arbitrage) - monetize the settlement-reserve framing through custody
 *   - miners_hashpower: Beneficiaries (organized/trapped) - collect fees the cap creates, but hold sunk hardware
 *   - lightning_routing_hubs: Beneficiaries (organized/mobile) - absorb off-chain volume the cap forces upward
 *   - low_value_onchain_transactors: Primary targets (powerless/constrained) - priced off the base layer
 *   - bandwidth_constrained_node_operators: Targets (powerless/trapped) - carry the verification norm without its assurance
 *   - big_block_proponents: Excluded (organized/constrained) - lost the consensus and forked away
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(bitcoin_whitepaper_purpose__store_of_value_reading, 0.58).
domain_priors:suppression_score(bitcoin_whitepaper_purpose__store_of_value_reading, 0.45).
domain_priors:theater_ratio(bitcoin_whitepaper_purpose__store_of_value_reading, 0.38).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(bitcoin_whitepaper_purpose__store_of_value_reading, extractiveness, 0.58).
narrative_ontology:constraint_metric(bitcoin_whitepaper_purpose__store_of_value_reading, suppression_requirement, 0.45).
narrative_ontology:constraint_metric(bitcoin_whitepaper_purpose__store_of_value_reading, theater_ratio, 0.38).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(bitcoin_whitepaper_purpose__store_of_value_reading, accessibility_collapse, 0.52).
narrative_ontology:constraint_metric(bitcoin_whitepaper_purpose__store_of_value_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(bitcoin_whitepaper_purpose__store_of_value_reading, tangled_rope).
narrative_ontology:human_readable(bitcoin_whitepaper_purpose__store_of_value_reading, "Bitcoin Base-Layer Capacity Cap Under the Store-of-Value Reading").
narrative_ontology:topic_domain(bitcoin_whitepaper_purpose__store_of_value_reading, "technology/monetary/distributed_systems").

domain_priors:requires_active_enforcement(bitcoin_whitepaper_purpose__store_of_value_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(bitcoin_whitepaper_purpose__store_of_value_reading, '0f2dbc11-0de3-4706-9197-f3e256f42ba9').
narrative_ontology:cs_kernel_codification('0f2dbc11-0de3-4706-9197-f3e256f42ba9', fixed_text).
narrative_ontology:cs_authority_grounding('0f2dbc11-0de3-4706-9197-f3e256f42ba9', practice).
narrative_ontology:cs_interpretation_layer_present('0f2dbc11-0de3-4706-9197-f3e256f42ba9').
narrative_ontology:cs_reading_relation('0f2dbc11-0de3-4706-9197-f3e256f42ba9', bitcoin_whitepaper_purpose__electronic_cash_reading, influences).
narrative_ontology:cs_axiom('0f2dbc11-0de3-4706-9197-f3e256f42ba9', foundational, verifiability_outranks_throughput).
narrative_ontology:cs_axiom_status(verifiability_outranks_throughput, holdable).
narrative_ontology:cs_axiom_grounding('0f2dbc11-0de3-4706-9197-f3e256f42ba9', verifiability_outranks_throughput, instrumental).
narrative_ontology:cs_axiom('0f2dbc11-0de3-4706-9197-f3e256f42ba9', secondary, transactional_convenience_is_deferrable_to_offchain_layers).
narrative_ontology:cs_axiom_status(transactional_convenience_is_deferrable_to_offchain_layers, holdable).
narrative_ontology:cs_axiom_grounding('0f2dbc11-0de3-4706-9197-f3e256f42ba9', transactional_convenience_is_deferrable_to_offchain_layers, empirically_contingent).
narrative_ontology:cs_reference_frame('0f2dbc11-0de3-4706-9197-f3e256f42ba9', verifiable_settlement_base_layer).
narrative_ontology:cs_drift_state('0f2dbc11-0de3-4706-9197-f3e256f42ba9', post_institutional_custody_era, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('0f2dbc11-0de3-4706-9197-f3e256f42ba9', '').
narrative_ontology:cs_kernel_id(bitcoin_whitepaper_purpose__store_of_value_reading, bitcoin_whitepaper_purpose).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(bitcoin_whitepaper_purpose__store_of_value_reading, long_term_self_custodial_holders).
narrative_ontology:constraint_beneficiary(bitcoin_whitepaper_purpose__store_of_value_reading, institutional_custodians_and_etf_issuers).
narrative_ontology:constraint_beneficiary(bitcoin_whitepaper_purpose__store_of_value_reading, miners_hashpower).
narrative_ontology:constraint_beneficiary(bitcoin_whitepaper_purpose__store_of_value_reading, lightning_routing_hubs).
narrative_ontology:constraint_victim(bitcoin_whitepaper_purpose__store_of_value_reading, low_value_onchain_transactors).
narrative_ontology:constraint_victim(bitcoin_whitepaper_purpose__store_of_value_reading, bandwidth_constrained_node_operators).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(bitcoin_whitepaper_purpose__store_of_value_reading, full_node_operators).
narrative_ontology:constraint_vindicates(bitcoin_whitepaper_purpose__store_of_value_reading, self_sovereign_verification_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Run validating software that independently checks every block and transaction against the consensus rules, including the block-size limit and the issuance schedule. They bear disk, bandwidth, and uptime costs and receive no protocol revenue; what they get is the assurance that no miner, custodian, or counterparty can change the rules on them without their validation. Their exit is to stop validating, losing that assurance, or to accept a heavier chain they cannot fully verify.
narrative_ontology:constraint_stakeholder(bitcoin_whitepaper_purpose__store_of_value_reading, full_node_operators, agenda_setter,
    moderate, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(bitcoin_whitepaper_purpose__store_of_value_reading, full_node_operators, beneficiary).

% Curate the reference implementation and the review process through which consensus changes must pass. They can propose and merge code but cannot force adoption: node operators either upgrade or do not. They are bound to a norm of minimal change and to public review, which limits unilateral action even where they favor a change.
narrative_ontology:constraint_stakeholder(bitcoin_whitepaper_purpose__store_of_value_reading, bitcoin_core_maintainers, agenda_setter,
    organized, generational, constrained, global).

% Hold coins for years under self-custody, treating the asset as a savings vehicle rather than a payment channel. Capped capacity and the resulting fee market protect the scarcity premium they hold, and the verifiability norm protects them from counterparty dilution. They can sell at any time, so the constraint binds them far less than its rhetoric suggests.
narrative_ontology:constraint_stakeholder(bitcoin_whitepaper_purpose__store_of_value_reading, long_term_self_custodial_holders, beneficiary,
    moderate, generational, mobile, global).

% Package exposure to the asset for clients through funds, trusts, and custody accounts, collecting management fees on holdings that never touch a self-custodied key. They are the seat that converts the store-of-value reading into a product: the more the base layer is a settlement reserve rather than a payments rail, the more the custody wrapper is the accessible form. They exit easily by redeeming or closing products.
narrative_ontology:constraint_stakeholder(bitcoin_whitepaper_purpose__store_of_value_reading, institutional_custodians_and_etf_issuers, beneficiary,
    institutional, biographical, arbitrage, national).

% Commit capital to specialized hardware and energy contracts, earning the block subsidy plus the fees paid by whoever needs block space. Capped capacity makes block space scarce, which is what makes fees meaningful, but the same cap bounds their revenue and the declining subsidy leaves them dependent on the fee market they help enforce. Their capital is largely sunk, so exit is slow and costly.
narrative_ontology:constraint_stakeholder(bitcoin_whitepaper_purpose__store_of_value_reading, miners_hashpower, beneficiary,
    organized, biographical, trapped, global).

% Operate well-capitalized nodes with many channels, earning routing fees and controlling the liquidity that lets other users transact off-chain. They absorb the payment volume the base layer cannot carry, which is exactly the demand the capacity constraint creates. They can reallocate capital between channels or leave the routing business without losing their funds.
narrative_ontology:constraint_stakeholder(bitcoin_whitepaper_purpose__store_of_value_reading, lightning_routing_hubs, beneficiary,
    organized, biographical, mobile, global).

% Need to move small amounts on the base layer: remittance senders, small merchants, savers in inflationary economies with little capital. They bid against each other and against larger users for a fixed quantity of block space, and when fees spike they are priced out entirely. Their alternatives are waiting, using an off-chain layer that requires liquidity they do not have, or holding through a custodian who does.
narrative_ontology:constraint_stakeholder(bitcoin_whitepaper_purpose__store_of_value_reading, low_value_onchain_transactors, payer,
    powerless, immediate, constrained, global).

% Attempt to validate independently on metered or slow connections in regions where bandwidth is expensive relative to income. The verification requirement that legitimizes the arrangement is exactly what they cannot meet, so they prune, trust a third party, or stop validating. They bear the cost of the norm without receiving its assurance.
narrative_ontology:constraint_stakeholder(bitcoin_whitepaper_purpose__store_of_value_reading, bandwidth_constrained_node_operators, payer,
    powerless, biographical, trapped, regional).

% Argued between 2015 and 2017 for raising the block-size limit so the base layer could serve as a payments network, and were outvoted in the social consensus that node operators and economic nodes enforce. Their fork exists as a separate chain that captured a small fraction of the market value. They remain outside the interpretation that won, and their continued critique is the empirical test of whether the capacity constraint was a choice or a necessity.
narrative_ontology:constraint_stakeholder(bitcoin_whitepaper_purpose__store_of_value_reading, big_block_proponents, excluded,
    organized, generational, constrained, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(bitcoin_whitepaper_purpose__store_of_value_reading, long_term_self_custodial_holders).
narrative_ontology:fixing_cost_class(bitcoin_whitepaper_purpose__store_of_value_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a single, globally shared ledger with no trusted issuer: any participant can independently verify the full history and the issuance schedule, and proof-of-work makes extending one agreed chain more profitable than rewriting it. The coordination problem solved is agreeing on one transaction history and one monetary supply among mutually distrusting parties.
% TRANSFER_FUNCTION: Moves value toward whoever already holds the asset and toward block producers. Scarcity of block space transfers transaction fees from users needing settlement to miners; the verifiability norm transfers risk away from self-custodians and toward those who cannot run infrastructure; the store-of-value framing transfers monetary premium from late entrants to early holders and from key-holders to custody intermediaries serving those who cannot hold keys.
% ABSENT_VOICES: Users who need cheap everyday on-chain transactions - remittance senders, small merchants, unbanked users with little capital - have no seat in protocol governance; they express themselves only by leaving or by using custodial products. Bandwidth-constrained validators in the global south are similarly absent from the technical forums where the capacity question is decided. Big-block proponents were present and lost, and now sit outside consensus.
% DISAPPEARANCE_RATIONALE: If the base-layer rules disappeared overnight, off-chain channels would be unable to enforce their commitments, custodial IOUs would remain, and the monetary premium attached to verifiable settlement would migrate elsewhere; miners would lose the chain their hardware secures; holders would lose the assurance that their units are not being inflated. The surrounding institutions would reorganize around whatever settlement assurance remained.
% FOUNDING_PROBLEM: Prevent double-spending in online payments without a trusted third party: a peer-to-peer electronic cash system where proof-of-work timestamps a transaction history anyone can verify, so no mint or clearinghouse is needed.
% FOUNDING_PROBLEM_CORROBORATION: The whitepaper's title, abstract, and section headings attest the double-spend problem directly; the store-of-value reading is corroborated mainly by the market behavior of holders, custodians, and miners (who benefit from it) and by the observed failure of the large-block fork to capture value. Independent academic and central-bank analyses broadly agree the double-spend problem was solved while disputing whether the payments use case it was framed around was abandoned or deferred to off-chain layers. No party outside the benefiting set attests that 'store of value' was the founding purpose.
narrative_ontology:disappearance_verdict(bitcoin_whitepaper_purpose__store_of_value_reading, world_rearranges).
narrative_ontology:founding_problem_status(bitcoin_whitepaper_purpose__store_of_value_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(bitcoin_whitepaper_purpose__store_of_value_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(bitcoin_whitepaper_purpose__store_of_value_reading, 'none', 1).
narrative_ontology:epsilon_provenance(bitcoin_whitepaper_purpose__store_of_value_reading, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(bitcoin_whitepaper_purpose__store_of_value_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(bitcoin_whitepaper_purpose__store_of_value_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(bitcoin_whitepaper_purpose__store_of_value_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.58 for the interval end: by 2025 a satoshi-scale on-chain payment costs more in fees than many users' entire transaction values, and the fee market plus the scarcity premium transfer value from late, small, and non-technical participants to holders, custodians, and miners. Suppression is lower (0.45) because no one is coerced into using the chain - the constraint operates through price and liquidity rather than force - but it is nonzero because the alternatives (custodial accounts, hub-mediated Lightning) reproduce the trust the base layer claims to eliminate. Theater is 0.38: the verifiability norm is genuinely practiced by a minority of users while a larger share of the 'don't trust, verify' rhetoric is performed by users who hold through custodians; the function is real but the population performing it is much smaller than the population citing it. Accessibility collapse (0.52) and resistance (0.55) reflect that big-block alternatives remain technically available and lost politically. The measurement series run on one shared grid - years 0, 3, 6, 9, 12, 14, 16 from genesis - so every metric is authored at every examined point; extractiveness and suppression rise together as the fee market matured and custody re-intermediated access, and the 2017 fork shows as acceleration between years 6 and 9. suppression_requirement is tracked because the enforcement of the cap genuinely hardened over the interval: after the fork, the default rule set consolidated and social enforcement of 'no hard fork' became explicit.
 *
 * PERSPECTIVAL GAP:
 *   From the holder's and node operator's seat the arrangement is a genuine coordination achievement: property rights no issuer can dilute, enforced by software they can run themselves. From the low-value transactor's seat the same rules are a price gate - the assurance they are told they are receiving is one they cannot afford to exercise, and the practical form of the system is a custodial account or a hub-mediated channel. Miners sit between: they enforce the rules with hash power and collect the fees the cap creates, but the cap also bounds their revenue and their hardware is sunk. The engine computes these per-seat classifications from the power/exit/scope data; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Long-term self-custodial holders, custodians and ETF issuers, miners, and Lightning hubs are declared beneficiaries: each collects something from the arrangement - scarcity premium, custody fees, fees and subsidy, routing revenue - without bearing the capacity cost. Low-value on-chain transactors and bandwidth-constrained node operators are declared victims: the first group is priced off the base layer, the second bears the verification burden the legitimacy claim rests on without receiving its assurance. Full-node operators and Core maintainers are agenda setters: they enforce and curate but do not collect protocol revenue, so they are not listed as beneficiaries even though the arrangement depends on them. Big-block proponents are the excluded seat: they argued for the alternative and lost consensus.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether the capacity cap is coordination (a shared, minimal rule set letting distrusting parties agree) or extraction wearing coordination's clothes (a scarcity device transferring value to incumbents). The tangled_rope claim records that both are present in the same structure: the cap genuinely preserves independent validation for those who can perform it, and it genuinely extracts from those who cannot. The mislabeling risk runs both ways. Reading it as pure rope would ignore that the beneficiaries of the fee market and scarcity premium are concentrated while the costs fall on the least powerful. Reading it as pure snare would ignore that the verification function is real, that every chain adopting larger blocks re-centralized validation, and that persistence depends on voluntary adoption by node operators rather than coercion. The store-of-value reading is also where mandatrophy is most plausible: if the payments purpose died in 2017 while the network continues to justify the cap by a verifiability norm most users do not practice, the constraint drifts from tangled_rope toward piton. The founding_problem_status x disappearance_verdict pair (contested x world_rearranges) keeps that flag open rather than resolved.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This story is one reading of the bitcoin_whitepaper_purpose kernel: at which structural element do the readings disagree?',
    'Decompose the kernel by whitepaper section (abstract, timestamp server, proof-of-work, network, incentives) and test which reading''s commitments each section supports; the sibling electronic_cash_reading locates the disagreement at whether the base layer''s capacity limit is a design goal or an engineering residue.',
    'If the disagreement is located at the base-layer capacity question, the readings are Îµ-distinct constraints as modeled; if it is located downstream at an application question, the two stories may be one constraint with a scope parameter and would need merging.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Where the store_of_value_reading and electronic_cash_reading structurally diverge').

omega_variable(
    sibling_reading_delta,
    'What would the electronic_cash_reading change structurally if it were the reading instantiated?',
    'Compare the two stories'' beneficiary and victim sets: the cash reading seats merchants, payment processors, and low-fee transactors as beneficiaries, and seats node operators in bandwidth-constrained regions as victims of the capacity its model requires; it also raises accessibility collapse for alternative settlement and reads lower extractiveness for the base layer.',
    'If the sibling''s structural delta is small, the reading choice is mostly rhetorical and the kernel is not genuinely contested; if large, the kernel decomposition is doing real analytic work.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(sibling_reading_delta, conceptual, 'Structural delta of the sibling electronic_cash_reading').

omega_variable(
    interpreter_authority_after_founder_absence,
    'With the founder absent since 2011, what authority settles whether the whitepaper''s purpose is store of value or cash?',
    'Track which institutions'' actions move the market price and which maintainers'' code changes achieve consensus adoption; document the social layer (forums, conferences, mailing lists) where contested interpretations are adjudicated.',
    'If no authority settles it, this reading is a market-discovered equilibrium rather than a textual interpretation, and the kernel''s meaning is whatever the dominant coalition practices - which makes the beneficiary structure of that coalition the real object of analysis.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(interpreter_authority_after_founder_absence, conceptual, 'Interpretive authority in the absence of the founder').

omega_variable(
    full_node_verifiability_empirics,
    'Is full-node verification actually attainable for ordinary participants, or does it require specialized hardware, bandwidth, and skill most users lack?',
    'Measure the distribution of node hardware, bandwidth, and uptime across regions; track initial-sync time and disk requirements across releases; compare against the population that actually self-custodates.',
    'If verification is accessible only to a technical minority, the reading''s foundational claim is aspirational: the decentralization it subordinates capacity to is itself concentrated, and the beneficiary set is narrower than claimed.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(full_node_verifiability_empirics, empirical, 'Whether full-node verifiability is broadly attainable or a specialist practice').

omega_variable(
    lightning_trust_minimization,
    'Does off-chain scaling preserve the trust-minimization the base layer provides, or reintroduce custodial and hub dependencies?',
    'Measure channel liquidity distribution, hub centrality, force-close success rates, and the share of Lightning value in custodial wallets; test whether a user without inbound liquidity can transact non-custodially.',
    'If Lightning is hub-dependent and liquidity-gated, the capacity constraint has relocated rather than solved the problem, and the victim set is larger than the base-layer fee market alone suggests.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(lightning_trust_minimization, empirical, 'Whether Lightning preserves trust minimization or relocates extraction').

omega_variable(
    security_budget_sustainability,
    'Can the fee market sustain proof-of-work security as the block subsidy decays, given that fees are the only on-chain revenue under subordinated capacity?',
    'Model fee revenue against hash-rate cost under declining subsidy scenarios; compare historical fee share during high- and low-congestion periods.',
    'If fee revenue is insufficient, the capacity constraint produces a long-run security deficit borne by all users, extending the victim set beyond those priced off.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(security_budget_sustainability, empirical, 'Whether fee revenue can replace subsidy under capped capacity').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(bitcoin_whitepaper_purpose__store_of_value_reading, 0, 16).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(bitc_tr_t0, bitcoin_whitepaper_purpose__store_of_value_reading, theater_ratio, 0, 0.05).
narrative_ontology:measurement_basis(bitc_tr_t0, observed).
narrative_ontology:measurement(bitc_tr_t3, bitcoin_whitepaper_purpose__store_of_value_reading, theater_ratio, 3, 0.09).
narrative_ontology:measurement_basis(bitc_tr_t3, observed).
narrative_ontology:measurement(bitc_tr_t6, bitcoin_whitepaper_purpose__store_of_value_reading, theater_ratio, 6, 0.13).
narrative_ontology:measurement_basis(bitc_tr_t6, observed).
narrative_ontology:measurement(bitc_tr_t9, bitcoin_whitepaper_purpose__store_of_value_reading, theater_ratio, 9, 0.22).
narrative_ontology:measurement_basis(bitc_tr_t9, observed).
narrative_ontology:measurement(bitc_tr_t12, bitcoin_whitepaper_purpose__store_of_value_reading, theater_ratio, 12, 0.29).
narrative_ontology:measurement_basis(bitc_tr_t12, observed).
narrative_ontology:measurement(bitc_tr_t14, bitcoin_whitepaper_purpose__store_of_value_reading, theater_ratio, 14, 0.34).
narrative_ontology:measurement_basis(bitc_tr_t14, observed).
narrative_ontology:measurement(bitc_tr_t16, bitcoin_whitepaper_purpose__store_of_value_reading, theater_ratio, 16, 0.38).
narrative_ontology:measurement_basis(bitc_tr_t16, observed).

% Extraction over time
narrative_ontology:measurement(bitc_be_t0, bitcoin_whitepaper_purpose__store_of_value_reading, base_extractiveness, 0, 0.08).
narrative_ontology:measurement_basis(bitc_be_t0, observed).
narrative_ontology:measurement(bitc_be_t3, bitcoin_whitepaper_purpose__store_of_value_reading, base_extractiveness, 3, 0.14).
narrative_ontology:measurement_basis(bitc_be_t3, observed).
narrative_ontology:measurement(bitc_be_t6, bitcoin_whitepaper_purpose__store_of_value_reading, base_extractiveness, 6, 0.24).
narrative_ontology:measurement_basis(bitc_be_t6, observed).
narrative_ontology:measurement(bitc_be_t9, bitcoin_whitepaper_purpose__store_of_value_reading, base_extractiveness, 9, 0.38).
narrative_ontology:measurement_basis(bitc_be_t9, observed).
narrative_ontology:measurement(bitc_be_t12, bitcoin_whitepaper_purpose__store_of_value_reading, base_extractiveness, 12, 0.48).
narrative_ontology:measurement_basis(bitc_be_t12, observed).
narrative_ontology:measurement(bitc_be_t14, bitcoin_whitepaper_purpose__store_of_value_reading, base_extractiveness, 14, 0.54).
narrative_ontology:measurement_basis(bitc_be_t14, observed).
narrative_ontology:measurement(bitc_be_t16, bitcoin_whitepaper_purpose__store_of_value_reading, base_extractiveness, 16, 0.58).
narrative_ontology:measurement_basis(bitc_be_t16, observed).

% Suppression requirement over time
narrative_ontology:measurement(bitc_su_t0, bitcoin_whitepaper_purpose__store_of_value_reading, suppression_requirement, 0, 0.05).
narrative_ontology:measurement_basis(bitc_su_t0, observed).
narrative_ontology:measurement(bitc_su_t3, bitcoin_whitepaper_purpose__store_of_value_reading, suppression_requirement, 3, 0.1).
narrative_ontology:measurement_basis(bitc_su_t3, observed).
narrative_ontology:measurement(bitc_su_t6, bitcoin_whitepaper_purpose__store_of_value_reading, suppression_requirement, 6, 0.18).
narrative_ontology:measurement_basis(bitc_su_t6, observed).
narrative_ontology:measurement(bitc_su_t9, bitcoin_whitepaper_purpose__store_of_value_reading, suppression_requirement, 9, 0.28).
narrative_ontology:measurement_basis(bitc_su_t9, observed).
narrative_ontology:measurement(bitc_su_t12, bitcoin_whitepaper_purpose__store_of_value_reading, suppression_requirement, 12, 0.36).
narrative_ontology:measurement_basis(bitc_su_t12, observed).
narrative_ontology:measurement(bitc_su_t14, bitcoin_whitepaper_purpose__store_of_value_reading, suppression_requirement, 14, 0.42).
narrative_ontology:measurement_basis(bitc_su_t14, observed).
narrative_ontology:measurement(bitc_su_t16, bitcoin_whitepaper_purpose__store_of_value_reading, suppression_requirement, 16, 0.45).
narrative_ontology:measurement_basis(bitc_su_t16, observed).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(bitcoin_whitepaper_purpose__store_of_value_reading, global_infrastructure).
narrative_ontology:affects_constraint(bitcoin_whitepaper_purpose__store_of_value_reading, bitcoin_whitepaper_purpose__electronic_cash_reading).
narrative_ontology:affects_constraint(bitcoin_whitepaper_purpose__store_of_value_reading, bitcoin_whitepaper_purpose__nakamoto_oracle_opacity).

% DUAL FORMULATION NOTE:
% The whitepaper-purpose kernel is decomposed into readings that share a referent (the 2008 whitepaper and the system it specifies) but differ in Îµ: the store-of-value reading assesses a settlement-reserve arrangement with subordinated capacity; the electronic-cash reading assesses the same system as a payments network whose fees block its stated use. Because Îµ changes with the reading, they are authored as separate constraints linked here rather than as one story with a measurement parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

% ============================================================================
% CONSTRAINT STORY: bitcoin_consensus_kernel__utility_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_bitcoin_consensus_kernel__utility_reading, []).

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
 *   constraint_id: bitcoin_consensus_kernel__utility_reading
 *   human_readable: Bitcoin Consensus Kernel as an Iterable Improvement Mechanism (utility reading)
 *   domain: cryptoeconomics/distributed_consensus
 *
 * SUMMARY:
 *   Bitcoin's consensus kernel is a single persisting commitment: the rules
 *   by which a permissionless network agrees on transaction ordering,
 *   issuance, and validity. Parties read the founding whitepaper differently,
 *   and each reading instantiates a different constraint. This story
 *   instantiates the utility reading: the whitepaper is treated as a minimum
 *   viable consensus mechanism, a specification of a working system whose
 *   point is to keep working and improve, so soft forks, new script
 *   capabilities, and layer-2 constructions are legitimate evolution rather
 *   than violations. The kernel is contested: the maximalist reading treats
 *   the text as a covenant fixing monetary policy, and the pragmatic
 *   synthesis holds base-layer monetary rules immutable while permitting
 *   upper-layer innovation. This reading is generated as one
 *   epsilon-invariant constraint: the contest is recorded in omegas and
 *   kernel_context, not folded into the metrics.
 *
 * KEY AGENTS:
 *   - - core_protocol_contributors: agenda setter (organized/mobile) â writes, reviews, and activates consensus changes
 *   - - mining_pool_operators: primary beneficiary (organized/mobile) â collects issuance and fees, signals for upgrades
 *   - - layer_two_builders: beneficiary (organized/mobile) â builds on base-layer settlement guarantees, captures upper-layer fees
 *   - - custodial_etf_issuers: beneficiary (institutional/arbitrage) â packages the asset and monetizes custody and administration
 *   - - ossification_aligned_holders: payer (moderate/constrained) â hold the fixed-supply pledge as a covenant and bear the cost of base-layer change
 *   - - resource_constrained_node_operators: payer (powerless/trapped) â must store, relay, and validate an ever-growing chain
 *   - - non_technical_holders: excluded (powerless/constrained) â would object but cannot participate in review
 *   - - nation_state_regulators: analytical observer (institutional/analytical) â shapes the legal environment from outside
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(bitcoin_consensus_kernel__utility_reading, 0.48).
domain_priors:suppression_score(bitcoin_consensus_kernel__utility_reading, 0.42).
domain_priors:theater_ratio(bitcoin_consensus_kernel__utility_reading, 0.38).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(bitcoin_consensus_kernel__utility_reading, extractiveness, 0.48).
narrative_ontology:constraint_metric(bitcoin_consensus_kernel__utility_reading, suppression_requirement, 0.42).
narrative_ontology:constraint_metric(bitcoin_consensus_kernel__utility_reading, theater_ratio, 0.38).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(bitcoin_consensus_kernel__utility_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(bitcoin_consensus_kernel__utility_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(bitcoin_consensus_kernel__utility_reading, tangled_rope).
narrative_ontology:human_readable(bitcoin_consensus_kernel__utility_reading, "Bitcoin Consensus Kernel as an Iterable Improvement Mechanism (utility reading)").
narrative_ontology:topic_domain(bitcoin_consensus_kernel__utility_reading, "cryptoeconomics/distributed_consensus").

domain_priors:requires_active_enforcement(bitcoin_consensus_kernel__utility_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(bitcoin_consensus_kernel__utility_reading, '821b704a-a1da-482f-9ccf-2ef8a54985f4').
narrative_ontology:cs_kernel_codification('821b704a-a1da-482f-9ccf-2ef8a54985f4', formalized).
narrative_ontology:cs_authority_grounding('821b704a-a1da-482f-9ccf-2ef8a54985f4', practice).
narrative_ontology:cs_interpretation_layer_present('821b704a-a1da-482f-9ccf-2ef8a54985f4').
narrative_ontology:cs_reading_relation('821b704a-a1da-482f-9ccf-2ef8a54985f4', bitcoin_consensus_kernel__maximalist_reading, forecloses).
narrative_ontology:cs_reading_relation('821b704a-a1da-482f-9ccf-2ef8a54985f4', bitcoin_consensus_kernel__pragmatic_synthesis, influences).
narrative_ontology:cs_axiom('821b704a-a1da-482f-9ccf-2ef8a54985f4', foundational, whitepaper_is_minimum_viable_specification).
narrative_ontology:cs_axiom_status(whitepaper_is_minimum_viable_specification, holdable).
narrative_ontology:cs_axiom_grounding('821b704a-a1da-482f-9ccf-2ef8a54985f4', whitepaper_is_minimum_viable_specification, conventional).
narrative_ontology:cs_axiom('821b704a-a1da-482f-9ccf-2ef8a54985f4', foundational, iterative_improvement_is_legitimate_authority).
narrative_ontology:cs_axiom_status(iterative_improvement_is_legitimate_authority, holdable).
narrative_ontology:cs_axiom_grounding('821b704a-a1da-482f-9ccf-2ef8a54985f4', iterative_improvement_is_legitimate_authority, instrumental).
narrative_ontology:cs_reference_frame('821b704a-a1da-482f-9ccf-2ef8a54985f4', minimum_viable_consensus_specification).
narrative_ontology:cs_drift_state('821b704a-a1da-482f-9ccf-2ef8a54985f4', post_taproot_social_layer, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('821b704a-a1da-482f-9ccf-2ef8a54985f4', '').
narrative_ontology:cs_kernel_id(bitcoin_consensus_kernel__utility_reading, bitcoin_consensus_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(bitcoin_consensus_kernel__utility_reading, mining_pool_operators).
narrative_ontology:constraint_beneficiary(bitcoin_consensus_kernel__utility_reading, layer_two_builders).
narrative_ontology:constraint_beneficiary(bitcoin_consensus_kernel__utility_reading, custodial_etf_issuers).
narrative_ontology:constraint_victim(bitcoin_consensus_kernel__utility_reading, ossification_aligned_holders).
narrative_ontology:constraint_victim(bitcoin_consensus_kernel__utility_reading, resource_constrained_node_operators).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Write, review, and shepherd consensus proposals through the BIP process, maintain the reference implementation, and decide which changes are worth pursuing. They hold agenda-setting authority without a formal office: their power is the credibility of their review and the willingness of node operators and miners to adopt what they ship. Exiting means leaving for another project or another chain, which many do.
narrative_ontology:constraint_stakeholder(bitcoin_consensus_kernel__utility_reading, core_protocol_contributors, agenda_setter,
    organized, biographical, mobile, global).

% Convert energy and hardware into blocks, collecting the block subsidy and transaction fees, and coordinate hashpower that determines which chain accumulates most work. They signal readiness for upgrades and can delay or accelerate activation. Their capital is sunk and their revenue halves on schedule, so they carry real cost while collecting the issuance.
narrative_ontology:constraint_stakeholder(bitcoin_consensus_kernel__utility_reading, mining_pool_operators, beneficiary,
    organized, biographical, mobile, global).
narrative_ontology:stakeholder_secondary_role(bitcoin_consensus_kernel__utility_reading, mining_pool_operators, agenda_setter).

% Build payment and contract systems on top of base-layer settlement, capturing routing and service fees that depend on the base chain's security and finality. They gain from every change that expands script capability and from the credibility of the underlying ledger. Exit is easy at the application level and hard at the infrastructure level.
narrative_ontology:constraint_stakeholder(bitcoin_consensus_kernel__utility_reading, layer_two_builders, beneficiary,
    organized, biographical, mobile, global).

% Package the asset into regulated vehicles, monetize custody, administration, and trading spreads, and speak in policy forums as the voice of large holders. They depend on the base layer's rules being legible to regulators and can relocate to friendlier jurisdictions. Base-layer changes reach them as compliance questions rather than engineering ones.
narrative_ontology:constraint_stakeholder(bitcoin_consensus_kernel__utility_reading, custodial_etf_issuers, beneficiary,
    institutional, biographical, arbitrage, national).

% Hold the asset because its issuance schedule is fixed and treat the supply limit as a covenant rather than a parameter. Every accepted base-layer change costs them something even when the cap is untouched, because it establishes that the rules can change. They can sell, but selling abandons the thesis; they can refuse to upgrade, but a minority chain is worth little; their objections are voiced in forums rather than in code review.
narrative_ontology:constraint_stakeholder(bitcoin_consensus_kernel__utility_reading, ossification_aligned_holders, payer,
    moderate, generational, constrained, global).

% Run validating nodes on limited bandwidth, storage, and electricity, bearing the cost of an ever-growing chain and of policy decisions about what their mempool will relay. They secure verification guarantees without collecting fees. Exiting means giving up self-custodial verification and trusting someone else's node.
narrative_ontology:constraint_stakeholder(bitcoin_consensus_kernel__utility_reading, resource_constrained_node_operators, payer,
    powerless, biographical, trapped, global).

% Own the asset and depend on the rules being what they were told they are, without the capacity or time to read consensus proposals. They would have something to say about changes to script semantics or supply, but they are not in the review conversation; they learn of changes after the fact and can only accept, exit, or complain.
narrative_ontology:constraint_stakeholder(bitcoin_consensus_kernel__utility_reading, non_technical_holders, excluded,
    powerless, biographical, constrained, global).

% Observe the network's rules from outside, classify the asset, and shape the legal environment in which custodial issuers and mining operators act. They take testimony, publish guidance, and can raise the cost of participation without being able to change the protocol itself.
narrative_ontology:constraint_stakeholder(bitcoin_consensus_kernel__utility_reading, nation_state_regulators, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(bitcoin_consensus_kernel__utility_reading, mining_pool_operators).
narrative_ontology:fixing_cost_class(bitcoin_consensus_kernel__utility_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a single permissionless, probabilistically final ledger across mutually distrusting participants: ordering transactions, preventing double spends without a trusted issuer, and issuing new units on a schedule fixed in advance. It also coordinates a public upgrade process (proposals, review, activation) by which participants converge on rule changes.
% TRANSFER_FUNCTION: Moves value from transaction senders and holders (fees plus the dilution of new issuance) to hashpower providers, and moves agenda-setting authority from the broad holder base to the small set of contributors, miners, and businesses who write, review, and activate proposals.
% ABSENT_VOICES: Ordinary holders without the technical capacity or time to review consensus changes; future holders who inherit rule changes they could not have consented to; and users priced off the base chain by fees. They are absent from the review process, though they can exit or sell.
% DISAPPEARANCE_RATIONALE: If the consensus kernel vanished overnight, a global settlement network with accumulated proof-of-work, a large holder base, and an industrial hardware supply chain would go with it: miners would lose a revenue stream, holders would lose a bearer asset, layer-2 businesses would lose their anchor chain, and transactors would fall back to custodial rails or competing chains. The double-spend problem would not vanish, but the specific arrangement around it would reorganize.
% FOUNDING_PROBLEM: How can mutually distrusting parties maintain a shared ledger and a predictable issuance schedule without a trusted third party or a central issuer?
% FOUNDING_PROBLEM_CORROBORATION: Attested from outside the beneficiary set: academic distributed-systems literature treats the problem as genuine and solved-in-operation (Nakamoto consensus analyses, selfish-mining and finality research), and competing chains keep attempting the same problem, which corroborates that the justification is not manufactured. The maximalist reading attests it is live but contends the solution's terms include immutability; the utility reading attests it is live and contends the terms include iterability. No party attests it is dead.
narrative_ontology:disappearance_verdict(bitcoin_consensus_kernel__utility_reading, world_rearranges).
narrative_ontology:founding_problem_status(bitcoin_consensus_kernel__utility_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(bitcoin_consensus_kernel__utility_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(bitcoin_consensus_kernel__utility_reading, 'none', 1).
narrative_ontology:epsilon_provenance(bitcoin_consensus_kernel__utility_reading, 0.48, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(bitcoin_consensus_kernel__utility_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(bitcoin_consensus_kernel__utility_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(bitcoin_consensus_kernel__utility_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Claimed type is tangled_rope because the structure has both halves: a genuine coordination function (a shared ledger and issuance schedule without a trusted issuer, consumed by every seat) and asymmetric extraction (issuance and fees flow to hashpower; agenda-setting authority concentrates in contributors, miners, and businesses; node operators bear rising verification costs). Metrics describe this reading's view of the arrangement's actual operation, authored independently of the claim: extractiveness 0.48 (moderate, rising from near-zero at launch), suppression 0.42 (social-consensus veto, mempool policy filtering, and the practical impossibility of objecting without technical capacity), theater_ratio 0.38 (miner-signaling rituals and decentralization metrics that do less than advertised), accessibility_collapse 0.45 (exit exists, but exit means abandoning the asset or forking off with a minority), resistance 0.55 (the ossification faction actively resists base-layer change). Temporal series share one six-point grid (0, 3, 6, 9, 12, 16) so every metric is authored at every examined point; suppression_requirement is tracked because the interval contains real enforcement-capacity change (the blocksize war, segwit activation, taproot's speedy trial, post-2021 mempool policy disputes), not a flat enforcement picture.
 *
 * PERSPECTIVAL GAP:
 *   Seats diverge structurally. From the agenda-setter and builder seats, the kernel is a platform: rules are a protocol to extend, and the cost of change falls on people who can adapt. From the ossification-aligned holder seat, the same rules are a promise about scarcity, and each soft fork is a precedent that erodes the promise's credibility even when the supply cap is untouched. From the resource-constrained node operator seat, the kernel is neither promise nor platform but a growing storage and bandwidth bill. The engine computes per-seat classifications from power and exit; the authored claim does not adjudicate these divergences.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: hashpower operators (receive subsidy and fees), layer-2 builders (capture fee flows that depend on base-layer settlement finality), custodial issuers (monetize access and custody) â each nearer the beneficiary end (low d). Victims: ossification-aligned holders (their reliance interest is diluted by every accepted change and they hold no veto), resource-constrained node operators (they pay verification costs and cannot exit without losing self-custodial verification) â each nearer the target end (high d), amplified by constrained and trapped exit. No directionality overrides are declared: the derivation from beneficiary/victim declarations plus exit options already produces the right ordering, and the interesting asymmetry (miners who are beneficiaries but carry real sunk-capital risk) is described rather than overridden.
 *
 * MANDATROPHY ANALYSIS:
 *   There is no mandatrophy in the strict sense: the founding problem (a shared ledger without a trusted issuer) is live and the arrangement's function has not atrophied. The classification question is different: does the coordination half justify the extraction half? Claiming tangled_rope rather than snare prevents reading the fee and issuance flow as pure extraction while ignoring the settlement service every seat consumes; claiming tangled_rope rather than rope prevents reading the coordination function as covering the concentration of agenda-setting power and the uneven incidence of change. The maximalist reading would classify the same arrangement as a snare from the holder seat; per-seat computation surfaces that divergence instead of the author's claim settling it.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_under_determination,
    'Does the whitepaper fix monetary policy as a covenant, or specify a minimum viable mechanism whose improvement is the point?',
    'No measurement decides it: the text under-determines both readings. Bearing evidence would be the social layer''s response to a serious base-layer proposal with broad technical support, and the observed behavior of holders when a change is activated.',
    'If the covenant reading holds, this reading''s iterability claim is extraction against holders'' reliance interest and the constraint is snare-like from their seat; if the floor reading holds, the ossification camp is a blocking minority imposing delay costs on everyone else.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_under_determination, conceptual, 'Kernel-reading under-determination: covenant versus minimum viable specification.').

omega_variable(
    soft_fork_consent,
    'Does a soft fork obtain consent from non-upgrading node operators, or impose new semantics on them without exit?',
    'Compare non-upgrading node behavior across past soft forks (P2SH, segwit, taproot): whether old nodes still validate their own chain under their own rules, and what happens to the contract semantics of their coins after activation.',
    'If soft forks override without consent, the legitimate-iteration claim conceals coercion and suppression should be revised upward; if consent is preserved because old nodes remain valid under old rules, the coordination story holds.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(soft_fork_consent, empirical, 'Whether soft-fork activation preserves consent for non-upgrading validators.').

omega_variable(
    incidence_of_base_layer_change,
    'Who actually bears the cost when the base layer changes: holders relying on the fixed-supply pledge, or the whole network through delayed improvements?',
    'Measure the economic incidence of past changes (segwit, taproot) across holder cohorts and contract authors, and compare with the counterfactual cost of blocked improvements over the same period.',
    'Decides whether the declared victims or the declared beneficiaries are the true cost bearers, which flips the directionality of the moderate seat and can move the computed type between tangled_rope and snare.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(incidence_of_base_layer_change, empirical, 'Incidence of base-layer change: reliance-interest holders versus the network.').

omega_variable(
    mining_rent_share,
    'What share of block subsidy plus fees is rent rather than the necessary cost of security provision?',
    'Estimate the competitive margin under free entry using hashprice, energy cost curves, and miner margins across halving cycles; compare with observed pool concentration and hardware supply conditions.',
    'If most of the flow is competitive cost, extractiveness should be revised downward and the constraint moves toward rope; if it is rent captured by concentrated hashpower, the extraction half is confirmed and larger.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(mining_rent_share, empirical, 'Rent versus security cost in the issuance and fee flow.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(bitcoin_consensus_kernel__utility_reading, 0, 16).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(bitc_tr_t0, bitcoin_consensus_kernel__utility_reading, theater_ratio, 0, 0.08).
narrative_ontology:measurement(bitc_tr_t3, bitcoin_consensus_kernel__utility_reading, theater_ratio, 3, 0.14).
narrative_ontology:measurement(bitc_tr_t6, bitcoin_consensus_kernel__utility_reading, theater_ratio, 6, 0.24).
narrative_ontology:measurement(bitc_tr_t9, bitcoin_consensus_kernel__utility_reading, theater_ratio, 9, 0.3).
narrative_ontology:measurement(bitc_tr_t12, bitcoin_consensus_kernel__utility_reading, theater_ratio, 12, 0.35).
narrative_ontology:measurement(bitc_tr_t16, bitcoin_consensus_kernel__utility_reading, theater_ratio, 16, 0.38).

% Extraction over time
narrative_ontology:measurement(bitc_be_t0, bitcoin_consensus_kernel__utility_reading, base_extractiveness, 0, 0.1).
narrative_ontology:measurement(bitc_be_t3, bitcoin_consensus_kernel__utility_reading, base_extractiveness, 3, 0.2).
narrative_ontology:measurement(bitc_be_t6, bitcoin_consensus_kernel__utility_reading, base_extractiveness, 6, 0.3).
narrative_ontology:measurement(bitc_be_t9, bitcoin_consensus_kernel__utility_reading, base_extractiveness, 9, 0.38).
narrative_ontology:measurement(bitc_be_t12, bitcoin_consensus_kernel__utility_reading, base_extractiveness, 12, 0.44).
narrative_ontology:measurement(bitc_be_t16, bitcoin_consensus_kernel__utility_reading, base_extractiveness, 16, 0.48).

% Suppression requirement over time
narrative_ontology:measurement(bitc_su_t0, bitcoin_consensus_kernel__utility_reading, suppression_requirement, 0, 0.16).
narrative_ontology:measurement(bitc_su_t3, bitcoin_consensus_kernel__utility_reading, suppression_requirement, 3, 0.22).
narrative_ontology:measurement(bitc_su_t6, bitcoin_consensus_kernel__utility_reading, suppression_requirement, 6, 0.32).
narrative_ontology:measurement(bitc_su_t9, bitcoin_consensus_kernel__utility_reading, suppression_requirement, 9, 0.37).
narrative_ontology:measurement(bitc_su_t12, bitcoin_consensus_kernel__utility_reading, suppression_requirement, 12, 0.4).
narrative_ontology:measurement(bitc_su_t16, bitcoin_consensus_kernel__utility_reading, suppression_requirement, 16, 0.42).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(bitcoin_consensus_kernel__utility_reading, resource_allocation).
narrative_ontology:affects_constraint(bitcoin_consensus_kernel__utility_reading, bitcoin_consensus_kernel__maximalist_reading).
narrative_ontology:affects_constraint(bitcoin_consensus_kernel__utility_reading, bitcoin_consensus_kernel__pragmatic_synthesis).

% DUAL FORMULATION NOTE:
% Constraint family decomposition of bitcoin_consensus_kernel per the epsilon-invariance principle: the label 'Bitcoin consensus' conflates readings with different claimed commitments. utility_reading treats the whitepaper as a floor specification (iterability legitimate); maximalist_reading treats it as a covenant (immutability required); pragmatic_synthesis splits the difference (base-layer monetary immutability, upper-layer innovation). Each reading is one constraint with its own epsilon; the shared kernel identity is recorded in omegas and kernel_context, not by merging the readings.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

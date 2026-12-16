% ============================================================================
% CONSTRAINT STORY: bitcoin_consensus_kernel__maximalist_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_bitcoin_consensus_kernel__maximalist_reading, []).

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
 *   constraint_id: bitcoin_consensus_kernel__maximalist_reading
 *   human_readable: Bitcoin Monetary Immutability Covenant (Maximalist Reading)
 *   domain: cryptoeconomics/monetary_systems/distributed_consensus
 *
 * SUMMARY:
 *   This is the maximalist reading of the bitcoin consensus kernel: the claim
 *   that the whitepaper fixes monetary policy and that any consensus change
 *   breaches the founding covenant. On this reading the base layer is not a
 *   platform to be improved but a commitment to be kept, and the community's
 *   central task is to reject changes rather than design them. The reading
 *   genuinely coordinates (a verifiable fixed supply with no trusted issuer)
 *   and genuinely extracts (scarcity accrues to holders and block producers
 *   while fixed capacity prices transactors out and closes the base layer to
 *   the engineers who want to scale it), which is why the authored metrics
 *   describe hybrid coordination-and-extraction rather than the immutable
 *   natural fact the reading itself asserts. The epsilon referent is the
 *   standing arrangement under contest - the maximalist-governed consensus
 *   norm as it actually operates - not the arrangement this reading would
 *   prefer.
 *
 * KEY AGENTS:
 *   - early_adopter_holders: primary beneficiary (powerful/arbitrage) - their holdings capitalize the scarcity the covenant preserves
 *   - mining_pool_operators: secondary beneficiary (organized/mobile) - receive the fixed issuance stream and fee revenue
 *   - bitcoin_core_maintainers: agenda setter without amendment power (organized/constrained) - merge authority bounded by the covenant
 *   - full_node_operators: enforcement seat (organized/mobile) - the collective veto that makes change proposals fail
 *   - onchain_scaling_engineers: primary target (moderate/identity_locked) - proposals read as covenant violations
 *   - retail_transactors: target (powerless/constrained) - fees absorb congestion under fixed capacity
 *   - layer_two_operators: dual-positioned (moderate/constrained) - legitimate only while they leave the base layer untouched
 *   - altchain_ecosystem: excluded (organized/mobile) - defined outside the project by construction
 *   - monetary_policy_researchers: analytical observer (analytical/analytical) - compare the covenant to other monetary regimes
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(bitcoin_consensus_kernel__maximalist_reading, 0.62).
domain_priors:suppression_score(bitcoin_consensus_kernel__maximalist_reading, 0.58).
domain_priors:theater_ratio(bitcoin_consensus_kernel__maximalist_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(bitcoin_consensus_kernel__maximalist_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(bitcoin_consensus_kernel__maximalist_reading, suppression_requirement, 0.58).
narrative_ontology:constraint_metric(bitcoin_consensus_kernel__maximalist_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(bitcoin_consensus_kernel__maximalist_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(bitcoin_consensus_kernel__maximalist_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(bitcoin_consensus_kernel__maximalist_reading, tangled_rope).
narrative_ontology:human_readable(bitcoin_consensus_kernel__maximalist_reading, "Bitcoin Monetary Immutability Covenant (Maximalist Reading)").
narrative_ontology:topic_domain(bitcoin_consensus_kernel__maximalist_reading, "cryptoeconomics/monetary_systems/distributed_consensus").

domain_priors:requires_active_enforcement(bitcoin_consensus_kernel__maximalist_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(bitcoin_consensus_kernel__maximalist_reading, '310cf11e-f57d-407f-aa85-4239b9c8dbb5').
narrative_ontology:cs_kernel_codification('310cf11e-f57d-407f-aa85-4239b9c8dbb5', fixed_text).
narrative_ontology:cs_authority_grounding('310cf11e-f57d-407f-aa85-4239b9c8dbb5', lineage).
narrative_ontology:cs_reading_relation('310cf11e-f57d-407f-aa85-4239b9c8dbb5', bitcoin_consensus_kernel__utility_reading, forecloses).
narrative_ontology:cs_reading_relation('310cf11e-f57d-407f-aa85-4239b9c8dbb5', bitcoin_consensus_kernel__pragmatic_synthesis, influences).
narrative_ontology:cs_axiom('310cf11e-f57d-407f-aa85-4239b9c8dbb5', foundational, issuance_schedule_is_unamendable_covenant).
narrative_ontology:cs_axiom_status(issuance_schedule_is_unamendable_covenant, holdable).
narrative_ontology:cs_axiom_grounding('310cf11e-f57d-407f-aa85-4239b9c8dbb5', issuance_schedule_is_unamendable_covenant, deontological).
narrative_ontology:cs_axiom('310cf11e-f57d-407f-aa85-4239b9c8dbb5', foundational, credible_commitment_admits_no_exceptions).
narrative_ontology:cs_axiom_status(credible_commitment_admits_no_exceptions, holdable).
narrative_ontology:cs_axiom_grounding('310cf11e-f57d-407f-aa85-4239b9c8dbb5', credible_commitment_admits_no_exceptions, instrumental).
narrative_ontology:cs_reference_frame('310cf11e-f57d-407f-aa85-4239b9c8dbb5', genesis_covenant_over_consensus_ruleset).
narrative_ontology:cs_drift_state('310cf11e-f57d-407f-aa85-4239b9c8dbb5', post_custodialization_and_inscription_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('310cf11e-f57d-407f-aa85-4239b9c8dbb5', '').
narrative_ontology:cs_kernel_id(bitcoin_consensus_kernel__maximalist_reading, bitcoin_consensus_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(bitcoin_consensus_kernel__maximalist_reading, early_adopter_holders).
narrative_ontology:constraint_beneficiary(bitcoin_consensus_kernel__maximalist_reading, mining_pool_operators).
narrative_ontology:constraint_victim(bitcoin_consensus_kernel__maximalist_reading, onchain_scaling_engineers).
narrative_ontology:constraint_victim(bitcoin_consensus_kernel__maximalist_reading, retail_transactors).
narrative_ontology:constraint_victim(bitcoin_consensus_kernel__maximalist_reading, layer_two_operators).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(bitcoin_consensus_kernel__maximalist_reading, layer_two_operators).
narrative_ontology:constraint_vindicates(bitcoin_consensus_kernel__maximalist_reading, hard_money_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Acquired coins before the network was widely held and now hold a large share of a fixed supply. The immutability norm preserves the scarcity their holdings capitalize; they fund and amplify covenant discourse, and any dilution would fall on them before anyone else. Exiting is easy and profitable for them, which is why their commitment shows up as advocacy rather than exposure.
narrative_ontology:constraint_stakeholder(bitcoin_consensus_kernel__maximalist_reading, early_adopter_holders, beneficiary,
    powerful, generational, arbitrage, global).

% Produce blocks and collect the issuance subsidy and transaction fees. The fixed schedule gives them a predictable issuance stream and a fee market that scarcity keeps bid up; their hash can migrate to other chains, so their loyalty to the covenant is priced rather than fused.
narrative_ontology:constraint_stakeholder(bitcoin_consensus_kernel__maximalist_reading, mining_pool_operators, beneficiary,
    organized, biographical, mobile, global).

% Hold merge authority over the reference implementation but no authority to amend the covenant. They review, reject, and coordinate technical changes, yet any proposal touching issuance would be repudiated by the wider network; their power is custodial, exercised mostly by declining rather than deciding.
narrative_ontology:constraint_stakeholder(bitcoin_consensus_kernel__maximalist_reading, bitcoin_core_maintainers, agenda_setter,
    organized, biographical, constrained, global).

% Run validating software that rejects blocks violating the rules. They are the enforcement body of the covenant: their collective refusal is what makes a change proposal fail, and they absorb bandwidth, storage, and sync costs to hold that veto. They can stop running a node at any time, which makes continued enforcement the real evidence of consent.
narrative_ontology:constraint_stakeholder(bitcoin_consensus_kernel__maximalist_reading, full_node_operators, agenda_setter,
    organized, generational, mobile, global).

% Propose block-size increases, new opcodes, and other base-layer capacity changes. Their proposals are read as covenant violations rather than engineering tradeoffs, so their work is spent on a layer they are told is closed. They can leave for other chains, but their professional identity is bound to bitcoin, which makes leaving a self-repudiation rather than a career move.
narrative_ontology:constraint_stakeholder(bitcoin_consensus_kernel__maximalist_reading, onchain_scaling_engineers, payer,
    moderate, biographical, identity_locked, global).

% Use the base layer to move value and pay fees that spike with demand. Because capacity is held fixed by the covenant, their cost of transacting is the residual that absorbs congestion; they can wait, route through a custodian, or leave the asset, but they cannot change the rules that price them out.
narrative_ontology:constraint_stakeholder(bitcoin_consensus_kernel__maximalist_reading, retail_transactors, payer,
    powerless, immediate, constrained, global).

% Build and run off-chain channels and other upper-layer systems that inherit base-layer settlement. They gain legitimacy precisely because they leave the base layer untouched, and they pay for it: their security budget depends on base-layer fee pressure, their designs are bounded by available opcodes, and any base-layer change they need is reframed as a covenant question.
narrative_ontology:constraint_stakeholder(bitcoin_consensus_kernel__maximalist_reading, layer_two_operators, payer,
    moderate, biographical, constrained, global).
narrative_ontology:stakeholder_secondary_role(bitcoin_consensus_kernel__maximalist_reading, layer_two_operators, beneficiary).

% Operates competing chains that permit the issuance and capacity changes bitcoin forbids. They are not in the covenant conversation: maximalist discourse defines them as outside the project by construction, so their evidence about scaling tradeoffs is answered by the ticker rather than by argument.
narrative_ontology:constraint_stakeholder(bitcoin_consensus_kernel__maximalist_reading, altchain_ecosystem, excluded,
    organized, biographical, mobile, global).

% Study the welfare and distributional consequences of fixed versus elastic supply and of the transition from subsidy to fees. They are neither holders of the covenant nor subject to it; they can compare it to other monetary regimes, and their findings reach the covenant only through holders who choose to cite them.
narrative_ontology:constraint_stakeholder(bitcoin_consensus_kernel__maximalist_reading, monetary_policy_researchers, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(bitcoin_consensus_kernel__maximalist_reading, early_adopter_holders).
narrative_ontology:fixing_cost_class(bitcoin_consensus_kernel__maximalist_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Lets strangers agree on a money supply without a trusted issuer. A fixed, publicly verifiable issuance schedule removes the need to trust any party not to inflate, and settles balances under one rule set every node can check.
% TRANSFER_FUNCTION: Moves purchasing power toward holders and block producers and away from later entrants and fee-paying transactors: scarcity sustains the price of an already-distributed supply, issuance and fees flow to block producers, and transaction costs fall on users who need settlement. It also moves authority over the ruleset from change-oriented developers to the covenant-interpreting community.
% ABSENT_VOICES: People who need cheap settlement, would-be scalers of the base layer, and users caught in high-fee periods are not in the covenant conversation. The altchain ecosystem would argue that the covenant is a choice rather than a discovery, and it is answered by being defined as outside the project; retail transactors appear in the debate only as fee data.
% DISAPPEARANCE_RATIONALE: If the immutability norm vanished overnight, issuance could be revised under pressure, the scarcity premium would reprice immediately, holders and miners would reorganize around a new rule set, and the capacity constraint that sustains the fee market would be reopened. The network would still settle payments, but the monetary arrangement and the coalition defending it would be remade.
% FOUNDING_PROBLEM: How to run a peer-to-peer electronic cash system with no trusted issuer: no party may be able to inflate the supply, reverse settled payments, or change the terms unilaterally.
% FOUNDING_PROBLEM_CORROBORATION: The whitepaper and the genesis block attest the founding problem from inside the project. Outside the benefiting parties: monetary economists attest that debasement is a real problem while disputing that fixed supply is the remedy; developers on forked chains attest that the peer-to-peer cash problem is still live and that the covenant blocks its solution; historians of the code note the whitepaper does not state the twenty-one million cap, which is a code-level artifact later read back into the text.
narrative_ontology:disappearance_verdict(bitcoin_consensus_kernel__maximalist_reading, world_rearranges).
narrative_ontology:founding_problem_status(bitcoin_consensus_kernel__maximalist_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(bitcoin_consensus_kernel__maximalist_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(bitcoin_consensus_kernel__maximalist_reading, 'none', 1).
narrative_ontology:epsilon_provenance(bitcoin_consensus_kernel__maximalist_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(bitcoin_consensus_kernel__maximalist_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(bitcoin_consensus_kernel__maximalist_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(bitcoin_consensus_kernel__maximalist_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.62 because the norm's costs are real and recurring: fixed capacity converts demand into fees paid by transactors, the supply schedule distributes to block producers, and base-layer changes that would relieve those costs are refused. Suppression is 0.58 rather than higher because exit is genuinely available - forked chains exist and have carried users and capital - but forked exits have been expensive in market and social terms, so the option is constrained rather than free. Theater is 0.42 because part of the covenant discourse is ritual citation of the whitepaper for decisions actually made in the code and the mailing list: the twenty-one million cap is a subsidy-schedule artifact the whitepaper does not state, and maximalist argument often reads it back into the text. The measurement series runs on one shared grid so every metric is authored at every examined point; the 2017 spike in suppression tracks the block-size conflict, and the post-2019 plateau tracks normalization after the fork. The interpretation layer is declared absent because this reading treats every deviation as a covenant violation rather than absorbing it as interpretation.
 *
 * PERSPECTIVAL GAP:
 *   Seats should compute differently. From the holder and miner seats the covenant is a coordination achievement that protects them; from the scaling-engineer and transactor seats the same rules are a cost imposed by parties who do not bear it. The node-operator seat is the interesting middle: it holds a veto it rarely experiences as power, since enforcing the covenant is mostly declining to upgrade. The maximalist reading's own claim - that this is an unchangeable fact nobody could alter - is exactly what the payer seats deny, and the engine measures the divergence rather than resolving it.
 *
 * DIRECTIONALITY LOGIC:
 *   early_adopter_holders and mining_pool_operators are declared beneficiaries: scarce supply raises what holders own, and the fixed schedule plus fee pressure funds block producers. onchain_scaling_engineers, retail_transactors, and layer_two_operators are declared victims: they bear the capacity constraint, the fee burden, and the legitimacy penalty for wanting base-layer change. Exit modulates the derived directionality: holders' arbitrage exit pushes them toward the beneficiary end, the scaling engineers' identity lock pushes them toward the full-target end despite their moderate power, and transactors' constrained exit leaves them near the target end with no route to change the rules. Node operators and maintainers are agenda setters rather than payers - they enforce a rule they did not set - which is why they appear in neither array.
 *
 * MANDATROPHY ANALYSIS:
 *   The risk in this domain is mislabeling a real coordination achievement as pure extraction, or a real extraction as neutral coordination. The classification separates them by requiring both: a coordination function (verifiable fixed supply without a trusted issuer) and an asymmetric transfer (scarcity premium to holders and block producers, capacity costs to transactors and engineers). If the covenant's coordination were the whole story, the payer seats would be net beneficiaries; if the covenant were pure rent, the fixed supply would provide no service at all. The metrics sit between those poles, and the omegas record what would move the reading toward one or the other.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where does the founding covenant bind: the whitepaper text, the monetary parameters in consensus code, or the whole consensus ruleset?',
    'Compare the three readings'' stories for the same kernel: the utility reading locates the kernel in a minimum viable mechanism, the pragmatic synthesis splits it between immutable base monetary rules and open upper layers, and this maximalist reading locates it over the entire ruleset.',
    'If the covenant binds only the monetary parameters, this reading over-extends it to non-monetary changes and its extractiveness against protocol changes is overstated; if the covenant binds the whole ruleset, the sibling readings are under-extending and their victims are real.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Which locus the founding covenant binds in this kernel').

omega_variable(
    sibling_reading_structural_delta,
    'What changes structurally if the pragmatic synthesis rather than the maximalist reading is correct?',
    'Hold the base monetary rules fixed and permit upper-layer innovation, then re-measure the seats. The capacity-constrained payers would keep their fee burden but lose the legitimacy penalty, and base-layer engineers would move from identity-locked targets to ordinary project participants.',
    'Under the pragmatic synthesis this constraint''s suppression and extractiveness fall toward pure coordination; under this reading they stay where authored, with a payer class that has no voice in the covenant.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(sibling_reading_structural_delta, conceptual, 'Structural delta between this reading and the pragmatic synthesis').

omega_variable(
    whitepaper_silence_on_cap,
    'Does the whitepaper actually establish the twenty-one million cap, or is the cap a code-level artifact later read back into the founding text?',
    'Textual comparison of the whitepaper against the consensus subsidy schedule, plus the historical record of when the cap became a covenant claim in public argument.',
    'If the whitepaper is silent, this reading''s authority grounding shifts from lineage in a text to practice in what the network has done, and the theater ratio rises because the text is cited for a commitment it does not contain.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(whitepaper_silence_on_cap, empirical, 'Whether the covenant''s monetary content is textual or enacted').

omega_variable(
    extraction_incidence,
    'Do holders capture a scarcity premium at the expense of later users, or is the premium payment for a genuine service - credible non-inflation - that later users buy into voluntarily?',
    'Distributional analysis of holdings by entry cohort alongside user cost data: fees and custodial spreads as a share of transferred value across periods.',
    'If the premium is a service rather than a transfer, holder directionality moves toward symmetric and the constraint classifies nearer pure coordination; if it is a transfer, the authored hybrid verdict holds with holders as the receiving seat.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(extraction_incidence, empirical, 'Whether holder gains are a transfer from later users or payment for a service').

omega_variable(
    fork_exit_adequacy,
    'Is forking a genuine exit that makes the immutability norm non-suppressive, or does social de-legitimation make exit costly enough to count as constrained?',
    'Outcome data on forked chains versus the parent: market capitalization, user migration, developer retention, and exchange listing decisions after each split.',
    'If forks are viable exits, suppression is lower and the reading sits nearer pure coordination; if forks are penalized exits, suppression stands and the reading sits nearer extraction.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(fork_exit_adequacy, empirical, 'Whether fork exit is real or nominal').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(bitcoin_consensus_kernel__maximalist_reading, 2009, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(bitc_tr_t2009, bitcoin_consensus_kernel__maximalist_reading, theater_ratio, 2009, 0.05).
narrative_ontology:measurement(bitc_tr_t2013, bitcoin_consensus_kernel__maximalist_reading, theater_ratio, 2013, 0.12).
narrative_ontology:measurement(bitc_tr_t2015, bitcoin_consensus_kernel__maximalist_reading, theater_ratio, 2015, 0.22).
narrative_ontology:measurement(bitc_tr_t2017, bitcoin_consensus_kernel__maximalist_reading, theater_ratio, 2017, 0.35).
narrative_ontology:measurement(bitc_tr_t2019, bitcoin_consensus_kernel__maximalist_reading, theater_ratio, 2019, 0.36).
narrative_ontology:measurement(bitc_tr_t2021, bitcoin_consensus_kernel__maximalist_reading, theater_ratio, 2021, 0.39).
narrative_ontology:measurement(bitc_tr_t2025, bitcoin_consensus_kernel__maximalist_reading, theater_ratio, 2025, 0.42).

% Extraction over time
narrative_ontology:measurement(bitc_be_t2009, bitcoin_consensus_kernel__maximalist_reading, base_extractiveness, 2009, 0.05).
narrative_ontology:measurement(bitc_be_t2013, bitcoin_consensus_kernel__maximalist_reading, base_extractiveness, 2013, 0.22).
narrative_ontology:measurement(bitc_be_t2015, bitcoin_consensus_kernel__maximalist_reading, base_extractiveness, 2015, 0.35).
narrative_ontology:measurement(bitc_be_t2017, bitcoin_consensus_kernel__maximalist_reading, base_extractiveness, 2017, 0.55).
narrative_ontology:measurement(bitc_be_t2019, bitcoin_consensus_kernel__maximalist_reading, base_extractiveness, 2019, 0.5).
narrative_ontology:measurement(bitc_be_t2021, bitcoin_consensus_kernel__maximalist_reading, base_extractiveness, 2021, 0.56).
narrative_ontology:measurement(bitc_be_t2025, bitcoin_consensus_kernel__maximalist_reading, base_extractiveness, 2025, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(bitc_su_t2009, bitcoin_consensus_kernel__maximalist_reading, suppression_requirement, 2009, 0.05).
narrative_ontology:measurement(bitc_su_t2013, bitcoin_consensus_kernel__maximalist_reading, suppression_requirement, 2013, 0.12).
narrative_ontology:measurement(bitc_su_t2015, bitcoin_consensus_kernel__maximalist_reading, suppression_requirement, 2015, 0.4).
narrative_ontology:measurement(bitc_su_t2017, bitcoin_consensus_kernel__maximalist_reading, suppression_requirement, 2017, 0.72).
narrative_ontology:measurement(bitc_su_t2019, bitcoin_consensus_kernel__maximalist_reading, suppression_requirement, 2019, 0.55).
narrative_ontology:measurement(bitc_su_t2021, bitcoin_consensus_kernel__maximalist_reading, suppression_requirement, 2021, 0.5).
narrative_ontology:measurement(bitc_su_t2025, bitcoin_consensus_kernel__maximalist_reading, suppression_requirement, 2025, 0.58).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(bitcoin_consensus_kernel__maximalist_reading, resource_allocation).
narrative_ontology:affects_constraint(bitcoin_consensus_kernel__maximalist_reading, bitcoin_consensus_kernel__utility_reading).
narrative_ontology:affects_constraint(bitcoin_consensus_kernel__maximalist_reading, bitcoin_consensus_kernel__pragmatic_synthesis).

% DUAL FORMULATION NOTE:
% The bitcoin consensus kernel decomposes into three readings that share a referent but not an epsilon: the maximalist reading (the whole consensus ruleset is covenant), the pragmatic synthesis (monetary rules fixed, upper layers open), and the utility reading (a minimum viable mechanism, iterative by design). They are separate constraints because assessing the same network against each reading's covenant yields different extraction profiles; they are linked because each reading's legitimacy claim is evidence for or against the others.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

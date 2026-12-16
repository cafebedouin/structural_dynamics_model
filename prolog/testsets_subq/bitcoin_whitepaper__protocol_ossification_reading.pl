% ============================================================================
% CONSTRAINT STORY: bitcoin_whitepaper__protocol_ossification_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-10
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_bitcoin_whitepaper__protocol_ossification_reading, []).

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
 *   constraint_id: bitcoin_whitepaper__protocol_ossification_reading
 *   human_readable: Bitcoin Protocol Ossification Norm (near-universal consensus required for protocol change)
 *   domain: economic/technological/governance
 *
 * SUMMARY:
 *   This story is the governance reading of the bitcoin whitepaper kernel:
 *   the claim that a protocol change is illegitimate unless it approaches
 *   universal consensus, and that stability outranks capability as a virtue.
 *   The norm emerged from a real conflict over block size and has since
 *   hardened into the operating constitution of the project. It coordinates
 *   genuinely: it gives holders a credible promise that the rules will not
 *   change under them and prevents a split on every proposal. It also
 *   distributes costs unevenly: those who need base-layer changes, and those
 *   who pay for scarce block space, bear the price of the stability that
 *   protects incumbent positions and the businesses built on them. The
 *   interval is abstract (0-10); I read it as roughly a decade, one unit per
 *   year, from the mid-2010s conflict to the contemporary post-Taproot,
 *   post-inscription state. That is an assumption, stated here rather than
 *   hidden.
 *
 * KEY AGENTS:
 *   - bitcoin_core_maintainers: agenda setter (organized/constrained) - administers the merge gate; their authority is largely the authority to decline
 *   - long_term_holders: primary beneficiary (powerful/mobile) - protected by the rule-set's immutability, free to leave
 *   - institutional_custodians: beneficiary (institutional/mobile) - sell the asset's non-discretionary governance as the investment case
 *   - mining_pools: beneficiary and payer (organized/constrained) - earn fees and protected coin value, hold no protocol authority
 *   - higher_layer_builders: beneficiary and payer (moderate/constrained) - inherit a stable base layer and its congestion
 *   - base_layer_change_proponents: primary target (moderate/constrained) - proposals stalled indefinitely, careers exposed
 *   - fee_pressured_users: target (powerless/constrained) - pay for scarce block space they cannot influence
 *   - large_block_faction: excluded (moderate/arbitrage) - lost the public conflict and forked out
 *   - protocol_governance_researchers: analytical observer (analytical/analytical) - can compare stated and operative thresholds, binds nothing
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(bitcoin_whitepaper__protocol_ossification_reading, 0.55).
domain_priors:suppression_score(bitcoin_whitepaper__protocol_ossification_reading, 0.6).
domain_priors:theater_ratio(bitcoin_whitepaper__protocol_ossification_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(bitcoin_whitepaper__protocol_ossification_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(bitcoin_whitepaper__protocol_ossification_reading, suppression_requirement, 0.6).
narrative_ontology:constraint_metric(bitcoin_whitepaper__protocol_ossification_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(bitcoin_whitepaper__protocol_ossification_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(bitcoin_whitepaper__protocol_ossification_reading, resistance, 0.4).

% --- Constraint claim ---
narrative_ontology:constraint_claim(bitcoin_whitepaper__protocol_ossification_reading, tangled_rope).
narrative_ontology:human_readable(bitcoin_whitepaper__protocol_ossification_reading, "Bitcoin Protocol Ossification Norm (near-universal consensus required for protocol change)").
narrative_ontology:topic_domain(bitcoin_whitepaper__protocol_ossification_reading, "economic/technological/governance").

domain_priors:requires_active_enforcement(bitcoin_whitepaper__protocol_ossification_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(bitcoin_whitepaper__protocol_ossification_reading, 'a5cb0932-37a1-4dd3-825f-ca5333c47747').
narrative_ontology:cs_kernel_codification('a5cb0932-37a1-4dd3-825f-ca5333c47747', fixed_text).
narrative_ontology:cs_authority_grounding('a5cb0932-37a1-4dd3-825f-ca5333c47747', practice).
narrative_ontology:cs_interpretation_layer_present('a5cb0932-37a1-4dd3-825f-ca5333c47747').
narrative_ontology:cs_reading_relation('a5cb0932-37a1-4dd3-825f-ca5333c47747', bitcoin_whitepaper__p2p_cash_reading, influences).
narrative_ontology:cs_reading_relation('a5cb0932-37a1-4dd3-825f-ca5333c47747', bitcoin_whitepaper__digital_gold_reading, coexists_with).
narrative_ontology:cs_axiom('a5cb0932-37a1-4dd3-825f-ca5333c47747', foundational, near_universal_consensus_threshold).
narrative_ontology:cs_axiom_status(near_universal_consensus_threshold, holdable).
narrative_ontology:cs_axiom_grounding('a5cb0932-37a1-4dd3-825f-ca5333c47747', near_universal_consensus_threshold, conventional).
narrative_ontology:cs_axiom('a5cb0932-37a1-4dd3-825f-ca5333c47747', secondary, stability_over_capability).
narrative_ontology:cs_axiom_status(stability_over_capability, holdable).
narrative_ontology:cs_axiom_grounding('a5cb0932-37a1-4dd3-825f-ca5333c47747', stability_over_capability, instrumental).
narrative_ontology:cs_reference_frame('a5cb0932-37a1-4dd3-825f-ca5333c47747', settled_protocol_rule_set).
narrative_ontology:cs_drift_state('a5cb0932-37a1-4dd3-825f-ca5333c47747', contemporary, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('a5cb0932-37a1-4dd3-825f-ca5333c47747', '').
narrative_ontology:cs_kernel_id(bitcoin_whitepaper__protocol_ossification_reading, bitcoin_whitepaper).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(bitcoin_whitepaper__protocol_ossification_reading, long_term_holders).
narrative_ontology:constraint_beneficiary(bitcoin_whitepaper__protocol_ossification_reading, institutional_custodians).
narrative_ontology:constraint_beneficiary(bitcoin_whitepaper__protocol_ossification_reading, mining_pools).
narrative_ontology:constraint_beneficiary(bitcoin_whitepaper__protocol_ossification_reading, higher_layer_builders).
narrative_ontology:constraint_victim(bitcoin_whitepaper__protocol_ossification_reading, base_layer_change_proponents).
narrative_ontology:constraint_victim(bitcoin_whitepaper__protocol_ossification_reading, fee_pressured_users).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(bitcoin_whitepaper__protocol_ossification_reading, mining_pools).
narrative_ontology:constraint_victim(bitcoin_whitepaper__protocol_ossification_reading, higher_layer_builders).
narrative_ontology:constraint_vindicates(bitcoin_whitepaper__protocol_ossification_reading, non_discretionary_monetary_rule).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hold the merge keys and the review queue for consensus changes. Their authority under the norm is chiefly the authority to decline: a proposal without overwhelming support has no path, and a maintainer who merges a contested change forfeits legitimacy. They are criticized from both directions and are themselves bound by the norm they administer.
narrative_ontology:constraint_stakeholder(bitcoin_whitepaper__protocol_ossification_reading, bitcoin_core_maintainers, agenda_setter,
    organized, generational, constrained, global).

% Hold coins acquired on the expectation that the monetary policy and property rules will not change. The norm shields the value of their holdings from dilution and from rule changes that could invalidate what their coins are. They can sell at any time, so the norm serves them without binding them.
narrative_ontology:constraint_stakeholder(bitcoin_whitepaper__protocol_ossification_reading, long_term_holders, beneficiary,
    powerful, generational, mobile, global).

% Package and custody the asset for regulated buyers. Their products rest on the claim that no party can alter the monetary rule-set, and they cite the absence of discretionary governance in filings and prospectuses. They collect fees from an asset whose investment case is the norm's continued operation.
narrative_ontology:constraint_stakeholder(bitcoin_whitepaper__protocol_ossification_reading, institutional_custodians, beneficiary,
    institutional, generational, mobile, global).

% Earn the issuance subsidy and transaction fees. Congestion raises fee revenue and stability protects the value of what they mine, but they have no formal route to change the rules either: capital is sunk in hardware, and the outcome of the block-size conflict demonstrated that hash power confers no protocol authority.
narrative_ontology:constraint_stakeholder(bitcoin_whitepaper__protocol_ossification_reading, mining_pools, beneficiary,
    organized, biographical, constrained, global).
narrative_ontology:stakeholder_secondary_role(bitcoin_whitepaper__protocol_ossification_reading, mining_pools, payer).

% Build payment channels, wallets, and side systems on a base layer whose rules they can predict. They inherit a stable foundation and the demand that congestion pushes upward. They also absorb the cost: every feature the base layer cannot express must be engineered around, and their products carry the base layer's fee market to their users.
narrative_ontology:constraint_stakeholder(bitcoin_whitepaper__protocol_ossification_reading, higher_layer_builders, beneficiary,
    moderate, biographical, constrained, global).
narrative_ontology:stakeholder_secondary_role(bitcoin_whitepaper__protocol_ossification_reading, higher_layer_builders, payer).

% Propose protocol changes (covenants, new opcodes, alternative commitments) and shepherd them through review. Their proposals sit for years without a decision, reviews never close, and the practical choice is to abandon the work, build around the limitation, or move to another chain. Their professional standing depends on the same process that blocks them.
narrative_ontology:constraint_stakeholder(bitcoin_whitepaper__protocol_ossification_reading, base_layer_change_proponents, payer,
    moderate, biographical, constrained, global).

% Pay for scarce block space whenever they settle on the base layer, with fees set by congestion they cannot vote on. Their exits are custodial accounts, higher-layer channels with their own liquidity costs, or other chains, each of which re-imports some trust they came to the system to avoid.
narrative_ontology:constraint_stakeholder(bitcoin_whitepaper__protocol_ossification_reading, fee_pressured_users, payer,
    powerless, immediate, constrained, global).

% Argued for larger blocks and lost the public conflict over them. Their proposals are now treated as outside the definition of the project, and the chains they forked are labeled as different assets. They had an exit, took it, and remain a live objection that the venue does not seat.
narrative_ontology:constraint_stakeholder(bitcoin_whitepaper__protocol_ossification_reading, large_block_faction, excluded,
    moderate, biographical, arbitrage, global).

% Study how changes actually happen: who proposes, who blocks, what thresholds were operative in past activations. Their analyses are read by every seat and bind none of them; they can compare the stated unanimity rule against observed decisions without standing to alter either.
narrative_ontology:constraint_stakeholder(bitcoin_whitepaper__protocol_ossification_reading, protocol_governance_researchers, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(bitcoin_whitepaper__protocol_ossification_reading, long_term_holders).
narrative_ontology:fixing_cost_class(bitcoin_whitepaper__protocol_ossification_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a single canonical rule-set that every participant can verify and predict. It gives mutually distrusting parties a shared answer to 'which rules am I holding under', removes the need to trust any operator or developer not to change the monetary policy, and prevents the network from splitting every time a coalition proposes something.
% TRANSFER_FUNCTION: Moves the cost of forgone protocol capability onto those who need base-layer changes and onto transactors paying for scarce block space, while protecting the value of existing holdings, custody products, mining revenue, and businesses built on a stable foundation. It also concentrates decision authority in the review process and in whoever can credibly claim to speak for broad refusal.
% ABSENT_VOICES: Users priced out of on-chain settlement, would-be users in jurisdictions without custodial access, proponents of base-layer features who have been dismissed or have left for other chains, and future users who inherit the rule-set without ever having been party to it. The excluded are kept out by the same process that defines consensus; the priced-out are absent because participation in the debate tracks participation in the fee market.
% DISAPPEARANCE_RATIONALE: If the norm vanished overnight, contentious changes would proceed on developer or miner initiative, a chain split would be expected rather than avoided, custody and fund products would reprice against discretionary governance, and the block-size conflict's settlement would be reopened. Every seat's holdings and business model is priced against the norm's persistence.
% FOUNDING_PROBLEM: How to prevent any concentrated coalition (miners, developers, companies, or a state) from altering the monetary rules of a system that has no sovereign, after the block-size conflict showed that a change could be driven by a well-organized minority with capital and hash power.
% FOUNDING_PROBLEM_CORROBORATION: Maintainers and long-term holders attest the capture risk is live and that the norm is what answers it. Outside the beneficiary set, participants who lost the block-size conflict, developers of the exchange-focused reading, and academic governance researchers attest that the norm has shifted into entrenchment: the arbitrary-change problem was solved for one vector, and the same threshold now blocks changes nobody in the founding dispute contemplated. Mining-pool testimony and published governance analyses corroborate that hash power had no formal authority, which supports both readings at once.
narrative_ontology:disappearance_verdict(bitcoin_whitepaper__protocol_ossification_reading, world_rearranges).
narrative_ontology:founding_problem_status(bitcoin_whitepaper__protocol_ossification_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(bitcoin_whitepaper__protocol_ossification_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(bitcoin_whitepaper__protocol_ossification_reading, 'none', 1).
narrative_ontology:epsilon_provenance(bitcoin_whitepaper__protocol_ossification_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(bitcoin_whitepaper__protocol_ossification_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(bitcoin_whitepaper__protocol_ossification_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(bitcoin_whitepaper__protocol_ossification_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The constraint is claimed as tangled_rope because both halves are real: a genuine coordination function (a shared, verifiable, non-discretionary rule-set among parties who do not trust each other) and asymmetric distribution of its costs (change proponents, priced-out transactors) with active social enforcement. Extractiveness 0.55: substantial but far from total, because the protected property is real and the coordination benefit is not a cover story. Suppression 0.60: this is social, not physical - moderation, delegitimization, the label 'not Bitcoin', career risk for proponents - but it is persistent and effective. Theater 0.42: review is functional (it catches real defects) yet a growing share of activity is process that never reaches a decision, proposals discussed for years with no terminal state. Accessibility collapse 0.55: base-layer change is effectively foreclosed, while exits (higher layers, custody, other chains) remain open at a cost. Resistance 0.40: change proponents keep pushing, but the resistance is dispersed and never coalesces around a single demand. The measurement series share one grid (0, 2, 4, 6, 8, 10) so every metric is authored at every examined point; extractiveness rises as the norm outlives its founding conflict, the theatrical share rises as more proposals are dead-lettered, and suppression requirement rises as enforcement capacity hardened after the block-size settlement. The claim and the metrics are authored independently; where the engine's computed type diverges from tangled_rope, that divergence is the measurement.
 *
 * PERSPECTIVAL GAP:
 *   From the maintainer seat the norm is stewardship: a difficult, thankless gate that protects a system from being captured. From long-term holders it is protection of property. From base-layer proponents it is a veto exercised by people who bear none of the cost of the foregone capability, delivered through a process with no accountable decision point. From fee-pressured users it is an unaddressed price. From the excluded faction it is a definitional maneuver: losing a debate and then being told the debate was never about the project. The seats do not merely disagree about whether the norm is good; they disagree about what counts as a decision under it.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiary declarations (holders, custodians, miners, higher-layer builders) push those seats toward the beneficiary end; victim declarations (change proponents, fee-pressured users) push those seats toward the target end, with the powerless and constrained-exit users nearest full-target. The maintainers sit near the middle without an override: they administer the norm and are bound by it, and the canonical fallback for their power level reflects that ambivalence rather than a clean alignment. The large-block faction is excluded rather than governed, so its d is high but its constraint surface is largely the fork it took. No explicit overrides are authored because the beneficiary/victim declarations plus exit options already separate these seats structurally, and a per-power-atom override would lump unlike agents together.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem - a concentrated coalition changing the monetary rules - has plausibly been solved, and the norm now also blocks changes that problem never distinguished (privacy, expressiveness, scaling beyond the base layer). Whether that is mandatrophy or a still-live defense depends on whether capture risk is viewed as continuing or spent, which is why founding_problem_status is contested rather than dead. Classifying this as tangled_rope rather than snare prevents mislabeling real coordination as pure extraction; classifying it as tangled_rope rather than rope prevents treating a cost-bearing asymmetry as a commons. The piton reading is rejected: the constraint is not atrophied theater, it actively stops things.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_individuation,
    'This story instantiates the protocol_ossification_reading of the bitcoin_whitepaper kernel. What would the sibling readings (p2p_cash_reading, digital_gold_reading) change structurally, and where is the disagreement located?',
    'Compare the three stories'' authored extractiveness, beneficiary and victim sets, and claimed types side by side. The disagreement is located in the referent''s purpose - medium of exchange, store of value, or stability norm - not in the whitepaper text, which underdetermines all three.',
    'If the readings were measured as one constraint, extractiveness would average across incompatible referents and the victim set would be unassignable. Keeping them separate preserves the invariance principle: same kernel, three constraints.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_individuation, conceptual, 'Kernel committer structure: one whitepaper, three readings with different referents.').

omega_variable(
    blocking_coalition_measurement,
    'What fraction of economic stakeholders can actually block a protocol change under the operating process, as opposed to the norm''s stated near-universal-consensus threshold?',
    'Case analysis of past activations and failures (SegWit, Taproot, the abandoned SegWit2x), measuring which parties'' opposition was sufficient to stop or to force a change.',
    'If a small, well-positioned minority can block, the norm operates as asymmetric extraction in coordination''s clothing. If blocking genuinely requires broad opposition, the coordination reading is supported and extractiveness should be revised downward.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(blocking_coalition_measurement, empirical, 'Stated unanimity versus effective veto power.').

omega_variable(
    diffuse_victim_visibility,
    'Are the costs of ossification concentrated on identifiable parties (change proponents, priced-out transactors) or diffuse across future users who never appear in the debate?',
    'Attribute forgone capability and fee incidence across the interval, distinguishing costs borne by organized parties who can object from costs borne by unrepresented users.',
    'If diffuse, the costs are real but unmobilizable, and resistance stays low regardless of how large the costs are - which would make the constraint''s extraction systematically under-measured by any method that reads only participants.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(diffuse_victim_visibility, empirical, 'Whether the cost-bearing parties can appear in the process that assigns their costs.').

omega_variable(
    stability_priority_is_value_choice,
    'Is ''stability is the primary virtue'' a factual claim about what preserves the system''s properties, or a value choice between predictability and capability?',
    'Nothing empirical settles it. It is resolved only by which properties a party prioritizes, and different parties answer differently without error.',
    'If a value choice, the constraint''s classification cannot be settled by data alone and this reading''s extractiveness is preference-indexed rather than purely descriptive.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(stability_priority_is_value_choice, preference, 'Whether the ranking of stability above capability is empirical or evaluative.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(bitcoin_whitepaper__protocol_ossification_reading, 0, 10).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(bitc_tr_t0, bitcoin_whitepaper__protocol_ossification_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(bitc_tr_t2, bitcoin_whitepaper__protocol_ossification_reading, theater_ratio, 2, 0.24).
narrative_ontology:measurement(bitc_tr_t4, bitcoin_whitepaper__protocol_ossification_reading, theater_ratio, 4, 0.3).
narrative_ontology:measurement(bitc_tr_t6, bitcoin_whitepaper__protocol_ossification_reading, theater_ratio, 6, 0.34).
narrative_ontology:measurement(bitc_tr_t8, bitcoin_whitepaper__protocol_ossification_reading, theater_ratio, 8, 0.38).
narrative_ontology:measurement(bitc_tr_t10, bitcoin_whitepaper__protocol_ossification_reading, theater_ratio, 10, 0.42).

% Extraction over time
narrative_ontology:measurement(bitc_be_t0, bitcoin_whitepaper__protocol_ossification_reading, base_extractiveness, 0, 0.38).
narrative_ontology:measurement(bitc_be_t2, bitcoin_whitepaper__protocol_ossification_reading, base_extractiveness, 2, 0.44).
narrative_ontology:measurement(bitc_be_t4, bitcoin_whitepaper__protocol_ossification_reading, base_extractiveness, 4, 0.48).
narrative_ontology:measurement(bitc_be_t6, bitcoin_whitepaper__protocol_ossification_reading, base_extractiveness, 6, 0.5).
narrative_ontology:measurement(bitc_be_t8, bitcoin_whitepaper__protocol_ossification_reading, base_extractiveness, 8, 0.53).
narrative_ontology:measurement(bitc_be_t10, bitcoin_whitepaper__protocol_ossification_reading, base_extractiveness, 10, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(bitc_su_t0, bitcoin_whitepaper__protocol_ossification_reading, suppression_requirement, 0, 0.42).
narrative_ontology:measurement(bitc_su_t2, bitcoin_whitepaper__protocol_ossification_reading, suppression_requirement, 2, 0.5).
narrative_ontology:measurement(bitc_su_t4, bitcoin_whitepaper__protocol_ossification_reading, suppression_requirement, 4, 0.55).
narrative_ontology:measurement(bitc_su_t6, bitcoin_whitepaper__protocol_ossification_reading, suppression_requirement, 6, 0.57).
narrative_ontology:measurement(bitc_su_t8, bitcoin_whitepaper__protocol_ossification_reading, suppression_requirement, 8, 0.59).
narrative_ontology:measurement(bitc_su_t10, bitcoin_whitepaper__protocol_ossification_reading, suppression_requirement, 10, 0.6).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(bitcoin_whitepaper__protocol_ossification_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(bitcoin_whitepaper__protocol_ossification_reading, bitcoin_whitepaper__p2p_cash_reading).
narrative_ontology:affects_constraint(bitcoin_whitepaper__protocol_ossification_reading, bitcoin_whitepaper__digital_gold_reading).

% DUAL FORMULATION NOTE:
% The bitcoin_whitepaper kernel decomposes into three structurally distinct constraints with different referents and different extraction profiles: the exchange reading (high cost where base-layer capacity is fixed), the store-of-value reading (low cost where rule stability is the product), and this governance reading (the norm itself). This story's epsilon is authored for the standing arrangement under contest - the consensus norm as it operates - assessed from the ossification reading's own seat, not for a hypothetical alternative governance regime. The family is linked so contamination analysis can follow influence from the governance reading into both use-oriented readings.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

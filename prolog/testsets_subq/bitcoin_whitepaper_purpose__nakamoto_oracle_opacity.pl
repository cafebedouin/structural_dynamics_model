% ============================================================================
% CONSTRAINT STORY: bitcoin_whitepaper_purpose__nakamoto_oracle_opacity
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_bitcoin_whitepaper_purpose__nakamoto_oracle_opacity, []).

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
 *   constraint_id: bitcoin_whitepaper_purpose__nakamoto_oracle_opacity
 *   human_readable: Nakamoto Oracle Opacity: The Whitepaper as Contested Substrate
 *   domain: distributed_systems/monetary_theory/technology_governance
 *
 * SUMMARY:
 *   The Bitcoin whitepaper is a kernel: a fixed text that many parties cite
 *   as the network's charter. This reading holds that the decisive event was
 *   not anything the text says but the author's 2011 withdrawal, which
 *   removed the only interpreter who could settle disputes by fiat and left
 *   the text as contested substrate. What governs now is the absence of an
 *   oracle: every faction claims fidelity, no mechanism adjudicates between
 *   the claims, and forks proliferate as the default form of disagreement.
 *   The constraint models that governance arrangement and the seats it
 *   creates: maintainers who deny authority while exercising it, miners and
 *   exchanges that price the ambiguity, claimants who try to occupy the
 *   founder's seat, holders and losing factions that bear the costs, and the
 *   absent founder whose silence makes every fidelity claim possible and
 *   unverifiable. It is one reading of the kernel, authored as a clean
 *   constraint in its own right.
 *
 * KEY AGENTS:
 *   - bitcoin_core_maintainers: agenda setter (organized / constrained) - holds merge keys and the BIP process; denies interpretive authority while exercising it
 *   - mining_pools: beneficiary (organized / mobile) - mine both sides of forks and sell hashpower to whichever chain pays
 *   - exchange_custodians: beneficiary and agenda setter (institutional / arbitrage) - assign the BTC ticker and convert interpretive contests into listings
 *   - self_claimed_satoshi_claimants: beneficiary (moderate / identity_locked) - attempt to occupy the absent founder's seat by identity claim
 *   - ordinary_holders: payer (powerless / constrained) - bear dilution, fee spikes, and ticker confusion with no interpretive seat
 *   - big_block_faction: payer (organized / constrained) - lost the name and liquidity in 2017 while still claiming whitepaper fidelity
 *   - full_node_operators: payer (moderate / constrained) - enforce rules but cannot coordinate interpretation across implementations
 *   - satoshi_nakamoto: excluded (powerful / mobile) - the absent founder who could clarify the text and does not
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(bitcoin_whitepaper_purpose__nakamoto_oracle_opacity, 0.58).
domain_priors:suppression_score(bitcoin_whitepaper_purpose__nakamoto_oracle_opacity, 0.38).
domain_priors:theater_ratio(bitcoin_whitepaper_purpose__nakamoto_oracle_opacity, 0.62).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(bitcoin_whitepaper_purpose__nakamoto_oracle_opacity, extractiveness, 0.58).
narrative_ontology:constraint_metric(bitcoin_whitepaper_purpose__nakamoto_oracle_opacity, suppression_requirement, 0.38).
narrative_ontology:constraint_metric(bitcoin_whitepaper_purpose__nakamoto_oracle_opacity, theater_ratio, 0.62).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(bitcoin_whitepaper_purpose__nakamoto_oracle_opacity, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(bitcoin_whitepaper_purpose__nakamoto_oracle_opacity, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(bitcoin_whitepaper_purpose__nakamoto_oracle_opacity, tangled_rope).
narrative_ontology:human_readable(bitcoin_whitepaper_purpose__nakamoto_oracle_opacity, "Nakamoto Oracle Opacity: The Whitepaper as Contested Substrate").
narrative_ontology:topic_domain(bitcoin_whitepaper_purpose__nakamoto_oracle_opacity, "distributed_systems/monetary_theory/technology_governance").

domain_priors:requires_active_enforcement(bitcoin_whitepaper_purpose__nakamoto_oracle_opacity).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(bitcoin_whitepaper_purpose__nakamoto_oracle_opacity, 'f794ee69-6f3f-4895-8278-974de2031bf1').
narrative_ontology:cs_kernel_codification('f794ee69-6f3f-4895-8278-974de2031bf1', fixed_text).
narrative_ontology:cs_authority_grounding('f794ee69-6f3f-4895-8278-974de2031bf1', distributed).
narrative_ontology:cs_reading_relation('f794ee69-6f3f-4895-8278-974de2031bf1', bitcoin_whitepaper_purpose__electronic_cash_reading, influences).
narrative_ontology:cs_reading_relation('f794ee69-6f3f-4895-8278-974de2031bf1', bitcoin_whitepaper_purpose__store_of_value_reading, coexists_with).
narrative_ontology:cs_axiom('f794ee69-6f3f-4895-8278-974de2031bf1', foundational, interpretive_authority_irrecoverably_absent).
narrative_ontology:cs_axiom_status(interpretive_authority_irrecoverably_absent, holdable).
narrative_ontology:cs_axiom_grounding('f794ee69-6f3f-4895-8278-974de2031bf1', interpretive_authority_irrecoverably_absent, conventional).
narrative_ontology:cs_axiom('f794ee69-6f3f-4895-8278-974de2031bf1', secondary, textual_fidelity_claims_non_adjudicable).
narrative_ontology:cs_axiom_status(textual_fidelity_claims_non_adjudicable, holdable).
narrative_ontology:cs_axiom_grounding('f794ee69-6f3f-4895-8278-974de2031bf1', textual_fidelity_claims_non_adjudicable, empirically_contingent).
narrative_ontology:cs_reference_frame('f794ee69-6f3f-4895-8278-974de2031bf1', text_as_sufficient_specification).
narrative_ontology:cs_drift_state('f794ee69-6f3f-4895-8278-974de2031bf1', post_blocksize_war, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('f794ee69-6f3f-4895-8278-974de2031bf1', '').
narrative_ontology:cs_kernel_id(bitcoin_whitepaper_purpose__nakamoto_oracle_opacity, bitcoin_whitepaper_purpose).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(bitcoin_whitepaper_purpose__nakamoto_oracle_opacity, mining_pools).
narrative_ontology:constraint_beneficiary(bitcoin_whitepaper_purpose__nakamoto_oracle_opacity, exchange_custodians).
narrative_ontology:constraint_beneficiary(bitcoin_whitepaper_purpose__nakamoto_oracle_opacity, self_claimed_satoshi_claimants).
narrative_ontology:constraint_victim(bitcoin_whitepaper_purpose__nakamoto_oracle_opacity, ordinary_holders).
narrative_ontology:constraint_victim(bitcoin_whitepaper_purpose__nakamoto_oracle_opacity, big_block_faction).
narrative_ontology:constraint_victim(bitcoin_whitepaper_purpose__nakamoto_oracle_opacity, full_node_operators).
narrative_ontology:constraint_vindicates(bitcoin_whitepaper_purpose__nakamoto_oracle_opacity, no_founder_authority_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hold the merge keys and the BIP editorial process for the reference implementation. They publicly deny interpretive authority while their acceptance or rejection of a change is the practical threshold for what ships under the Bitcoin name. They are funded by grants and sponsorship, answer to a diffuse user base, and cannot resign the interpretive seat without someone else filling it; their exit is constrained by reputation inside the ecosystem.
narrative_ontology:constraint_stakeholder(bitcoin_whitepaper_purpose__nakamoto_oracle_opacity, bitcoin_core_maintainers, agenda_setter,
    organized, generational, constrained, global).

% Aggregate hashpower and sell it to the highest-paying chain. When a fork opens they can mine both sides, converting interpretive ambiguity into revenue, and they signal for upgrades whose legitimacy they do not control. Their hashpower is mobile across chains; their political authority was tested in 2017 and discounted afterward, but fork arbitrage and the fee stream the ambiguity protects continue to flow to them.
narrative_ontology:constraint_stakeholder(bitcoin_whitepaper_purpose__nakamoto_oracle_opacity, mining_pools, beneficiary,
    organized, biographical, mobile, global).

% Assign the BTC ticker and decide which fork gets liquidity and customer access. They do not read the whitepaper to adjudicate; they convert an unadjudicable interpretive contest into a market listing, collecting trading, custody, and listing revenue from every fork they admit. Their exit is easy: they can list all sides and let customers choose, which is precisely how the ambiguity's value accrues to them.
narrative_ontology:constraint_stakeholder(bitcoin_whitepaper_purpose__nakamoto_oracle_opacity, exchange_custodians, beneficiary,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(bitcoin_whitepaper_purpose__nakamoto_oracle_opacity, exchange_custodians, agenda_setter).

% Claim to be the absent founder or his legitimate heir; the 2015-2016 identity claims and the later BSV campaign are the public cases. The claim converts the oracle vacuum into attention, a following, and a tradable network. It cannot be publicly abandoned without dissolving the position that sustains them, so their exit is identity-locked even though the underlying evidence is contested.
narrative_ontology:constraint_stakeholder(bitcoin_whitepaper_purpose__nakamoto_oracle_opacity, self_claimed_satoshi_claimants, beneficiary,
    moderate, biographical, identity_locked, global).

% Hold balances for savings or payment. Every fork dilutes the meaning of what they hold and every ticker dispute forces them to trust a custodian for the name of their own asset. They have no seat in the mailing lists or mining signaling, bear fee spikes and reorg confusion, and their only exit is to sell or to custody with someone else.
narrative_ontology:constraint_stakeholder(bitcoin_whitepaper_purpose__nakamoto_oracle_opacity, ordinary_holders, payer,
    powerless, biographical, constrained, global).

% Advocated larger blocks as the whitepaper's cash purpose, lost the Bitcoin ticker and the reference repository in 2017, and continued on Bitcoin Cash and its descendants. They still claim whitepaper fidelity and cite the title and payment sections, but the split cost them liquidity, developer talent, and the name; they bear the costs of having lost an interpretive contest no text could settle in their favor.
narrative_ontology:constraint_stakeholder(bitcoin_whitepaper_purpose__nakamoto_oracle_opacity, big_block_faction, payer,
    organized, biographical, constrained, global).

% Run validating software and thereby enforce whatever rules they accept. They are the stated ground of legitimacy for every fork, yet they are dispersed, cannot coordinate interpretation, and must choose among implementations whose defaults are set elsewhere. They bear hardware, bandwidth, and upgrade costs, and can exit to another chain or implementation only by abandoning the network they validated.
narrative_ontology:constraint_stakeholder(bitcoin_whitepaper_purpose__nakamoto_oracle_opacity, full_node_operators, payer,
    moderate, biographical, constrained, global).

% The absent founder, who stopped posting in 2010 and said in April 2011 that he had moved on. He holds the earliest coins and could speak at any moment, which makes every fidelity claim both possible and permanently unverifiable. He is not in the conversation and has declined to return to it; his silence is the seat around which the others organize.
narrative_ontology:constraint_stakeholder(bitcoin_whitepaper_purpose__nakamoto_oracle_opacity, satoshi_nakamoto, excluded,
    powerful, civilizational, mobile, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(bitcoin_whitepaper_purpose__nakamoto_oracle_opacity, exchange_custodians).
narrative_ontology:fixing_cost_class(bitcoin_whitepaper_purpose__nakamoto_oracle_opacity, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Supplies a common reference text and rule-set that independent implementers, node operators, and miners can cite to converge on compatible consensus rules without a sovereign or trusted third party. With no interpreter to decree meaning, agreement must be produced socially, which is the coordination the arrangement performs.
% TRANSFER_FUNCTION: Moves interpretive legitimacy, and the market value that follows it, from the absent founder to whoever successfully claims fidelity to the text. During a fork it moves holder value toward exchanges, miners, and claimants who can price or mine both sides, and it moves the costs of the split onto holders and losing factions.
% ABSENT_VOICES: Satoshi Nakamoto, who withdrew and declined to return, is the most consequential absent voice: he could clarify the text and does not. Ordinary users who want a stable medium of exchange have no seat in the mailing lists, mining signaling, or ticker decisions that settle the question for them. Future holders inherit irreversible protocol choices they never voted on.
% DISAPPEARANCE_RATIONALE: If an authoritative interpreter appeared overnight, contested upgrade paths, opcode sets, and monetary parameters would be adjudicated instead of fought out; the BIP process would become subordinate to the oracle; exchange ticker arbitration would lose its adjudicative role; minority fidelity claims would lose their ground; and the ossification strategy would end. The seats that now profit from ambiguity would have to renegotiate their positions.
% FOUNDING_PROBLEM: How can a monetary system change its rules without a sovereign or trusted third party while remaining credible to holders? The whitepaper supplied a fixed reference, and the founder's withdrawal removed the interpreter who could have settled what it meant.
% FOUNDING_PROBLEM_CORROBORATION: Satoshi's own withdrawal message attests the disappearance, not the intent. Protocol historians and the public archives of the blocksize war attest the subsequent interpretive contest from outside the benefiting parties; the Bitcoin Cash and BSV splits are public evidence that fidelity claims did not converge. No one corroborates the founder's intended resolution, because he never gave one after 2011.
narrative_ontology:disappearance_verdict(bitcoin_whitepaper_purpose__nakamoto_oracle_opacity, world_rearranges).
narrative_ontology:founding_problem_status(bitcoin_whitepaper_purpose__nakamoto_oracle_opacity, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(bitcoin_whitepaper_purpose__nakamoto_oracle_opacity, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(bitcoin_whitepaper_purpose__nakamoto_oracle_opacity, 'none', 1).
narrative_ontology:epsilon_provenance(bitcoin_whitepaper_purpose__nakamoto_oracle_opacity, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(bitcoin_whitepaper_purpose__nakamoto_oracle_opacity_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(bitcoin_whitepaper_purpose__nakamoto_oracle_opacity, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(bitcoin_whitepaper_purpose__nakamoto_oracle_opacity_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.58 because the interpretive vacuum yields real rents (ticker assignment, fork arbitrage, identity claims) that are paid for by holders and losing factions, not because the network fails to coordinate on rules. Suppression is 0.38: exits are formally open (anyone may fork) but social enforcement of the Bitcoin name, mailing-list moderation, and custodial ticker control make staying costly. Theater is 0.62 because fidelity claims are largely ritual: the whitepaper is cited to ratify decisions more often than to make them. Accessibility collapse (0.45) reflects that forking is cheap in code but expensive in liquidity and network effects; resistance (0.55) reflects the active fork, litigation, and founder-clarification campaigns the arrangement meets. The temporal series runs on one shared grid (0, 3, 6, 9, 12, 15, years since 2011): extraction accumulates, theater rises, and suppression spikes during the 2015-2017 blocksize war before decaying into normalization. suppression_requirement is authored because the enforcement capacity of the interpretive regime genuinely changed over the interval, not merely its extraction.
 *
 * PERSPECTIVAL GAP:
 *   The same arrangement computes differently by seat. For exchange custodians and miners the vacuum is an opportunity: they can act on both sides of a fork and are paid for liquidity and hashpower regardless of which reading wins. For Core maintainers it is responsibility without authority: they are blamed for every decision while denying that they decide. For holders, node operators, and the losing faction it is extraction: their holdings and work are diluted or redirected by contests they cannot adjudicate. The absent founder sits outside the arrangement: he could end the ambiguity and does not.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are the seats that collect from the ambiguity without bearing its costs: exchanges (ticker and listing rents), miners (fork arbitrage and fee streams), and self-claimed founder claimants (attention and a tradable network). Victims are the seats that bear the costs: ordinary holders (dilution, fee spikes, ticker confusion), the losing big-block faction (lost name, liquidity, and developer talent), and dispersed full-node operators (infrastructure and upgrade costs without interpretive coordination). Core maintainers are agenda setters, neither collecting rents nor bearing the full costs; the absent founder is excluded, since he would have something to say and is not in the conversation.
 *
 * MANDATROPHY ANALYSIS:
 *   The whitepaper's mandate has partly atrophied: it is cited more for legitimacy than for specification, and the network's real governance runs through maintainers, miners, exchanges, and node operators. This is not a pure piton, because identifiable seats do profit from the ambiguity and because the shared text still performs genuine coordination across independent implementations. It is not a pure rope either: the coordination is real, but the fidelity claims that sustain it transfer value to seats that do not bear the costs. Tangled rope is the honest classification. If the whitepaper_operative_vs_totem omega resolves to totem and no seat captured the gains, the arrangement would drift toward piton; the gain_flow receipt (exchange_custodians) is what keeps that resolution from being the default. Fixing is prohibitive: it would require an interpreter accepted by all factions, and every candidate interpreter is itself a faction.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement among readings of bitcoin_whitepaper_purpose located, and does this reading measure the same quantity as its siblings?',
    'Compare the sibling stories'' structural data (extractiveness, beneficiaries, victims, claimed types) side by side. This story instantiates nakamoto_oracle_opacity; electronic_cash_reading and store_of_value_reading locate the binding commitment in the monetary function. No single story can adjudicate the kernel.',
    'If the disagreement is located in interpretive authority rather than monetary purpose, this reading''s extractiveness measures governance rent and is not commensurable with sibling values; if it is located in the same monetary question, the family''s readings can be ranked on one axis.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'This is one reading of bitcoin_whitepaper_purpose; sibling readings locate the kernel''s binding commitment in cash use versus full-node verifiability.').

omega_variable(
    oracle_reconstruction_feasibility,
    'Could an authoritative interpreter be reconstructed (a canonical specification, a foundation, a court-like process, or a constitutional convention), and would it reduce fork proliferation?',
    'Observe whether any candidate interpreter can secure acceptance across maintainers, miners, exchanges, and node operators; compare fork rates before and after any such institution emerges.',
    'If reconstruction is cheap, the vacuum is a piton of inertia and theater rather than a structural tangled rope; if it is prohibitive, the opacity is load-bearing and the extraction is structural.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(oracle_reconstruction_feasibility, empirical, 'Whether the missing oracle is replaceable and whether replacement would converge interpretation.').

omega_variable(
    founder_intent_recoverability,
    'Is Satoshi''s intended reading recoverable from the surviving corpus (whitepaper, forum posts, emails), or is it irreducibly underdetermined?',
    'Archival philology of the public and private corpus; even a complete corpus cannot settle whether the founder''s 2008-2010 intent binds 2020s conditions.',
    'If recoverable, the oracle could be simulated by scholarship and this reading''s opacity claim weakens; if not, every fidelity claim is permanently non-adjudicable.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(founder_intent_recoverability, conceptual, 'Whether the absent founder''s intent can be read off the surviving corpus.').

omega_variable(
    whitepaper_operative_vs_totem,
    'Does the whitepaper actually constrain protocol decisions, or is it a post-hoc totem for decisions already made by maintainers, miners, and markets?',
    'Trace upgrade debates (blocksize, SegWit, Taproot, opcode additions) for whitepaper citations that changed outcomes rather than ratified them.',
    'If totem, theater_ratio is high and the constraint leans piton; if operative, the shared text is doing genuine coordination work and the tangled-rope reading is confirmed.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(whitepaper_operative_vs_totem, empirical, 'Whether the kernel text is causally operative or ceremonial.').

omega_variable(
    exchange_ticker_as_de_facto_oracle,
    'Do exchange ticker assignments function as the de facto oracle the founder''s absence removed?',
    'Compare market naming conventions with developer and node consensus during fork events; test whether ticker changes preceded or followed node-adoption changes.',
    'If exchanges adjudicate, gain_flow is correctly concentrated there and the constraint is a captured arrangement; if nodes and developers adjudicate and exchanges merely follow, the gains are more diffuse and the piton risk rises.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(exchange_ticker_as_de_facto_oracle, empirical, 'Whether custodial ticker assignment is the operative interpreter of the kernel.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(bitcoin_whitepaper_purpose__nakamoto_oracle_opacity, 0, 15).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(bitc_tr_t0, bitcoin_whitepaper_purpose__nakamoto_oracle_opacity, theater_ratio, 0, 0.22).
narrative_ontology:measurement(bitc_tr_t3, bitcoin_whitepaper_purpose__nakamoto_oracle_opacity, theater_ratio, 3, 0.31).
narrative_ontology:measurement(bitc_tr_t6, bitcoin_whitepaper_purpose__nakamoto_oracle_opacity, theater_ratio, 6, 0.44).
narrative_ontology:measurement(bitc_tr_t9, bitcoin_whitepaper_purpose__nakamoto_oracle_opacity, theater_ratio, 9, 0.52).
narrative_ontology:measurement(bitc_tr_t12, bitcoin_whitepaper_purpose__nakamoto_oracle_opacity, theater_ratio, 12, 0.58).
narrative_ontology:measurement(bitc_tr_t15, bitcoin_whitepaper_purpose__nakamoto_oracle_opacity, theater_ratio, 15, 0.62).

% Extraction over time
narrative_ontology:measurement(bitc_be_t0, bitcoin_whitepaper_purpose__nakamoto_oracle_opacity, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(bitc_be_t3, bitcoin_whitepaper_purpose__nakamoto_oracle_opacity, base_extractiveness, 3, 0.35).
narrative_ontology:measurement(bitc_be_t6, bitcoin_whitepaper_purpose__nakamoto_oracle_opacity, base_extractiveness, 6, 0.43).
narrative_ontology:measurement(bitc_be_t9, bitcoin_whitepaper_purpose__nakamoto_oracle_opacity, base_extractiveness, 9, 0.49).
narrative_ontology:measurement(bitc_be_t12, bitcoin_whitepaper_purpose__nakamoto_oracle_opacity, base_extractiveness, 12, 0.54).
narrative_ontology:measurement(bitc_be_t15, bitcoin_whitepaper_purpose__nakamoto_oracle_opacity, base_extractiveness, 15, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(bitc_su_t0, bitcoin_whitepaper_purpose__nakamoto_oracle_opacity, suppression_requirement, 0, 0.22).
narrative_ontology:measurement(bitc_su_t3, bitcoin_whitepaper_purpose__nakamoto_oracle_opacity, suppression_requirement, 3, 0.3).
narrative_ontology:measurement(bitc_su_t6, bitcoin_whitepaper_purpose__nakamoto_oracle_opacity, suppression_requirement, 6, 0.55).
narrative_ontology:measurement(bitc_su_t9, bitcoin_whitepaper_purpose__nakamoto_oracle_opacity, suppression_requirement, 9, 0.48).
narrative_ontology:measurement(bitc_su_t12, bitcoin_whitepaper_purpose__nakamoto_oracle_opacity, suppression_requirement, 12, 0.42).
narrative_ontology:measurement(bitc_su_t15, bitcoin_whitepaper_purpose__nakamoto_oracle_opacity, suppression_requirement, 15, 0.38).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(bitcoin_whitepaper_purpose__nakamoto_oracle_opacity, information_standard).
narrative_ontology:affects_constraint(bitcoin_whitepaper_purpose__nakamoto_oracle_opacity, bitcoin_whitepaper_purpose__electronic_cash_reading).
narrative_ontology:affects_constraint(bitcoin_whitepaper_purpose__nakamoto_oracle_opacity, bitcoin_whitepaper_purpose__store_of_value_reading).

% DUAL FORMULATION NOTE:
% The label bitcoin whitepaper purpose conflates three structurally distinct constraints: the monetary-use reading (electronic cash), the security and decentralization reading (store of value), and this interpretive-authority reading (oracle opacity). They share a kernel text but have different extractiveness, different beneficiaries, and different failure modes; per the epsilon-invariance principle they are separate stories linked as a family, not one story with a measurement parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

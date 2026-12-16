% ============================================================================
% CONSTRAINT STORY: npt_article_iv_vi_pairing__grand_bargain
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_npt_article_iv_vi_pairing__grand_bargain, []).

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
 *   constraint_id: npt_article_iv_vi_pairing__grand_bargain
 *   human_readable: NPT Article IV / Article VI Reciprocity Pairing (grand-bargain reading)
 *   domain: international_law/nuclear_governance
 *
 * SUMMARY:
 *   The Treaty on the Non-Proliferation of Nuclear Weapons pairs Article IV's
 *   inalienable right to peaceful uses with Article VI's undertaking to
 *   pursue negotiations on disarmament. This story is the grand-bargain
 *   reading of that pairing: Articles IV and VI are reciprocal obligations,
 *   so non-weapon-state restraint is conditional on weapon-state disarmament
 *   progress, and breach of Article VI undermines the legitimacy of Article
 *   IV. The standing arrangement under contest is the treaty as it has
 *   operated since 1970: arsenals retained and modernized by five states,
 *   restraint verified for everyone else, and a disarmament commitment
 *   without benchmarks or verification. The metrics describe that arrangement
 *   as this reading sees it; they are not hedged across other readings of the
 *   same kernel.
 *
 * KEY AGENTS:
 *   - nuclear_weapon_states: agenda setter and structural beneficiary (institutional/arbitrage) - retain arsenals while administering the regime
 *   - non_nuclear_weapon_states_parties: primary target (organized/constrained) - bear restraint, safeguards costs, and the unperformed disarmament promise
 *   - iaea_secretariat: verification administrator (institutional/constrained) - safeguards and inspection, no mandate over warheads
 *   - un_security_council: enforcement venue (institutional/constrained) - selective Chapter VII action
 *   - tpnw_state_parties: excluded objectors (organized/mobile) - hold an alternative prohibition treaty
 *   - non_party_nuclear_states: outside the constraint (powerful/regional) - hold arsenals with no NPT restraint
 *   - disarmament_civil_society: excluded advocates (moderate/mobile) - document arsenals and press for benchmarks
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(npt_article_iv_vi_pairing__grand_bargain, 0.7).
domain_priors:suppression_score(npt_article_iv_vi_pairing__grand_bargain, 0.58).
domain_priors:theater_ratio(npt_article_iv_vi_pairing__grand_bargain, 0.55).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(npt_article_iv_vi_pairing__grand_bargain, extractiveness, 0.7).
narrative_ontology:constraint_metric(npt_article_iv_vi_pairing__grand_bargain, suppression_requirement, 0.58).
narrative_ontology:constraint_metric(npt_article_iv_vi_pairing__grand_bargain, theater_ratio, 0.55).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(npt_article_iv_vi_pairing__grand_bargain, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(npt_article_iv_vi_pairing__grand_bargain, resistance, 0.62).

% --- Constraint claim ---
narrative_ontology:constraint_claim(npt_article_iv_vi_pairing__grand_bargain, tangled_rope).
narrative_ontology:human_readable(npt_article_iv_vi_pairing__grand_bargain, "NPT Article IV / Article VI Reciprocity Pairing (grand-bargain reading)").
narrative_ontology:topic_domain(npt_article_iv_vi_pairing__grand_bargain, "international_law/nuclear_governance").

domain_priors:requires_active_enforcement(npt_article_iv_vi_pairing__grand_bargain).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(npt_article_iv_vi_pairing__grand_bargain, 'bf9966c5-b26d-4bfd-baa5-a51994523b11').
narrative_ontology:cs_kernel_codification('bf9966c5-b26d-4bfd-baa5-a51994523b11', fixed_text).
narrative_ontology:cs_authority_grounding('bf9966c5-b26d-4bfd-baa5-a51994523b11', distributed).
narrative_ontology:cs_reading_relation('bf9966c5-b26d-4bfd-baa5-a51994523b11', npt_article_iv_vi_pairing__nonproliferation_primary, forecloses).
narrative_ontology:cs_reading_relation('bf9966c5-b26d-4bfd-baa5-a51994523b11', npt_article_iv_vi_pairing__abolitionist, influences).
narrative_ontology:cs_axiom('bf9966c5-b26d-4bfd-baa5-a51994523b11', foundational, article_vi_is_binding_disarmament_obligation).
narrative_ontology:cs_axiom_status(article_vi_is_binding_disarmament_obligation, holdable).
narrative_ontology:cs_axiom_grounding('bf9966c5-b26d-4bfd-baa5-a51994523b11', article_vi_is_binding_disarmament_obligation, conventional).
narrative_ontology:cs_axiom('bf9966c5-b26d-4bfd-baa5-a51994523b11', foundational, article_iv_entitlement_reciprocal_with_disarmament_progress).
narrative_ontology:cs_axiom_status(article_iv_entitlement_reciprocal_with_disarmament_progress, holdable).
narrative_ontology:cs_axiom_grounding('bf9966c5-b26d-4bfd-baa5-a51994523b11', article_iv_entitlement_reciprocal_with_disarmament_progress, deontological).
narrative_ontology:cs_axiom('bf9966c5-b26d-4bfd-baa5-a51994523b11', secondary, verification_burdens_must_be_reciprocal).
narrative_ontology:cs_axiom_status(verification_burdens_must_be_reciprocal, holdable).
narrative_ontology:cs_axiom_grounding('bf9966c5-b26d-4bfd-baa5-a51994523b11', verification_burdens_must_be_reciprocal, conventional).
narrative_ontology:cs_reference_frame('bf9966c5-b26d-4bfd-baa5-a51994523b11', reciprocal_bargain_obligations).
narrative_ontology:cs_drift_state('bf9966c5-b26d-4bfd-baa5-a51994523b11', post_2022_review_conference, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('bf9966c5-b26d-4bfd-baa5-a51994523b11', '').
narrative_ontology:cs_kernel_id(npt_article_iv_vi_pairing__grand_bargain, npt_article_iv_vi_pairing).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(npt_article_iv_vi_pairing__grand_bargain, nuclear_weapon_states).
narrative_ontology:constraint_victim(npt_article_iv_vi_pairing__grand_bargain, non_nuclear_weapon_states_parties).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Recognized holders of nuclear arsenals under the treaty: their possession is not restricted by Articles I-II, which forbid transfer rather than retention. They sit in the review process and the Security Council, read Article VI as a process commitment without benchmarks, and receive the non-proliferation norm and civil nuclear cooperation as legitimacy and security. Leaving the treaty would cost them legitimacy, but leaving any particular disarmament step costs them almost nothing, which is where their practical latitude sits.
narrative_ontology:constraint_stakeholder(npt_article_iv_vi_pairing__grand_bargain, nuclear_weapon_states, agenda_setter,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(npt_article_iv_vi_pairing__grand_bargain, nuclear_weapon_states, beneficiary).

% Gave up the weapons option, accepted IAEA safeguards, and receives Article IV civil nuclear access plus the Article VI promise. They bear inspection costs and restraints on enrichment and reprocessing, and their exit is Article X withdrawal, which is legal but carries sanctions and the loss of security guarantees many of these states depend on. Their leverage is legitimacy: they can block consensus at review conferences and tie compliance to disarmament progress.
narrative_ontology:constraint_stakeholder(npt_article_iv_vi_pairing__grand_bargain, non_nuclear_weapon_states_parties, payer,
    organized, generational, constrained, global).

% Administers safeguards, inspects declared facilities, and reports to the Board of Governors. Its authority and budget come from member states, and the Additional Protocol remains voluntary for many, so its reach tracks what states permit. It verifies non-acquisition but has no mandate over warheads or delivery systems, which leaves Article VI verification outside its scope.
narrative_ontology:constraint_stakeholder(npt_article_iv_vi_pairing__grand_bargain, iaea_secretariat, agenda_setter,
    institutional, generational, constrained, global).

% Receives non-compliance referrals and can impose sanctions or authorize force. Its permanent members are the same weapon states that carry Article VI obligations, so enforcement has been strong against non-weapon-state programs (Iraq, North Korea, Iran) and absent against modernization by its own members. It is the place where the asymmetry becomes procedurally visible.
narrative_ontology:constraint_stakeholder(npt_article_iv_vi_pairing__grand_bargain, un_security_council, agenda_setter,
    institutional, generational, constrained, global).

% Joined a separate prohibition treaty after concluding the NPT route had failed; many are also NPT non-weapon-state parties, acting here in a different capacity. They attend NPT meetings as observers without a vote, argue that humanitarian consequences override the possession distinction, and hold that the bargain has been tried for fifty years. Their alternative treaty gives them standing to speak, but no leverage over the weapon states' arsenals.
narrative_ontology:constraint_stakeholder(npt_article_iv_vi_pairing__grand_bargain, tpnw_state_parties, excluded,
    organized, generational, mobile, global).

% Never joined: India and Pakistan tested in 1998, and Israel maintains an undeclared arsenal. They face no NPT restraint and receive no Article IV legitimacy, though India obtained a safeguards agreement and a supplier waiver. Their existence shows that the treaty's reach is bounded and that the norm can be bypassed by powerful states.
narrative_ontology:constraint_stakeholder(npt_article_iv_vi_pairing__grand_bargain, non_party_nuclear_states, excluded,
    powerful, generational, mobile, regional).

% Research institutes, NGOs, and campaigns document arsenals, supply the technical analysis behind the humanitarian initiative, and press for benchmarks. They have no vote and no formal decision role, but they produce the record that makes the weapon states' claims checkable and the non-weapon states' complaints specific.
narrative_ontology:constraint_stakeholder(npt_article_iv_vi_pairing__grand_bargain, disarmament_civil_society, excluded,
    moderate, generational, mobile, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(npt_article_iv_vi_pairing__grand_bargain, nuclear_weapon_states).
narrative_ontology:fixing_cost_class(npt_article_iv_vi_pairing__grand_bargain, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a common non-proliferation standard (Articles I-III), a shared verification system (IAEA safeguards), a framework for civil nuclear cooperation (Article IV), and a standing negotiating commitment (Article VI) in which every party is pledged to the same eventual goal.
% TRANSFER_FUNCTION: Moves weapons restraint onto non-weapon states, verification costs onto non-weapon states, civil nuclear access to non-weapon states, and a disarmament commitment onto the five weapon states. In practice, security benefit accumulates in the weapon states while restraint and inspection burden fall on the others.
% ABSENT_VOICES: States outside the treaty: India, Pakistan, and Israel hold arsenals and face no restraint, while North Korea withdrew in 2003 and built weapons. Prohibition-treaty states and disarmament groups argue the bargain's disarmament half has failed. Future populations who would bear the consequences of any use are not represented at all.
% DISAPPEARANCE_RATIONALE: If the NPT vanished overnight, safeguards agreements and export controls would lose their legal basis, and several non-weapon states with latent capability (Japan, South Korea, Taiwan, Iran, Saudi Arabia, Turkey, Brazil) would face immediate hedging incentives. Declared arsenals would face no treaty framework and no verification norm, and nuclear cooperation would lose its legitimacy umbrella. The result would be a less coordinated and more proliferated order.
% FOUNDING_PROBLEM: Prevent the spread of nuclear weapons beyond the states that already had them, while preserving access to peaceful nuclear technology and committing all parties to eventual disarmament.
% FOUNDING_PROBLEM_CORROBORATION: Weapon states attest the problem is live and being addressed, citing the 2010 Action Plan and bilateral reductions. Non-weapon states, the ICJ's 1996 advisory opinion, the prohibition treaty's preamble, and independent analysts (for example the Federation of American Scientists' arsenal data) attest that the disarmament obligation has no benchmarks and no measured progress while modernization continues. No party outside the benefiting states attests that the disarmament half is being met.
narrative_ontology:disappearance_verdict(npt_article_iv_vi_pairing__grand_bargain, world_rearranges).
narrative_ontology:founding_problem_status(npt_article_iv_vi_pairing__grand_bargain, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(npt_article_iv_vi_pairing__grand_bargain, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(npt_article_iv_vi_pairing__grand_bargain, 'none', 1).
narrative_ontology:epsilon_provenance(npt_article_iv_vi_pairing__grand_bargain, 0.7, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(npt_article_iv_vi_pairing__grand_bargain_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(npt_article_iv_vi_pairing__grand_bargain, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(npt_article_iv_vi_pairing__grand_bargain_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is high (0.70) because the arrangement asks the many for verified restraint while the few retain and modernize; the asymmetry is the extraction and it does not depend on any single act of bad faith. Suppression (0.58) is moderate: safeguards, export controls, and sanctions are real, but Article X withdrawal is legal and much restraint is secured by security dependence rather than coercion. Theater (0.55) is driven by the Article VI machinery - review-conference documents, steps, and action plans with no benchmarks or verification - while safeguards and export-control functions remain substantive. Accessibility collapse (0.45) is moderate: alternatives exist (withdrawal, prohibition-treaty accession, hedging, wider Article IV interpretation) but are costly. Resistance (0.62) runs through review-conference deadlocks, statements by non-weapon-state groups, the prohibition process, and abstentions on disarmament resolutions. The temporal series shares one grid (1970, 1985, 1995, 2000, 2010, 2017, 2022, 2026) so every metric is authored at every point; the 1995 indefinite extension without conditions, the 2000 steps, and the failed 2015 and 2022 review conferences mark the drift from bargain to unperformed bargain.
 *
 * PERSPECTIVAL GAP:
 *   From the weapon states' seat the regime is a functioning bargain they steward: horizontal proliferation has been limited to a handful of states, reductions from Cold War peaks were real, and benchmarks are absent because the security environment does not permit them. From the non-weapon states' seat the same structure is one-sided: restraint is inspectable and enforceable while disarmament is neither, so the Article IV benefit looks like compensation for a promise that is not being kept. The engine computes this gap from roles, power, and exit options; this commentary does not adjudicate it.
 *
 * DIRECTIONALITY LOGIC:
 *   nuclear_weapon_states is the declared beneficiary: the restraint of others flows to it as security and legitimacy, and its exit from any particular disarmament step is cheap (arbitrage over an unbenchmarked obligation), which should push its effective extraction toward the beneficiary end. non_nuclear_weapon_states_parties is the declared target: it bears safeguards costs and non-acquisition restraint with a legal but costly exit (Article X), so it sits nearer the target end. IAEA and the Security Council are constrained administrators: they enforce and verify but do not collect the surplus, and their reach depends on the same states. Excluded seats (TPNW states, non-parties, civil society) are not declared beneficiaries or victims, so the derivation has no structural claim on them; they are named to record who is absent from the decision structure, not to move the arithmetic.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate question is whether Article VI's function has outlived the arrangement. The disarmament machinery shows the symptom set: review cycles produce documents that are not implemented, consultation substitutes for negotiation, and modernization proceeds through every step. But the NPT also coordinates something live: safeguards, export controls, and the nonproliferation norm still solve a real collective-action problem, and the arrangement is not maintained purely for show. That is why the claim is tangled_rope rather than piton: the same structure that coordinates also distributes the surplus upward. The piton reading of the whole would gain force if non-weapon-state restraint were shown to be mostly the product of security guarantees and alliance dependence rather than the treaty; that question is carried in the restraint_mechanism_ambiguity omega.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_dependence,
    'Which reading of the Article IV / Article VI pairing is correct: reciprocity (this story), nonproliferation primacy, or abolition?',
    'Treaty interpretation under VCLT Articles 31-32 using the travaux preparatoires, subsequent agreements (1995 Principles and Objectives, 2000 steps, 2010 Action Plan), subsequent practice, and any authoritative adjudication. The ICJ''s 1996 advisory opinion addressed Article VI but not Article IV-VI reciprocity directly.',
    'If nonproliferation_primary is correct, Article IV is conditional on Article III verification and Article VI is non-justiciable, so this story''s extractiveness estimate is overstated and the weapon states are compliant rather than extractive. If the abolitionist reading is correct, Article IV is illegitimate where it perpetuates dual-use risk and the estimate is understated. This story''s classification is specific to the grand-bargain reading; a sibling reading would change the beneficiary/victim structure and the conditionality of Article IV.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_dependence, conceptual, 'Which reading of the IV/VI kernel is correct, and what a sibling reading would change.').

omega_variable(
    article_vi_justiciability,
    'Is Article VI an enforceable legal obligation or a non-justiciable political pledge?',
    'Legal analysis of the ICJ''s 1996 advisory opinion (which found an obligation to pursue negotiations in good faith), state practice, and any future adjudication or binding review mechanism.',
    'If non-justiciable, breach cannot undermine Article IV''s legitimacy and the constraint''s suppression falls because non-weapon states have no legal lever; if enforceable, the weapon states are treaty-breach actors and withdrawal or Article IV expansion becomes legally defensible.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(article_vi_justiciability, conceptual, 'The legal status of the disarmament obligation.').

omega_variable(
    verification_reciprocity,
    'Would non-weapon states accept deeper verification (universal Additional Protocol, stricter export controls) in exchange for weapon-state disarmament verification?',
    'Observe whether non-weapon-state compliance rises when reciprocal verification proposals are on the table (for example the UN Disarmament Commission and the Group of Governmental Experts on nuclear disarmament verification), or falls as they are rejected.',
    'If reciprocity is the binding constraint, suppression is a two-way bargain and the extraction is conditional; if verification is simply a service non-weapon states want anyway, the reciprocity claim is weaker and Article IV is a benefit that offsets restraint.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(verification_reciprocity, conceptual, 'Whether verification is reciprocal or one-directional.').

omega_variable(
    withdrawal_license,
    'Does weapon-state breach of Article VI license non-weapon-state withdrawal under Article X or expansion of Article IV rights?',
    'Track state behavior: whether any withdrawal or hedging decision cites disarmament failure (North Korea cited US threats; Iran and Saudi Arabia have hedging motives), and whether Article IV interpretations widen (for example the enrichment provisions in the Iran nuclear deal).',
    'If breach licenses exit, accessibility collapse is lower and persistence more fragile; if withdrawal is unattractive regardless, the reciprocity reading is legally correct but politically inert.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(withdrawal_license, empirical, 'Whether breach creates a practical exit.').

omega_variable(
    restraint_mechanism_ambiguity,
    'Is non-weapon-state restraint enforced by the NPT or chosen for independent security reasons (alliances, guarantees, domestic politics)?',
    'Compare restraint across states with and without security guarantees; examine near-proliferators (South Korea, Taiwan, Japan, Germany) and states that explored programs; test whether safeguards or security dependence does the causal work.',
    'If restraint is mostly voluntary, measured extraction is lower and the arrangement is closer to genuine coordination; if enforced, extraction is higher and the reciprocity claim sharper.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(restraint_mechanism_ambiguity, empirical, 'Whether suppression is structural enforcement or voluntary restraint.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(npt_article_iv_vi_pairing__grand_bargain, 1970, 2026).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(npt__tr_t1970, npt_article_iv_vi_pairing__grand_bargain, theater_ratio, 1970, 0.22).
narrative_ontology:measurement(npt__tr_t1985, npt_article_iv_vi_pairing__grand_bargain, theater_ratio, 1985, 0.3).
narrative_ontology:measurement(npt__tr_t1995, npt_article_iv_vi_pairing__grand_bargain, theater_ratio, 1995, 0.36).
narrative_ontology:measurement(npt__tr_t2000, npt_article_iv_vi_pairing__grand_bargain, theater_ratio, 2000, 0.42).
narrative_ontology:measurement(npt__tr_t2010, npt_article_iv_vi_pairing__grand_bargain, theater_ratio, 2010, 0.46).
narrative_ontology:measurement(npt__tr_t2017, npt_article_iv_vi_pairing__grand_bargain, theater_ratio, 2017, 0.5).
narrative_ontology:measurement(npt__tr_t2022, npt_article_iv_vi_pairing__grand_bargain, theater_ratio, 2022, 0.54).
narrative_ontology:measurement(npt__tr_t2026, npt_article_iv_vi_pairing__grand_bargain, theater_ratio, 2026, 0.55).

% Extraction over time
narrative_ontology:measurement(npt__be_t1970, npt_article_iv_vi_pairing__grand_bargain, base_extractiveness, 1970, 0.55).
narrative_ontology:measurement(npt__be_t1985, npt_article_iv_vi_pairing__grand_bargain, base_extractiveness, 1985, 0.58).
narrative_ontology:measurement(npt__be_t1995, npt_article_iv_vi_pairing__grand_bargain, base_extractiveness, 1995, 0.61).
narrative_ontology:measurement(npt__be_t2000, npt_article_iv_vi_pairing__grand_bargain, base_extractiveness, 2000, 0.62).
narrative_ontology:measurement(npt__be_t2010, npt_article_iv_vi_pairing__grand_bargain, base_extractiveness, 2010, 0.65).
narrative_ontology:measurement(npt__be_t2017, npt_article_iv_vi_pairing__grand_bargain, base_extractiveness, 2017, 0.68).
narrative_ontology:measurement(npt__be_t2022, npt_article_iv_vi_pairing__grand_bargain, base_extractiveness, 2022, 0.7).
narrative_ontology:measurement(npt__be_t2026, npt_article_iv_vi_pairing__grand_bargain, base_extractiveness, 2026, 0.7).

% Suppression requirement over time
narrative_ontology:measurement(npt__su_t1970, npt_article_iv_vi_pairing__grand_bargain, suppression_requirement, 1970, 0.32).
narrative_ontology:measurement(npt__su_t1985, npt_article_iv_vi_pairing__grand_bargain, suppression_requirement, 1985, 0.38).
narrative_ontology:measurement(npt__su_t1995, npt_article_iv_vi_pairing__grand_bargain, suppression_requirement, 1995, 0.44).
narrative_ontology:measurement(npt__su_t2000, npt_article_iv_vi_pairing__grand_bargain, suppression_requirement, 2000, 0.47).
narrative_ontology:measurement(npt__su_t2010, npt_article_iv_vi_pairing__grand_bargain, suppression_requirement, 2010, 0.51).
narrative_ontology:measurement(npt__su_t2017, npt_article_iv_vi_pairing__grand_bargain, suppression_requirement, 2017, 0.54).
narrative_ontology:measurement(npt__su_t2022, npt_article_iv_vi_pairing__grand_bargain, suppression_requirement, 2022, 0.57).
narrative_ontology:measurement(npt__su_t2026, npt_article_iv_vi_pairing__grand_bargain, suppression_requirement, 2026, 0.58).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(npt_article_iv_vi_pairing__grand_bargain, enforcement_mechanism).
narrative_ontology:affects_constraint(npt_article_iv_vi_pairing__grand_bargain, npt_article_iv_vi_pairing__nonproliferation_primary).
narrative_ontology:affects_constraint(npt_article_iv_vi_pairing__grand_bargain, npt_article_iv_vi_pairing__abolitionist).

% DUAL FORMULATION NOTE:
% The three constraints are readings of the single kernel npt_article_iv_vi_pairing, not separate mechanisms. Epsilon differs by reading because the standing arrangement is assessed by each reading's own lights: this grand-bargain reading measures the reciprocity deficit; the nonproliferation_primary reading measures compliance conditionality with Article III verification central; the abolitionist reading measures the possession structure against humanitarian law. They share the referent but not the assessment. Per the epsilon-invariance principle each reading is its own story with its own metrics, stakeholders, and classification; the edges here record family kinship under the shared kernel, not causal influence between the readings.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

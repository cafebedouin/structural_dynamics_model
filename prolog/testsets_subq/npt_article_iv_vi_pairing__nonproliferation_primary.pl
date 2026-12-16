% ============================================================================
% CONSTRAINT STORY: npt_article_iv_vi_pairing__nonproliferation_primary
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_npt_article_iv_vi_pairing__nonproliferation_primary, []).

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
 *   constraint_id: npt_article_iv_vi_pairing__nonproliferation_primary
 *   human_readable: NPT Article IV/VI pairing under the nonproliferation-primary reading: verified restraint, unenforceable disarmament
 *   domain: international_law/nuclear_governance
 *
 * SUMMARY:
 *   The Non-Proliferation Treaty pairs a peaceful-use entitlement (Article
 *   IV) with a verification obligation (Article III) and a disarmament
 *   commitment (Article VI). This story models one reading of that pairing:
 *   Article IV access is conditional on Article III verification, Article VI
 *   is aspirational and non-justiciable, and the authority of the whole
 *   arrangement derives from the weapon states' security interest in
 *   preventing horizontal proliferation. Under this reading the treaty's
 *   function is a stabilized two-tier order: five states keep arsenals
 *   outside enforcement while every other party bears restraint and
 *   verification indefinitely. The metrics describe how the arrangement
 *   operates as I read it, not as the reading's adherents describe it.
 *
 * KEY AGENTS:
 *   - nuclear_weapon_states: primary beneficiary and agenda-setter (institutional/arbitrage)
 *   - safeguarded_non_weapon_states: primary target (organized/constrained)
 *   - states_under_proliferation_sanctions: target (moderate/trapped)
 *   - iaea_secretariat: verification administrator (institutional/constrained)
 *   - nuclear_suppliers_group: supply-conditions administrator (organized/arbitrage)
 *   - un_security_council: enforcement seat (institutional/constrained)
 *   - non_party_nuclear_armed_states: excluded (powerful/arbitrage)
 *   - disarmament_civil_society: excluded (organized/constrained)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(npt_article_iv_vi_pairing__nonproliferation_primary, 0.62).
domain_priors:suppression_score(npt_article_iv_vi_pairing__nonproliferation_primary, 0.62).
domain_priors:theater_ratio(npt_article_iv_vi_pairing__nonproliferation_primary, 0.58).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(npt_article_iv_vi_pairing__nonproliferation_primary, extractiveness, 0.62).
narrative_ontology:constraint_metric(npt_article_iv_vi_pairing__nonproliferation_primary, suppression_requirement, 0.62).
narrative_ontology:constraint_metric(npt_article_iv_vi_pairing__nonproliferation_primary, theater_ratio, 0.58).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(npt_article_iv_vi_pairing__nonproliferation_primary, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(npt_article_iv_vi_pairing__nonproliferation_primary, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(npt_article_iv_vi_pairing__nonproliferation_primary, tangled_rope).
narrative_ontology:human_readable(npt_article_iv_vi_pairing__nonproliferation_primary, "NPT Article IV/VI pairing under the nonproliferation-primary reading: verified restraint, unenforceable disarmament").
narrative_ontology:topic_domain(npt_article_iv_vi_pairing__nonproliferation_primary, "international_law/nuclear_governance").

domain_priors:requires_active_enforcement(npt_article_iv_vi_pairing__nonproliferation_primary).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(npt_article_iv_vi_pairing__nonproliferation_primary, '14bae567-13db-40a2-92b5-d2fd8c6467cd').
narrative_ontology:cs_kernel_codification('14bae567-13db-40a2-92b5-d2fd8c6467cd', fixed_text).
narrative_ontology:cs_authority_grounding('14bae567-13db-40a2-92b5-d2fd8c6467cd', extraction).
narrative_ontology:cs_interpretation_layer_present('14bae567-13db-40a2-92b5-d2fd8c6467cd').
narrative_ontology:cs_reading_relation('14bae567-13db-40a2-92b5-d2fd8c6467cd', npt_article_iv_vi_pairing__grand_bargain, coexists_with).
narrative_ontology:cs_reading_relation('14bae567-13db-40a2-92b5-d2fd8c6467cd', npt_article_iv_vi_pairing__abolitionist, influences).
narrative_ontology:cs_axiom('14bae567-13db-40a2-92b5-d2fd8c6467cd', foundational, article_vi_political_not_legal_obligation).
narrative_ontology:cs_axiom_status(article_vi_political_not_legal_obligation, holdable).
narrative_ontology:cs_axiom_grounding('14bae567-13db-40a2-92b5-d2fd8c6467cd', article_vi_political_not_legal_obligation, conventional).
narrative_ontology:cs_axiom('14bae567-13db-40a2-92b5-d2fd8c6467cd', foundational, peaceful_use_access_conditioned_on_verification).
narrative_ontology:cs_axiom_status(peaceful_use_access_conditioned_on_verification, holdable).
narrative_ontology:cs_axiom_grounding('14bae567-13db-40a2-92b5-d2fd8c6467cd', peaceful_use_access_conditioned_on_verification, instrumental).
narrative_ontology:cs_reference_frame('14bae567-13db-40a2-92b5-d2fd8c6467cd', safeguards_conditioned_access_and_political_disarmament).
narrative_ontology:cs_drift_state('14bae567-13db-40a2-92b5-d2fd8c6467cd', post_tpnw_entry_into_force, gap(repudiation_pressure, substantial, false)).
narrative_ontology:cs_created_at('14bae567-13db-40a2-92b5-d2fd8c6467cd', '').
narrative_ontology:cs_kernel_id(npt_article_iv_vi_pairing__nonproliferation_primary, npt_article_iv_vi_pairing).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(npt_article_iv_vi_pairing__nonproliferation_primary, nuclear_weapon_states).
narrative_ontology:constraint_victim(npt_article_iv_vi_pairing__nonproliferation_primary, safeguarded_non_weapon_states).
narrative_ontology:constraint_victim(npt_article_iv_vi_pairing__nonproliferation_primary, states_under_proliferation_sanctions).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hold the five treaty-recognized arsenals (and three seats on the Security Council among them), administer the nuclear order by writing supply rules, staffing the IAEA Board and invoking their own security needs as the reason disarmament is gradual. They keep their weapons outside any mechanism that can compel them, enjoy the strategic value and status of the deterrent, and share in the collective nonproliferation benefit. They give up nothing they cannot reinterpret, though they carry the risk of a nuclear exchange and the cost of maintaining their arsenals.
narrative_ontology:constraint_stakeholder(npt_article_iv_vi_pairing__nonproliferation_primary, nuclear_weapon_states, agenda_setter,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(npt_article_iv_vi_pairing__nonproliferation_primary, nuclear_weapon_states, beneficiary).

% Accept comprehensive IAEA safeguards, additional protocols and inspections; forgo nuclear weapons; and remain under restraint indefinitely while the weapon states' arsenals stay outside enforcement. They receive a genuine security benefit from a world with few nuclear-armed states, civilian nuclear technology and materials when suppliers agree, and a seat in the review process. Exit looks like Article X withdrawal (costly and rare), latency hedging, or joining the TPNW. Many are non-aligned states that invoke Article IV's 'inalienable right' and Article VI's obligation and are told the timeline is not enforceable.
narrative_ontology:constraint_stakeholder(npt_article_iv_vi_pairing__nonproliferation_primary, safeguarded_non_weapon_states, payer,
    organized, generational, constrained, global).

% Verifies state declarations, inspects facilities and reports non-compliance to the Board of Governors, which is what makes peaceful-use access conditionable in practice. Its budget, staff and Board composition are set by member states, including the weapon states; it can find non-compliance but cannot impose consequences. It serves the members' instructions, while drawing some independent authority from its technical record.
narrative_ontology:constraint_stakeholder(npt_article_iv_vi_pairing__nonproliferation_primary, iaea_secretariat, agenda_setter,
    institutional, generational, constrained, global).

% Forty-eight supplier governments coordinate export controls so nuclear equipment and material flow only to recipients with safeguards in force, and in practice only with an additional protocol and good standing. The group converts Article III verification into the practical condition on Article IV access. Its members are mostly industrialized states with their own commercial and strategic interests; India's 2008 waiver shows that the conditions can be bent by political decision, and individual suppliers can defect.
narrative_ontology:constraint_stakeholder(npt_article_iv_vi_pairing__nonproliferation_primary, nuclear_suppliers_group, agenda_setter,
    organized, generational, arbitrage, global).

% Are the demonstration cases: Iran's enrichment program and North Korea's withdrawal and weapons program meet IAEA findings, Security Council resolutions, financial and trade sanctions, and for North Korea an effective exit at the price of isolation. They argue the regime is a tool of the weapon states and that their own security concerns are dismissed. Iran's exit is bounded by sanctions; North Korea's was taken and paid for.
narrative_ontology:constraint_stakeholder(npt_article_iv_vi_pairing__nonproliferation_primary, states_under_proliferation_sanctions, payer,
    moderate, biographical, trapped, global).

% Stay outside the treaty and keep arsenals. India, Pakistan and Israel are excluded from its privileges and obligations: Israel is a silent case, India received an NSG waiver in 2008 while Pakistan remains restricted. They would say the treaty's asymmetry is only explicit for those who joined, and they can opt into selected benefits without accepting the restraints. Their exclusion is what makes the treaty's roster technically five weapon states but actually nine armed ones.
narrative_ontology:constraint_stakeholder(npt_article_iv_vi_pairing__nonproliferation_primary, non_party_nuclear_armed_states, excluded,
    powerful, generational, arbitrage, global).

% Press for disarmament using Article VI's text, humanitarian law and the testimony of survivors (ICAN, hibakusha associations, advocacy organizations). They are excluded from the enforcement seats and, in practice, from the negotiating table; the TPNW (2017, in force 2021) is their institutional output. Their leverage is moral and rhetorical, and the states with weapons do not attend their meetings.
narrative_ontology:constraint_stakeholder(npt_article_iv_vi_pairing__nonproliferation_primary, disarmament_civil_society, excluded,
    organized, generational, constrained, global).

% Receives non-compliance findings and can impose sanctions, authorize interdiction or use force. It is dominated by the weapon states, so its enforcement arm is structurally unavailable against its own principals, and its posture toward Iran and North Korea differs sharply from its posture toward the armed states. It also issues the political security assurances that non-weapon states cite.
narrative_ontology:constraint_stakeholder(npt_article_iv_vi_pairing__nonproliferation_primary, un_security_council, agenda_setter,
    institutional, generational, constrained, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(npt_article_iv_vi_pairing__nonproliferation_primary, nuclear_weapon_states).
narrative_ontology:fixing_cost_class(npt_article_iv_vi_pairing__nonproliferation_primary, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides one multilateral framework in which states verify each other's nuclear programs against a single standard (IAEA safeguards), commit not to acquire nuclear weapons, exchange peaceful nuclear technology and materials under agreed conditions, and maintain a standing diplomatic venue for the disarmament commitment.
% TRANSFER_FUNCTION: Moves restraint, verification costs and forgone latency from non-weapon states toward the collective good of a world with few nuclear-armed states, while the strategic and political benefit of arsenal retention stays with the five weapon states. Supply conditions move nuclear technology, fuel and equipment from supplier states to recipients that accept safeguards, and the review process moves disarmament language from non-weapon states into documents that weapon states decline to make binding.
% ABSENT_VOICES: Armed non-parties (India, Pakistan, Israel) sit outside the treaty's conversation and would claim equal treatment. The disarmament constituency (TPNW states parties, ICAN, hibakusha associations) has no enforcement seat and would argue that Article VI is a binding obligation and that Article IV's 'inalienable right' cannot be conditioned indefinitely. Populations of non-weapon states that bear the risk of weapons use also have no seat where deterrent decisions are made.
% DISAPPEARANCE_RATIONALE: If the treaty and its supply arrangements vanished overnight, IAEA verification authority, NSG export conditions and Security Council proliferation enforcement would lose their legal anchor. Several latency states (Japan, South Korea, Iran, Saudi Arabia, Turkey, Brazil) would face uncovered incentives to reconsider their status, and the line between nuclear haves and have-nots would have to be renegotiated from scratch.
% FOUNDING_PROBLEM: In the late 1960s five states had nuclear weapons and many more had the industrial capacity to build them; the problem was to stop further spread of nuclear weapons while keeping civilian nuclear energy available, and to channel superpower competition into a disarmament commitment.
% FOUNDING_PROBLEM_CORROBORATION: Weapon states attest that the nonproliferation problem is still live (Iran, North Korea, hedging) and treat disarmament as one priority among several. Non-weapon states, the Non-Aligned Movement, TPNW parties and civil-society analysts attest that the disarmament half is unaddressed and that the arrangement now perpetuates a two-tier order. Independent scholarship splits along the same lines (deterrence-stability versus discrimination accounts). No outside source settles it because the record supports both readings.
narrative_ontology:disappearance_verdict(npt_article_iv_vi_pairing__nonproliferation_primary, world_rearranges).
narrative_ontology:founding_problem_status(npt_article_iv_vi_pairing__nonproliferation_primary, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(npt_article_iv_vi_pairing__nonproliferation_primary, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(npt_article_iv_vi_pairing__nonproliferation_primary, 'none', 1).
narrative_ontology:epsilon_provenance(npt_article_iv_vi_pairing__nonproliferation_primary, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(npt_article_iv_vi_pairing__nonproliferation_primary_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(npt_article_iv_vi_pairing__nonproliferation_primary, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(npt_article_iv_vi_pairing__nonproliferation_primary_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness 0.62: restraint, verification and supply denial fall on non-weapon states while the weapon states' arsenals are excluded from enforcement, balanced against a real collective security benefit. Suppression 0.62: enforcement runs through IAEA findings, Security Council sanctions, supplier controls and the demonstrated costs of program pursuit (Osirak 1981, Iraq 2003, Iran, North Korea); suppression is a raw structural property and the engine does not scale it by scope. Theater 0.58: the Article VI performance (review-conference language, CTBT signature without entry into force, step-by-step commitments) is largely ceremonial, as is the 'inalienable right' rhetoric that supplier policy contradicts. Accessibility collapse 0.55: exit is formally available under Article X and materially costly, and alternatives (TPNW, latency hedging, withdrawal) remain partly open. Resistance 0.60: non-aligned states, TPNW parties and civil society actively contest the reading. All three series share one time grid (interval 0-55, i.e. 1970-2025) so every metric is authored at every point.
 *
 * PERSPECTIVAL GAP:
 *   From the weapon states' seat the arrangement is coordination they provide: the nonproliferation benefit is real, verification is a service, and disarmament is an aspiration conditioned on strategic stability. From the restrained non-weapon states' seat the same structure is one-sided: obligations are verified, disarmament is unenforceable, and the 'inalienable right' is revocable by supplier decision. The IAEA seat sees technical compliance but cannot impose consequences; the sanctioned seat sees enforcement concentrated on the weak. The engine computes per-seat types from this structural data and the divergence is the measurement.
 *
 * DIRECTIONALITY LOGIC:
 *   nuclear_weapon_states collect the strategic and political benefit and write the rules, so they sit near the beneficiary end. safeguarded_non_weapon_states and states_under_proliferation_sanctions bear restraint, verification and denial, so they sit near the target end, the sanctioned states nearer still because their exit is bounded by sanctions. The IAEA is an administrator with constrained exit and partial dependence on the states it verifies. disarmament_civil_society and non_party_nuclear_armed_states are excluded rather than targeted: they are outside the decision surface, though the non-parties convert exclusion into leverage. The receipt of the arrangement's differential gain is the weapon states' seat: the public good is diffuse, but only they convert others' restraint into their own freedom from enforcement.
 *
 * MANDATROPHY ANALYSIS:
 *   The arrangement's founding mandate has two components with different fates. The nonproliferation mandate remains functionally live: safeguards are real, inspections occur, and the norm holds for most states. The disarmament mandate has atrophied into ritual language while its machinery (the review process) persists. That is the pattern of a maintained institution whose justifying function has lapsed rather than a functioning bargain. Classifying the arrangement as a hybrid (genuine coordination plus asymmetric extraction) is what prevents reading it as pure extraction, which would ignore the real public good, or as pure coordination, which would ignore the asymmetry. The reading under test resolves the ambiguity by declaring the disarmament half non-justiciable; the metrics record what that resolution costs.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Which structural element of the Article IV/VI pairing does this reading resolve, and how would a sibling reading resolve it differently?',
    'Comparative analysis of the three readings of kernel npt_article_iv_vi_pairing against negotiating history and state practice; this reading locates the disagreement in whether Article VI creates legal obligations that condition Article IV access.',
    'Under the grand bargain reading the same text yields a materially different beneficiary/victim structure and lower effective extraction for non-weapon states; under the abolitionist reading the weapon states'' exemption is itself a treaty breach and the extraction is higher still.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'This reading''s position in the NPT Article IV/VI kernel and what a sibling reading would change.').

omega_variable(
    article_vi_justiciability,
    'Does Article VI create an enforceable legal obligation, or is it aspirational and non-justiciable as this reading holds?',
    'The ICJ''s 1996 advisory opinion found an obligation to pursue good-faith negotiations; the 2016 Marshall Islands cases were dismissed on jurisdiction, and no national court has enforced Article VI. A contentious ICJ case with standing, or an authoritative treaty-body finding, would resolve it.',
    'If justiciable, non-justiciability is a policy choice rather than a structural feature and the arrangement''s asymmetry is a constructable property of enforcement; if not justiciable, the two-tier order is a stable property of the treaty as written.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(article_vi_justiciability, conceptual, 'Whether Article VI is legally enforceable.').

omega_variable(
    article_iv_conditionality_textual_basis,
    'Does Article IV''s text (''in conformity with Articles I and II'') authorize conditioning peaceful-use access on Article III safeguards and on supplier policies beyond the treaty?',
    'Treaty interpretation under VCLT Articles 31-32, travaux preparatoires, and the record of supplier decisions (including the 2008 India waiver) showing how conditionality is applied politically.',
    'If the text does not authorize it, the conditional-access structure is institutional extraction layered on a coordination treaty; if it does, conditionality is part of the treaty''s own design.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(article_iv_conditionality_textual_basis, conceptual, 'Whether Article IV conditionality rests on the text or on supplier-state practice.').

omega_variable(
    benefit_asymmetry_persistence,
    'How much of the arrangement''s persistence is explained by the collective security benefit versus the weapon states'' differential advantage?',
    'Counterfactual analysis of proliferation rates with and without the regime, plus data on whether non-weapon states respond to verification burdens or to security guarantees.',
    'If persistence is mostly public good the constraint is closer to genuine coordination; if mostly differential advantage it is closer to pure extraction.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(benefit_asymmetry_persistence, preference, 'Decomposition of persistence into public good and asymmetric benefit.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(npt_article_iv_vi_pairing__nonproliferation_primary, 0, 55).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(npt__tr_t0, npt_article_iv_vi_pairing__nonproliferation_primary, theater_ratio, 0, 0.28).
narrative_ontology:measurement_basis(npt__tr_t0, observed).
narrative_ontology:measurement(npt__tr_t10, npt_article_iv_vi_pairing__nonproliferation_primary, theater_ratio, 10, 0.33).
narrative_ontology:measurement_basis(npt__tr_t10, observed).
narrative_ontology:measurement(npt__tr_t20, npt_article_iv_vi_pairing__nonproliferation_primary, theater_ratio, 20, 0.38).
narrative_ontology:measurement_basis(npt__tr_t20, observed).
narrative_ontology:measurement(npt__tr_t30, npt_article_iv_vi_pairing__nonproliferation_primary, theater_ratio, 30, 0.44).
narrative_ontology:measurement_basis(npt__tr_t30, observed).
narrative_ontology:measurement(npt__tr_t40, npt_article_iv_vi_pairing__nonproliferation_primary, theater_ratio, 40, 0.5).
narrative_ontology:measurement_basis(npt__tr_t40, observed).
narrative_ontology:measurement(npt__tr_t55, npt_article_iv_vi_pairing__nonproliferation_primary, theater_ratio, 55, 0.58).
narrative_ontology:measurement_basis(npt__tr_t55, observed).

% Extraction over time
narrative_ontology:measurement(npt__be_t0, npt_article_iv_vi_pairing__nonproliferation_primary, base_extractiveness, 0, 0.45).
narrative_ontology:measurement_basis(npt__be_t0, observed).
narrative_ontology:measurement(npt__be_t10, npt_article_iv_vi_pairing__nonproliferation_primary, base_extractiveness, 10, 0.47).
narrative_ontology:measurement_basis(npt__be_t10, observed).
narrative_ontology:measurement(npt__be_t20, npt_article_iv_vi_pairing__nonproliferation_primary, base_extractiveness, 20, 0.5).
narrative_ontology:measurement_basis(npt__be_t20, observed).
narrative_ontology:measurement(npt__be_t30, npt_article_iv_vi_pairing__nonproliferation_primary, base_extractiveness, 30, 0.52).
narrative_ontology:measurement_basis(npt__be_t30, observed).
narrative_ontology:measurement(npt__be_t40, npt_article_iv_vi_pairing__nonproliferation_primary, base_extractiveness, 40, 0.56).
narrative_ontology:measurement_basis(npt__be_t40, observed).
narrative_ontology:measurement(npt__be_t55, npt_article_iv_vi_pairing__nonproliferation_primary, base_extractiveness, 55, 0.62).
narrative_ontology:measurement_basis(npt__be_t55, observed).

% Suppression requirement over time
narrative_ontology:measurement(npt__su_t0, npt_article_iv_vi_pairing__nonproliferation_primary, suppression_requirement, 0, 0.25).
narrative_ontology:measurement_basis(npt__su_t0, observed).
narrative_ontology:measurement(npt__su_t10, npt_article_iv_vi_pairing__nonproliferation_primary, suppression_requirement, 10, 0.32).
narrative_ontology:measurement_basis(npt__su_t10, observed).
narrative_ontology:measurement(npt__su_t20, npt_article_iv_vi_pairing__nonproliferation_primary, suppression_requirement, 20, 0.42).
narrative_ontology:measurement_basis(npt__su_t20, observed).
narrative_ontology:measurement(npt__su_t30, npt_article_iv_vi_pairing__nonproliferation_primary, suppression_requirement, 30, 0.52).
narrative_ontology:measurement_basis(npt__su_t30, observed).
narrative_ontology:measurement(npt__su_t40, npt_article_iv_vi_pairing__nonproliferation_primary, suppression_requirement, 40, 0.58).
narrative_ontology:measurement_basis(npt__su_t40, observed).
narrative_ontology:measurement(npt__su_t55, npt_article_iv_vi_pairing__nonproliferation_primary, suppression_requirement, 55, 0.62).
narrative_ontology:measurement_basis(npt__su_t55, observed).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(npt_article_iv_vi_pairing__nonproliferation_primary, enforcement_mechanism).
narrative_ontology:affects_constraint(npt_article_iv_vi_pairing__nonproliferation_primary, npt_article_iv_vi_pairing__grand_bargain).
narrative_ontology:affects_constraint(npt_article_iv_vi_pairing__nonproliferation_primary, npt_article_iv_vi_pairing__abolitionist).

% DUAL FORMULATION NOTE:
% The NPT Article IV/VI pairing decomposes into three readings of one kernel: nonproliferation_primary (this story), grand_bargain and abolitionist. They share a kernel and a referent (the standing arrangement), and differ in epsilon because each locates the treaty's obligations differently. This reading treats the pairing as conditional access plus non-justiciable disarmament; the siblings treat it as reciprocal obligation and as a disarmament mandate respectively.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

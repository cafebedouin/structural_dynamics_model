% ============================================================================
% CONSTRAINT STORY: total_war_possibility_space__nuclear_taboo_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_total_war_possibility_space__nuclear_taboo_reading, []).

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
 *   constraint_id: total_war_possibility_space__nuclear_taboo_reading
 *   human_readable: Constructed Nuclear Taboo: Normative Foreclosure of Total War
 *   domain: political/international_relations
 *
 * SUMMARY:
 *   On 6 and 9 August 1945 nuclear weapons were used in war. Every year since
 *   has been read by different schools as evidence for different constraints:
 *   that mutual vulnerability made use irrational (deterrence), that the
 *   weapons contracted what strategists could think (space contraction), or
 *   that use became morally impossible rather than merely costly (the taboo).
 *   This story instantiates the third reading only. It treats the post-1945
 *   non-use record as a constructed normative arrangement maintained by
 *   states, scientists, civil-society campaigns, and survivor testimony, and
 *   enforced through treaty and verification machinery, declaratory policies,
 *   security guarantees, and the diplomatic costs of crossing the line. The
 *   reading does not deny material deterrence; it claims the normative
 *   prohibition does independent work and has its own maintenance structure.
 *   Its distinctive structural predictions: the taboo weakens if norm
 *   entrepreneurs exit, and non-nuclear states face a different constraint
 *   structure than the states that administer the norm. The claimed type is
 *   tangled_rope - a genuine coordination function (mutual assurance of
 *   non-use) fused with an asymmetric enforcement structure that locks
 *   non-nuclear states out of the option the permanent five retain - and the
 *   metrics are authored independently of that claim.
 *
 * KEY AGENTS:
 *   - nuclear_weapon_states: primary beneficiary and agenda-setter (institutional/arbitrage) - hold the weapons and administer the prohibition's enforcement regime
 *   - extended_deterrence_clients: secondary beneficiary and target (organized/constrained) - under the umbrella and inside the target set
 *   - non_aligned_npt_parties: target of the regime (organized/constrained) - renounce the option, receive no equivalent guarantee
 *   - civilian_populations_in_deterrence_shadow: target (powerless/trapped) - the people an exchange would kill
 *   - proliferation_target_states: target and excluded (moderate/constrained) - sanctioned or struck for seeking what the permanent five hold
 *   - norm_entrepreneurs_disarmament_coalition: agenda-setter and payer (organized/mobile) - produce the norm's moral content without administrative authority
 *   - hibakusha_survivors_communities: excluded (powerless/trapped) - moral witnesses without a seat
 *   - iaea_safeguards_apparatus: administrator (institutional/constrained) - verifies compliance and depends on the prohibition's legitimacy
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(total_war_possibility_space__nuclear_taboo_reading, 0.48).
domain_priors:suppression_score(total_war_possibility_space__nuclear_taboo_reading, 0.62).
domain_priors:theater_ratio(total_war_possibility_space__nuclear_taboo_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(total_war_possibility_space__nuclear_taboo_reading, extractiveness, 0.48).
narrative_ontology:constraint_metric(total_war_possibility_space__nuclear_taboo_reading, suppression_requirement, 0.62).
narrative_ontology:constraint_metric(total_war_possibility_space__nuclear_taboo_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(total_war_possibility_space__nuclear_taboo_reading, accessibility_collapse, 0.58).
narrative_ontology:constraint_metric(total_war_possibility_space__nuclear_taboo_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(total_war_possibility_space__nuclear_taboo_reading, tangled_rope).
narrative_ontology:human_readable(total_war_possibility_space__nuclear_taboo_reading, "Constructed Nuclear Taboo: Normative Foreclosure of Total War").
narrative_ontology:topic_domain(total_war_possibility_space__nuclear_taboo_reading, "political/international_relations").

domain_priors:requires_active_enforcement(total_war_possibility_space__nuclear_taboo_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(total_war_possibility_space__nuclear_taboo_reading, '7481fef0-4a45-4a85-b95b-3705d0f4f33f').
narrative_ontology:cs_kernel_codification('7481fef0-4a45-4a85-b95b-3705d0f4f33f', distributed).
narrative_ontology:cs_authority_grounding('7481fef0-4a45-4a85-b95b-3705d0f4f33f', practice).
narrative_ontology:cs_interpretation_layer_present('7481fef0-4a45-4a85-b95b-3705d0f4f33f').
narrative_ontology:cs_reading_relation('7481fef0-4a45-4a85-b95b-3705d0f4f33f', total_war_possibility_space__deterrence_equilibrium_reading, coexists_with).
narrative_ontology:cs_reading_relation('7481fef0-4a45-4a85-b95b-3705d0f4f33f', total_war_possibility_space__space_contraction_reading, influences).
narrative_ontology:cs_axiom('7481fef0-4a45-4a85-b95b-3705d0f4f33f', foundational, nonuse_rests_on_moral_prohibition_not_expected_cost).
narrative_ontology:cs_axiom_status(nonuse_rests_on_moral_prohibition_not_expected_cost, holdable).
narrative_ontology:cs_axiom_grounding('7481fef0-4a45-4a85-b95b-3705d0f4f33f', nonuse_rests_on_moral_prohibition_not_expected_cost, deontological).
narrative_ontology:cs_axiom('7481fef0-4a45-4a85-b95b-3705d0f4f33f', secondary, taboo_strength_depends_on_norm_entrepreneur_maintenance).
narrative_ontology:cs_axiom_status(taboo_strength_depends_on_norm_entrepreneur_maintenance, holdable).
narrative_ontology:cs_axiom_grounding('7481fef0-4a45-4a85-b95b-3705d0f4f33f', taboo_strength_depends_on_norm_entrepreneur_maintenance, empirically_contingent).
narrative_ontology:cs_reference_frame('7481fef0-4a45-4a85-b95b-3705d0f4f33f', normatively_foreclosed_use).
narrative_ontology:cs_drift_state('7481fef0-4a45-4a85-b95b-3705d0f4f33f', contemporary_nuclear_modernization_era, gap(authority_erosion, substantial, false)).
narrative_ontology:cs_created_at('7481fef0-4a45-4a85-b95b-3705d0f4f33f', '').
narrative_ontology:cs_kernel_id(total_war_possibility_space__nuclear_taboo_reading, total_war_possibility_space).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(total_war_possibility_space__nuclear_taboo_reading, nuclear_weapon_states).
narrative_ontology:constraint_beneficiary(total_war_possibility_space__nuclear_taboo_reading, extended_deterrence_clients).
narrative_ontology:constraint_victim(total_war_possibility_space__nuclear_taboo_reading, non_aligned_npt_parties).
narrative_ontology:constraint_victim(total_war_possibility_space__nuclear_taboo_reading, civilian_populations_in_deterrence_shadow).
narrative_ontology:constraint_victim(total_war_possibility_space__nuclear_taboo_reading, proliferation_target_states).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(total_war_possibility_space__nuclear_taboo_reading, extended_deterrence_clients).
narrative_ontology:constraint_victim(total_war_possibility_space__nuclear_taboo_reading, norm_entrepreneurs_disarmament_coalition).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hold the arsenals and sit astride the regime that administers the prohibition: they write declaratory policy, shape the verification body's mandate, hold permanent Security Council seats, and extend guarantees to allies. The prohibition constrains their use of the weapons, but it also makes the arsenals politically potent without firing them. Exit is cheap for them because they set the rules; they can reinterpret, modernize, or withdraw from instruments at low cost.
narrative_ontology:constraint_stakeholder(total_war_possibility_space__nuclear_taboo_reading, nuclear_weapon_states, agenda_setter,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(total_war_possibility_space__nuclear_taboo_reading, nuclear_weapon_states, beneficiary).

% Non-nuclear allies under an extended umbrella: they receive a security guarantee and participate in planning arrangements without holding warheads. They also host bases and would be inside a target set in any exchange, so the guarantee is simultaneously their protection and their exposure. Abandoning the umbrella is a real policy option but would transform their security position overnight; staying inside means accepting the weapon states' management of the regime.
narrative_ontology:constraint_stakeholder(total_war_possibility_space__nuclear_taboo_reading, extended_deterrence_clients, beneficiary,
    organized, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(total_war_possibility_space__nuclear_taboo_reading, extended_deterrence_clients, payer).

% Non-nuclear states outside any umbrella: they renounced the option under the NPT, accept safeguards, and receive no equivalent security guarantee. They are the moral majority pushing disarmament commitments and the prohibition treaty; their renunciation is both a normative commitment and an expectation of reciprocity. They bear the discrimination of a regime that inspects them while the arsenals of the permanent members remain outside equivalent treatment.
narrative_ontology:constraint_stakeholder(total_war_possibility_space__nuclear_taboo_reading, non_aligned_npt_parties, payer,
    organized, generational, constrained, global).

% Ordinary people living in and around the states and bases involved in nuclear planning: they would be killed in any exchange whether or not they have any say in it. They benefit from non-use but carry its risk, fund the arsenal through taxation, and have essentially no exit from being inside a target set. Their knowledge of the risk is uneven and their influence over the policy is minimal.
narrative_ontology:constraint_stakeholder(total_war_possibility_space__nuclear_taboo_reading, civilian_populations_in_deterrence_shadow, payer,
    powerless, biographical, trapped, global).

% States that have sought, hedged toward, or acquired nuclear weapons outside the permanent five: they face sanctions, export controls, sabotage, and in some cases military strikes for pursuing what the permanent five possess. Their position is that the regime is a cartel; the regime's position is that they are the reason enforcement exists. Their exit from the regime is possible and has occurred (North Korea), at high cost, and enforcement has been applied unevenly across the cases.
narrative_ontology:constraint_stakeholder(total_war_possibility_space__nuclear_taboo_reading, proliferation_target_states, payer,
    moderate, biographical, constrained, regional).
narrative_ontology:stakeholder_secondary_role(total_war_possibility_space__nuclear_taboo_reading, proliferation_target_states, excluded).

% Scientists' organizations, survivor-led campaigns, humanitarian-law NGOs, and the coalition behind the prohibition treaty: they produce the moral content of the prohibition through testimony, technical reports, and treaty campaigns. They set the normative agenda states must respond to, but they hold no administrative authority and depend on funding, media attention, and access to state processes. They bear the labor and capture little material gain; their exit from the project is easy and would leave the norm's maintenance almost entirely to states.
narrative_ontology:constraint_stakeholder(total_war_possibility_space__nuclear_taboo_reading, norm_entrepreneurs_disarmament_coalition, agenda_setter,
    organized, generational, mobile, global).
narrative_ontology:stakeholder_secondary_role(total_war_possibility_space__nuclear_taboo_reading, norm_entrepreneurs_disarmament_coalition, payer).

% Hiroshima and Nagasaki survivors and their descendants: their testimony is the prohibition's most authoritative moral witness, but they hold no seat in the regimes that manage the weapons, and their material support has been modest relative to what they bear. Their horizon is biographical and shrinking; they cannot exit the identity the bombing gave them.
narrative_ontology:constraint_stakeholder(total_war_possibility_space__nuclear_taboo_reading, hibakusha_survivors_communities, excluded,
    powerless, biographical, trapped, national).

% The verification bureaucracy: it inspects declared facilities, runs safeguards, and refers noncompliance upward. Its authority is borrowed from the prohibition's legitimacy, and its mandate is set by member states, including the weapon states it does not inspect under the same standard. Its budget and powers are renegotiated every year.
narrative_ontology:constraint_stakeholder(total_war_possibility_space__nuclear_taboo_reading, iaea_safeguards_apparatus, agenda_setter,
    institutional, generational, constrained, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(total_war_possibility_space__nuclear_taboo_reading, nuclear_weapon_states).
narrative_ontology:fixing_cost_class(total_war_possibility_space__nuclear_taboo_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Solves a mutual-assurance problem once nuclear weapons exist: it gives armed states a shared expectation that use is off the table, so restraint does not require trusting each other's intentions, and it stabilizes crisis behavior around a common focal point. It also coordinates the political meaning of the weapons - they are useful precisely as unusable symbols - and coordinates expectations about verification and enforcement.
% TRANSFER_FUNCTION: Moves restraint and moral legitimacy from non-nuclear states (who renounce the option and accept safeguards), from publics (who bear the risk and fund the apparatus), and from norm entrepreneurs and survivors (who produce the norm's moral content) toward the nuclear-weapon states, whose arsenals acquire political value precisely because use is taboo. It also moves enforcement costs onto the states that are the object of sanctions and inspections.
% ABSENT_VOICES: The populations a nuclear exchange would annihilate have no seat in the councils that plan for it; hibakusha testify but do not decide. Non-nuclear parties have a voice in the review process but no veto over modernization. States outside the treaty (India, Pakistan, Israel, North Korea) are absent from the enforcement council while standing outside the instrument. The states that negotiated the prohibition treaty are excluded from the operative regime the weapon states maintain.
% DISAPPEARANCE_RATIONALE: If the normative prohibition vanished overnight, the declaratory architecture (no-first-use pledges, treaty legitimacy, verification authority, security guarantees) would lose its anchor and use would be governed by capability and deterrence alone. The arrangements organized around it - safeguards, umbrellas, disarmament campaigns, survivor testimony as authoritative witness - would re-form around raw balances; some seats would be dramatically worse off while the strategic position of the weapon states would immediately improve.
% FOUNDING_PROBLEM: How to prevent the repetition of Hiroshima and Nagasaki and the escalation of total war once nuclear weapons existed, in a world with no central authority capable of enforcing restraint.
% FOUNDING_PROBLEM_CORROBORATION: Outside the benefiting parties: the verification body's record, treaty review documentation, hibakusha testimony, the humanitarian campaign that negotiated the prohibition treaty, and independent archival scholarship on US decision-making attest both the founding problem and its persistence. The nuclear-weapon states attest it as well in their public justification of deterrence, but they dispute the disarmament reading of what remains to be done, while disarmament actors dispute their claim that the problem is solved. No single authority adjudicates.
narrative_ontology:disappearance_verdict(total_war_possibility_space__nuclear_taboo_reading, world_rearranges).
narrative_ontology:founding_problem_status(total_war_possibility_space__nuclear_taboo_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(total_war_possibility_space__nuclear_taboo_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(total_war_possibility_space__nuclear_taboo_reading, 'none', 1).
narrative_ontology:epsilon_provenance(total_war_possibility_space__nuclear_taboo_reading, 0.48, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(total_war_possibility_space__nuclear_taboo_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(total_war_possibility_space__nuclear_taboo_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(total_war_possibility_space__nuclear_taboo_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.48 and rises across the interval because the regime's machinery accreted (treaty codification, safeguards, Security Council enforcement, modernization), not because the moral prohibition itself became more extractive. Suppression is authored at 0.62: the enforcement arm actively targets proliferation and part of the non-nuclear renunciation is imposed rather than chosen. Theater is 0.42: the declaratory and review-conference layer is substantially performative while modernization continues, but the prohibition is not merely theater. Accessibility collapse is 0.58 because the option is normatively narrowed while materially intact - warheads exist and plans are maintained, which is exactly the reading's claim that foreclosure is normative rather than material. Resistance is 0.55 from revisionist states, non-nuclear parties pushing disarmament, and domestic publics. Measurements share one decade-scale grid from T=0 (1945) to T=80 (2025) so no metric is sampled on a different grid than the others.
 *
 * PERSPECTIVAL GAP:
 *   The permanent-five seat sees the prohibition as responsible stewardship: they hold weapons for deterrence and describe themselves as strengthening the norm. The non-aligned treaty seat sees the same structure as a discriminatory regime in which renunciation is demanded of them while modernization proceeds among the permanent members. The proliferation-target seat sees a cartel: sanctions and strikes for seeking what the permanent five possess. The survivor seat sees the norm honored in rhetoric and underfunded in practice. The engine computes per-seat classification from power and exit options; these divergences are structural, not merely rhetorical.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: nuclear-weapon states (administrators with arbitrage exit, so directionality sits near the beneficiary end) and extended-deterrence clients (organized, constrained, so their directionality sits nearer the middle because the umbrella is also their exposure). Victims: non-aligned treaty parties (organized, constrained, high directionality), civilian populations in the deterrence shadow (powerless, trapped, near the full-target end), and proliferation-target states (moderate, constrained, high directionality). The verification apparatus and norm entrepreneurs are administrators rather than beneficiaries: their standing derives from the prohibition's legitimacy, not from extraction.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification problem is to avoid two errors: reading the taboo as pure coordination (rope) because non-use is genuinely valuable for everyone, and reading it as pure extraction (snare) because the treaty regime is discriminatory. The structure shows both: mutual assurance is real - a world without any prohibition is worse for every seat, including the victims - and the enforcement is asymmetric, since the permanent five retain what others are denied. Tangled rope records that fusion. If the founding problem were dead, the arrangement would persist on inertia and the piton refinement would become available; here the founding problem is contested (the weapon states claim deterrence solved it, disarmament actors claim it is unsolved), so the refinement is not triggered. The scaffold question is also live but not satisfied: an Article VI-style sunset is written into the treaty yet has never operated as a sunset in practice.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    deterrence_taboo_separability,
    'Is the post-1945 non-use record explained by the normative taboo or by material deterrence (the sibling reading), and can the two be separated observationally?',
    'Archival and counterfactual analysis of near-use episodes (Cuban Missile Crisis, Able Archer, South Asian crises) where material deterrence and normative restraint predict different behavior, plus comparative cases where one factor is held fixed.',
    'If deterrence alone explains non-use, this reading''s beneficiary structure and extractiveness shift toward the deterrence_equilibrium_reading''s values; if the taboo predicts behavior deterrence does not, its independence claim is supported.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(deterrence_taboo_separability, empirical, 'Whether the taboo does independent causal work beyond material deterrence.').

omega_variable(
    taboo_erosion_after_witness_generation,
    'Does the taboo weaken as the generation with direct memory of Hiroshima, Nagasaki, and Cold War crises exits decision positions?',
    'Longitudinal elite surveys and archival comparison of decision-maker belief structures across generations; observation of whether norm entrepreneurs'' exit is followed by declaratory weakening.',
    'If the taboo erodes with witness exit, the reading''s claim that the norm is agent-maintained is confirmed and suppression and theater values should be revised upward; if it remains stable, the norm has outgrown its carriers.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(taboo_erosion_after_witness_generation, empirical, 'Generational dependence of the taboo''s strength.').

omega_variable(
    kernel_reading_individuation,
    'This constraint is one reading (nuclear_taboo_reading) of the kernel total_war_possibility_space; sibling readings locate the prohibition in mutual vulnerability or in strategic unthinkability. What structural element do the readings actually disagree on, and are they distinct constraints or one constraint with an observer parameter?',
    'Compare each reading''s extractiveness over the same referent (the standing arrangement) and check whether the difference lies in beneficiary structure, suppression level, or the normative versus consequentialist character of the prohibition.',
    'If the readings differ only in how the same structure is described, they are one constraint with an observer axis; if beneficiary and victim structures differ, they are separate constraints and belong linked in network.affects_constraints.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_individuation, conceptual, 'Committer-axis: what the three readings of the kernel disagree about.').

omega_variable(
    nuclear_haves_beneficiary_or_bound,
    'Do the nuclear-weapon states benefit from the taboo (their arsenals become politically usable while use remains morally costly for everyone) or are they bound by it (they cannot use the weapons they built)?',
    'Compare declaratory and procurement behavior: if modernization and counterforce planning expand while use remains taboo, the taboo is serving their strategic position; if they consistently forgo militarily favorable uses, it binds them.',
    'If net beneficiaries, the tangled-rope claim strengthens; if net bound, directionality for institutional seats shifts toward target and the claimed type moves toward rope.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(nuclear_haves_beneficiary_or_bound, conceptual, 'Whether the permanent five are the taboo''s beneficiaries or its captives.').

omega_variable(
    nonproliferation_discrimination,
    'Is the taboo one universal norm or a differentiated norm applied differently to nuclear haves and have-nots (the nuclear-apartheid critique)?',
    'Compare enforcement against suspected proliferators (Iraq, Libya, Iran, North Korea) with tolerance of Israel, India, and Pakistan; examine whether safeguards obligations are symmetrical across seats.',
    'If differentiated, suppression is higher than the norm''s own strength suggests and extraction concentrates on the non-nuclear seats; if symmetrical, the rope reading strengthens.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(nonproliferation_discrimination, empirical, 'Universality versus differentiation of the taboo''s enforcement.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(total_war_possibility_space__nuclear_taboo_reading, 0, 80).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(tota_tr_t0, total_war_possibility_space__nuclear_taboo_reading, theater_ratio, 0, 0.08).
narrative_ontology:measurement(tota_tr_t10, total_war_possibility_space__nuclear_taboo_reading, theater_ratio, 10, 0.15).
narrative_ontology:measurement(tota_tr_t20, total_war_possibility_space__nuclear_taboo_reading, theater_ratio, 20, 0.22).
narrative_ontology:measurement(tota_tr_t35, total_war_possibility_space__nuclear_taboo_reading, theater_ratio, 35, 0.3).
narrative_ontology:measurement(tota_tr_t50, total_war_possibility_space__nuclear_taboo_reading, theater_ratio, 50, 0.34).
narrative_ontology:measurement(tota_tr_t65, total_war_possibility_space__nuclear_taboo_reading, theater_ratio, 65, 0.38).
narrative_ontology:measurement(tota_tr_t80, total_war_possibility_space__nuclear_taboo_reading, theater_ratio, 80, 0.42).

% Extraction over time
narrative_ontology:measurement(tota_be_t0, total_war_possibility_space__nuclear_taboo_reading, base_extractiveness, 0, 0.1).
narrative_ontology:measurement(tota_be_t10, total_war_possibility_space__nuclear_taboo_reading, base_extractiveness, 10, 0.18).
narrative_ontology:measurement(tota_be_t20, total_war_possibility_space__nuclear_taboo_reading, base_extractiveness, 20, 0.26).
narrative_ontology:measurement(tota_be_t35, total_war_possibility_space__nuclear_taboo_reading, base_extractiveness, 35, 0.38).
narrative_ontology:measurement(tota_be_t50, total_war_possibility_space__nuclear_taboo_reading, base_extractiveness, 50, 0.44).
narrative_ontology:measurement(tota_be_t65, total_war_possibility_space__nuclear_taboo_reading, base_extractiveness, 65, 0.47).
narrative_ontology:measurement(tota_be_t80, total_war_possibility_space__nuclear_taboo_reading, base_extractiveness, 80, 0.48).

% Suppression requirement over time
narrative_ontology:measurement(tota_su_t0, total_war_possibility_space__nuclear_taboo_reading, suppression_requirement, 0, 0.1).
narrative_ontology:measurement(tota_su_t10, total_war_possibility_space__nuclear_taboo_reading, suppression_requirement, 10, 0.2).
narrative_ontology:measurement(tota_su_t20, total_war_possibility_space__nuclear_taboo_reading, suppression_requirement, 20, 0.34).
narrative_ontology:measurement(tota_su_t35, total_war_possibility_space__nuclear_taboo_reading, suppression_requirement, 35, 0.46).
narrative_ontology:measurement(tota_su_t50, total_war_possibility_space__nuclear_taboo_reading, suppression_requirement, 50, 0.54).
narrative_ontology:measurement(tota_su_t65, total_war_possibility_space__nuclear_taboo_reading, suppression_requirement, 65, 0.58).
narrative_ontology:measurement(tota_su_t80, total_war_possibility_space__nuclear_taboo_reading, suppression_requirement, 80, 0.62).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(total_war_possibility_space__nuclear_taboo_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(total_war_possibility_space__nuclear_taboo_reading, total_war_possibility_space__deterrence_equilibrium_reading).
narrative_ontology:affects_constraint(total_war_possibility_space__nuclear_taboo_reading, total_war_possibility_space__space_contraction_reading).

% DUAL FORMULATION NOTE:
% The three stories are readings of one kernel (total_war_possibility_space): each holds the same referent - the standing arrangement that has kept nuclear weapons unused since 1945 - but locates the prohibition differently: in mutual vulnerability, in strategic unthinkability, or in a constructed normative taboo. They are linked rather than merged because their beneficiary and victim structures and their extractiveness values differ; under the epsilon-invariance principle, a difference in what explains the record is a difference in constraint, not a measurement parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

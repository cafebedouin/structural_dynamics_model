% ============================================================================
% CONSTRAINT STORY: npt_treaty_1970__reciprocal_disarmament_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_npt_treaty_1970__reciprocal_disarmament_reading, []).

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
    narrative_ontology:stakeholder_non_agent/2,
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
 *   constraint_id: npt_treaty_1970__reciprocal_disarmament_reading
 *   human_readable: NPT Article VI Reciprocal Disarmament Obligation
 *   domain: international_law/nuclear_nonproliferation
 *
 * SUMMARY:
 *   The Nuclear Non-Proliferation Treaty (signed 1968, in force 1970) is
 *   modeled here as one reading of a contested kernel: the
 *   reciprocal-disarmament reading, in which Article VI is a binding legal
 *   obligation with temporal urgency and the horizontal (Articles I-II) and
 *   vertical restraints are reciprocal consideration rather than separable
 *   pillars. The interval 0-56 maps to 1970-2026; measurement time points are
 *   0, 5, 15, 25, 26, 30, 40, 47, 56 (1970, 1975, 1985, 1995, 1996, 2000,
 *   2010, 2017, 2026). Under this reading the standing arrangement
 *   coordinates a real collective-action problem (verified nonproliferation,
 *   shared safeguards standards) while concentrating its benefits on the five
 *   nuclear-weapon states and its costs on the non-nuclear majority and on
 *   the constrained strategic autonomy of the armed states. The claimed type
 *   is tangled_rope: the coordination is genuine and the extraction is
 *   asymmetric through the same structure. The metrics are authored
 *   independently of that claim; extractiveness rises across the interval as
 *   modernization continues and the Article VI channel remains unverified,
 *   and the theater ratio rises with the review cycle's consensus statements.
 *   Assumption stated explicitly: no Article VI verification institution
 *   exists, and that absence is treated as structure, not as an
 *   implementation oversight.
 *
 * KEY AGENTS:
 *   - nuclear_weapon_states: primary beneficiary and agenda-setter (institutional/constrained) - holds the only lawful arsenals, collects the majority's nonproliferation compliance, sets the review agenda; its strategic autonomy is constrained but not sacrificed
 *   - non_nuclear_weapon_states_coalition: primary target (organized/constrained) - forgoes weapons, accepts safeguards, has no Article VI verification channel
 *   - iaea_safeguards_apparatus: administrator (institutional/constrained) - verifies the nonproliferation half only
 *   - extended_deterrence_allies: secondary beneficiary and target (organized/constrained) - collects umbrella protection, is hostage to armed-state posture decisions
 *   - hibakusha_and_downwinders: excluded (powerless/trapped) - bears the nuclear system's health and cultural costs, holds no vote
 *   - non_npt_nuclear_states: excluded (powerful/mobile) - outside the treaty, benefits from its norm, bears no obligation
 *   - tpnw_humanitarian_coalition: excluded (organized/mobile) - built the alternative instrument because the Article VI channel had no timeline or verification
 *   - nws_strategic_autonomy: non-agent good (listed for completeness, excluded from directionality) - the armed states' freedom to set arsenal size and modernization pace, constrained by the treaty
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(npt_treaty_1970__reciprocal_disarmament_reading, 0.68).
domain_priors:suppression_score(npt_treaty_1970__reciprocal_disarmament_reading, 0.58).
domain_priors:theater_ratio(npt_treaty_1970__reciprocal_disarmament_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(npt_treaty_1970__reciprocal_disarmament_reading, extractiveness, 0.68).
narrative_ontology:constraint_metric(npt_treaty_1970__reciprocal_disarmament_reading, suppression_requirement, 0.58).
narrative_ontology:constraint_metric(npt_treaty_1970__reciprocal_disarmament_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(npt_treaty_1970__reciprocal_disarmament_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(npt_treaty_1970__reciprocal_disarmament_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(npt_treaty_1970__reciprocal_disarmament_reading, tangled_rope).
narrative_ontology:human_readable(npt_treaty_1970__reciprocal_disarmament_reading, "NPT Article VI Reciprocal Disarmament Obligation").
narrative_ontology:topic_domain(npt_treaty_1970__reciprocal_disarmament_reading, "international_law/nuclear_nonproliferation").

domain_priors:requires_active_enforcement(npt_treaty_1970__reciprocal_disarmament_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(npt_treaty_1970__reciprocal_disarmament_reading, '55c0f2fe-f498-4d68-8391-d1784783e2e4').
narrative_ontology:cs_kernel_codification('55c0f2fe-f498-4d68-8391-d1784783e2e4', fixed_text).
narrative_ontology:cs_authority_grounding('55c0f2fe-f498-4d68-8391-d1784783e2e4', distributed).
narrative_ontology:cs_reading_relation('55c0f2fe-f498-4d68-8391-d1784783e2e4', npt_treaty_1970__oligopoly_enforcement_reading, forecloses).
narrative_ontology:cs_reading_relation('55c0f2fe-f498-4d68-8391-d1784783e2e4', npt_treaty_1970__withdrawal_sovereignty_reading, influences).
narrative_ontology:cs_axiom('55c0f2fe-f498-4d68-8391-d1784783e2e4', foundational, article_vi_binding_with_temporal_urgency).
narrative_ontology:cs_axiom_status(article_vi_binding_with_temporal_urgency, holdable).
narrative_ontology:cs_axiom_grounding('55c0f2fe-f498-4d68-8391-d1784783e2e4', article_vi_binding_with_temporal_urgency, conventional).
narrative_ontology:cs_axiom('55c0f2fe-f498-4d68-8391-d1784783e2e4', foundational, horizontal_and_vertical_restraint_reciprocal).
narrative_ontology:cs_axiom_status(horizontal_and_vertical_restraint_reciprocal, holdable).
narrative_ontology:cs_axiom_grounding('55c0f2fe-f498-4d68-8391-d1784783e2e4', horizontal_and_vertical_restraint_reciprocal, conventional).
narrative_ontology:cs_axiom('55c0f2fe-f498-4d68-8391-d1784783e2e4', secondary, verification_asymmetry_is_structural_injustice).
narrative_ontology:cs_axiom_status(verification_asymmetry_is_structural_injustice, holdable).
narrative_ontology:cs_axiom_grounding('55c0f2fe-f498-4d68-8391-d1784783e2e4', verification_asymmetry_is_structural_injustice, deontological).
narrative_ontology:cs_reference_frame('55c0f2fe-f498-4d68-8391-d1784783e2e4', binding_reciprocal_disarmament_bargain).
narrative_ontology:cs_drift_state('55c0f2fe-f498-4d68-8391-d1784783e2e4', contemporary_modernization_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('55c0f2fe-f498-4d68-8391-d1784783e2e4', '').
narrative_ontology:cs_kernel_id(npt_treaty_1970__reciprocal_disarmament_reading, npt_treaty_1970).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(npt_treaty_1970__reciprocal_disarmament_reading, nuclear_weapon_states).
narrative_ontology:constraint_beneficiary(npt_treaty_1970__reciprocal_disarmament_reading, extended_deterrence_allies).
narrative_ontology:constraint_victim(npt_treaty_1970__reciprocal_disarmament_reading, non_nuclear_weapon_states_coalition).
narrative_ontology:constraint_victim(npt_treaty_1970__reciprocal_disarmament_reading, nws_strategic_autonomy).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(npt_treaty_1970__reciprocal_disarmament_reading, extended_deterrence_allies).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The five states whose 1967 arsenals the treaty recognizes. They collect the nonproliferation compliance of more than 180 states, chair the review cycle, and keep their arsenals while modernizing them. Their strategic autonomy is bounded by the treaty's legitimacy costs: no testing, no transfer of weapons, negotiated ceilings, and the Article VI obligation of good-faith pursuit. They read Article VI as a pledge whose pace the security environment sets, and they bear legitimacy costs when the non-nuclear majority says otherwise. Exit under Article X is legally available and politically expensive.
narrative_ontology:constraint_stakeholder(npt_treaty_1970__reciprocal_disarmament_reading, nuclear_weapon_states, beneficiary,
    institutional, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(npt_treaty_1970__reciprocal_disarmament_reading, nuclear_weapon_states, agenda_setter).

% The non-nuclear majority: they give up the weapons option and open their facilities to IAEA safeguards, which is the treaty's numerical legitimacy and the source of the security the armed states enjoy. They have no verification channel for Article VI and no enforcement route against its non-implementation; their leverage is normative (review-conference statements, the 1996 ICJ route, the prohibition treaty). Withdrawal is legally possible but carries immediate security and sanction costs, so exit is constrained rather than open.
narrative_ontology:constraint_stakeholder(npt_treaty_1970__reciprocal_disarmament_reading, non_nuclear_weapon_states_coalition, payer,
    organized, generational, constrained, global).

% Administers the verification machinery for the nonproliferation half: comprehensive safeguards agreements, the Additional Protocol, inspections, and reports to the Board of Governors and the Security Council. It holds no mandate over Article VI, so its capacity, budget, and expertise are organized entirely around the obligations of the non-nuclear states.
narrative_ontology:constraint_stakeholder(npt_treaty_1970__reciprocal_disarmament_reading, iaea_safeguards_apparatus, agenda_setter,
    institutional, generational, constrained, global).

% Non-nuclear allies under nuclear umbrellas, some hosting nuclear-sharing arrangements. They receive protection that substitutes for their own arsenals and are bound by the same nonproliferation obligations as other non-nuclear states. They are hostage to armed-state decisions on posture, arsenal size, and disarmament pace, and their alternatives are to acquire weapons (breaking the treaty) or accept a security vacuum.
narrative_ontology:constraint_stakeholder(npt_treaty_1970__reciprocal_disarmament_reading, extended_deterrence_allies, beneficiary,
    organized, generational, constrained, regional).
narrative_ontology:stakeholder_secondary_role(npt_treaty_1970__reciprocal_disarmament_reading, extended_deterrence_allies, payer).

% Survivors of Hiroshima and Nagasaki and communities harmed by testing (Marshall Islands, Kazakhstan, Nevada, French Polynesia, Maralinga). They carry the health and cultural costs of the programs the treaty preserves, are invited to testify at review conferences as moral witness, and hold no vote, no verification role, and no claim on the decision structure.
narrative_ontology:constraint_stakeholder(npt_treaty_1970__reciprocal_disarmament_reading, hibakusha_and_downwinders, excluded,
    powerless, generational, trapped, global).

% India, Pakistan, Israel, and the withdrawn DPRK: they hold weapons outside the treaty, benefit from the nonproliferation norm it sustains, participate selectively in IAEA safeguards, and are absent from the review process. Their position is that the treaty is discriminatory and that their restraint goes unrecognized; they are not in the room where its obligations are read.
narrative_ontology:constraint_stakeholder(npt_treaty_1970__reciprocal_disarmament_reading, non_npt_nuclear_states, excluded,
    powerful, generational, mobile, regional).

% The humanitarian-initiative states and ICAN, which negotiated the 2017 prohibition treaty because the Article VI channel had neither a timeline nor verification. They remain inside the NPT as parties but outside its consensus: their instrument is rejected by every nuclear-armed state and cannot be adopted through the review cycle.
narrative_ontology:constraint_stakeholder(npt_treaty_1970__reciprocal_disarmament_reading, tpnw_humanitarian_coalition, excluded,
    organized, generational, mobile, global).

% Not an actor but a good: the freedom of the nuclear-weapon states to set arsenal size, posture, and modernization pace. Under this reading the treaty constrains it (no testing, limited transfer, negotiated ceilings, good-faith pursuit), and those constraints are real costs to the armed states. They are the counterpart of the non-nuclear states' foregone weapons option, not an equivalent sacrifice: one side keeps the weapons while the other keeps the promise.
narrative_ontology:constraint_stakeholder(npt_treaty_1970__reciprocal_disarmament_reading, nws_strategic_autonomy, payer,
    institutional, generational, constrained, global).
narrative_ontology:stakeholder_non_agent(npt_treaty_1970__reciprocal_disarmament_reading, nws_strategic_autonomy).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(npt_treaty_1970__reciprocal_disarmament_reading, nuclear_weapon_states).
narrative_ontology:fixing_cost_class(npt_treaty_1970__reciprocal_disarmament_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides the shared standards, verification, and legal anchor that let non-nuclear states forgo nuclear weapons without betting their survival on others' restraint, and that keep a nuclear-armed world from cascading into a many-armed one. It coordinates expectations about who may hold weapons and who must be inspected, and supplies the forum where the terms are contested.
% TRANSFER_FUNCTION: Moves the weapons option, and the security it would buy, from the non-nuclear majority to the five recognized armed states. The majority gives up a capability now and accepts inspection; the armed states give up a consideration later, in the form of an Article VI promise whose implementation is not measured.
% ABSENT_VOICES: Hibakusha and test-affected communities, the non-party nuclear states, and the prohibition-treaty coalition: they would object that the treaty has become a nonproliferation instrument with a preamble, and they have no vote in the consensus process. Future generations, invoked by the temporal-urgency claim, have no seat at all.
% DISAPPEARANCE_RATIONALE: If the treaty vanished overnight, IAEA safeguards mandates would lose their legal basis, several states would reopen weapons programs within years, umbrella alliances would renegotiate, and the norm against acquisition would lose its anchor. The disarmament obligation would not disappear with it; it would have to be renegotiated from a weaker position.
% FOUNDING_PROBLEM: The early cold-war prospect of cascading proliferation (dozens of armed states within a decade) joined to an unchecked arms race. The treaty was built to stop horizontal spread and to commit the armed states to vertical restraint and disarmament as the price of the non-nuclear states' forbearance.
% FOUNDING_PROBLEM_CORROBORATION: The nonproliferation half is attested outside the beneficiary set by the IAEA's records and by the absence of the predicted cascade; the disarmament half by the 1996 ICJ advisory opinion (unanimous on the good-faith obligation), the non-nuclear majority's review statements, the prohibition-treaty process, and the Marshall Islands litigation. The armed states attest that the security environment keeps the problem live while disputing that Article VI is time-bound; no party outside them attests that the disarmament half has been implemented.
narrative_ontology:disappearance_verdict(npt_treaty_1970__reciprocal_disarmament_reading, world_rearranges).
narrative_ontology:founding_problem_status(npt_treaty_1970__reciprocal_disarmament_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(npt_treaty_1970__reciprocal_disarmament_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(npt_treaty_1970__reciprocal_disarmament_reading, 'none', 1).
narrative_ontology:epsilon_provenance(npt_treaty_1970__reciprocal_disarmament_reading, 0.68, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(npt_treaty_1970__reciprocal_disarmament_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(npt_treaty_1970__reciprocal_disarmament_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(npt_treaty_1970__reciprocal_disarmament_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is high (0.68 at the end of the interval) because the same structure that delivers verified nonproliferation also lets the armed states keep and modernize their arsenals while the disarmament consideration is deferred without a verification channel. Suppression (0.58) is the coercion that backs the arrangement: safeguards intrusions, Security Council referrals, sanctions, export controls, and the security externality of the armed states' arsenals; the suppression series traces the enforcement build-up from the Additional Protocol (1997) through Resolution 1540, the Proliferation Security Initiative, and the sanctions regimes. Theater (0.45) is the review cycle: consensus statements, action plans, and enumerated steps whose implementation is not measured. Accessibility collapse (0.50) is middling because alternatives remain visible (withdrawal under Article X, the prohibition treaty, alignment exit) even if costly. Resistance (0.55) is the humanitarian initiative, the non-nuclear majority, and the litigation. Claim and metrics are authored independently: the coordination is real and the extraction is real through the same structure.
 *
 * PERSPECTIVAL GAP:
 *   From the armed states' seat the treaty is coordination they are complying with: they have not transferred weapons, they have negotiated ceilings, and they face a hostile security environment. From the non-nuclear majority's seat the same structure is enforced forbearance without a counterpart: their obligation is verified and the other is not. From the hibakusha seat it is a moral accounting device. The engine computes these seat classifications from the structural data; the authored claim does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   The armed states sit near the beneficiary end (low d): they collect the compliance of the majority and their exit is constrained by legitimacy rather than by force. The non-nuclear majority sits near the target end (high d): it pays with a foregone capability and with inspection, and its exit is constrained by security and sanctions. The IAEA sits near symmetric: it administers the majority's obligations with no counterpart mandate, so it bears the workload of the asymmetry without collecting its benefit. Extended-deterrence allies sit slightly below symmetric: they collect protection but are hostage to armed-state posture decisions. Excluded seats do not enter the derivation. nws_strategic_autonomy is a good, not an agent: it is listed for completeness and excluded from derivation, so constrained modernization is expressed in the narrative and in an omega rather than as a second directionality for the same seat.
 *
 * MANDATROPHY ANALYSIS:
 *   The Article VI function shows the atrophied-mandate signature: no negotiations in the disarmament conference for decades, no verification, and a review cycle that produces consensus language instead of implementation while the machinery continues to meet every five years. That is an atrophy of one function inside a constraint whose nonproliferation function remains live and enforced. It would be wrong in both directions to call the treaty pure extraction (that erases the real coordination in verified nonproliferation) or pure coordination (that erases the deferred obligation and its asymmetry). tangled_rope keeps both: a genuine coordination function and an asymmetric extraction through the same structure. The mandate has not outlived its function; it is unfulfilled, which is a different state and does not count as mandatrophy resolved.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_committer_context,
    'This constraint is one reading of kernel npt_treaty_1970: which reading does it instantiate, and what would a sibling reading change?',
    'Compare with npt_treaty_1970__oligopoly_enforcement_reading (Articles I-II as the primary binding obligation, Article VI contingent on the security environment) and npt_treaty_1970__withdrawal_sovereignty_reading (Article X withdrawal as legitimate sovereignty, obligations contingent on the security environment). This reading holds Article VI binding with temporal urgency and treats horizontal and vertical restraint as reciprocal consideration.',
    'If the kernel is properly read as an oligopoly, this reading''s extractiveness is overstated because the arrangement would be coordination-dominant for the armed states; if the withdrawal reading controls, part of what this reading counts as extraction is a legitimate exit right rather than a cost borne under the treaty.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_committer_context, conceptual, 'Committer context: this story is the reciprocal_disarmament_reading of npt_treaty_1970.').

omega_variable(
    article_vi_justiciability,
    'Is Article VI a legally binding obligation with temporal urgency, or an aspirational pledge whose pace is set by the security environment?',
    'The 1996 ICJ advisory opinion holds unanimously that there is an obligation to pursue in good faith and bring to a conclusion negotiations on nuclear disarmament; it sets no timeline. Resolution would require an authoritative interpretation (a contentious case, a review-conference decision, or state practice accepting a deadline).',
    'If aspirational, the enforcement gap is an implementation detail and extractiveness falls toward the coordination side; if binding and time-bound, the gap is structural extraction and extractiveness rises.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(article_vi_justiciability, conceptual, 'Legal status and temporal urgency of Article VI.').

omega_variable(
    nws_constrained_modernization,
    'Is the strategic autonomy of the nuclear-weapon states a victim position (constrained modernization) or a constrained beneficiary position?',
    'Compare armed-state modernization programs and their legal constraints (no testing, no transfer, negotiated ceilings, legitimacy costs) against a counterfactual without the treaty. If the treaty measurably constrains modernization, the constrained-position reading gains support; if modernization proceeds on its own schedule, the armed states are beneficiaries facing only rhetorical costs.',
    'If the armed states are genuinely constrained, the beneficiary/target split is less asymmetric and their directionality should rise; if not, they are pure beneficiaries and the asymmetry is sharper.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(nws_constrained_modernization, empirical, 'Whether constrained modernization makes the armed states a victim seat.').

omega_variable(
    article_vi_verification_absence,
    'Does the absence of any Article VI verification mechanism cause the implementation gap, or does it merely record a political choice?',
    'Compare the Article III safeguards regime (mandatory, verified, enforceable) with the Article VI reporting (none). Technical studies by UNIDIR and the International Partnership for Nuclear Disarmament Verification bear on whether disarmament is verifiable; a test would be whether a verified framework agreement changes implementation once it exists.',
    'If verification absence is causal, the enforcement gap belongs to the constraint''s structure (suppression) and the injustice claim holds; if symptomatic, the gap is political will and the treaty''s theater ratio carries it.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(article_vi_verification_absence, empirical, 'Causal role of the missing Article VI verification.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(npt_treaty_1970__reciprocal_disarmament_reading, 0, 56).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(npt__tr_t0, npt_treaty_1970__reciprocal_disarmament_reading, theater_ratio, 0, 0.12).
narrative_ontology:measurement(npt__tr_t5, npt_treaty_1970__reciprocal_disarmament_reading, theater_ratio, 5, 0.15).
narrative_ontology:measurement(npt__tr_t15, npt_treaty_1970__reciprocal_disarmament_reading, theater_ratio, 15, 0.2).
narrative_ontology:measurement(npt__tr_t25, npt_treaty_1970__reciprocal_disarmament_reading, theater_ratio, 25, 0.26).
narrative_ontology:measurement(npt__tr_t26, npt_treaty_1970__reciprocal_disarmament_reading, theater_ratio, 26, 0.28).
narrative_ontology:measurement(npt__tr_t30, npt_treaty_1970__reciprocal_disarmament_reading, theater_ratio, 30, 0.32).
narrative_ontology:measurement(npt__tr_t40, npt_treaty_1970__reciprocal_disarmament_reading, theater_ratio, 40, 0.38).
narrative_ontology:measurement(npt__tr_t47, npt_treaty_1970__reciprocal_disarmament_reading, theater_ratio, 47, 0.42).
narrative_ontology:measurement(npt__tr_t56, npt_treaty_1970__reciprocal_disarmament_reading, theater_ratio, 56, 0.45).

% Extraction over time
narrative_ontology:measurement(npt__be_t0, npt_treaty_1970__reciprocal_disarmament_reading, base_extractiveness, 0, 0.5).
narrative_ontology:measurement(npt__be_t5, npt_treaty_1970__reciprocal_disarmament_reading, base_extractiveness, 5, 0.52).
narrative_ontology:measurement(npt__be_t15, npt_treaty_1970__reciprocal_disarmament_reading, base_extractiveness, 15, 0.55).
narrative_ontology:measurement(npt__be_t25, npt_treaty_1970__reciprocal_disarmament_reading, base_extractiveness, 25, 0.58).
narrative_ontology:measurement(npt__be_t26, npt_treaty_1970__reciprocal_disarmament_reading, base_extractiveness, 26, 0.56).
narrative_ontology:measurement(npt__be_t30, npt_treaty_1970__reciprocal_disarmament_reading, base_extractiveness, 30, 0.6).
narrative_ontology:measurement(npt__be_t40, npt_treaty_1970__reciprocal_disarmament_reading, base_extractiveness, 40, 0.64).
narrative_ontology:measurement(npt__be_t47, npt_treaty_1970__reciprocal_disarmament_reading, base_extractiveness, 47, 0.66).
narrative_ontology:measurement(npt__be_t56, npt_treaty_1970__reciprocal_disarmament_reading, base_extractiveness, 56, 0.68).

% Suppression requirement over time
narrative_ontology:measurement(npt__su_t0, npt_treaty_1970__reciprocal_disarmament_reading, suppression_requirement, 0, 0.28).
narrative_ontology:measurement(npt__su_t5, npt_treaty_1970__reciprocal_disarmament_reading, suppression_requirement, 5, 0.3).
narrative_ontology:measurement(npt__su_t15, npt_treaty_1970__reciprocal_disarmament_reading, suppression_requirement, 15, 0.34).
narrative_ontology:measurement(npt__su_t25, npt_treaty_1970__reciprocal_disarmament_reading, suppression_requirement, 25, 0.4).
narrative_ontology:measurement(npt__su_t26, npt_treaty_1970__reciprocal_disarmament_reading, suppression_requirement, 26, 0.44).
narrative_ontology:measurement(npt__su_t30, npt_treaty_1970__reciprocal_disarmament_reading, suppression_requirement, 30, 0.48).
narrative_ontology:measurement(npt__su_t40, npt_treaty_1970__reciprocal_disarmament_reading, suppression_requirement, 40, 0.52).
narrative_ontology:measurement(npt__su_t47, npt_treaty_1970__reciprocal_disarmament_reading, suppression_requirement, 47, 0.55).
narrative_ontology:measurement(npt__su_t56, npt_treaty_1970__reciprocal_disarmament_reading, suppression_requirement, 56, 0.58).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(npt_treaty_1970__reciprocal_disarmament_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(npt_treaty_1970__reciprocal_disarmament_reading, npt_treaty_1970__oligopoly_enforcement_reading).
narrative_ontology:affects_constraint(npt_treaty_1970__reciprocal_disarmament_reading, npt_treaty_1970__withdrawal_sovereignty_reading).

% DUAL FORMULATION NOTE:
% The NPT kernel decomposes into three readings of one text: oligopoly_enforcement (Articles I-II primary, Article VI contingent), reciprocal_disarmament (Article VI binding and reciprocal), and withdrawal_sovereignty (Article X controls, obligations contingent on the security environment). They share the treaty but not the extractiveness: the oligopoly reading sees the arrangement as coordination-dominant for the armed states, the reciprocal reading sees asymmetric extraction with an unverified disarmament half, and the withdrawal reading sees a conditional commitment whose exit is legitimate.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

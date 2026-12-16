% ============================================================================
% CONSTRAINT STORY: article_9_war_renunciation__collective_self_defense_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_article_9_war_renunciation__collective_self_defense_reading, []).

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
 *   constraint_id: article_9_war_renunciation__collective_self_defense_reading
 *   human_readable: Article 9 as Permitting Collective Self-Defense Under a Survival-Threatening Trigger
 *   domain: constitutional_law/security_policy/institutional_legitimacy
 *
 * SUMMARY:
 *   Article 9 of the Japanese Constitution renounces war and belligerency.
 *   This story is one reading of that kernel: the collective self-defense
 *   reading, on which Japan retains the inherent right of self-defense and
 *   may use force on behalf of an ally when an attack on that ally threatens
 *   Japan's survival and clearly endangers the people's right to life,
 *   liberty, and pursuit of happiness, with no other appropriate means and
 *   only minimum necessary force. The reading became official in the 2014
 *   cabinet reinterpretation that reversed the Cabinet Legislation Bureau's
 *   1972 doctrine, was implemented by the 2015 Peace and Security
 *   Legislation, and now underwrites joint operations, missile defense, and
 *   the 2022 decision to acquire counterstrike capability. Siblings: strict
 *   pacifism (no armed forces at all) and the inherent-right reading (direct
 *   self-defense only).
 *
 * KEY AGENTS:
 *   - japanese_cabinet: agenda setter and primary beneficiary (institutional/arbitrage) â defines the survival-threat threshold and the deployment decision
 *   - cabinet_legislation_bureau: interpretive gatekeeper (institutional/arbitrage) â reversed its own 1972 doctrine in 2014
 *   - self_defense_forces: beneficiary (organized/constrained) â mission, budget, and risk expand together
 *   - us_security_partner: beneficiary (powerful/mobile) â gains integration and burden-sharing
 *   - japanese_citizenry: primary target (moderate/constrained) â bears risk and fiscal cost, receives deterrence
 *   - okinawan_host_communities: primary target (powerless/trapped) â basing burden and first-strike exposure
 *   - constitutional_scholars: excluded voice (moderate/analytical) â near-unanimous 2015 testimony against, non-binding
 *   - supreme_court_of_japan: analytical observer (institutional/analytical) â political-question deference
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(article_9_war_renunciation__collective_self_defense_reading, 0.62).
domain_priors:suppression_score(article_9_war_renunciation__collective_self_defense_reading, 0.5).
domain_priors:theater_ratio(article_9_war_renunciation__collective_self_defense_reading, 0.65).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(article_9_war_renunciation__collective_self_defense_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(article_9_war_renunciation__collective_self_defense_reading, suppression_requirement, 0.5).
narrative_ontology:constraint_metric(article_9_war_renunciation__collective_self_defense_reading, theater_ratio, 0.65).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(article_9_war_renunciation__collective_self_defense_reading, accessibility_collapse, 0.4).
narrative_ontology:constraint_metric(article_9_war_renunciation__collective_self_defense_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(article_9_war_renunciation__collective_self_defense_reading, tangled_rope).
narrative_ontology:human_readable(article_9_war_renunciation__collective_self_defense_reading, "Article 9 as Permitting Collective Self-Defense Under a Survival-Threatening Trigger").
narrative_ontology:topic_domain(article_9_war_renunciation__collective_self_defense_reading, "constitutional_law/security_policy/institutional_legitimacy").

domain_priors:requires_active_enforcement(article_9_war_renunciation__collective_self_defense_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(article_9_war_renunciation__collective_self_defense_reading, '83bc0edb-c889-4a05-8e0e-46ef1ac73d70').
narrative_ontology:cs_kernel_codification('83bc0edb-c889-4a05-8e0e-46ef1ac73d70', fixed_text).
narrative_ontology:cs_authority_grounding('83bc0edb-c889-4a05-8e0e-46ef1ac73d70', lineage).
narrative_ontology:cs_interpretation_layer_present('83bc0edb-c889-4a05-8e0e-46ef1ac73d70').
narrative_ontology:cs_reading_relation('83bc0edb-c889-4a05-8e0e-46ef1ac73d70', article_9_war_renunciation__strict_pacifist_reading, forecloses).
narrative_ontology:cs_reading_relation('83bc0edb-c889-4a05-8e0e-46ef1ac73d70', article_9_war_renunciation__inherent_right_reading, influences).
narrative_ontology:cs_axiom('83bc0edb-c889-4a05-8e0e-46ef1ac73d70', foundational, survival_threat_trigger_permits_collective_defense).
narrative_ontology:cs_axiom_status(survival_threat_trigger_permits_collective_defense, holdable).
narrative_ontology:cs_axiom_grounding('83bc0edb-c889-4a05-8e0e-46ef1ac73d70', survival_threat_trigger_permits_collective_defense, instrumental).
narrative_ontology:cs_axiom('83bc0edb-c889-4a05-8e0e-46ef1ac73d70', secondary, article_9_regulates_means_not_choices_of_defended_party).
narrative_ontology:cs_axiom_status(article_9_regulates_means_not_choices_of_defended_party, holdable).
narrative_ontology:cs_axiom_grounding('83bc0edb-c889-4a05-8e0e-46ef1ac73d70', article_9_regulates_means_not_choices_of_defended_party, conventional).
narrative_ontology:cs_reference_frame('83bc0edb-c889-4a05-8e0e-46ef1ac73d70', inherent_self_defense_including_collective_defense).
narrative_ontology:cs_drift_state('83bc0edb-c889-4a05-8e0e-46ef1ac73d70', post_2022_national_security_strategy, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('83bc0edb-c889-4a05-8e0e-46ef1ac73d70', '').
narrative_ontology:cs_kernel_id(article_9_war_renunciation__collective_self_defense_reading, article_9_war_renunciation).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(article_9_war_renunciation__collective_self_defense_reading, japanese_cabinet).
narrative_ontology:constraint_beneficiary(article_9_war_renunciation__collective_self_defense_reading, self_defense_forces).
narrative_ontology:constraint_beneficiary(article_9_war_renunciation__collective_self_defense_reading, us_security_partner).
narrative_ontology:constraint_victim(article_9_war_renunciation__collective_self_defense_reading, japanese_citizenry).
narrative_ontology:constraint_victim(article_9_war_renunciation__collective_self_defense_reading, okinawan_host_communities).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(article_9_war_renunciation__collective_self_defense_reading, japanese_citizenry).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Sets the interpretation of Article 9, defines by cabinet decision what counts as a survival-threatening situation, and authorizes deployments and joint planning with allied forces. In 2014 it reversed the reading the Cabinet Legislation Bureau had maintained since 1972 and presented the change as a limited continuation of the inherent right of self-defense. It absorbs the political cost but gains discretion over the use of force and credibility with the alliance partner.
narrative_ontology:constraint_stakeholder(article_9_war_renunciation__collective_self_defense_reading, japanese_cabinet, agenda_setter,
    institutional, generational, arbitrage, national).

% Holds the government's authoritative legal interpretation and vets every bill for constitutional consistency. It was the institutional guardian of the 1972 doctrine that Japan possessed but could not exercise collective self-defense; under cabinet direction in 2014 it produced the contrary reading while maintaining that Japan remains a peace-loving nation with no war potential. Its officials are career civil servants with no electoral exposure, and its doctrine can move without a vote.
narrative_ontology:constraint_stakeholder(article_9_war_renunciation__collective_self_defense_reading, cabinet_legislation_bureau, agenda_setter,
    institutional, generational, arbitrage, national).

% The uniformed and civilian personnel who would execute any deployment. Mission sets, budget, equipment, and operational reach expand with each increment of the interpretation, and personnel carry the physical risk of execution. Service obligations limit individual exit, and institutional interests align with expansion.
narrative_ontology:constraint_stakeholder(article_9_war_renunciation__collective_self_defense_reading, self_defense_forces, beneficiary,
    organized, biographical, constrained, national).

% The alliance partner whose forces and regional posture are covered by the expanded reading. It gains deeper Japanese logistics support, missile-defense integration, and burden-sharing credibility. It can adjust its own commitments and posture more freely than Japan can adjust its constitution.
narrative_ontology:constraint_stakeholder(article_9_war_renunciation__collective_self_defense_reading, us_security_partner, beneficiary,
    powerful, generational, mobile, global).

% Receives the deterrent and defense benefits of the arrangement and bears its risks and costs: exposure to retaliation in a conflict, the fiscal burden of defense spending, and the loosening of a constitutional limit many were taught was absolute. Voting and protest are available, but the interpretive decision is insulated from electoral direction, and leaving the state is not an option.
narrative_ontology:constraint_stakeholder(article_9_war_renunciation__collective_self_defense_reading, japanese_citizenry, payer,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(article_9_war_renunciation__collective_self_defense_reading, japanese_citizenry, beneficiary).

% Host a disproportionate share of bases and would be among the first targets in any contingency. Prefectural politics have repeatedly turned on the narrower reading of Article 9, and residents carry both the basing burden and the strategic risk while national decisions override local votes.
narrative_ontology:constraint_stakeholder(article_9_war_renunciation__collective_self_defense_reading, okinawan_host_communities, payer,
    powerless, biographical, trapped, local).

% Legal academics who testified in near-unanimous opposition to the 2015 legislation and who hold that collective self-defense is unconstitutional under the text. Their view is publicly audible but non-binding: courts decline to review, and the cabinet's interpretation is authoritative. They can write, teach, and testify, but cannot enter the decision.
narrative_ontology:constraint_stakeholder(article_9_war_renunciation__collective_self_defense_reading, constitutional_scholars, excluded,
    moderate, generational, analytical, national).

% Has treated war-making and the existence of the Self-Defense Forces as political questions since the Sunakawa case (1959) and has never struck down a defense-related act on Article 9 grounds. Its deference supports the interpretation: the reading is effectively unreviewable, and the court neither rules nor pays.
narrative_ontology:constraint_stakeholder(article_9_war_renunciation__collective_self_defense_reading, supreme_court_of_japan, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(article_9_war_renunciation__collective_self_defense_reading, japanese_cabinet).
narrative_ontology:fixing_cost_class(article_9_war_renunciation__collective_self_defense_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a single authoritative answer to how Japan's forces may operate with allies: who can be defended, under what threshold, and who decides in a crisis. It lets the Self-Defense Forces, US forces, and the cabinet plan and exercise together under one legal interpretation instead of negotiating each contingency ad hoc.
% TRANSFER_FUNCTION: Moves discretion and legitimacy from the constitutional text, the Diet, and the courts toward the cabinet and the defense establishment; moves risk and cost from decision-makers toward citizens, frontline base communities, and the personnel who execute; moves burden-sharing credibility toward the alliance partner.
% ABSENT_VOICES: Constitutional scholars (near-unanimous in 2015 testimony that the legislation was unconstitutional), Okinawan residents, and the pacifist constituency that reads Article 9's plain meaning as a categorical bar. They are audible but not in the room: the courts decline review and the Diet ratifies a cabinet interpretation. Also absent are future conscripts and the wartime dead the text memorializes.
% DISAPPEARANCE_RATIONALE: If the collective-self-defense reading vanished overnight, the 2015 security legislation would lose its constitutional basis, joint planning and exercises with the United States would have to be renegotiated, overseas logistics and missile-defense rules would revert to direct self-defense only, and the political settlement around the alliance would fracture. Multiple agents' arrangements depend on this interpretation.
% FOUNDING_PROBLEM: Postwar Japan had to be disarmed and prevented from again waging war while also being secured within a US-led order. Article 9 renounced war and belligerency; successive governments then had to reconcile that text with the fact that the country maintained armed forces and an alliance.
% FOUNDING_PROBLEM_CORROBORATION: The cabinet attests that the founding problem (defense under a pacifist constitution) is live and that this reading answers it, citing the security environment. Outside the benefiting parties, constitutional scholars, Okinawan prefectural authorities, and human rights advisory bodies attest that the war-renunciation problem has been effectively overridden and the arrangement now persists as legitimation for military expansion. No corroboration for the 'still live' status comes from outside the government and the defense-policy community.
narrative_ontology:disappearance_verdict(article_9_war_renunciation__collective_self_defense_reading, world_rearranges).
narrative_ontology:founding_problem_status(article_9_war_renunciation__collective_self_defense_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(article_9_war_renunciation__collective_self_defense_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(article_9_war_renunciation__collective_self_defense_reading, 'none', 1).
narrative_ontology:epsilon_provenance(article_9_war_renunciation__collective_self_defense_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(article_9_war_renunciation__collective_self_defense_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(article_9_war_renunciation__collective_self_defense_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(article_9_war_renunciation__collective_self_defense_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.62) is authored high because the interpretive limit is set by the party that benefits from moving it, and each increment transfers risk to people who cannot renegotiate the limit. Suppression (0.5) is moderate: courts decline review, the Diet ratifies, and dissent is audible but non-binding, while speech and protest remain open; the series peaks in 2014-2015 when the change was pushed through against majority public opposition and unanimous scholarly testimony, then declines as the change normalized and legal challenges were dismissed. Theater (0.65) is high because the constitutional text is ritually maintained while operational content expands: the document that 'forever renounces war' now underwrites counterstrike capability. Accessibility collapse (0.4) is moderate: amendment and political reversal remain possible. Resistance (0.6) is substantial: scholars, Okinawan politics, and the pacifist constituency actively contest the reading.
 *
 * PERSPECTIVAL GAP:
 *   The cabinet and the legislation bureau see a bounded extension under three explicit conditions that preserves pacifist form. The Self-Defense Forces see expanded mission and resources. The citizenry and Okinawa see an elastic trigger whose threshold is set by the beneficiary. Scholars see a non-justiciable interpretation. The court sees a political question. The engine computes each seat from the declared structure; the authored claim does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are the cabinet (interpretive discretion), the Self-Defense Forces (mission and budget), and the alliance partner (burden-sharing). Targets are the citizenry (risk and fiscal cost with constrained exit) and Okinawan host communities (trapped, local scope, disproportionate burden). The excluded scholars are voiceless rather than materially paying; the court is analytical, neither collecting nor paying.
 *
 * MANDATROPHY ANALYSIS:
 *   The 1972 exercise prohibition had a function: keeping Japan out of collective war while preserving the alliance. Whether that mandate is dead or live is precisely what the readings dispute, so the constraint is classified structurally rather than by the government's genealogy. Because joint planning and deterrence have genuine coordination value, the reading is modeled as a tangled rope rather than a pure snare; because the interpretive authority is asymmetric and self-amending, it is not a pure rope. The piton question is the sharp one: if the survival-threatening condition were purely performative, theater would be doing all the work and the constraint would be inert. The theater series is authored to let the engine test that, not to settle it.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_position_collective_self_defense,
    'This constraint is one reading of the article_9_war_renunciation kernel (reading: collective_self_defense_reading). What would the sibling readings change structurally, and where is the disagreement located?',
    'Structural comparison across sibling readings: strict_pacifist_reading denies any armed forces and locates the disagreement at the war-potential clause; inherent_right_reading permits only direct self-defense and locates it at the identity of the defended party and the geographic scope of force.',
    'If the disagreement sits at the war-potential clause, this reading is a near-inversion of strict pacifism; if it sits at the defended-party boundary, this reading is a bounded extension of the inherent-right reading with smaller marginal effects.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_position_collective_self_defense, conceptual, 'Committer structure: this story instantiates the collective_self_defense_reading; siblings locate disagreement at different structural elements.').

omega_variable(
    survival_threat_threshold_determinacy,
    'Is ''Japan''s survival threatened and the people''s right to life, liberty and pursuit of happiness clearly endangered'' a determinate legal standard or an elastic administrative discretion?',
    'Observe how the government characterizes concrete contingencies (Taiwan Strait blockade, Korean peninsula emergency) and whether any court ever reviews the threshold; compare the three conditions against their stated operational definitions.',
    'If discretionary, effective extraction is higher than the reading claims, the trigger ratchets with practice, and seat divergence widens; if determinate, the reading is a real bounded constraint and the extraction estimate falls.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(survival_threat_threshold_determinacy, empirical, 'Determinacy of the survival-threatening trigger.').

omega_variable(
    exercise_capacity_distinction_sincerity,
    'Was the 1972 doctrine that Japan ''possesses but cannot exercise'' collective self-defense a meaningful limit, or a fiction that preserved the right while prohibiting its use?',
    'Historical reconstruction of the doctrine''s operational effects: what deployments were actually barred between 1972 and 2014, and what changed in practice after 2015 beyond what was already happening.',
    'If a fiction, this reading is a continuation that converts symbolic theater into explicit authority, the extractive increment is smaller, and the theater ratio is confirmed; if meaningful, the reading is a substantive ratchet and the extraction increment is large.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(exercise_capacity_distinction_sincerity, conceptual, 'Whether the possession/exercise split was a real limit or symbolic cover.').

omega_variable(
    alliance_entrapment_versus_deterrence,
    'Does extending defense to allies under a survival trigger reduce the risk of attack on Japan, or increase the risk that Japan is drawn into a war not of its making?',
    'Comparative security analysis of alliance commitments and crisis behavior across cases, plus contingency-specific modeling of Japan''s likely involvement in Taiwan and Korean scenarios.',
    'If entrapment dominates, the coordination function is weaker than claimed, the citizenry sits nearer full target, and the constraint moves toward pure extraction; if deterrence dominates, the citizenry sits nearer symmetric and the coordination story holds.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(alliance_entrapment_versus_deterrence, empirical, 'Whether collective defense deters attack or entraps Japan.').

omega_variable(
    citizenry_net_directionality,
    'Are Japanese citizens net beneficiaries of the arrangement (security) or net targets (risk, cost, and lost constitutional limit)?',
    'Post-hoc incidence analysis: security outcomes, fiscal burden per household, and the distribution of wartime risk versus the distribution of defense benefits.',
    'If net target, the derived directionality for the citizenry should sit nearer the full-target end and the framework''s extraction estimate rises; if net beneficiary, it should sit nearer the symmetric point.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(citizenry_net_directionality, preference, 'Net directionality of the citizenry: security recipient or risk bearer.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(article_9_war_renunciation__collective_self_defense_reading, 1947, 2026).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(article9_csd_tr_t1947, article_9_war_renunciation__collective_self_defense_reading, theater_ratio, 1947, 0.25).
narrative_ontology:measurement(article9_csd_tr_t1959, article_9_war_renunciation__collective_self_defense_reading, theater_ratio, 1959, 0.35).
narrative_ontology:measurement(article9_csd_tr_t1972, article_9_war_renunciation__collective_self_defense_reading, theater_ratio, 1972, 0.42).
narrative_ontology:measurement(article9_csd_tr_t2001, article_9_war_renunciation__collective_self_defense_reading, theater_ratio, 2001, 0.5).
narrative_ontology:measurement(article9_csd_tr_t2014, article_9_war_renunciation__collective_self_defense_reading, theater_ratio, 2014, 0.58).
narrative_ontology:measurement(article9_csd_tr_t2015, article_9_war_renunciation__collective_self_defense_reading, theater_ratio, 2015, 0.6).
narrative_ontology:measurement(article9_csd_tr_t2022, article_9_war_renunciation__collective_self_defense_reading, theater_ratio, 2022, 0.63).
narrative_ontology:measurement(article9_csd_tr_t2026, article_9_war_renunciation__collective_self_defense_reading, theater_ratio, 2026, 0.65).

% Extraction over time
narrative_ontology:measurement(article9_csd_be_t1947, article_9_war_renunciation__collective_self_defense_reading, base_extractiveness, 1947, 0.22).
narrative_ontology:measurement(article9_csd_be_t1959, article_9_war_renunciation__collective_self_defense_reading, base_extractiveness, 1959, 0.28).
narrative_ontology:measurement(article9_csd_be_t1972, article_9_war_renunciation__collective_self_defense_reading, base_extractiveness, 1972, 0.32).
narrative_ontology:measurement(article9_csd_be_t2001, article_9_war_renunciation__collective_self_defense_reading, base_extractiveness, 2001, 0.4).
narrative_ontology:measurement(article9_csd_be_t2014, article_9_war_renunciation__collective_self_defense_reading, base_extractiveness, 2014, 0.5).
narrative_ontology:measurement(article9_csd_be_t2015, article_9_war_renunciation__collective_self_defense_reading, base_extractiveness, 2015, 0.55).
narrative_ontology:measurement(article9_csd_be_t2022, article_9_war_renunciation__collective_self_defense_reading, base_extractiveness, 2022, 0.6).
narrative_ontology:measurement(article9_csd_be_t2026, article_9_war_renunciation__collective_self_defense_reading, base_extractiveness, 2026, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(article9_csd_su_t1947, article_9_war_renunciation__collective_self_defense_reading, suppression_requirement, 1947, 0.28).
narrative_ontology:measurement(article9_csd_su_t1959, article_9_war_renunciation__collective_self_defense_reading, suppression_requirement, 1959, 0.35).
narrative_ontology:measurement(article9_csd_su_t1972, article_9_war_renunciation__collective_self_defense_reading, suppression_requirement, 1972, 0.38).
narrative_ontology:measurement(article9_csd_su_t2001, article_9_war_renunciation__collective_self_defense_reading, suppression_requirement, 2001, 0.42).
narrative_ontology:measurement(article9_csd_su_t2014, article_9_war_renunciation__collective_self_defense_reading, suppression_requirement, 2014, 0.5).
narrative_ontology:measurement(article9_csd_su_t2015, article_9_war_renunciation__collective_self_defense_reading, suppression_requirement, 2015, 0.6).
narrative_ontology:measurement(article9_csd_su_t2022, article_9_war_renunciation__collective_self_defense_reading, suppression_requirement, 2022, 0.54).
narrative_ontology:measurement(article9_csd_su_t2026, article_9_war_renunciation__collective_self_defense_reading, suppression_requirement, 2026, 0.5).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(article_9_war_renunciation__collective_self_defense_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(article_9_war_renunciation__collective_self_defense_reading, article_9_war_renunciation__strict_pacifist_reading).
narrative_ontology:affects_constraint(article_9_war_renunciation__collective_self_defense_reading, article_9_war_renunciation__inherent_right_reading).

% DUAL FORMULATION NOTE:
% Article 9 decomposition: one kernel text, structurally distinct readings with different extractiveness, different beneficiary/victim sets, and different types. strict_pacifist_reading reads paragraph 2 as a categorical bar; inherent_right_reading reads it as permitting direct self-defense; this reading extends the inherent right to collective defense under a survival trigger. Each is authored as its own story and linked here rather than averaged into one.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

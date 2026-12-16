% ============================================================================
% CONSTRAINT STORY: article_9_war_renunciation__strict_pacifist_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_article_9_war_renunciation__strict_pacifist_reading, []).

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
 *   constraint_id: article_9_war_renunciation__strict_pacifist_reading
 *   human_readable: Article 9 War Renunciation - Strict Pacifist Reading
 *   domain: constitutional/security_policy
 *
 * SUMMARY:
 *   Article 9 of the Japanese Constitution renounces war as a sovereign right
 *   and provides that 'land, sea, and air forces, as well as other war
 *   potential, will never be maintained.' This constraint is the strict
 *   pacifist reading of that text: any armed forces, including defensive
 *   ones, are categorically prohibited, and self-defense is available only
 *   through non-military means or through dependence on the US alliance. The
 *   reading was near-orthodox among constitutional scholars in the early
 *   postwar decades and remains the organizing commitment of the Article 9
 *   Association; the Cabinet, the Self-Defense Forces, and the alliance
 *   operate on the rival inherent-right reading, and the Supreme Court has
 *   consistently avoided adjudicating between them. The metrics describe the
 *   strict reading as an operative constitutional norm across the 1946-2026
 *   interval; the sibling readings are separate constraints in the same
 *   kernel family, each with its own extraction value and victim set.
 *
 * KEY AGENTS:
 *   - japanese_cabinet: agenda setter (institutional/constrained) - administers the text's meaning and has reinterpreted toward collective self-defense
 *   - japanese_supreme_court: agenda setter (institutional/constrained) - holds adjudication power and declines to use it
 *   - pacifist_constitutional_movement: beneficiary (organized/constrained) - draws standing from the strict reading
 *   - us_alliance_framework: beneficiary (institutional/mobile) - collects strategic depth from Japan's constrained posture
 *   - jsdf_service_members: payer (organized/constrained) - serve in the force the reading would abolish
 *   - defense_policy_establishment: payer (institutional/constrained) - designs capabilities the reading forbids
 *   - okinawan_base_host_communities: payer (moderate/trapped) - absorb the alliance burden strict pacifism deepens
 *   - constitutional_law_scholars: observer (analytical/analytical) - supply legitimacy vocabulary without enforcement power
 *   - neighboring_states: excluded (institutional/mobile) - affected by the reading's fate with no standing in the process
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(article_9_war_renunciation__strict_pacifist_reading, 0.52).
domain_priors:suppression_score(article_9_war_renunciation__strict_pacifist_reading, 0.53).
domain_priors:theater_ratio(article_9_war_renunciation__strict_pacifist_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(article_9_war_renunciation__strict_pacifist_reading, extractiveness, 0.52).
narrative_ontology:constraint_metric(article_9_war_renunciation__strict_pacifist_reading, suppression_requirement, 0.53).
narrative_ontology:constraint_metric(article_9_war_renunciation__strict_pacifist_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(article_9_war_renunciation__strict_pacifist_reading, accessibility_collapse, 0.4).
narrative_ontology:constraint_metric(article_9_war_renunciation__strict_pacifist_reading, resistance, 0.7).

% --- Constraint claim ---
narrative_ontology:constraint_claim(article_9_war_renunciation__strict_pacifist_reading, tangled_rope).
narrative_ontology:human_readable(article_9_war_renunciation__strict_pacifist_reading, "Article 9 War Renunciation - Strict Pacifist Reading").
narrative_ontology:topic_domain(article_9_war_renunciation__strict_pacifist_reading, "constitutional/security_policy").

domain_priors:requires_active_enforcement(article_9_war_renunciation__strict_pacifist_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(article_9_war_renunciation__strict_pacifist_reading, '397b94c3-c665-4c73-bc5a-5e6e4d4ea19f').
narrative_ontology:cs_kernel_codification('397b94c3-c665-4c73-bc5a-5e6e4d4ea19f', fixed_text).
narrative_ontology:cs_authority_grounding('397b94c3-c665-4c73-bc5a-5e6e4d4ea19f', lineage).
narrative_ontology:cs_interpretation_layer_present('397b94c3-c665-4c73-bc5a-5e6e4d4ea19f').
narrative_ontology:cs_reading_relation('397b94c3-c665-4c73-bc5a-5e6e4d4ea19f', article_9_war_renunciation__inherent_right_reading, forecloses).
narrative_ontology:cs_reading_relation('397b94c3-c665-4c73-bc5a-5e6e4d4ea19f', article_9_war_renunciation__collective_self_defense_reading, forecloses).
narrative_ontology:cs_axiom('397b94c3-c665-4c73-bc5a-5e6e4d4ea19f', foundational, all_armed_forces_categorically_prohibited).
narrative_ontology:cs_axiom_status(all_armed_forces_categorically_prohibited, holdable).
narrative_ontology:cs_axiom_grounding('397b94c3-c665-4c73-bc5a-5e6e4d4ea19f', all_armed_forces_categorically_prohibited, conventional).
narrative_ontology:cs_axiom('397b94c3-c665-4c73-bc5a-5e6e4d4ea19f', secondary, no_self_defense_exception_to_war_renunciation).
narrative_ontology:cs_axiom_status(no_self_defense_exception_to_war_renunciation, holdable).
narrative_ontology:cs_axiom_grounding('397b94c3-c665-4c73-bc5a-5e6e4d4ea19f', no_self_defense_exception_to_war_renunciation, deontological).
narrative_ontology:cs_reference_frame('397b94c3-c665-4c73-bc5a-5e6e4d4ea19f', absolute_war_renunciation_textual_commitment).
narrative_ontology:cs_drift_state('397b94c3-c665-4c73-bc5a-5e6e4d4ea19f', contemporary_rearmament_era, gap(practice_drift, severe, false)).
narrative_ontology:cs_created_at('397b94c3-c665-4c73-bc5a-5e6e4d4ea19f', '').
narrative_ontology:cs_kernel_id(article_9_war_renunciation__strict_pacifist_reading, article_9_war_renunciation).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(article_9_war_renunciation__strict_pacifist_reading, pacifist_constitutional_movement).
narrative_ontology:constraint_beneficiary(article_9_war_renunciation__strict_pacifist_reading, us_alliance_framework).
narrative_ontology:constraint_victim(article_9_war_renunciation__strict_pacifist_reading, jsdf_service_members).
narrative_ontology:constraint_victim(article_9_war_renunciation__strict_pacifist_reading, defense_policy_establishment).
narrative_ontology:constraint_victim(article_9_war_renunciation__strict_pacifist_reading, okinawan_base_host_communities).
narrative_ontology:constraint_vindicates(article_9_war_renunciation__strict_pacifist_reading, constitutional_text_primacy).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers Article 9's meaning through the Cabinet Legislation Bureau and the National Security Secretariat, and maintains the Self-Defense Forces and the 2015 security legislation. The strict reading would make much of what it does unconstitutional. It can reinterpret the text (as it did in 2014) but cannot openly repudiate it: it is bound by coalition arithmetic, public attachment to the text, and the Court's avoidance, and it bears the political cost of every expansion.
narrative_ontology:constraint_stakeholder(article_9_war_renunciation__strict_pacifist_reading, japanese_cabinet, agenda_setter,
    institutional, generational, constrained, national).

% Holds the authority to declare the Self-Defense Forces unconstitutional and has consistently declined to rule, invoking standing and political-question reasoning in cases from the 1950s onward. Its avoidance preserves the ambiguity in which the strict reading and the rival readings both survive, and it leaves the text's meaning to be settled politically rather than judicially.
narrative_ontology:constraint_stakeholder(article_9_war_renunciation__strict_pacifist_reading, japanese_supreme_court, agenda_setter,
    institutional, generational, constrained, national).

% Organizes around Article 9's text (the Article 9 Association and allied groups), defends it in elections, petition drives, and litigation, and draws its political identity and moral standing from the constitutional commitment. It collects the settlement's normative capital but holds no formal interpretive authority; its gains are political and moral rather than material, and it bears the disappointment of each successful reinterpretation.
narrative_ontology:constraint_stakeholder(article_9_war_renunciation__strict_pacifist_reading, pacifist_constitutional_movement, beneficiary,
    organized, generational, constrained, national).

% Provides extended deterrence, bases, and intelligence to Japan in exchange for a military role kept deliberately limited by Article 9. It collects strategic depth and burden-sharing advantages from Japan's constrained posture, and it can adjust its own force posture but prefers the stability of the arrangement. Strict pacifism deepens the dependence it manages.
narrative_ontology:constraint_stakeholder(article_9_war_renunciation__strict_pacifist_reading, us_alliance_framework, beneficiary,
    institutional, generational, mobile, global).

% Serve in a force whose constitutional basis the strict reading denies. They train and deploy under civilian control and under legal formulas that authorize assistance but not fighting; they bear the uncertainty of an institution maintained in ambiguity, and they can resign but not without career and identity costs. Their existence is what the strict reading would abolish.
narrative_ontology:constraint_stakeholder(article_9_war_renunciation__strict_pacifist_reading, jsdf_service_members, payer,
    organized, biographical, constrained, national).

% Ministry of Defense staff, procurement planners, and strategists who design capabilities the strict reading would forbid, including the counterstrike capability adopted from 2022. They bear the constraint's cap on force structure and must justify each program through constitutional formulas, and they can push reinterpretation but cannot escape the text or public opinion.
narrative_ontology:constraint_stakeholder(article_9_war_renunciation__strict_pacifist_reading, defense_policy_establishment, payer,
    institutional, generational, constrained, national).

% Host the majority of US bases in Japan and have repeatedly lost in national security decisions despite local majorities against new construction, for example at Henoko. Because strict pacifism shifts security provision to the alliance, the burden of bases concentrates on them; they cannot leave their islands, and their only leverage is sustained local politics and litigation.
narrative_ontology:constraint_stakeholder(article_9_war_renunciation__strict_pacifist_reading, okinawan_base_host_communities, payer,
    moderate, generational, trapped, local).

% Interpret the text and its drafting history. They were once near-unanimous that the Self-Defense Forces were unconstitutional and are now divided; they hold no enforcement power but supply the legitimacy vocabulary that both the Cabinet and the movement use.
narrative_ontology:constraint_stakeholder(article_9_war_renunciation__strict_pacifist_reading, constitutional_law_scholars, observer,
    analytical, generational, analytical, national).

% China, South Korea, Russia, and others are affected by Japan's posture but have no standing in the constitutional process that shapes it. Their reactions shape the political environment in which the reading is contested: they have objected to rearmament, and some of them would also object to a disarmed Japan that leans entirely on the United States.
narrative_ontology:constraint_stakeholder(article_9_war_renunciation__strict_pacifist_reading, neighboring_states, excluded,
    institutional, generational, mobile, regional).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(article_9_war_renunciation__strict_pacifist_reading, us_alliance_framework).
narrative_ontology:fixing_cost_class(article_9_war_renunciation__strict_pacifist_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a credible constitutional commitment to non-belligerency, which solves the problem of controlling a military establishment domestically and signaling restraint abroad; it also anchors civilian control and the postwar identity of the state.
% TRANSFER_FUNCTION: Denies military capacity to the Japanese state, transferring the security function to the US alliance and to non-military means; transfers political legitimacy from the defense establishment to the pacifist movement; and, where alliance reliance grows, transfers base-hosting burden to Okinawan communities.
% ABSENT_VOICES: Neighboring states are affected by the reading's fate but have no standing in Japan's constitutional process; the Self-Defense Forces rank and file rarely speak in their own constitutional defense; Okinawan host communities bear the alliance burden but are structurally outvoted in national security decisions.
% DISAPPEARANCE_RATIONALE: If the strict reading vanished overnight (if the Supreme Court declared the Self-Defense Forces constitutional or the text were amended), rearmament would accelerate, the alliance's division of labor would shift, the defense establishment's constraint would lift, and Okinawan base politics would change on a different axis; the constitutional-identity politics of postwar Japan would reorganize around a different settlement.
% FOUNDING_PROBLEM: After 1945, Japan needed to prevent a recurrence of militarist war-making, reassure the states it had invaded, and place the military under civilian control; Article 9's renunciation was written to solve that compound problem.
% FOUNDING_PROBLEM_CORROBORATION: The pacifist movement attests the anti-militarist problem is still live; the Cabinet and the defense establishment attest it has been superseded by the regional threat environment; constitutional scholars are divided; the Supreme Court has declined to adjudicate. No government organ attests that the strict reading still governs practice.
narrative_ontology:disappearance_verdict(article_9_war_renunciation__strict_pacifist_reading, world_rearranges).
narrative_ontology:founding_problem_status(article_9_war_renunciation__strict_pacifist_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(article_9_war_renunciation__strict_pacifist_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(article_9_war_renunciation__strict_pacifist_reading, 'none', 1).
narrative_ontology:epsilon_provenance(article_9_war_renunciation__strict_pacifist_reading, 0.52, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(article_9_war_renunciation__strict_pacifist_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(article_9_war_renunciation__strict_pacifist_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(article_9_war_renunciation__strict_pacifist_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.52: the strict reading denies military capacity to a state that has maintained it since 1954, so the extraction is real but blunted by the reading's never having been the operative interpretation. Suppression is 0.53: the text and the political cost of open rearmament still coerce, but enforcement has decayed from the occupation-era near-total prohibition and then plateaued. Theater is 0.45: the government's formulas ('the Self-Defense Forces are not war potential', 'force is permitted only for self-defense') describe practice after the fact as much as they constrain it. Accessibility collapse is 0.40 because rival readings are readily available and increasingly dominant. Resistance is 0.70 because the Cabinet, the Self-Defense Forces, and the alliance actively contest the reading. The claim is tangled rope - the arrangement has a genuine coordination function (credible restraint, civilian control, reassurance) and a genuine asymmetric extraction (military capacity denied, alliance burden relocated) - and the metrics are authored independently of the claim. Where the engine computes a different type, that divergence is the measurement.
 *
 * PERSPECTIVAL GAP:
 *   From the Cabinet and the Self-Defense Forces the strict reading is an obstacle whose constitutional formulas must be managed; from the pacifist movement it is the constitutional core whose erosion is the extraction; from Okinawa the alliance consequence of strict pacifism is what concentrates costs locally; from the alliance Japan's constrained posture is a strategic asset. The same text subsidizes some seats and burdens others, which is why per-seat classifications should diverge even though the constraint is one.
 *
 * DIRECTIONALITY LOGIC:
 *   The alliance and the pacifist movement are declared beneficiaries: the alliance collects strategic depth and burden-sharing advantage from Japan's constrained military role, and the movement collects the settlement's normative capital. The Self-Defense Forces, the defense establishment, and the Okinawan host communities are declared victims: the first two because the strict reading denies their institution's constitutional basis, the third because strict pacifism relocates security provision to the alliance and with it the base burden. The Cabinet and the Court are agenda setters with constrained exit; neighboring states are excluded from the constitutional process that shapes them.
 *
 * MANDATROPHY ANALYSIS:
 *   The strict reading's mandate is contested rather than decayed: its founding problem (preventing a recurrence of militarist war-making) is not gone, but the security environment that made the reading plausible has changed and its operative force has drifted. The classification keeps this from being read as pure coordination (the romantic view of Article 9) or pure extraction (the realist view of pacifism as alliance cover): it is a hybrid whose coordination is genuine and whose extraction is concentrated on identifiable seats. If the mandate were dead while practice continued to rearrange the world, that mismatch would be the capture signal the R5 interview is designed to surface; the authored status is contested, not dead.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_contest,
    'Which reading of Article 9 governs: the strict categorical prohibition, the inherent-right reading, or the collective self-defense reading?',
    'Constitutional adjudication by the Supreme Court, formal amendment under Article 96, or a stable political settlement among the Diet, the Cabinet, and the public.',
    'A different reading produces a different constraint with a different victim set: under the inherent-right reading the Self-Defense Forces are constitutionally protected rather than denied, and under the collective self-defense reading the alliance''s role changes as well. If the kernel is framed as the government''s settled interpretation rather than the 1946 text, the strict reading''s extension is measured against practice instead of text.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(kernel_reading_contest, conceptual, 'Which reading of the Article 9 kernel governs, and what counts as the kernel.').

omega_variable(
    defensive_capacity_textual_boundary,
    'Does ''never be maintained'' prohibit all armed forces, or only ''war potential'' above a minimum defensive threshold?',
    'Textual and drafting-history analysis of the 1946 records (the Ashida amendment, the English and Japanese texts, the Far Eastern Commission''s role) plus comparative reading of the government''s ''war potential'' formula.',
    'If minimum defensive forces are permitted, the strict reading collapses into the inherent-right reading and the victim set shrinks to offensive war potential only.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(defensive_capacity_textual_boundary, conceptual, 'Whether the categorical language covers defensive armed forces.').

omega_variable(
    alliance_substitution_effect,
    'Does strict pacifism reduce military risk, or relocate it into alliance dependence and base-hosting burdens?',
    'Comparison of base-burden distribution and security outcomes across degrees of Japanese self-defense capacity, using host-community data and alliance posture records.',
    'If the burden relocates, the strict reading''s beneficiary structure includes the alliance and its victim structure includes the host communities, as authored; if not, the Okinawa seat overstates the causal link.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(alliance_substitution_effect, empirical, 'Whether disarmament substitutes alliance dependence for self-defense.').

omega_variable(
    disarmament_stability,
    'Does a disarmed Japan stabilize or destabilize East Asia?',
    'Historical comparison of regional conflict and crisis behavior against Japanese capability levels, plus analysis of adversary perceptions.',
    'If disarmament invites aggression, the extraction from state security autonomy is real security loss rather than institutional cost, and the constraint moves closer to a pure extraction reading; if it stabilizes, it is closer to pure coordination.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(disarmament_stability, empirical, 'Whether the strict reading''s security effect is stabilizing or inviting.').

omega_variable(
    enforcement_erosion,
    'Has the strict reading''s operative force decayed to theater, or does the text still bind policy?',
    'Track whether constitutional formulas constrain actual capabilities (collective defense, counterstrike, arms exports) or merely describe them after the fact.',
    'If theatrical, the theater ratio is higher than authored and the classification drifts toward a degraded/inertial form; if the text still binds, the extraction on the defense establishment is genuine.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(enforcement_erosion, empirical, 'Whether Article 9 still constrains or only narrates practice.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(article_9_war_renunciation__strict_pacifist_reading, 0, 80).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(arti_tr_t0, article_9_war_renunciation__strict_pacifist_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement(arti_tr_t8, article_9_war_renunciation__strict_pacifist_reading, theater_ratio, 8, 0.16).
narrative_ontology:measurement(arti_tr_t44, article_9_war_renunciation__strict_pacifist_reading, theater_ratio, 44, 0.28).
narrative_ontology:measurement(arti_tr_t68, article_9_war_renunciation__strict_pacifist_reading, theater_ratio, 68, 0.37).
narrative_ontology:measurement(arti_tr_t69, article_9_war_renunciation__strict_pacifist_reading, theater_ratio, 69, 0.41).
narrative_ontology:measurement(arti_tr_t80, article_9_war_renunciation__strict_pacifist_reading, theater_ratio, 80, 0.45).

% Extraction over time
narrative_ontology:measurement(arti_be_t0, article_9_war_renunciation__strict_pacifist_reading, base_extractiveness, 0, 0.55).
narrative_ontology:measurement(arti_be_t8, article_9_war_renunciation__strict_pacifist_reading, base_extractiveness, 8, 0.6).
narrative_ontology:measurement(arti_be_t44, article_9_war_renunciation__strict_pacifist_reading, base_extractiveness, 44, 0.55).
narrative_ontology:measurement(arti_be_t68, article_9_war_renunciation__strict_pacifist_reading, base_extractiveness, 68, 0.53).
narrative_ontology:measurement(arti_be_t69, article_9_war_renunciation__strict_pacifist_reading, base_extractiveness, 69, 0.53).
narrative_ontology:measurement(arti_be_t80, article_9_war_renunciation__strict_pacifist_reading, base_extractiveness, 80, 0.52).

% Suppression requirement over time
narrative_ontology:measurement(arti_su_t0, article_9_war_renunciation__strict_pacifist_reading, suppression_requirement, 0, 0.72).
narrative_ontology:measurement(arti_su_t8, article_9_war_renunciation__strict_pacifist_reading, suppression_requirement, 8, 0.66).
narrative_ontology:measurement(arti_su_t44, article_9_war_renunciation__strict_pacifist_reading, suppression_requirement, 44, 0.58).
narrative_ontology:measurement(arti_su_t68, article_9_war_renunciation__strict_pacifist_reading, suppression_requirement, 68, 0.54).
narrative_ontology:measurement(arti_su_t69, article_9_war_renunciation__strict_pacifist_reading, suppression_requirement, 69, 0.53).
narrative_ontology:measurement(arti_su_t80, article_9_war_renunciation__strict_pacifist_reading, suppression_requirement, 80, 0.53).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(article_9_war_renunciation__strict_pacifist_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(article_9_war_renunciation__strict_pacifist_reading, inherent_right_reading).
narrative_ontology:affects_constraint(article_9_war_renunciation__strict_pacifist_reading, collective_self_defense_reading).

% DUAL FORMULATION NOTE:
% Article 9 kernel family: article_9_war_renunciation__strict_pacifist_reading (this story), article_9_war_renunciation__inherent_right_reading, article_9_war_renunciation__collective_self_defense_reading. The readings share a text but differ in extractiveness, beneficiary/victim structure, and drift state; they are linked rather than merged so that no single story averages over the contest.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

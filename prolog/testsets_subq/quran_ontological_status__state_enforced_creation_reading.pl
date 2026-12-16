% ============================================================================
% CONSTRAINT STORY: quran_ontological_status__state_enforced_creation_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-25
% Status: [HISTORICAL]
% ============================================================================

:- module(constraint_quran_ontological_status__state_enforced_creation_reading, []).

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
 *   constraint_id: quran_ontological_status__state_enforced_creation_reading
 *   human_readable: Mihna Inquisition: State Enforcement of the Created-Qur'an Doctrine
 *   domain: theology/politics/religion
 *
 * SUMMARY:
 *   From 833 to 848 the Abbasid court required judges and scholars to affirm
 *   publicly that the Qur'an is created, a doctrine held by the Mu'tazilite
 *   theologians whose rationalism the caliphs had adopted. Refusal meant
 *   dismissal from office, imprisonment, or flogging; Ahmad ibn Hanbal was
 *   flogged in 835. The policy was instituted by al-Ma'mun, continued under
 *   al-Mu'tasim and al-Wathiq, and ended by al-Mutawakkil in 848. This story
 *   is the state-enforced creation reading of the quran_ontological_status
 *   kernel: the ontological claim held together with the state's power to
 *   enforce it. The metrics describe the enforcement arrangement, not the
 *   theological proposition.
 *
 * KEY AGENTS:
 *   - abbasid_caliphal_court: primary agenda-setter and beneficiary (institutional/mobile) - collects creed authority and can reverse the policy
 *   - mutazilite_theologians: doctrinal beneficiary and secondary agenda-setter (organized/constrained) - hold offices on court favor
 *   - mihna_tribunal_qadis: enforcement seat (institutional/constrained) - examine scholars while being examined themselves
 *   - ahmad_ibn_hanbal: primary target (powerless/trapped) - imprisoned and flogged for refusal
 *   - ahl_al_hadith_scholars: target class (powerless/identity_locked) - cannot affirm without abandoning their doctrine of divine speech
 *   - baghdadi_traditionalist_populace: excluded seat (organized/constrained) - sympathetic but without a voice in the examination
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(quran_ontological_status__state_enforced_creation_reading, 0.82).
domain_priors:suppression_score(quran_ontological_status__state_enforced_creation_reading, 0.85).
domain_priors:theater_ratio(quran_ontological_status__state_enforced_creation_reading, 0.48).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(quran_ontological_status__state_enforced_creation_reading, extractiveness, 0.82).
narrative_ontology:constraint_metric(quran_ontological_status__state_enforced_creation_reading, suppression_requirement, 0.85).
narrative_ontology:constraint_metric(quran_ontological_status__state_enforced_creation_reading, theater_ratio, 0.48).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(quran_ontological_status__state_enforced_creation_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(quran_ontological_status__state_enforced_creation_reading, resistance, 0.72).

% --- Constraint claim ---
narrative_ontology:constraint_claim(quran_ontological_status__state_enforced_creation_reading, snare).
narrative_ontology:human_readable(quran_ontological_status__state_enforced_creation_reading, "Mihna Inquisition: State Enforcement of the Created-Qur'an Doctrine").
narrative_ontology:topic_domain(quran_ontological_status__state_enforced_creation_reading, "theology/politics/religion").

domain_priors:requires_active_enforcement(quran_ontological_status__state_enforced_creation_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(quran_ontological_status__state_enforced_creation_reading, '1b411614-0579-44de-8197-8f68acbd4906').
narrative_ontology:cs_kernel_codification('1b411614-0579-44de-8197-8f68acbd4906', fixed_text).
narrative_ontology:cs_authority_grounding('1b411614-0579-44de-8197-8f68acbd4906', extraction).
narrative_ontology:cs_interpretation_layer_present('1b411614-0579-44de-8197-8f68acbd4906').
narrative_ontology:cs_reading_relation('1b411614-0579-44de-8197-8f68acbd4906', quran_ontological_status__uncreated_reading, forecloses).
narrative_ontology:cs_reading_relation('1b411614-0579-44de-8197-8f68acbd4906', quran_ontological_status__created_reading, influences).
narrative_ontology:cs_axiom('1b411614-0579-44de-8197-8f68acbd4906', foundational, caliphal_custody_of_creed).
narrative_ontology:cs_axiom_status(caliphal_custody_of_creed, holdable).
narrative_ontology:cs_axiom_grounding('1b411614-0579-44de-8197-8f68acbd4906', caliphal_custody_of_creed, conventional).
narrative_ontology:cs_axiom('1b411614-0579-44de-8197-8f68acbd4906', foundational, public_affirmation_as_orthodoxy_test).
narrative_ontology:cs_axiom_status(public_affirmation_as_orthodoxy_test, overridden).
narrative_ontology:cs_axiom_grounding('1b411614-0579-44de-8197-8f68acbd4906', public_affirmation_as_orthodoxy_test, instrumental).
narrative_ontology:cs_reference_frame('1b411614-0579-44de-8197-8f68acbd4906', created_speech_imperial_orthodoxy).
narrative_ontology:cs_drift_state('1b411614-0579-44de-8197-8f68acbd4906', post_mihna_repudiation, gap(repudiation_pressure, severe, true)).
narrative_ontology:cs_created_at('1b411614-0579-44de-8197-8f68acbd4906', '').
narrative_ontology:cs_kernel_id(quran_ontological_status__state_enforced_creation_reading, quran_ontological_status).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(quran_ontological_status__state_enforced_creation_reading, abbasid_caliphal_court).
narrative_ontology:constraint_beneficiary(quran_ontological_status__state_enforced_creation_reading, mutazilite_theologians).
narrative_ontology:constraint_victim(quran_ontological_status__state_enforced_creation_reading, ahmad_ibn_hanbal).
narrative_ontology:constraint_victim(quran_ontological_status__state_enforced_creation_reading, ahl_al_hadith_scholars).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The court of al-Ma'mun and his successors, which claims the caliph's prerogative to define the community's creed and to test officeholders against it. It convenes the examinations, orders the imprisonment and flogging of refusers, and can reverse the policy by decree, as it eventually does. What flows to it is public submission and the authority to name orthodoxy; what it risks is the enmity of the traditionalist population and the loss of scholarly goodwill.
narrative_ontology:constraint_stakeholder(quran_ontological_status__state_enforced_creation_reading, abbasid_caliphal_court, agenda_setter,
    institutional, generational, mobile, continental).

% The rationalist theologians who hold that the Qur'an is created divine speech. Under the mihna they staff the judiciary, advise the court, and see their doctrine become the standard for public office. Their position is entirely dependent on court favor: they can disavow the doctrine and lose influence, or keep it and share its political fate when the policy is reversed.
narrative_ontology:constraint_stakeholder(quran_ontological_status__state_enforced_creation_reading, mutazilite_theologians, beneficiary,
    organized, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(quran_ontological_status__state_enforced_creation_reading, mutazilite_theologians, agenda_setter).

% The judges and examiners who put the question to scholars and record their answers. They are themselves subject to the test: affirmation keeps them in office, refusal costs them their posts or their liberty, so they enforce a standard that measures them too. Some press the interrogation hard; others are reluctant instruments.
narrative_ontology:constraint_stakeholder(quran_ontological_status__state_enforced_creation_reading, mihna_tribunal_qadis, agenda_setter,
    institutional, biographical, constrained, national).

% A private hadith scholar and jurist with no office and no state power, whose standing rests on the traditionalist circles of Baghdad. He is summoned, questioned, imprisoned, and flogged for refusing to affirm that the Qur'an is created. He can utter the words and go free, or hold out and remain in custody; after release he remains watched and restricted.
narrative_ontology:constraint_stakeholder(quran_ontological_status__state_enforced_creation_reading, ahmad_ibn_hanbal, payer,
    powerless, biographical, trapped, regional).

% The wider network of traditionalist scholars and transmitters who hold that God's speech is uncreated and eternal. They hold no offices under the mihna; they can conform publicly while dissenting privately, hide, or refuse and accept punishment. Their authority rests on transmitting the Prophet's words, and the affirmation requirement treats the Qur'an they transmit as a creaturely artifact.
narrative_ontology:constraint_stakeholder(quran_ontological_status__state_enforced_creation_reading, ahl_al_hadith_scholars, payer,
    powerless, generational, identity_locked, regional).

% The ordinary hadith-following residents of Baghdad, who treat the prisoners as defenders of God's speech and whose sympathy gives the resisted doctrine its social floor. They have no seat at the examination and no channel of objection except crowd pressure; the court both fears their sentiment and proceeds without them.
narrative_ontology:constraint_stakeholder(quran_ontological_status__state_enforced_creation_reading, baghdadi_traditionalist_populace, excluded,
    organized, generational, constrained, regional).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(quran_ontological_status__state_enforced_creation_reading, abbasid_caliphal_court).
narrative_ontology:fixing_cost_class(quran_ontological_status__state_enforced_creation_reading, cheap).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: The mihna established a single publicly affirmed doctrinal standard for judges and officeholders and gave the caliphal court a mechanism for settling a genuinely disputed theological question about the status of divine speech.
% TRANSFER_FUNCTION: It moves public submission and the authority to define belief from the scholarly community to the caliphal court: office, liberty, and bodily safety are exchanged for a verbal affirmation, and the court collects the authority to name orthodoxy.
% ABSENT_VOICES: Those who held the intermediate position, that the recited Qur'an is created while God's speech is uncreated, would object that the tribunal's question conflates the artifact with the attribute; they had no seat. The ordinary traditionalist population, whose sympathies lay with the prisoners, had no channel of objection except crowd pressure. Imprisoned scholars were absent from the deliberations about their own case.
% DISAPPEARANCE_RATIONALE: If the affirmation requirement vanished overnight, as it eventually did, the caliphal court would lose a claim to creed authority, the Mu'tazilite hierarchy would lose its offices, the traditionalist scholars' standing would consolidate, and the question of the Qur'an's status would return to a dispute among scholars rather than an affair of state. The doctrinal question itself would remain, but it would organize very differently.
% FOUNDING_PROBLEM: How is the community's doctrine of revelation settled, and who has authority to settle it? The caliphal court sought a unified creed to underwrite judicial order and its own supremacy; the scholars sought a doctrine that preserves God's speech from creaturehood.
% FOUNDING_PROBLEM_CORROBORATION: The caliphal court attests a live problem of doctrinal order; the Mu'tazilite theologians attest a live problem of rational reform; the traditionalist sources, written from outside the benefiting parties, attest that the mihna's purpose was compulsion rather than inquiry. No party outside the benefiting set attests the mihna's stated purpose as its actual function.
narrative_ontology:disappearance_verdict(quran_ontological_status__state_enforced_creation_reading, world_rearranges).
narrative_ontology:founding_problem_status(quran_ontological_status__state_enforced_creation_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(quran_ontological_status__state_enforced_creation_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(quran_ontological_status__state_enforced_creation_reading, 'none', 1).
narrative_ontology:epsilon_provenance(quran_ontological_status__state_enforced_creation_reading, 0.82, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(quran_ontological_status__state_enforced_creation_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(quran_ontological_status__state_enforced_creation_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(quran_ontological_status__state_enforced_creation_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is high (0.82): the affirmation demanded was not evidence about belief but public submission, and the costs of refusal fell on office, liberty, and bodily integrity. Suppression is higher (0.85): the mihna was maintained by imprisonment, flogging, and dismissal, not by persuasion. Theater is moderate (0.48): the theological question was real for its proponents, but the tribunal recorded words rather than convictions, so a growing share of the activity was performative loyalty testing. Accessibility collapse is moderate (0.50): verbal compliance and dissimulation remained available, and refusal remained possible at high cost. Resistance is high (0.72): Ibn Hanbal's refusal, broad popular sympathy, and the eventual reversal show active resistance. The measurement series run on one shared grid (0, 3, 6, 9, 12, 15): extraction and suppression rise as the apparatus hardens under al-Mu'tasim and al-Wathiq and fall at the reversal under al-Mutawakkil, while theater rises throughout. Fixing cost is classed cheap because the seat that could end the mihna, the caliphal court, ended it by decree at little cost to itself; the scholars who bore it could not end it at all.
 *
 * PERSPECTIVAL GAP:
 *   From the court's seat the mihna is the establishment of a rational creed and the unification of a fractious scholarly field. From the Mu'tazilite theologians' seat it is state patronage that also ties them to the court's fate. From the qadi's seat it is a test that measures them as much as the scholars they examine. From Ibn Hanbal's and the traditionalists' seat it is compulsion in matters of belief, enforced on pain of the body. The engine computes the per-seat divergence from role, power, and exit; the story's claim does not adjudicate it.
 *
 * DIRECTIONALITY LOGIC:
 *   The caliphal court collects the authority to define orthodoxy and holds the freest exit, since it can reverse the policy, which places it at the beneficiary end. The Mu'tazilite theologians collect offices and influence but depend on court favor, so they sit nearer the middle than the court despite sharing the doctrine. The tribunal qadis enforce the test but are also subject to it, so their position is mixed. Ahmad ibn Hanbal and the ahl al-hadith bear the costs with trapped or identity-locked exit, placing them at the full-target end. The excluded populace is outside the transaction: it neither collects nor is directly examined.
 *
 * MANDATROPHY ANALYSIS:
 *   The mihna's stated mandate was doctrinal unity; its operation was the extraction of creed authority from the scholars. The theological content is genuine, and a classification that treated the genuine content as coordination would mislabel a coercive test as a rope. Conversely, the later reversal does not retroactively make it coordination: the reversal was the court's own change of policy, not the participants' exit. After 848 the court redirected its doctrinal authority rather than abandoning it, and that redirected arrangement is not this one.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where does the disagreement among the readings of the quran_ontological_status kernel actually lie?',
    'Compare the structural elements each reading treats as the kernel: the referent of Qur''an (God''s speech, the recited artifact, the written text), the status of the divine attributes, and whether the state is a party to the question.',
    'If the readings disagree about the referent rather than about the attribute, the created and uncreated readings are less opposed than their labels suggest, and the state-enforced reading is where the dispute becomes political.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Kernel-reading location: this is one reading of quran_ontological_status; the disagreement may concern the referent, not only the attribute.').

omega_variable(
    createdness_referent_ambiguity,
    'Does affirming that the Qur''an is created assert the createdness of God''s speech itself, or of the recited and written artifact through which it is conveyed?',
    'Track the formulations used in the mihna''s interrogations and in later Mu''tazilite and traditionalist texts, especially the position that the recitation is created while God''s speech is uncreated.',
    'If the tribunal''s question concerned only the artifact, the uncreated reading may be partly compatible with the affirmation, and the mihna suppressed a position it did not actually refute.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(createdness_referent_ambiguity, conceptual, 'Whether the enforced doctrine concerns divine speech itself or the recited artifact.').

omega_variable(
    mihna_coordination_vs_extraction,
    'Did the mihna perform a genuine coordination function, such as a single doctrinal standard for the judiciary and the settlement of a real metaphysical question, or was it pure extraction of creed authority from the scholars?',
    'Examine whether judicial practice actually changed under the affirmation requirement, and compare the mihna with periods of doctrinal pluralism in which courts functioned without a state creed.',
    'If coordination is genuine, the constraint is closer to a tangled rope than a snare; if not, the theological content is cover for the extraction.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(mihna_coordination_vs_extraction, empirical, 'Whether the mihna coordinated anything or only extracted.').

omega_variable(
    long_run_reversal_effect,
    'Did the suppression of the traditionalists strengthen the very position the mihna aimed to eliminate?',
    'Trace the post-848 reversal, the formation of the Hanbali school, and the caliphate''s later loss of creed authority.',
    'If so, the extraction produced a boomerang effect, and the mihna''s fifteen-year persistence measured the court''s power rather than its success.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(long_run_reversal_effect, empirical, 'Whether suppression produced the opposite of its aim.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(quran_ontological_status__state_enforced_creation_reading, 0, 15).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(qura_tr_t0, quran_ontological_status__state_enforced_creation_reading, theater_ratio, 0, 0.36).
narrative_ontology:measurement(qura_tr_t3, quran_ontological_status__state_enforced_creation_reading, theater_ratio, 3, 0.42).
narrative_ontology:measurement(qura_tr_t6, quran_ontological_status__state_enforced_creation_reading, theater_ratio, 6, 0.47).
narrative_ontology:measurement(qura_tr_t9, quran_ontological_status__state_enforced_creation_reading, theater_ratio, 9, 0.52).
narrative_ontology:measurement(qura_tr_t12, quran_ontological_status__state_enforced_creation_reading, theater_ratio, 12, 0.56).
narrative_ontology:measurement(qura_tr_t15, quran_ontological_status__state_enforced_creation_reading, theater_ratio, 15, 0.61).

% Extraction over time
narrative_ontology:measurement(qura_be_t0, quran_ontological_status__state_enforced_creation_reading, base_extractiveness, 0, 0.62).
narrative_ontology:measurement(qura_be_t3, quran_ontological_status__state_enforced_creation_reading, base_extractiveness, 3, 0.76).
narrative_ontology:measurement(qura_be_t6, quran_ontological_status__state_enforced_creation_reading, base_extractiveness, 6, 0.83).
narrative_ontology:measurement(qura_be_t9, quran_ontological_status__state_enforced_creation_reading, base_extractiveness, 9, 0.86).
narrative_ontology:measurement(qura_be_t12, quran_ontological_status__state_enforced_creation_reading, base_extractiveness, 12, 0.9).
narrative_ontology:measurement(qura_be_t15, quran_ontological_status__state_enforced_creation_reading, base_extractiveness, 15, 0.7).

% Suppression requirement over time
narrative_ontology:measurement(qura_su_t0, quran_ontological_status__state_enforced_creation_reading, suppression_requirement, 0, 0.66).
narrative_ontology:measurement(qura_su_t3, quran_ontological_status__state_enforced_creation_reading, suppression_requirement, 3, 0.8).
narrative_ontology:measurement(qura_su_t6, quran_ontological_status__state_enforced_creation_reading, suppression_requirement, 6, 0.86).
narrative_ontology:measurement(qura_su_t9, quran_ontological_status__state_enforced_creation_reading, suppression_requirement, 9, 0.9).
narrative_ontology:measurement(qura_su_t12, quran_ontological_status__state_enforced_creation_reading, suppression_requirement, 12, 0.92).
narrative_ontology:measurement(qura_su_t15, quran_ontological_status__state_enforced_creation_reading, suppression_requirement, 15, 0.58).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(quran_ontological_status__state_enforced_creation_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(quran_ontological_status__state_enforced_creation_reading, created_reading).
narrative_ontology:affects_constraint(quran_ontological_status__state_enforced_creation_reading, uncreated_reading).

% DUAL FORMULATION NOTE:
% Family decomposition of the quran_ontological_status kernel: created_reading states the Mu'tazilite ontological claim, uncreated_reading states the traditionalist claim, and state_enforced_creation_reading couples the created claim to Abbasid enforcement. The coupled reading is linked to both because the mihna's history conditions the reception of the created doctrine and directly suppressed the uncreated one.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

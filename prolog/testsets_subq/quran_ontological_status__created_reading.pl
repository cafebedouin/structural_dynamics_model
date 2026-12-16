% ============================================================================
% CONSTRAINT STORY: quran_ontological_status__created_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_quran_ontological_status__created_reading, []).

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
 *   constraint_id: quran_ontological_status__created_reading
 *   human_readable: Qur'an as Created Divine Speech (makhlÅ«q)
 *   domain: theology/philosophy_of_language/political_authority
 *
 * SUMMARY:
 *   The ontological status of the Qur'an was the central doctrinal contest of
 *   classical Islamic theology, and this story is one of its three
 *   structurally distinct readings: the created reading (makhlÅ«q). On this
 *   reading God's speech is an act, acts are originated, and the recited text
 *   is therefore a temporal artifact; God's essence remains simple and
 *   eternal, above every temporal artifact including revelation itself. The
 *   reading preserves transcendence (tanzÄ«h) by locating God above the text,
 *   and it makes the text's meaning a matter of communal and rational
 *   interpretation rather than an eternal attribute whose recitation is
 *   uncreated. Its holders were the Mu'tazila, the falsafa, Shi'i and Zaydi
 *   Usulis, Ibadi scholars, and in the modern period the reformers. Its
 *   opponents were the traditionalist jurists and the pious communities for
 *   whom the Qur'an's uncreatedness grounds both its efficacy and their
 *   identity. This is not the state-enforcement reading: the inquisition
 *   belongs to the sibling story, and this reading makes no claim about
 *   coercion.
 *
 * KEY AGENTS:
 *   - rationalist_theologians: agenda setter and primary beneficiary (organized/constrained) - hold and administer the doctrine, gain hermeneutic authority
 *   - falsafa_philosophers: beneficiary (moderate/constrained) - gain metaphysical warrant for allegorical reading, dependent on patronage
 *   - modernist_reformers: beneficiary (moderate/constrained) - gain a historical argument against literalism, exposed to the same argument
 *   - traditionalist_jurists: primary target (powerful/constrained) - authority rests on textual fixity and the text's uncreatedness
 *   - literalist_communities: target (powerless/identity_locked) - piety fused with unmediated divine speech
 *   - unlettered_laity: excluded (powerless/constrained) - bear the consequences with no voice
 *   - historian_of_theology: analytical observer (analytical/analytical) - reconstructs the contest without stake
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(quran_ontological_status__created_reading, 0.38).
domain_priors:suppression_score(quran_ontological_status__created_reading, 0.45).
domain_priors:theater_ratio(quran_ontological_status__created_reading, 0.25).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(quran_ontological_status__created_reading, extractiveness, 0.38).
narrative_ontology:constraint_metric(quran_ontological_status__created_reading, suppression_requirement, 0.45).
narrative_ontology:constraint_metric(quran_ontological_status__created_reading, theater_ratio, 0.25).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(quran_ontological_status__created_reading, accessibility_collapse, 0.4).
narrative_ontology:constraint_metric(quran_ontological_status__created_reading, resistance, 0.65).

% --- Constraint claim ---
narrative_ontology:constraint_claim(quran_ontological_status__created_reading, rope).
narrative_ontology:human_readable(quran_ontological_status__created_reading, "Qur'an as Created Divine Speech (makhlÅ«q)").
narrative_ontology:topic_domain(quran_ontological_status__created_reading, "theology/philosophy_of_language/political_authority").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(quran_ontological_status__created_reading, '180b5393-5ca6-4594-8052-adea47284ddc').
narrative_ontology:cs_kernel_codification('180b5393-5ca6-4594-8052-adea47284ddc', fixed_text).
narrative_ontology:cs_authority_grounding('180b5393-5ca6-4594-8052-adea47284ddc', expertise).
narrative_ontology:cs_interpretation_layer_present('180b5393-5ca6-4594-8052-adea47284ddc').
narrative_ontology:cs_reading_relation('180b5393-5ca6-4594-8052-adea47284ddc', quran_ontological_status__uncreated_reading, forecloses).
narrative_ontology:cs_reading_relation('180b5393-5ca6-4594-8052-adea47284ddc', quran_ontological_status__state_enforced_creation_reading, influences).
narrative_ontology:cs_axiom('180b5393-5ca6-4594-8052-adea47284ddc', foundational, created_speech_preserves_divine_transcendence).
narrative_ontology:cs_axiom_status(created_speech_preserves_divine_transcendence, holdable).
narrative_ontology:cs_axiom_grounding('180b5393-5ca6-4594-8052-adea47284ddc', created_speech_preserves_divine_transcendence, theological).
narrative_ontology:cs_axiom('180b5393-5ca6-4594-8052-adea47284ddc', secondary, quranic_meaning_open_to_rational_reinterpretation).
narrative_ontology:cs_axiom_status(quranic_meaning_open_to_rational_reinterpretation, holdable).
narrative_ontology:cs_axiom_grounding('180b5393-5ca6-4594-8052-adea47284ddc', quranic_meaning_open_to_rational_reinterpretation, conventional).
narrative_ontology:cs_reference_frame('180b5393-5ca6-4594-8052-adea47284ddc', temporal_revelation_under_eternal_transcendent_essence).
narrative_ontology:cs_drift_state('180b5393-5ca6-4594-8052-adea47284ddc', contemporary_post_historicist_pluralism, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('180b5393-5ca6-4594-8052-adea47284ddc', '').
narrative_ontology:cs_kernel_id(quran_ontological_status__created_reading, quran_ontological_status).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(quran_ontological_status__created_reading, rationalist_theologians).
narrative_ontology:constraint_beneficiary(quran_ontological_status__created_reading, falsafa_philosophers).
narrative_ontology:constraint_beneficiary(quran_ontological_status__created_reading, modernist_reformers).
narrative_ontology:constraint_victim(quran_ontological_status__created_reading, traditionalist_jurists).
narrative_ontology:constraint_victim(quran_ontological_status__created_reading, literalist_communities).
narrative_ontology:constraint_vindicates(quran_ontological_status__created_reading, divine_transcendence_tanzih).
narrative_ontology:constraint_vindicates(quran_ontological_status__created_reading, textual_meaning_distinct_from_divine_essence).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Mu'tazilite, Shi'i Usuli, Zaydi and Ibadi theologians who hold that God's speech is an originated act and that the recited Qur'an is therefore an artifact of revelation. They gain the authority to say what the text means: grammar, dialectic and consensus become the instruments of interpretation, and mastery of those instruments is the credential for office. The position is anathematized in much of the Sunni world and established in other polities, so their standing depends on where they work.
narrative_ontology:constraint_stakeholder(quran_ontological_status__created_reading, rationalist_theologians, agenda_setter,
    organized, biographical, constrained, regional).
narrative_ontology:stakeholder_secondary_role(quran_ontological_status__created_reading, rationalist_theologians, beneficiary).

% Al-Kindi, al-Farabi, Ibn Sina and their students, who hold that God is a unity beyond speech and that prophecy is the emanation of a created imagination and intellect, with the Qur'an's language accommodated to its hearers. They gain metaphysical warrant for allegorical reading and for a hierarchy of knowledge placing the philosopher above the jurist. They depend on patronage and are often suspected of unbelief, so the created doctrine shelters them in some courts and exposes them in others.
narrative_ontology:constraint_stakeholder(quran_ontological_status__created_reading, falsafa_philosophers, beneficiary,
    moderate, biographical, constrained, regional).

% Nineteenth- and twentieth-century reformers who read the doctrine historically: revelation is accommodated to its audience, many rulings are time-bound, and interpretation must answer to reason and public welfare. They gain an argument against juristic literalism. The same argument can be turned against their own authority as interpreters, and in most polities they are constrained by the clerical establishments they criticize.
narrative_ontology:constraint_stakeholder(quran_ontological_status__created_reading, modernist_reformers, beneficiary,
    moderate, generational, constrained, national).

% Jurists whose standing rests on the transmitted text's fixity and on the Qur'an's uncreatedness, in Hanbali form and in the different Ash'ari and Maturidi formulations. Under the created reading their mastery of transmission no longer grounds their authority, and their determinations become revisable in principle. They command mosques, endowments and popular loyalty, and some have accepted a middle position, an eternal inner speech expressed in created recitation, that preserves much of their standing. Their exit is narrow but not closed.
narrative_ontology:constraint_stakeholder(quran_ontological_status__created_reading, traditionalist_jurists, payer,
    powerful, generational, constrained, continental).

% Ordinary pious communities for whom the Qur'an is unmediated divine speech: recitation is efficacious in itself, the codex is sacred, and the meaning is transparent to the faithful. The created reading makes their piety a misunderstanding rather than a virtue. Their identity is fused with the text's uncreatedness, so leaving that position would mean becoming someone else. They have numbers and mosque networks but no seat in the scholarly dispute.
narrative_ontology:constraint_stakeholder(quran_ontological_status__created_reading, literalist_communities, payer,
    powerless, biographical, identity_locked, local).

% Believers who neither read theology nor follow the argument. Their devotional practice is shaped by whatever the scholars and the codex authorize, and they bear the practical consequences of the doctrine without a voice in it. They are excluded from the conversation by literacy and institution rather than by rule.
narrative_ontology:constraint_stakeholder(quran_ontological_status__created_reading, unlettered_laity, excluded,
    powerless, biographical, constrained, local).

% Academic historians and comparative scholars who reconstruct the contest from manuscripts, court records and polemics. They have no stake in the doctrine's truth, only in its record, and can compare the Islamic debate with the Jewish and Christian ones without adopting any position.
narrative_ontology:constraint_stakeholder(quran_ontological_status__created_reading, historian_of_theology, observer,
    analytical, civilizational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(quran_ontological_status__created_reading, rationalist_theologians).
narrative_ontology:fixing_cost_class(quran_ontological_status__created_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared theological grammar in which God's absolute transcendence and the authority of a historically situated revelation can be held together. If the text is created, interpretation is a human and revisable activity, and the community can coordinate on meaning through grammar, reason and consensus without charging each reading with the risk of divinizing a creature.
% TRANSFER_FUNCTION: Moves hermeneutic authority, the power to fix what the Qur'an means, from transmitters and jurists grounded in textual fixity to rational theologians, philosophers and the schools trained in dialectic; and moves the locus of the sacred from the recited codex to the transcendent essence of God.
% ABSENT_VOICES: The unlettered laity, who have the strongest practical stake in what the doctrine does to their devotional life but no seat in the dispute; and literalist communities, who do object but from outside the rationalist interpretive circle, so their objection is registered as a cost rather than heard as an argument.
% DISAPPEARANCE_RATIONALE: If the created reading vanished, Islamic rational theology would reorganize: the Ash'ari distinction between eternal inner speech and created expression would lose its contrast, Mu'tazilite ethics and the doctrine of divine unity would lose a premise, Shi'i Usuli jurisprudence would lose a foundation, and the modern historical-critical reading of the Qur'an would lose its premodern warrant. Legal theory's treatment of ambiguity, abrogation and consensus, and the authority structure of the scholarly class, would shift with it.
% FOUNDING_PROBLEM: How to speak of a God who is absolutely simple and eternal while accounting for a revelation that is temporal, Arabic and heard: how to avoid both anthropomorphism, which makes God's speech like human speech, and the divinization of a creature, which treats the text as coeternal with God.
% FOUNDING_PROBLEM_CORROBORATION: Traditionalist jurists and Ash'ari theologians corroborate the problem from outside the beneficiary set: they agree that the tension between transcendence and temporal revelation is the founding problem, and disagree only about the solution, affirming an eternal speech attribute with a created expression. Historians of Islamic theology (van Ess, Frank, Madelung, Nagel) corroborate the encounter with Greek logic and the political stakes from outside every doctrinal seat. No party attests that the problem is dead.
narrative_ontology:disappearance_verdict(quran_ontological_status__created_reading, world_rearranges).
narrative_ontology:founding_problem_status(quran_ontological_status__created_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(quran_ontological_status__created_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(quran_ontological_status__created_reading, 'none', 1).
narrative_ontology:epsilon_provenance(quran_ontological_status__created_reading, 0.38, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(quran_ontological_status__created_reading_tests).
:- end_tests(quran_ontological_status__created_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is authored at 0.38 because this reading moves authority rather than goods: it takes no tithe, labor or land, but it relocates the power to fix the Qur'an's meaning from transmitters to dialecticians and delegitimizes literalist modes of piety. Suppression is 0.45: where the doctrine holds institutional authority (Buyid Iraq, Safavid and Qajar Iran, Zaydi Yemen, Ibadi North Africa) it licenses censure of anthropomorphism, and where it does not it is itself censured, so the scalar records a contested field rather than a single direction. Theater is 0.25 because the doctrinal arguments are load-bearing but a real share of the polemic is professional positioning. Accessibility collapse is 0.40 because the rival reading remains fully available and was dominant for most of the interval; resistance is 0.65 because the uncreated reading is backed by the mass of the pious. All three tracked metrics share one time grid (AH 0, 200, 400, 600, 800, 1000, 1200, 1400) so no metric is sampled where another is absent, and each series ends at its story-level scalar. Base extractiveness peaks at AH 400, when the doctrine was closest to official authority without being the state's instrument, and troughs at AH 1000 under the post-Mongol and early modern traditionalist settlements. Claim and metrics are authored independently: the reading's own account of itself is that revelation is a coordination artifact, a shared human possession whose meaning can be negotiated, and that account is the claimed type. The declared victims record what the same structure costs those whose authority and identity are bound to the text's uncreatedness. If the engine computes a more extractive type for those seats, the divergence is the measurement, not an error to reconcile.
 *
 * PERSPECTIVAL GAP:
 *   The seats do not see the same object. From the rationalist seat the doctrine is a release from idolatry: God is not a book, and the community is not bound to a creature's letter. From the traditionalist jurist seat the same doctrine dissolves the ground of legal authority, since a created text can be reinterpreted by anyone with dialectic training. From the literalist seat it converts the pious act of recitation into a misunderstanding. From the laity's position it is invisible until it changes what the mosque says. The rationalist seat should compute near the beneficiary end and the textualist seats near the target end; the divergence is structural, not a difference of opinion.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiary declarations: rationalist theologians, philosophers and reformers collect the interpretive authority the doctrine releases, so they sit low on the target scale. Victim declarations: traditionalist jurists and literalist communities bear the delegitimation the doctrine imposes, so they sit high. Directionality is not fixed by doctrine alone but by polity: in Shi'i Iran the rationalist seat also administers the doctrine and the literalist seat is censured, while in Sunni polities the sign reverses and the rationalist seat is the target. The story-level scalars describe the doctrine's operation where it holds authority; the reversal is documented as an omega rather than averaged into the numbers, because averaging would fuse two different constraints.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate question for this reading is whether the problem it was built to solve is still live. It is: the relation between an eternal God and a temporal revelation is unsettled, and the Ash'ari middle position (eternal inner speech, created expression) is itself a compromise conceding half of the created reading's premise. What has atrophied is the classical Mu'tazilite institutional vehicle, not the argument. The reading should therefore not be labeled a vestige on the strength of the Mu'tazila's disappearance, nor pure coordination on the strength of its own self-description: it coordinates a real interpretive problem and transfers authority in the same motion. It fails the vestige test because the doctrine still has concentrated beneficiaries and concentrated opponents; it satisfies the pure-coordination test only on the reading's own account.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    created_versus_historicist_claim,
    'Is the classical claim that the Qur''an is created (makhlÅ«q) the same constraint as the modern historical-critical claim that the text is humanly authored?',
    'Compare the agent structure: classical Mu''tazilism makes God the creator of the speech and the Prophet its recipient, while modern historicism makes human communities the authors. If the beneficiary and victim sets differ, they are two constraints to be linked rather than merged.',
    'If distinct, this story''s beneficiary set is classical rationalist theologians only, and the modernist seat must be re-derived as a separate constraint with a different directionality.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(created_versus_historicist_claim, conceptual, 'Whether createdness and historical authorship are one claim or two.').

omega_variable(
    suppression_direction_reversal,
    'Is this reading the suppressing arrangement or the suppressed one?',
    'Context-resolved measurement: in Sunni-majority polities after the third century AH the created reading is censured, while in Shi''i, Zaydi and Ibadi polities it is authoritative and censures literalist alternatives. Measure suppression per polity rather than globally.',
    'The directionality of every seat flips with the answer: under Sunni dominance the rationalists are the targets, under Shi''i dominance the literalists are.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(suppression_direction_reversal, empirical, 'Which party bears suppression depends on the polity.').

omega_variable(
    hermeneutic_authority_transfer,
    'Does the created reading actually move interpretive authority to rationalist theologians, or does authority stay with whoever administers the text, whatever their doctrine?',
    'Composition analysis of interpretive offices (qadi, mufti, court theologian, seminary chair) under regimes where the created doctrine is officially authoritative (Buyid, Safavid, Qajar), compared with regimes where it is not.',
    'If authority does not move, the declared beneficiary structure is wrong and the constraint is nearer a vestigial doctrinal marker than an operating transfer.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(hermeneutic_authority_transfer, empirical, 'Whether the doctrine''s authority transfer is real or nominal.').

omega_variable(
    literalist_identity_dependence,
    'Is literalist piety actually dependent on the uncreated doctrine, or does it survive the created doctrine intact?',
    'Comparative study of devotional practice among Shi''i believers, for whom the created doctrine is authoritative, and Sunni literalists: if veneration practices are indistinguishable, the dependence is doctrinal rather than practical.',
    'If piety survives, the declared victim cost for literalist communities is overstated and their directionality should move toward the symmetric midpoint.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(literalist_identity_dependence, empirical, 'Whether literalist identity really requires an uncreated text.').

omega_variable(
    eternal_speech_attribute_framing,
    'Does the created reading deny any eternal speech attribute in God, or does it affirm an eternal attribute expressed in created form?',
    'Read the exact formulations: strict Mu''tazilite denial of a speech attribute versus the Shi''i and later rationalist acceptance of an eternal inner speech (kalÄm nafsÄ«) expressed in a created text. The two framings produce different commitment-system classifications.',
    'If the reading affirms an eternal attribute, it converges with the uncreated sibling on the attribute question while differing on the text''s status, and the reading relation shifts from foreclosure toward influence.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(eternal_speech_attribute_framing, conceptual, 'Whether createdness concerns the speech attribute or only its expression.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(quran_ontological_status__created_reading, 0, 1400).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(qura_tr_t0, quran_ontological_status__created_reading, theater_ratio, 0, 0.08).
narrative_ontology:measurement(qura_tr_t200, quran_ontological_status__created_reading, theater_ratio, 200, 0.16).
narrative_ontology:measurement(qura_tr_t400, quran_ontological_status__created_reading, theater_ratio, 400, 0.24).
narrative_ontology:measurement(qura_tr_t600, quran_ontological_status__created_reading, theater_ratio, 600, 0.3).
narrative_ontology:measurement(qura_tr_t800, quran_ontological_status__created_reading, theater_ratio, 800, 0.27).
narrative_ontology:measurement(qura_tr_t1000, quran_ontological_status__created_reading, theater_ratio, 1000, 0.31).
narrative_ontology:measurement(qura_tr_t1200, quran_ontological_status__created_reading, theater_ratio, 1200, 0.28).
narrative_ontology:measurement(qura_tr_t1400, quran_ontological_status__created_reading, theater_ratio, 1400, 0.25).

% Extraction over time
narrative_ontology:measurement(qura_be_t0, quran_ontological_status__created_reading, base_extractiveness, 0, 0.1).
narrative_ontology:measurement(qura_be_t200, quran_ontological_status__created_reading, base_extractiveness, 200, 0.32).
narrative_ontology:measurement(qura_be_t400, quran_ontological_status__created_reading, base_extractiveness, 400, 0.46).
narrative_ontology:measurement(qura_be_t600, quran_ontological_status__created_reading, base_extractiveness, 600, 0.41).
narrative_ontology:measurement(qura_be_t800, quran_ontological_status__created_reading, base_extractiveness, 800, 0.29).
narrative_ontology:measurement(qura_be_t1000, quran_ontological_status__created_reading, base_extractiveness, 1000, 0.26).
narrative_ontology:measurement(qura_be_t1200, quran_ontological_status__created_reading, base_extractiveness, 1200, 0.33).
narrative_ontology:measurement(qura_be_t1400, quran_ontological_status__created_reading, base_extractiveness, 1400, 0.38).

% Suppression requirement over time
narrative_ontology:measurement(qura_su_t0, quran_ontological_status__created_reading, suppression_requirement, 0, 0.08).
narrative_ontology:measurement(qura_su_t200, quran_ontological_status__created_reading, suppression_requirement, 200, 0.4).
narrative_ontology:measurement(qura_su_t400, quran_ontological_status__created_reading, suppression_requirement, 400, 0.52).
narrative_ontology:measurement(qura_su_t600, quran_ontological_status__created_reading, suppression_requirement, 600, 0.44).
narrative_ontology:measurement(qura_su_t800, quran_ontological_status__created_reading, suppression_requirement, 800, 0.33).
narrative_ontology:measurement(qura_su_t1000, quran_ontological_status__created_reading, suppression_requirement, 1000, 0.3).
narrative_ontology:measurement(qura_su_t1200, quran_ontological_status__created_reading, suppression_requirement, 1200, 0.38).
narrative_ontology:measurement(qura_su_t1400, quran_ontological_status__created_reading, suppression_requirement, 1400, 0.45).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(quran_ontological_status__created_reading, identity_coordination).
narrative_ontology:affects_constraint(quran_ontological_status__created_reading, quran_ontological_status__uncreated_reading).
narrative_ontology:affects_constraint(quran_ontological_status__created_reading, quran_ontological_status__state_enforced_creation_reading).

% DUAL FORMULATION NOTE:
% The kernel quran_ontological_status decomposes into three structurally distinct readings with different epsilon values and different beneficiary sets: the created reading (this story; revelation as a created coordination artifact with rationalist hermeneutic authority), the state-enforced creation reading (the inquisition; coercion added, and a victim set that includes the theologians themselves), and the uncreated reading (revelation as an ontic constraint coeternal with God, with textual fixity grounding juristic authority). They share a kernel but not a constraint: measuring one tells you nothing directly about the others.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

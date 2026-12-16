% ============================================================================
% CONSTRAINT STORY: biblical_source_text__critical_reconstructive_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-26
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_biblical_source_text__critical_reconstructive_reading, []).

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
 *   constraint_id: biblical_source_text__critical_reconstructive_reading
 *   human_readable: Critical-Reconstructive Reading of the Biblical Source Text
 *   domain: religious/academic
 *
 * SUMMARY:
 *   This is the critical-reconstructive reading of the biblical_source_text
 *   kernel: the position that historical recovery of the hypothetical
 *   original text is primary, and that neither structure nor meaning can be
 *   privileged until the textual basis is established. The constraint is the
 *   enterprise of eclectic textual criticism of the Bible and its
 *   institutional apparatus: critical editions, apparatuses, journals,
 *   seminaries, translation contracts. Its genuine coordination function is a
 *   shared textual object across confessional lines; its asymmetric cost
 *   falls on communities whose received texts are reclassified as late
 *   witnesses. The interval spans three centuries, one unit per decade, from
 *   the early manuscript collations to the digital critical editions.
 *
 * KEY AGENTS:
 *   - critical_text_editorial_committees: sets the text and apparatus (institutional/constrained)
 *   - academic_biblical_scholarship: primary beneficiary (organized/mobile) - the reconstructed text is its working object
 *   - textus_receptus_confessional_communities: primary target (organized/identity_locked) - received text demoted
 *   - orthodox_liturgical_tradition: target (institutional/constrained) - Byzantine text demoted, liturgy insulated
 *   - bible_translation_committees: mediating seat (moderate/constrained) - renders the reconstruction for the churches
 *   - lay_bible_readers: excluded (powerless/constrained) - consume translations they cannot check
 *   - ancient_text_bearers: excluded (powerless/trapped) - the dead whose texts are reconstructed
 *   - reception_history_scholars: analytical observer (analytical/analytical)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(biblical_source_text__critical_reconstructive_reading, 0.55).
domain_priors:suppression_score(biblical_source_text__critical_reconstructive_reading, 0.42).
domain_priors:theater_ratio(biblical_source_text__critical_reconstructive_reading, 0.28).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(biblical_source_text__critical_reconstructive_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(biblical_source_text__critical_reconstructive_reading, suppression_requirement, 0.42).
narrative_ontology:constraint_metric(biblical_source_text__critical_reconstructive_reading, theater_ratio, 0.28).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(biblical_source_text__critical_reconstructive_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(biblical_source_text__critical_reconstructive_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(biblical_source_text__critical_reconstructive_reading, tangled_rope).
narrative_ontology:human_readable(biblical_source_text__critical_reconstructive_reading, "Critical-Reconstructive Reading of the Biblical Source Text").
narrative_ontology:topic_domain(biblical_source_text__critical_reconstructive_reading, "religious/academic").

domain_priors:requires_active_enforcement(biblical_source_text__critical_reconstructive_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(biblical_source_text__critical_reconstructive_reading, 'f5aab638-3224-4f50-bb1e-bdfe387ea944').
narrative_ontology:cs_kernel_codification('f5aab638-3224-4f50-bb1e-bdfe387ea944', distributed).
narrative_ontology:cs_authority_grounding('f5aab638-3224-4f50-bb1e-bdfe387ea944', expertise).
narrative_ontology:cs_interpretation_layer_present('f5aab638-3224-4f50-bb1e-bdfe387ea944').
narrative_ontology:cs_reading_relation('f5aab638-3224-4f50-bb1e-bdfe387ea944', biblical_source_text__formal_equivalence_reading, coexists_with).
narrative_ontology:cs_reading_relation('f5aab638-3224-4f50-bb1e-bdfe387ea944', biblical_source_text__dynamic_equivalence_reading, influences).
narrative_ontology:cs_axiom('f5aab638-3224-4f50-bb1e-bdfe387ea944', foundational, text_basis_priority_over_structure_and_meaning).
narrative_ontology:cs_axiom_status(text_basis_priority_over_structure_and_meaning, holdable).
narrative_ontology:cs_axiom_grounding('f5aab638-3224-4f50-bb1e-bdfe387ea944', text_basis_priority_over_structure_and_meaning, instrumental).
narrative_ontology:cs_axiom('f5aab638-3224-4f50-bb1e-bdfe387ea944', foundational, hypothetical_original_recoverable).
narrative_ontology:cs_axiom_status(hypothetical_original_recoverable, holdable).
narrative_ontology:cs_axiom_grounding('f5aab638-3224-4f50-bb1e-bdfe387ea944', hypothetical_original_recoverable, empirically_contingent).
narrative_ontology:cs_reference_frame('f5aab638-3224-4f50-bb1e-bdfe387ea944', recoverable_original_text_consensus).
narrative_ontology:cs_drift_state('f5aab638-3224-4f50-bb1e-bdfe387ea944', contemporary_digital_criticism, gap(axiom_overriding, substantial, true)).
narrative_ontology:cs_created_at('f5aab638-3224-4f50-bb1e-bdfe387ea944', '').
narrative_ontology:cs_kernel_id(biblical_source_text__critical_reconstructive_reading, biblical_source_text).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(biblical_source_text__critical_reconstructive_reading, academic_biblical_scholarship).
narrative_ontology:constraint_victim(biblical_source_text__critical_reconstructive_reading, textus_receptus_confessional_communities).
narrative_ontology:constraint_victim(biblical_source_text__critical_reconstructive_reading, orthodox_liturgical_tradition).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(biblical_source_text__critical_reconstructive_reading, bible_translation_committees).
narrative_ontology:constraint_victim(biblical_source_text__critical_reconstructive_reading, bible_translation_committees).
narrative_ontology:constraint_vindicates(biblical_source_text__critical_reconstructive_reading, no_extant_autograph).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Weigh manuscript witnesses, versions, and patristic citations, and decide which reading goes into the printed text and which into the apparatus. The edition they issue becomes the citation basis for commentaries and the source text for most modern translations. They are bound by their own method: every edition is provisional and must answer to the next witness or collation.
narrative_ontology:constraint_stakeholder(biblical_source_text__critical_reconstructive_reading, critical_text_editorial_committees, agenda_setter,
    institutional, generational, constrained, global).

% Produces and consumes the critical editions: dissertations, commentaries, lexicons, and teaching all assume the reconstructed text as the working object. Careers and institutional standing rest on competence in the method, and scholars can move between subfields and institutions more freely than outsiders can. The guild's standing grows as the received texts' standing shrinks.
narrative_ontology:constraint_stakeholder(biblical_source_text__critical_reconstructive_reading, academic_biblical_scholarship, beneficiary,
    organized, generational, mobile, global).

% Their scripture, preaching, and schools are keyed to the Textus Receptus and its translations. The academy classifies that text as a late witness, so their Bible is described in scholarly literature as a translation of a secondary text. Leaving it would mean leaving a confessional identity, not merely changing a book; they maintain their own churches, colleges, and publishers to keep it.
narrative_ontology:constraint_stakeholder(biblical_source_text__critical_reconstructive_reading, textus_receptus_confessional_communities, payer,
    organized, generational, identity_locked, global).

% Uses the Byzantine textual tradition in liturgy and reads Scripture through the Greek and Slavonic inheritance. Academic reconstruction treats that text as a later stage, so its scholars who engage the academy must reconcile a demoted text with a living liturgy. The liturgy itself is insulated because it does not depend on academic editions, but the church's public text is not the academy's text.
narrative_ontology:constraint_stakeholder(biblical_source_text__critical_reconstructive_reading, orthodox_liturgical_tradition, payer,
    institutional, civilizational, constrained, global).

% Sit between the critical editions and the congregations that read the translations. To be credible in the academy they must translate the reconstructed text; to be credible to their constituencies they must explain where it differs from the received text. Their professional standing depends on handling both, and they can neither ignore the apparatus nor settle it.
narrative_ontology:constraint_stakeholder(biblical_source_text__critical_reconstructive_reading, bible_translation_committees, payer,
    moderate, biographical, constrained, global).
narrative_ontology:stakeholder_secondary_role(biblical_source_text__critical_reconstructive_reading, bible_translation_committees, beneficiary).

% Read translations whose source text they cannot see or check. Footnotes ('other ancient authorities read...') signal that the text before them is one option among several. They have no seat in the editorial process that decides the text, but they live with the uncertainty it produces.
narrative_ontology:constraint_stakeholder(biblical_source_text__critical_reconstructive_reading, lay_bible_readers, excluded,
    powerless, biographical, constrained, local).

% The authors, communities, and scribes who produced and copied the texts being reconstructed. They cannot be consulted; their readings are assigned to strata and their variants to error types. They would contest being assigned readings that no single manuscript contains.
narrative_ontology:constraint_stakeholder(biblical_source_text__critical_reconstructive_reading, ancient_text_bearers, excluded,
    powerless, civilizational, trapped, regional).

% Study how communities receive, resist, and reappropriate the shifting text. They neither produce the editions nor bear their costs, and can compare the confessional and academic receptions from outside both.
narrative_ontology:constraint_stakeholder(biblical_source_text__critical_reconstructive_reading, reception_history_scholars, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(biblical_source_text__critical_reconstructive_reading, academic_biblical_scholarship).
narrative_ontology:fixing_cost_class(biblical_source_text__critical_reconstructive_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides one evidence-based textual object that exegetes and translators across confessional lines can cite in common: instead of each community arguing from its own received text, the eclectic reconstruction and its apparatus let a Catholic, a Protestant, an Orthodox, and a secular philologist compare the same readings against the same witnesses.
% TRANSFER_FUNCTION: Moves epistemic authority, and the practical base text of translations, from received-text communities and their institutions to the academic guild and the editorial committees that produce the critical editions; the associated resources (positions, grants, publication, translation contracts) follow the same gradient.
% ABSENT_VOICES: The ancient authors, communities, and scribes whose texts are reconstructed cannot be consulted; they would contest being assigned readings no manuscript contains. Lay readers of received-text traditions have no seat at the editorial table although their scriptures change with each edition.
% DISAPPEARANCE_RATIONALE: Without this reading, the shared textual object of academic biblical studies disappears: translation committees would split back toward their confessional received texts, the apparatus and its institutions would lose their function, and received-text communities would regain a stable basis. Scholarly work would reorganize around the received texts rather than around a hypothetical original.
% FOUNDING_PROBLEM: The printed received texts disagreed with one another and with the oldest witnesses (papyri, uncials, versions, patristic citations), so translators and exegetes had no defensible answer to which words they were interpreting; the enterprise was founded to recover the earliest recoverable text from the witness evidence.
% FOUNDING_PROBLEM_CORROBORATION: Outside the beneficiary set, Byzantine-priority and Textus Receptus critics agree the textual problem is live while disputing the eclectic method; classical textual critics of other traditions attest that archetype recovery from contaminated witnesses never terminates; new manuscript finds keep supplying evidence. Received-text communities attest the problem is settled by their text, which is a claim about that text's authority rather than about the historical question.
narrative_ontology:disappearance_verdict(biblical_source_text__critical_reconstructive_reading, world_rearranges).
narrative_ontology:founding_problem_status(biblical_source_text__critical_reconstructive_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(biblical_source_text__critical_reconstructive_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(biblical_source_text__critical_reconstructive_reading, 'none', 1).
narrative_ontology:epsilon_provenance(biblical_source_text__critical_reconstructive_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(biblical_source_text__critical_reconstructive_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(biblical_source_text__critical_reconstructive_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(biblical_source_text__critical_reconstructive_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   I read the arrangement as a tangled rope: a real coordination function (a shared, evidence-based textual object) and real asymmetric extraction (the confessional destabilization) run through the same apparatus, and the arrangement is held by active institutional enforcement (publication gatekeeping, hiring, accreditation, translation contracts) rather than by the participants' agreement alone. The metrics are authored independently of that claim. Extractiveness 0.55: the enterprise's costs are substantial but concentrated on communities that did not ask for it. Suppression 0.42: institutional, not coercive - nobody is jailed, but credentials, jobs, and publishing depend on working within the critical text. Theater ratio 0.28: the philological work is genuine, but some apparatus elaboration and edition churn is performative. Accessibility collapse 0.45: alternatives persist and are used by millions, so understanding the constraint does not close them off. Resistance 0.6: received-text communities actively contest the method. The measurement series share one grid (0, 6, 12, 18, 24, 30) and their final values equal the base properties: extraction rises as the critical text becomes the translation default, suppression rises as academic gatekeeping institutionalizes, and theater rises modestly as the apparatus grows.
 *
 * PERSPECTIVAL GAP:
 *   From the editorial and academic seats the same structure reads as a coordination problem solved: someone must collate the witnesses, and the honest answer is a provisional text with an apparatus. From the received-text seats it reads as an authority grab dressed as neutral philology: their scripture is reclassified by people who do not use it. The engine computes each seat's type from the structural data; this story does not adjudicate between the readings.
 *
 * DIRECTIONALITY LOGIC:
 *   Academic biblical scholarship is declared beneficiary with mobile exit: the method is its product, its costs are professional, and its members can change institutions and subfields. The Textus Receptus communities and the Orthodox tradition are declared victims; the former are identity_locked (the text is constitutive of the confessional identity), the latter constrained (institutionally independent but academically entangled). Translation committees sit near symmetric: they gain scholarly legitimacy and bear the cost of mediating the apparatus to the churches. Lay readers and the ancient text bearers are excluded from the editorial conversation; reception historians observe.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification keeps the story from collapsing into either half. Read only through coordination, it is a rope: everyone gains from a shared text. Read only through the confessional costs, it is a snare: a guild drawing authority from communities it does not answer to. Tangled rope holds both, because the same apparatus produces both. The piton risk is in the apparatus's maintenance: edition churn and apparatus elaboration can become performative, but the theater ratio stays below the level at which the function would be mostly theater. The mandatrophy question is whether the founding problem (a late, contested received text) stays live as new witnesses arrive; I answer live, with the 'initial text' drift recorded in the drift_state and the omegas.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This constraint is one reading of the biblical_source_text kernel. Where is the disagreement with the sibling readings located, and what would a sibling reading change structurally?',
    'Compare the three readings'' constraint stories: formal_equivalence_reading makes source structure primary, dynamic_equivalence_reading makes communicative effect primary, and this reading makes the recovered text basis prior to both. The comparison is structural, not a vote.',
    'If the siblings are right that translation can legitimately begin from a received text and prioritize structure or effect, this reading''s authority claim (that no structure or meaning can be adjudicated first) is overstated.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Where this reading sits in the biblical_source_text kernel and what the siblings would change.').

omega_variable(
    hypothetical_original_ontic_status,
    'Is the reconstructed original text a real object being recovered, or a heuristic construct (an ''initial text'') that the method produces?',
    'Whether independent lines of evidence (new manuscript discoveries, patristic citations, versions) converge on stable readings across editions, or whether each edition''s text shifts with method changes.',
    'If heuristic, the constraint''s authority claim weakens: the ''textual basis'' is an artifact of the method, so its priority over structure and meaning is conditional. If real, the priority is well-grounded.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(hypothetical_original_ontic_status, conceptual, 'Whether the hypothetical original is recovered or constructed.').

omega_variable(
    confessional_cost_imputation,
    'Is the destabilization of confessional communities a cost imposed by the critical-reconstructive reading, or an internal adjustment those communities make when they encounter it?',
    'Trace the concrete mechanisms: whether seminaries, publishers, and accreditors require the critical text; whether received-text communities lose institutional standing or employment; whether lay readers'' texts actually change.',
    'If imposed through institutional requirement, the extraction is structural and the tangled-rope reading holds. If purely self-imposed, the confessional cost is not extraction by this constraint and the reading is closer to rope.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(confessional_cost_imputation, empirical, 'Whether the confessional cost is imposed by institutions or internally borne.').

omega_variable(
    academic_beneficiary_purity,
    'Is academic biblical scholarship a pure beneficiary, or is it itself extracted from by the apparatus (career pressure to produce reconstructions, publish, and conform)?',
    'Examine hiring, tenure, and publication patterns: whether scholars defending received texts are marginalized, and whether the apparatus''s demands outrun its epistemic returns.',
    'If the guild is itself a target, its directionality moves toward symmetric and the beneficiary set needs a secondary seat.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(academic_beneficiary_purity, empirical, 'Whether the guild is purely subsidized or also extracted from.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(biblical_source_text__critical_reconstructive_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(bibl_tr_t0, biblical_source_text__critical_reconstructive_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement(bibl_tr_t6, biblical_source_text__critical_reconstructive_reading, theater_ratio, 6, 0.14).
narrative_ontology:measurement(bibl_tr_t12, biblical_source_text__critical_reconstructive_reading, theater_ratio, 12, 0.18).
narrative_ontology:measurement(bibl_tr_t18, biblical_source_text__critical_reconstructive_reading, theater_ratio, 18, 0.22).
narrative_ontology:measurement(bibl_tr_t24, biblical_source_text__critical_reconstructive_reading, theater_ratio, 24, 0.25).
narrative_ontology:measurement(bibl_tr_t30, biblical_source_text__critical_reconstructive_reading, theater_ratio, 30, 0.28).

% Extraction over time
narrative_ontology:measurement(bibl_be_t0, biblical_source_text__critical_reconstructive_reading, base_extractiveness, 0, 0.22).
narrative_ontology:measurement(bibl_be_t6, biblical_source_text__critical_reconstructive_reading, base_extractiveness, 6, 0.32).
narrative_ontology:measurement(bibl_be_t12, biblical_source_text__critical_reconstructive_reading, base_extractiveness, 12, 0.42).
narrative_ontology:measurement(bibl_be_t18, biblical_source_text__critical_reconstructive_reading, base_extractiveness, 18, 0.48).
narrative_ontology:measurement(bibl_be_t24, biblical_source_text__critical_reconstructive_reading, base_extractiveness, 24, 0.52).
narrative_ontology:measurement(bibl_be_t30, biblical_source_text__critical_reconstructive_reading, base_extractiveness, 30, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(bibl_su_t0, biblical_source_text__critical_reconstructive_reading, suppression_requirement, 0, 0.12).
narrative_ontology:measurement(bibl_su_t6, biblical_source_text__critical_reconstructive_reading, suppression_requirement, 6, 0.18).
narrative_ontology:measurement(bibl_su_t12, biblical_source_text__critical_reconstructive_reading, suppression_requirement, 12, 0.26).
narrative_ontology:measurement(bibl_su_t18, biblical_source_text__critical_reconstructive_reading, suppression_requirement, 18, 0.33).
narrative_ontology:measurement(bibl_su_t24, biblical_source_text__critical_reconstructive_reading, suppression_requirement, 24, 0.38).
narrative_ontology:measurement(bibl_su_t30, biblical_source_text__critical_reconstructive_reading, suppression_requirement, 30, 0.42).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(biblical_source_text__critical_reconstructive_reading, information_standard).
narrative_ontology:affects_constraint(biblical_source_text__critical_reconstructive_reading, biblical_source_text__formal_equivalence_reading).
narrative_ontology:affects_constraint(biblical_source_text__critical_reconstructive_reading, biblical_source_text__dynamic_equivalence_reading).

% DUAL FORMULATION NOTE:
% The biblical_source_text kernel decomposes into three readings: this critical-reconstructive reading, which fixes the source text, and the formal-equivalence and dynamic-equivalence readings, which disagree about how to render it. This reading is upstream of both because it defines the object they translate; its extractiveness is authored for the reconstruction enterprise, not for any translation strategy.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

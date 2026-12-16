% ============================================================================
% CONSTRAINT STORY: correct_latin__hybrid_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-10-17
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_correct_latin__hybrid_reading, []).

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
 *   constraint_id: correct_latin__hybrid_reading
 *   human_readable: Correct Latin as Transmitted Classical Form under Evidence-Bounded Correction (Hybrid Reading)
 *   domain: humanities/philology/intellectual_history
 *
 * SUMMARY:
 *   Correct Latin, in this reading, is neither recovered across the ruins of
 *   the Middle Ages nor simply whatever the Middle Ages made of the language:
 *   it is the classical form as actually carried by medieval copying,
 *   teaching, and composition, corrected where the textual evidence warrants.
 *   The grammatical core is treated as genuinely transmitted; orthography and
 *   vocabulary are the fields where reform is authorized, and reform is
 *   corrective adjustment rather than full reoccupation. The seat that
 *   administers the standard is the critical editor, backed by the curriculum
 *   institutions that reproduce it. The seats that bear it are the medieval
 *   Latinists whose material is graded as deviant, the students who must
 *   acquire the norm, and the living Latin community whose usage the norm
 *   enables and polices at once. The medieval transmission chain, whose labor
 *   is the only reason the classical corpus exists, sits outside the
 *   conversation as evidence.
 *
 * KEY AGENTS:
 *   - classical_textual_editors: agenda setter (institutional/constrained) â collate witnesses and constitute the text; their editions define correct Latin for each author
 *   - classical_curriculum_institutions: agenda setter (institutional/constrained) â teach and certify the norm; reproduce the standard and its credential
 *   - medieval_latin_scholars: payer (moderate/constrained) â study a millennium of Latin that the standard grades as deviant
 *   - latin_students: payer (powerless/constrained) â acquire the norm under examination; exit means abandoning the credential
 *   - living_latin_community: payer (moderate/mobile) â use Latin actively; the standard enables and polices them at once
 *   - ecclesiastical_latin_users: beneficiary and payer (institutional/identity_locked) â maintain a living post-classical Latin that the standard both legitimizes and corrects
 *   - medieval_transmission_chain: excluded (powerless/trapped) â the scribes and teachers who preserved the corpus and whose choices are filtered as noise
 *   - philology_historians: observer (analytical/analytical) â study how the boundary between transmission and corruption was drawn and moved
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(correct_latin__hybrid_reading, 0.46).
domain_priors:suppression_score(correct_latin__hybrid_reading, 0.42).
domain_priors:theater_ratio(correct_latin__hybrid_reading, 0.28).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(correct_latin__hybrid_reading, extractiveness, 0.46).
narrative_ontology:constraint_metric(correct_latin__hybrid_reading, suppression_requirement, 0.42).
narrative_ontology:constraint_metric(correct_latin__hybrid_reading, theater_ratio, 0.28).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(correct_latin__hybrid_reading, accessibility_collapse, 0.38).
narrative_ontology:constraint_metric(correct_latin__hybrid_reading, resistance, 0.44).

% --- Constraint claim ---
narrative_ontology:constraint_claim(correct_latin__hybrid_reading, tangled_rope).
narrative_ontology:human_readable(correct_latin__hybrid_reading, "Correct Latin as Transmitted Classical Form under Evidence-Bounded Correction (Hybrid Reading)").
narrative_ontology:topic_domain(correct_latin__hybrid_reading, "humanities/philology/intellectual_history").

domain_priors:requires_active_enforcement(correct_latin__hybrid_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(correct_latin__hybrid_reading, '75e8e44b-ff0d-4c9e-ae90-bc9ee7d9246c').
narrative_ontology:cs_kernel_codification('75e8e44b-ff0d-4c9e-ae90-bc9ee7d9246c', fixed_text).
narrative_ontology:cs_authority_grounding('75e8e44b-ff0d-4c9e-ae90-bc9ee7d9246c', expertise).
narrative_ontology:cs_interpretation_layer_present('75e8e44b-ff0d-4c9e-ae90-bc9ee7d9246c').
narrative_ontology:cs_reading_relation('75e8e44b-ff0d-4c9e-ae90-bc9ee7d9246c', correct_latin__continuity_reading, influences).
narrative_ontology:cs_reading_relation('75e8e44b-ff0d-4c9e-ae90-bc9ee7d9246c', correct_latin__discontinuity_reading, coexists_with).
narrative_ontology:cs_axiom('75e8e44b-ff0d-4c9e-ae90-bc9ee7d9246c', foundational, transmitted_grammar_is_baseline_legitimate).
narrative_ontology:cs_axiom_status(transmitted_grammar_is_baseline_legitimate, holdable).
narrative_ontology:cs_axiom_grounding('75e8e44b-ff0d-4c9e-ae90-bc9ee7d9246c', transmitted_grammar_is_baseline_legitimate, empirically_contingent).
narrative_ontology:cs_axiom('75e8e44b-ff0d-4c9e-ae90-bc9ee7d9246c', foundational, evidence_bounded_targeted_correction).
narrative_ontology:cs_axiom_status(evidence_bounded_targeted_correction, holdable).
narrative_ontology:cs_axiom_grounding('75e8e44b-ff0d-4c9e-ae90-bc9ee7d9246c', evidence_bounded_targeted_correction, conventional).
narrative_ontology:cs_reference_frame('75e8e44b-ff0d-4c9e-ae90-bc9ee7d9246c', transmitted_classical_norm).
narrative_ontology:cs_drift_state('75e8e44b-ff0d-4c9e-ae90-bc9ee7d9246c', contemporary_digital_philology, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('75e8e44b-ff0d-4c9e-ae90-bc9ee7d9246c', '').
narrative_ontology:cs_kernel_id(correct_latin__hybrid_reading, correct_latin).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(correct_latin__hybrid_reading, classical_textual_editors).
narrative_ontology:constraint_beneficiary(correct_latin__hybrid_reading, classical_curriculum_institutions).
narrative_ontology:constraint_victim(correct_latin__hybrid_reading, medieval_latin_scholars).
narrative_ontology:constraint_victim(correct_latin__hybrid_reading, latin_students).
narrative_ontology:constraint_victim(correct_latin__hybrid_reading, living_latin_community).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(correct_latin__hybrid_reading, ecclesiastical_latin_users).
narrative_ontology:constraint_victim(correct_latin__hybrid_reading, ecclesiastical_latin_users).
narrative_ontology:constraint_vindicates(correct_latin__hybrid_reading, transmitted_text_is_evidence).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Collate the manuscripts, weigh the witnesses, and constitute the printed text of each classical author. Their editions are the operative definition of correct Latin for that author: a reading they print is transmitted, a reading they reject is corruption. Their authority rests on competence in both classical usage and the medieval transmission, and their standing depends on continuing to exercise the corrective jurisdiction.
narrative_ontology:constraint_stakeholder(correct_latin__hybrid_reading, classical_textual_editors, agenda_setter,
    institutional, generational, constrained, global).

% Schools, universities, and examining bodies that teach the classical norm, set the grammar and vocabulary to be acquired, and certify who knows Latin. They reproduce the standard and distribute its credential, and they are not free to teach a different Latin without devaluing the credential they sell.
narrative_ontology:constraint_stakeholder(correct_latin__hybrid_reading, classical_curriculum_institutions, agenda_setter,
    institutional, generational, constrained, national).

% Study a millennium of Latin prose and verse that the standard classifies as deviant. They must argue that their material is Latin worth reading while the norm used to grade it is the classical one, and their disciplinary standing is lower than that of classicists. Their work depends on the same editions that filter the transmission they study.
narrative_ontology:constraint_stakeholder(correct_latin__hybrid_reading, medieval_latin_scholars, payer,
    moderate, biographical, constrained, continental).

% Acquire the normative standard over years of instruction and are graded against it. They rarely see the manuscripts the standard corrects, and they meet medieval texts, when they meet them at all, as examples of bad Latin. Exit means abandoning the credential, not choosing a different Latin.
narrative_ontology:constraint_stakeholder(correct_latin__hybrid_reading, latin_students, payer,
    powerless, biographical, constrained, national).

% Speak and write Latin actively, often with a broad canon that includes medieval and neo-Latin texts. The standard gives them a common target and polices their usage at once. They can leave its discipline more easily than students can, but leaving costs them intelligibility with the classical community.
narrative_ontology:constraint_stakeholder(correct_latin__hybrid_reading, living_latin_community, payer,
    moderate, biographical, mobile, global).

% Maintain a living post-classical Latin in liturgy and official documents. They collect the prestige of Latin's continuity while their own register is exactly what the classical standard marks as post-classical, so the standard both legitimizes and corrects them. The language carries their institutional identity, which makes exit unthinkable rather than merely costly.
narrative_ontology:constraint_stakeholder(correct_latin__hybrid_reading, ecclesiastical_latin_users, beneficiary,
    institutional, generational, identity_locked, global).
narrative_ontology:stakeholder_secondary_role(correct_latin__hybrid_reading, ecclesiastical_latin_users, payer).

% The scribes, compilers, glossators, and teachers who copied and taught the classical texts across a millennium. They are the sole channel by which those texts exist, and their orthographic and lexical choices are what the standard filters out. They have no seat in the adjudication: their testimony enters as data to be weighed, never as an argument to be answered.
narrative_ontology:constraint_stakeholder(correct_latin__hybrid_reading, medieval_transmission_chain, excluded,
    powerless, generational, trapped, regional).

% Study how the standard was made: which corrections were accepted, which were resisted, and how the boundary between transmission and corruption moved over time. They take no share of the extraction and bear no cost from it; their function is to make the arrangement's history legible.
narrative_ontology:constraint_stakeholder(correct_latin__hybrid_reading, philology_historians, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(correct_latin__hybrid_reading, classical_textual_editors).
narrative_ontology:fixing_cost_class(correct_latin__hybrid_reading, cheap).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Supplies a shared normative standard for a language that has had no native speakers for centuries: a common reference against which editors, teachers, and readers can agree what a manuscript says, what a word means, and whether two texts are the same text. Without a standard, a corpus transmitted through a thousand years of copying has no criterion for preferring one witness to another.
% TRANSFER_FUNCTION: Moves adjudicative authority over correctness from the transmitted tradition to the credentialled philologists who weigh it, and moves the labor of reproducing the norm onto students and specialists. Cultural capital flows toward the classical curriculum and the editorial establishment, and the burden of proof falls on any non-classical form.
% ABSENT_VOICES: The medieval scribes, compilers, and teachers would object that their Latin is grammatical, that their copies are the evidence rather than the noise, and that the classical texts exist only because they were copied. They are absent because they are dead, and because the evidentiary frame admits their testimony only as data to be weighed, never as an argument to be answered. Living Latin speakers and medieval Latinists sit at the edge of the conversation with little adjudicative weight.
% DISAPPEARANCE_RATIONALE: If the standard vanished overnight, critical editions would lose the criterion that decides between witnesses, the school curriculum would lose its target, and the boundary between Latin and its medieval continuation would have to be redrawn. The classical texts would still exist, but the arrangement that decides what they say, who is qualified to say it, and which forms count as Latin would reorganize around a different principle.
% FOUNDING_PROBLEM: Once Latin was no one's native language yet remained the medium of law, liturgy, and learning for a millennium, a normative standard was needed to keep a two-thousand-year textual record mutually intelligible and to recover classical texts that survive only in medieval copies.
% FOUNDING_PROBLEM_CORROBORATION: The classical editorial establishment, which benefits from the standard, attests that the problem of textual accuracy is still live and that only the classical norm can serve it. Medieval Latin scholars and living Latin users, who bear the standard's costs, attest that intelligibility was achieved and maintained inside the medieval tradition and that the communicative problem was solved before the humanist reform. Independent corroboration comes from editorial practice itself: medieval copies are edited successfully by criteria that do not require classicizing them. No party outside the dispute attests that the two accounts can be reconciled.
narrative_ontology:disappearance_verdict(correct_latin__hybrid_reading, world_rearranges).
narrative_ontology:founding_problem_status(correct_latin__hybrid_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(correct_latin__hybrid_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(correct_latin__hybrid_reading, 'none', 1).
narrative_ontology:epsilon_provenance(correct_latin__hybrid_reading, 0.46, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(correct_latin__hybrid_reading_tests).
:- end_tests(correct_latin__hybrid_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored moderate (0.46): the standard coordinates a real interpretive need, since a corpus spanning two millennia has no criterion for preferring one witness to another without a norm, while it concentrates adjudicative authority in a credentialled few. Suppression (0.42) is the soft pressure of editions, curricula, and examinations rather than physical coercion. Theater (0.28) is the display layer of the apparatus criticus and the citation ritual: real, not dominant. Accessibility collapse (0.38) is low because the alternatives stay live: medieval Latin is a professional field and living Latin is a practice. Resistance (0.44) is the pushback from medievalists and active users. The temporal series runs on one shared grid of eight points from 1400 to 2020, and every tracked metric is authored at every point: extractiveness and suppression rise with the humanist and nineteenth-century consolidation of the classical norm and recede partially as medieval Latin becomes a field of its own, while the theater ratio peaks late with the fully institutionalized apparatus.
 *
 * PERSPECTIVAL GAP:
 *   From the editors' seat the arrangement is a coordination achievement: without a normative standard the corpus would be a heap of divergent copies. From the medievalists' seat the same arrangement is a hierarchy of legitimacy in which a millennium of competent Latin is treated as an error term. From the students' seat it is a gate. From the ecclesiastical seat it is both an inheritance and a correction. The engine computes these divergences from the structural data; the authored claim does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   The editors and the curriculum institutions are structural beneficiaries: they administer the standard and their authority is constituted by the corrective jurisdiction it grants, so their directionality sits near the beneficiary end. Medieval Latinists, students, and living Latin users are targets: they bear the transfer of authority and labor with constrained or costly exits, so their directionality sits toward the target end. The ecclesiastical users are a dual seat: they collect the prestige of Latin's continuity while their register is precisely what the standard marks as post-classical, and identity-locked exit holds them near the middle rather than at either pole. The transmission chain is excluded rather than coordinated: it has no exit because it is dead, and its testimony enters only as data.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification problem is to avoid two mislabels. Calling this a pure rope would accept the coordination story and ignore that corrective jurisdiction is asymmetric: the people whose labor preserved the corpus do not sit in the seat that decides what the corpus says. Calling it a pure snare would ignore that a shared standard genuinely solves an intelligibility problem and that the correction valve is real rather than theatrical. Tangled rope records both at once: coordinated and extracted through the same structure, held in place by active enforcement in editions and curricula. The receipt surface explains why the arrangement survives reform: the gains accrue to the editorial seat, yet fixing is cheap because each accepted correction re-establishes the classical target, so local reform renews the frame instead of dissolving it.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement among readings of this kernel located: in the evidentiary status of the medieval transmission, or in the authority of the classical target?',
    'Compare the structural deltas of the sibling readings: the continuity reading assigns the standard to living practice, the discontinuity reading to the ancient witnesses, and this reading splits it between transmitted grammar and evidence-bounded correction.',
    'If the disagreement is located in the transmission''s evidentiary status, the sibling readings differ mainly in victim set and suppression; if it is located in the classical target''s authority, they differ in authority grounding and in claimed type.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Location of the kernel disagreement and its classification consequences for the sibling readings.').

omega_variable(
    evidentiary_asymmetry,
    'Is textual evidence a neutral arbiter between classical and medieval forms, or does the evidentiary frame privilege classical-era witnesses by construction?',
    'Stemmatic and contamination analysis of witnesses treated as classical; comparison of printed classical readings against their actual manuscript support.',
    'If the frame is asymmetric, the measured extractiveness is understated and the hybrid reading''s corrective clause operates as a softer form of the discontinuity program.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(evidentiary_asymmetry, empirical, 'Whether textual evidence neutrally adjudicates or privileges classical witnesses.').

omega_variable(
    medieval_legitimacy_threshold,
    'How much of medieval Latin is legitimate register rather than error? The reading grants partial legitimacy without fixing a threshold.',
    'Linguistic description of medieval Latin as a register system, comparison of its grammar against the classical core, and editorial practice that prints transmitted readings where the codex is the only witness.',
    'A low threshold collapses this reading toward discontinuity; a high threshold collapses it toward continuity.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(medieval_legitimacy_threshold, conceptual, 'The unspecified threshold of medieval legitimacy.').

omega_variable(
    authority_grounding_ambiguity,
    'Is the authority that adjudicates correct Latin grounded in demonstrated expertise in textual criticism, or in lineage with the classical tradition?',
    'Observe how disputes are actually settled: by collation and argument from witnesses, or by appeal to the continuity of the canon.',
    'Under expertise grounding the interpretation layer is a peer community and drift is absorbed by method; under lineage grounding drift is absorbed by the chain of transmission and the suppression profile rises.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(authority_grounding_ambiguity, conceptual, 'Alternative framings of the authority grounding this reading declares as expertise.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(correct_latin__hybrid_reading, 1400, 2020).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(corr_tr_t1400, correct_latin__hybrid_reading, theater_ratio, 1400, 0.12).
narrative_ontology:measurement(corr_tr_t1500, correct_latin__hybrid_reading, theater_ratio, 1500, 0.2).
narrative_ontology:measurement(corr_tr_t1600, correct_latin__hybrid_reading, theater_ratio, 1600, 0.26).
narrative_ontology:measurement(corr_tr_t1700, correct_latin__hybrid_reading, theater_ratio, 1700, 0.3).
narrative_ontology:measurement(corr_tr_t1800, correct_latin__hybrid_reading, theater_ratio, 1800, 0.34).
narrative_ontology:measurement(corr_tr_t1900, correct_latin__hybrid_reading, theater_ratio, 1900, 0.36).
narrative_ontology:measurement(corr_tr_t1960, correct_latin__hybrid_reading, theater_ratio, 1960, 0.3).
narrative_ontology:measurement(corr_tr_t2020, correct_latin__hybrid_reading, theater_ratio, 2020, 0.28).

% Extraction over time
narrative_ontology:measurement(corr_be_t1400, correct_latin__hybrid_reading, base_extractiveness, 1400, 0.32).
narrative_ontology:measurement(corr_be_t1500, correct_latin__hybrid_reading, base_extractiveness, 1500, 0.45).
narrative_ontology:measurement(corr_be_t1600, correct_latin__hybrid_reading, base_extractiveness, 1600, 0.55).
narrative_ontology:measurement(corr_be_t1700, correct_latin__hybrid_reading, base_extractiveness, 1700, 0.58).
narrative_ontology:measurement(corr_be_t1800, correct_latin__hybrid_reading, base_extractiveness, 1800, 0.62).
narrative_ontology:measurement(corr_be_t1900, correct_latin__hybrid_reading, base_extractiveness, 1900, 0.6).
narrative_ontology:measurement(corr_be_t1960, correct_latin__hybrid_reading, base_extractiveness, 1960, 0.52).
narrative_ontology:measurement(corr_be_t2020, correct_latin__hybrid_reading, base_extractiveness, 2020, 0.46).

% Suppression requirement over time
narrative_ontology:measurement(corr_su_t1400, correct_latin__hybrid_reading, suppression_requirement, 1400, 0.2).
narrative_ontology:measurement(corr_su_t1500, correct_latin__hybrid_reading, suppression_requirement, 1500, 0.35).
narrative_ontology:measurement(corr_su_t1600, correct_latin__hybrid_reading, suppression_requirement, 1600, 0.48).
narrative_ontology:measurement(corr_su_t1700, correct_latin__hybrid_reading, suppression_requirement, 1700, 0.52).
narrative_ontology:measurement(corr_su_t1800, correct_latin__hybrid_reading, suppression_requirement, 1800, 0.58).
narrative_ontology:measurement(corr_su_t1900, correct_latin__hybrid_reading, suppression_requirement, 1900, 0.6).
narrative_ontology:measurement(corr_su_t1960, correct_latin__hybrid_reading, suppression_requirement, 1960, 0.48).
narrative_ontology:measurement(corr_su_t2020, correct_latin__hybrid_reading, suppression_requirement, 2020, 0.42).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(correct_latin__hybrid_reading, information_standard).
narrative_ontology:affects_constraint(correct_latin__hybrid_reading, correct_latin__continuity_reading).
narrative_ontology:affects_constraint(correct_latin__hybrid_reading, correct_latin__discontinuity_reading).

% DUAL FORMULATION NOTE:
% The natural-language label 'correct Latin' covers structurally distinct claims, so the kernel is decomposed into three readings. The continuity reading authors extraction against a standard located in practice; the discontinuity reading against a standard located in the ancient witnesses; this hybrid reading against a standard split between transmitted grammar and evidence-bounded correction. Each has its own extractiveness, its own beneficiary and victim sets, and its own claimed type. They are linked as a family rather than merged into one story with a measurement parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

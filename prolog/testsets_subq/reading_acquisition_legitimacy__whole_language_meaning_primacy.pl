% ============================================================================
% CONSTRAINT STORY: reading_acquisition_legitimacy__whole_language_meaning_primacy
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_reading_acquisition_legitimacy__whole_language_meaning_primacy, []).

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
 *   constraint_id: reading_acquisition_legitimacy__whole_language_meaning_primacy
 *   human_readable: Whole-Language Meaning-Primacy Regime in Early Literacy Instruction
 *   domain: education/cognitive_science/literacy_pedagogy
 *
 * SUMMARY:
 *   The meaning-primacy reading holds that reading is meaning-making and that
 *   legitimate instruction immerses children in authentic literature, with
 *   decoding expected to emerge from meaningful engagement; teachers
 *   facilitate, assess by running records, and support struggling readers
 *   individually through guided reading. Institutionally the reading became
 *   the default of Anglophone teacher education and primary classrooms from
 *   the late 1970s through the 1990s, administered by a professional
 *   apparatus of teacher-educators, coaches, leveled-book and assessment
 *   publishing, and observational assessment. It is not a single classroom
 *   technique but an authority structure: it decides what counts as a
 *   legitimate reading lesson, a legitimate assessment, and a legitimate
 *   teacher. Its coordination function is real (comprehension, literature,
 *   formative observation, professional coherence); its asymmetric costs fall
 *   on children who do not bring code knowledge from home and on their
 *   families. The constraint is contested: since 2000 its central empirical
 *   premise has been challenged, and since 2019 state policy has moved
 *   against it.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(reading_acquisition_legitimacy__whole_language_meaning_primacy, 0.58).
domain_priors:suppression_score(reading_acquisition_legitimacy__whole_language_meaning_primacy, 0.4).
domain_priors:theater_ratio(reading_acquisition_legitimacy__whole_language_meaning_primacy, 0.48).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(reading_acquisition_legitimacy__whole_language_meaning_primacy, extractiveness, 0.58).
narrative_ontology:constraint_metric(reading_acquisition_legitimacy__whole_language_meaning_primacy, suppression_requirement, 0.4).
narrative_ontology:constraint_metric(reading_acquisition_legitimacy__whole_language_meaning_primacy, theater_ratio, 0.48).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(reading_acquisition_legitimacy__whole_language_meaning_primacy, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(reading_acquisition_legitimacy__whole_language_meaning_primacy, resistance, 0.65).

% --- Constraint claim ---
narrative_ontology:constraint_claim(reading_acquisition_legitimacy__whole_language_meaning_primacy, tangled_rope).
narrative_ontology:human_readable(reading_acquisition_legitimacy__whole_language_meaning_primacy, "Whole-Language Meaning-Primacy Regime in Early Literacy Instruction").
narrative_ontology:topic_domain(reading_acquisition_legitimacy__whole_language_meaning_primacy, "education/cognitive_science/literacy_pedagogy").

domain_priors:requires_active_enforcement(reading_acquisition_legitimacy__whole_language_meaning_primacy).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(reading_acquisition_legitimacy__whole_language_meaning_primacy, '565f1000-2d01-496a-8979-d9a95c714292').
narrative_ontology:cs_kernel_codification('565f1000-2d01-496a-8979-d9a95c714292', distributed).
narrative_ontology:cs_authority_grounding('565f1000-2d01-496a-8979-d9a95c714292', practice).
narrative_ontology:cs_interpretation_layer_present('565f1000-2d01-496a-8979-d9a95c714292').
narrative_ontology:cs_reading_relation('565f1000-2d01-496a-8979-d9a95c714292', reading_acquisition_legitimacy__phonics_decoding_primacy, forecloses).
narrative_ontology:cs_reading_relation('565f1000-2d01-496a-8979-d9a95c714292', reading_acquisition_legitimacy__balanced_literacy_integration, coexists_with).
narrative_ontology:cs_reading_relation('565f1000-2d01-496a-8979-d9a95c714292', reading_acquisition_legitimacy__structured_literacy_remediation, influences).
narrative_ontology:cs_axiom('565f1000-2d01-496a-8979-d9a95c714292', foundational, decoding_emerges_from_meaningful_text_engagement).
narrative_ontology:cs_axiom_status(decoding_emerges_from_meaningful_text_engagement, holdable).
narrative_ontology:cs_axiom_grounding('565f1000-2d01-496a-8979-d9a95c714292', decoding_emerges_from_meaningful_text_engagement, empirically_contingent).
narrative_ontology:cs_axiom('565f1000-2d01-496a-8979-d9a95c714292', foundational, teacher_observation_authorizes_method).
narrative_ontology:cs_axiom_status(teacher_observation_authorizes_method, holdable).
narrative_ontology:cs_axiom_grounding('565f1000-2d01-496a-8979-d9a95c714292', teacher_observation_authorizes_method, instrumental).
narrative_ontology:cs_reference_frame('565f1000-2d01-496a-8979-d9a95c714292', meaning_first_authentic_text_frame).
narrative_ontology:cs_drift_state('565f1000-2d01-496a-8979-d9a95c714292', science_of_reading_era, gap(axiom_overriding, substantial, true)).
narrative_ontology:cs_created_at('565f1000-2d01-496a-8979-d9a95c714292', '').
narrative_ontology:cs_kernel_id(reading_acquisition_legitimacy__whole_language_meaning_primacy, reading_acquisition_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(reading_acquisition_legitimacy__whole_language_meaning_primacy, literacy_teacher_educators).
narrative_ontology:constraint_beneficiary(reading_acquisition_legitimacy__whole_language_meaning_primacy, literacy_curriculum_publishers).
narrative_ontology:constraint_victim(reading_acquisition_legitimacy__whole_language_meaning_primacy, children_with_dyslexia).
narrative_ontology:constraint_victim(reading_acquisition_legitimacy__whole_language_meaning_primacy, low_income_early_readers).
narrative_ontology:constraint_victim(reading_acquisition_legitimacy__whole_language_meaning_primacy, parents_of_struggling_readers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(reading_acquisition_legitimacy__whole_language_meaning_primacy, early_grades_classroom_teachers).
narrative_ontology:constraint_vindicates(reading_acquisition_legitimacy__whole_language_meaning_primacy, comprehension_as_the_aim_of_reading).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Train and credential reading teachers: they own the course sequences, the practicum placements, and the hiring decisions in literacy departments. They do not sell a product so much as confer legitimacy, and a method becomes research-based when their programs adopt it. Their relationship to the method is fused with professional identity: the doctrine is the self they were trained into, so revision tends to arrive as re-labeling rather than repudiation.
narrative_ontology:constraint_stakeholder(reading_acquisition_legitimacy__whole_language_meaning_primacy, literacy_teacher_educators, agenda_setter,
    organized, generational, identity_locked, national).

% Sell leveled-text libraries, running-record and assessment kits, guided-reading curricula, and professional development tied to meaning-first instruction. Revenue flows to them from district budgets and from teachers' own purchases. They do not author the doctrine, and leaving it is easy: when the doctrine is renamed or a mandate arrives, they re-brand the product line and keep the market.
narrative_ontology:constraint_stakeholder(reading_acquisition_legitimacy__whole_language_meaning_primacy, literacy_curriculum_publishers, beneficiary,
    organized, biographical, mobile, national).

% Deliver the reading block: read aloud, confer, take running records, group children by level. They administer the method because they were trained in it and are evaluated on its practices, and they also carry its costs in workload and in blame for children who do not learn. Many see the child who is not cracking the code and lack sanctioned tools to help; exit means retraining or leaving the classroom.
narrative_ontology:constraint_stakeholder(reading_acquisition_legitimacy__whole_language_meaning_primacy, early_grades_classroom_teachers, agenda_setter,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(reading_acquisition_legitimacy__whole_language_meaning_primacy, early_grades_classroom_teachers, payer).

% Spend years in leveled reading groups while their decoding does not improve. The method asks them to use meaning and context to identify words, which carries them until texts get harder. They cannot choose another method, cannot articulate what is wrong, and are often told they are unmotivated or immature. Their families may eventually buy tutoring or fight for services, but the child pays the surplus cost first.
narrative_ontology:constraint_stakeholder(reading_acquisition_legitimacy__whole_language_meaning_primacy, children_with_dyslexia, payer,
    powerless, biographical, trapped, local).

% Depend on school for the code knowledge that print-rich homes supply informally. Under meaning-first instruction they get literature and comprehension talk but little explicit decoding, so a gap that closes for advantaged children widens for them. They have no exit from the method and no voice in it.
narrative_ontology:constraint_stakeholder(reading_acquisition_legitimacy__whole_language_meaning_primacy, low_income_early_readers, payer,
    powerless, biographical, trapped, local).

% Watch a child fail, are told to give it time or more books, pay for evaluations and tutoring, and fight for services. They bear the financial and emotional cost, and they are formally present in meetings but structurally outvoted on curriculum. Their only real levers have been to leave the school system or carry their case to legislatures.
narrative_ontology:constraint_stakeholder(reading_acquisition_legitimacy__whole_language_meaning_primacy, parents_of_struggling_readers, payer,
    moderate, biographical, constrained, local).

% Produce the experimental evidence on phonemic awareness, decoding, and dyslexia. For decades their work was dismissed inside schools of education as irrelevant to real classrooms. They collect nothing from the arrangement and cannot change it directly; their route in is through policy makers and journalism. Their exclusion was itself part of what held the regime in place.
narrative_ontology:constraint_stakeholder(reading_acquisition_legitimacy__whole_language_meaning_primacy, cognitive_scientists_of_reading, excluded,
    organized, generational, analytical, national).

% Audit reading outcomes, take testimony, and since 2019 mandate curricula, universal screening, and changes to teacher preparation in the name of the science of reading. They sit outside the meaning-first regime and can impose remedies on it or on its successors; their authority is what has moved the constraint's enforcement capacity in the last decade.
narrative_ontology:constraint_stakeholder(reading_acquisition_legitimacy__whole_language_meaning_primacy, state_reading_policy_makers, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(reading_acquisition_legitimacy__whole_language_meaning_primacy, literacy_teacher_educators).
narrative_ontology:fixing_cost_class(reading_acquisition_legitimacy__whole_language_meaning_primacy, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Organizes early literacy instruction around shared meaning-making: a common developmental picture of the reader, a common literature-based curriculum, a common observational assessment (running records, guided reading), and a common professional identity for teachers. It lets millions of classrooms and thousands of preparation programs work from one pedagogical standard without each teacher re-deriving a reading curriculum, and it keeps children's encounter with books at the center of the school day.
% TRANSFER_FUNCTION: Moves classroom time, public money, and professional authority toward meaning-first pedagogy and its supporting institutions (teacher education, leveled-text and assessment publishing, coaching and professional development). It transfers responsibility for cracking the alphabetic code from the instructional system to the child's home environment and individual dispositions, and it converts children's reading difficulty into individual deficits (motivation, maturity, home support) rather than instructional ones.
% ABSENT_VOICES: The children inside the arrangement, especially six-year-olds who cannot decode and cannot yet say why; parents of struggling readers whose accounts were treated as anecdote; cognitive scientists whose experimental evidence was dismissed inside schools of education as not about real classrooms; and adults who learned to read despite the method and so never learned what it cost. The parent and scientist seats were historically excluded from the rooms where method was decided, and their objection became audible only when it moved to legislatures and journalism.
% DISAPPEARANCE_RATIONALE: If the meaning-first regime vanished overnight, guided-reading libraries and leveling systems, running-record assessment, literacy-coach roles, course sequences in teacher preparation, and a large professional-development and publishing market would have to reorganize around something else; teachers would need retraining in code-emphasis methods; and the shape of many children's school day would change. What would remain is more basic: children would still encounter books, and comprehension would still be the aim of reading.
% FOUNDING_PROBLEM: Twentieth-century reading instruction was basal-reader-driven and fragmented into discrete skills: children decoded words without meaning, worked worksheets instead of reading books, and comprehension, motivation, and the child's relationship to literature were afterthoughts. Reading was administered as the mastery of an arbitrary code rather than as initiation into literate life.
% FOUNDING_PROBLEM_CORROBORATION: Inside the benefiting parties, literacy teacher-educators attest the problem is still live, pointing to test-driven skills instruction and scripted curricula. Outside them: cognitive scientists of reading agree the fragmentation problem was real but attest that the reading's central mechanism (decoding emerges naturally) is not supported by the evidence; parents of struggling readers attest that the arrangement created a new problem for the children least able to compensate; and state reading policy makers have acted on those attestations, mandating code-emphasis curricula, screening, and teacher-training changes since 2019.
narrative_ontology:disappearance_verdict(reading_acquisition_legitimacy__whole_language_meaning_primacy, world_rearranges).
narrative_ontology:founding_problem_status(reading_acquisition_legitimacy__whole_language_meaning_primacy, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(reading_acquisition_legitimacy__whole_language_meaning_primacy, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(reading_acquisition_legitimacy__whole_language_meaning_primacy, 'none', 1).
narrative_ontology:epsilon_provenance(reading_acquisition_legitimacy__whole_language_meaning_primacy, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(reading_acquisition_legitimacy__whole_language_meaning_primacy_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(reading_acquisition_legitimacy__whole_language_meaning_primacy, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(reading_acquisition_legitimacy__whole_language_meaning_primacy_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.58 at the 2025 observation point: the coordination goods are real, but a substantial share of the arrangement's operation consists in withholding the code instruction vulnerable learners need while attributing failure to them. Suppression (0.40) has fallen: at the 1990s peak the regime could keep phonics dissent out of accreditation and hiring, while by 2025 mandates have breached that gate; the 2000 peak in the series reflects defensive hardening after the National Reading Panel report rather than a wider grip. Theater ratio (0.48) rose as the evidentiary basis weakened: from roughly 2005 onward much activity is re-labeling and ritual compliance over unchanged practice. Accessibility collapse (0.45) is moderate, since alternatives are publicly available though not always institutionally permitted; resistance (0.65) is high. Claim and metrics are authored independently: the claim records that genuine coordination and asymmetric extraction coexist, and the metrics record how much of each. All three series share one time grid (1990, 1995, 2000, 2005, 2010, 2015, 2020, 2025) so they are comparable at every point.
 *
 * PERSPECTIVAL GAP:
 *   From the teacher-educator seat the arrangement is professional judgment: children learn to read by reading, teachers are trusted to observe and respond, and the alternative is scripted deprofessionalization. From the child-with-dyslexia seat the same arrangement is a slow trap: years of leveled text while decoding does not improve, with blame assigned to the child. From the parent seat it is a fight against a system that treats their evidence as anecdote. From the publisher seat it is a market. From the policy-maker seat it is a system to be audited and remediated. The engine computes these divergences from power and exit; the authored claim does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: literacy teacher-educators (doctrinal authority, credentials, employment) and literacy curriculum publishers (revenue) sit toward the beneficiary end. Victims: children with dyslexia, low-income early readers, and parents of struggling readers sit toward the full-target end, with children trapped and parents constrained. Classroom teachers are structurally dual: they administer the method and bear its workload and blame, so they sit nearer symmetric than either pole. Cognitive scientists were excluded rather than coordinated, and state policy makers sit outside the regime as auditors with remedial power.
 *
 * MANDATROPHY ANALYSIS:
 *   The reading's mandate is composite. Its comprehension-and-literature mandate is live: comprehension remains the aim of reading and observation-based assessment of readers is a real professional good. Its decoding-emergence mandate is atrophied: the claim that explicit code instruction is unnecessary for most children is not supported, yet the practice persists under re-labeled curricula. This is why the constraint is claimed as a hybrid rather than pure extraction or pure inertia: the coordination function is not a cover story, but the extraction is real, and the arrangement is maintained by active beneficiaries (doctrinal and commercial) rather than only by inertia. The drift state records that the foundational premise has been substantially challenged and that the authority structure has partly acknowledged it by adding code components without repudiating the frame.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    natural_decoding_emergence,
    'Does decoding genuinely emerge from meaningful engagement for most children, or only for children who arrive with code knowledge from home?',
    'Longitudinal decoding assessments of children from print-rich and print-sparse homes under meaning-first instruction, plus natural experiments where explicit code instruction is added or removed while literature exposure is held constant.',
    'If emergence is real for most children the arrangement is mostly coordination and its extraction is small; if emergence holds only for print-advantaged children, the arrangement systematically extracts from the vulnerable while serving the advantaged.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(natural_decoding_emergence, empirical, 'Whether the reading''s central mechanism holds for the children who depend on school.').

omega_variable(
    coordination_extraction_separability,
    'Can the comprehension, literature, and teacher-professionalism goods be delivered without withholding explicit code instruction?',
    'Instructional trials that hold meaning-rich literature constant while varying explicit code instruction, compared across jurisdictions with and without mandated code instruction.',
    'If separable, the extraction is pure overhead riding on real coordination; if inseparable, part of the measured cost is the price of the coordination itself.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(coordination_extraction_separability, conceptual, 'Whether the coordination and extraction components are structurally separable.').

omega_variable(
    capture_versus_inertia,
    'Is the persistence of meaning-first practice in 2025 maintained by active beneficiaries (doctrinal and commercial) or by institutional inertia and re-labeling?',
    'Trace whether preparation programs and publishers defend the practice, re-label it, or abandon it; compare program syllabi and product lines before and after state mandates.',
    'Active capture supports the hybrid seat classification; inertia with no concentrated beneficiary supports an inertial classification for the residual practice.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(capture_versus_inertia, empirical, 'Whether what remains is maintained or merely continued.').

omega_variable(
    kernel_reading_delta,
    'This is one reading of the reading_acquisition_legitimacy kernel: what would a sibling reading change structurally?',
    'Compare this constraint against the sibling constraints generated for the same kernel (phonics_decoding_primacy, balanced_literacy_integration, structured_literacy_remediation).',
    'Under the phonics reading the same children (dyslexic and low-income readers) move from the victim array toward the beneficiary array and teacher-educators move toward the target array; the disagreement is located on the axiom decoding_emerges_from_meaningful_text_engagement and on the beneficiary/victim declarations, not on the observed reading scores, which the readings largely share.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_delta, conceptual, 'What sibling readings of the same kernel would change, and where the disagreement is located.').

omega_variable(
    cs_framing_under_determination,
    'Is the kernel the pedagogical doctrine itself, or the legitimacy-granting authority above it (state credentialing and university accreditation)?',
    'Author the same scenario at the authority layer and compare the cs_structure pattern: doctrine-layer framing reads as practice-grounded professional norm, authority-layer framing reads as an accreditation monopoly.',
    'The two coherent framings produce different kernel_codification and authority_grounding values; if the authority layer is the true kernel, authority_grounding shifts from practice toward extraction and the pattern read from cs_structure changes.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(cs_framing_under_determination, conceptual, 'Which layer of the commitment system this story is a reading of.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(reading_acquisition_legitimacy__whole_language_meaning_primacy, 1990, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(read_tr_t1990, reading_acquisition_legitimacy__whole_language_meaning_primacy, theater_ratio, 1990, 0.12).
narrative_ontology:measurement(read_tr_t1995, reading_acquisition_legitimacy__whole_language_meaning_primacy, theater_ratio, 1995, 0.18).
narrative_ontology:measurement(read_tr_t2000, reading_acquisition_legitimacy__whole_language_meaning_primacy, theater_ratio, 2000, 0.25).
narrative_ontology:measurement(read_tr_t2005, reading_acquisition_legitimacy__whole_language_meaning_primacy, theater_ratio, 2005, 0.3).
narrative_ontology:measurement(read_tr_t2010, reading_acquisition_legitimacy__whole_language_meaning_primacy, theater_ratio, 2010, 0.36).
narrative_ontology:measurement(read_tr_t2015, reading_acquisition_legitimacy__whole_language_meaning_primacy, theater_ratio, 2015, 0.42).
narrative_ontology:measurement(read_tr_t2020, reading_acquisition_legitimacy__whole_language_meaning_primacy, theater_ratio, 2020, 0.44).
narrative_ontology:measurement(read_tr_t2025, reading_acquisition_legitimacy__whole_language_meaning_primacy, theater_ratio, 2025, 0.48).

% Extraction over time
narrative_ontology:measurement(read_be_t1990, reading_acquisition_legitimacy__whole_language_meaning_primacy, base_extractiveness, 1990, 0.48).
narrative_ontology:measurement(read_be_t1995, reading_acquisition_legitimacy__whole_language_meaning_primacy, base_extractiveness, 1995, 0.52).
narrative_ontology:measurement(read_be_t2000, reading_acquisition_legitimacy__whole_language_meaning_primacy, base_extractiveness, 2000, 0.55).
narrative_ontology:measurement(read_be_t2005, reading_acquisition_legitimacy__whole_language_meaning_primacy, base_extractiveness, 2005, 0.58).
narrative_ontology:measurement(read_be_t2010, reading_acquisition_legitimacy__whole_language_meaning_primacy, base_extractiveness, 2010, 0.6).
narrative_ontology:measurement(read_be_t2015, reading_acquisition_legitimacy__whole_language_meaning_primacy, base_extractiveness, 2015, 0.63).
narrative_ontology:measurement(read_be_t2020, reading_acquisition_legitimacy__whole_language_meaning_primacy, base_extractiveness, 2020, 0.62).
narrative_ontology:measurement(read_be_t2025, reading_acquisition_legitimacy__whole_language_meaning_primacy, base_extractiveness, 2025, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(read_su_t1990, reading_acquisition_legitimacy__whole_language_meaning_primacy, suppression_requirement, 1990, 0.55).
narrative_ontology:measurement(read_su_t1995, reading_acquisition_legitimacy__whole_language_meaning_primacy, suppression_requirement, 1995, 0.58).
narrative_ontology:measurement(read_su_t2000, reading_acquisition_legitimacy__whole_language_meaning_primacy, suppression_requirement, 2000, 0.62).
narrative_ontology:measurement(read_su_t2005, reading_acquisition_legitimacy__whole_language_meaning_primacy, suppression_requirement, 2005, 0.6).
narrative_ontology:measurement(read_su_t2010, reading_acquisition_legitimacy__whole_language_meaning_primacy, suppression_requirement, 2010, 0.55).
narrative_ontology:measurement(read_su_t2015, reading_acquisition_legitimacy__whole_language_meaning_primacy, suppression_requirement, 2015, 0.5).
narrative_ontology:measurement(read_su_t2020, reading_acquisition_legitimacy__whole_language_meaning_primacy, suppression_requirement, 2020, 0.45).
narrative_ontology:measurement(read_su_t2025, reading_acquisition_legitimacy__whole_language_meaning_primacy, suppression_requirement, 2025, 0.4).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(reading_acquisition_legitimacy__whole_language_meaning_primacy, identity_coordination).
narrative_ontology:affects_constraint(reading_acquisition_legitimacy__whole_language_meaning_primacy, reading_acquisition_legitimacy__phonics_decoding_primacy).
narrative_ontology:affects_constraint(reading_acquisition_legitimacy__whole_language_meaning_primacy, reading_acquisition_legitimacy__balanced_literacy_integration).
narrative_ontology:affects_constraint(reading_acquisition_legitimacy__whole_language_meaning_primacy, reading_acquisition_legitimacy__structured_literacy_remediation).

% DUAL FORMULATION NOTE:
% The reading_acquisition_legitimacy kernel decomposes into readings that differ structurally, not just rhetorically: they declare different beneficiaries and victims for the same children and locate legitimacy in different authorities (meaning and teacher observation, explicit code instruction, integration, diagnostic remediation for the most vulnerable). Each is authored as its own constraint with its own epsilon; this family link records that policy arguments about one are routinely cited as evidence about the others.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

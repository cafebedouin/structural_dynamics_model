% ============================================================================
% CONSTRAINT STORY: reading_acquisition_mechanism__phonics_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_reading_acquisition_mechanism__phonics_reading, []).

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
 *   constraint_id: reading_acquisition_mechanism__phonics_reading
 *   human_readable: Systematic Phonics as Foundational Reading Instruction
 *   domain: educational/psychological
 *
 * SUMMARY:
 *   This story models the phonics reading of reading acquisition: early
 *   literacy is organized around explicit, systematic instruction in
 *   grapheme-phoneme correspondence, delivered through a scope-and-sequence
 *   and aligned assessments. The arrangement treats decoding as the
 *   foundational bottleneck and justifies prescribed practice as the route to
 *   equitable word recognition, especially for children who enter school with
 *   fewer print and oral-language supports.
 *
 * KEY AGENTS:
 *   - state_literacy_boards: agenda setter (institutional/constrained) â set mandates and procurement rules
 *   - phonics_curriculum_publishers: beneficiary (organized/arbitrage) â capture adoption and assessment spending
 *   - struggling_readers: beneficiary and payer (powerless/constrained) â gain decoding support, bear drill and assessment burden
 *   - early_grade_teachers: payer (moderate/constrained) â implement scripted sequence under fidelity monitoring
 *   - early_grade_students: payer (powerless/trapped) â receive the reading block without exit
 *   - balanced_literacy_educators: excluded (organized/constrained) â object but are outside mandate-setting
 *   - reading_researchers: observer (analytical/analytical) â evaluate evidence and transfer
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(reading_acquisition_mechanism__phonics_reading, 0.48).
domain_priors:suppression_score(reading_acquisition_mechanism__phonics_reading, 0.55).
domain_priors:theater_ratio(reading_acquisition_mechanism__phonics_reading, 0.35).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(reading_acquisition_mechanism__phonics_reading, extractiveness, 0.48).
narrative_ontology:constraint_metric(reading_acquisition_mechanism__phonics_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(reading_acquisition_mechanism__phonics_reading, theater_ratio, 0.35).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(reading_acquisition_mechanism__phonics_reading, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(reading_acquisition_mechanism__phonics_reading, resistance, 0.5).

% --- Constraint claim ---
narrative_ontology:constraint_claim(reading_acquisition_mechanism__phonics_reading, tangled_rope).
narrative_ontology:human_readable(reading_acquisition_mechanism__phonics_reading, "Systematic Phonics as Foundational Reading Instruction").
narrative_ontology:topic_domain(reading_acquisition_mechanism__phonics_reading, "educational/psychological").

domain_priors:requires_active_enforcement(reading_acquisition_mechanism__phonics_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(reading_acquisition_mechanism__phonics_reading, 'f4d99a71-d76a-4c4b-a7fb-fe63fd8081ee').
narrative_ontology:cs_kernel_codification('f4d99a71-d76a-4c4b-a7fb-fe63fd8081ee', formalized).
narrative_ontology:cs_authority_grounding('f4d99a71-d76a-4c4b-a7fb-fe63fd8081ee', expertise).
narrative_ontology:cs_interpretation_layer_present('f4d99a71-d76a-4c4b-a7fb-fe63fd8081ee').
narrative_ontology:cs_reading_relation('f4d99a71-d76a-4c4b-a7fb-fe63fd8081ee', reading_acquisition_mechanism__whole_language_reading, forecloses).
narrative_ontology:cs_reading_relation('f4d99a71-d76a-4c4b-a7fb-fe63fd8081ee', reading_acquisition_mechanism__balanced_literacy_reading, influences).
narrative_ontology:cs_axiom('f4d99a71-d76a-4c4b-a7fb-fe63fd8081ee', foundational, explicit_grapheme_phoneme_instruction_is_foundational).
narrative_ontology:cs_axiom_status(explicit_grapheme_phoneme_instruction_is_foundational, holdable).
narrative_ontology:cs_axiom_grounding('f4d99a71-d76a-4c4b-a7fb-fe63fd8081ee', explicit_grapheme_phoneme_instruction_is_foundational, empirically_contingent).
narrative_ontology:cs_axiom('f4d99a71-d76a-4c4b-a7fb-fe63fd8081ee', secondary, decoding_scope_and_sequence_should_constrain_early_text_selection).
narrative_ontology:cs_axiom_status(decoding_scope_and_sequence_should_constrain_early_text_selection, holdable).
narrative_ontology:cs_axiom_grounding('f4d99a71-d76a-4c4b-a7fb-fe63fd8081ee', decoding_scope_and_sequence_should_constrain_early_text_selection, instrumental).
narrative_ontology:cs_reference_frame('f4d99a71-d76a-4c4b-a7fb-fe63fd8081ee', systematic_phonics_scope_and_sequence).
narrative_ontology:cs_drift_state('f4d99a71-d76a-4c4b-a7fb-fe63fd8081ee', contemporary_science_of_reading_era, gap(revival_pressure, substantial, true)).
narrative_ontology:cs_created_at('f4d99a71-d76a-4c4b-a7fb-fe63fd8081ee', '').
narrative_ontology:cs_kernel_id(reading_acquisition_mechanism__phonics_reading, reading_acquisition_mechanism).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(reading_acquisition_mechanism__phonics_reading, phonics_curriculum_publishers).
narrative_ontology:constraint_beneficiary(reading_acquisition_mechanism__phonics_reading, struggling_readers).
narrative_ontology:constraint_victim(reading_acquisition_mechanism__phonics_reading, early_grade_teachers).
narrative_ontology:constraint_victim(reading_acquisition_mechanism__phonics_reading, early_grade_students).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(reading_acquisition_mechanism__phonics_reading, struggling_readers).
narrative_ontology:constraint_vindicates(reading_acquisition_mechanism__phonics_reading, alphabetic_principle).
narrative_ontology:constraint_vindicates(reading_acquisition_mechanism__phonics_reading, explicit_instruction_principle).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Set early-literacy standards, approve curriculum lists, and attach funding or accountability consequences to adopted instructional approaches. They depend on evidence claims from reading research and on implementation capacity in districts, and they can revise mandates only through a slow public process.
narrative_ontology:constraint_stakeholder(reading_acquisition_mechanism__phonics_reading, state_literacy_boards, agenda_setter,
    institutional, generational, constrained, national).

% Produce scope-and-sequence programs, decodable text sets, and aligned assessments. Adoption mandates and professional-development contracts create a large, predictable market for their materials; they can shift product lines when policy changes but do not bear the classroom costs of implementation.
narrative_ontology:constraint_stakeholder(reading_acquisition_mechanism__phonics_reading, phonics_curriculum_publishers, beneficiary,
    organized, biographical, arbitrage, national).

% Receive explicit code instruction that can unlock word recognition and reduce long-term failure. They also spend more time in repetitive drills and ability-grouped lessons, and their progress is measured mostly through decoding assessments; they cannot opt out of the school's reading block.
narrative_ontology:constraint_stakeholder(reading_acquisition_mechanism__phonics_reading, struggling_readers, beneficiary,
    powerless, biographical, constrained, local).
narrative_ontology:stakeholder_secondary_role(reading_acquisition_mechanism__phonics_reading, struggling_readers, payer).

% Deliver the prescribed sequence, administer the aligned assessments, and document fidelity. Their professional judgment about when to introduce authentic text, respond to a child's meaning-making, or adapt pacing is narrowed by scripted materials and monitoring; leaving the school does not remove the mandate from the next classroom.
narrative_ontology:constraint_stakeholder(reading_acquisition_mechanism__phonics_reading, early_grade_teachers, payer,
    moderate, biographical, constrained, local).

% Attend the reading block they are assigned. They receive the sequence whether or not it matches their oral-language background, motivation, or need for connected text, and their evaluation is tied to the same decoding measures; they have no exit from compulsory schooling.
narrative_ontology:constraint_stakeholder(reading_acquisition_mechanism__phonics_reading, early_grade_students, payer,
    powerless, biographical, trapped, local).

% Argue that explicit phonics should be integrated with rich literature and meaning-focused activity rather than treated as the organizing foundation. They are often outside curriculum-adoption committees and are cast as resistant to evidence; they can influence individual schools but not the mandate's terms.
narrative_ontology:constraint_stakeholder(reading_acquisition_mechanism__phonics_reading, balanced_literacy_educators, excluded,
    organized, biographical, constrained, national).

% Study decoding, comprehension, motivation, and instructional design. They supply the evidence claims that mandates cite, dispute effect sizes and transfer, and can analyze the arrangement without being enrolled in a classroom or a procurement contract.
narrative_ontology:constraint_stakeholder(reading_acquisition_mechanism__phonics_reading, reading_researchers, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(reading_acquisition_mechanism__phonics_reading, phonics_curriculum_publishers).
narrative_ontology:fixing_cost_class(reading_acquisition_mechanism__phonics_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared scope-and-sequence and common instructional language so early reading instruction can be delivered systematically and assessed consistently across classrooms.
% TRANSFER_FUNCTION: Moves instructional time, teacher labor, and public education funds from broad literature-based practice toward scripted phonics sequences, decodable texts, and associated assessments; curriculum publishers and training providers receive the procurement spend.
% ABSENT_VOICES: Balanced-literacy and whole-language educators, and students whose comprehension needs are not captured by decoding assessments, would object; they are largely excluded from mandate-setting and procurement decisions.
% DISAPPEARANCE_RATIONALE: If the phonics mandate vanished overnight, schools would revert to heterogeneous local curricula, publishers would lose a major product line, teacher training would reorganize, and struggling readers would lose the explicit decoding support the arrangement provides; the early-literacy system would rearrange around different instructional priorities.
% FOUNDING_PROBLEM: Large numbers of children fail to learn to read because early instruction lacks systematic attention to the alphabetic code, leaving weak decoding as a persistent bottleneck.
% FOUNDING_PROBLEM_CORROBORATION: Cognitive-science reading researchers and special-education teachers attest that weak decoding remains a real bottleneck for many children; balanced-literacy scholars and some classroom teachers attest the founding problem is now narrower than the arrangement's scope, with comprehension and motivation losses attributable to over-sequenced instruction. No single seat outside the benefiting publishers adjudicates the dispute.
narrative_ontology:disappearance_verdict(reading_acquisition_mechanism__phonics_reading, world_rearranges).
narrative_ontology:founding_problem_status(reading_acquisition_mechanism__phonics_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(reading_acquisition_mechanism__phonics_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(reading_acquisition_mechanism__phonics_reading, 'none', 1).
narrative_ontology:epsilon_provenance(reading_acquisition_mechanism__phonics_reading, 0.48, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(reading_acquisition_mechanism__phonics_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(reading_acquisition_mechanism__phonics_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(reading_acquisition_mechanism__phonics_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The claimed type is tangled_rope because the arrangement genuinely coordinates early reading instruction around a shared code-emphasis sequence while distributing its costs asymmetrically: teachers lose discretion, students lose instructional time for connected text, and publishers gain predictable adoption revenue. Extractiveness is authored at 0.48 because the instructional core does real work but the procurement and compliance layers add rent-like costs. Suppression is 0.55 because mandates, fidelity monitoring, and assessment consequences narrow alternatives for teachers and students. Theater is 0.35: some assessment and fidelity activity is functional, but part is ritual compliance. Accessibility collapse is 0.6 because adopted curricula and accountability systems narrow the practical alternatives inside schools. Resistance is 0.5, reflecting teacher and balanced-literacy opposition. The claim and the metrics are independent authored facts; if the engine computes different per-seat types, that divergence is the measurement, not an error to reconcile.
 *
 * PERSPECTIVAL GAP:
 *   From the state-board and publisher seats, the arrangement appears as evidence-based coordination: a common sequence, measurable outcomes, and materials that let teachers deliver code instruction at scale. From the teacher and student seats, the same structure appears as prescribed labor and narrowed meaning-making, with limited exit from the reading block. Struggling readers sit between these seats: they can receive real decoding benefit while remaining powerless over the instructional conditions and assessment burden that accompany it.
 *
 * DIRECTIONALITY LOGIC:
 *   Phonics curriculum publishers are beneficiaries with arbitrage-grade ability to shift product lines, so their directionality sits near the beneficiary end. Struggling readers are beneficiaries but also constrained payers; their support and burden flow from the same structure, so they sit near the symmetric middle rather than at either extreme. Early-grade teachers and students are targets with constrained or trapped exits, so their directionality sits near the target end. State literacy boards administer the arrangement and are constrained by politics and evidence claims, placing them moderately. Balanced-literacy educators are excluded from the mandate but bear legitimacy costs, so they also sit toward the target side. Reading researchers occupy an analytical seat and do not feed the directionality computation as participants.
 *
 * MANDATROPHY ANALYSIS:
 *   The decoding coordination function remains live: explicit code instruction addresses a real bottleneck for many children. The procurement and fidelity layer, however, shows incipient mandatrophy where assessments and compliance documents become ends in themselves. This is not classified as a piton because concentrated publisher benefit and active enforcement remain, and it is not pure rope because the costs fall asymmetrically on teachers and students. The tangled-rope classification keeps both facts visible: genuine coordination and asymmetric extraction operate through the same instructional structure.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_commitment,
    'How does this phonics reading of the reading_acquisition_mechanism kernel relate to the sibling readings whole_language_reading and balanced_literacy_reading?',
    'Compare each reading''s cs_structure axioms, beneficiary/victim sets, and metric profiles against the same kernel referent; the committer structure is resolved by whether the readings share a referent or instantiate different constraints.',
    'If the readings differ only in instructional emphasis, the kernel is one constraint with reading-indexed Îµ; if they differ in who bears costs and what authority grounds them, they are distinct constraints linked as a family.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_commitment, conceptual, 'Records that this story is one reading of the reading_acquisition_mechanism kernel, not the whole contest.').

omega_variable(
    decoding_comprehension_transfer,
    'Do gains in word recognition from systematic phonics transfer to comprehension, motivation, and durable reading, or do they plateau after decoding improves?',
    'Longitudinal randomized studies and meta-analyses that measure comprehension, motivation, and later reading habits separately from decoding accuracy.',
    'Weak transfer would mean the arrangement''s coordination benefit is narrower than claimed and its costs to students are more extractive; strong transfer would support the foundational-skill framing.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(decoding_comprehension_transfer, empirical, 'Whether decoding gains generalize to reading comprehension and engagement.').

omega_variable(
    teacher_discretion_fidelity,
    'Is the narrowing of teacher discretion a necessary condition for faithful phonics implementation or an avoidable cost of scripted materials and monitoring?',
    'Comparative studies of scripted versus teacher-mediated phonics instruction with equivalent scope-and-sequence, measuring both fidelity and student outcomes.',
    'If discretion can be preserved without losing effectiveness, part of the measured suppression is extraction from teachers rather than coordination cost.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(teacher_discretion_fidelity, conceptual, 'Whether scripted fidelity and professional judgment are structurally separable.').

omega_variable(
    beneficiary_capture,
    'How much of the procurement and assessment spending generated by phonics mandates is captured by curriculum publishers rather than returning to classroom support?',
    'Procurement audits, publisher margin data, and district spending analysis comparing materials, training, and direct student support.',
    'Concentrated capture would support naming publishers as the seat receiving the arrangement''s gains; diffuse spending would weaken that receipt claim and shift the analysis toward mandatrophy.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(beneficiary_capture, empirical, 'Where the material gains from phonics adoption actually land.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(reading_acquisition_mechanism__phonics_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(read_tr_t0, reading_acquisition_mechanism__phonics_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(read_tr_t5, reading_acquisition_mechanism__phonics_reading, theater_ratio, 5, 0.22).
narrative_ontology:measurement(read_tr_t10, reading_acquisition_mechanism__phonics_reading, theater_ratio, 10, 0.26).
narrative_ontology:measurement(read_tr_t15, reading_acquisition_mechanism__phonics_reading, theater_ratio, 15, 0.29).
narrative_ontology:measurement(read_tr_t20, reading_acquisition_mechanism__phonics_reading, theater_ratio, 20, 0.32).
narrative_ontology:measurement(read_tr_t25, reading_acquisition_mechanism__phonics_reading, theater_ratio, 25, 0.34).
narrative_ontology:measurement(read_tr_t30, reading_acquisition_mechanism__phonics_reading, theater_ratio, 30, 0.35).

% Extraction over time
narrative_ontology:measurement(read_be_t0, reading_acquisition_mechanism__phonics_reading, base_extractiveness, 0, 0.32).
narrative_ontology:measurement(read_be_t5, reading_acquisition_mechanism__phonics_reading, base_extractiveness, 5, 0.36).
narrative_ontology:measurement(read_be_t10, reading_acquisition_mechanism__phonics_reading, base_extractiveness, 10, 0.4).
narrative_ontology:measurement(read_be_t15, reading_acquisition_mechanism__phonics_reading, base_extractiveness, 15, 0.43).
narrative_ontology:measurement(read_be_t20, reading_acquisition_mechanism__phonics_reading, base_extractiveness, 20, 0.45).
narrative_ontology:measurement(read_be_t25, reading_acquisition_mechanism__phonics_reading, base_extractiveness, 25, 0.47).
narrative_ontology:measurement(read_be_t30, reading_acquisition_mechanism__phonics_reading, base_extractiveness, 30, 0.48).

% Suppression requirement over time
narrative_ontology:measurement(read_su_t0, reading_acquisition_mechanism__phonics_reading, suppression_requirement, 0, 0.38).
narrative_ontology:measurement(read_su_t5, reading_acquisition_mechanism__phonics_reading, suppression_requirement, 5, 0.42).
narrative_ontology:measurement(read_su_t10, reading_acquisition_mechanism__phonics_reading, suppression_requirement, 10, 0.46).
narrative_ontology:measurement(read_su_t15, reading_acquisition_mechanism__phonics_reading, suppression_requirement, 15, 0.5).
narrative_ontology:measurement(read_su_t20, reading_acquisition_mechanism__phonics_reading, suppression_requirement, 20, 0.52).
narrative_ontology:measurement(read_su_t25, reading_acquisition_mechanism__phonics_reading, suppression_requirement, 25, 0.54).
narrative_ontology:measurement(read_su_t30, reading_acquisition_mechanism__phonics_reading, suppression_requirement, 30, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(reading_acquisition_mechanism__phonics_reading, information_standard).
narrative_ontology:affects_constraint(reading_acquisition_mechanism__phonics_reading, reading_acquisition_mechanism__whole_language_reading).
narrative_ontology:affects_constraint(reading_acquisition_mechanism__phonics_reading, reading_acquisition_mechanism__balanced_literacy_reading).

% DUAL FORMULATION NOTE:
% The reading_acquisition_mechanism kernel decomposes into three readings. This story is phonics_reading; sibling constraints are whole_language_reading and balanced_literacy_reading. Each reading carries its own Îµ and beneficiary/victim structure, so they are linked as a constraint family rather than averaged into one constraint.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

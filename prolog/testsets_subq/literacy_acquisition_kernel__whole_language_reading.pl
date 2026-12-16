% ============================================================================
% CONSTRAINT STORY: literacy_acquisition_kernel__whole_language_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_literacy_acquisition_kernel__whole_language_reading, []).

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
 *   constraint_id: literacy_acquisition_kernel__whole_language_reading
 *   human_readable: Whole-Language Literacy Pedagogy (Meaning-First Reading Acquisition)
 *   domain: educational/psychological/linguistic
 *
 * SUMMARY:
 *   Whole-language pedagogy holds that children learn to read the way they
 *   learned to talk: by engaging with meaningful connected text, with code
 *   knowledge emerging from exposure and context. In this reading, explicit
 *   decoding instruction is not merely redundant but counterproductive,
 *   because it substitutes decontextualized drill for the disposition to
 *   read. The arrangement is not a single policy but a professional
 *   formation: teacher preparation curricula, leveled-text publishing,
 *   running-record assessment, workshop structures, and a teacher identity
 *   organized around professional judgment rather than scripted sequence. It
 *   solves a real coordination problem for a large, unevenly trained
 *   workforce, and it distributes its costs very unevenly: children who
 *   arrive with home print exposure flourish and supply the visible evidence
 *   for the method, while children without it, and children with
 *   phonological-processing differences, absorb the failure and are described
 *   as deficient rather than underserved. The autonomous professional seat
 *   bears almost no extraction; the trapped student seats bear most of it.
 *
 * KEY AGENTS:
 *   - teacher_education_programs: institutional agenda-setter, constrained exit, national scope
 *   - whole_language_teachers: organized agenda-setter and identity beneficiary, constrained exit, local scope
 *   - students_print_rich_homes: moderate beneficiary, mobile exit, local scope
 *   - students_without_home_literacy_support: powerless payer, trapped exit, local scope
 *   - struggling_readers_dyslexic_students: powerless payer, trapped exit, local scope
 *   - parents_of_struggling_readers: moderate payer, constrained exit, regional scope
 *   - dyslexia_advocacy_organizations: organized excluded seat, constrained exit, national scope
 *   - cognitive_science_reading_researchers: organized analytical observer, analytical exit, global scope
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(literacy_acquisition_kernel__whole_language_reading, 0.68).
domain_priors:suppression_score(literacy_acquisition_kernel__whole_language_reading, 0.55).
domain_priors:theater_ratio(literacy_acquisition_kernel__whole_language_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(literacy_acquisition_kernel__whole_language_reading, extractiveness, 0.68).
narrative_ontology:constraint_metric(literacy_acquisition_kernel__whole_language_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(literacy_acquisition_kernel__whole_language_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(literacy_acquisition_kernel__whole_language_reading, accessibility_collapse, 0.4).
narrative_ontology:constraint_metric(literacy_acquisition_kernel__whole_language_reading, resistance, 0.7).

% --- Constraint claim ---
narrative_ontology:constraint_claim(literacy_acquisition_kernel__whole_language_reading, tangled_rope).
narrative_ontology:human_readable(literacy_acquisition_kernel__whole_language_reading, "Whole-Language Literacy Pedagogy (Meaning-First Reading Acquisition)").
narrative_ontology:topic_domain(literacy_acquisition_kernel__whole_language_reading, "educational/psychological/linguistic").

domain_priors:requires_active_enforcement(literacy_acquisition_kernel__whole_language_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(literacy_acquisition_kernel__whole_language_reading, '4d0d8825-9c9e-4701-8516-b280c769bdb6').
narrative_ontology:cs_kernel_codification('4d0d8825-9c9e-4701-8516-b280c769bdb6', distributed).
narrative_ontology:cs_authority_grounding('4d0d8825-9c9e-4701-8516-b280c769bdb6', practice).
narrative_ontology:cs_interpretation_layer_present('4d0d8825-9c9e-4701-8516-b280c769bdb6').
narrative_ontology:cs_reading_relation('4d0d8825-9c9e-4701-8516-b280c769bdb6', literacy_acquisition_kernel__phonics_reading, coexists_with).
narrative_ontology:cs_reading_relation('4d0d8825-9c9e-4701-8516-b280c769bdb6', literacy_acquisition_kernel__balanced_literacy_reading, influences).
narrative_ontology:cs_reading_relation('4d0d8825-9c9e-4701-8516-b280c769bdb6', literacy_acquisition_kernel__structured_literacy_reading, coexists_with).
narrative_ontology:cs_axiom('4d0d8825-9c9e-4701-8516-b280c769bdb6', foundational, meaning_first_acquisition_without_code_sequence).
narrative_ontology:cs_axiom_status(meaning_first_acquisition_without_code_sequence, holdable).
narrative_ontology:cs_axiom_grounding('4d0d8825-9c9e-4701-8516-b280c769bdb6', meaning_first_acquisition_without_code_sequence, empirically_contingent).
narrative_ontology:cs_axiom('4d0d8825-9c9e-4701-8516-b280c769bdb6', foundational, decoding_instruction_erodes_reading_disposition).
narrative_ontology:cs_axiom_status(decoding_instruction_erodes_reading_disposition, holdable).
narrative_ontology:cs_axiom_grounding('4d0d8825-9c9e-4701-8516-b280c769bdb6', decoding_instruction_erodes_reading_disposition, instrumental).
narrative_ontology:cs_reference_frame('4d0d8825-9c9e-4701-8516-b280c769bdb6', emergent_literacy_meaning_first).
narrative_ontology:cs_drift_state('4d0d8825-9c9e-4701-8516-b280c769bdb6', post_science_of_reading_consensus, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('4d0d8825-9c9e-4701-8516-b280c769bdb6', '').
narrative_ontology:cs_kernel_id(literacy_acquisition_kernel__whole_language_reading, literacy_acquisition_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(literacy_acquisition_kernel__whole_language_reading, teacher_education_programs).
narrative_ontology:constraint_beneficiary(literacy_acquisition_kernel__whole_language_reading, whole_language_teachers).
narrative_ontology:constraint_beneficiary(literacy_acquisition_kernel__whole_language_reading, students_print_rich_homes).
narrative_ontology:constraint_victim(literacy_acquisition_kernel__whole_language_reading, students_without_home_literacy_support).
narrative_ontology:constraint_victim(literacy_acquisition_kernel__whole_language_reading, struggling_readers_dyslexic_students).
narrative_ontology:constraint_victim(literacy_acquisition_kernel__whole_language_reading, parents_of_struggling_readers).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Prepare and credential reading teachers and define what counts as reading expertise through coursework, supervision, and licensing requirements. Whole-language and workshop approaches have been the taught orthodoxy in many programs, and faculty careers, textbook adoptions, and doctoral pipelines are built on them. A program that switched wholesale to code-emphasis would have to retrain its own faculty and write off materials and reputations; the exit is constrained by that sunk investment and by accreditation and state-approval routines that move slowly.
narrative_ontology:constraint_stakeholder(literacy_acquisition_kernel__whole_language_reading, teacher_education_programs, agenda_setter,
    institutional, generational, constrained, national).

% Run the classroom: choose texts, run workshops and conferences, keep running records, and defend professional discretion against scripted programs. They hold a coherent identity as child-centered professionals whose judgment is the instrument of instruction, and that identity is affirmed by coaches, conferences, and peer networks. Their cost of switching is partly material (materials, lesson plans, standing with colleagues) and partly identity-level: adopting a scripted sequence can feel like becoming the technician they defined themselves against.
narrative_ontology:constraint_stakeholder(literacy_acquisition_kernel__whole_language_reading, whole_language_teachers, agenda_setter,
    organized, biographical, constrained, local).
narrative_ontology:stakeholder_secondary_role(literacy_acquisition_kernel__whole_language_reading, whole_language_teachers, beneficiary).

% Arrive already knowing letters, sounds, and how books work from home reading, so the meaning-first classroom fits them: they read real books, write for real purposes, and are rarely asked to do anything that bores them. Their families can supplement with tutoring or change schools if the fit is bad, so they carry little of the cost and supply most of the visible success that is attributed to the method.
narrative_ontology:constraint_stakeholder(literacy_acquisition_kernel__whole_language_reading, students_print_rich_homes, beneficiary,
    moderate, biographical, mobile, local).

% Come to school without the letter-sound knowledge and book familiarity the meaning-first classroom assumes, and are expected to pick up the code from context and guessing. They depend entirely on what the school provides; they cannot buy tutoring or change schools. When the code does not come naturally they are described as unready, language-deprived, or unmotivated, and the difficulty is attributed to them rather than to the missing instruction.
narrative_ontology:constraint_stakeholder(literacy_acquisition_kernel__whole_language_reading, students_without_home_literacy_support, payer,
    powerless, biographical, trapped, local).

% Have phonological-processing differences that make incidental code learning especially unlikely and need explicit, cumulative instruction the arrangement does not reliably provide. Their families often pay privately for outside tutoring the school should have supplied, and the years lost before identification are hard or impossible to recover. They have no exit from the classroom they are assigned to.
narrative_ontology:constraint_stakeholder(literacy_acquisition_kernel__whole_language_reading, struggling_readers_dyslexic_students, payer,
    powerless, biographical, trapped, local).

% Watch their children fail to read while being told the method is sound and the child needs more time or more motivation. They pay for private evaluation and tutoring and must argue with the school to get code-based instruction. Some can afford to move districts or go private; many cannot, and raising the objection can cost them standing with the teachers their child sees daily.
narrative_ontology:constraint_stakeholder(literacy_acquisition_kernel__whole_language_reading, parents_of_struggling_readers, payer,
    moderate, biographical, constrained, regional).

% Speak for the families whose children do not learn to read under meaning-first instruction and press for screening and structured code instruction. For much of the interval they were treated as a special-interest lobby hostile to teachers rather than as participants in curriculum decisions; their access to the table ran through legislation and litigation rather than through the professional channels that set pedagogy.
narrative_ontology:constraint_stakeholder(literacy_acquisition_kernel__whole_language_reading, dyslexia_advocacy_organizations, excluded,
    organized, generational, constrained, national).

% Study experimentally how word recognition and comprehension develop and report what the evidence shows about which children learn to read from context alone. They are not paid by the arrangement and do not administer it; their findings enter the dispute as claims the pedagogy's defenders can accept, reinterpret, or reject, and their standing with practitioners has itself been contested.
narrative_ontology:constraint_stakeholder(literacy_acquisition_kernel__whole_language_reading, cognitive_science_reading_researchers, observer,
    organized, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(literacy_acquisition_kernel__whole_language_reading, teacher_education_programs).
narrative_ontology:fixing_cost_class(literacy_acquisition_kernel__whole_language_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Coordinates a large, unevenly trained teaching workforce around a shared instructional object (real books and children's writing) and a shared professional rationale, without requiring every teacher to hold detailed phonological expertise or a sequenced diagnostic skill set, and keeps early literacy instruction meaningful enough that children who already read stay engaged.
% TRANSFER_FUNCTION: Moves instructional time, legitimacy, and material resources from code-based skill work to meaning-based text engagement; moves the cost of unmet code instruction onto children who arrive without home-provided letter-sound knowledge; and moves professional status and institutional authority to the teacher-education and professional-development apparatus that administers the pedagogy.
% ABSENT_VOICES: Children who cannot yet decode, and their parents, were historically outside the curriculum-adoption conversation; dyslexia advocacy organizations and experimental psychologists were treated as hostile to teachers rather than as participants. They would argue that adult professional autonomy is being purchased with a specific, measurable failure for a substantial minority and an even larger share of disadvantaged children.
% DISAPPEARANCE_RATIONALE: If the whole-language orthodoxy vanished overnight, teacher-preparation curricula, leveled-text publishing, running-record assessment, coaching roles, and workshop classroom structures would reorganize within a few years, and millions of children's daily instruction would change. Some classrooms would look nearly the same, because skilled teachers blend approaches, but the credentialing and materials ecosystem that depends on the orthodoxy would visibly rearrange.
narrative_ontology:disappearance_verdict(literacy_acquisition_kernel__whole_language_reading, world_rearranges).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(literacy_acquisition_kernel__whole_language_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(literacy_acquisition_kernel__whole_language_reading, 'none', 1).
narrative_ontology:epsilon_provenance(literacy_acquisition_kernel__whole_language_reading, 0.68, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(literacy_acquisition_kernel__whole_language_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(literacy_acquisition_kernel__whole_language_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(literacy_acquisition_kernel__whole_language_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.68 for the interval's end: the instructional model leaves a substantial share of children without working word recognition, and that cost falls almost entirely on families who cannot route around it. Suppression at 0.55 is the force needed to keep the alternative out of the curriculum: credentialing requirements, material adoption, and professional norms that coded phonics as developmentally inappropriate. It is not raw coercion, which is why it sits mid-range, and its trajectory peaks around the interval's middle and declines once independent reviews became public and the enforcement could no longer be overt. Theater rises from 0.12 to 0.42 because meaning-based activity is real for children who already read while a growing share of classroom activity is ritual performance of literate behavior by children who cannot decode it. Accessibility collapse stays moderate (0.40): the alternative was always available in principle to anyone who looked. Resistance is high (0.70) because the families bearing the cost have actively fought it through advocacy, litigation, and legislation. All three series share one time grid so each metric is authored at every examined point. The claim and the metrics are authored independently: I claim tangled_rope because the pedagogy does genuine coordination work while extracting asymmetrically, and the magnitudes are what I believe is descriptively true rather than values tuned to produce that claim.
 *
 * PERSPECTIVAL GAP:
 *   From the teacher-education and classroom-teacher seats this is professional practice: judgment exercised on children's behalf, where the costs of changing (retraining, materials, standing with colleagues, a professional identity defined against drill) are immediate and personal while the benefits of changing accrue years later to other people's children. From the payer seats the same structure is a closed door: the instruction they need is the instruction the orthodoxy calls harmful, their objections are processed as evidence of their child's deficits, and their only exit is money they may not have. The same constraint therefore reads as a valued service from one seat and as an enforced deprivation from another, and the engine should compute that divergence from the authored structure rather than have it asserted here.
 *
 * DIRECTIONALITY LOGIC:
 *   teacher_education_programs is a beneficiary with institutional power and constrained exit: the orthodoxy underwrites its authority to define reading expertise, and switching would write off faculty expertise and materials. whole_language_teachers is a beneficiary on identity grounds with constrained exit: it collects professional standing, not revenue. students_print_rich_homes is a beneficiary with mobile exit: the method fits what they already bring, and their families can supplement or relocate. students_without_home_literacy_support and struggling_readers_dyslexic_students are victims with trapped exit and no power: they cannot buy, move, or refuse. parents_of_struggling_readers are victims with constrained exit: some can pay for tutoring or relocation, many cannot, and objecting risks their standing with the teachers their children see daily. dyslexia_advocacy_organizations sit outside the decision channels rather than inside them. cognitive_science_reading_researchers are neither paid by the arrangement nor administered by it. Beneficiary declaration and exit options are the whole input; the engine derives d from them.
 *
 * MANDATROPHY ANALYSIS:
 *   The live risk is mislabeling in either direction. Calling this pure extraction would ignore that the arrangement really does coordinate a heterogeneous workforce around a workable instructional object and that some children genuinely thrive in it. Calling it pure coordination would ignore that the costs are concentrated on children who had no voice in choosing the method and no means of exit. Declaring beneficiaries, victims, and active enforcement together puts the structure in the hybrid case rather than at either pole. The genealogy interview is deliberately not resolved in the arrangement's own favor: the founding problem is marked contested and the disappearance verdict is world_rearranges, the honest pair for an institution that is load-bearing but whose justification is disputed. What the classification buys is the conditional structure: if the motivation-harm premise were confirmed and the code-learning premise sound, the same structure would be a rope with a distributional complaint attached; if the coordination function were shown to be cover, the same structure would be a snare. That conditional is carried as an omega rather than decided here.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_identity,
    'This constraint is one reading (whole_language_reading) of the contested kernel literacy_acquisition_kernel. Where is the disagreement between readings actually located: in the empirical question of how word recognition develops, or in the normative question of what early reading should be for?',
    'Separate the falsifiable claim (code knowledge emerges from context exposure) from the value claim (authentic engagement matters more than early accuracy) and ask which one each reading''s classification actually turns on.',
    'If the disagreement is empirical, evidence can move readings toward or away from each other and epsilon is a measurement; if it is about the aims of literacy education, the readings coexist as different value commitments and the per-seat classification differs by what each seat values rather than by what is true.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_identity, conceptual, 'Where the disagreement between readings of the literacy acquisition kernel is located.').

omega_variable(
    sibling_reading_structural_delta,
    'What would change structurally under a sibling reading? Under phonics_reading or structured_literacy_reading the beneficiary set would invert: the identity gain moves from the whole-language teacher corps toward reading specialists, diagnosticians, and curriculum publishers, while classroom teachers lose discretion and become executors of a sequence.',
    'Compare the compiled beneficiary, victim, and exit-option declarations of the sibling stories once all four readings exist as separate constraints.',
    'If the sibling readings invert the seat classification, this reading''s beneficiary structure is a property of the pedagogy''s institutional form rather than of literacy acquisition itself, which raises the question of what the arrangement is really coordinating.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(sibling_reading_structural_delta, conceptual, 'Structural difference between this reading and its siblings.').

omega_variable(
    coordination_or_cover,
    'Is the meaning-first pedagogy a genuine coordination function that also extracts, or is the coordination story cover for an arrangement that persists on professional interest alone?',
    'Test whether the coordination work survives if the extraction is removed: would teachers still organize around authentic text and shared professional norms if explicit code instruction were mandated inside that framework? Districts that imposed structured literacy inside workshop-model schools bear directly on this.',
    'If the coordination survives, the constraint is a hybrid and the remedy concerns redistribution of instructional time. If it collapses, the constraint is pure extraction and the remedy is displacement of the arrangement.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(coordination_or_cover, empirical, 'Whether the pedagogy coordinates or merely covers extraction.').

omega_variable(
    home_literacy_confound,
    'How much of the visible success of whole-language classrooms is a home-literacy effect rather than an effect of the pedagogy?',
    'Random assignment or regression discontinuity on children matched for home print exposure and oral vocabulary, with word-recognition outcomes measured separately from comprehension outcomes.',
    'If most of the success is home-provided, the coordination credited to the pedagogy is overstated and the authored extractiveness is understated; if the pedagogy adds independent value for all children, epsilon is too high.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(home_literacy_confound, empirical, 'Separating home-literacy effects from pedagogical effects.').

omega_variable(
    motivation_harm_hypothesis,
    'Does explicit decoding instruction measurably reduce reading motivation, net of the comprehension gains it enables?',
    'Longitudinal studies with motivation measures in classrooms that randomize code-emphasis intensity while holding text richness constant.',
    'If the harm is confirmed, part of the extraction measured here is a genuine price of the alternative rather than a cost of this arrangement, and the reading''s founding problem stays live. If it is not confirmed, the harm premise is a rationalization and the arrangement''s persistence is institutional inertia.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(motivation_harm_hypothesis, empirical, 'Whether explicit code instruction harms motivation.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(literacy_acquisition_kernel__whole_language_reading, 0, 40).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(lite_tr_t0, literacy_acquisition_kernel__whole_language_reading, theater_ratio, 0, 0.12).
narrative_ontology:measurement(lite_tr_t8, literacy_acquisition_kernel__whole_language_reading, theater_ratio, 8, 0.18).
narrative_ontology:measurement(lite_tr_t16, literacy_acquisition_kernel__whole_language_reading, theater_ratio, 16, 0.27).
narrative_ontology:measurement(lite_tr_t24, literacy_acquisition_kernel__whole_language_reading, theater_ratio, 24, 0.35).
narrative_ontology:measurement(lite_tr_t32, literacy_acquisition_kernel__whole_language_reading, theater_ratio, 32, 0.39).
narrative_ontology:measurement(lite_tr_t40, literacy_acquisition_kernel__whole_language_reading, theater_ratio, 40, 0.42).

% Extraction over time
narrative_ontology:measurement(lite_be_t0, literacy_acquisition_kernel__whole_language_reading, base_extractiveness, 0, 0.4).
narrative_ontology:measurement(lite_be_t8, literacy_acquisition_kernel__whole_language_reading, base_extractiveness, 8, 0.47).
narrative_ontology:measurement(lite_be_t16, literacy_acquisition_kernel__whole_language_reading, base_extractiveness, 16, 0.55).
narrative_ontology:measurement(lite_be_t24, literacy_acquisition_kernel__whole_language_reading, base_extractiveness, 24, 0.62).
narrative_ontology:measurement(lite_be_t32, literacy_acquisition_kernel__whole_language_reading, base_extractiveness, 32, 0.66).
narrative_ontology:measurement(lite_be_t40, literacy_acquisition_kernel__whole_language_reading, base_extractiveness, 40, 0.68).

% Suppression requirement over time
narrative_ontology:measurement(lite_su_t0, literacy_acquisition_kernel__whole_language_reading, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(lite_su_t8, literacy_acquisition_kernel__whole_language_reading, suppression_requirement, 8, 0.44).
narrative_ontology:measurement(lite_su_t16, literacy_acquisition_kernel__whole_language_reading, suppression_requirement, 16, 0.6).
narrative_ontology:measurement(lite_su_t24, literacy_acquisition_kernel__whole_language_reading, suppression_requirement, 24, 0.68).
narrative_ontology:measurement(lite_su_t32, literacy_acquisition_kernel__whole_language_reading, suppression_requirement, 32, 0.63).
narrative_ontology:measurement(lite_su_t40, literacy_acquisition_kernel__whole_language_reading, suppression_requirement, 40, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(literacy_acquisition_kernel__whole_language_reading, identity_coordination).
narrative_ontology:affects_constraint(literacy_acquisition_kernel__whole_language_reading, balanced_literacy_reading).
narrative_ontology:affects_constraint(literacy_acquisition_kernel__whole_language_reading, structured_literacy_reading).

% DUAL FORMULATION NOTE:
% The literacy acquisition kernel has four declared readings, each authored as its own constraint with its own epsilon, beneficiary set, and stakeholders. They are linked rather than merged because the same observable classroom yields very different extraction estimates depending on which reading's account of acquisition is assumed: whole language influences balanced literacy genealogically (balanced literacy is the compromise that absorbed its legitimacy crisis) and stands in a shared live dispute with structured literacy. Network edges here are for contamination propagation across the family, not for adjudicating which reading is correct.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

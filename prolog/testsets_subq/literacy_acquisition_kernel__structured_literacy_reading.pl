% ============================================================================
% CONSTRAINT STORY: literacy_acquisition_kernel__structured_literacy_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_literacy_acquisition_kernel__structured_literacy_reading, []).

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
 *   constraint_id: literacy_acquisition_kernel__structured_literacy_reading
 *   human_readable: Structured Literacy (Orton-Gillingham-Derived) Reading Instruction Mandate
 *   domain: educational_psychology/literacy_pedagogy/cognitive_science
 *
 * SUMMARY:
 *   Structured literacy holds that reading acquisition requires explicit,
 *   systematic, cumulative instruction in phonological awareness, phonics,
 *   fluency, vocabulary, and comprehension, delivered by teachers trained to
 *   observe and adjust the sequence. It originates in the Orton-Gillingham
 *   clinical tradition for students with dyslexia and has become the
 *   organizing standard for dyslexia legislation, teacher certification, and
 *   commercial curricula. The constraint genuinely coordinates: it gives
 *   schools a common sequence, a common diagnostic language, and a portable
 *   definition of adequate instruction. It also carries asymmetric
 *   extraction: mandated training and certification costs fall on general
 *   education teachers and district budgets, while certification revenue and
 *   curriculum sales accrue to the professional bodies and publishers that
 *   define fidelity. The claimed type is tangled_rope: real coordination with
 *   real extraction riding on the same structure. The metrics were authored
 *   independently of the claim and describe a constraint whose extractive
 *   footprint has grown with its mandate.
 *
 * KEY AGENTS:
 *   - students_with_learning_disabilities: Primary beneficiary (powerless/trapped) â receive explicit cumulative instruction that reduces reading failure, but access depends on identification and placement
 *   - general_education_teachers: Primary payer (moderate/constrained) â bear mandated training hours, certification fees, and curriculum-fidelity requirements
 *   - specialized_literacy_credentialing_bodies: Agenda setter and beneficiary (organized/arbitrage) â define what counts as structured literacy and collect certification revenue
 *   - structured_literacy_curriculum_publishers: Beneficiary (organized/mobile) â sell scripted curricula, assessments, and professional development tied to mandates
 *   - state_education_policymakers: Agenda setter (institutional/constrained) â enact screening and instruction mandates, often under parent-advocacy pressure
 *   - school_district_administrators: Agenda setter (institutional/constrained) â implement mandates with fixed budgets, choosing curricula and training vendors
 *   - parents_of_struggling_readers: Beneficiary and secondary payer (organized/biographical) â gain advocacy leverage and intervention access, pay for evaluations and tutoring while waiting
 *   - school_psychologists: Agenda setter and gatekeeper (moderate/constrained) â administer dyslexia identification, controlling access to the beneficiary slot
 *   - whole_language_teacher_educators: Excluded (organized/constrained) â their pedagogical framework is displaced from the tables where standards are written
 *   - multilingual_learners: Excluded (powerless/trapped) â mandates are built around English-L1 dyslexia evidence and their needs are unrepresented
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(literacy_acquisition_kernel__structured_literacy_reading, 0.48).
domain_priors:suppression_score(literacy_acquisition_kernel__structured_literacy_reading, 0.42).
domain_priors:theater_ratio(literacy_acquisition_kernel__structured_literacy_reading, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(literacy_acquisition_kernel__structured_literacy_reading, extractiveness, 0.48).
narrative_ontology:constraint_metric(literacy_acquisition_kernel__structured_literacy_reading, suppression_requirement, 0.42).
narrative_ontology:constraint_metric(literacy_acquisition_kernel__structured_literacy_reading, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(literacy_acquisition_kernel__structured_literacy_reading, accessibility_collapse, 0.35).
narrative_ontology:constraint_metric(literacy_acquisition_kernel__structured_literacy_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(literacy_acquisition_kernel__structured_literacy_reading, tangled_rope).
narrative_ontology:human_readable(literacy_acquisition_kernel__structured_literacy_reading, "Structured Literacy (Orton-Gillingham-Derived) Reading Instruction Mandate").
narrative_ontology:topic_domain(literacy_acquisition_kernel__structured_literacy_reading, "educational_psychology/literacy_pedagogy/cognitive_science").

domain_priors:requires_active_enforcement(literacy_acquisition_kernel__structured_literacy_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(literacy_acquisition_kernel__structured_literacy_reading, '811407f4-f038-458d-a04c-37271a5febc6').
narrative_ontology:cs_kernel_codification('811407f4-f038-458d-a04c-37271a5febc6', formalized).
narrative_ontology:cs_authority_grounding('811407f4-f038-458d-a04c-37271a5febc6', expertise).
narrative_ontology:cs_interpretation_layer_present('811407f4-f038-458d-a04c-37271a5febc6').
narrative_ontology:cs_reading_relation('811407f4-f038-458d-a04c-37271a5febc6', literacy_acquisition_kernel__phonics_reading, coexists_with).
narrative_ontology:cs_reading_relation('811407f4-f038-458d-a04c-37271a5febc6', literacy_acquisition_kernel__balanced_literacy_reading, influences).
narrative_ontology:cs_reading_relation('811407f4-f038-458d-a04c-37271a5febc6', literacy_acquisition_kernel__whole_language_reading, forecloses).
narrative_ontology:cs_axiom('811407f4-f038-458d-a04c-37271a5febc6', foundational, cumulative_multisensory_code_sequence_required).
narrative_ontology:cs_axiom_status(cumulative_multisensory_code_sequence_required, holdable).
narrative_ontology:cs_axiom_grounding('811407f4-f038-458d-a04c-37271a5febc6', cumulative_multisensory_code_sequence_required, empirically_contingent).
narrative_ontology:cs_axiom('811407f4-f038-458d-a04c-37271a5febc6', foundational, all_five_language_components_explicitly_taught).
narrative_ontology:cs_axiom_status(all_five_language_components_explicitly_taught, holdable).
narrative_ontology:cs_axiom_grounding('811407f4-f038-458d-a04c-37271a5febc6', all_five_language_components_explicitly_taught, empirically_contingent).
narrative_ontology:cs_axiom('811407f4-f038-458d-a04c-37271a5febc6', secondary, dyslexia_designed_instruction_scales_universally).
narrative_ontology:cs_axiom_status(dyslexia_designed_instruction_scales_universally, holdable).
narrative_ontology:cs_axiom_grounding('811407f4-f038-458d-a04c-37271a5febc6', dyslexia_designed_instruction_scales_universally, empirically_contingent).
narrative_ontology:cs_reference_frame('811407f4-f038-458d-a04c-37271a5febc6', clinical_multisensory_diagnostic_prescriptive_tutoring).
narrative_ontology:cs_drift_state('811407f4-f038-458d-a04c-37271a5febc6', contemporary_universal_mandate_era, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('811407f4-f038-458d-a04c-37271a5febc6', '').
narrative_ontology:cs_kernel_id(literacy_acquisition_kernel__structured_literacy_reading, literacy_acquisition_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(literacy_acquisition_kernel__structured_literacy_reading, students_with_learning_disabilities).
narrative_ontology:constraint_beneficiary(literacy_acquisition_kernel__structured_literacy_reading, specialized_literacy_credentialing_bodies).
narrative_ontology:constraint_beneficiary(literacy_acquisition_kernel__structured_literacy_reading, structured_literacy_curriculum_publishers).
narrative_ontology:constraint_victim(literacy_acquisition_kernel__structured_literacy_reading, general_education_teachers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(literacy_acquisition_kernel__structured_literacy_reading, parents_of_struggling_readers).
narrative_ontology:constraint_victim(literacy_acquisition_kernel__structured_literacy_reading, parents_of_struggling_readers).
narrative_ontology:constraint_vindicates(literacy_acquisition_kernel__structured_literacy_reading, explicit_systematic_code_instruction).
narrative_ontology:constraint_vindicates(literacy_acquisition_kernel__structured_literacy_reading, cumulative_scope_and_sequence).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Attend compulsory school and receive the explicit, cumulative instruction the arrangement prescribes. For a student with word-level reading disability the arrangement is the main route to decoding skill, fluency, and access to the rest of the curriculum, and it reduces the risk of the failure dyslexia otherwise produces. Exit is not available: leaving means leaving school, and access to the intervention depends on adults who control testing and placement.
narrative_ontology:constraint_stakeholder(literacy_acquisition_kernel__structured_literacy_reading, students_with_learning_disabilities, beneficiary,
    powerless, biographical, trapped, local).

% Deliver the prescribed sequence to whole classes and must complete training, certification, and curriculum-fidelity routines to do so. They bear the cost in unpaid training hours, certification fees, and reduced discretion over method, while also seeing real gains in students' decoding. Exit is constrained: they can leave the profession or change districts, but districts under a mandate require the same credential.
narrative_ontology:constraint_stakeholder(literacy_acquisition_kernel__structured_literacy_reading, general_education_teachers, payer,
    moderate, biographical, constrained, national).

% Define what counts as structured literacy through standards, accreditation, and certification, and adjudicate who may teach it. They collect certification and training revenue from teachers and districts required to comply, and their standards are the reference legislation and curricula cite. Their credential is portable across jurisdictions, so their authority does not depend on any single school system.
narrative_ontology:constraint_stakeholder(literacy_acquisition_kernel__structured_literacy_reading, specialized_literacy_credentialing_bodies, agenda_setter,
    organized, generational, arbitrage, national).
narrative_ontology:stakeholder_secondary_role(literacy_acquisition_kernel__structured_literacy_reading, specialized_literacy_credentialing_bodies, beneficiary).

% Sell scripted curricula, assessments, decodable texts, and professional-development packages that districts adopt to satisfy mandates. They collect revenue from district budgets and bear none of the classroom cost. Their position is mobile: they can reorient products to whatever standard the credentialing bodies set, and they fund advocacy and research that keeps the mandate expanding.
narrative_ontology:constraint_stakeholder(literacy_acquisition_kernel__structured_literacy_reading, structured_literacy_curriculum_publishers, beneficiary,
    organized, generational, mobile, national).

% Enact screening, instruction, and teacher-preparation mandates, usually in response to parent advocacy and publicized reading failure. They create the legal demand for credentials and curricula, but their budget authority is constrained by competing claims and they rely on the same professional bodies for implementation guidance.
narrative_ontology:constraint_stakeholder(literacy_acquisition_kernel__structured_literacy_reading, state_education_policymakers, agenda_setter,
    institutional, generational, constrained, national).

% Choose curricula, training vendors, and screening tools and enforce fidelity within fixed budgets. They implement state mandates while allocating costs across salaries, materials, and training. They cannot opt out of the mandate, only choose how to comply, and they answer both to state agencies and to local boards.
narrative_ontology:constraint_stakeholder(literacy_acquisition_kernel__structured_literacy_reading, school_district_administrators, agenda_setter,
    institutional, biographical, constrained, regional).

% Advocate for identification and services for their children at substantial personal cost. Dyslexia mandates give them legal purchase on school systems and they receive the long-run benefit of their children learning to read. They also pay: private evaluations, tutoring while waiting for placement, and the labor of advocacy. Exit is constrained by school assignment and by the wait for publicly funded services.
narrative_ontology:constraint_stakeholder(literacy_acquisition_kernel__structured_literacy_reading, parents_of_struggling_readers, beneficiary,
    organized, biographical, constrained, local).
narrative_ontology:stakeholder_secondary_role(literacy_acquisition_kernel__structured_literacy_reading, parents_of_struggling_readers, payer).

% Administer the assessments that determine which students are identified with dyslexia and therefore who receives the intervention. They control the gate to the beneficiary slot with limited time and staffing, carry caseload and documentation pressure, and their professional criterion is what schools cite when services are granted or denied.
narrative_ontology:constraint_stakeholder(literacy_acquisition_kernel__structured_literacy_reading, school_psychologists, agenda_setter,
    moderate, biographical, constrained, regional).

% Train teachers in a meaning-centered framework that the arrangement's standards displace. They would argue that the mandate narrows reading instruction to code work and ignores evidence on authentic text engagement, but standards and legislation are written without their participation. Their exit is constrained: they can keep teaching within the mandate or leave teacher education.
narrative_ontology:constraint_stakeholder(literacy_acquisition_kernel__structured_literacy_reading, whole_language_teacher_educators, excluded,
    organized, biographical, constrained, national).

% Receive the same mandated instruction even though identification criteria and the evidence base are built around English-L1 dyslexia. Their families have little representation in the policy process that writes the mandates. They are trapped in the compulsory system with no route into an evidence base constructed for them, and the arrangement neither recognizes their difference nor provides a distinct path.
narrative_ontology:constraint_stakeholder(literacy_acquisition_kernel__structured_literacy_reading, multilingual_learners, excluded,
    powerless, biographical, trapped, local).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(literacy_acquisition_kernel__structured_literacy_reading, specialized_literacy_credentialing_bodies).
narrative_ontology:fixing_cost_class(literacy_acquisition_kernel__structured_literacy_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared ordered sequence and vocabulary for teaching the alphabetic code and language comprehension, so instruction is cumulative across grades and portable across teachers, schools, and published materials, and gives diagnosticians and teachers a common standard for what counts as adequate reading instruction.
% TRANSFER_FUNCTION: Moves instructional time, tuition money, and mandatory training hours from teachers, families, and district budgets to credentialing bodies, curriculum publishers, and professional-development providers; moves decoding skill, fluency, and comprehension gains to students, with the largest documented gains for students with word-level reading disabilities.
% ABSENT_VOICES: Whole-language teacher educators, displaced from the tables where standards are written; multilingual learners and their families, whose needs are not represented in an evidence base built on English-L1 dyslexia samples; and students who do not respond to structured literacy and need a different approach, who have no seat in fidelity-driven implementation.
% DISAPPEARANCE_RATIONALE: Overnight disappearance would remove screening mandates, certification requirements, scripted curricula, and the dyslexia-advocacy settlement that produced them: credentialing bodies and publishers lose a revenue base, teachers lose mandated training obligations, and students with word-level reading disability lose the intervention pathway the arrangement institutionalized. Reading instruction would revert to local professional judgment, which is the condition the arrangement was built to displace.
% FOUNDING_PROBLEM: Children with dyslexia, and many other children, were not learning to read in meaning-centered classrooms: word-level skills were neither taught explicitly nor sequenced cumulatively, teachers had no shared standard for identifying reading failure, and diagnosis came late, after repeated failure.
% FOUNDING_PROBLEM_CORROBORATION: Outside the benefiting parties, the National Reading Panel (2000) and the Rose Review (2006) corroborate explicit systematic phonics as effective, while independent meta-analysis of Orton-Gillingham-based programs (Ritchey and Goeke, 2006) finds them effective but not established as superior to generic explicit phonics. Credentialing bodies and publishers attest the problem is still live; independent reading researchers attest the phonics half is substantially solved and the multisensory five-component package remains contested.
narrative_ontology:disappearance_verdict(literacy_acquisition_kernel__structured_literacy_reading, world_rearranges).
narrative_ontology:founding_problem_status(literacy_acquisition_kernel__structured_literacy_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(literacy_acquisition_kernel__structured_literacy_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(literacy_acquisition_kernel__structured_literacy_reading, 'none', 1).
narrative_ontology:epsilon_provenance(literacy_acquisition_kernel__structured_literacy_reading, 0.48, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(literacy_acquisition_kernel__structured_literacy_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(literacy_acquisition_kernel__structured_literacy_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(literacy_acquisition_kernel__structured_literacy_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The interval 0-30 indexes institutional history: T=0 is the clinical Orton-Gillingham era, when multisensory instruction was delivered by specialists to identified dyslexic students; T=30 is the mid-2020s mandate era, in which structured literacy is written into state law, teacher-preparation accreditation, and commercial curricula. The three tracked metrics share one six-point grid so no metric is sampled where another is absent. Extractiveness rises from 0.22 to 0.48 as the arrangement's economic footprint grows: certification requirements, scripted curricula, assessment products, and mandated professional development all expand, and a growing share of the transfer is decoupled from the marginal cost of teaching a child to decode. Suppression_requirement is tracked because the narrative specifically traces enforcement-capacity change from voluntary clinical practice to legislated compliance; it rises from 0.18 to 0.42 as compliance becomes legal rather than voluntary, while remaining administrative rather than physical and while alternatives (whole language, balanced literacy, private schooling) stay available. Theater rises from 0.12 to 0.30: multisensory routines and fidelity checklists have a partly performative quality, but the core instruction is real, so the ratio stays well below piton range. Accessibility collapse is low (0.35) because competing approaches remain widely practiced and legally available in many jurisdictions. Resistance (0.45) reflects active opposition from whole-language educators and teacher bargaining over unfunded mandates. These values are descriptive judgments, authored independently of the claimed type and not tuned to produce a classification.
 *
 * PERSPECTIVAL GAP:
 *   From the student beneficiary seat the constraint is a subsidy: intervention that reduces failure, with the trap being compulsory schooling rather than the constraint itself. From the teacher payer seat it is an extraction: mandatory unpaid training and reduced autonomy, with much of the benefit flowing to credentialing bodies and publishers. From the credentialing body's seat it is coordination: standards that produce competent instruction and a portable professional identity, with fees as the cost of maintaining standards. From the publisher's seat it is a market. The engine computes these per-seat types from the same structural data; the authored claim does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   Declared beneficiaries are students_with_learning_disabilities (subsidized by the intervention, trapped by compulsory schooling), specialized_literacy_credentialing_bodies (collect fees and standard-setting authority), and structured_literacy_curriculum_publishers (collect sales). Declared victims are general_education_teachers, who bear the training and fidelity costs. The derivation should place teachers nearest the target end because they are constrained by mandate and pay in time and money; students near the beneficiary end despite being trapped, because the instruction is aimed at their benefit; credentialing bodies near the beneficiary end with arbitrage exit; publishers near the beneficiary end with mobile exit. No directionality overrides are declared: the structural declarations already produce those values, and an override would only be warranted if the derivation misread a seat.
 *
 * MANDATROPHY ANALYSIS:
 *   The R5 mismatch consumer reads founding_problem_status crossed with disappearance_verdict. Here status is contested and the verdict is world_rearranges, so no capture or zombie flag is produced and no mandatrophy resolution is asserted. That is honest: the founding problem (unexplicit, unsequenced word-level instruction) is genuinely solved in part, yet the arrangement also supplies real intervention benefits, so 'dead mandate' and 'live problem' are each partly true. Claiming tangled_rope rather than snare prevents mislabeling genuine coordination as pure extraction; the declared victims and the credentialing capture prevent mislabeling extraction as pure coordination. If independent evidence established that generic explicit phonics suffices and the specialized credentialing persisted anyway, the consumer would then read status=dead with world_rearranges and flag capture. Fixing cost is authored prohibitive: removal would require reversing legislative mandates, accreditation standards, and a parent-advocacy coalition while risking real intervention gains; trimming the credentialing rent is cheaper but is not removal.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_identity_fourth_reading_or_phonics_variant,
    'Is structured literacy a fourth distinct reading of the literacy acquisition kernel or a comprehensive variant of the phonics reading?',
    'Compare the sibling stories'' structural profiles: if structured literacy''s extractiveness, victim set, and authority grounding differ from phonics_reading''s by a wide margin, the fourth-reading decomposition holds; if they fall within measurement noise, it is one constraint under two labels.',
    'If it is a phonics variant, the corpus double-counts one constraint; if distinct, merging them would violate epsilon-invariance by averaging a clinical-specialist extraction profile with a decoding-first profile.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_identity_fourth_reading_or_phonics_variant, conceptual, 'Whether the structured literacy reading is its own constraint or a variant of phonics_reading.').

omega_variable(
    sibling_reading_structural_delta,
    'What would the sibling readings change structurally if they were in force instead of this one?',
    'Read the siblings side by side: whole_language_reading would remove the explicit code sequence, zeroing both the training-requirement extraction and the dyslexia intervention benefit; balanced_literacy_reading would keep both components but spread authority across classroom teachers rather than credentialed specialists; phonics_reading would retain only the decoding component and drop fluency, vocabulary, and comprehension instruction.',
    'Locates the disagreement specifically at the multisensory-cumulative component and the five-component comprehensiveness claim, not at the presence of phonics.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(sibling_reading_structural_delta, conceptual, 'The structural delta between this reading and its siblings.').

omega_variable(
    multisensory_cumulative_component_necessity,
    'Does the multisensory, cumulative Orton-Gillingham component produce better outcomes than generic explicit systematic phonics, or is the effective ingredient the explicit code instruction alone?',
    'Head-to-head randomized comparisons of OG-derived programs against non-OG explicit systematic phonics programs with fidelity and dosage controlled; existing meta-analytic evidence finds both effective and does not establish OG superiority.',
    'If generic phonics is equally effective, the training-requirement extraction (specialized certification) is not justified by student benefit and the constraint''s extractiveness for teachers reads as extraction with a thin coordination cover; if OG is superior, the credentialing burden is part of the coordination cost.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(multisensory_cumulative_component_necessity, empirical, 'Whether the OG-specific multisensory-cumulative component adds value over generic explicit phonics.').

omega_variable(
    training_extraction_vs_coordination_cost,
    'How much of the mandated training and certification cost is necessary coordination cost (competent delivery of explicit instruction) versus rent collected at a credentialing gate?',
    'Cost accounting of training hours, certification fees, and curriculum purchases against measured student outcomes; comparison of jurisdictions with publicly funded training and open materials against those with privately purchased credentials.',
    'A wide gap establishes the credentialing gate as rent and supports public funding and open curricula; a narrow gap supports the current professional-standard structure as the price of skilled instruction.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(training_extraction_vs_coordination_cost, empirical, 'Whether training requirements are coordination cost or credential rent.').

omega_variable(
    universal_applicability_claim,
    'Is structured literacy as beneficial for typically developing readers and multilingual learners as for students with dyslexia, as the reading asserts when it says ''applicable universally''?',
    'Tier-1 trials comparing structured literacy with other comprehensive approaches for non-dyslexic populations, plus separate trials for English learners whose first orthography differs.',
    'If the benefit is concentrated in word-level disability, the universal mandate is an overreach that spreads the extraction to all students while the benefit stays with a minority; if broadly beneficial, the mandate''s scope is proportional to its coordination function.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(universal_applicability_claim, empirical, 'Whether the universal applicability claim is supported beyond the dyslexia population.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(literacy_acquisition_kernel__structured_literacy_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(lite_tr_t0, literacy_acquisition_kernel__structured_literacy_reading, theater_ratio, 0, 0.12).
narrative_ontology:measurement(lite_tr_t6, literacy_acquisition_kernel__structured_literacy_reading, theater_ratio, 6, 0.15).
narrative_ontology:measurement(lite_tr_t12, literacy_acquisition_kernel__structured_literacy_reading, theater_ratio, 12, 0.19).
narrative_ontology:measurement(lite_tr_t18, literacy_acquisition_kernel__structured_literacy_reading, theater_ratio, 18, 0.23).
narrative_ontology:measurement(lite_tr_t24, literacy_acquisition_kernel__structured_literacy_reading, theater_ratio, 24, 0.27).
narrative_ontology:measurement(lite_tr_t30, literacy_acquisition_kernel__structured_literacy_reading, theater_ratio, 30, 0.3).

% Extraction over time
narrative_ontology:measurement(lite_be_t0, literacy_acquisition_kernel__structured_literacy_reading, base_extractiveness, 0, 0.22).
narrative_ontology:measurement(lite_be_t6, literacy_acquisition_kernel__structured_literacy_reading, base_extractiveness, 6, 0.27).
narrative_ontology:measurement(lite_be_t12, literacy_acquisition_kernel__structured_literacy_reading, base_extractiveness, 12, 0.33).
narrative_ontology:measurement(lite_be_t18, literacy_acquisition_kernel__structured_literacy_reading, base_extractiveness, 18, 0.38).
narrative_ontology:measurement(lite_be_t24, literacy_acquisition_kernel__structured_literacy_reading, base_extractiveness, 24, 0.44).
narrative_ontology:measurement(lite_be_t30, literacy_acquisition_kernel__structured_literacy_reading, base_extractiveness, 30, 0.48).

% Suppression requirement over time
narrative_ontology:measurement(lite_su_t0, literacy_acquisition_kernel__structured_literacy_reading, suppression_requirement, 0, 0.18).
narrative_ontology:measurement(lite_su_t6, literacy_acquisition_kernel__structured_literacy_reading, suppression_requirement, 6, 0.22).
narrative_ontology:measurement(lite_su_t12, literacy_acquisition_kernel__structured_literacy_reading, suppression_requirement, 12, 0.27).
narrative_ontology:measurement(lite_su_t18, literacy_acquisition_kernel__structured_literacy_reading, suppression_requirement, 18, 0.32).
narrative_ontology:measurement(lite_su_t24, literacy_acquisition_kernel__structured_literacy_reading, suppression_requirement, 24, 0.38).
narrative_ontology:measurement(lite_su_t30, literacy_acquisition_kernel__structured_literacy_reading, suppression_requirement, 30, 0.42).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(literacy_acquisition_kernel__structured_literacy_reading, identity_coordination).
narrative_ontology:affects_constraint(literacy_acquisition_kernel__structured_literacy_reading, literacy_acquisition_kernel__phonics_reading).
narrative_ontology:affects_constraint(literacy_acquisition_kernel__structured_literacy_reading, literacy_acquisition_kernel__balanced_literacy_reading).
narrative_ontology:affects_constraint(literacy_acquisition_kernel__structured_literacy_reading, literacy_acquisition_kernel__whole_language_reading).

% DUAL FORMULATION NOTE:
% Constraint family decomposition of the literacy acquisition kernel: phonics_reading (decoding-first), structured_literacy_reading (this story: five-component, OG-derived, dyslexia-origin with universal claims), balanced_literacy_reading (both components, teacher-distributed authority), whole_language_reading (meaning-first). Each reading has a distinct extractiveness profile over the same referent (the standing arrangement of reading instruction), so they are separate constraints rather than one constraint with a measurement parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

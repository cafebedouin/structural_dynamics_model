% ============================================================================
% CONSTRAINT STORY: reading_acquisition_legitimacy__phonics_decoding_primacy
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_reading_acquisition_legitimacy__phonics_decoding_primacy, []).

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
 *   constraint_id: reading_acquisition_legitimacy__phonics_decoding_primacy
 *   human_readable: Reading Acquisition Legitimacy: Phonics Decoding Primacy
 *   domain: education/literacy_pedagogy
 *
 * SUMMARY:
 *   Reading acquisition is the first high-stakes institutional judgment most
 *   people receive: whether a child is a reader decides grouping, referral,
 *   retention, self-concept, and eventually opportunity. The constraint is
 *   the legitimacy structure that decides who may teach reading, what
 *   materials count as evidence-based, how failure is explained, and which
 *   assessments define progress. Read through phonics decoding primacy,
 *   reading is decoding an alphabetic code, and instruction is legitimate
 *   when it makes the alphabetic principle explicit: systematic letter-sound
 *   sequences, decodable texts, the teacher as direct instructor, and early
 *   decoding assessments that catch struggling readers before failure
 *   compounds. The standing arrangement under contest is the
 *   professional-pedagogical regime that certifies teachers, sells curricula,
 *   administers assessments, and attributes reading failure to children and
 *   families. From this reading's seat that regime solves a genuine
 *   coordination problem, since a shared code must be transmitted at
 *   population scale, while concentrating gains in credentialing and
 *   curriculum markets and converting instructional failure into children's
 *   deficits.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(reading_acquisition_legitimacy__phonics_decoding_primacy, 0.58).
domain_priors:suppression_score(reading_acquisition_legitimacy__phonics_decoding_primacy, 0.66).
domain_priors:theater_ratio(reading_acquisition_legitimacy__phonics_decoding_primacy, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(reading_acquisition_legitimacy__phonics_decoding_primacy, extractiveness, 0.58).
narrative_ontology:constraint_metric(reading_acquisition_legitimacy__phonics_decoding_primacy, suppression_requirement, 0.66).
narrative_ontology:constraint_metric(reading_acquisition_legitimacy__phonics_decoding_primacy, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(reading_acquisition_legitimacy__phonics_decoding_primacy, accessibility_collapse, 0.62).
narrative_ontology:constraint_metric(reading_acquisition_legitimacy__phonics_decoding_primacy, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(reading_acquisition_legitimacy__phonics_decoding_primacy, tangled_rope).
narrative_ontology:human_readable(reading_acquisition_legitimacy__phonics_decoding_primacy, "Reading Acquisition Legitimacy: Phonics Decoding Primacy").
narrative_ontology:topic_domain(reading_acquisition_legitimacy__phonics_decoding_primacy, "education/literacy_pedagogy").

domain_priors:requires_active_enforcement(reading_acquisition_legitimacy__phonics_decoding_primacy).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(reading_acquisition_legitimacy__phonics_decoding_primacy, '2f7abb34-57e4-4397-b20f-4eee51ea906a').
narrative_ontology:cs_kernel_codification('2f7abb34-57e4-4397-b20f-4eee51ea906a', formalized).
narrative_ontology:cs_authority_grounding('2f7abb34-57e4-4397-b20f-4eee51ea906a', expertise).
narrative_ontology:cs_interpretation_layer_present('2f7abb34-57e4-4397-b20f-4eee51ea906a').
narrative_ontology:cs_reading_relation('2f7abb34-57e4-4397-b20f-4eee51ea906a', reading_acquisition_legitimacy__whole_language_meaning_primacy, forecloses).
narrative_ontology:cs_reading_relation('2f7abb34-57e4-4397-b20f-4eee51ea906a', reading_acquisition_legitimacy__balanced_literacy_integration, influences).
narrative_ontology:cs_reading_relation('2f7abb34-57e4-4397-b20f-4eee51ea906a', reading_acquisition_legitimacy__structured_literacy_remediation, coexists_with).
narrative_ontology:cs_axiom('2f7abb34-57e4-4397-b20f-4eee51ea906a', foundational, decoding_is_the_primary_act_of_reading_acquisition).
narrative_ontology:cs_axiom_status(decoding_is_the_primary_act_of_reading_acquisition, holdable).
narrative_ontology:cs_axiom_grounding('2f7abb34-57e4-4397-b20f-4eee51ea906a', decoding_is_the_primary_act_of_reading_acquisition, empirically_contingent).
narrative_ontology:cs_axiom('2f7abb34-57e4-4397-b20f-4eee51ea906a', foundational, explicit_systematic_phonics_is_the_legitimate_core).
narrative_ontology:cs_axiom_status(explicit_systematic_phonics_is_the_legitimate_core, holdable).
narrative_ontology:cs_axiom_grounding('2f7abb34-57e4-4397-b20f-4eee51ea906a', explicit_systematic_phonics_is_the_legitimate_core, empirically_contingent).
narrative_ontology:cs_axiom('2f7abb34-57e4-4397-b20f-4eee51ea906a', secondary, teacher_directed_code_instruction_over_immersion).
narrative_ontology:cs_axiom_status(teacher_directed_code_instruction_over_immersion, holdable).
narrative_ontology:cs_axiom_grounding('2f7abb34-57e4-4397-b20f-4eee51ea906a', teacher_directed_code_instruction_over_immersion, instrumental).
narrative_ontology:cs_reference_frame('2f7abb34-57e4-4397-b20f-4eee51ea906a', alphabetic_principle_code_primacy).
narrative_ontology:cs_drift_state('2f7abb34-57e4-4397-b20f-4eee51ea906a', contemporary_science_of_reading_era, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('2f7abb34-57e4-4397-b20f-4eee51ea906a', '').
narrative_ontology:cs_kernel_id(reading_acquisition_legitimacy__phonics_decoding_primacy, reading_acquisition_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(reading_acquisition_legitimacy__phonics_decoding_primacy, literacy_teacher_educators).
narrative_ontology:constraint_beneficiary(reading_acquisition_legitimacy__phonics_decoding_primacy, curriculum_and_assessment_publishers).
narrative_ontology:constraint_victim(reading_acquisition_legitimacy__phonics_decoding_primacy, early_grades_children).
narrative_ontology:constraint_victim(reading_acquisition_legitimacy__phonics_decoding_primacy, dyslexic_students).
narrative_ontology:constraint_victim(reading_acquisition_legitimacy__phonics_decoding_primacy, classroom_teachers).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Are assigned to a classroom, a reading level, and an intervention tier by adults they have no power over. Their decoding errors are recorded as evidence about their ability and their home background rather than about the instruction they received, and the record follows them into grouping, retention, and special-education referral. Exit is not available: they cannot leave school, change programs, or audit the methods used on them.
narrative_ontology:constraint_stakeholder(reading_acquisition_legitimacy__phonics_decoding_primacy, early_grades_children, payer,
    powerless, immediate, trapped, local).

% Have a profile that makes mapping letters to sounds unusually effortful and need code-explicit, cumulative instruction to learn. They typically wait to fail before referral, are often labeled inattentive or unmotivated first, and receive services only after their reading gap is documented. Their identity is fused with the label: assessment determines accommodations, self-concept, and placement, so exiting the category can mean losing support.
narrative_ontology:constraint_stakeholder(reading_acquisition_legitimacy__phonics_decoding_primacy, dyslexic_students, payer,
    powerless, biographical, trapped, local).

% Deliver whatever curriculum the district adopts, to twenty-plus children at a time, while being evaluated on reading outcomes and on fidelity to the program. Many were prepared without explicit knowledge of English orthography and are now expected to relearn it through mandated professional development they do not choose and often cannot fit into the day. Exit is constrained: changing schools rarely changes the program, and leaving the profession costs seniority and pension.
narrative_ontology:constraint_stakeholder(reading_acquisition_legitimacy__phonics_decoding_primacy, classroom_teachers, payer,
    moderate, biographical, constrained, regional).

% Design and staff the courses that certify reading teachers and specialists, control accreditation expectations, and write the frameworks districts consume. They hold professional commitments to meaning-centered accounts of reading, and their programs, textbooks, and reputations are tied to those accounts. They can move between universities, publishers, and consulting, so their exit is comparatively open.
narrative_ontology:constraint_stakeholder(reading_acquisition_legitimacy__phonics_decoding_primacy, literacy_teacher_educators, agenda_setter,
    organized, generational, mobile, national).
narrative_ontology:stakeholder_secondary_role(reading_acquisition_legitimacy__phonics_decoding_primacy, literacy_teacher_educators, beneficiary).

% Sell leveled text systems, benchmark assessments built on running records and cueing analysis, intervention programs, and now phonics products as well. They hold contracts across jurisdictions and profit from whichever regime is mandated, adapting catalogues faster than institutions adapt practice. Their position is arbitrage: they can operate in any policy environment.
narrative_ontology:constraint_stakeholder(reading_acquisition_legitimacy__phonics_decoding_primacy, curriculum_and_assessment_publishers, beneficiary,
    institutional, generational, arbitrage, global).

% Produce the experimental evidence on word reading, phonics dosage, and dyslexia, sit on advisory panels, and testify in legislative hearings. Their careers are tied to positions in a long-running dispute, and their standing is analytical: they can study the arrangement without bearing its day-to-day costs.
narrative_ontology:constraint_stakeholder(reading_acquisition_legitimacy__phonics_decoding_primacy, reading_researchers_cognitive_science, agenda_setter,
    organized, generational, analytical, global).

% Write the mandates, funding conditions, and curriculum lists that define legitimate practice across a state, under lobbying from publishers, teacher organizations, and parent advocacy groups. They must act on contested evidence at system scale, with limited capacity to verify what actually happens in classrooms.
narrative_ontology:constraint_stakeholder(reading_acquisition_legitimacy__phonics_decoding_primacy, state_education_policymakers, agenda_setter,
    institutional, generational, constrained, national).

% See their child falling behind, pay for private evaluations and tutoring when they can afford it, and are usually informed of program choices rather than consulted. They press for code-based instruction, often through dyslexia advocacy, but hold no formal seat in curriculum adoption. Those who cannot afford the private route are told to wait, or that the child is not trying.
narrative_ontology:constraint_stakeholder(reading_acquisition_legitimacy__phonics_decoding_primacy, parents_of_struggling_readers, excluded,
    moderate, biographical, constrained, regional).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(reading_acquisition_legitimacy__phonics_decoding_primacy, curriculum_and_assessment_publishers).
narrative_ontology:fixing_cost_class(reading_acquisition_legitimacy__phonics_decoding_primacy, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Standardizes a shared alphabetic code across a population: which letter-sound correspondences are taught, in what sequence, and how decoding progress is assessed, so literacy can be transmitted at scale and children's progress compared across classrooms.
% TRANSFER_FUNCTION: Moves instructional time, public money, teacher attention, and children's effort: from districts and families to curriculum, assessment, and teacher-preparation markets, and from children to the institutions that certify them literate or not. In the reading's own ideal it moves code knowledge to children; under the standing arrangement it moves compliance and budget to credentialing and publishing institutions while children's decoding deficits are booked as children's deficits.
% ABSENT_VOICES: Children hold no seat in curriculum adoption, assessment design, or teacher credentialing; parents of struggling readers are typically informed rather than consulted even though they bear the consequences; adult illiterates are absent from the policy record entirely. The excluded would object that cueing-based running records and leveling systematically misread their children's difficulties as ability or motivation problems.
% DISAPPEARANCE_RATIONALE: If the legitimacy arrangement vanished overnight, schools would still need to teach reading, but the credentialing pathways for reading teachers, the curriculum and assessment market, the intervention and referral pipelines, and the professional identities built on the meaning-first framework would all reorganize. The alphabetic code itself, the natural fact underneath, would not change.
% FOUNDING_PROBLEM: Mass literacy in an alphabetic writing system: how to get most children to decode printed words reliably in the early grades, and what to do for those who do not.
% FOUNDING_PROBLEM_CORROBORATION: Experimental trials and longitudinal cohorts from outside the phonics commercial beneficiaries attest the problem is live and decoding-specific: the National Reading Panel meta-analysis, NICHD longitudinal studies, and neuroimaging of the visual word form area in typical and dyslexic readers. Teacher-education institutions and meaning-centered publishers attest a different account, that the problem is motivation and access to text; comprehension researchers corroborate that decoding is necessary but not sufficient.
narrative_ontology:disappearance_verdict(reading_acquisition_legitimacy__phonics_decoding_primacy, world_rearranges).
narrative_ontology:founding_problem_status(reading_acquisition_legitimacy__phonics_decoding_primacy, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(reading_acquisition_legitimacy__phonics_decoding_primacy, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(reading_acquisition_legitimacy__phonics_decoding_primacy, 'none', 1).
narrative_ontology:epsilon_provenance(reading_acquisition_legitimacy__phonics_decoding_primacy, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(reading_acquisition_legitimacy__phonics_decoding_primacy_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(reading_acquisition_legitimacy__phonics_decoding_primacy, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(reading_acquisition_legitimacy__phonics_decoding_primacy_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.58: the regime delivers real literacy to most children, but a substantial share of what it moves (instructional time, district budgets, children's effort) funds credentialing and product layers whose marginal contribution to decoding is not established, and children's decoding failure is booked as their deficit. Suppression 0.66: alternatives to the licensed pedagogy were excluded through teacher preparation, assessment design (running records, cueing analysis), intervention placement, and professional norms; enforcement is active, which is why requires_active_enforcement is true. Theater 0.42: a real instructional function coexists with ritual compliance (fidelity checks, benchmarking cycles, science-of-reading branding applied to unchanged practice). Accessibility collapse 0.62: once a teacher understands the code evidence, alternatives partially reopen, but the institutional path stays narrow. Resistance 0.55: two decades of organized counter-resistance from meaning-centered educators and from dyslexia and parent advocates. The measurement series share one six-point grid (0, 6, 12, 18, 24, 30) so every tracked metric is authored at every sampled time; suppression_requirement is included because enforcement capacity is precisely what changed over the interval (accreditation gatekeeping, then assessment lock-in, then state mandates). Gain flow is assigned to curriculum_and_assessment_publishers because they demonstrably collect across regimes: districts that bought leveled texts now buy phonics programs through the same procurement channel. Fixing cost is prohibitive: removal would require rebuilding teacher preparation, replacing curricula and assessments, retraining a multi-million-person workforce, and dislodging entrenched procurement, a cost exceeding what any single actor could recover. Mandatrophy: the founding problem is live and disappearance would rearrange the world, so the R5 mismatch consumer should not flag capture; the open question is whether administration has shifted to serve the seats that collect from it.
 *
 * PERSPECTIVAL GAP:
 *   The same arrangement computes differently by seat. For early_grades_children and dyslexic_students the constraint is nearly pure cost with no exit: they cannot audit the method, change the program, or leave the institution, and their measured failure feeds the placement machinery. For classroom_teachers it is a mixed burden: they pay in workload and blame but gain employability and tools. For literacy_teacher_educators and curriculum_and_assessment_publishers it is a subsidy: the arrangement circulates their frameworks and products and their exit is open. For reading_researchers_cognitive_science it is a field of study with analytical exit. For state_education_policymakers it is binding: mandates must be issued on contested evidence at system scale. Parents of struggling readers sit outside, bearing consequences with no seat. The divergence is structural rather than a difference of opinion: power and exit differ, and the engine computes each seat's type from those facts.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries get low d: teacher educators and publishers collect from the arrangement while bearing little of its cost. Victims get high d: children and dyslexic students are trapped with identity fused to the outcome, and teachers are constrained but mobile enough to keep d below the children's. Researchers and policymakers sit nearer the middle: they shape the arrangement and are partly exposed to its outcomes, but can exit analytically. Parents are excluded rather than targeted, so their situation is an absence the consensus-provenance check should register rather than a seat value.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification guards both mislabels. Calling the arrangement a pure snare would erase a real coordination function: children do learn to decode in it, and the code is genuinely shared. Calling it a pure rope would hide the asymmetric, enforced transfer: the gains land in procurement and credentialing, and the costs land on children blamed for instructional failure. Tangled rope keeps both facts and forces the question of who is coordinated and who pays. On the R5 mismatch axis, founding_problem_status is live while disappearance_verdict is world_rearranges, so no capture or zombie flag arises. The live question is whether institutionalizing phonics primacy changes beneficiaries without reducing extraction, or whether extraction declines as decoding improves.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This constraint is one reading of the reading_acquisition_legitimacy kernel. Where exactly does the disagreement with sibling readings sit, and what would a sibling reading change structurally?',
    'Compare sibling constraint stories'' epsilon, beneficiary and victim sets, and seat classifications once generated; the fulcrum is the characterization of the reading act and the locus of instructional authority.',
    'Adopting a sibling reading shifts epsilon and inverts parts of the beneficiary structure: a whole-language reading would name code-explicit instruction advocates as the extractive establishment, while a balanced reading would split the gain across both professional camps.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Kernel-framing under-determination across readings of reading_acquisition_legitimacy.').

omega_variable(
    decoding_primacy_generalization,
    'Is decoding primacy the correct account for all beginners, or is explicit code instruction load-bearing mainly for at-risk and dyslexic learners, in which case the structured_literacy_remediation emphasis captures most of the effect?',
    'Randomized trials stratified by incoming risk and home literacy, with explicit tests of interaction between phonics dosage and learner profile; Matthew-effect longitudinal cohorts.',
    'If the effect concentrates in at-risk learners, the primacy claim is overstated for the general population and part of the measured extraction is the universalization of a remediation-grade regime.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(decoding_primacy_generalization, empirical, 'Whether decoding primacy is universal or risk-concentrated.').

omega_variable(
    mountain_vs_constructed_legitimacy,
    'Is the alphabetic principle a natural fact of alphabetic writing that instruction must confront, or is the primacy hierarchy a constructed legitimacy claim that benefits specific credentialing and commercial actors?',
    'Separate the invariant (any reader of English must learn grapheme-phoneme mapping) from the institutional claim (systematic decontextualized phonics is the legitimate core); compare outcomes across regimes that differ only in institutional packaging.',
    'If the institutional claim is constructed, the instruction-side constraint moves toward tangled_rope or snare while the code itself remains mountain-like; if natural, the arrangement is closer to a rope delivering a mountain.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(mountain_vs_constructed_legitimacy, conceptual, 'Natural-law versus constructed ambiguity of the alphabetic-principle constraint.').

omega_variable(
    suppression_mechanism_internalized,
    'Is the measured suppression structural (accreditation, assessment lock-in, curriculum contracts) or internalized (teachers and parents believing explicit code instruction is developmentally inappropriate, or that a struggling child is unmotivated rather than undecoded)?',
    'Post-mandate trajectory: if beliefs and practices persist after structural barriers are removed, as in districts that buy science-of-reading products while retaining cueing, reclassify as substantially internalized.',
    'If internalized, effective suppression is higher than the structural measure suggests and removing institutional barriers will not by itself change instruction.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_internalized, empirical, 'Structural versus internalized suppression in literacy instruction.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(reading_acquisition_legitimacy__phonics_decoding_primacy, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(read_tr_t0, reading_acquisition_legitimacy__phonics_decoding_primacy, theater_ratio, 0, 0.18).
narrative_ontology:measurement(read_tr_t6, reading_acquisition_legitimacy__phonics_decoding_primacy, theater_ratio, 6, 0.22).
narrative_ontology:measurement(read_tr_t12, reading_acquisition_legitimacy__phonics_decoding_primacy, theater_ratio, 12, 0.26).
narrative_ontology:measurement(read_tr_t18, reading_acquisition_legitimacy__phonics_decoding_primacy, theater_ratio, 18, 0.31).
narrative_ontology:measurement(read_tr_t24, reading_acquisition_legitimacy__phonics_decoding_primacy, theater_ratio, 24, 0.36).
narrative_ontology:measurement(read_tr_t30, reading_acquisition_legitimacy__phonics_decoding_primacy, theater_ratio, 30, 0.42).

% Extraction over time
narrative_ontology:measurement(read_be_t0, reading_acquisition_legitimacy__phonics_decoding_primacy, base_extractiveness, 0, 0.42).
narrative_ontology:measurement(read_be_t6, reading_acquisition_legitimacy__phonics_decoding_primacy, base_extractiveness, 6, 0.45).
narrative_ontology:measurement(read_be_t12, reading_acquisition_legitimacy__phonics_decoding_primacy, base_extractiveness, 12, 0.49).
narrative_ontology:measurement(read_be_t18, reading_acquisition_legitimacy__phonics_decoding_primacy, base_extractiveness, 18, 0.53).
narrative_ontology:measurement(read_be_t24, reading_acquisition_legitimacy__phonics_decoding_primacy, base_extractiveness, 24, 0.56).
narrative_ontology:measurement(read_be_t30, reading_acquisition_legitimacy__phonics_decoding_primacy, base_extractiveness, 30, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(read_su_t0, reading_acquisition_legitimacy__phonics_decoding_primacy, suppression_requirement, 0, 0.55).
narrative_ontology:measurement(read_su_t6, reading_acquisition_legitimacy__phonics_decoding_primacy, suppression_requirement, 6, 0.58).
narrative_ontology:measurement(read_su_t12, reading_acquisition_legitimacy__phonics_decoding_primacy, suppression_requirement, 12, 0.61).
narrative_ontology:measurement(read_su_t18, reading_acquisition_legitimacy__phonics_decoding_primacy, suppression_requirement, 18, 0.63).
narrative_ontology:measurement(read_su_t24, reading_acquisition_legitimacy__phonics_decoding_primacy, suppression_requirement, 24, 0.65).
narrative_ontology:measurement(read_su_t30, reading_acquisition_legitimacy__phonics_decoding_primacy, suppression_requirement, 30, 0.66).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(reading_acquisition_legitimacy__phonics_decoding_primacy, information_standard).
narrative_ontology:affects_constraint(reading_acquisition_legitimacy__phonics_decoding_primacy, reading_acquisition_legitimacy__whole_language_meaning_primacy).
narrative_ontology:affects_constraint(reading_acquisition_legitimacy__phonics_decoding_primacy, reading_acquisition_legitimacy__balanced_literacy_integration).
narrative_ontology:affects_constraint(reading_acquisition_legitimacy__phonics_decoding_primacy, reading_acquisition_legitimacy__structured_literacy_remediation).

% DUAL FORMULATION NOTE:
% Part of the reading_acquisition_legitimacy constraint family: the kernel 'what legitimates reading instruction' decomposes into readings with different epsilon and beneficiary structures. This reading treats the alphabetic principle as the instructional core; sibling readings treat meaning-making as primary, balance as the design principle, or remediation for vulnerable learners as the design constraint. Each is a separate constraint because the arrangement assessed under one reading yields a different epsilon than under another.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

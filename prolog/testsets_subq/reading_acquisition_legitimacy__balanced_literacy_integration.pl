% ============================================================================
% CONSTRAINT STORY: reading_acquisition_legitimacy__balanced_literacy_integration
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_reading_acquisition_legitimacy__balanced_literacy_integration, []).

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
    constraint_indexing:directionality_override/3,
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
 *   constraint_id: reading_acquisition_legitimacy__balanced_literacy_integration
 *   human_readable: Balanced Literacy Integration as the Legitimate Form of Reading Acquisition
 *   domain: education/literacy-pedagogy
 *
 * SUMMARY:
 *   A reading of the contested kernel reading_acquisition_legitimacy: reading
 *   requires both decoding and meaning-making, so legitimate instruction
 *   balances explicit phonics with authentic literature exposure and the
 *   teacher toggles between direct instruction and facilitation. The
 *   constraint is the institutional arrangement that grants legitimacy to
 *   that mixed model in public schooling: teacher-preparation curricula,
 *   leveled-text and benchmark-assessment materials, coaching and
 *   professional development, and district and state adoption. Structurally
 *   the arrangement both coordinates (a shared instructional language, a
 *   humane classroom for a mass heterogeneous population) and extracts (from
 *   children who do not convert exposure into decoding, and from their
 *   families, into a professional and commercial apparatus). This is one of
 *   four declared readings; siblings are phonics_decoding_primacy,
 *   structured_literacy_remediation, and whole_language_meaning_primacy.
 *   Claim and metrics are authored independently: the structural data
 *   supports tangled_rope, while the authored metrics describe substantial
 *   extraction with a moderate theater element.
 *
 * KEY AGENTS:
 *   - early_grade_teachers: administrator of the daily mix (organized / constrained) â holds the professional identity and absorbs the blame
 *   - struggling_readers: primary target (powerless / trapped) â bear the cumulative cost of a mis-calibrated mix
 *   - parents_of_struggling_readers: secondary target (powerless / constrained) â see the failure first and buy remediation out of pocket
 *   - teacher_preparation_faculty: beneficiary (moderate / identity_locked) â certify the workforce and staff the professional-development market
 *   - curriculum_publishers: beneficiary (powerful / mobile) â sell materials and assessments regardless of which mandate wins
 *   - state_education_departments: agenda setter (institutional / constrained) â mandate, license, and police practice
 *   - reading_researchers: analytical observer (analytical / analytical) â measure what works, enter policy only through intermediaries
 *   - multilingual_families: excluded (powerless / constrained) â discussed, rarely consulted
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(reading_acquisition_legitimacy__balanced_literacy_integration, 0.62).
domain_priors:suppression_score(reading_acquisition_legitimacy__balanced_literacy_integration, 0.58).
domain_priors:theater_ratio(reading_acquisition_legitimacy__balanced_literacy_integration, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(reading_acquisition_legitimacy__balanced_literacy_integration, extractiveness, 0.62).
narrative_ontology:constraint_metric(reading_acquisition_legitimacy__balanced_literacy_integration, suppression_requirement, 0.58).
narrative_ontology:constraint_metric(reading_acquisition_legitimacy__balanced_literacy_integration, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(reading_acquisition_legitimacy__balanced_literacy_integration, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(reading_acquisition_legitimacy__balanced_literacy_integration, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(reading_acquisition_legitimacy__balanced_literacy_integration, tangled_rope).
narrative_ontology:human_readable(reading_acquisition_legitimacy__balanced_literacy_integration, "Balanced Literacy Integration as the Legitimate Form of Reading Acquisition").
narrative_ontology:topic_domain(reading_acquisition_legitimacy__balanced_literacy_integration, "education/literacy-pedagogy").

domain_priors:requires_active_enforcement(reading_acquisition_legitimacy__balanced_literacy_integration).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(reading_acquisition_legitimacy__balanced_literacy_integration, '6bd7313b-825e-488f-9c94-0aa666305a88').
narrative_ontology:cs_kernel_codification('6bd7313b-825e-488f-9c94-0aa666305a88', distributed).
narrative_ontology:cs_authority_grounding('6bd7313b-825e-488f-9c94-0aa666305a88', practice).
narrative_ontology:cs_interpretation_layer_present('6bd7313b-825e-488f-9c94-0aa666305a88').
narrative_ontology:cs_reading_relation('6bd7313b-825e-488f-9c94-0aa666305a88', reading_acquisition_legitimacy__phonics_decoding_primacy, coexists_with).
narrative_ontology:cs_reading_relation('6bd7313b-825e-488f-9c94-0aa666305a88', reading_acquisition_legitimacy__whole_language_meaning_primacy, coexists_with).
narrative_ontology:cs_reading_relation('6bd7313b-825e-488f-9c94-0aa666305a88', reading_acquisition_legitimacy__structured_literacy_remediation, influences).
narrative_ontology:cs_axiom('6bd7313b-825e-488f-9c94-0aa666305a88', foundational, decoding_and_meaning_jointly_necessary).
narrative_ontology:cs_axiom_status(decoding_and_meaning_jointly_necessary, holdable).
narrative_ontology:cs_axiom_grounding('6bd7313b-825e-488f-9c94-0aa666305a88', decoding_and_meaning_jointly_necessary, empirically_contingent).
narrative_ontology:cs_axiom('6bd7313b-825e-488f-9c94-0aa666305a88', foundational, teacher_calibrates_instructional_mix_per_learner).
narrative_ontology:cs_axiom_status(teacher_calibrates_instructional_mix_per_learner, holdable).
narrative_ontology:cs_axiom_grounding('6bd7313b-825e-488f-9c94-0aa666305a88', teacher_calibrates_instructional_mix_per_learner, instrumental).
narrative_ontology:cs_reference_frame('6bd7313b-825e-488f-9c94-0aa666305a88', responsive_multicomponent_literacy_classroom).
narrative_ontology:cs_drift_state('6bd7313b-825e-488f-9c94-0aa666305a88', post_science_of_reading_legislation, gap(authority_erosion, substantial, true)).
narrative_ontology:cs_created_at('6bd7313b-825e-488f-9c94-0aa666305a88', '').
narrative_ontology:cs_kernel_id(reading_acquisition_legitimacy__balanced_literacy_integration, reading_acquisition_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(reading_acquisition_legitimacy__balanced_literacy_integration, curriculum_publishers).
narrative_ontology:constraint_beneficiary(reading_acquisition_legitimacy__balanced_literacy_integration, teacher_preparation_faculty).
narrative_ontology:constraint_victim(reading_acquisition_legitimacy__balanced_literacy_integration, struggling_readers).
narrative_ontology:constraint_victim(reading_acquisition_legitimacy__balanced_literacy_integration, parents_of_struggling_readers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(reading_acquisition_legitimacy__balanced_literacy_integration, early_grade_teachers).
narrative_ontology:constraint_vindicates(reading_acquisition_legitimacy__balanced_literacy_integration, simple_view_of_reading).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Plan and deliver the daily mix of phonics, guided reading, and independent reading to a class of children at very different points in acquisition. They hold a professional identity built on responsive teaching, are evaluated on fidelity to whichever framework their district has adopted, and absorb the blame when a child does not learn to read. Leaving the profession is possible but costly; departing from the adopted framework while staying in the classroom invites administrative sanction.
narrative_ontology:constraint_stakeholder(reading_acquisition_legitimacy__balanced_literacy_integration, early_grade_teachers, agenda_setter,
    organized, biographical, constrained, local).
narrative_ontology:stakeholder_secondary_role(reading_acquisition_legitimacy__balanced_literacy_integration, early_grade_teachers, payer).

% Children who do not convert exposure to text into decoding. They attend daily, cannot choose their curriculum or their teacher, and are commonly described as 'not ready' or as needing more time with books while the instructional mix is adjusted slowly. Their cost is cumulative and largely invisible in the short run: avoidance, self-labeling as non-readers, and lost access to everything that runs through text.
narrative_ontology:constraint_stakeholder(reading_acquisition_legitimacy__balanced_literacy_integration, struggling_readers, payer,
    powerless, biographical, trapped, local).

% Notice the failure before anyone official names it. They are told the child will mature into reading, are sent leveled books home, and frequently buy private evaluation and tutoring out of pocket. They can request an evaluation, move districts, or litigate, but each route costs money and years, and the professional voice in the room outranks theirs.
narrative_ontology:constraint_stakeholder(reading_acquisition_legitimacy__balanced_literacy_integration, parents_of_struggling_readers, payer,
    powerless, biographical, constrained, local).

% Design and teach the literacy methods courses that certify the teacher workforce and staff the coaching and professional development districts purchase. Their standing depends on the framework's continued legitimacy and their careers are fused with it; state licensure mandates now press them to revise content, which many experience as a demand to abandon expertise rather than as correction.
narrative_ontology:constraint_stakeholder(reading_acquisition_legitimacy__balanced_literacy_integration, teacher_preparation_faculty, beneficiary,
    moderate, generational, identity_locked, national).

% Sell leveled libraries, benchmark assessment kits, guided-reading materials, and now structured-literacy programs as well. Revenue follows district adoption cycles rather than any single pedagogy: a mandate change is a product-line change. This is the most framework-agnostic seat in the story and the one that collects most reliably.
narrative_ontology:constraint_stakeholder(reading_acquisition_legitimacy__balanced_literacy_integration, curriculum_publishers, beneficiary,
    powerful, generational, mobile, global).

% Set standards, approve curricula, and license teachers. Since the late 2010s they have been pushed by legislators and parents to mandate evidence-based instruction and to police cueing practices. They cannot exit the mandate cycle, are constrained by federal law, litigation, and budget, and their legitimacy rests on reading-score improvement no framework has yet delivered at scale.
narrative_ontology:constraint_stakeholder(reading_acquisition_legitimacy__balanced_literacy_integration, state_education_departments, agenda_setter,
    institutional, generational, constrained, national).

% Measure what works: word recognition, language comprehension, and how instruction maps onto them. They sit outside the classroom economy, collect from neither framework's adoption, and reach policy only through intermediaries such as journalists, advocacy groups, and legislators. Their live disagreement concerns how strongly code emphasis must dominate in the early years, not whether meaning matters.
narrative_ontology:constraint_stakeholder(reading_acquisition_legitimacy__balanced_literacy_integration, reading_researchers, observer,
    analytical, civilizational, analytical, global).

% Discussed constantly, consulted rarely. The balanced-versus-systematic dispute is conducted in English, about English, over materials in English, and bilingual development is treated as a complication to screen out. They would ask about instruction that builds on the home language, and about what happens when an apparent decoding problem is a language difference.
narrative_ontology:constraint_stakeholder(reading_acquisition_legitimacy__balanced_literacy_integration, multilingual_families, excluded,
    powerless, biographical, constrained, local).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(reading_acquisition_legitimacy__balanced_literacy_integration, curriculum_publishers).
narrative_ontology:fixing_cost_class(reading_acquisition_legitimacy__balanced_literacy_integration, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared instructional language, a common material set, and a common assessment vocabulary across a heterogeneous teacher workforce, so that a child's reading diet can be sequenced to demonstrated need rather than to a fixed script or to unstructured immersion, and so that code work and genuine literature can occupy the same classroom hour.
% TRANSFER_FUNCTION: Moves children's instructional time and public education money from the classroom into a professional and commercial apparatus (teacher education, coaching, leveled-text and benchmark-assessment publishing), and moves decoding competence to some children while withholding it from others, whose cost is paid later in schooling, earnings, and self-concept.
% ABSENT_VOICES: The children have no seat at all. Families of struggling readers, especially multilingual and low-income families, are told the child will mature and are rarely present in the professional conversation that decides what counts as good practice. Dyslexia advocates, who would argue for diagnostic code instruction now, are heard mainly when journalists amplify them. They are outside the adoption and licensure process, which is run by the professional apparatus and the state.
% DISAPPEARANCE_RATIONALE: Remove the framework and its materials overnight and early-grade literacy would re-form around whatever mandate replaced it within a few adoption cycles: districts re-adopt, publishers reprint, teacher educators retrain, teachers keep teaching children. What would genuinely rearrange is the split of instructional time between code and text, and with it the population of children who fail to decode. Nothing outside the schoolhouse depends on this framework.
% FOUNDING_PROBLEM: Mass public schooling needed a way to teach a heterogeneous population to read that avoided both documented failure modes: whole-language classrooms producing fluent-looking readers who could not decode words, and phonics-first classrooms producing children who decoded accurately and did not read.
% FOUNDING_PROBLEM_CORROBORATION: Cognitive scientists and the 2000 National Reading Panel report, outside the benefiting professional apparatus, corroborate that both components are necessary. Independent journalists and dyslexia researchers corroborate that the arrangement did not reliably deliver the decoding half to the most vulnerable learners, and legislatures have acted on that account. Teacher-education faculty and publishers attest the integrated model works. Families of children who did not learn to read are the least represented attestation and mostly dissent.
narrative_ontology:disappearance_verdict(reading_acquisition_legitimacy__balanced_literacy_integration, world_rearranges).
narrative_ontology:founding_problem_status(reading_acquisition_legitimacy__balanced_literacy_integration, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(reading_acquisition_legitimacy__balanced_literacy_integration, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(reading_acquisition_legitimacy__balanced_literacy_integration, 'none', 1).
narrative_ontology:epsilon_provenance(reading_acquisition_legitimacy__balanced_literacy_integration, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(reading_acquisition_legitimacy__balanced_literacy_integration_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(reading_acquisition_legitimacy__balanced_literacy_integration, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(reading_acquisition_legitimacy__balanced_literacy_integration_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics authored from what I believe is descriptively true, not from a target classification. Extractiveness 0.62: the arrangement transfers real resources and real life-chances away from some children while spending real resources on all of them; it is neither negligible nor total. Suppression 0.58: coercion is structural rather than pedagogical â compulsory attendance, no exit for the child, cost barriers to alternatives for families, fidelity pressure on teachers, licensure rules on teacher educators. Accessibility collapse 0.45: once a teacher understands that systematic code instruction is available, the alternative does not vanish; it remains visible, contested, and partly forbidden, which is exactly why resistance is 0.60. Theater 0.45: running records, leveling systems, and data walls are partly genuine diagnostic instruments and partly ritual evidence of professional compliance, on a rising trajectory across the interval. The three temporal series share one grid (0, 7, 14, 21, 28, 35). Suppression is not monotone: enforcement rose with Reading First in the early 2000s, fell when it was defunded, and rose again with structured-literacy legislation; that oscillation is an enforcement-capacity cycle, not noise. Boltzmann type is identity_coordination because what the arrangement most directly coordinates is who counts as a literacy professional and what counts as a legitimate literacy classroom; its leveled-text and benchmark systems are the measurement apparatus of that membership. An information_standard framing is defensible for the leveling system alone, but it would describe a component rather than the constraint.
 *
 * PERSPECTIVAL GAP:
 *   The same structure reads differently by seat. From the teacher-preparation and coaching seat it is a professional framework that protects children from scripted instruction and preserves judgment. From the teacher seat it is simultaneously an identity and a trap: they administer it, are evaluated on it, and carry the moral cost of the children it fails. From the child's seat it is not a framework at all but the daily experience of being measured, leveled, and often left unable to decode. From the publisher's seat it is an adoption cycle. From the state's seat it is a legitimacy problem to be solved by mandate. The engine computes each seat's classification from power and exit; the authored claim does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   Struggling readers and their parents sit at the full-target end: costs flow to them, exit is trapped or constrained, and their spatial scope is the classroom where the constraint actually bites. Early-grade teachers are mixed: they implement and partly benefit (professional standing, employment) and partly pay (labor, blame), so their d should land nearer the middle than the child's. Curriculum publishers sit near the beneficiary end: they collect from adoption regardless of pedagogy and can move across frameworks. Teacher-preparation faculty would derive as near-pure beneficiaries, but their framework has lost external legitimacy and licensure mandates now bind them, so a moderate-power override to d = 0.35 corrects the derivation rather than substituting for it. State education departments are agenda setters whose own authority is contested, and multilingual families are excluded from the conversation rather than positioned in it.
 *
 * MANDATROPHY ANALYSIS:
 *   Reading this as pure rope would treat the professional apparatus as benign coordination and miss the transfer from children to institutions; reading it as pure snare would erase the genuine coordination the classroom provides and the real literature children do encounter. Tangled rope holds both at once: the coordination function and the asymmetric extraction run through the same structure and require the same active enforcement. The R5 mismatch check is separate from the type claim: the founding problem is contested rather than dead, so the dead-plus-world-rearranges zombie flag should not fire here even though the theater ratio is rising. Theatrical maintenance is present but is a symptom, not the basis of the classification.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_balanced_literacy_integration,
    'This constraint is one reading of the kernel reading_acquisition_legitimacy. What structural element does the balanced_literacy_integration reading fix, and what would the sibling readings change?',
    'Compare against reading_acquisition_legitimacy__phonics_decoding_primacy (fixes the organizing principle at the code), reading_acquisition_legitimacy__structured_literacy_remediation (fixes it at the most vulnerable learner and demands cumulative diagnosis) and reading_acquisition_legitimacy__whole_language_meaning_primacy (fixes it at meaning and defers code). The disagreement is located in who holds calibration authority over the instructional mix and in how the mix is measured.',
    'If calibration authority is rightly the teacher''s, this reading is a coordination arrangement; if the mix cannot be operationalized without systematic assessment, the reading collapses into the phonics-primacy reading it is trying to hold together.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_balanced_literacy_integration, conceptual, 'Committer structure: one reading of the reading-acquisition kernel, with the disagreement located in calibration authority and the measurability of ''balance''.').

omega_variable(
    balance_operationalization,
    'What counts as a ''balanced'' dose of explicit phonics versus authentic text exposure, and can two classrooms both labeled balanced differ by an order of magnitude in decoding time?',
    'Fidelity observation and dosage studies across classrooms using the same framework, comparing time allocation and decoding outcomes.',
    'If the label tolerates a wide range of doses, the reading''s coordination function is largely nominal and the extraction lands on whichever children get the low-code end; if the dose is constrained in practice, the reading is genuinely differentiating.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(balance_operationalization, empirical, 'Whether ''balance'' is an operationalizable dose or a label covering heterogeneous practice.').

omega_variable(
    teacher_calibration_reliability,
    'Can a teacher reliably diagnose which child needs more code work and which needs more meaning work without standardized assessment?',
    'Agreement studies between teacher judgment and standardized decoding measures; outcome variance attributable to teacher assignment.',
    'Low reliability would support the phonics-primacy critique that teacher calibration is the weak link; high reliability would support this reading''s claim that professional judgment is the legitimate authority.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(teacher_calibration_reliability, empirical, 'Whether teacher judgment is a reliable calibration instrument.').

omega_variable(
    receipt_capture_framework_specificity,
    'Does the extraction accrue to the commercial curriculum and assessment market or to the professional-credential apparatus, and does the receipt survive a change of pedagogical mandate?',
    'Track adoption-cycle revenue and licensing before and after state structured-literacy mandates; compare publisher revenue across frameworks.',
    'If receipts follow the mandate rather than the framework, the named gain-flow seat is a framework-agnostic rent collector, and the extraction is a property of the instructional-materials market more than of balanced literacy.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(receipt_capture_framework_specificity, empirical, 'Whether the gain receipt is framework-specific or framework-agnostic.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(reading_acquisition_legitimacy__balanced_literacy_integration, 0, 35).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(read_tr_t0, reading_acquisition_legitimacy__balanced_literacy_integration, theater_ratio, 0, 0.25).
narrative_ontology:measurement(read_tr_t7, reading_acquisition_legitimacy__balanced_literacy_integration, theater_ratio, 7, 0.3).
narrative_ontology:measurement(read_tr_t14, reading_acquisition_legitimacy__balanced_literacy_integration, theater_ratio, 14, 0.33).
narrative_ontology:measurement(read_tr_t21, reading_acquisition_legitimacy__balanced_literacy_integration, theater_ratio, 21, 0.37).
narrative_ontology:measurement(read_tr_t28, reading_acquisition_legitimacy__balanced_literacy_integration, theater_ratio, 28, 0.41).
narrative_ontology:measurement(read_tr_t35, reading_acquisition_legitimacy__balanced_literacy_integration, theater_ratio, 35, 0.45).

% Extraction over time
narrative_ontology:measurement(read_be_t0, reading_acquisition_legitimacy__balanced_literacy_integration, base_extractiveness, 0, 0.5).
narrative_ontology:measurement(read_be_t7, reading_acquisition_legitimacy__balanced_literacy_integration, base_extractiveness, 7, 0.53).
narrative_ontology:measurement(read_be_t14, reading_acquisition_legitimacy__balanced_literacy_integration, base_extractiveness, 14, 0.55).
narrative_ontology:measurement(read_be_t21, reading_acquisition_legitimacy__balanced_literacy_integration, base_extractiveness, 21, 0.57).
narrative_ontology:measurement(read_be_t28, reading_acquisition_legitimacy__balanced_literacy_integration, base_extractiveness, 28, 0.6).
narrative_ontology:measurement(read_be_t35, reading_acquisition_legitimacy__balanced_literacy_integration, base_extractiveness, 35, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(read_su_t0, reading_acquisition_legitimacy__balanced_literacy_integration, suppression_requirement, 0, 0.4).
narrative_ontology:measurement(read_su_t7, reading_acquisition_legitimacy__balanced_literacy_integration, suppression_requirement, 7, 0.45).
narrative_ontology:measurement(read_su_t14, reading_acquisition_legitimacy__balanced_literacy_integration, suppression_requirement, 14, 0.52).
narrative_ontology:measurement(read_su_t21, reading_acquisition_legitimacy__balanced_literacy_integration, suppression_requirement, 21, 0.44).
narrative_ontology:measurement(read_su_t28, reading_acquisition_legitimacy__balanced_literacy_integration, suppression_requirement, 28, 0.53).
narrative_ontology:measurement(read_su_t35, reading_acquisition_legitimacy__balanced_literacy_integration, suppression_requirement, 35, 0.58).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(reading_acquisition_legitimacy__balanced_literacy_integration, identity_coordination).
narrative_ontology:affects_constraint(reading_acquisition_legitimacy__balanced_literacy_integration, reading_acquisition_legitimacy__phonics_decoding_primacy).
narrative_ontology:affects_constraint(reading_acquisition_legitimacy__balanced_literacy_integration, reading_acquisition_legitimacy__structured_literacy_remediation).
narrative_ontology:affects_constraint(reading_acquisition_legitimacy__balanced_literacy_integration, reading_acquisition_legitimacy__whole_language_meaning_primacy).

% DUAL FORMULATION NOTE:
% Constraint family decomposition of the reading_acquisition_legitimacy kernel. This reading (balanced integration) is the incumbent institutional practice; phonics_decoding_primacy and structured_literacy_remediation are reform readings that organize against it, and whole_language_meaning_primacy is the reading it partially preserves. They are linked rather than merged because their epsilon values differ: this one carries both the coordination benefit and the extraction, while the reform readings are largely non-extractive as claims and the whole-language reading is the one whose extraction is most documented. The upstream empirical findings on decoding flow to all four.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(reading_acquisition_legitimacy__balanced_literacy_integration, moderate, 0.35).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

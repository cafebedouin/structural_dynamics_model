% ============================================================================
% CONSTRAINT STORY: reading_acquisition_mechanism__whole_language_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_reading_acquisition_mechanism__whole_language_reading, []).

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
 *   constraint_id: reading_acquisition_mechanism__whole_language_reading
 *   human_readable: Whole-Language Reading Acquisition (Meaning-First, Implicit Decoding)
 *   domain: educational/psychological
 *
 * SUMMARY:
 *   Meaning-first reading instruction holds that children acquire reading the
 *   way they acquire speech: by engaging with authentic text in a literate
 *   community, with decoding emerging as a byproduct of that engagement. This
 *   story instantiates the whole_language_reading of the
 *   reading_acquisition_mechanism kernel; its siblings are phonics_reading
 *   and balanced_literacy_reading, and the disagreement is located at one
 *   structural element: whether decoding is an output of exposure or a
 *   prerequisite that exposure cannot supply. The constraint is claimed as a
 *   tangled rope because it coordinates something real (comprehension,
 *   motivation, literature-rich classrooms, teacher judgment) while shifting
 *   the cost of code acquisition onto the children who do not extract it from
 *   exposure and onto the remediation system that receives them later.
 *   Metrics are authored independently of the claim; where the engine
 *   computes a different per-seat type, that divergence is the measurement.
 *   Time index: one unit = one year, T=0 approximates 1975, T=50 approximates
 *   2025.
 *
 * KEY AGENTS:
 *   - struggling_readers: primary target (powerless/trapped) â children who do not extract the code from exposure and bear the cost
 *   - dyslexic_students: primary target (powerless/trapped) â need explicit phonological code instruction the framework does not supply
 *   - low_income_children_without_home_literacy_support: primary target (powerless/constrained) â the framework assumes home text exposure they may not have
 *   - parents_of_struggling_readers: payer (moderate/constrained) â must purchase remediation or fight the school
 *   - elementary_teachers: primary beneficiary (organized/constrained) â receive curricular autonomy and low preparation burden, and absorb evaluation pressure
 *   - literacy_materials_publishers: beneficiary (institutional/mobile) â sell leveled texts and workshop materials keyed to the framework
 *   - remedial_reading_specialists_and_tutors: secondary beneficiary (moderate/mobile) â demand for their services is generated by the failures upstream
 *   - teacher_education_programs: agenda setter (institutional/constrained) â credential teachers and define literacy expertise
 *   - reading_researchers: excluded (analytical/analytical) â produce the evidence but do not control adoption
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(reading_acquisition_mechanism__whole_language_reading, 0.62).
domain_priors:suppression_score(reading_acquisition_mechanism__whole_language_reading, 0.55).
domain_priors:theater_ratio(reading_acquisition_mechanism__whole_language_reading, 0.48).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(reading_acquisition_mechanism__whole_language_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(reading_acquisition_mechanism__whole_language_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(reading_acquisition_mechanism__whole_language_reading, theater_ratio, 0.48).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(reading_acquisition_mechanism__whole_language_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(reading_acquisition_mechanism__whole_language_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(reading_acquisition_mechanism__whole_language_reading, tangled_rope).
narrative_ontology:human_readable(reading_acquisition_mechanism__whole_language_reading, "Whole-Language Reading Acquisition (Meaning-First, Implicit Decoding)").
narrative_ontology:topic_domain(reading_acquisition_mechanism__whole_language_reading, "educational/psychological").

domain_priors:requires_active_enforcement(reading_acquisition_mechanism__whole_language_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(reading_acquisition_mechanism__whole_language_reading, '0ab5f24f-627a-471f-86ad-12b53711918b').
narrative_ontology:cs_kernel_codification('0ab5f24f-627a-471f-86ad-12b53711918b', implicit).
narrative_ontology:cs_authority_grounding('0ab5f24f-627a-471f-86ad-12b53711918b', practice).
narrative_ontology:cs_interpretation_layer_present('0ab5f24f-627a-471f-86ad-12b53711918b').
narrative_ontology:cs_reading_relation('0ab5f24f-627a-471f-86ad-12b53711918b', reading_acquisition_mechanism__phonics_reading, forecloses).
narrative_ontology:cs_reading_relation('0ab5f24f-627a-471f-86ad-12b53711918b', reading_acquisition_mechanism__balanced_literacy_reading, influences).
narrative_ontology:cs_axiom('0ab5f24f-627a-471f-86ad-12b53711918b', foundational, reading_development_is_natural_and_meaning_driven).
narrative_ontology:cs_axiom_status(reading_development_is_natural_and_meaning_driven, holdable).
narrative_ontology:cs_axiom_grounding('0ab5f24f-627a-471f-86ad-12b53711918b', reading_development_is_natural_and_meaning_driven, empirically_contingent).
narrative_ontology:cs_axiom('0ab5f24f-627a-471f-86ad-12b53711918b', secondary, teacher_observation_is_the_authoritative_curriculum_source).
narrative_ontology:cs_axiom_status(teacher_observation_is_the_authoritative_curriculum_source, holdable).
narrative_ontology:cs_axiom_grounding('0ab5f24f-627a-471f-86ad-12b53711918b', teacher_observation_is_the_authoritative_curriculum_source, conventional).
narrative_ontology:cs_reference_frame('0ab5f24f-627a-471f-86ad-12b53711918b', meaning_first_natural_reading_development).
narrative_ontology:cs_drift_state('0ab5f24f-627a-471f-86ad-12b53711918b', contemporary_science_of_reading_era, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('0ab5f24f-627a-471f-86ad-12b53711918b', '').
narrative_ontology:cs_kernel_id(reading_acquisition_mechanism__whole_language_reading, reading_acquisition_mechanism).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(reading_acquisition_mechanism__whole_language_reading, literacy_materials_publishers).
narrative_ontology:constraint_beneficiary(reading_acquisition_mechanism__whole_language_reading, elementary_teachers).
narrative_ontology:constraint_beneficiary(reading_acquisition_mechanism__whole_language_reading, remedial_reading_specialists_and_tutors).
narrative_ontology:constraint_victim(reading_acquisition_mechanism__whole_language_reading, struggling_readers).
narrative_ontology:constraint_victim(reading_acquisition_mechanism__whole_language_reading, dyslexic_students).
narrative_ontology:constraint_victim(reading_acquisition_mechanism__whole_language_reading, low_income_children_without_home_literacy_support).
narrative_ontology:constraint_victim(reading_acquisition_mechanism__whole_language_reading, parents_of_struggling_readers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(reading_acquisition_mechanism__whole_language_reading, elementary_teachers).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Credential elementary teachers and define what counts as literacy expertise. Coursework and practicum hours are organized around constructivist reading theory, child observation, and literature study; code instruction has historically been an elective or a critique rather than a core method. Their graduates staff the classrooms, and their faculty's standing depends on the pedagogy's legitimacy. Changing the curriculum means retraining faculty and ceding authority to an evidence base produced outside the institution.
narrative_ontology:constraint_stakeholder(reading_acquisition_mechanism__whole_language_reading, teacher_education_programs, agenda_setter,
    institutional, generational, constrained, national).

% Sell leveled book collections, classroom libraries, reading-workshop units, and assessment kits keyed to meaning-first frameworks. Revenue tracks district adoptions and teacher demand; a shift to systematic code sequences would obsolete inventories and assessment instruments, so they market to teachers and literacy coaches rather than to children or parents.
narrative_ontology:constraint_stakeholder(reading_acquisition_mechanism__whole_language_reading, literacy_materials_publishers, beneficiary,
    institutional, generational, mobile, global).

% Deliver reading instruction through read-alouds, shared reading, conferences, and independent reading time. The framework grants wide discretion over texts and methods and requires little scripted preparation. They are also evaluated on children's reading outcomes and absorb the classroom consequences of children who cannot decode, often without diagnostic training to distinguish a method failure from a child difference. Their professional networks, materials, and reputations are bound to the framework.
narrative_ontology:constraint_stakeholder(reading_acquisition_mechanism__whole_language_reading, elementary_teachers, beneficiary,
    organized, biographical, constrained, local).
narrative_ontology:stakeholder_secondary_role(reading_acquisition_mechanism__whole_language_reading, elementary_teachers, payer).

% Children who do not extract the code from exposure. They are taught to use pictures, sentence context, and initial sounds to guess words, and their errors are often read as evidence of comprehension strength. They cannot leave the classroom; attendance is compulsory and their parents control enrollment. By third grade many have concluded they are bad readers, and the label follows them into later schooling.
narrative_ontology:constraint_stakeholder(reading_acquisition_mechanism__whole_language_reading, struggling_readers, payer,
    powerless, biographical, trapped, local).

% Children with a neurodevelopmental difference in phonological processing who need explicit, cumulative code instruction. Meaning-first instruction gives them no path into the code; they are typically identified late, after repeated failure, and routed to special education evaluation rather than to better classroom instruction. Their families may eventually purchase private diagnostic tutoring outside the system, if they can afford it.
narrative_ontology:constraint_stakeholder(reading_acquisition_mechanism__whole_language_reading, dyslexic_students, payer,
    powerless, biographical, trapped, local).

% Children whose school is their only reliable source of books and reading instruction. The framework assumes home storybook exposure, rich oral language input, and adults who read to them; where those are absent, the implicit route has little to work with. Their parents may work multiple jobs, may have limited literacy themselves, or may lack the standing to challenge a school's method, and private remediation is out of reach.
narrative_ontology:constraint_stakeholder(reading_acquisition_mechanism__whole_language_reading, low_income_children_without_home_literacy_support, payer,
    powerless, biographical, constrained, local).

% Notice that a child is not reading but are told the child is developmentally on track, a late bloomer, or simply needs more time with books. They must decide whether to trust the school, pay for outside evaluation or tutoring, or fight for services. Wealthy parents can buy their way out of the method; most depend on what the district provides, and formal diagnosis often arrives years after the first warning sign.
narrative_ontology:constraint_stakeholder(reading_acquisition_mechanism__whole_language_reading, parents_of_struggling_readers, payer,
    moderate, biographical, constrained, local).

% Produce the experimental and neurocognitive evidence on how word recognition develops, including findings that explicit grapheme-phoneme instruction outperforms meaning-focused approaches on word-level outcomes. They can publish, testify, and advise, but they do not control teacher credentialing, district adoptions, or classroom practice, and their findings reach the profession diluted or decades late.
narrative_ontology:constraint_stakeholder(reading_acquisition_mechanism__whole_language_reading, reading_researchers, excluded,
    analytical, generational, analytical, national).

% Provide structured code-based intervention for children the classroom did not teach to read. Demand for their services is generated upstream by those failures; they are paid by families or by districts for special education placements. Their work is expensive and arrives late, and its necessity is itself evidence about the instruction that preceded it.
narrative_ontology:constraint_stakeholder(reading_acquisition_mechanism__whole_language_reading, remedial_reading_specialists_and_tutors, beneficiary,
    moderate, biographical, mobile, regional).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(reading_acquisition_mechanism__whole_language_reading, elementary_teachers).
narrative_ontology:fixing_cost_class(reading_acquisition_mechanism__whole_language_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Organizes early literacy instruction around whole, meaningful texts: children hear rich language, read real books, write for purposes, and teachers respond to individual development rather than delivering a fixed sequence. It solves the coordination problem of keeping classroom practice centered on comprehension and motivation, and it locates curricular authority with the teacher who knows the children.
% TRANSFER_FUNCTION: Moves children's instructional time and public reading budgets into whole-text engagement, teacher-directed facilitation, and materials purchases; the cost that would have been paid up front (systematic code instruction) is deferred to later remediation, special education, private tutoring, and the children's own life outcomes.
% ABSENT_VOICES: The children who cannot decode are present in the room but have no seat at the table: they are five to eight years old, cannot name what is missing, and are often labeled unmotivated or learning-disabled rather than under-instructed. Their parents are told to wait. Reading researchers who study word recognition are excluded from curriculum governance in meaning-first districts. They are in the classroom, in the journals, and at the PTA meeting, but not in the adoption decision.
% DISAPPEARANCE_RATIONALE: If meaning-first reading instruction vanished overnight, teacher preparation would have to be rebuilt around code instruction, leveled-text inventories and workshop materials would lose their market, literacy coaching roles would be redefined, and millions of children would receive explicit decoding instruction in the early grades. The professional apparatus that staffs and supplies reading instruction would reorganize; the children would be the least disrupted part.
% FOUNDING_PROBLEM: Early reading instruction had become fragmented skills drill: controlled-vocabulary basals, worksheets, and round-robin reading produced children who could call words but could not comprehend, and who disliked reading.
% FOUNDING_PROBLEM_CORROBORATION: Meaning-first advocates attest the problem is still live, pointing to test-prep-driven instruction and scripted programs in high-poverty schools. Cognitive scientists and the parents of struggling readers attest it has been substantially solved, pointing to evidence-based programs that pair systematic code instruction with rich text and comprehension work. No source outside the benefiting professional apparatus supports the claim that meaning-first instruction with no code sequence is still the remedy.
narrative_ontology:disappearance_verdict(reading_acquisition_mechanism__whole_language_reading, world_rearranges).
narrative_ontology:founding_problem_status(reading_acquisition_mechanism__whole_language_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(reading_acquisition_mechanism__whole_language_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(reading_acquisition_mechanism__whole_language_reading, 'none', 1).
narrative_ontology:epsilon_provenance(reading_acquisition_mechanism__whole_language_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(reading_acquisition_mechanism__whole_language_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(reading_acquisition_mechanism__whole_language_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(reading_acquisition_mechanism__whole_language_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The extractiveness score reflects the share of children for whom implicit code acquisition fails and the severity of the consequence: a child who leaves third grade unable to decode carries the cost for life, and the arrangement defers its expense to special education, tutoring, and later remediation rather than paying it in the early grades (the expected structural delta: low initial instructional cost, high long-term remediation cost). Suppression is moderate rather than high because the mechanism is professional and diagnostic rather than physical: compulsory attendance removes the child's exit, credentialing and mandated materials remove the teacher's, and developmental-readiness framing removes the parent's ability to name the problem early. Theater is moderate and rises across the interval: as the evidence base accumulated, maintenance shifted from doing the work to narrating it (rebranding as balanced literacy while retaining cueing systems and leveled-text infrastructure). Accessibility collapse is moderate because systematic phonics remained publicly available and was re-adopted in many jurisdictions, so alternatives never fully closed even at the framework's peak. Resistance is substantial and comes largely from outside the benefiting apparatus: parents, dyslexia advocates, cognitive scientists, and state legislatures. The measurement series share one time grid so every metric is authored at every examined point.
 *
 * PERSPECTIVAL GAP:
 *   From the agenda-setter and teacher seats the arrangement is genuine coordination: a classroom organized around real books, a child treated as a meaning-maker, a professional trusted to judge. From the struggling reader's seat the same structure is a closed room: the child is asked to guess, is told the guessing is reading, and is blamed for failing. Both descriptions are of one constraint. The engine computes per-seat types from role, power, and exit; the divergence between the teacher seat and the struggling reader seat is the structural asymmetry, not a difference of opinion. Dyslexic and low-income children sit nearest the full-target end because their exits are most fully closed, while wealthy parents of struggling readers sit nearer the middle because they can purchase exit through tutoring or private evaluation.
 *
 * DIRECTIONALITY LOGIC:
 *   The beneficiary declarations name the seats that collect without bearing the cost: publishers who sell the materials, teachers who receive autonomy and reduced preparation burden, and remediation specialists whose demand is manufactured by the failures. The victim declarations name the seats that bear the cost: children who fail to decode, children with phonological differences, children without home literacy support, and the parents who must absorb or contest the consequences. Exit options differentiate within the victim set: children are trapped (compulsory attendance, no voice), low-income children are constrained (no purchased alternative), parents are constrained (some can buy exit, most cannot). Because the extraction is deferred rather than immediate, the child's directionality sits near the target end while the family's is more moderate, and the teacher sits nearer the beneficiary end despite absorbing the blame.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether this is genuine coordination with asymmetric cost (tangled rope), pure extraction in coordination dress (snare), or an arrangement whose function has atrophied while its machinery keeps running (piton). The coordination half is real: comprehension, vocabulary, and motivation gains from authentic text engagement are well documented, and for children with strong oral language and home literacy the arrangement produces good readers. The extraction half is also real: the code is not acquired by exposure for a substantial minority, and the costs land on the children least able to bear them. It is not pure extraction because the coordination function is genuine and separable from the code problem. It is not a piton: the arrangement still governs practice, still generates revenue, and still has defenders whose institutional standing depends on it, and the parties it harms are harmed severely enough that they would fix it if they could. The mandatrophy risk runs the other way: reading the meaning-first classroom as merely bad teaching hides that it is a stable professional equilibrium with beneficiaries who would lose by its repair.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_committer_structure,
    'This story is one reading (whole_language_reading) of the contested kernel reading_acquisition_mechanism. Where is the disagreement with the sibling readings located?',
    'Compare the three readings'' structural declarations: phonics_reading places the necessary condition in explicit systematic grapheme-phoneme instruction; balanced_literacy_reading places it in integrated explicit code instruction plus authentic text; this reading places it in meaningful text engagement alone, treating decoding as an emergent byproduct.',
    'The disagreement is located at one element: whether decoding is an output of exposure or a prerequisite exposure cannot supply. If the sibling readings are right, this reading''s victim set is exactly the set predicted to fail, and the extraction is structural rather than incidental.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_committer_structure, conceptual, 'Location of the disagreement among the kernel''s readings').

omega_variable(
    implicit_decoding_sufficiency,
    'Does decoding actually emerge from meaningful text exposure for children who receive no systematic code instruction?',
    'Longitudinal comparisons of meaning-first and systematic-phonics instruction on word-reading accuracy, especially for children with weak phonological awareness; response-to-intervention data showing which children fail to extract the code without explicit teaching.',
    'If decoding does not emerge for a substantial minority, the extraction is structural and the victim set is predicted rather than unlucky. If it does emerge for most children, the extractiveness score falls and the arrangement is closer to a rope with a small remediation tail.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(implicit_decoding_sufficiency, empirical, 'Whether implicit code acquisition works without explicit instruction').

omega_variable(
    reading_naturalness,
    'Is reading acquisition a natural developmental process like oral language acquisition, or does it require repurposing visual and phonological circuits that exposure alone does not drive?',
    'Neuroscience of reading (specialization of the ventral occipitotemporal region for orthographic forms), cross-linguistic and cross-cultural comparison of writing systems, and studies of children who acquire reading without instruction versus those who do not.',
    'If reading is not a natural process, this reading''s foundational premise is false at its base and the extraction is constitutive rather than incidental: the arrangement denies instruction the task requires. If reading is natural, the extraction is a matter of implementation rather than principle.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(reading_naturalness, conceptual, 'Whether reading acquisition is natural or requires explicit instruction').

omega_variable(
    failure_attribution,
    'When a child does not learn to read under meaning-first instruction, is the cause the method, the child''s cognitive profile, or the home literacy environment?',
    'Response-to-intervention designs that hold the method constant and vary the child''s profile, plus method-switch studies showing whether a child who failed under meaning-first instruction succeeds under explicit code instruction.',
    'Attribution determines whether the cost is counted against the constraint or displaced onto the child. Displacement (learning-disabled, unmotivated, not ready) is itself part of the suppression mechanism: it converts a method failure into an individual deficit and removes the parent''s grounds for objection.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(failure_attribution, empirical, 'Attribution of reading failure between method, child, and home environment').

omega_variable(
    suppression_mechanism_structural_or_internalized,
    'Is the suppression this arrangement exerts structural (mandated curricula, credentialing, compulsory attendance) or internalized (teachers'' professional identity makes explicit code instruction feel like a betrayal of children)?',
    'Post-mandate trajectory: if teachers resist explicit instruction after mandates remove the structural barriers, the suppression is substantially internalized; if practice changes quickly once mandates and materials change, it is structural.',
    'If internalized, the arrangement''s effective suppression is higher than the structural measure suggests and the resistance score overstates the likelihood of change: the profession would carry the commitment after the mandates are lifted.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(suppression_mechanism_structural_or_internalized, empirical, 'Whether professional-identity suppression is structural or internalized').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(reading_acquisition_mechanism__whole_language_reading, 0, 50).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(read_tr_t0, reading_acquisition_mechanism__whole_language_reading, theater_ratio, 0, 0.15).
narrative_ontology:measurement(read_tr_t10, reading_acquisition_mechanism__whole_language_reading, theater_ratio, 10, 0.22).
narrative_ontology:measurement(read_tr_t20, reading_acquisition_mechanism__whole_language_reading, theater_ratio, 20, 0.3).
narrative_ontology:measurement(read_tr_t30, reading_acquisition_mechanism__whole_language_reading, theater_ratio, 30, 0.38).
narrative_ontology:measurement(read_tr_t40, reading_acquisition_mechanism__whole_language_reading, theater_ratio, 40, 0.44).
narrative_ontology:measurement(read_tr_t50, reading_acquisition_mechanism__whole_language_reading, theater_ratio, 50, 0.48).

% Extraction over time
narrative_ontology:measurement(read_be_t0, reading_acquisition_mechanism__whole_language_reading, base_extractiveness, 0, 0.35).
narrative_ontology:measurement(read_be_t10, reading_acquisition_mechanism__whole_language_reading, base_extractiveness, 10, 0.45).
narrative_ontology:measurement(read_be_t20, reading_acquisition_mechanism__whole_language_reading, base_extractiveness, 20, 0.58).
narrative_ontology:measurement(read_be_t30, reading_acquisition_mechanism__whole_language_reading, base_extractiveness, 30, 0.6).
narrative_ontology:measurement(read_be_t40, reading_acquisition_mechanism__whole_language_reading, base_extractiveness, 40, 0.62).
narrative_ontology:measurement(read_be_t50, reading_acquisition_mechanism__whole_language_reading, base_extractiveness, 50, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(read_su_t0, reading_acquisition_mechanism__whole_language_reading, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(read_su_t10, reading_acquisition_mechanism__whole_language_reading, suppression_requirement, 10, 0.45).
narrative_ontology:measurement(read_su_t20, reading_acquisition_mechanism__whole_language_reading, suppression_requirement, 20, 0.58).
narrative_ontology:measurement(read_su_t30, reading_acquisition_mechanism__whole_language_reading, suppression_requirement, 30, 0.6).
narrative_ontology:measurement(read_su_t40, reading_acquisition_mechanism__whole_language_reading, suppression_requirement, 40, 0.58).
narrative_ontology:measurement(read_su_t50, reading_acquisition_mechanism__whole_language_reading, suppression_requirement, 50, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(reading_acquisition_mechanism__whole_language_reading, identity_coordination).
narrative_ontology:affects_constraint(reading_acquisition_mechanism__whole_language_reading, phonics_reading).
narrative_ontology:affects_constraint(reading_acquisition_mechanism__whole_language_reading, balanced_literacy_reading).

% DUAL FORMULATION NOTE:
% The kernel reading_acquisition_mechanism decomposes into three structurally distinct constraints because the label covers incompatible mechanisms: whole_language_reading (decoding as an emergent byproduct of meaning-driven exposure), phonics_reading (explicit systematic grapheme-phoneme instruction as the foundational mechanism), and balanced_literacy_reading (integrated explicit code instruction plus authentic text). Their extraction profiles differ because their victim sets differ: whole language imposes its cost on children who need explicit code instruction, while phonics imposes its cost (drill, motivational damage) on children who acquire code easily and on teachers. Per the epsilon-invariance principle these are separate stories, not one story with a measurement parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

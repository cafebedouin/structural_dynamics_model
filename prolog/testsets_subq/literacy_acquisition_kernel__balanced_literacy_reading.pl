% ============================================================================
% CONSTRAINT STORY: literacy_acquisition_kernel__balanced_literacy_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-05
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_literacy_acquisition_kernel__balanced_literacy_reading, []).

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
 *   constraint_id: literacy_acquisition_kernel__balanced_literacy_reading
 *   human_readable: Balanced Literacy Framework for Reading Acquisition
 *   domain: education/literacy_pedagogy/cognitive_science
 *
 * SUMMARY:
 *   Balanced literacy is the arrangement under which early reading
 *   instruction is divided between word-level work (phonemic awareness,
 *   letter-sound correspondence, word study) and meaning-level work
 *   (read-aloud, shared and guided reading of connected text, writing), with
 *   the classroom teacher responsible for deciding the proportions. It is
 *   administered through teacher preparation coursework, published
 *   leveled-text and assessment systems, district pacing guides, and
 *   benchmark assessments that group children by text level. Its legitimacy
 *   rests on the claim that the two components are complementary rather than
 *   competing, and that professional judgment rather than a prescribed
 *   sequence should allocate them. Operationally it moves substantial public
 *   money and teacher time, and it distributes the resulting benefit and cost
 *   unevenly across the seats it creates.
 *
 * KEY AGENTS:
 *   - curriculum_publishers: material beneficiary (institutional/mobile) - collects adoption, assessment, and professional-development revenue across methodological waves
 *   - teacher_preparation_programs: credential beneficiary (institutional/mobile) - controls entry to the profession and sells the coursework
 *   - classroom_teachers: primary implementer and payer (moderate/constrained) - allocates the balance and absorbs its labor costs
 *   - struggling_readers: primary target (powerless/constrained) - receive the allocation and bear its failures
 *   - state_education_agencies: agenda setter (institutional/constrained) - authorize approved programs, standards, and assessment regimes
 *   - dyslexia_advocacy_families: excluded objector (organized/constrained) - demand code instruction and evaluation, are heard but not seated
 *   - reading_researchers: analytical observer (analytical/analytical) - produce the evidence every seat cites selectively
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(literacy_acquisition_kernel__balanced_literacy_reading, 0.45).
domain_priors:suppression_score(literacy_acquisition_kernel__balanced_literacy_reading, 0.42).
domain_priors:theater_ratio(literacy_acquisition_kernel__balanced_literacy_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(literacy_acquisition_kernel__balanced_literacy_reading, extractiveness, 0.45).
narrative_ontology:constraint_metric(literacy_acquisition_kernel__balanced_literacy_reading, suppression_requirement, 0.42).
narrative_ontology:constraint_metric(literacy_acquisition_kernel__balanced_literacy_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(literacy_acquisition_kernel__balanced_literacy_reading, accessibility_collapse, 0.4).
narrative_ontology:constraint_metric(literacy_acquisition_kernel__balanced_literacy_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(literacy_acquisition_kernel__balanced_literacy_reading, tangled_rope).
narrative_ontology:human_readable(literacy_acquisition_kernel__balanced_literacy_reading, "Balanced Literacy Framework for Reading Acquisition").
narrative_ontology:topic_domain(literacy_acquisition_kernel__balanced_literacy_reading, "education/literacy_pedagogy/cognitive_science").

domain_priors:requires_active_enforcement(literacy_acquisition_kernel__balanced_literacy_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(literacy_acquisition_kernel__balanced_literacy_reading, '10380cf1-1eac-4269-b08d-def9a73b52a9').
narrative_ontology:cs_kernel_codification('10380cf1-1eac-4269-b08d-def9a73b52a9', distributed).
narrative_ontology:cs_authority_grounding('10380cf1-1eac-4269-b08d-def9a73b52a9', expertise).
narrative_ontology:cs_interpretation_layer_present('10380cf1-1eac-4269-b08d-def9a73b52a9').
narrative_ontology:cs_reading_relation('10380cf1-1eac-4269-b08d-def9a73b52a9', literacy_acquisition_kernel__phonics_reading, coexists_with).
narrative_ontology:cs_reading_relation('10380cf1-1eac-4269-b08d-def9a73b52a9', literacy_acquisition_kernel__structured_literacy_reading, influences).
narrative_ontology:cs_reading_relation('10380cf1-1eac-4269-b08d-def9a73b52a9', literacy_acquisition_kernel__whole_language_reading, forecloses).
narrative_ontology:cs_axiom('10380cf1-1eac-4269-b08d-def9a73b52a9', foundational, decoding_and_meaning_instruction_are_complementary).
narrative_ontology:cs_axiom_status(decoding_and_meaning_instruction_are_complementary, holdable).
narrative_ontology:cs_axiom_grounding('10380cf1-1eac-4269-b08d-def9a73b52a9', decoding_and_meaning_instruction_are_complementary, empirically_contingent).
narrative_ontology:cs_axiom('10380cf1-1eac-4269-b08d-def9a73b52a9', foundational, teacher_judgment_allocates_instructional_balance).
narrative_ontology:cs_axiom_status(teacher_judgment_allocates_instructional_balance, holdable).
narrative_ontology:cs_axiom_grounding('10380cf1-1eac-4269-b08d-def9a73b52a9', teacher_judgment_allocates_instructional_balance, conventional).
narrative_ontology:cs_axiom('10380cf1-1eac-4269-b08d-def9a73b52a9', secondary, contextual_reading_precedes_and_develops_code_skill).
narrative_ontology:cs_axiom_status(contextual_reading_precedes_and_develops_code_skill, overridden).
narrative_ontology:cs_axiom_grounding('10380cf1-1eac-4269-b08d-def9a73b52a9', contextual_reading_precedes_and_develops_code_skill, empirically_contingent).
narrative_ontology:cs_reference_frame('10380cf1-1eac-4269-b08d-def9a73b52a9', teacher_judgment_allocates_instructional_balance).
narrative_ontology:cs_drift_state('10380cf1-1eac-4269-b08d-def9a73b52a9', science_of_reading_mandate_era, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('10380cf1-1eac-4269-b08d-def9a73b52a9', '').
narrative_ontology:cs_kernel_id(literacy_acquisition_kernel__balanced_literacy_reading, literacy_acquisition_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(literacy_acquisition_kernel__balanced_literacy_reading, curriculum_publishers).
narrative_ontology:constraint_beneficiary(literacy_acquisition_kernel__balanced_literacy_reading, teacher_preparation_programs).
narrative_ontology:constraint_victim(literacy_acquisition_kernel__balanced_literacy_reading, classroom_teachers).
narrative_ontology:constraint_victim(literacy_acquisition_kernel__balanced_literacy_reading, struggling_readers).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Produces the leveled-text libraries, benchmark assessment kits, phonics supplements, and professional-development packages that districts buy to run the framework. When emphasis shifts toward code, the same houses re-bundle existing products under new vocabulary, so adoption revenue survives the shift. Collects the material share of every adoption cycle and carries almost none of the classroom labor.
narrative_ontology:constraint_stakeholder(literacy_acquisition_kernel__balanced_literacy_reading, curriculum_publishers, beneficiary,
    institutional, generational, mobile, global).

% Credential gatekeepers: their courses, faculty lines, and practicum placements define what a new teacher is expected to know. The framework lets them keep both code-focused and meaning-focused offerings and sell continuing-education credits to practicing teachers. They are judged by accreditation and enrollment rather than by the reading outcomes of children they rarely see.
narrative_ontology:constraint_stakeholder(literacy_acquisition_kernel__balanced_literacy_reading, teacher_preparation_programs, beneficiary,
    institutional, generational, mobile, national).

% Decide the actual proportions in the classroom: minutes for word study, small-group leveled reading, read-aloud, and writing. Their judgment is the framework's stated engine, yet pacing calendars, benchmark assessments, and scripted programs constrain it. Many pay for their own professional development, keep the running records that group children, and are held responsible when children do not progress. Leaving means exiting the profession or moving to a school with a different mandate.
narrative_ontology:constraint_stakeholder(literacy_acquisition_kernel__balanced_literacy_reading, classroom_teachers, payer,
    moderate, biographical, constrained, local).
narrative_ontology:stakeholder_secondary_role(literacy_acquisition_kernel__balanced_literacy_reading, classroom_teachers, agenda_setter).

% Children whose word-level reading does not develop from context and leveled text. They are grouped by benchmark level rather than by the specific skill that is missing, so the gap widens while the label follows them. Exit depends on a parent who recognizes the problem and can pay for outside evaluation or tutoring; children in low-income families usually cannot.
narrative_ontology:constraint_stakeholder(literacy_acquisition_kernel__balanced_literacy_reading, struggling_readers, payer,
    powerless, biographical, constrained, local).

% Approve curricula, set standards, procure assessments, and administer literacy grants. They authorize what counts as an approved program and can mandate change from above, but they depend on publishers for materials and on teacher preparation programs for the workforce, so their discretion is bounded by what those sectors can supply.
narrative_ontology:constraint_stakeholder(literacy_acquisition_kernel__balanced_literacy_reading, state_education_agencies, agenda_setter,
    institutional, generational, constrained, national).

% Organize to demand structured code instruction and evaluation for children showing early signs of reading difficulty. They are heard in public comment and litigation but are not seated in curriculum design, and are routinely told the approach is research-based and the child's difficulty is developmental or motivational. Their exit is to leave public school or pay privately.
narrative_ontology:constraint_stakeholder(literacy_acquisition_kernel__balanced_literacy_reading, dyslexia_advocacy_families, excluded,
    organized, biographical, constrained, national).

% Produce the experimental and meta-analytic evidence that every camp cites selectively. They do not set the balance, but their findings determine which claims stay legitimate. They neither collect from nor pay into the arrangement, so their position is analytical only.
narrative_ontology:constraint_stakeholder(literacy_acquisition_kernel__balanced_literacy_reading, reading_researchers, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(literacy_acquisition_kernel__balanced_literacy_reading, curriculum_publishers).
narrative_ontology:fixing_cost_class(literacy_acquisition_kernel__balanced_literacy_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Allocates scarce instructional minutes and materials across two components of early reading that both matter, and supplies a shared vocabulary so teachers, administrators, publishers, and teacher educators can work from one plan in heterogeneous classrooms.
% TRANSFER_FUNCTION: Moves public education budgets and teachers' uncompensated time into purchased materials, assessment kits, and professional development; and moves instructional attention away from the children who need intensive word-level work toward activities that are easier to administer for a whole class.
% ABSENT_VOICES: Children who fail to decode cannot testify, and their interests arrive only through parents able to afford evaluation or navigate advocacy. Also absent from design decisions are researchers whose evidence contradicts the allocation, and families without the resources to litigate or opt out.
% DISAPPEARANCE_RATIONALE: Publisher product lines, teacher-preparation courses, benchmark assessment contracts, and district professional-development cycles are all built on this framework and would have to be reconfigured. What would not necessarily change is children's reading itself: the instructional function would be picked up by another framework within a school year, so the institutional world rearranges while the cognitive outcome may not.
% FOUNDING_PROBLEM: Early literacy instruction was split between meaning-centered and code-centered approaches, each able to point to children the other failed, and teachers had no shared framework for dividing instructional time. Balanced literacy was built to integrate the two and to lodge the allocation decision with the professional teacher.
% FOUNDING_PROBLEM_CORROBORATION: Experimental and meta-analytic reading research corroborates that both systematic code instruction and rich text experience contribute to reading acquisition, which attests the founding problem was real but not that this framework resolves it. Dyslexia advocacy groups and parents of struggling readers attest the problem persists for word-level reading; publishers and teacher preparation programs attest it is solved well enough to keep the framework in place. No outside party attests that the framework as implemented achieves the integration it claims.
narrative_ontology:disappearance_verdict(literacy_acquisition_kernel__balanced_literacy_reading, world_rearranges).
narrative_ontology:founding_problem_status(literacy_acquisition_kernel__balanced_literacy_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(literacy_acquisition_kernel__balanced_literacy_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(literacy_acquisition_kernel__balanced_literacy_reading, 'none', 1).
narrative_ontology:epsilon_provenance(literacy_acquisition_kernel__balanced_literacy_reading, 0.45, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(literacy_acquisition_kernel__balanced_literacy_reading_tests).
:- end_tests(literacy_acquisition_kernel__balanced_literacy_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored from what the arrangement does, independently of the claim. Extractiveness is moderate (0.45): the framework moves substantial public and private money into materials, assessment, and professional development, and consumes teacher time, but it also performs a real allocation function no single actor could perform alone. Suppression is moderate (0.42): persistence depends on approved-program lists, assessment regimes, and credential requirements rather than force, and alternatives remain partly available. Theater is substantial (0.45): the balance is rarely operationalized, so a large share of professional activity is workshop and branding activity that does not change classroom practice. Accessibility collapse is comparatively low (0.40) because teachers supplement, families buy tutoring, and alternative programs exist; resistance is comparatively high (0.60) because parents, advocacy groups, and researchers actively contest the allocation. The measurement series share one time grid: extractiveness and theater rise throughout as the material and professional apparatus grows, while suppression rises to a peak at t=24 and eases at t=30 as state-level mandates displaced the framework's assessment and leveling regime; extraction did not fall with suppression because publishers re-bundled the same products under the new vocabulary. Claim and metrics are deliberately not reconciled: if the engine computes a different seat type, that divergence is the measurement this story exists to take.
 *
 * PERSPECTIVAL GAP:
 *   Seats should diverge sharply. The publisher and teacher-education seats experience a stable market and a professional service; the teacher seat experiences an under-specified mandate with unpaid implementation; the child seat experiences a grouping decision made by level rather than by need; the advocacy family experiences a closed door with polite hearings. The same structural facts produce these different perceptions because exit options and the location of costs differ across seats, not because the seats disagree about facts.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries sit near the beneficiary end: publishers and teacher preparation programs collect revenue and credential rents while bearing little of the classroom cost, so their effective extraction is damped. Payers sit toward the target end: teachers because their labor and autonomy are consumed with constrained exit, struggling readers because the arrangement's failures land on them with the least ability to leave. State agencies sit mid-range: they administer the regime but are themselves bounded by publishers and preparation programs. No directionality overrides are declared. The override surface is keyed to power atoms, and three seats share the institutional atom with genuinely different structural relationships, so an atom-level override would corrupt the correct seats along with the incorrect one; roles and exit options carry the differentiation instead.
 *
 * MANDATROPHY ANALYSIS:
 *   The arrangement's mandate was to integrate code and meaning instruction. That integration is now broadly accepted in evidence, which raises the mandatrophy question: does the framework persist because the problem is live, or because the institutions built around it need it to be? The reading is claimed as tangled rope rather than snare because a genuine allocation coordination exists and is separable in principle from the material churn; the omega on the coordination/extraction boundary records that uncertainty. If classroom observation showed the phonics component is incidental, the same structural data would read as a coordination cover story over extraction; if it showed genuinely systematic code instruction alongside rich text, the extraction reading would weaken. The R5 genealogy fields keep origin mythology from settling this: only the mismatch between founding-problem status and disappearance verdict is consumed, and the corroboration field names parties outside the beneficiary set.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_identity,
    'Is the balance of balanced literacy a genuine third reading of the literacy_acquisition_kernel, or a whole-language reading under a new label?',
    'Audit classroom time allocation and materials in classrooms labeled balanced: measure the share of word-level instruction that is systematic and sequential versus incidental cueing, and whether grouping follows skill diagnostics or text level.',
    'If the phonics component is incidental, this constraint is structurally a whole-language variant: the coordination function collapses into the same cover story as whole_language_reading and its effective extractiveness should be read higher. If the phonics component is genuinely systematic, it is a distinct reading with a real coordination function and the extraction is the method-churn layer. The sibling readings differ from this one on sequencing (whether decoding precedes text) and on adjudication authority (prescribed scope-and-sequence versus teacher judgment).',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_identity, conceptual, 'Whether balanced literacy is a distinct reading of literacy_acquisition_kernel or a rebrand of whole language; siblings are phonics_reading, whole_language_reading and structured_literacy_reading.').

omega_variable(
    victim_attribution_ambiguity,
    'Who actually bears the cost when the balance is misallocated: children who fail to decode, all children through reduced text complexity, or teachers through uncompensated labor?',
    'Longitudinal reading outcomes disaggregated by initial skill profile and family income, combined with teacher time-use surveys and records of out-of-pocket professional development spending.',
    'If struggling decoders bear most of the cost, directionality concentrates on the powerless seat. If the cost is broadly shared through reduced text engagement, the victim set shifts toward all early readers and the extraction reading weakens. If teachers bear most of it, the arrangement reads as extraction from labor rather than from children.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(victim_attribution_ambiguity, empirical, 'Which seat actually absorbs the arrangement''s costs.').

omega_variable(
    extraction_coordination_boundary,
    'Is the material and professional-development spending extraction riding on a genuine coordination function, or is the coordination itself the product being sold?',
    'Cost accounting of curriculum adoption relative to instructional value delivered, plus natural experiments where districts reduced purchased materials and professional-development contracts without measurable outcome loss.',
    'If materials are separable from the coordination, the publisher and teacher-preparation seats are pure extractors and the constraint moves toward snare. If they are not separable, the spending is partly the price of coordination and the tangled-rope reading is supported.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(extraction_coordination_boundary, conceptual, 'Whether the extraction is separable from the coordination it rides on.').

omega_variable(
    implementation_fidelity,
    'Balance is not operationalized anywhere; do classrooms labeled balanced constitute one constraint or a family of different allocations?',
    'Observational coding of time allocation across a representative sample of labeled classrooms, followed by cluster analysis of classroom profiles.',
    'If the label covers wildly different allocations, the authored extractiveness is an average over a heterogeneous set and the story should be decomposed into per-profile constraints under the epsilon-invariance principle.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(implementation_fidelity, empirical, 'Whether the label names one arrangement or several.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(literacy_acquisition_kernel__balanced_literacy_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(lite_tr_t0, literacy_acquisition_kernel__balanced_literacy_reading, theater_ratio, 0, 0.22).
narrative_ontology:measurement(lite_tr_t6, literacy_acquisition_kernel__balanced_literacy_reading, theater_ratio, 6, 0.27).
narrative_ontology:measurement(lite_tr_t12, literacy_acquisition_kernel__balanced_literacy_reading, theater_ratio, 12, 0.32).
narrative_ontology:measurement(lite_tr_t18, literacy_acquisition_kernel__balanced_literacy_reading, theater_ratio, 18, 0.37).
narrative_ontology:measurement(lite_tr_t24, literacy_acquisition_kernel__balanced_literacy_reading, theater_ratio, 24, 0.42).
narrative_ontology:measurement(lite_tr_t30, literacy_acquisition_kernel__balanced_literacy_reading, theater_ratio, 30, 0.45).

% Extraction over time
narrative_ontology:measurement(lite_be_t0, literacy_acquisition_kernel__balanced_literacy_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(lite_be_t6, literacy_acquisition_kernel__balanced_literacy_reading, base_extractiveness, 6, 0.34).
narrative_ontology:measurement(lite_be_t12, literacy_acquisition_kernel__balanced_literacy_reading, base_extractiveness, 12, 0.38).
narrative_ontology:measurement(lite_be_t18, literacy_acquisition_kernel__balanced_literacy_reading, base_extractiveness, 18, 0.42).
narrative_ontology:measurement(lite_be_t24, literacy_acquisition_kernel__balanced_literacy_reading, base_extractiveness, 24, 0.44).
narrative_ontology:measurement(lite_be_t30, literacy_acquisition_kernel__balanced_literacy_reading, base_extractiveness, 30, 0.45).

% Suppression requirement over time
narrative_ontology:measurement(lite_su_t0, literacy_acquisition_kernel__balanced_literacy_reading, suppression_requirement, 0, 0.24).
narrative_ontology:measurement(lite_su_t6, literacy_acquisition_kernel__balanced_literacy_reading, suppression_requirement, 6, 0.3).
narrative_ontology:measurement(lite_su_t12, literacy_acquisition_kernel__balanced_literacy_reading, suppression_requirement, 12, 0.36).
narrative_ontology:measurement(lite_su_t18, literacy_acquisition_kernel__balanced_literacy_reading, suppression_requirement, 18, 0.41).
narrative_ontology:measurement(lite_su_t24, literacy_acquisition_kernel__balanced_literacy_reading, suppression_requirement, 24, 0.46).
narrative_ontology:measurement(lite_su_t30, literacy_acquisition_kernel__balanced_literacy_reading, suppression_requirement, 30, 0.42).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(literacy_acquisition_kernel__balanced_literacy_reading, resource_allocation).
narrative_ontology:affects_constraint(literacy_acquisition_kernel__balanced_literacy_reading, literacy_acquisition_kernel__phonics_reading).
narrative_ontology:affects_constraint(literacy_acquisition_kernel__balanced_literacy_reading, literacy_acquisition_kernel__whole_language_reading).
narrative_ontology:affects_constraint(literacy_acquisition_kernel__balanced_literacy_reading, literacy_acquisition_kernel__structured_literacy_reading).

% DUAL FORMULATION NOTE:
% Balanced literacy is one reading of the literacy_acquisition_kernel and is decomposed per the epsilon-invariance principle. The kernel's label conflates structurally distinct claims about sequencing, adjudication authority, and the role of connected text; each reading has its own extractiveness, beneficiary set, and seat structure, and this story is only the balanced_literacy_reading. The sibling readings are separate constraints, not alternative angles on this one. Edges are declared to all three so contamination analysis can propagate across the family.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

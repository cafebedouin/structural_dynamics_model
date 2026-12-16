% ============================================================================
% CONSTRAINT STORY: dsm_taxonomy_kernel__biomedical_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_dsm_taxonomy_kernel__biomedical_reading, []).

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
 *   constraint_id: dsm_taxonomy_kernel__biomedical_reading
 *   human_readable: DSM Diagnostic Taxonomy as Neurobiological Disease Classification
 *   domain: medical/psychiatric/epistemic
 *
 * SUMMARY:
 *   The DSM is the operative classification of mental disorder in US clinical
 *   practice, research, billing, civil commitment, and disability
 *   determination. This story is the biomedical reading of that arrangement:
 *   the categories are taken to name objective neurobiological disease
 *   entities that empirical research can discover, so the classification is a
 *   genuine coordination device whose defects are measurement errors to be
 *   corrected by better science. Read by its own lights, the arrangement
 *   still shows an asymmetric structure that the reading does not dissolve: a
 *   professional association owns the text and the authority to revise it,
 *   manufacturers get an indication market for every category and threshold,
 *   payers get an administrative vocabulary, and courts, schools, and
 *   employers get a sorting device. People who meet criteria carry the other
 *   side: stigma, medication exposure, a durable record, and, under civil
 *   commitment, loss of liberty. The authored metrics describe that
 *   operation; they are not tuned to the reading's hope for it.
 *
 * KEY AGENTS:
 *   - psychiatric_profession: agenda setter (institutional/constrained) â owns and revises the text, collects jurisdiction and reimbursement
 *   - pharmaceutical_industry: beneficiary (powerful/mobile) â converts categories and thresholds into indication markets
 *   - third_party_payers: beneficiary (institutional/constrained) â gains billing and medical-necessity legibility
 *   - behavioral_conformity_institutions: beneficiary (institutional/mobile) â gains sorting and management legibility
 *   - diagnosed_patients: primary target (moderate/constrained) â bears stigma, medication, and the record
 *   - civilly_committed_patients: primary target (powerless/trapped) â bears the coercive core
 *   - neurobiology_research_community: analytical participant (organized/analytical) â tests whether the categories refer
 *   - survivor_and_disability_advocacy: excluded (organized/constrained) â objects without authority over the text
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(dsm_taxonomy_kernel__biomedical_reading, 0.62).
domain_priors:suppression_score(dsm_taxonomy_kernel__biomedical_reading, 0.7).
domain_priors:theater_ratio(dsm_taxonomy_kernel__biomedical_reading, 0.38).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(dsm_taxonomy_kernel__biomedical_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(dsm_taxonomy_kernel__biomedical_reading, suppression_requirement, 0.7).
narrative_ontology:constraint_metric(dsm_taxonomy_kernel__biomedical_reading, theater_ratio, 0.38).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(dsm_taxonomy_kernel__biomedical_reading, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(dsm_taxonomy_kernel__biomedical_reading, resistance, 0.58).

% --- Constraint claim ---
narrative_ontology:constraint_claim(dsm_taxonomy_kernel__biomedical_reading, tangled_rope).
narrative_ontology:human_readable(dsm_taxonomy_kernel__biomedical_reading, "DSM Diagnostic Taxonomy as Neurobiological Disease Classification").
narrative_ontology:topic_domain(dsm_taxonomy_kernel__biomedical_reading, "medical/psychiatric/epistemic").

domain_priors:requires_active_enforcement(dsm_taxonomy_kernel__biomedical_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(dsm_taxonomy_kernel__biomedical_reading, '3f86d138-072d-4eb2-a423-936b6bd6c18d').
narrative_ontology:cs_kernel_codification('3f86d138-072d-4eb2-a423-936b6bd6c18d', fixed_text).
narrative_ontology:cs_authority_grounding('3f86d138-072d-4eb2-a423-936b6bd6c18d', expertise).
narrative_ontology:cs_interpretation_layer_present('3f86d138-072d-4eb2-a423-936b6bd6c18d').
narrative_ontology:cs_reading_relation('3f86d138-072d-4eb2-a423-936b6bd6c18d', dsm_taxonomy_kernel__critical_psychiatry_reading, coexists_with).
narrative_ontology:cs_reading_relation('3f86d138-072d-4eb2-a423-936b6bd6c18d', dsm_taxonomy_kernel__neurodiversity_reading, influences).
narrative_ontology:cs_axiom('3f86d138-072d-4eb2-a423-936b6bd6c18d', foundational, dsm_categories_refer_to_neurobiological_natural_kinds).
narrative_ontology:cs_axiom_status(dsm_categories_refer_to_neurobiological_natural_kinds, holdable).
narrative_ontology:cs_axiom_grounding('3f86d138-072d-4eb2-a423-936b6bd6c18d', dsm_categories_refer_to_neurobiological_natural_kinds, empirically_contingent).
narrative_ontology:cs_axiom('3f86d138-072d-4eb2-a423-936b6bd6c18d', secondary, symptom_based_operational_criteria_suffice_for_disease_classification).
narrative_ontology:cs_axiom_status(symptom_based_operational_criteria_suffice_for_disease_classification, overridden).
narrative_ontology:cs_axiom_grounding('3f86d138-072d-4eb2-a423-936b6bd6c18d', symptom_based_operational_criteria_suffice_for_disease_classification, empirically_contingent).
narrative_ontology:cs_reference_frame('3f86d138-072d-4eb2-a423-936b6bd6c18d', empirical_disease_entity_framework).
narrative_ontology:cs_drift_state('3f86d138-072d-4eb2-a423-936b6bd6c18d', post_rdoc_era, gap(axiom_overriding, substantial, true)).
narrative_ontology:cs_created_at('3f86d138-072d-4eb2-a423-936b6bd6c18d', '').
narrative_ontology:cs_kernel_id(dsm_taxonomy_kernel__biomedical_reading, dsm_taxonomy_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(dsm_taxonomy_kernel__biomedical_reading, psychiatric_profession).
narrative_ontology:constraint_beneficiary(dsm_taxonomy_kernel__biomedical_reading, pharmaceutical_industry).
narrative_ontology:constraint_beneficiary(dsm_taxonomy_kernel__biomedical_reading, third_party_payers).
narrative_ontology:constraint_beneficiary(dsm_taxonomy_kernel__biomedical_reading, behavioral_conformity_institutions).
narrative_ontology:constraint_victim(dsm_taxonomy_kernel__biomedical_reading, diagnosed_patients).
narrative_ontology:constraint_victim(dsm_taxonomy_kernel__biomedical_reading, civilly_committed_patients).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(dsm_taxonomy_kernel__biomedical_reading, diagnosed_patients).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Owns and revises the DSM through appointed task forces and work groups, certifies training, and holds the clinical authority that courts and insurers defer to. Every code supports reimbursement, hospital privileges, expert testimony, and research funding. Individual clinicians mostly want to help patients; the profession as a seat collects the jurisdiction and cannot exit the classification it administers.
narrative_ontology:constraint_stakeholder(dsm_taxonomy_kernel__biomedical_reading, psychiatric_profession, agenda_setter,
    institutional, generational, constrained, national).

% Each approved indication tied to a category opens a market, and each broadened threshold expands it. Manufacturers fund trials, professional education, and patient advocacy, and can shift investment across indications and jurisdictions. They do not own the text, but they are the seat that converts its categories into revenue.
narrative_ontology:constraint_stakeholder(dsm_taxonomy_kernel__biomedical_reading, pharmaceutical_industry, beneficiary,
    powerful, biographical, mobile, global).

% Use the codes to decide what is medically necessary, what is covered, and what is paid. The classification gives them administrative legibility and a cost-control vocabulary; it also obligates coverage and forces payment for treatments the categories authorize. They cannot leave the vocabulary without a replacement.
narrative_ontology:constraint_stakeholder(dsm_taxonomy_kernel__biomedical_reading, third_party_payers, beneficiary,
    institutional, generational, constrained, national).

% Courts, schools, employers, and prisons use diagnosis to sort, excuse, punish, accommodate, or manage people: competence assessments, accommodation requests, discipline decisions, custody classification. They gain legibility and a way to route responsibility to the treatment system, and they bear little cost when a category is wrong.
narrative_ontology:constraint_stakeholder(dsm_taxonomy_kernel__biomedical_reading, behavioral_conformity_institutions, beneficiary,
    institutional, generational, mobile, national).

% Anyone meeting threshold criteria. The diagnosis can unlock treatment, insurance, accommodation, identity, and community, and it also enters a durable record that follows them into custody decisions, child welfare, employment, and insurance. They rarely choose the category they receive and cannot usually remove it; refusal of treatment can itself be recorded as evidence of illness.
narrative_ontology:constraint_stakeholder(dsm_taxonomy_kernel__biomedical_reading, diagnosed_patients, payer,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(dsm_taxonomy_kernel__biomedical_reading, diagnosed_patients, beneficiary).

% Held under civil commitment statutes on the basis of a diagnosis plus a dangerousness or capacity finding, decided in a hearing where the treating experts are usually the petitioners. They bear detention, involuntary medication, and the presumption that contesting the diagnosis is a symptom. Exit depends on convincing the same institution that holds them.
narrative_ontology:constraint_stakeholder(dsm_taxonomy_kernel__biomedical_reading, civilly_committed_patients, payer,
    powerless, biographical, trapped, national).

% Tests whether the categories have neural, genetic, or physiological referents. Funding, publication, and careers are organized around the categories even when findings cut across them. The community can analyze the structure without owning it and without bearing the clinical consequences of its errors.
narrative_ontology:constraint_stakeholder(dsm_taxonomy_kernel__biomedical_reading, neurobiology_research_community, observer,
    organized, generational, analytical, global).

% People who have been diagnosed, detained, or medicated, and their organizations. They contest the disease framing, the coercion, and the thresholds, and they hold seats only in invited public-comment roles with no vote over the text. Their objections are recorded and then adjudicated by the profession that owns the categories.
narrative_ontology:constraint_stakeholder(dsm_taxonomy_kernel__biomedical_reading, survivor_and_disability_advocacy, excluded,
    organized, generational, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(dsm_taxonomy_kernel__biomedical_reading, psychiatric_profession).
narrative_ontology:fixing_cost_class(dsm_taxonomy_kernel__biomedical_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides one shared vocabulary across clinicians, researchers, courts, and payers: a symptom presentation can be communicated, matched to a treatment or trial, billed, and studied in aggregate. Without some common classification, clinical communication and treatment comparison do not compose across sites.
% TRANSFER_FUNCTION: Moves authority over the definition of mental disorder to the professional association that owns the text; moves money from patients and payers to clinicians and manufacturers through the treatments each category authorizes; moves liberty from people meeting criteria to custodial and treatment institutions under civil commitment.
% ABSENT_VOICES: People who meet criteria but have no vote on the text: civilly committed patients, people harmed by medication or by a wrong diagnosis, and disability or survivor advocates. Task forces are dominated by academic psychiatry, and a large share of members have disclosed industry ties; the objecting seats are heard in public comment and then overruled by the owners of the document.
% DISAPPEARANCE_RATIONALE: If the DSM vanished overnight, billing, clinical trials, commitment hearings, disability determinations, and licensing exams would lose their operative vocabulary. The disease-identification function would re-form around the ICD or a successor within months; the coercive and commercial functions would re-attach to whatever codes replaced it rather than disappear. What would rearrange is the distribution of authority and revenue, not the underlying need for classification.
% FOUNDING_PROBLEM: Early twentieth-century psychiatry had no agreed vocabulary: 'insanity' served legal administration, outcome comparisons were impossible across hospitals, and treatment was matched to institutional habit rather than to illness. An operational, communicable classification was built to make diagnosis reliable, research comparable, and treatment mappable to illness.
% FOUNDING_PROBLEM_CORROBORATION: The origin is attested by independent historians and sociologists of medicine, not by the owning profession. The reliability half is corroborated by methodologists who replicated the field-trial kappa results. The status of the validity half is corroborated outside the commercial beneficiaries by the National Institute of Mental Health's 2013 statement that DSM categories lack validity as disease entities and its launch of RDoC, and by cross-disorder findings from non-industry-funded genomics consortia; survivor testimony corroborates the harm half. No independent source attests that the categories are validated neurobiological disease entities.
narrative_ontology:disappearance_verdict(dsm_taxonomy_kernel__biomedical_reading, world_rearranges).
narrative_ontology:founding_problem_status(dsm_taxonomy_kernel__biomedical_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(dsm_taxonomy_kernel__biomedical_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(dsm_taxonomy_kernel__biomedical_reading, 'none', 1).
narrative_ontology:epsilon_provenance(dsm_taxonomy_kernel__biomedical_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(dsm_taxonomy_kernel__biomedical_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(dsm_taxonomy_kernel__biomedical_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(dsm_taxonomy_kernel__biomedical_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The claimed type is tangled_rope: the same text that lets a clinician match a presentation to an effective treatment also authorizes a hold, and one structure carries both. Extractiveness is 0.62 at the end of the interval: substantial, because the categories create transfers the patient does not consent to (medication, detention, capacity loss) and rents (indications, billing), but not total, because much clinical work is genuinely wanted and some treatments work. Suppression is 0.70 and is a raw structural property: civil commitment, involuntary medication, guardianship, and the administrative consequences of a record are coercive whoever administers them. Theater is 0.38: the revision process does real empirical work, but a substantial and growing share of its activity is consensus management, conflict-of-interest administration, and maintenance of categories whose validity is unresolved. Accessibility collapse is 0.60: alternatives exist (ICD, dimensional and research-domain matrices, phenomenological diagnosis), but none is usable where the DSM is load-bearing. Resistance is 0.58: survivors, critical clinicians, and some researchers contest it, and the reading treats much of that resistance as a demand for validity rather than a rejection of classification. Measurements run on one shared grid from the 1980 operational turn to 2024; suppression_requirement is tracked because enforcement capacity genuinely changed across the interval (outpatient commitment statutes, mental health courts, crisis teams, school threat assessment), not merely because extraction did.
 *
 * PERSPECTIVAL GAP:
 *   From the profession's seat the classification is a hard-won scientific instrument and an ethical necessity; from the committed patient's seat the same text is the warrant for detention and forced medication; from the manufacturer's seat it is a pipeline; from the payer's seat a cost-control vocabulary; from the court's seat a way to route responsibility into the treatment system. The reading's claim that the categories refer to disease entities does not by itself change what any of those seats experiences, which is why seat divergence has to be computed from the structure rather than settled by the claim.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries sit toward the subsidized end: the profession (authority, reimbursement), manufacturers (indication markets), payers (legibility), and conformity institutions (sorting) all collect from the arrangement without bearing its costs. The diagnosed and the committed sit toward the target end: they pay, and the committed seat sits nearest full target because exit is closed and the time horizon is a life. The research community is close to symmetric: it gains a fundable structure and bears the burden of unvalidated categories. Advocacy organizations are excluded rather than targeted: their objection is recorded, but they have no standing over the text.
 *
 * MANDATROPHY ANALYSIS:
 *   Mandatrophy here would be certifying the arrangement as either pure rope (real coordination, extraction incidental) or pure snare (coordination story as cover). The tangled_rope claim keeps both because the evidence keeps both: treatment response and heritability are hard to explain if the categories are pure artifacts, and coercion, rent flow, and unresolved validity are hard to explain if they are pure coordination. The R5 genealogy is the guard: the founding problem had a reliability half, largely solved, and a validity half, not solved; if the founding problem were declared dead while the arrangement kept rearranging billing, liberty, and research, that mismatch would flag capture. It is declared live, and the corroboration is external to the commercial beneficiaries, so the declaration is not self-serving.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement among the readings of the dsm_taxonomy_kernel located structurally, and does the location change the victim set?',
    'Hold the apparatus fixed and vary only the referent of ''category'' across the readings; compare the resulting beneficiary and victim sets and the epsilon each reading assigns to the same standing arrangement.',
    'If the disagreement is only about the referent, the readings are measurement variants over one constraint and the family decomposition plus per-reading epsilon comparison is the correct representation. If the victim sets differ structurally (all who meet criteria versus those harmed by the drug market versus those whose variation is pathologized), the readings are distinct constraints and must not be averaged.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Locates this reading''s disagreement with sibling readings at the category referent and the victim set.').

omega_variable(
    biomarker_referential_validity,
    'Do any DSM categories have established neurobiological referents that survive out-of-sample testing?',
    'Systematic review of biomarker, neuroimaging, genetic, and treatment-response findings per category with preregistered replication; the RDoC and HiTOP matrices supply the comparison structure.',
    'Established referents would support the reading''s premise and make the measured extraction transitional; repeated failure would leave the categories as administrative conveniences and move the patient seats toward the extraction-dominated end.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(biomarker_referential_validity, empirical, 'Whether DSM categories refer to discoverable neurobiological entities.').

omega_variable(
    coercion_justification,
    'Is the coercive component (civil commitment, involuntary medication, guardianship) justified by capacity impairment and net benefit, or does it primarily serve institutional convenience?',
    'Randomized or quasi-experimental comparison of involuntary treatment with supported decision-making alternatives, measured on patient outcomes and on liberty.',
    'If justified, the suppression is a defensible harm-reduction component of a coordination constraint; if not, the powerless seat''s classification is governed by extraction rather than coordination.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(coercion_justification, preference, 'Whether the coercion is a justified protection or an extraction.').

omega_variable(
    category_expansion_driver,
    'What drives the expansion of categories and thresholds over the interval: discovery, reimbursement, or market incentives?',
    'Audit each new or broadened category''s evidentiary basis against its financial beneficiaries, together with disclosure of task-force members'' industry ties.',
    'If expansion tracks market and reimbursement incentives more than discovery, the classification''s beneficiaries are capturing the text and the reading''s coordination account is undermined.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(category_expansion_driver, empirical, 'Whether category expansion tracks discovery or market incentives.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(dsm_taxonomy_kernel__biomedical_reading, 1980, 2024).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(dsm_taxonomy_biomedical_tr_t1980, dsm_taxonomy_kernel__biomedical_reading, theater_ratio, 1980, 0.2).
narrative_ontology:measurement(dsm_taxonomy_biomedical_tr_t1987, dsm_taxonomy_kernel__biomedical_reading, theater_ratio, 1987, 0.22).
narrative_ontology:measurement(dsm_taxonomy_biomedical_tr_t1994, dsm_taxonomy_kernel__biomedical_reading, theater_ratio, 1994, 0.28).
narrative_ontology:measurement(dsm_taxonomy_biomedical_tr_t2000, dsm_taxonomy_kernel__biomedical_reading, theater_ratio, 2000, 0.32).
narrative_ontology:measurement(dsm_taxonomy_biomedical_tr_t2013, dsm_taxonomy_kernel__biomedical_reading, theater_ratio, 2013, 0.36).
narrative_ontology:measurement(dsm_taxonomy_biomedical_tr_t2019, dsm_taxonomy_kernel__biomedical_reading, theater_ratio, 2019, 0.38).
narrative_ontology:measurement(dsm_taxonomy_biomedical_tr_t2024, dsm_taxonomy_kernel__biomedical_reading, theater_ratio, 2024, 0.38).

% Extraction over time
narrative_ontology:measurement(dsm_taxonomy_biomedical_be_t1980, dsm_taxonomy_kernel__biomedical_reading, base_extractiveness, 1980, 0.46).
narrative_ontology:measurement(dsm_taxonomy_biomedical_be_t1987, dsm_taxonomy_kernel__biomedical_reading, base_extractiveness, 1987, 0.49).
narrative_ontology:measurement(dsm_taxonomy_biomedical_be_t1994, dsm_taxonomy_kernel__biomedical_reading, base_extractiveness, 1994, 0.52).
narrative_ontology:measurement(dsm_taxonomy_biomedical_be_t2000, dsm_taxonomy_kernel__biomedical_reading, base_extractiveness, 2000, 0.56).
narrative_ontology:measurement(dsm_taxonomy_biomedical_be_t2013, dsm_taxonomy_kernel__biomedical_reading, base_extractiveness, 2013, 0.59).
narrative_ontology:measurement(dsm_taxonomy_biomedical_be_t2019, dsm_taxonomy_kernel__biomedical_reading, base_extractiveness, 2019, 0.61).
narrative_ontology:measurement(dsm_taxonomy_biomedical_be_t2024, dsm_taxonomy_kernel__biomedical_reading, base_extractiveness, 2024, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(dsm_taxonomy_biomedical_su_t1980, dsm_taxonomy_kernel__biomedical_reading, suppression_requirement, 1980, 0.55).
narrative_ontology:measurement(dsm_taxonomy_biomedical_su_t1987, dsm_taxonomy_kernel__biomedical_reading, suppression_requirement, 1987, 0.57).
narrative_ontology:measurement(dsm_taxonomy_biomedical_su_t1994, dsm_taxonomy_kernel__biomedical_reading, suppression_requirement, 1994, 0.58).
narrative_ontology:measurement(dsm_taxonomy_biomedical_su_t2000, dsm_taxonomy_kernel__biomedical_reading, suppression_requirement, 2000, 0.61).
narrative_ontology:measurement(dsm_taxonomy_biomedical_su_t2013, dsm_taxonomy_kernel__biomedical_reading, suppression_requirement, 2013, 0.66).
narrative_ontology:measurement(dsm_taxonomy_biomedical_su_t2019, dsm_taxonomy_kernel__biomedical_reading, suppression_requirement, 2019, 0.68).
narrative_ontology:measurement(dsm_taxonomy_biomedical_su_t2024, dsm_taxonomy_kernel__biomedical_reading, suppression_requirement, 2024, 0.7).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(dsm_taxonomy_kernel__biomedical_reading, information_standard).
narrative_ontology:affects_constraint(dsm_taxonomy_kernel__biomedical_reading, dsm_taxonomy_kernel__critical_psychiatry_reading).
narrative_ontology:affects_constraint(dsm_taxonomy_kernel__biomedical_reading, dsm_taxonomy_kernel__neurodiversity_reading).

% DUAL FORMULATION NOTE:
% Family member of dsm_taxonomy_kernel; the reading decomposition is recorded in commentary.kernel_context and in the kernel_reading_location omega.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

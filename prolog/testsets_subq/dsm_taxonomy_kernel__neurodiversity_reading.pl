% ============================================================================
% CONSTRAINT STORY: dsm_taxonomy_kernel__neurodiversity_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_dsm_taxonomy_kernel__neurodiversity_reading, []).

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
 *   constraint_id: dsm_taxonomy_kernel__neurodiversity_reading
 *   human_readable: DSM diagnostic taxonomy applied to neurodevelopmental variation
 *   domain: medical_epistemology/psychiatric_taxonomy/social_construction_of_illness
 *
 * SUMMARY:
 *   The DSM is the American Psychiatric Association's diagnostic manual and
 *   the de facto global standard for defining mental disorder. This reading
 *   treats its categories as descriptions of institutional expectation rather
 *   than of independent disease: the boundaries of disorder fall where
 *   behavior conflicts with what schools, workplaces, insurers, and courts
 *   require. The categories are not empty - they organize real experience and
 *   real service access - but the same structure that provides a shared
 *   vocabulary pathologizes variation (autistic, ADHD, dyslexic, and related
 *   profiles) that does not harm the person except through the demands made
 *   of them. The constraint's referent is the standing diagnostic
 *   arrangement, assessed from the neurodiversity reading's seat:
 *   pathologization is itself a harm and a denial of self-determination, and
 *   the institutions that benefit from conformity are identifiable.
 *
 * KEY AGENTS:
 *   - neurodivergent_individuals: primary target (powerless/constrained) - bear the label, the coercion, and the gatekept accommodation
 *   - neurodivergent_children: primary target (powerless/trapped) - enrolled in normalization programs before they can consent
 *   - dsm_authoring_committee: agenda setter and beneficiary (institutional/arbitrage) - writes the criteria and holds the authority to define disorder
 *   - clinical_practitioners: agenda setter (organized/constrained) - administer the criteria and depend on them for income and standing
 *   - compulsory_schooling_systems: beneficiary (institutional/mobile) - receive behavioral sorting and orderly classrooms
 *   - employers: beneficiary (organized/mobile) - receive conformity and shift adaptation onto the worker
 *   - carceral_systems: beneficiary (institutional/mobile) - receive compliance and incapacitation of those it cannot accommodate
 *   - behavioral_intervention_providers: beneficiary (organized/mobile) - bill for normalization programs
 *   - neurodiversity_advocacy_movement: excluded (organized/constrained) - has voice but no seat at the manual
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(dsm_taxonomy_kernel__neurodiversity_reading, 0.78).
domain_priors:suppression_score(dsm_taxonomy_kernel__neurodiversity_reading, 0.82).
domain_priors:theater_ratio(dsm_taxonomy_kernel__neurodiversity_reading, 0.5).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(dsm_taxonomy_kernel__neurodiversity_reading, extractiveness, 0.78).
narrative_ontology:constraint_metric(dsm_taxonomy_kernel__neurodiversity_reading, suppression_requirement, 0.82).
narrative_ontology:constraint_metric(dsm_taxonomy_kernel__neurodiversity_reading, theater_ratio, 0.5).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(dsm_taxonomy_kernel__neurodiversity_reading, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(dsm_taxonomy_kernel__neurodiversity_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(dsm_taxonomy_kernel__neurodiversity_reading, tangled_rope).
narrative_ontology:human_readable(dsm_taxonomy_kernel__neurodiversity_reading, "DSM diagnostic taxonomy applied to neurodevelopmental variation").
narrative_ontology:topic_domain(dsm_taxonomy_kernel__neurodiversity_reading, "medical_epistemology/psychiatric_taxonomy/social_construction_of_illness").

domain_priors:requires_active_enforcement(dsm_taxonomy_kernel__neurodiversity_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(dsm_taxonomy_kernel__neurodiversity_reading, 'de9ddf04-c663-4152-96f4-f4e690c4bc64').
narrative_ontology:cs_kernel_codification('de9ddf04-c663-4152-96f4-f4e690c4bc64', formalized).
narrative_ontology:cs_authority_grounding('de9ddf04-c663-4152-96f4-f4e690c4bc64', extraction).
narrative_ontology:cs_interpretation_layer_present('de9ddf04-c663-4152-96f4-f4e690c4bc64').
narrative_ontology:cs_reading_relation('de9ddf04-c663-4152-96f4-f4e690c4bc64', dsm_taxonomy_kernel__biomedical_reading, forecloses).
narrative_ontology:cs_reading_relation('de9ddf04-c663-4152-96f4-f4e690c4bc64', dsm_taxonomy_kernel__critical_psychiatry_reading, coexists_with).
narrative_ontology:cs_axiom('de9ddf04-c663-4152-96f4-f4e690c4bc64', foundational, neurocognitive_variation_is_not_intrinsically_pathological).
narrative_ontology:cs_axiom_status(neurocognitive_variation_is_not_intrinsically_pathological, holdable).
narrative_ontology:cs_axiom_grounding('de9ddf04-c663-4152-96f4-f4e690c4bc64', neurocognitive_variation_is_not_intrinsically_pathological, deontological).
narrative_ontology:cs_axiom('de9ddf04-c663-4152-96f4-f4e690c4bc64', foundational, dsm_category_boundaries_track_institutional_conformity_norms).
narrative_ontology:cs_axiom_status(dsm_category_boundaries_track_institutional_conformity_norms, holdable).
narrative_ontology:cs_axiom_grounding('de9ddf04-c663-4152-96f4-f4e690c4bc64', dsm_category_boundaries_track_institutional_conformity_norms, empirically_contingent).
narrative_ontology:cs_axiom('de9ddf04-c663-4152-96f4-f4e690c4bc64', secondary, accommodation_over_normalization).
narrative_ontology:cs_axiom_status(accommodation_over_normalization, holdable).
narrative_ontology:cs_axiom_grounding('de9ddf04-c663-4152-96f4-f4e690c4bc64', accommodation_over_normalization, deontological).
narrative_ontology:cs_reference_frame('de9ddf04-c663-4152-96f4-f4e690c4bc64', neurocognitive_variation_as_normative_baseline).
narrative_ontology:cs_drift_state('de9ddf04-c663-4152-96f4-f4e690c4bc64', contemporary_dsm5tr_nosology, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('de9ddf04-c663-4152-96f4-f4e690c4bc64', '').
narrative_ontology:cs_kernel_id(dsm_taxonomy_kernel__neurodiversity_reading, dsm_taxonomy_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(dsm_taxonomy_kernel__neurodiversity_reading, dsm_authoring_committee).
narrative_ontology:constraint_beneficiary(dsm_taxonomy_kernel__neurodiversity_reading, compulsory_schooling_systems).
narrative_ontology:constraint_beneficiary(dsm_taxonomy_kernel__neurodiversity_reading, employers).
narrative_ontology:constraint_beneficiary(dsm_taxonomy_kernel__neurodiversity_reading, carceral_systems).
narrative_ontology:constraint_beneficiary(dsm_taxonomy_kernel__neurodiversity_reading, behavioral_intervention_providers).
narrative_ontology:constraint_victim(dsm_taxonomy_kernel__neurodiversity_reading, neurodivergent_individuals).
narrative_ontology:constraint_victim(dsm_taxonomy_kernel__neurodiversity_reading, neurodivergent_children).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Live inside categories assigned to them by others. A diagnosis can unlock school services, insurance coverage, workplace accommodation, or disability benefits, and the same label can bring stigma, lowered expectations, guardianship risk, and pressure to suppress harmless traits. They can accept the label, seek a different one, or refuse diagnosis, but refusing usually closes the door to support. Many describe the criteria as describing them on their worst days rather than as they actually function.
narrative_ontology:constraint_stakeholder(dsm_taxonomy_kernel__neurodiversity_reading, neurodivergent_individuals, payer,
    powerless, biographical, constrained, national).

% Are evaluated, labeled, and often enrolled in behavioral programs before they can consent or object. Compliance targets - eye contact, quiet hands, reduced stimming - are set by adults and by the schools and clinics that serve them. They cannot leave the program, cannot contest the label, and cannot choose the goals. Adults who later leave such programs often describe the training as teaching them to mask rather than to cope.
narrative_ontology:constraint_stakeholder(dsm_taxonomy_kernel__neurodiversity_reading, neurodivergent_children, payer,
    powerless, biographical, trapped, local).

% Convenes the work groups that write and revise the diagnostic criteria, selects the field-trial designs, and decides which proposed categories enter or leave the manual. Its members are drawn from academic psychiatry, and its credibility rests on a scientific process that is largely expert consensus. It holds the authority to say what counts as disorder, and that authority supports the professional institutions that produce it. Revision is possible but slow, and the manual's revenue and prestige accrue to the publishing association.
narrative_ontology:constraint_stakeholder(dsm_taxonomy_kernel__neurodiversity_reading, dsm_authoring_committee, agenda_setter,
    institutional, generational, arbitrage, national).

% Apply the criteria in offices, hospitals, and schools. They translate a person's difficulties into a code, which determines treatment, payment, and legal standing. They are trained in the manual, depend on insurance recognition of the codes, and have discretion in how strictly they read the criteria. Some work to reduce the stigma of a diagnosis; others use it as a gate. Their own professional standing comes from the authority to diagnose.
narrative_ontology:constraint_stakeholder(dsm_taxonomy_kernel__neurodiversity_reading, clinical_practitioners, agenda_setter,
    organized, biographical, constrained, national).

% Receive the behavioral sorting the diagnostic codes provide: students who can be taught in regular classrooms versus those routed to special education, restraint, suspension, or exclusion. Schools are funded and evaluated on metrics that reward orderly classrooms, and a diagnosis can bring per-student funding while also justifying removal. They are not trapped by the system - they can change their practices - but the current arrangement gives them order and resources.
narrative_ontology:constraint_stakeholder(dsm_taxonomy_kernel__neurodiversity_reading, compulsory_schooling_systems, beneficiary,
    institutional, generational, mobile, national).

% Use the diagnostic vocabulary informally to sort candidates and employees: disclosure can bring accommodation or can bring demotion and avoidance. They gain from a workforce that conforms to expected communication and work styles, and the medical framing shifts the burden of change onto the worker. They face some legal obligations, which they manage case by case.
narrative_ontology:constraint_stakeholder(dsm_taxonomy_kernel__neurodiversity_reading, employers, beneficiary,
    organized, generational, mobile, national).

% Hold neurodivergent people at disproportionate rates. Communication differences, sensory needs, and noncompliance are read as defiance or danger, and the prison environment punishes stimming, difficulty with instructions, and meltdowns. Mental health units and forced medication are administered through the same diagnostic language. The system receives behavioral compliance and incapacitation of those it cannot accommodate.
narrative_ontology:constraint_stakeholder(dsm_taxonomy_kernel__neurodiversity_reading, carceral_systems, beneficiary,
    institutional, generational, mobile, national).

% Deliver and bill for intensive behavioral programs, often for many hours a week and often to young children. Their income depends on the diagnosis and on continued treatment goals aimed at reducing visible autistic behavior. They measure progress by external compliance and parent satisfaction. Some practitioners have moved toward assent-based and neurodiversity-affirming approaches, but the business model is built on the original framing.
narrative_ontology:constraint_stakeholder(dsm_taxonomy_kernel__neurodiversity_reading, behavioral_intervention_providers, beneficiary,
    organized, biographical, mobile, national).

% Argues that neurological variation is part of human diversity and that the harms attributed to autism, ADHD, and similar conditions are often produced by environments and expectations. Its members sit outside the committees that define the categories and outside the field trials that validate them. It can lobby, litigate, publish, and organize consumer pressure, but it cannot revise the criteria. It is not in the room where the manual is written.
narrative_ontology:constraint_stakeholder(dsm_taxonomy_kernel__neurodiversity_reading, neurodiversity_advocacy_movement, excluded,
    organized, generational, constrained, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(dsm_taxonomy_kernel__neurodiversity_reading, dsm_authoring_committee).
narrative_ontology:fixing_cost_class(dsm_taxonomy_kernel__neurodiversity_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Standardizes a shared vocabulary for mental states so that clinicians can communicate, researchers can assemble comparable samples, courts can adjudicate responsibility and competence, and support services can be allocated through a common code.
% TRANSFER_FUNCTION: Moves authority and resources across the diagnostic boundary: accommodation, insurance payment, educational placement, and legal standing flow toward the labeled person only through the code, while behavioral conformity and self-determination flow away from them toward the institutions that define normal functioning; professional authority and intervention revenue flow to the diagnosing apparatus.
% ABSENT_VOICES: Neurodivergent people themselves - especially non-speaking, intellectually disabled, and institutionalized people - are largely absent from the committees and field trials that write the criteria. They would contest the boundary between disorder and variation and would object to coercive normalization framed as treatment. Children in behavioral programs have no seat at all. The neurodiversity movement is present as an outside critic but not as a participant in revision.
% DISAPPEARANCE_RATIONALE: If the manual and its diagnostic authority vanished overnight, insurance payment, school placement, medication prescribing, disability services, research recruitment, and courtroom competence determinations would all have to reorganize around other descriptions. The institutions that currently receive conformity would lose their sorting instrument, and neurodivergent people would lose the stigmatizing label and the gate to accommodation at the same time.
% FOUNDING_PROBLEM: Mid-century psychiatry needed a common descriptive nomenclature: competing psychoanalytic and biological systems made communication, research, and treatment allocation impossible.
% FOUNDING_PROBLEM_CORROBORATION: The APA attests that the nomenclature problem is still live. Independent historians of psychiatry corroborate that the third edition was a reliability-driven reconstruction rather than a discovery process, and the 1973 removal of homosexuality - driven by external evidence and activism rather than new biological findings - is a documented case of a category boundary moving with social norms. Cross-cultural research on cultural concepts of distress corroborates that boundaries track context. Neurodiversity scholars and disability researchers outside the benefiting institutions contest the pathology of neurodevelopmental variation; no corroboration for that pathology comes from outside the institutions that administer it.
narrative_ontology:disappearance_verdict(dsm_taxonomy_kernel__neurodiversity_reading, world_rearranges).
narrative_ontology:founding_problem_status(dsm_taxonomy_kernel__neurodiversity_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(dsm_taxonomy_kernel__neurodiversity_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(dsm_taxonomy_kernel__neurodiversity_reading, 'none', 1).
narrative_ontology:epsilon_provenance(dsm_taxonomy_kernel__neurodiversity_reading, 0.78, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(dsm_taxonomy_kernel__neurodiversity_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(dsm_taxonomy_kernel__neurodiversity_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(dsm_taxonomy_kernel__neurodiversity_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is set high (0.78) because the cost is carried by the labeled person - stigma, coerced normalization, gatekept accommodation - while the benefit of the categorization flows to institutions that need conformity. Suppression is higher (0.82) because noncompliance is met with forced intervention, restraint, school exclusion, and custody. Theater is set at 0.50: the manual presents itself as an empirical classification, but its field trials have produced modest reliability and its categories are revised largely through committee consensus and external pressure, with the 1973 removal of homosexuality the clearest documented case. Accessibility collapse (0.60) reflects that alternatives - peer support, social-model services, community care - exist but are hard to reach without a code. Resistance (0.60) reflects active contestation by neurodiversity and survivor movements. The temporal series runs on one shared grid across 1952-2026 (0-74): extractiveness rises with the manual's formalization and expansion, suppression rises with the growth of institutional screening and intervention, and theater rises as the scientific presentation outpaces the evidentiary base.
 *
 * PERSPECTIVAL GAP:
 *   From the committee's seat the manual is a hard-won scientific instrument that standardizes communication and makes treatment research possible, and the categories are revised as evidence improves. From the labeled person's seat the same criteria are a description written by outsiders that determines access to help and exposure to coercion, and the disorder language locates the problem in them rather than in the environment. From the schools', employers', and custodial seat the code is a useful sorting device that shifts responsibility for adaptation onto the individual. The engine computes these seat differences from the declared structure; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Neurodivergent individuals and children are the declared victims: they bear the label, the coercion, and the denied accommodation, with children having the least exit. The authoring committee, schools, employers, carceral systems, and intervention providers are declared beneficiaries: each collects something from the arrangement - authority, order, compliant workers or students, custody, revenue - without bearing its costs. Clinical practitioners sit between: they administer the criteria and depend on them for income and standing while also absorbing patients' distress. The advocacy movement is excluded: it has organized voice but no seat at the table. The derivation should place victims near the target end and beneficiaries near the beneficiary end; no override is authored because the declarations already carry the structure.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question this reading presses is whether the manual is a genuine coordination instrument with extractive byproducts (tangled rope), a pure extraction dressed in scientific language (snare), or an arrangement whose original mandate has atrophied into ritual maintenance (piton). The evidence supports the first: there is a real coordination function - shared description, research comparability, service access - and asymmetric extraction runs through the same structure. It is not a piton, because concentrated beneficiaries do profit and are not merely maintaining a hollow form; nor is it a pure snare, because the descriptive function is not only cover. Whether individual seats experience it as snare is exactly the divergence the engine is designed to measure.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the structural disagreement between the neurodiversity reading and its sibling readings located?',
    'Read each sibling constraint''s authored structure against this one: the biomedical reading predicts biomarker and treatment-response convergence; the critical psychiatry reading predicts prescribing volume and industry funding to track category change; the neurodiversity reading predicts accommodation outcomes to improve when norm expectations change rather than when symptoms change.',
    'If the disagreement is empirical, one reading could be vindicated and the others'' extractiveness revised; if it is normative - what counts as disorder - the readings remain distinct constraints over one referent, each with a stable epsilon.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Kernel-level: where the three readings of the DSM diverge.').

omega_variable(
    coordination_extraction_separability,
    'Can the manual''s descriptive and communicative function be separated from its pathologizing and norm-enforcing function?',
    'Compare settings that use non-diagnostic support models (peer-run, social-model, direct-payment services): if service access and clinical communication hold without disorder categories, the functions are separable; if not, part of the measured extractiveness is the price of coordination.',
    'If separable, the norm-enforcing component is pure extraction riding on a real coordination function and the constraint moves toward snare for the labeled seats; if inseparable, the tangled rope claim is strengthened.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(coordination_extraction_separability, conceptual, 'Whether description can survive without pathologization.').

omega_variable(
    variation_scope_boundary,
    'Where does natural variation end? The reading fits neurodevelopmental profiles well; it is contested whether psychosis, bipolar disorder, or dementia are norm-conflicts or genuine functional failures.',
    'Within-category analysis: compare the impairment profile independent of environmental demand for each category; categories whose harm persists in accommodating environments fall outside the reading''s scope.',
    'A narrower scope reduces the victim set and the authored extractiveness; a wider scope raises both.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(variation_scope_boundary, empirical, 'The scope of the variation claim across DSM categories.').

omega_variable(
    net_welfare_of_diagnosis,
    'Does a diagnosis on net help or harm the labeled person?',
    'Longitudinal comparison of diagnosed and undiagnosed people with equal access to support, plus studies of accommodation access with and without a code.',
    'If diagnosis is net protective, the extractiveness attributed to pathologization falls; if net harmful, it rises and the accommodation-gateway argument weakens.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(net_welfare_of_diagnosis, empirical, 'Net effect of labeling on the labeled.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(dsm_taxonomy_kernel__neurodiversity_reading, 0, 74).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(dsm__tr_t0, dsm_taxonomy_kernel__neurodiversity_reading, theater_ratio, 0, 0.25).
narrative_ontology:measurement(dsm__tr_t21, dsm_taxonomy_kernel__neurodiversity_reading, theater_ratio, 21, 0.28).
narrative_ontology:measurement(dsm__tr_t28, dsm_taxonomy_kernel__neurodiversity_reading, theater_ratio, 28, 0.42).
narrative_ontology:measurement(dsm__tr_t42, dsm_taxonomy_kernel__neurodiversity_reading, theater_ratio, 42, 0.45).
narrative_ontology:measurement(dsm__tr_t61, dsm_taxonomy_kernel__neurodiversity_reading, theater_ratio, 61, 0.48).
narrative_ontology:measurement(dsm__tr_t74, dsm_taxonomy_kernel__neurodiversity_reading, theater_ratio, 74, 0.5).

% Extraction over time
narrative_ontology:measurement(dsm__be_t0, dsm_taxonomy_kernel__neurodiversity_reading, base_extractiveness, 0, 0.55).
narrative_ontology:measurement(dsm__be_t21, dsm_taxonomy_kernel__neurodiversity_reading, base_extractiveness, 21, 0.6).
narrative_ontology:measurement(dsm__be_t28, dsm_taxonomy_kernel__neurodiversity_reading, base_extractiveness, 28, 0.68).
narrative_ontology:measurement(dsm__be_t42, dsm_taxonomy_kernel__neurodiversity_reading, base_extractiveness, 42, 0.72).
narrative_ontology:measurement(dsm__be_t61, dsm_taxonomy_kernel__neurodiversity_reading, base_extractiveness, 61, 0.76).
narrative_ontology:measurement(dsm__be_t74, dsm_taxonomy_kernel__neurodiversity_reading, base_extractiveness, 74, 0.78).

% Suppression requirement over time
narrative_ontology:measurement(dsm__su_t0, dsm_taxonomy_kernel__neurodiversity_reading, suppression_requirement, 0, 0.5).
narrative_ontology:measurement(dsm__su_t21, dsm_taxonomy_kernel__neurodiversity_reading, suppression_requirement, 21, 0.55).
narrative_ontology:measurement(dsm__su_t28, dsm_taxonomy_kernel__neurodiversity_reading, suppression_requirement, 28, 0.65).
narrative_ontology:measurement(dsm__su_t42, dsm_taxonomy_kernel__neurodiversity_reading, suppression_requirement, 42, 0.72).
narrative_ontology:measurement(dsm__su_t61, dsm_taxonomy_kernel__neurodiversity_reading, suppression_requirement, 61, 0.78).
narrative_ontology:measurement(dsm__su_t74, dsm_taxonomy_kernel__neurodiversity_reading, suppression_requirement, 74, 0.82).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(dsm_taxonomy_kernel__neurodiversity_reading, identity_coordination).
narrative_ontology:affects_constraint(dsm_taxonomy_kernel__neurodiversity_reading, dsm_taxonomy_kernel__biomedical_reading).
narrative_ontology:affects_constraint(dsm_taxonomy_kernel__neurodiversity_reading, dsm_taxonomy_kernel__critical_psychiatry_reading).

% DUAL FORMULATION NOTE:
% The DSM taxonomy kernel decomposes into three readings over one referent - biomedical (disease entity), critical psychiatry (treatment-market construction), and neurodiversity (norm enforcement) - authored as separate constraints because they assign structurally different extractiveness, beneficiary sets, and victim sets to the same arrangement. This story is the neurodiversity reading; its extractiveness is high because pathologization is itself counted as harm and because institutional beneficiaries of conformity are identifiable.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

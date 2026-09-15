% ============================================================================
% CONSTRAINT STORY: dignified_death__autonomy_primary__mpvic_d1
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_dignified_death__autonomy_primary__mpvic_d1, []).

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
    constraint_indexing:constraint_classification/3,
    narrative_ontology:constraint_stakeholder/7,
    narrative_ontology:disappearance_verdict/2,
    narrative_ontology:founding_problem_status/2,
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
    narrative_ontology:cs_created_at/2,
    narrative_ontology:epsilon_provenance/5,
    narrative_ontology:human_readable/2,
    narrative_ontology:topic_domain/2.

/* ==========================================================================
   1. NARRATIVE CONTEXT
   ========================================================================== */

/**
 * CONSTRAINT IDENTIFICATION
 *   constraint_id: dignified_death__autonomy_primary__mpvic_d1
 *   human_readable: Autonomy-Primary Dignified Death Framework
 *   domain: bioethics/medical_law
 *
 * SUMMARY:
 *   This constraint story represents the autonomy-primary reading of the
 *   dignified death kernel, where dignity is grounded in self-determination
 *   and the suffering individual holds final authority over the timing and
 *   method of death. The framework coordinates access to medical aid-in-dying
 *   through eligibility criteria and procedural safeguards, but
 *   simultaneously extracts from those denied exit (who suffer against their
 *   will) and conscientious clinicians (who face compelled participation or
 *   professional sanctions). The claim/metric independence is maintained: the
 *   claimed type is tangled_rope (structurally accurate due to entanglement
 *   of autonomy norm with medical gatekeeping), while the metrics describe
 *   observed operation with moderate extractiveness and suppression.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(dignified_death__autonomy_primary__mpvic_d1, 0.52).
domain_priors:suppression_score(dignified_death__autonomy_primary__mpvic_d1, 0.68).
domain_priors:theater_ratio(dignified_death__autonomy_primary__mpvic_d1, 0.28).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__mpvic_d1, extractiveness, 0.52).
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__mpvic_d1, suppression_requirement, 0.68).
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__mpvic_d1, theater_ratio, 0.28).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__mpvic_d1, accessibility_collapse, 0.72).
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__mpvic_d1, resistance, 0.61).

% --- Constraint claim ---
narrative_ontology:constraint_claim(dignified_death__autonomy_primary__mpvic_d1, tangled_rope).
narrative_ontology:human_readable(dignified_death__autonomy_primary__mpvic_d1, "Autonomy-Primary Dignified Death Framework").
narrative_ontology:topic_domain(dignified_death__autonomy_primary__mpvic_d1, "bioethics/medical_law").

domain_priors:requires_active_enforcement(dignified_death__autonomy_primary__mpvic_d1).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(dignified_death__autonomy_primary__mpvic_d1, '470d47f8-c046-418f-a932-97dd2b6bc0d9').
narrative_ontology:cs_kernel_codification('470d47f8-c046-418f-a932-97dd2b6bc0d9', formalized).
narrative_ontology:cs_authority_grounding('470d47f8-c046-418f-a932-97dd2b6bc0d9', extraction).
narrative_ontology:cs_interpretation_layer_present('470d47f8-c046-418f-a932-97dd2b6bc0d9').
narrative_ontology:cs_reading_relation('470d47f8-c046-418f-a932-97dd2b6bc0d9', dignified_death__sanctity_primary__mpvic_d1, forecloses).
narrative_ontology:cs_reading_relation('470d47f8-c046-418f-a932-97dd2b6bc0d9', dignified_death__relational_autonomy__mpvic_d1, influences).
narrative_ontology:cs_axiom('470d47f8-c046-418f-a932-97dd2b6bc0d9', foundational, suffering_individual_final_authority_over_death).
narrative_ontology:cs_axiom_status(suffering_individual_final_authority_over_death, holdable).
narrative_ontology:cs_axiom_grounding('470d47f8-c046-418f-a932-97dd2b6bc0d9', suffering_individual_final_authority_over_death, deontological).
narrative_ontology:cs_axiom('470d47f8-c046-418f-a932-97dd2b6bc0d9', secondary, eligibility_criteria_as_necessary_safeguard).
narrative_ontology:cs_axiom_status(eligibility_criteria_as_necessary_safeguard, holdable).
narrative_ontology:cs_axiom_grounding('470d47f8-c046-418f-a932-97dd2b6bc0d9', eligibility_criteria_as_necessary_safeguard, instrumental).
narrative_ontology:cs_created_at('470d47f8-c046-418f-a932-97dd2b6bc0d9', '').
narrative_ontology:cs_kernel_id(dignified_death__autonomy_primary__mpvic_d1, dignified_death).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(dignified_death__autonomy_primary__mpvic_d1, autonomous_patient).
narrative_ontology:constraint_victim(dignified_death__autonomy_primary__mpvic_d1, denied_exit_patient).
narrative_ontology:constraint_victim(dignified_death__autonomy_primary__mpvic_d1, conscientious_clinician).
narrative_ontology:constraint_vindicates(dignified_death__autonomy_primary__mpvic_d1, patient_autonomy_in_medical_decision_making).
narrative_ontology:constraint_vindicates(dignified_death__autonomy_primary__mpvic_d1, self_ownership_principle).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Exercises final authority over timing and method of death when suffering becomes intolerable; accesses medical aid-in-dying where legally permitted; bears psychological burden of decision but gains relief from prolonged suffering.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__mpvic_d1, autonomous_patient, beneficiary,
    moderate, biographical, mobile, national).

% Endures prolonged suffering against their will due to legal or institutional barriers to assisted death; experiences psychological distress and loss of bodily autonomy; cannot exit the constraint through legal means within jurisdiction.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__mpvic_d1, denied_exit_patient, payer,
    powerless, biographical, trapped, national).

% Compelled to participate in assisted dying procedures against moral or religious convictions, or faces professional sanctions for refusal; carries emotional burden and risk of career disruption; exit options limited by field-specific training and licensing.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__mpvic_d1, conscientious_clinician, payer,
    organized, biographical, constrained, national).

% Administers eligibility criteria and procedural safeguards for assisted death; enforces state prohibition where applicable; balances legal compliance with ethical guidance and resource allocation.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__mpvic_d1, medical_institution, agenda_setter,
    institutional, generational, arbitrage, national).

% Promotes relational or sanctity-based frameworks that would distribute decision authority or prohibit assisted death entirely; structurally excluded from agenda-setting in autonomy-primary jurisdictions but active in public discourse and lobbying.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__mpvic_d1, advocacy_group, excluded,
    organized, generational, mobile, national).

% Analyzes the moral and legal implications of assisted death frameworks from outside direct involvement; provides commentary on patient autonomy, clinician conscience, and societal values without bearing costs or receiving benefits.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__mpvic_d1, ethics_observer, observer,
    analytical, generational, analytical, national).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Establishes a legally sanctioned pathway for individuals to end their lives with medical assistance when suffering is deemed unbearable and irreversible, reducing clandestine or violent suicide attempts.
% TRANSFER_FUNCTION: Moves authority over life-termination decisions from medical professionals and state entities to the suffering individual, conditional on meeting eligibility criteria and procedural safeguards.
% ABSENT_VOICES: Those who believe dignity arises from relational context or life's intrinsic value would object if present; they are active in public discourse but excluded from formal decision-making in autonomy-primary jurisdictions.
% DISAPPEARANCE_RATIONALE: If the autonomy-primary framework vanished overnight, suffering individuals would lose legal access to assisted dying, potentially increasing clandestine attempts or prolonged suffering; conscientious clinicians would regain freedom from compelled participation; medical institutions would revert to traditional end-of-life protocols; advocacy groups promoting relational or sanctity views would gain influence in shaping policy.
% FOUNDING_PROBLEM: Early medical ethics and law lacked consistent frameworks for respecting patient self-determination in end-of-life decisions, leading to prolonged suffering, clinician paternalism, and inconsistent legal responses to assisted suicide.
% FOUNDING_PROBLEM_CORROBORATION: Medical associations outside the autonomy-primary beneficiary set (e.g., groups advocating relational autonomy or sanctity of life) attest the founding problem remains live, citing ongoing debates over end-of-life ethics and inconsistent international legislation; palliative care organizations and disability rights advocates corroborate that suffering and autonomy conflicts persist despite legal reforms in some jurisdictions.
narrative_ontology:disappearance_verdict(dignified_death__autonomy_primary__mpvic_d1, world_rearranges).
narrative_ontology:founding_problem_status(dignified_death__autonomy_primary__mpvic_d1, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(dignified_death__autonomy_primary__mpvic_d1, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(dignified_death__autonomy_primary__mpvic_d1, 'none', 1).
narrative_ontology:epsilon_provenance(dignified_death__autonomy_primary__mpvic_d1, 0.52, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(dignified_death__autonomy_primary__mpvic_d1_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(dignified_death__autonomy_primary__mpvic_d1, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(dignified_death__autonomy_primary__mpvic_d1_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.52) reflects the burden on denied exit patients and conscientious clinicians, balanced against the benefit to autonomous patients. Suppression (0.68) arises from legal barriers and professional mandates that limit exit options. Theater ratio (0.28) indicates that while procedural safeguards and eligibility assessments serve a real coordination function, a notable share of institutional effort maintains the boundary between permitted and prohibited assisted death. Measurements show a gradual increase over the interval, reflecting tightening eligibility criteria in some jurisdictions and growing conscientious objection rates among clinicians.
 *
 * PERSPECTIVAL GAP:
 *   From the autonomous patient's position, the framework enables self-determination and relief from suffering; from the denied exit patient's position, it enforces unwanted prolongation of life; from the conscientious clinician's position, it creates a conflict between professional duty and moral conscience. These divergent experiences drive the engine's per-seat classification divergence, which the authoring does not predetermine.
 *
 * DIRECTIONALITY LOGIC:
 *   The autonomous patient is the beneficiary (receives relief from suffering, exercises final authority — d near beneficiary end). The denied exit patient is trapped and bears the cost of prolonged suffering (d near target end). The conscientious clinician is constrained by professional obligations and licensing, bearing moral injury or career risk (d elevated but not full target due to limited exit options). The medical institution acts as agenda-setter, administering the constraint and benefiting from regulatory authority without direct financial gain.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint exhibits mandatrophy where the autonomy norm has become entangled with medical gatekeeping that persists beyond its original purpose of preventing abuse. While intended to coordinate access to assisted dying, the eligibility criteria and procedural safeguards now function as a barrier for many suffering individuals, creating a tangled rope where coordination and extraction are inseparable without active enforcement of the gatekeeping function.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    autonomy_vs_relational_balance,
    'What is the structurally optimal balance between individual autonomy and relational context in end-of-life decision-making, and does the autonomy-primary framework overcorrect toward individualism?',
    'Cross-cultural longitudinal studies comparing patient outcomes, clinician satisfaction, and societal cohesion in jurisdictions with autonomy-primary, relational-autonomy, and sanctity-primary frameworks.',
    'If evidence shows relational-autonomy frameworks yield better holistic outcomes without increasing suffering, the autonomy-primary reading may be seen as an overcorrection that increases extraction from denied exit patients and strains clinician-patient relationships.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(autonomy_vs_relational_balance, empirical, 'Whether the autonomy-primary framework achieves optimal balance in end-of-life ethics.').

omega_variable(
    clinician_conscience_extraction,
    'To what extent does compelling clinician participation in assisted dying constitute extractive burden rather than reasonable professional expectation, and are conscience protections sufficient?',
    'Comparative analysis of moral injury rates, career attrition, and job satisfaction among clinicians in jurisdictions with varying conscience protection laws, coupled with normative analysis of professional integrity in medical ethics.',
    'If compelled participation is found to cause systematic moral injury and career loss disproportionate to any coordination benefit, the conscientious clinician seat would be reclassified as a clearer target of extraction, increasing the constraint''s asymmetric burden.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(clinician_conscience_extraction, empirical, 'Whether clinician conscience burdens constitute extractive overhead in the autonomy-primary framework.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(dignified_death__autonomy_primary__mpvic_d1, 0, 20).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(dign_tr_t0, dignified_death__autonomy_primary__mpvic_d1, theater_ratio, 0, 0.2).
narrative_ontology:measurement(dign_tr_t5, dignified_death__autonomy_primary__mpvic_d1, theater_ratio, 5, 0.22).
narrative_ontology:measurement(dign_tr_t10, dignified_death__autonomy_primary__mpvic_d1, theater_ratio, 10, 0.24).
narrative_ontology:measurement(dign_tr_t15, dignified_death__autonomy_primary__mpvic_d1, theater_ratio, 15, 0.26).
narrative_ontology:measurement(dign_tr_t20, dignified_death__autonomy_primary__mpvic_d1, theater_ratio, 20, 0.28).

% Extraction over time
narrative_ontology:measurement(dign_be_t0, dignified_death__autonomy_primary__mpvic_d1, base_extractiveness, 0, 0.38).
narrative_ontology:measurement(dign_be_t5, dignified_death__autonomy_primary__mpvic_d1, base_extractiveness, 5, 0.42).
narrative_ontology:measurement(dign_be_t10, dignified_death__autonomy_primary__mpvic_d1, base_extractiveness, 10, 0.47).
narrative_ontology:measurement(dign_be_t15, dignified_death__autonomy_primary__mpvic_d1, base_extractiveness, 15, 0.5).
narrative_ontology:measurement(dign_be_t20, dignified_death__autonomy_primary__mpvic_d1, base_extractiveness, 20, 0.52).

% Suppression requirement over time
narrative_ontology:measurement(dign_su_t0, dignified_death__autonomy_primary__mpvic_d1, suppression_requirement, 0, 0.5).
narrative_ontology:measurement(dign_su_t5, dignified_death__autonomy_primary__mpvic_d1, suppression_requirement, 5, 0.54).
narrative_ontology:measurement(dign_su_t10, dignified_death__autonomy_primary__mpvic_d1, suppression_requirement, 10, 0.59).
narrative_ontology:measurement(dign_su_t15, dignified_death__autonomy_primary__mpvic_d1, suppression_requirement, 15, 0.63).
narrative_ontology:measurement(dign_su_t20, dignified_death__autonomy_primary__mpvic_d1, suppression_requirement, 20, 0.68).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

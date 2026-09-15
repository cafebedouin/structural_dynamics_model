% ============================================================================
% CONSTRAINT STORY: dignified_death__autonomy_primary__mpvic_d3
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_dignified_death__autonomy_primary__mpvic_d3, []).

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
 *   constraint_id: dignified_death__autonomy_primary__mpvic_d3
 *   human_readable: Self-Determination as Primary Ground for Dignified Death
 *   domain: bioethics/medical_law/political_philosophy
 *
 * SUMMARY:
 *   This constraint story represents the 'autonomy_primary' reading of the
 *   dignified_death kernel, where dignity is grounded in self-determination
 *   and the suffering individual holds final authority over timing and method
 *   of death. The constraint operates as a tangled rope: it coordinates a
 *   sanctioned pathway for assisted dying (benefiting the autonomous agent
 *   when access is granted) while simultaneously extracting through the
 *   denial of exit to those prohibited from accessing assisted dying,
 *   imposing costs on patients forced to suffer against their will and
 *   clinicians compelled to participate or refer against conscience. The
 *   beneficiary is the autonomous agent; victims are denied_exit_patient and
 *   conscientious_clinician. The state_medical_board acts as agenda_setter,
 *   administering eligibility and enforcement. Disability advocacy groups are
 *   excluded from core deliberations despite their stake in safeguards.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(dignified_death__autonomy_primary__mpvic_d3, 0.52).
domain_priors:suppression_score(dignified_death__autonomy_primary__mpvic_d3, 0.68).
domain_priors:theater_ratio(dignified_death__autonomy_primary__mpvic_d3, 0.25).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__mpvic_d3, extractiveness, 0.52).
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__mpvic_d3, suppression_requirement, 0.68).
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__mpvic_d3, theater_ratio, 0.25).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__mpvic_d3, accessibility_collapse, 0.4).
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__mpvic_d3, resistance, 0.72).

% --- Constraint claim ---
narrative_ontology:constraint_claim(dignified_death__autonomy_primary__mpvic_d3, tangled_rope).
narrative_ontology:human_readable(dignified_death__autonomy_primary__mpvic_d3, "Self-Determination as Primary Ground for Dignified Death").
narrative_ontology:topic_domain(dignified_death__autonomy_primary__mpvic_d3, "bioethics/medical_law/political_philosophy").

domain_priors:requires_active_enforcement(dignified_death__autonomy_primary__mpvic_d3).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(dignified_death__autonomy_primary__mpvic_d3, '45db05c8-96c0-4e0d-bba9-e2e633bd1d28').
narrative_ontology:cs_kernel_codification('45db05c8-96c0-4e0d-bba9-e2e633bd1d28', formalized).
narrative_ontology:cs_authority_grounding('45db05c8-96c0-4e0d-bba9-e2e633bd1d28', extraction).
narrative_ontology:cs_interpretation_layer_present('45db05c8-96c0-4e0d-bba9-e2e633bd1d28').
narrative_ontology:cs_reading_relation('45db05c8-96c0-4e0d-bba9-e2e633bd1d28', dignified_death__sanctity_primary__mpvic_d3, forecloses).
narrative_ontology:cs_reading_relation('45db05c8-96c0-4e0d-bba9-e2e633bd1d28', dignified_death__relational_autonomy__mpvic_d3, influences).
narrative_ontology:cs_axiom('45db05c8-96c0-4e0d-bba9-e2e633bd1d28', foundational, suffering_individual_final_authority).
narrative_ontology:cs_axiom_status(suffering_individual_final_authority, holdable).
narrative_ontology:cs_axiom_grounding('45db05c8-96c0-4e0d-bba9-e2e633bd1d28', suffering_individual_final_authority, deontological).
narrative_ontology:cs_axiom('45db05c8-96c0-4e0d-bba9-e2e633bd1d28', foundational, self_determination_defines_dignity).
narrative_ontology:cs_axiom_status(self_determination_defines_dignity, holdable).
narrative_ontology:cs_axiom_grounding('45db05c8-96c0-4e0d-bba9-e2e633bd1d28', self_determination_defines_dignity, deontological).
narrative_ontology:cs_reference_frame('45db05c8-96c0-4e0d-bba9-e2e633bd1d28', medical_paternalism_framework).
narrative_ontology:cs_drift_state('45db05c8-96c0-4e0d-bba9-e2e633bd1d28', contemporary_bioethics_era, gap(authority_erosion, substantial, false)).
narrative_ontology:cs_created_at('45db05c8-96c0-4e0d-bba9-e2e633bd1d28', '').
narrative_ontology:cs_kernel_id(dignified_death__autonomy_primary__mpvic_d3, dignified_death).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(dignified_death__autonomy_primary__mpvic_d3, autonomous_agent).
narrative_ontology:constraint_victim(dignified_death__autonomy_primary__mpvic_d3, denied_exit_patient).
narrative_ontology:constraint_victim(dignified_death__autonomy_primary__mpvic_d3, conscientious_clinician).
narrative_ontology:constraint_vindicates(dignified_death__autonomy_primary__mpvic_d3, patient_sovereignty_principle).
narrative_ontology:constraint_vindicates(dignified_death__autonomy_primary__mpvic_d3, bodily_integrity_norm).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The suffering individual who seeks control over timing and method of death. Benefits from the norm's affirmation of self-determination but bears costs when state or medical gatekeeping blocks access to assisted dying, leading to prolonged suffering against their will. Their identity is fused with the autonomy framework, making exit unthinkable as it would invalidate their core understanding of dignity.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__mpvic_d3, autonomous_agent, beneficiary,
    powerless, biographical, identity_locked, national).

% Patients whose requests for assisted dying are denied by legal or institutional barriers. They bear the cost of prolonged suffering and loss of control over their death, receiving no benefit from the constraint's operation. Their suffering is the direct extraction generated by the prohibition on self-determined death.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__mpvic_d3, denied_exit_patient, payer,
    powerless, biographical, trapped, national).

% Clinicians who object to participating in assisted dying on moral or religious grounds. They bear costs through professional marginalization, forced referral burdens, or exit from the profession. They receive no benefit from the constraint's operation; their compliance is enforced via licensing requirements and institutional policies that penalize refusal to participate or refer.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__mpvic_d3, conscientious_clinician, payer,
    organized, generational, constrained, national).

% Sets and enforces eligibility criteria, procedural safeguards, and reporting requirements for assisted dying where permitted. Administers the constraint's operation, ensuring compliance with legal frameworks. Benefits indirectly through institutional stability and authority reinforcement but does not capture the primary extraction, which flows to the autonomous agent when access is granted.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__mpvic_d3, state_medical_board, agenda_setter,
    institutional, generational, arbitrage, national).

% Organizations concerned that assisted dying laws may exert pressure on disabled individuals to end their lives. They are not direct parties to the patient-clinician-state triad but seek to influence eligibility criteria and safeguards. Their exclusion from core decision-making reflects power imbalances in bioethics governance.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__mpvic_d3, disability_advocacy_groups, excluded,
    organized, biographical, mobile, national).

% Scholars and commentators who analyze the ethical, legal, and social dimensions of assisted dying without direct involvement in its practice or prohibition. They provide analytical distance but do not bear costs or collect benefits from the constraint's operation.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__mpvic_d3, bioethics_observer, observer,
    analytical, civilizational, analytical, global).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Establishes a legally and medically sanctioned pathway for individuals to exercise control over the timing and manner of their death, reducing chaotic or traumatic end-of-life scenarios through standardized procedures and safeguards.
% TRANSFER_FUNCTION: Moves decision-making authority from medical institutions and state regulators to the suffering individual regarding the timing and method of death, while imposing procedural and eligibility burdens on clinicians and the state to facilitate this transfer.
% ABSENT_VOICES: Disability advocacy groups and religious institutions that oppose assisted dying on grounds of slippery slope or sanctity of life are present in public discourse but structurally excluded from core eligibility-setting bodies where medical and legal criteria are finalized.
% DISAPPEARANCE_RATIONALE: If the constraint vanished overnight, in jurisdictions where assisted dying is prohibited, suffering individuals would regain de facto control over their death through informal or underground means, clinicians would face reduced pressure to participate or refer, and state medical boards would lose authority over end-of-life protocols, leading to a fragmentation of practice and increased reliance on palliative sedation or unilateral patient action.
% FOUNDING_PROBLEM: Early medicalization of death removed control from patients, imposing prolonged, technologically sustained dying against their wishes, with no legal or ethical framework to honor requests for hastened death in the face of intractable suffering.
% FOUNDING_PROBLEM_CORROBORATION: Disability rights scholars and palliative care advocates outside the primary beneficiary set attest that the founding problem of uncontrolled medicalized dying persists in contexts without access to assisted dying, citing cases of prolonged ICU stays and treatment-refractory suffering.
narrative_ontology:disappearance_verdict(dignified_death__autonomy_primary__mpvic_d3, world_rearranges).
narrative_ontology:founding_problem_status(dignified_death__autonomy_primary__mpvic_d3, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(dignified_death__autonomy_primary__mpvic_d3, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(dignified_death__autonomy_primary__mpvic_d3, 'none', 1).
narrative_ontology:epsilon_provenance(dignified_death__autonomy_primary__mpvic_d3, 0.52, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(dignified_death__autonomy_primary__mpvic_d3_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(dignified_death__autonomy_primary__mpvic_d3, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(dignified_death__autonomy_primary__mpvic_d3_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate-high (0.52) because the constraint delivers meaningful coordination for those who access assisted dying but imposes significant costs on those denied exit. Suppression is higher (0.68) due to active legal and institutional barriers blocking access in many jurisdictions, combined with professional coercion on clinicians. Theater ratio is low (0.25) because the coordination function (standardized assisted dying pathways) is genuine where implemented, not mostly performative. Accessibility collapse is moderate (0.40) as alternatives like palliative sedation or voluntary stopping of eating and drinking persist but are often inadequate for those seeking control over timing and method of death. Resistance is high (0.72) due to strong opposition from disability rights groups, religious institutions, and clinicians who view assisted dying as inherently harmful or slippery-slope prone.
 *
 * PERSPECTIVAL GAP:
 *   From the autonomous agent's seat, the constraint appears as a coordination mechanism that affirms their sovereignty — when functional, it enables self-determined death. From the denied_exit_patient's seat, it is pure extraction: the state enforces a prohibition that extends their suffering against their will. From the conscientious_clinician's seat, it is a coercive imposition that forces complicity or professional exile. These divergent experiences arise from the constraint's structural asymmetry: it coordinates access for some while denying it to others, with enforcement falling on gatekeepers.
 *
 * DIRECTIONALITY LOGIC:
 *   The autonomous agent is structurally a beneficiary when access is granted (d near 0.0) but becomes identity_locked when denied exit, as their self-concept is fused with the autonomy framework — exit would mean accepting a death not of their choosing, which they experience as a violation of dignity. The denied_exit_patient is a full target (d near 1.0), bearing extraction through prolonged suffering with no recourse. The conscientious_clinician is a payer with constrained exit (d ~0.75), as leaving the profession carries high biographical and generational costs. The state_medical_board, as agenda_setter, derives low d from its administrative role and arbitrage exit, though extraction is dampened by its lack of direct benefit capture.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint suffers from mandatrophy in its prohibitive form: the original justification — preventing coerced or irrational death — has been largely addressed through rigorous eligibility criteria and safeguards in permissive jurisdictions, yet the prohibition persists where assisted dying remains illegal, sustained not by active coordination but by inertia, moral panic, and institutional theatricality. This perpetuates extraction without meaningful coordination benefit, pushing the constraint toward piton characteristics in prohibitive regimes. However, in jurisdictions where assisted dying is legal and functional, the constraint retains tangled_rope structure, as the coordination function (safe, regulated access) remains coupled with asymmetric extraction (barriers to access, clinician burden). The mandate has not been fully resolved; it persists as a live debate over whether safeguards are sufficient or whether the prohibition itself is the necessary safeguard.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    autonomy_vs_sanctity_framing,
    'Is the conflict over assisted dying fundamentally about competing metaphysical views of dignity (autonomy vs. sanctity), or is it primarily a dispute over empirical risks of coercion and slippery slope?',
    'Longitudinal comparative study of jurisdictions with assisted dying laws vs. those without, measuring rates of non-consensual euthanasia, disability-based coercion, and palliative care access, to isolate empirical risk from value-based disagreement.',
    'If empirical risks are low and stable, the conflict is revealed as primarily metaphysical, strengthening the autonomy_primary reading''s claim that dignity is self-determination. If risks are high and rising, the sanctity_primary framing gains strength as a risk-based caution rather than pure metaphysics.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(autonomy_vs_sanctity_framing, conceptual, 'Whether the assisted dying debate is driven by metaphysical disagreement or empirical risk assessment.').

omega_variable(
    clinician_conscience_burden,
    'To what extent is the burden on conscientious clinicians structural (licensing, institutional policy) versus internalized (professional identity fusion with healing ethos that views assisted dying as harm)?',
    'Survey of clinicians in assisted dying jurisdictions measuring post-exit distress, identity disturbance, and willingness to return to practice if structural barriers were removed, to distinguish structural coercion from internalized moral injury.',
    'If burden is largely internalized, the constraint''s effective suppression is higher than structural measures suggest, as clinicians carry the moral weight even after exiting the profession or in jurisdictions where participation is voluntary. This would increase the effective extraction from the clinician seat.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(clinician_conscience_burden, empirical, 'Whether clinician opposition to assisted dying is structurally enforced or internalized through professional identity.').

omega_variable(
    eligibility_criteria_creep,
    'Do eligibility criteria for assisted dying exhibit procedural creep over time, expanding beyond the original intent of alleviating unbearable suffering to include existential distress, disability, or aging as standalone grounds?',
    'Historical tracking of eligibility criteria expansions in jurisdictions with long-standing assisted dying laws, correlated with disability rights advocacy alerts and shifts in public discourse about ''rational suicide''.',
    'If criteria creep is substantiated, the constraint shifts toward snare characteristics, as the coordination function (alleviating unbearable suffering) is undermined by expansion into non-terminal suffering, increasing extraction from vulnerable populations while maintaining the appearance of autonomy.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(eligibility_criteria_creep, empirical, 'Whether assisted dying eligibility criteria have broadened beyond unbearable suffering to include non-terminal suffering.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(dignified_death__autonomy_primary__mpvic_d3, 0, 25).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(dign_tr_t0, dignified_death__autonomy_primary__mpvic_d3, theater_ratio, 0, 0.18).
narrative_ontology:measurement(dign_tr_t5, dignified_death__autonomy_primary__mpvic_d3, theater_ratio, 5, 0.2).
narrative_ontology:measurement(dign_tr_t10, dignified_death__autonomy_primary__mpvic_d3, theater_ratio, 10, 0.22).
narrative_ontology:measurement(dign_tr_t15, dignified_death__autonomy_primary__mpvic_d3, theater_ratio, 15, 0.23).
narrative_ontology:measurement(dign_tr_t20, dignified_death__autonomy_primary__mpvic_d3, theater_ratio, 20, 0.24).
narrative_ontology:measurement(dign_tr_t25, dignified_death__autonomy_primary__mpvic_d3, theater_ratio, 25, 0.25).

% Extraction over time
narrative_ontology:measurement(dign_be_t0, dignified_death__autonomy_primary__mpvic_d3, base_extractiveness, 0, 0.38).
narrative_ontology:measurement(dign_be_t5, dignified_death__autonomy_primary__mpvic_d3, base_extractiveness, 5, 0.42).
narrative_ontology:measurement(dign_be_t10, dignified_death__autonomy_primary__mpvic_d3, base_extractiveness, 10, 0.46).
narrative_ontology:measurement(dign_be_t15, dignified_death__autonomy_primary__mpvic_d3, base_extractiveness, 15, 0.49).
narrative_ontology:measurement(dign_be_t20, dignified_death__autonomy_primary__mpvic_d3, base_extractiveness, 20, 0.5).
narrative_ontology:measurement(dign_be_t25, dignified_death__autonomy_primary__mpvic_d3, base_extractiveness, 25, 0.52).

% Suppression requirement over time
narrative_ontology:measurement(dign_su_t0, dignified_death__autonomy_primary__mpvic_d3, suppression_requirement, 0, 0.5).
narrative_ontology:measurement(dign_su_t5, dignified_death__autonomy_primary__mpvic_d3, suppression_requirement, 5, 0.54).
narrative_ontology:measurement(dign_su_t10, dignified_death__autonomy_primary__mpvic_d3, suppression_requirement, 10, 0.58).
narrative_ontology:measurement(dign_su_t15, dignified_death__autonomy_primary__mpvic_d3, suppression_requirement, 15, 0.62).
narrative_ontology:measurement(dign_su_t20, dignified_death__autonomy_primary__mpvic_d3, suppression_requirement, 20, 0.65).
narrative_ontology:measurement(dign_su_t25, dignified_death__autonomy_primary__mpvic_d3, suppression_requirement, 25, 0.68).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

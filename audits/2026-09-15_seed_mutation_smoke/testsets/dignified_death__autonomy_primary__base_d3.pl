% ============================================================================
% CONSTRAINT STORY: dignified_death__autonomy_primary__base_d3
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_dignified_death__autonomy_primary__base_d3, []).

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
 *   constraint_id: dignified_death__autonomy_primary__base_d3
 *   human_readable: Autonomy-Primary Dignified Death Constraint
 *   domain: bioethics/medical_law/political_philosophy
 *
 * SUMMARY:
 *   This constraint story models the autonomy-primary reading of the
 *   dignified death kernel: dignity resides in self-determination, and the
 *   suffering individual holds final authority over timing and method of
 *   death. The constraint emerges from the tension between medical advances
 *   that prolong life and the ethical claim that unbearable suffering must be
 *   endable at the individual's discretion. It operates as a tangled rope: it
 *   coordinates access to a sanctioned end-of-life pathway while extracting
 *   compliance through gatekeeping that denies exit to those whose suffering
 *   persists against their will. The beneficiary is the autonomous patient
 *   who gains authority; the victim is the denied_exit_patient trapped by
 *   eligibility criteria or clinician refusal. The state and clinicians act
 *   as agenda_setters, maintaining procedural control. The constraint is not
 *   a mountain because its persistence depends on active enforcement and it
 *   has identifiable beneficiaries and victims; it is not a pure snare
 *   because it provides genuine coordination by reducing chaotic deaths and
 *   offering safeguards.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(dignified_death__autonomy_primary__base_d3, 0.52).
domain_priors:suppression_score(dignified_death__autonomy_primary__base_d3, 0.68).
domain_priors:theater_ratio(dignified_death__autonomy_primary__base_d3, 0.28).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__base_d3, extractiveness, 0.52).
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__base_d3, suppression_requirement, 0.68).
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__base_d3, theater_ratio, 0.28).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__base_d3, accessibility_collapse, 0.72).
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__base_d3, resistance, 0.41).

% --- Constraint claim ---
narrative_ontology:constraint_claim(dignified_death__autonomy_primary__base_d3, tangled_rope).
narrative_ontology:human_readable(dignified_death__autonomy_primary__base_d3, "Autonomy-Primary Dignified Death Constraint").
narrative_ontology:topic_domain(dignified_death__autonomy_primary__base_d3, "bioethics/medical_law/political_philosophy").

domain_priors:requires_active_enforcement(dignified_death__autonomy_primary__base_d3).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(dignified_death__autonomy_primary__base_d3, '0973b3b1-6179-452d-9382-3446f39b6d86').
narrative_ontology:cs_kernel_codification('0973b3b1-6179-452d-9382-3446f39b6d86', formalized).
narrative_ontology:cs_authority_grounding('0973b3b1-6179-452d-9382-3446f39b6d86', extraction).
narrative_ontology:cs_interpretation_layer_present('0973b3b1-6179-452d-9382-3446f39b6d86').
narrative_ontology:cs_reading_relation('0973b3b1-6179-452d-9382-3446f39b6d86', dignified_death__relational_autonomy__base_d3, coexists_with).
narrative_ontology:cs_reading_relation('0973b3b1-6179-452d-9382-3446f39b6d86', dignified_death__sanctity_primary__base_d3, forecloses).
narrative_ontology:cs_axiom('0973b3b1-6179-452d-9382-3446f39b6d86', foundational, suffering_individual_final_authority).
narrative_ontology:cs_axiom_status(suffering_individual_final_authority, holdable).
narrative_ontology:cs_axiom_grounding('0973b3b1-6179-452d-9382-3446f39b6d86', suffering_individual_final_authority, deontological).
narrative_ontology:cs_axiom('0973b3b1-6179-452d-9382-3446f39b6d86', foundational, self_determination_defines_dignity).
narrative_ontology:cs_axiom_status(self_determination_defines_dignity, holdable).
narrative_ontology:cs_axiom_grounding('0973b3b1-6179-452d-9382-3446f39b6d86', self_determination_defines_dignity, deontological).
narrative_ontology:cs_reference_frame('0973b3b1-6179-452d-9382-3446f39b6d86', self_determination_as_invitable_right).
narrative_ontology:cs_drift_state('0973b3b1-6179-452d-9382-3446f39b6d86', contemporary_bioethics_era, gap(authority_erosion, substantial, false)).
narrative_ontology:cs_created_at('0973b3b1-6179-452d-9382-3446f39b6d86', '').
narrative_ontology:cs_kernel_id(dignified_death__autonomy_primary__base_d3, dignified_death).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(dignified_death__autonomy_primary__base_d3, autonomous_patient).
narrative_ontology:constraint_victim(dignified_death__autonomy_primary__base_d3, denied_exit_patient).
narrative_ontology:constraint_vindicates(dignified_death__autonomy_primary__base_d3, patient_sovereignty_norm).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Seeks to exercise self-determination over timing and method of death when suffering is unbearable; benefits from the norm affirming this authority but may be blocked by medical gatekeeping or eligibility criteria.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__base_d3, autonomous_patient, beneficiary,
    powerless, biographical, identity_locked, national).

% Suffers prolonged against their will due to eligibility barriers, clinician refusal, or legal prohibition; bears the cost of continued suffering without consent.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__base_d3, denied_exit_patient, payer,
    powerless, biographical, trapped, national).

% Administers eligibility assessments and enforces legal/medical criteria for assisted dying; balances legal risk, professional ethics, and institutional policy while controlling access to the procedure.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__base_d3, clinician_gatekeeper, agenda_setter,
    organized, biographical, constrained, national).

% Sets and enforces the legal framework governing assisted dying, including eligibility thresholds, reporting requirements, and penalty structures; extracts legitimacy from upholding the autonomy norm while maintaining procedural control.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__base_d3, state_regulator, agenda_setter,
    institutional, generational, arbitrage, national).

% Officially opposes assisted dying on ethical grounds but lacks power to block legal access; their voice is absent from implementation debates despite historical influence on professional norms.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__base_d3, medical_association, excluded,
    organized, biographical, constrained, national).

% Analyzes the moral and societal implications of assisted dying policies from outside the clinical-legal apparatus; does not collect or pay but informs public discourse.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__base_d3, ethics_observer, observer,
    analytical, generational, analytical, national).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a socially sanctioned pathway for individuals to end unbearable suffering through self-determination, reducing chaotic or traumatic endings and offering procedural safeguards against coercion.
% TRANSFER_FUNCTION: Moves the authority to decide timing and method of death from medical and state institutions to the suffering individual, contingent on meeting eligibility criteria; when blocked, transfers the burden of continued suffering to the patient.
% ABSENT_VOICES: The medical association and religious objectors would contest the expansion of assisted dying access but are excluded from procedural gatekeeping; their opposition influences eligibility thresholds indirectly through cultural stigma.
% DISAPPEARANCE_RATIONALE: If the autonomy-proximate constraint vanished overnight, suffering individuals would lose legal and clinical pathways to self-determine their death, leading to increased clandestine attempts, prolonged suffering against will, or traumatic endings; the medical and state apparatus would retain control over end-of-life decisions.
% FOUNDING_PROBLEM: Early biomedical advances created scenarios where patients could be kept alive indefinitely in states of unbearable suffering without consent, exposing a gap between medical capability and ethical respect for self-determination at life's end.
% FOUNDING_PROBLEM_CORROBORATION: Disability rights advocates and palliative care specialists outside the beneficiary set attest that the founding problem persists in jurisdictions without assisted dying access, citing cases of treatment-refractory suffering and requests for hastened death.
narrative_ontology:disappearance_verdict(dignified_death__autonomy_primary__base_d3, world_rearranges).
narrative_ontology:founding_problem_status(dignified_death__autonomy_primary__base_d3, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(dignified_death__autonomy_primary__base_d3, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(dignified_death__autonomy_primary__base_d3, 'none', 1).
narrative_ontology:epsilon_provenance(dignified_death__autonomy_primary__base_d3, 0.52, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(dignified_death__autonomy_primary__base_d3_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(dignified_death__autonomy_primary__base_d3, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(dignified_death__autonomy_primary__base_d3_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.52) reflects the substantial burden placed on denied_exit_patients who suffer prolonged against will due to barriers; suppression (0.68) captures the coercive force of legal prohibition and clinical gatekeeping that must be actively maintained to block access. Theater ratio (0.28) indicates that while procedural safeguards and eligibility assessments have real function, a meaningful share of enforcement activity serves to maintain gatekeeping rather than patient safety. Accessibility collapse (0.72) shows that once the constraint is understood, alternatives like palliative sedation or voluntary stopping of eating and drinking are largely insufficient for those seeking reliable, self-determined death. Resistance (0.41) reflects moderate pushback from denied_exit_patients and advocacy groups, but not universal opposition due to the constraint's coordination benefits. Measurements are aligned on a shared time grid from 0 to 20 years, showing gradual increase in extractiveness and suppression as eligibility criteria tighten and institutional resistance consolidates.
 *
 * PERSPECTIVAL GAP:
 *   From the autonomous_patient's seat, the constraint appears as a coordination tool they struggle to access; from the denied_exit_patient's seat, it is an enforced prolongation of suffering; from the clinician_gatekeeper's seat, it is a professional duty balancing legal risk and ethical duty; from the state_regulator's seat, it is a legitimacy-generating framework requiring active maintenance. The engine computes these divergent directionalities from the beneficiary/victim declarations and exit options, explaining why the same constraint yields different effective extraction across seats.
 *
 * DIRECTIONALITY LOGIC:
 *   The autonomous_patient is structurally a beneficiary (seeks to exit suffering via self-determination; d low due to identity_locked exit being blocked not by choice but by constraint). The denied_exit_patient is a full target (d near 1.0: bears costs of continued suffering, trapped exit). Clinician_gatekeeper and state_regulator are agenda_setters who administer the constraint; their directionality is moderate (d ~0.3-0.4) as they benefit from legitimacy and control but bear some cost in legal risk and ethical strain. Medical_association is excluded but not victimized — they oppose the norm but lack power to block access, so their exit is constrained but they do not bear the extraction. Ethics_observer is analytical with full exit options.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint exhibits mandatrophy: its original function — providing a dignified, self-determined end to unbearable suffering — has been partially subsumed by procedural gatekeeping that prioritizes regulatory compliance over patient autonomy. Yet it persists not because it successfully coordinates, but because dismantling it would face strong opposition from those who view any assisted dying as morally impermissible, and because the administrative apparatus has become entrenched. The theater ratio remains below 0.5, indicating the coordination function is not entirely hollow, but the gap between claimed type (rope-like coordination) and measured extractiveness signals growing entanglement.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    autonomy_vs_procedural_burden,
    'Is the procedural gatekeeping in assisted dying frameworks a necessary safeguard against coercion, or does it primarily function as a barrier that extracts compliance from vulnerable patients?',
    'Comparative analysis of jurisdictions with low-barrier vs. high-barrier access: if rates of coercion or regret do not rise significantly in low-barrier settings, the gatekeeping is disproportionately extractive.',
    'If gatekeeping is disproportionately burdensome, the constraint''s effective extraction is higher than base ε suggests, and the coordination function is weaker than claimed; if necessary, the theater ratio overestimates performative activity.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(autonomy_vs_procedural_burden, empirical, 'Whether procedural safeguards are functionally necessary or predominantly extractive.').

omega_variable(
    identity_locked_exit_ambiguity,
    'Is the identity_locked exit for the autonomous_patient primarily due to psychological fusion with the suffering-self identity, or due to lack of feasible alternatives that would preserve dignity?',
    'Longitudinal studies of patients denied access: if suffering persists but identity shifts (e.g., acceptance of palliative frame), exit options were misclassified; if identity remains fixed on self-determination despite alternatives, the lock is genuine.',
    'If identity_locked is authentic, the autonomous_patient remains a beneficiary even when blocked; if misclassified, they may be closer to a constrained payer, altering the coordination-extraction balance.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(identity_locked_exit_ambiguity, conceptual, 'Whether the identity_locked exit for autonomous_patient reflects true identity fusion or mistaken assessment of alternatives.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(dignified_death__autonomy_primary__base_d3, 0, 20).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(dign_tr_t0, dignified_death__autonomy_primary__base_d3, theater_ratio, 0, 0.18).
narrative_ontology:measurement(dign_tr_t5, dignified_death__autonomy_primary__base_d3, theater_ratio, 5, 0.2).
narrative_ontology:measurement(dign_tr_t10, dignified_death__autonomy_primary__base_d3, theater_ratio, 10, 0.23).
narrative_ontology:measurement(dign_tr_t15, dignified_death__autonomy_primary__base_d3, theater_ratio, 15, 0.26).
narrative_ontology:measurement(dign_tr_t20, dignified_death__autonomy_primary__base_d3, theater_ratio, 20, 0.28).

% Extraction over time
narrative_ontology:measurement(dign_be_t0, dignified_death__autonomy_primary__base_d3, base_extractiveness, 0, 0.38).
narrative_ontology:measurement(dign_be_t5, dignified_death__autonomy_primary__base_d3, base_extractiveness, 5, 0.42).
narrative_ontology:measurement(dign_be_t10, dignified_death__autonomy_primary__base_d3, base_extractiveness, 10, 0.47).
narrative_ontology:measurement(dign_be_t15, dignified_death__autonomy_primary__base_d3, base_extractiveness, 15, 0.5).
narrative_ontology:measurement(dign_be_t20, dignified_death__autonomy_primary__base_d3, base_extractiveness, 20, 0.52).

% Suppression requirement over time
narrative_ontology:measurement(dign_su_t0, dignified_death__autonomy_primary__base_d3, suppression_requirement, 0, 0.52).
narrative_ontology:measurement(dign_su_t5, dignified_death__autonomy_primary__base_d3, suppression_requirement, 5, 0.56).
narrative_ontology:measurement(dign_su_t10, dignified_death__autonomy_primary__base_d3, suppression_requirement, 10, 0.6).
narrative_ontology:measurement(dign_su_t15, dignified_death__autonomy_primary__base_d3, suppression_requirement, 15, 0.64).
narrative_ontology:measurement(dign_su_t20, dignified_death__autonomy_primary__base_d3, suppression_requirement, 20, 0.68).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

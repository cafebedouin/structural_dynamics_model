% ============================================================================
% CONSTRAINT STORY: dignified_death__autonomy_primary__base_d1
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-25
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_dignified_death__autonomy_primary__base_d1, []).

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
 *   constraint_id: dignified_death__autonomy_primary__base_d1
 *   human_readable: Autonomy Primary End-of-Life Constraint
 *   domain: bioethics/medical_law
 *
 * SUMMARY:
 *   This constraint story represents the autonomy-primary reading of the
 *   dignified death kernel, where dignity is grounded in self-determination
 *   and the suffering individual holds final authority over timing and method
 *   of death. The constraint manifests as legal prohibitions on assisted
 *   dying that extract psychological torment from those denied exit while
 *   benefiting autonomous agents who can align their death with their values
 *   when not obstructed. Medical professionals and state legislatures act as
 *   co-agenda_setters administering gatekeeping protocols, while disability
 *   advocacy groups remain excluded from core deliberations despite their
 *   legitimate concerns about coercion risks.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(dignified_death__autonomy_primary__base_d1, 0.52).
domain_priors:suppression_score(dignified_death__autonomy_primary__base_d1, 0.68).
domain_priors:theater_ratio(dignified_death__autonomy_primary__base_d1, 0.28).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__base_d1, extractiveness, 0.52).
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__base_d1, suppression_requirement, 0.68).
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__base_d1, theater_ratio, 0.28).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__base_d1, accessibility_collapse, 0.72).
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__base_d1, resistance, 0.41).

% --- Constraint claim ---
narrative_ontology:constraint_claim(dignified_death__autonomy_primary__base_d1, tangled_rope).
narrative_ontology:human_readable(dignified_death__autonomy_primary__base_d1, "Autonomy Primary End-of-Life Constraint").
narrative_ontology:topic_domain(dignified_death__autonomy_primary__base_d1, "bioethics/medical_law").

domain_priors:requires_active_enforcement(dignified_death__autonomy_primary__base_d1).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(dignified_death__autonomy_primary__base_d1, 'a64b9688-8de7-418d-bf99-097fa2eb8f7f').
narrative_ontology:cs_kernel_codification('a64b9688-8de7-418d-bf99-097fa2eb8f7f', formalized).
narrative_ontology:cs_authority_grounding('a64b9688-8de7-418d-bf99-097fa2eb8f7f', extraction).
narrative_ontology:cs_interpretation_layer_present('a64b9688-8de7-418d-bf99-097fa2eb8f7f').
narrative_ontology:cs_reading_relation('a64b9688-8de7-418d-bf99-097fa2eb8f7f', dignified_death__sanctity_primary, forecloses).
narrative_ontology:cs_reading_relation('a64b9688-8de7-418d-bf99-097fa2eb8f7f', dignified_death__relational_autonomy, influences).
narrative_ontology:cs_axiom('a64b9688-8de7-418d-bf99-097fa2eb8f7f', foundational, individual_final_authority_over_death).
narrative_ontology:cs_axiom_status(individual_final_authority_over_death, holdable).
narrative_ontology:cs_axiom_grounding('a64b9688-8de7-418d-bf99-097fa2eb8f7f', individual_final_authority_over_death, deontological).
narrative_ontology:cs_axiom('a64b9688-8de7-418d-bf99-097fa2eb8f7f', foundational, suffering_creates_moral_claim_to_exit).
narrative_ontology:cs_axiom_status(suffering_creates_moral_claim_to_exit, holdable).
narrative_ontology:cs_axiom_grounding('a64b9688-8de7-418d-bf99-097fa2eb8f7f', suffering_creates_moral_claim_to_exit, deontological).
narrative_ontology:cs_reference_frame('a64b9688-8de7-418d-bf99-097fa2eb8f7f', patient_sovereignty_framework).
narrative_ontology:cs_drift_state('a64b9688-8de7-418d-bf99-097fa2eb8f7f', contemporary_bioethics_era, gap(authority_erosion, substantial, false)).
narrative_ontology:cs_created_at('a64b9688-8de7-418d-bf99-097fa2eb8f7f', '').
narrative_ontology:cs_kernel_id(dignified_death__autonomy_primary__base_d1, dignified_death).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(dignified_death__autonomy_primary__base_d1, autonomous_patient).
narrative_ontology:constraint_victim(dignified_death__autonomy_primary__base_d1, denied_exit_patient).
narrative_ontology:constraint_vindicates(dignified_death__autonomy_primary__base_d1, self_determination_principle).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Exercises final authority over timing and method of death when not obstructed by state prohibition; benefits from self-determination alignment and relief from suffering.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__base_d1, autonomous_patient, beneficiary,
    powerful, biographical, arbitrage, national).

% Suffers prolonged against will due to legal barriers to assisted dying; bears psychological and physical torment as the cost of the constraint.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__base_d1, denied_exit_patient, payer,
    powerless, biographical, trapped, national).

% Administers eligibility criteria and gatekeeping protocols for end-of-life options; balances professional ethics with legal compliance and institutional liability concerns.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__base_d1, medical_profession, agenda_setter,
    institutional, generational, constrained, national).

% Sets and enforces prohibition or permitting frameworks for assisted dying; extracts political legitimacy from appearing to protect vulnerable populations while constraining individual autonomy.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__base_d1, state_legislature, agenda_setter,
    institutional, generational, constrained, national).

% Would object to expansions of assisted dying due to fears of coercion and devaluation of disabled lives; structurally excluded from core decision-making tables where medical and state authorities dominate.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__base_d1, disability_advocacy_groups, excluded,
    organized, generational, constrained, national).

% Analyzes the tension between autonomy claims and slippery-slope concerns; provides commentary but does not directly influence policy or medical practice.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__base_d1, bioethics_observer, observer,
    analytical, generational, analytical, national).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides procedural safeguards and ethical boundaries around end-of-life decisions to prevent abuse, coercion, and premature termination while allowing for legitimate suffering relief.
% TRANSFER_FUNCTION: Moves authority over timing and method of death from state and medical gatekeepers to the suffering individual when legal criteria are met, transferring the burden of decision-making and its moral weight to the autonomous agent.
% ABSENT_VOICES: Disability rights advocates and those concerned about slippery slopes toward involuntary euthanasia would object if present; they are excluded from the primary clinical-legal negotiation where autonomy arguments dominate.
% DISAPPEARANCE_RATIONALE: If state prohibitions on assisted dying vanished overnight, suffering individuals meeting criteria would gain immediate access to legal means of ending life, medical practice would shift toward patient-led timing, and disability advocacy groups would mobilize to establish stronger safeguards against potential coercion.
% FOUNDING_PROBLEM: Unbearable suffering without recourse: individuals experiencing intolerable pain or loss of self had no legal or ethical pathway to end life on their own terms, leading to traumatic suicides or prolonged agony.
% FOUNDING_PROBLEM_CORROBORATION: Disability rights organizations and palliative care associations attest the founding problem remains live, citing ongoing cases of refractory suffering and traumatic end-of-life experiences despite existing palliative options.
narrative_ontology:disappearance_verdict(dignified_death__autonomy_primary__base_d1, world_rearranges).
narrative_ontology:founding_problem_status(dignified_death__autonomy_primary__base_d1, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(dignified_death__autonomy_primary__base_d1, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(dignified_death__autonomy_primary__base_d1, 'none', 1).
narrative_ontology:epsilon_provenance(dignified_death__autonomy_primary__base_d1, 0.52, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(dignified_death__autonomy_primary__base_d1_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(dignified_death__autonomy_primary__base_d1, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(dignified_death__autonomy_primary__base_d1_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderately high (0.52) because state prohibitions impose significant psychological costs on suffering individuals denied legal exit, though not total as some find relief through palliative care or voluntary stopping of eating and drinking. Suppression is higher (0.68) because the constraint depends on active legal enforcement and professional gatekeeping to maintain prohibitions, not merely on social norms. Theater ratio is moderate-low (0.28) reflecting that while ethical review processes have real function, a substantial portion of enforcement activity serves to uphold the prohibition itself rather than improve end-of-life care. Measurements show a gradual increase over 20 years as assisted dying debates intensify and more jurisdictions consider reform, indicating accumulating extraction pressure.
 *
 * PERSPECTIVAL GAP:
 *   From the autonomous patient's perspective (when unobstructed), the constraint enables genuine self-determination and relief from suffering — a coordination function. From the denied_exit_patient's perspective, the same structure operates as enforced extraction prolonging torment against will. Medical professionals experience role conflict: they coordinate care ethically while enforcing prohibitions that may contradict patient autonomy, creating internal tension between beneficiary and payer aspects of their position.
 *
 * DIRECTIONALITY LOGIC:
 *   The autonomous patient is the structural beneficiary when access is granted (d near 0.0), but when prohibited becomes a victim with high directionality (d near 1.0) due to trapped exit options and identity-locked suffering. The denied_exit_patient is consistently a full target (d ≈ 1.0) with powerless status and no viable exit. Medical professionals and state legislatures derive directionality from their agenda_setter role: they benefit from institutional authority and liability protection but bear costs of ethical dilemmas and political backlash, placing them near symmetric (d ≈ 0.4-0.5). Disability advocacy groups, as excluded stakeholders, have constrained exit and moderate power, yielding directionality around 0.6 due to their inability to influence the core constraint despite organizational capacity.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint exhibits tangled_rope characteristics: it provides genuine coordination through procedural safeguards and ethical boundaries around end-of-life decisions, yet simultaneously enables asymmetric extraction where medical gatekeepers and state authorities benefit from maintaining control over the dying process while suffering individuals bear the cost of denied exit. The mandatrophy is resolved by recognizing that the coordination function (preventing abuse) and extraction function (maintaining authority over death timing) are entangled in the same structure — neither can be isolated without undermining the other, requiring active enforcement to sustain the balance.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    slippery_slope_evidence,
    'Do jurisdictions with legal assisted dying show evidence of coercion or devaluation of disabled lives sufficient to justify restrictive prohibitions?',
    'Longitudinal comparative studies tracking disability-adverse outcomes in assisted dying jurisdictions versus restrictive ones, controlling for socioeconomic factors.',
    'If evidence shows significant coercion patterns, suppression metrics would increase and the constraint might shift toward snare classification; if minimal evidence exists, the autonomy-primary framing gains strength and extractiveness may decrease as safeguards prove sufficient.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(slippery_slope_evidence, empirical, 'Whether slippery-slope concerns are empirically substantiated in practice.').

omega_variable(
    medical_gatekeeping_necessity,
    'Are elaborate eligibility criteria and medical gatekeeping structurally necessary to prevent abuse in assisted dying, or could simpler patient-request models suffice with adequate safeguards?',
    'Natural experiment comparing jurisdictions with strict medical gatekeeping versus those using patient-request models with witness requirements and waiting periods, measuring abuse rates and access equity.',
    'If simpler models prove sufficient, the medical profession''s agenda_setter role would diminish, reducing directionality asymmetry and potentially shifting the constraint toward rope; if gatekeeping is demonstrably necessary, the current tangled_rope structure is validated.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(medical_gatekeeping_necessity, conceptual, 'Whether medical gatekeeping functions as essential coordination or excessive control.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(dignified_death__autonomy_primary__base_d1, 0, 20).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(dign_tr_t0, dignified_death__autonomy_primary__base_d1, theater_ratio, 0, 0.18).
narrative_ontology:measurement(dign_tr_t5, dignified_death__autonomy_primary__base_d1, theater_ratio, 5, 0.2).
narrative_ontology:measurement(dign_tr_t10, dignified_death__autonomy_primary__base_d1, theater_ratio, 10, 0.23).
narrative_ontology:measurement(dign_tr_t15, dignified_death__autonomy_primary__base_d1, theater_ratio, 15, 0.26).
narrative_ontology:measurement(dign_tr_t20, dignified_death__autonomy_primary__base_d1, theater_ratio, 20, 0.28).

% Extraction over time
narrative_ontology:measurement(dign_be_t0, dignified_death__autonomy_primary__base_d1, base_extractiveness, 0, 0.38).
narrative_ontology:measurement(dign_be_t5, dignified_death__autonomy_primary__base_d1, base_extractiveness, 5, 0.42).
narrative_ontology:measurement(dign_be_t10, dignified_death__autonomy_primary__base_d1, base_extractiveness, 10, 0.47).
narrative_ontology:measurement(dign_be_t15, dignified_death__autonomy_primary__base_d1, base_extractiveness, 15, 0.5).
narrative_ontology:measurement(dign_be_t20, dignified_death__autonomy_primary__base_d1, base_extractiveness, 20, 0.52).

% Suppression requirement over time
narrative_ontology:measurement(dign_su_t0, dignified_death__autonomy_primary__base_d1, suppression_requirement, 0, 0.5).
narrative_ontology:measurement(dign_su_t5, dignified_death__autonomy_primary__base_d1, suppression_requirement, 5, 0.54).
narrative_ontology:measurement(dign_su_t10, dignified_death__autonomy_primary__base_d1, suppression_requirement, 10, 0.58).
narrative_ontology:measurement(dign_su_t15, dignified_death__autonomy_primary__base_d1, suppression_requirement, 15, 0.63).
narrative_ontology:measurement(dign_su_t20, dignified_death__autonomy_primary__base_d1, suppression_requirement, 20, 0.68).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

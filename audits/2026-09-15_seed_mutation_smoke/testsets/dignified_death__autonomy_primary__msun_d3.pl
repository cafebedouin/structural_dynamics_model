% ============================================================================
% CONSTRAINT STORY: dignified_death__autonomy_primary__msun_d3
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_dignified_death__autonomy_primary__msun_d3, []).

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
 *   constraint_id: dignified_death__autonomy_primary__msun_d3
 *   human_readable: Autonomy Primary Dignified Death Framework
 *   domain: bioethics/medical_law/political_philosophy
 *
 * SUMMARY:
 *   The autonomy primary reading of the dignified death kernel asserts that
 *   dignity resides in self-determination, granting the suffering individual
 *   final authority over disclaiming life's timing and method. This
 *   constraint models the legal and medical framework governing assisted
 *   dying where state prohibition or restrictive eligibility criteria extract
 *   suffering from those denied exit while coordinating access for autonomous
 *   patients. The kernel is contested by readings that ground dignity in
 *   life's intrinsic value (sanctity_primary) or relational context
 *   (relational_autonomy). This reading’s structural asymmetry —
 *   beneficiaries (autonomous patients) versus victims (those denied exit) —
 *   drives directionality and effective extraction computations.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(dignified_death__autonomy_primary__msun_d3, 0.5).
domain_priors:suppression_score(dignified_death__autonomy_primary__msun_d3, 0.75).
domain_priors:theater_ratio(dignified_death__autonomy_primary__msun_d3, 0.25).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__msun_d3, extractiveness, 0.5).
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__msun_d3, suppression_requirement, 0.75).
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__msun_d3, theater_ratio, 0.25).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__msun_d3, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__msun_d3, resistance, 0.7).

% --- Constraint claim ---
narrative_ontology:constraint_claim(dignified_death__autonomy_primary__msun_d3, tangled_rope).
narrative_ontology:human_readable(dignified_death__autonomy_primary__msun_d3, "Autonomy Primary Dignified Death Framework").
narrative_ontology:topic_domain(dignified_death__autonomy_primary__msun_d3, "bioethics/medical_law/political_philosophy").

domain_priors:requires_active_enforcement(dignified_death__autonomy_primary__msun_d3).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(dignified_death__autonomy_primary__msun_d3, 'a1c7d222-3657-43b4-9fb8-98c7094e0be6').
narrative_ontology:cs_kernel_codification('a1c7d222-3657-43b4-9fb8-98c7094e0be6', formalized).
narrative_ontology:cs_authority_grounding('a1c7d222-3657-43b4-9fb8-98c7094e0be6', extraction).
narrative_ontology:cs_interpretation_layer_present('a1c7d222-3657-43b4-9fb8-98c7094e0be6').
narrative_ontology:cs_reading_relation('a1c7d222-3657-43b4-9fb8-98c7094e0be6', dignified_death__sanctity_primary__msun_d3, forecloses).
narrative_ontology:cs_reading_relation('a1c7d222-3657-43b4-9fb8-98c7094e0be6', dignified_death__relational_autonomy__msun_d3, influences).
narrative_ontology:cs_axiom('a1c7d222-3657-43b4-9fb8-98c7094e0be6', foundational, self_determination_is_final_authority_over_death).
narrative_ontology:cs_axiom_status(self_determination_is_final_authority_over_death, holdable).
narrative_ontology:cs_axiom_grounding('a1c7d222-3657-43b4-9fb8-98c7094e0be6', self_determination_is_final_authority_over_death, deontological).
narrative_ontology:cs_axiom('a1c7d222-3657-43b4-9fb8-98c7094e0be6', foundational, suffering_individual_sole_arbiter_of_timing_and_method).
narrative_ontology:cs_axiom_status(suffering_individual_sole_arbiter_of_timing_and_method, holdable).
narrative_ontology:cs_axiom_grounding('a1c7d222-3657-43b4-9fb8-98c7094e0be6', suffering_individual_sole_arbiter_of_timing_and_method, deontological).
narrative_ontology:cs_reference_frame('a1c7d222-3657-43b4-9fb8-98c7094e0be6', autonomy_as_inviolable_right).
narrative_ontology:cs_drift_state('a1c7d222-3657-43b4-9fb8-98c7094e0be6', contemporary_bioethics_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('a1c7d222-3657-43b4-9fb8-98c7094e0be6', '').
narrative_ontology:cs_kernel_id(dignified_death__autonomy_primary__msun_d3, dignified_death).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(dignified_death__autonomy_primary__msun_d3, autonomous_patient).
narrative_ontology:constraint_victim(dignified_death__autonomy_primary__msun_d3, denied_exit_patient).
narrative_ontology:constraint_vindicates(dignified_death__autonomy_primary__msun_d3, self_determination_principle).
narrative_ontology:constraint_vindicates(dignified_death__autonomy_primary__msun_d3, bodily_integrity_norm).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Seeks to exercise self-determination over timing and method of death while suffering; faces legal, medical, and institutional barriers to accessing means of assisted dying despite meeting eligibility criteria.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__msun_d3, autonomous_patient, beneficiary,
    powerless, biographical, constrained, national).

% Endures prolonged suffering against their will due to state prohibition or restrictive eligibility criteria; bears the cost of forced continuation of life they deem undignified.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__msun_d3, denied_exit_patient, payer,
    powerless, biographical, trapped, national).

% Administer eligibility assessments, enforce legal prohibitions, and control access to assisted dying mechanisms; their authority derives from licensing regimes and professional gatekeeping functions.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__msun_d3, medical_gatekeepers, agenda_setter,
    institutional, generational, constrained, national).

% Enact and maintain statutes governing assisted dying; their power stems from sovereign lawmaking capacity and the constitutional framework delegating authority over homicide and medical practice.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__msun_d3, legislative_authorities, agenda_setter,
    institutional, civilizational, constrained, national).

% Review individual cases for compliance with legal and ethical standards; operate as institutional intermediaries between patients and medical gatekeepers, adding procedural layers to access.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__msun_d3, ethics_committees, agenda_setter,
    organized, generational, constrained, national).

% Holds diverse views on assisted dying but lacks direct institutional influence over policy formulation; excluded from formal decision-making despite being affected by societal norms and potential cultural shifts.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__msun_d3, public_opinion, excluded,
    organized, biographical, mobile, national).

% Analyze the moral, legal, and social implications of assisted dying frameworks; provide commentary and critique without direct enforcement or beneficiary status.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__msun_d3, bioethics_scholars, observer,
    analytical, generational, analytical, national).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Establishes a regulated framework for assisted dying that balances individual autonomy with societal safeguards against abuse, coercion, and slippery slope concerns.
% TRANSFER_FUNCTION: Moves legal permission and medical access from state prohibition to qualifying individuals, transferring authority over life-ending decisions from the state to the suffering patient under strict conditions.
% ABSENT_VOICES: Those suffering prolonged agony against their will who cannot communicate their wishes (e.g., advanced dementia, locked-in syndrome) are absent; their potential objections to forced continuation are not represented in eligibility criteria.
% DISAPPEARANCE_RATIONALE: If the constraint vanished overnight, qualifying patients would immediately access assisted dying means; medical gatekeepers would lose their gatekeeping function; legislative authorities would need to address the resulting regulatory vacuum; suffering currently denied exit would gain self-determination over death timing and method.
% FOUNDING_PROBLEM: Early medical ethics and law treated all intentional life-termination as murder, ignoring suffering patients' pleas for self-determination in the face of unbearable, prolonged dying processes.
% FOUNDING_PROBLEM_CORROBORATION: Disability rights advocates and palliative care specialists outside the autonomous patient beneficiary set attest that the founding problem of untreated suffering in dying remains live, citing ongoing cases of refractory suffering and inadequate palliative access.
narrative_ontology:disappearance_verdict(dignified_death__autonomy_primary__msun_d3, world_rearranges).
narrative_ontology:founding_problem_status(dignified_death__autonomy_primary__msun_d3, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(dignified_death__autonomy_primary__msun_d3, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(dignified_death__autonomy_primary__msun_d3, 'none', 1).
narrative_ontology:epsilon_provenance(dignified_death__autonomy_primary__msun_d3, 0.5, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(dignified_death__autonomy_primary__msun_d3_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(dignified_death__autonomy_primary__msun_d3, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(dignified_death__autonomy_primary__msun_d3_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate-high (0.50 at interval end) because state prohibition imposes significant costs on denied exit patients through prolonged suffering, while autonomous patients gain limited benefit from access under strict gatekeeping. Suppression is higher (0.75) due to active enforcement of prohibitions and eligibility barriers that suppress exit options. Theater ratio remains low (0.25) as the coordination function (regulated access) retains real functional substance despite performative elements in eligibility assessments. Measurements show a steady increase in both extractiveness and suppression over the 30-year interval, reflecting tightening medical gatekeeping and legislative resistance to autonomy expansion.
 *
 * PERSPECTIVAL GAP:
 *   From the autonomous patient's seat, the constraint enables coordination of access to assisted dying; from the denied exit patient's seat, the same structure operates as enforced extraction of suffering through prolonged life. The engine computes this divergence from structural data — beneficiaries get low d → dampened χ, victims get high d → amplified χ — making the constraint objectively tangled_rope despite the beneficiary's framing as pure coordination.
 *
 * DIRECTIONALITY LOGIC:
 *   The autonomous patient is the structural beneficiary (gains self-determination access — d near beneficiary end). The denied exit patient is the full target (bears forced suffering — d near target end). Medical gatekeepers, legislative authorities, and ethics committees are agenda_setters with constrained exit — their directionality derives from institutional power and limited alternatives, placing them nearer the target end than beneficiaries but not at the full target. Public opinion is excluded but mobile, able to influence discourse without direct power over the constraint.
 *
 * MANDATROPHY ANALYSIS:
 *   The autonomy primary framework suffers from mandatrophy: its original mandate to relieve unbearable suffering through self-determination has been subsumed by medical gatekeeping and eligibility creep. The constraint persists not because it effectively serves its founding problem, but because institutional actors (gatekeepers, legislators) extract professional authority and procedural control from maintaining the framework. Were the mandate to align with function, eligibility criteria would expand to match suffering prevalence; instead, gatekeeping tightens, indicating the constraint's persistence is driven by administrator benefit rather than patient outcome.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    autonomy_vs_sanctity_kernel_split,
    'Is the dignified_death kernel fundamentally split between autonomy-based and sanctity-based readings, or can a single framework reconcile self-determination with life''s intrinsic value?',
    'Cross-cultural longitudinal study of jurisdictions that have adopted hybrid models (e.g., requiring palliative care consultation before assisted dying): if such models stably maintain both autonomy and sanctity commitments without internal contradiction, the kernel is reconcilable; if they fracture over time into pure autonomy or pure sanctity readings, the split is structural.',
    'If the kernel is structurally split, this autonomy_primary reading represents a distinct constraint with its own ε and beneficiary/victim structure; if reconcilable, the epsilon for this reading would be lower due to partial integration of sanctity concerns into the autonomy framework.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(autonomy_vs_sanctity_kernel_split, conceptual, 'Whether the dignified_death kernel admits multiple structurally distinct readings or a single integrative framework.').

omega_variable(
    gatekeeping_extraction_threshold,
    'At what point does medical gatekeeping in assisted dying frameworks shift from necessary coordination to asymmetric extraction benefiting administrators?',
    'Comparative analysis of eligibility criteria stringency versus measured suffering reduction in populations: if stricter criteria correlate with declining access but stable or rising gatekeeper authority (e.g., via increased consultations, appeals, or licensing fees), extraction is occurring.',
    'If gatekeeping operates as extraction, the effective extraction (χ) for denied exit patients is higher than base ε suggests due to directionality amplification; if purely coordination-based, χ would align more closely with ε for all seats.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(gatekeeping_extraction_threshold, empirical, 'Whether medical gatekeeping functions as necessary coordination or as administrator-beneficial extraction.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(dignified_death__autonomy_primary__msun_d3, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(dign_tr_t0, dignified_death__autonomy_primary__msun_d3, theater_ratio, 0, 0.1).
narrative_ontology:measurement(dign_tr_t6, dignified_death__autonomy_primary__msun_d3, theater_ratio, 6, 0.12).
narrative_ontology:measurement(dign_tr_t12, dignified_death__autonomy_primary__msun_d3, theater_ratio, 12, 0.15).
narrative_ontology:measurement(dign_tr_t18, dignified_death__autonomy_primary__msun_d3, theater_ratio, 18, 0.18).
narrative_ontology:measurement(dign_tr_t24, dignified_death__autonomy_primary__msun_d3, theater_ratio, 24, 0.22).
narrative_ontology:measurement(dign_tr_t30, dignified_death__autonomy_primary__msun_d3, theater_ratio, 30, 0.25).

% Extraction over time
narrative_ontology:measurement(dign_be_t0, dignified_death__autonomy_primary__msun_d3, base_extractiveness, 0, 0.35).
narrative_ontology:measurement(dign_be_t6, dignified_death__autonomy_primary__msun_d3, base_extractiveness, 6, 0.38).
narrative_ontology:measurement(dign_be_t12, dignified_death__autonomy_primary__msun_d3, base_extractiveness, 12, 0.42).
narrative_ontology:measurement(dign_be_t18, dignified_death__autonomy_primary__msun_d3, base_extractiveness, 18, 0.46).
narrative_ontology:measurement(dign_be_t24, dignified_death__autonomy_primary__msun_d3, base_extractiveness, 24, 0.48).
narrative_ontology:measurement(dign_be_t30, dignified_death__autonomy_primary__msun_d3, base_extractiveness, 30, 0.5).

% Suppression requirement over time
narrative_ontology:measurement(dign_su_t0, dignified_death__autonomy_primary__msun_d3, suppression_requirement, 0, 0.55).
narrative_ontology:measurement(dign_su_t6, dignified_death__autonomy_primary__msun_d3, suppression_requirement, 6, 0.58).
narrative_ontology:measurement(dign_su_t12, dignified_death__autonomy_primary__msun_d3, suppression_requirement, 12, 0.62).
narrative_ontology:measurement(dign_su_t18, dignified_death__autonomy_primary__msun_d3, suppression_requirement, 18, 0.66).
narrative_ontology:measurement(dign_su_t24, dignified_death__autonomy_primary__msun_d3, suppression_requirement, 24, 0.7).
narrative_ontology:measurement(dign_su_t30, dignified_death__autonomy_primary__msun_d3, suppression_requirement, 30, 0.75).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

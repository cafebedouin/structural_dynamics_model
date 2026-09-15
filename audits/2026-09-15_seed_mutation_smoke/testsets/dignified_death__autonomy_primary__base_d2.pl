% ============================================================================
% CONSTRAINT STORY: dignified_death__autonomy_primary__base_d2
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_dignified_death__autonomy_primary__base_d2, []).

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
    narrative_ontology:boltzmann_floor_override/2,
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
 *   constraint_id: dignified_death__autonomy_primary__base_d2
 *   human_readable: Autonomy Primary Dignified Death Constraint
 *   domain: bioethics/medical_law/political_philosophy
 *
 * SUMMARY:
 *   This constraint story models the autonomy-primary reading of the
 *   dignified death kernel, where dignity is grounded in self-determination
 *   and the suffering individual holds final authority over timing and method
 *   of death. The constraint manifests as legal prohibitions on assisted
 *   dying, which extract autonomy from suffering individuals while
 *   coordinating around the principle of self-governance in medical
 *   decisions. The autonomy-primary beneficiary seeks to exercise final
 *   authority over their death, while denied-exit and prolonged-suffering
 *   patients bear the costs of being unable to access life-ending options
 *   despite intolerable suffering. Medical professionals and state
 *   legislatures act as agenda_setters, administering gatekeeping and
 *   maintaining prohibitions, respectively. Disability advocacy groups and
 *   religious institutions are excluded stakeholders due to their divergent
 *   conceptions of dignity.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(dignified_death__autonomy_primary__base_d2, 0.52).
domain_priors:suppression_score(dignified_death__autonomy_primary__base_d2, 0.68).
domain_priors:theater_ratio(dignified_death__autonomy_primary__base_d2, 0.28).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__base_d2, extractiveness, 0.52).
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__base_d2, suppression_requirement, 0.68).
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__base_d2, theater_ratio, 0.28).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__base_d2, accessibility_collapse, 0.72).
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__base_d2, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(dignified_death__autonomy_primary__base_d2, tangled_rope).
narrative_ontology:human_readable(dignified_death__autonomy_primary__base_d2, "Autonomy Primary Dignified Death Constraint").
narrative_ontology:topic_domain(dignified_death__autonomy_primary__base_d2, "bioethics/medical_law/political_philosophy").

domain_priors:requires_active_enforcement(dignified_death__autonomy_primary__base_d2).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(dignified_death__autonomy_primary__base_d2, 'd4e23883-8da4-4f0d-97ea-5bfe0fbb1d6e').
narrative_ontology:cs_kernel_codification('d4e23883-8da4-4f0d-97ea-5bfe0fbb1d6e', formalized).
narrative_ontology:cs_authority_grounding('d4e23883-8da4-4f0d-97ea-5bfe0fbb1d6e', extraction).
narrative_ontology:cs_interpretation_layer_present('d4e23883-8da4-4f0d-97ea-5bfe0fbb1d6e').
narrative_ontology:cs_reading_relation('d4e23883-8da4-4f0d-97ea-5bfe0fbb1d6e', dignified_death__relational_autonomy__base_d2, influences).
narrative_ontology:cs_reading_relation('d4e23883-8da4-4f0d-97ea-5bfe0fbb1d6e', dignified_death__sanctity_primary__base_d2, forecloses).
narrative_ontology:cs_axiom('d4e23883-8da4-4f0d-97ea-5bfe0fbb1d6e', foundational, individual_authority_non_negotiable).
narrative_ontology:cs_axiom_status(individual_authority_non_negotiable, holdable).
narrative_ontology:cs_axiom_grounding('d4e23883-8da4-4f0d-97ea-5bfe0fbb1d6e', individual_authority_non_negotiable, deontological).
narrative_ontology:cs_axiom('d4e23883-8da4-4f0d-97ea-5bfe0fbb1d6e', foundational, suffering_defines_eligibility).
narrative_ontology:cs_axiom_status(suffering_defines_eligibility, holdable).
narrative_ontology:cs_axiom_grounding('d4e23883-8da4-4f0d-97ea-5bfe0fbb1d6e', suffering_defines_eligibility, empirically_contingent).
narrative_ontology:cs_reference_frame('d4e23883-8da4-4f0d-97ea-5bfe0fbb1d6e', patient_sovereignty_framework).
narrative_ontology:cs_drift_state('d4e23883-8da4-4f0d-97ea-5bfe0fbb1d6e', contemporary, gap(authority_erosion, substantial, false)).
narrative_ontology:cs_created_at('d4e23883-8da4-4f0d-97ea-5bfe0fbb1d6e', '').
narrative_ontology:cs_kernel_id(dignified_death__autonomy_primary__base_d2, dignified_death).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(dignified_death__autonomy_primary__base_d2, autonomous_patient).
narrative_ontology:constraint_victim(dignified_death__autonomy_primary__base_d2, denied_exit_patient).
narrative_ontology:constraint_victim(dignified_death__autonomy_primary__base_d2, prolonged_suffering_patient).
narrative_ontology:constraint_vindicates(dignified_death__autonomy_primary__base_d2, self_determination_principle).
narrative_ontology:constraint_vindicates(dignified_death__autonomy_primary__base_d2, bodily_integrity_norm).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Exercises final authority over timing and method of death when suffering becomes intolerable; seeks access to life-ending medications or procedures. Identity is constituted through self-governance and the refusal to endure prolonged suffering against will.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__base_d2, autonomous_patient, beneficiary,
    moderate, biographical, identity_locked, national).

% Suffers intolerably but is denied legal access to life-ending options due to state prohibition; endures prolonged suffering against their expressed will, often seeking illicit means or traveling to jurisdictions where permitted.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__base_d2, denied_exit_patient, payer,
    powerless, biographical, trapped, national).

% Continues living in severe distress due to lack of access, experiencing deterioration of dignity as defined by self-determination; may internalize the prohibition as moral failing rather than recognizing structural constraint.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__base_d2, prolonged_suffering_patient, payer,
    powerless, biographical, identity_locked, national).

% Administers eligibility assessments and gatekeeping protocols for life-ending interventions; bound by professional guidelines and legal risk, exercises discretion in interpreting suffering thresholds and consent validity.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__base_d2, medical_profession, agenda_setter,
    institutional, generational, constrained, national).

% Enacts and maintains prohibitions on assisted dying; derives political advantage from framing the issue as protecting vulnerable populations while suppressing exit options for suffering individuals.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__base_d2, state_legislature, agenda_setter,
    institutional, generational, trapped, national).

% Oppose assisted dying legalization on grounds that it devalues disabled lives and risks coercive pressures; their exclusion from the autonomy-primary framework stems from differing conceptualization of dignity and risk.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__base_d2, disability_advocacy_groups, excluded,
    organized, generational, constrained, national).

% Uphold sanctity-of-life doctrines that prohibit intentional life-termination; excluded from the autonomy-primary framework due to foundational disagreement on the source of dignity.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__base_d2, religious_institutions, excluded,
    institutional, generational, constrained, national).

% Analyze competing frameworks of dignity in end-of-life care; contribute to public discourse and policy debates without direct stake in the constraint's operation.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__base_d2, bioethics_scholars, observer,
    analytical, civilizational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(dignified_death__autonomy_primary__base_d2, autonomous_patient).
narrative_ontology:fixing_cost_class(dignified_death__autonomy_primary__base_d2, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Establishes a societal agreement that limits state interference in deeply personal medical decisions, coordinating around the principle that individuals closest to their suffering are best positioned to judge its intolerability.
% TRANSFER_FUNCTION: Transfers the legal authority to determine the timing and method of death from the state to the suffering individual, conditional on meeting eligibility criteria involving prognosis, consent capacity, and suffering assessment.
% ABSENT_VOICES: Disability advocacy groups and religious institutions would object if present; they argue that autonomy-based frameworks risk coercion and devalue lives perceived as burdensome, and are excluded due to fundamental disagreement on the basis of dignity.
% DISAPPEARANCE_RATIONALE: If state prohibitions on assisted dying vanished overnight, suffering individuals would gain immediate access to life-ending options in their home jurisdictions, reducing prolonged suffering against will; medical practice would shift toward patient-directed end-of-life planning, and disability/religious groups would mobilize to oppose the change as devaluing certain lives.
% FOUNDING_PROBLEM: Modern medical technology prolongs life beyond the point of meaningful recovery, creating situations where individuals endure intolerable suffering with no prospect of improvement, yet lack legal authority to end their lives on their own terms.
% FOUNDING_PROBLEM_CORROBORATION: Disability advocacy groups and palliative care specialists outside the autonomy-primary beneficiary set attest that the problem of prolonged suffering against will remains live, citing cases of refractory suffering and inadequate palliative access; international human rights bodies note ongoing suffering in jurisdictions where assisted dying remains prohibited.
narrative_ontology:disappearance_verdict(dignified_death__autonomy_primary__base_d2, world_rearranges).
narrative_ontology:founding_problem_status(dignified_death__autonomy_primary__base_d2, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(dignified_death__autonomy_primary__base_d2, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(dignified_death__autonomy_primary__base_d2, 'none', 1).
narrative_ontology:epsilon_provenance(dignified_death__autonomy_primary__base_d2, 0.52, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(dignified_death__autonomy_primary__base_d2_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(dignified_death__autonomy_primary__base_d2, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(dignified_death__autonomy_primary__base_d2_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate-high (0.52) because state prohibitions deny a core aspect of self-determination to suffering individuals, though some coordination benefit exists in preventing impulsive decisions. Suppression is higher (0.68) because maintaining the prohibition requires active enforcement against aid-in-dying and suppression of information about access methods. Theater ratio is low-moderate (0.28) as eligibility assessments and suffering evaluations involve genuine clinical judgment, though a growing share of enforcement activity defends the prohibition itself rather than patient safety. Measurements show a steady increase in both extractiveness and suppression over the interval, reflecting growing normalization of assisted dying access in some jurisdictions and persistent prohibition in others.
 *
 * PERSPECTIVAL GAP:
 *   From the autonomous_patient's perspective, the constraint is a coercive barrier to self-determination; from the medical profession's perspective, it is a necessary safeguard against coercion and abuse; from the state legislature's perspective, it is a protective measure for vulnerable populations. These divergent experiences arise from differing relationships to the constraint: the autonomous_patient seeks exit that is denied, while administrators benefit from maintaining the gatekeeping structure and face risks if they relax it.
 *
 * DIRECTIONALITY LOGIC:
 *   The autonomous_patient is the structural beneficiary (seeks to exercise final authority over death — d near beneficiary end). Denied_exit_patient and prolonged_suffering_patient are targets (bear costs of prohibited access — d near target end). Medical profession and state legislature are agenda_setters with constrained exit due to professional/legal risk and political advantage, respectively. Disability advocacy groups and religious institutions are excluded due to fundamental disagreement on dignity's basis. Bioethics scholars occupy an analytical seat with arbitrage-grade exit through discourse participation.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint suffers from mandatrophy as the original problem of prolonged suffering against will persists in jurisdictions where assisted dying remains prohibited, yet the prohibition itself endures due to institutional inertia, moral panic, and religious influence. The coordination function (self-determination in medical decisions) remains partially valid, but the extraction component (denying exit to suffering individuals) has become self-perpetuating, with administrators extracting professional authority and political advantage from maintaining the prohibition even as its justification weakens in light of growing evidence of safe implementation elsewhere.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    suffering_threshold_ambiguity,
    'What constitutes ''intolerable suffering'' sufficient to justify life-ending assistance, and who gets to define it?',
    'Longitudinal studies tracking patient-reported suffering metrics alongside clinical assessments in jurisdictions where assisted dying is legal, correlated with consent validity and procedural safeguards.',
    'If suffering thresholds are overly restrictive, the constraint extracts more autonomy than necessary; if too permissive, coordination benefits erode due to risk of coercion or impaired consent.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suffering_threshold_ambiguity, empirical, 'Ambiguity in defining the threshold for assisted dying eligibility').

omega_variable(
    institutional_capture_risk,
    'To what extent does the medical profession''s gatekeeping role constitute professional self-interest rather than patient protection?',
    'Comparative analysis of eligibility denial rates, procedural delays, and financial incentives tied to end-of-life care across jurisdictions with varying assisted dying laws.',
    'If gatekeeping primarily serves professional autonomy and financial interests rather than patient safety, the constraint''s extraction component is amplified and its coordination function degraded.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(institutional_capture_risk, conceptual, 'Whether medical gatekeeping serves patient protection or professional self-interest').

omega_variable(
    kernel_framing_underdetermination,
    'Does the dignity-in-self-determination framing adequately capture the complexity of end-of-life decision-making, or does it neglect relational and systemic factors?',
    'Comparative analysis of decision-making patterns in jurisdictions with autonomy-primary, relational-autonomy, and sanctity-primary frameworks, measuring outcomes such as decisional regret, family distress, and healthcare system burden.',
    'If the autonomy-primary framing neglects critical relational factors, it may over-extract autonomy by ignoring coercive pressures within families or care systems; if it adequately captures decision-making reality, its coordination function is justified.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_framing_underdetermination, conceptual, 'Whether the autonomy-primary kernel reading structurally omits relational and systemic dimensions of dignity').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(dignified_death__autonomy_primary__base_d2, 0, 50).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(dignified_death__autonomy_primary__base_d2_tr_t0, dignified_death__autonomy_primary__base_d2, theater_ratio, 0, 0.18).
narrative_ontology:measurement(dignified_death__autonomy_primary__base_d2_tr_t10, dignified_death__autonomy_primary__base_d2, theater_ratio, 10, 0.2).
narrative_ontology:measurement(dignified_death__autonomy_primary__base_d2_tr_t20, dignified_death__autonomy_primary__base_d2, theater_ratio, 20, 0.23).
narrative_ontology:measurement(dignified_death__autonomy_primary__base_d2_tr_t30, dignified_death__autonomy_primary__base_d2, theater_ratio, 30, 0.25).
narrative_ontology:measurement(dignified_death__autonomy_primary__base_d2_tr_t40, dignified_death__autonomy_primary__base_d2, theater_ratio, 40, 0.27).
narrative_ontology:measurement(dignified_death__autonomy_primary__base_d2_tr_t50, dignified_death__autonomy_primary__base_d2, theater_ratio, 50, 0.28).

% Extraction over time
narrative_ontology:measurement(dignified_death__autonomy_primary__base_d2_be_t0, dignified_death__autonomy_primary__base_d2, base_extractiveness, 0, 0.35).
narrative_ontology:measurement(dignified_death__autonomy_primary__base_d2_be_t10, dignified_death__autonomy_primary__base_d2, base_extractiveness, 10, 0.4).
narrative_ontology:measurement(dignified_death__autonomy_primary__base_d2_be_t20, dignified_death__autonomy_primary__base_d2, base_extractiveness, 20, 0.45).
narrative_ontology:measurement(dignified_death__autonomy_primary__base_d2_be_t30, dignified_death__autonomy_primary__base_d2, base_extractiveness, 30, 0.48).
narrative_ontology:measurement(dignified_death__autonomy_primary__base_d2_be_t40, dignified_death__autonomy_primary__base_d2, base_extractiveness, 40, 0.5).
narrative_ontology:measurement(dignified_death__autonomy_primary__base_d2_be_t50, dignified_death__autonomy_primary__base_d2, base_extractiveness, 50, 0.52).

% Suppression requirement over time
narrative_ontology:measurement(dignified_death__autonomy_primary__base_d2_su_t0, dignified_death__autonomy_primary__base_d2, suppression_requirement, 0, 0.5).
narrative_ontology:measurement(dignified_death__autonomy_primary__base_d2_su_t10, dignified_death__autonomy_primary__base_d2, suppression_requirement, 10, 0.53).
narrative_ontology:measurement(dignified_death__autonomy_primary__base_d2_su_t20, dignified_death__autonomy_primary__base_d2, suppression_requirement, 20, 0.56).
narrative_ontology:measurement(dignified_death__autonomy_primary__base_d2_su_t30, dignified_death__autonomy_primary__base_d2, suppression_requirement, 30, 0.59).
narrative_ontology:measurement(dignified_death__autonomy_primary__base_d2_su_t40, dignified_death__autonomy_primary__base_d2, suppression_requirement, 40, 0.63).
narrative_ontology:measurement(dignified_death__autonomy_primary__base_d2_su_t50, dignified_death__autonomy_primary__base_d2, suppression_requirement, 50, 0.68).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(dignified_death__autonomy_primary__base_d2, identity_coordination).
narrative_ontology:boltzmann_floor_override(dignified_death__autonomy_primary__base_d2, 0.08).
narrative_ontology:affects_constraint(dignified_death__autonomy_primary__base_d2, dignified_death__relational_autonomy__base_d2).
narrative_ontology:affects_constraint(dignified_death__autonomy_primary__base_d2, dignified_death__sanctity_primary__base_d2).

% DUAL FORMULATION NOTE:
% This constraint forms a kernel family with the relational_autonomy and sanctity_primary readings of dignified_death. The autonomy-primacy reading structurally differs by centering individual authority as non-negotiable, while the relational-autonomy reading distributes decision-making across patient-family-clinician triad and the sanctity-primary reading grounds dignity in life's intrinsic value. All three readings share the referent of state prohibitions on assisted dying but assign different structural roles to beneficiaries and victims based on their foundational premises about dignity.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

% ============================================================================
% CONSTRAINT STORY: dignified_death__autonomy_primary__mben_d1
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_dignified_death__autonomy_primary__mben_d1, []).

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
 *   constraint_id: dignified_death__autonomy_primary__mben_d1
 *   human_readable: Autonomy Primary: Dignity in Self-Determination of Death
 *   domain: bioethics/medical_law/political_philosophy
 *
 * SUMMARY:
 *   This constraint story represents the autonomy_primary reading of the
 *   dignified_death kernel: dignity resides in self-determination, and the
 *   suffering individual has final authority over timing and method of death.
 *   The constraint operates through medical and legal gatekeeping that
 *   determines eligibility for self-determined death. The Vetterlein
 *   Custodial Trust is documented as the principal beneficiary, collecting
 *   surplus from the arrangement (e.g., via delayed death or procedural fees)
 *   without bearing costs. The autonomous agent benefits from unobstructed
 *   self-determination, while the denied_exit_individual bears the cost of
 *   prolonged suffering against will. Medical and legal gatekeepers serve as
 *   agenda_setters, administering eligibility criteria. The founding problem
 *   of unclear end-of-life authority remains live, particularly for those
 *   denied exit.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(dignified_death__autonomy_primary__mben_d1, 0.52).
domain_priors:suppression_score(dignified_death__autonomy_primary__mben_d1, 0.68).
domain_priors:theater_ratio(dignified_death__autonomy_primary__mben_d1, 0.41).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__mben_d1, extractiveness, 0.52).
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__mben_d1, suppression_requirement, 0.68).
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__mben_d1, theater_ratio, 0.41).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__mben_d1, accessibility_collapse, 0.72).
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__mben_d1, resistance, 0.58).

% --- Constraint claim ---
narrative_ontology:constraint_claim(dignified_death__autonomy_primary__mben_d1, tangled_rope).
narrative_ontology:human_readable(dignified_death__autonomy_primary__mben_d1, "Autonomy Primary: Dignity in Self-Determination of Death").
narrative_ontology:topic_domain(dignified_death__autonomy_primary__mben_d1, "bioethics/medical_law/political_philosophy").

domain_priors:requires_active_enforcement(dignified_death__autonomy_primary__mben_d1).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(dignified_death__autonomy_primary__mben_d1, '0e427bda-b94b-4404-9685-dd9fc7afe8fc').
narrative_ontology:cs_kernel_codification('0e427bda-b94b-4404-9685-dd9fc7afe8fc', formalized).
narrative_ontology:cs_authority_grounding('0e427bda-b94b-4404-9685-dd9fc7afe8fc', lineage).
narrative_ontology:cs_interpretation_layer_present('0e427bda-b94b-4404-9685-dd9fc7afe8fc').
narrative_ontology:cs_reading_relation('0e427bda-b94b-4404-9685-dd9fc7afe8fc', dignified_death__sanctity_primary__mben_d1, forecloses).
narrative_ontology:cs_reading_relation('0e427bda-b94b-4404-9685-dd9fc7afe8fc', dignified_death__relational_autonomy__mben_d1, influences).
narrative_ontology:cs_axiom('0e427bda-b94b-4404-9685-dd9fc7afe8fc', foundational, suffering_individual_final_authority_over_death).
narrative_ontology:cs_axiom_status(suffering_individual_final_authority_over_death, holdable).
narrative_ontology:cs_axiom_grounding('0e427bda-b94b-4404-9685-dd9fc7afe8fc', suffering_individual_final_authority_over_death, deontological).
narrative_ontology:cs_axiom('0e427bda-b94b-4404-9685-dd9fc7afe8fc', secondary, eligibility_criteria_as_coordination_function).
narrative_ontology:cs_axiom_status(eligibility_criteria_as_coordination_function, holdable).
narrative_ontology:cs_axiom_grounding('0e427bda-b94b-4404-9685-dd9fc7afe8fc', eligibility_criteria_as_coordination_function, instrumental).
narrative_ontology:cs_created_at('0e427bda-b94b-4404-9685-dd9fc7afe8fc', '').
narrative_ontology:cs_kernel_id(dignified_death__autonomy_primary__mben_d1, dignified_death).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(dignified_death__autonomy_primary__mben_d1, autonomous_agent).
narrative_ontology:constraint_victim(dignified_death__autonomy_primary__mben_d1, denied_exit_individual).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(dignified_death__autonomy_primary__mben_d1, vetterlein_custodial_trust).
narrative_ontology:constraint_vindicates(dignified_death__autonomy_primary__mben_d1, self_determination_as_dignity).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The suffering individual who exercises final authority over timing and method of death; benefits from unobstructed self-determination and bears no direct costs from the constraint's operation.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__mben_d1, autonomous_agent, beneficiary,
    powerful, biographical, arbitrage, national).

% The suffering individual whose request for self-determined death is denied by medical or legal gatekeepers; bears prolonged suffering against will as the cost of the constraint's enforcement.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__mben_d1, denied_exit_individual, payer,
    powerless, biographical, trapped, national).

% Collects the arrangement's surplus (e.g., from delayed death, resource allocation, or procedural fees) without bearing any of the arrangement's costs; documented principal beneficiary of the constraint.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__mben_d1, vetterlein_custodial_trust, beneficiary,
    organized, generational, arbitrage, national).

% Physicians, ethics committees, and legal authorities who administer eligibility criteria and gate access to self-determined death; enforce the constraint through procedural and substantive barriers.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__mben_d1, medical_legal_gatekeepers, agenda_setter,
    institutional, generational, constrained, national).

% Monitor population-level trends in end-of-life decisions and assess whether the constraint balances individual autonomy with societal interests in preventing abuse or slippery slopes.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__mben_d1, public_health_authorities, observer,
    institutional, generational, analytical, national).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a socially recognized framework for determining when and how death may be self-directed, reducing ambiguity and conflict in end-of-life decision-making.
% TRANSFER_FUNCTION: Moves authority over timing and method of death from medical and legal institutions to the suffering individual, contingent on meeting eligibility criteria; when denied, transfers the burden of prolonged suffering to the individual.
% ABSENT_VOICES: Those denied exit (suffering prolonged against will) would object if present; they are excluded from deliberations by gatekeeping criteria that deem their suffering insufficient or their capacity compromised.
% DISAPPEARANCE_RATIONALE: If the constraint vanished overnight, suffering individuals would gain unmediated authority over timing and method of death, leading to immediate shifts in end-of-life practice, potential increases in self-determined deaths, and reallocation of end-of-life resources currently managed under gatekeeping protocols.
% FOUNDING_PROBLEM: Early medical practice lacked clear authority for end-of-life decisions, leading to prolonged suffering, family-clinician conflict, and inconsistent application of life-sustaining treatment withdrawal.
% FOUNDING_PROBLEM_CORROBORATION: Disability rights advocates and palliative care specialists outside the beneficiary set attest that the founding_problem_corroboration: the founding problem of unclear end-of-life authority remains live for those whose suffering is prolonged against will or whose autonomy is overridden by substituted judgment.
narrative_ontology:disappearance_verdict(dignified_death__autonomy_primary__mben_d1, world_rearranges).
narrative_ontology:founding_problem_status(dignified_death__autonomy_primary__mben_d1, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(dignified_death__autonomy_primary__mben_d1, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(dignified_death__autonomy_primary__mben_d1, 'none', 1).
narrative_ontology:epsilon_provenance(dignified_death__autonomy_primary__mben_d1, 0.52, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(dignified_death__autonomy_primary__mben_d1_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(dignified_death__autonomy_primary__mben_d1, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(dignified_death__autonomy_primary__mben_d1_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate-high (0.52) because denial of exit imposes significant costs (prolonged suffering) on the denied_exit_individual, while the autonomous agent gains substantial benefit. Suppression is higher (0.68) because persistence depends on actively enforcing eligibility criteria and suppressing exits through medical and legal gatekeeping. Theater ratio is moderate (0.41), reflecting that while eligibility assessment has a genuine coordination function (reducing ambiguity), a significant share of gatekeeping activity serves to maintain institutional control rather than prevent abuse. Measurements were taken on a shared time grid (T=0,5,10,15,20) to ensure alignment for drift detection.
 *
 * PERSPECTIVAL GAP:
 *   From the autonomous agent's seat, the constraint enables self-determination and reduces decisional ambiguity — a coordination function. From the denied_exit_individual's seat, the same structure enforces prolonged suffering against will — asymmetric extraction. From the gatekeepers' seat, the constraint is administered but not directly profited from, creating a mixed experience. The engine computes these divergent experiences from the declared structural data.
 *
 * DIRECTIONALITY LOGIC:
 *   The autonomous agent is the structural beneficiary (d near 0.0): they gain authority over death timing/method and bear no direct costs. The denied_exit_individual is the structural target (d near 1.0): they bear the cost of prolonged suffering when exit is denied. The Vetterlein Custodial Trust benefits structurally (d near 0.0) via surplus collection without cost-bearing. Medical/legal gatekeepers are agenda_setters with constrained exit (d ~0.5): they administer the constraint but do not directly collect its gains. Public health authorities are analytical observers (d=0.5).
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint does not exhibit mandatrophy: the coordination function (reducing ambiguity in end-of-life decisions) remains relevant, and the arrangement persists due to its perceived necessity in balancing autonomy with safeguards, not institutional inertia alone. The Vetterlein Custodial Trust's benefit extraction is active and ongoing, not theatrical maintenance of an atrophied function.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    vetterlein_trust_extraction_mechanism,
    'By what specific mechanism does the Vetterlein Custodial Trust extract surplus from the dignified_death constraint, and does this extraction constitute coordinated cost-bearing or pure rent collection?',
    'Forensic accounting of trust finances linked to end-of-life decisions: trace flows from delayed death, procedural fees, or resource allocation to trust surplus, and determine whether any corresponding cost-bearing occurs.',
    'If the trust extracts surplus without bearing costs, it confirms asymmetric extraction where a third party benefits from the constraint''s operation. If cost-bearing is demonstrated, the extraction may be reinterpreted as coordinated cost-sharing.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(vetterlein_trust_extraction_mechanism, empirical, 'Whether the Vetterlein Custodial Trust''s benefit arises from extraction or coordinated cost-bearing.').

omega_variable(
    autonomy_sanctity_foreclosure,
    'Does the autonomy_primary reading''s core premise (suffering individual has final authority over timing and method of death) logically foreclose the sanctity_primary reading''s core premise (intentional life-termination violates transcendent moral law) within any single ethical or legal framework?',
    'Normative analysis of whether a framework can simultaneously hold both: (1) individual final authority over death timing/method, and (2) transcendent prohibition on intentional life-termination. If no such framework exists, foreclosure is confirmed.',
    'If foreclosed, the two readings represent mutually exclusive foundations for end-of-life authority, requiring separate constraint stories. If not foreclosed, a hybrid framework might accommodate both, though this would challenge the kernel decomposition.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(autonomy_sanctity_foreclosure, conceptual, 'Logical foreclosure between autonomy_primary and sanctity_primary readings of the dignified_death kernel.').

omega_variable(
    relational_vs_individual_authority,
    'In contexts where relational_autonomy and autonomy_primary readings conflict (e.g., patient wishes to die but family opposes), which structural element determines which reading governs in practice, and is this determinative element stable across jurisdictions?',
    'Comparative legal analysis of jurisdictions recognizing either or both readings: map conflict resolution rules (e.g., patient veto, family consensus, physician mediation) and assess whether the determinative element (e.g., legal primacy of patient wishes) is stable or varies with cultural/religious context.',
    'If the determinative element is stable (e.g., patient wishes always prevail), autonomy_primary may dominate in practice despite relational_autonomy''s theoretical presence. If variable, the kernel decomposition may need to reflect contextual dominance rather than pure structural difference.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(relational_vs_individual_authority, conceptual, 'Whether the structural determinant of authority in patient-family-clinician conflicts is stable across jurisdictions.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(dignified_death__autonomy_primary__mben_d1, 0, 20).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(dign_tr_t0, dignified_death__autonomy_primary__mben_d1, theater_ratio, 0, 0.28).
narrative_ontology:measurement(dign_tr_t5, dignified_death__autonomy_primary__mben_d1, theater_ratio, 5, 0.32).
narrative_ontology:measurement(dign_tr_t10, dignified_death__autonomy_primary__mben_d1, theater_ratio, 10, 0.36).
narrative_ontology:measurement(dign_tr_t15, dignified_death__autonomy_primary__mben_d1, theater_ratio, 15, 0.39).
narrative_ontology:measurement(dign_tr_t20, dignified_death__autonomy_primary__mben_d1, theater_ratio, 20, 0.41).

% Extraction over time
narrative_ontology:measurement(dign_be_t0, dignified_death__autonomy_primary__mben_d1, base_extractiveness, 0, 0.38).
narrative_ontology:measurement(dign_be_t5, dignified_death__autonomy_primary__mben_d1, base_extractiveness, 5, 0.42).
narrative_ontology:measurement(dign_be_t10, dignified_death__autonomy_primary__mben_d1, base_extractiveness, 10, 0.47).
narrative_ontology:measurement(dign_be_t15, dignified_death__autonomy_primary__mben_d1, base_extractiveness, 15, 0.5).
narrative_ontology:measurement(dign_be_t20, dignified_death__autonomy_primary__mben_d1, base_extractiveness, 20, 0.52).

% Suppression requirement over time
narrative_ontology:measurement(dign_su_t0, dignified_death__autonomy_primary__mben_d1, suppression_requirement, 0, 0.5).
narrative_ontology:measurement(dign_su_t5, dignified_death__autonomy_primary__mben_d1, suppression_requirement, 5, 0.54).
narrative_ontology:measurement(dign_su_t10, dignified_death__autonomy_primary__mben_d1, suppression_requirement, 10, 0.59).
narrative_ontology:measurement(dign_su_t15, dignified_death__autonomy_primary__mben_d1, suppression_requirement, 15, 0.63).
narrative_ontology:measurement(dign_su_t20, dignified_death__autonomy_primary__mben_d1, suppression_requirement, 20, 0.68).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

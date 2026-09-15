% ============================================================================
% CONSTRAINT STORY: dignified_death__autonomy_primary__mben_d2
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_dignified_death__autonomy_primary__mben_d2, []).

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
 *   constraint_id: dignified_death__autonomy_primary__mben_d2
 *   human_readable: Dignified Death via Autonomy Primary
 *   domain: bioethics/medical_law/political_philosophy
 *
 * SUMMARY:
 *   This constraint story represents the autonomy-primary reading of the
 *   dignified death kernel, where dignity resides in self-determination and
 *   the suffering individual holds final authority over timing and method of
 *   death. The arrangement coordinates end-of-life decision-making but
 *   entangles this coordination with medical gatekeeping and eligibility
 *   criteria that enable extraction by the Vetterlein Custodial Trust. The
 *   suffering individual benefits from the norm's recognition of their
 *   authority but becomes a victim when denied exit due to restrictive
 *   criteria, while the trust collects surplus without bearing costs. Medical
 *   gatekeepers bear administrative and legal costs in enforcing the
 *   framework.
 *
 * KEY AGENTS:
 *   - autonomous_agent: Primary target (powerless/identity_locked) — bears extraction when denied exit
 *   - vetterlein_custodial_trust: Primary beneficiary (institutional/constrained) — collects surplus without bearing costs
 *   - medical_gatekeepers: Secondary actor (organized/constrained) — bears costs of enforcement
 *   - suffering_individuals_denied_exit: Primary victim (powerless/trapped) — bears full costs of constraint operation
 *   - relational_autonomy_advocates: Excluded actor (moderate/mobile) — would object but lacks structural access
 *   - sanctity_primary_proponents: Excluded actor (organized/mobile) — would object but excluded from framework
 *   - policy_analysts: Analytical observer — sees full structure
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(dignified_death__autonomy_primary__mben_d2, 0.55).
domain_priors:suppression_score(dignified_death__autonomy_primary__mben_d2, 0.7).
domain_priors:theater_ratio(dignified_death__autonomy_primary__mben_d2, 0.25).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__mben_d2, extractiveness, 0.55).
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__mben_d2, suppression_requirement, 0.7).
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__mben_d2, theater_ratio, 0.25).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__mben_d2, accessibility_collapse, 0.8).
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__mben_d2, resistance, 0.4).

% --- Constraint claim ---
narrative_ontology:constraint_claim(dignified_death__autonomy_primary__mben_d2, tangled_rope).
narrative_ontology:human_readable(dignified_death__autonomy_primary__mben_d2, "Dignified Death via Autonomy Primary").
narrative_ontology:topic_domain(dignified_death__autonomy_primary__mben_d2, "bioethics/medical_law/political_philosophy").

domain_priors:requires_active_enforcement(dignified_death__autonomy_primary__mben_d2).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(dignified_death__autonomy_primary__mben_d2, 'dc8662c0-ed13-4b80-a7ac-6421d27ff975').
narrative_ontology:cs_kernel_codification('dc8662c0-ed13-4b80-a7ac-6421d27ff975', formalized).
narrative_ontology:cs_authority_grounding('dc8662c0-ed13-4b80-a7ac-6421d27ff975', lineage).
narrative_ontology:cs_interpretation_layer_present('dc8662c0-ed13-4b80-a7ac-6421d27ff975').
narrative_ontology:cs_reading_relation('dc8662c0-ed13-4b80-a7ac-6421d27ff975', dignified_death__sanctity_primary__mben_d2, forecloses).
narrative_ontology:cs_reading_relation('dc8662c0-ed13-4b80-a7ac-6421d27ff975', dignified_death__relational_autonomy__mben_d2, influences).
narrative_ontology:cs_axiom('dc8662c0-ed13-4b80-a7ac-6421d27ff975', foundational, self_determination_final_authority_over_death).
narrative_ontology:cs_axiom_status(self_determination_final_authority_over_death, holdable).
narrative_ontology:cs_axiom_grounding('dc8662c0-ed13-4b80-a7ac-6421d27ff975', self_determination_final_authority_over_death, deontological).
narrative_ontology:cs_axiom('dc8662c0-ed13-4b80-a7ac-6421d27ff975', foundational, suffering_individual_holds_veto_power).
narrative_ontology:cs_axiom_status(suffering_individual_holds_veto_power, holdable).
narrative_ontology:cs_axiom_grounding('dc8662c0-ed13-4b80-a7ac-6421d27ff975', suffering_individual_holds_veto_power, deontological).
narrative_ontology:cs_reference_frame('dc8662c0-ed13-4b80-a7ac-6421d27ff975', autonomy_as_inherent_dignity).
narrative_ontology:cs_drift_state('dc8662c0-ed13-4b80-a7ac-6421d27ff975', contemporary_bioethics_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('dc8662c0-ed13-4b80-a7ac-6421d27ff975', '2026-06-12T10:30:00Z').
narrative_ontology:cs_kernel_id(dignified_death__autonomy_primary__mben_d2, dignified_death).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(dignified_death__autonomy_primary__mben_d2, vetterlein_custodial_trust).
narrative_ontology:constraint_victim(dignified_death__autonomy_primary__mben_d2, suffering_individuals_denied_exit).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(dignified_death__autonomy_primary__mben_d2, autonomous_agent).
narrative_ontology:constraint_victim(dignified_death__autonomy_primary__mben_d2, medical_gatekeepers).
narrative_ontology:constraint_vindicates(dignified_death__autonomy_primary__mben_d2, self_determination_as_dignity).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The suffering individual who seeks self-determination over timing and method of death; benefits from the norm's recognition of their authority but bears costs when medical gatekeeping blocks exit.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__mben_d2, autonomous_agent, beneficiary,
    powerless, biographical, identity_locked, national).

% Collects surplus from the arrangement (e.g., endowment funds, managed assets) without bearing direct costs of the constraint; administers eligibility criteria and gatekeeping functions that sustain the autonomy norm while extracting rents.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__mben_d2, vetterlein_custodial_trust, agenda_setter,
    institutional, generational, constrained, national).

% Clinicians and institutions enforcing eligibility criteria, waiting periods, and procedural safeguards; bear administrative and legal costs while facilitating the autonomy norm's operation.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__mben_d2, medical_gatekeepers, payer,
    organized, biographical, constrained, national).

% Individuals whose requests for self-determined death are denied due to restrictive eligibility criteria, prolonged suffering against their will, and bearing the full cost of the constraint's operation.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__mben_d2, suffering_individuals_denied_exit, payer,
    powerless, biographical, trapped, national).

% Scholars and practitioners who argue dignity emerges from relational context and decision authority should be distributed across patient-family-clinician triad; structurally excluded from the autonomy-primary framework's dominance.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__mben_d2, relational_autonomy_advocates, excluded,
    moderate, biographical, mobile, national).

% Those who hold dignity resides in life's intrinsic value and intentional life-termination violates transcendent moral law; excluded from the autonomy-primary kernel's operative framework.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__mben_d2, sanctity_primary_proponents, excluded,
    organized, biographical, mobile, national).

% Researchers evaluating the autonomy norm's operation, eligibility criteria, and extraction patterns without direct stake in the arrangement.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__mben_d2, policy_analysts, observer,
    analytical, generational, analytical, national).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Establishes a societal framework for recognizing self-determination in end-of-life decisions, resolving coordination problems around conflicting values, legal uncertainty, and inconsistent medical practice.
% TRANSFER_FUNCTION: Moves decision authority from medical institutions and family to the suffering individual, while channeling surplus resources (e.g., reduced end-of-life care costs, managed assets) to the Vetterlein Custodial Trust.
% ABSENT_VOICES: Those advocating relational autonomy or sanctity-of-life perspectives would object if present; they are excluded from the autonomy-primary framework's dominance and lack institutional access to shape eligibility criteria.
% DISAPPEARANCE_RATIONALE: If the autonomy norm vanished overnight, medical gatekeeping would revert to paternalistic models, suffering individuals would lose legal authority over timing and method of death, and the Vetterlein Custodial Trust would lose its surplus stream as end-of-life care consumption rebounds.
% FOUNDING_PROBLEM: Early biomedical ethics lacked consistent frameworks for end-of-life decision-making, leading to paternalistic overrides, legal ambiguity, and inconsistent state approaches to physician-assisted dying.
% FOUNDING_PROBLEM_CORROBORATION: Disability rights advocacy groups and palliative care associations attest the founding problem remains live, citing ongoing coercive practices and inconsistent access; independent bioethics commissions and cross-jurisdictional legal analyses from outside the benefiting parties support the continued relevance of the founding problem.
narrative_ontology:disappearance_verdict(dignified_death__autonomy_primary__mben_d2, world_rearranges).
narrative_ontology:founding_problem_status(dignified_death__autonomy_primary__mben_d2, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(dignified_death__autonomy_primary__mben_d2, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(dignified_death__autonomy_primary__mben_d2, 'none', 1).
narrative_ontology:epsilon_provenance(dignified_death__autonomy_primary__mben_d2, 0.55, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(dignified_death__autonomy_primary__mben_d2_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(dignified_death__autonomy_primary__mben_d2, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(dignified_death__autonomy_primary__mben_d2_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is moderate-high (0.55) due to the trust's surplus collection and gatekeepers' cost-bearing; suppression is high (0.70) because eligibility criteria actively restrict exit options for suffering individuals; theater ratio is low-moderate (0.25) as the autonomy norm has real coordination function but gatekeeping includes performative compliance; accessibility collapse is high (0.80) as the framework strongly shapes end-of-life options once understood; resistance is moderate (0.40) from excluded advocacy groups and denied individuals.
 *
 * PERSPECTIVAL GAP:
 *   From the autonomous_agent's position, the arrangement is a hard-won recognition of self-determination that coordinates societal response; from the suffering_individuals_denied_exit's position, the same structure operates as prolonged suffering against will due to gatekeeping; from the vetterlein_custodial_trust's position, the constraint is a steady source of surplus collection with minimal cost bearing. The engine computes this divergence from structural data — the autonomy norm's recognition creates beneficiary potential, but gatekeeping and eligibility criteria convert it to extraction for those denied exit.
 *
 * DIRECTIONALITY LOGIC:
 *   The autonomous_agent and suffering_individuals_denied_exit are targets (high d) due to bearing costs when exit is blocked; the vetterlein_custodial_trust is beneficiary (low d) as it collects surplus without costs; medical_gatekeepers are symmetric (d ~0.5) as they bear costs but also facilitate the norm's operation. Exit options drive directionality: identity_locked for the autonomous_agent (professional/religious identity fused with self-determination ethic) increases their d despite beneficiary role; trapped for denied exit maximizes d; constrained for gatekeepers and trust moderates d.
 *
 * MANDATROPHY ANALYSIS:
 *   The autonomy norm began as a genuine coordination solution to paternalistic override and legal ambiguity but has become entangled with gatekeeping that enables surplus extraction by the Vetterlein Custodial Trust. The mandatrophy is resolved by recognizing that while the coordination function (self-determination framework) remains valuable, the extraction component (trust surplus collection via restrictive criteria) has layered onto the coordination, making it a Tangled Rope rather than pure coordination (Rope) or pure extraction (Snare). This prevents mislabeling the constraint as either pure coordination (ignoring extraction) or pure extraction (ignoring coordination).
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    vetterlein_surplus_source,
    'What specific mechanisms generate the surplus collected by the Vetterlein Custodial Trust (e.g., reduced end-of-life care costs, managed assets, or other flows)?',
    'Forensic accounting of trust flows linked to autonomy-norm admissions, or independent audit of asset accumulation timing relative to eligibility criteria changes.',
    'If surplus derives primarily from gatekeeping-induced cost shifting (e.g., longer institutional stays due to delays), extraction is higher; if from independent asset management, extraction is lower and more separable from the coordination function.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(vetterlein_surplus_source, empirical, 'Source of the Vetterlein Custodial Trust''s surplus collection').

omega_variable(
    identity_lock_vs_mobile_exit,
    'Is the autonomous_agent''s identity_locked exit option accurate, or do they possess latent mobility (e.g., jurisdiction shopping, underground networks) that would reduce their effective directionality?',
    'Longitudinal tracking of actual exit behaviors among autonomy-seekers across jurisdictions with varying eligibility criteria, or analysis of cross-border movement patterns.',
    'If latent mobility exists, the autonomous_agent''s effective directionality decreases, reducing their extraction burden and weakening the identity-lock derivation; if truly identity-locked, their high d stands and extraction burden remains concentrated on them.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(identity_lock_vs_mobile_exit, conceptual, 'Whether the autonomous_agent is truly identity-locked or possesses latent exit mobility').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(dignified_death__autonomy_primary__mben_d2, 0, 20).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(dignified_death__autonomy_primary__mben_d2_tr_t0, dignified_death__autonomy_primary__mben_d2, theater_ratio, 0, 0.15).
narrative_ontology:measurement(dignified_death__autonomy_primary__mben_d2_tr_t5, dignified_death__autonomy_primary__mben_d2, theater_ratio, 5, 0.18).
narrative_ontology:measurement(dignified_death__autonomy_primary__mben_d2_tr_t10, dignified_death__autonomy_primary__mben_d2, theater_ratio, 10, 0.2).
narrative_ontology:measurement(dignified_death__autonomy_primary__mben_d2_tr_t15, dignified_death__autonomy_primary__mben_d2, theater_ratio, 15, 0.23).
narrative_ontology:measurement(dignified_death__autonomy_primary__mben_d2_tr_t20, dignified_death__autonomy_primary__mben_d2, theater_ratio, 20, 0.25).

% Extraction over time
narrative_ontology:measurement(dignified_death__autonomy_primary__mben_d2_be_t0, dignified_death__autonomy_primary__mben_d2, base_extractiveness, 0, 0.4).
narrative_ontology:measurement(dignified_death__autonomy_primary__mben_d2_be_t5, dignified_death__autonomy_primary__mben_d2, base_extractiveness, 5, 0.45).
narrative_ontology:measurement(dignified_death__autonomy_primary__mben_d2_be_t10, dignified_death__autonomy_primary__mben_d2, base_extractiveness, 10, 0.5).
narrative_ontology:measurement(dignified_death__autonomy_primary__mben_d2_be_t15, dignified_death__autonomy_primary__mben_d2, base_extractiveness, 15, 0.53).
narrative_ontology:measurement(dignified_death__autonomy_primary__mben_d2_be_t20, dignified_death__autonomy_primary__mben_d2, base_extractiveness, 20, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(dignified_death__autonomy_primary__mben_d2_su_t0, dignified_death__autonomy_primary__mben_d2, suppression_requirement, 0, 0.55).
narrative_ontology:measurement(dignified_death__autonomy_primary__mben_d2_su_t5, dignified_death__autonomy_primary__mben_d2, suppression_requirement, 5, 0.6).
narrative_ontology:measurement(dignified_death__autonomy_primary__mben_d2_su_t10, dignified_death__autonomy_primary__mben_d2, suppression_requirement, 10, 0.63).
narrative_ontology:measurement(dignified_death__autonomy_primary__mben_d2_su_t15, dignified_death__autonomy_primary__mben_d2, suppression_requirement, 15, 0.67).
narrative_ontology:measurement(dignified_death__autonomy_primary__mben_d2_su_t20, dignified_death__autonomy_primary__mben_d2, suppression_requirement, 20, 0.7).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

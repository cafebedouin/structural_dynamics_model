% ============================================================================
% CONSTRAINT STORY: dignified_death__autonomy_primary__msun_d2
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_dignified_death__autonomy_primary__msun_d2, []).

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
 *   constraint_id: dignified_death__autonomy_primary__msun_d2
 *   human_readable: Autonomy-Primary Dignified Death Framework
 *   domain: bioethics/medical_law
 *
 * SUMMARY:
 *   This constraint story models the autonomy-primary reading of dignified
 *   death, where dignity resides in self-determination and the suffering
 *   individual has final authority over timing and method of death. The
 *   framework balances individual autonomy with medical gatekeeping to
 *   prevent coercion, creating a structure that coordinates access to
 *   assisted dying while extracting compliance costs from those denied exit.
 *   The sunset clause (expiry 2031) reflects the provisional nature of the
 *   legal settlement, subject to renewal based on ongoing societal
 *   evaluation.
 *
 * KEY AGENTS:
 *   - autonomous_patient: Primary beneficiary (moderate power/constrained exit) — gains self-determination authority
 *   - denied_exit_patient: Primary victim (powerless power/trapped exit) — bears costs of unwanted suffering
 *   - medical_gatekeeper: Agenda-setter (institutional power/constrained exit) — administers eligibility and enforces constraints
 *   - family_member: Excluded stakeholder (moderate power/constrained exit) — lacks formal decision authority
 *   - legislative_body: Observer (institutional power/analytical exit) — monitors and evaluates the framework
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(dignified_death__autonomy_primary__msun_d2, 0.52).
domain_priors:suppression_score(dignified_death__autonomy_primary__msun_d2, 0.68).
domain_priors:theater_ratio(dignified_death__autonomy_primary__msun_d2, 0.28).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__msun_d2, extractiveness, 0.52).
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__msun_d2, suppression_requirement, 0.68).
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__msun_d2, theater_ratio, 0.28).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__msun_d2, accessibility_collapse, 0.72).
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__msun_d2, resistance, 0.41).

% --- Constraint claim ---
narrative_ontology:constraint_claim(dignified_death__autonomy_primary__msun_d2, tangled_rope).
narrative_ontology:human_readable(dignified_death__autonomy_primary__msun_d2, "Autonomy-Primary Dignified Death Framework").
narrative_ontology:topic_domain(dignified_death__autonomy_primary__msun_d2, "bioethics/medical_law").

domain_priors:requires_active_enforcement(dignified_death__autonomy_primary__msun_d2).
narrative_ontology:has_sunset_clause(dignified_death__autonomy_primary__msun_d2).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(dignified_death__autonomy_primary__msun_d2, 'b6e67d06-74c0-4b13-b8f6-820f6ae716df').
narrative_ontology:cs_kernel_codification('b6e67d06-74c0-4b13-b8f6-820f6ae716df', formalized).
narrative_ontology:cs_authority_grounding('b6e67d06-74c0-4b13-b8f6-820f6ae716df', extraction).
narrative_ontology:cs_interpretation_layer_present('b6e67d06-74c0-4b13-b8f6-820f6ae716df').
narrative_ontology:cs_reading_relation('b6e67d06-74c0-4b13-b8f6-820f6ae716df', dignified_death__sanctity_primary__msun_d2, forecloses).
narrative_ontology:cs_reading_relation('b6e67d06-74c0-4b13-b8f6-820f6ae716df', dignified_death__relational_autonomy__msun_d2, influences).
narrative_ontology:cs_axiom('b6e67d06-74c0-4b13-b8f6-820f6ae716df', foundational, self_determination_as_dignity).
narrative_ontology:cs_axiom_status(self_determination_as_dignity, holdable).
narrative_ontology:cs_axiom_grounding('b6e67d06-74c0-4b13-b8f6-820f6ae716df', self_determination_as_dignity, deontological).
narrative_ontology:cs_axiom('b6e67d06-74c0-4b13-b8f6-820f6ae716df', foundational, final_authority_over_timing_and_method).
narrative_ontology:cs_axiom_status(final_authority_over_timing_and_method, holdable).
narrative_ontology:cs_axiom_grounding('b6e67d06-74c0-4b13-b8f6-820f6ae716df', final_authority_over_timing_and_method, deontological).
narrative_ontology:cs_reference_frame('b6e67d06-74c0-4b13-b8f6-820f6ae716df', constitutional_autonomy_framework).
narrative_ontology:cs_drift_state('b6e67d06-74c0-4b13-b8f6-820f6ae716df', contemporary_bioethics_era, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('b6e67d06-74c0-4b13-b8f6-820f6ae716df', '').
narrative_ontology:cs_kernel_id(dignified_death__autonomy_primary__msun_d2, dignified_death).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(dignified_death__autonomy_primary__msun_d2, autonomous_patient).
narrative_ontology:constraint_victim(dignified_death__autonomy_primary__msun_d2, denied_exit_patient).
narrative_ontology:constraint_vindicates(dignified_death__autonomy_primary__msun_d2, self_determination_norm).
narrative_ontology:constraint_vindicates(dignified_death__autonomy_primary__msun_d2, bodily_integrity_principle).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Exercises final authority over timing and method of death; benefits from self-determination norm being upheld in medical and legal practice.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__msun_d2, autonomous_patient, beneficiary,
    moderate, biographical, constrained, national).

% Suffers prolonged against will due to eligibility barriers, waiting periods, or clinician refusal; bears costs of unwanted suffering and loss of temporal autonomy.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__msun_d2, denied_exit_patient, payer,
    powerless, biographical, trapped, national).

% Administers eligibility criteria, enforces waiting periods, and evaluates capacity; balances autonomy claims against institutional protocols and sanctity-based objections.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__msun_d2, medical_gatekeeper, agenda_setter,
    institutional, generational, constrained, national).

% May have relational interests in the decision but lacks formal authority; affected by outcome but not recognized as a decision-maker under autonomy-primary framing.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__msun_d2, family_member, excluded,
    moderate, biographical, constrained, national).

% Debates and enacts the legal framework governing assisted dying; monitors compliance and evaluates sunset clause triggers.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__msun_d2, legislative_body, observer,
    institutional, generational, analytical, national).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Establishes a legally and medically recognized pathway for self-determined end-of-life decisions, resolving conflict between individual autonomy and societal concerns about misuse or coercion.
% TRANSFER_FUNCTION: Moves authority over timing and method of death from medical and legal institutions to the suffering individual, conditional on meeting eligibility criteria.
% ABSENT_VOICES: Family members and relational autonomy advocates would object if present; they argue decision authority should be shared and contextualized within care networks.
% DISAPPEARANCE_RATIONALE: If the autonomy-primary framework vanished overnight, medical gatekeeping would revert to sanctity-based defaults, suffering individuals would lose legal authority over timing and method of death, and end-of-life decisions would be controlled by clinicians, families, or ethical committees based on quality-of-life judgments rather than self-determination.
% FOUNDING_PROBLEM: Early medical practice lacked consistent standards for end-of-life decision-making, leading to unwanted prolongation of suffering, arbitrary clinician discretion, and legal uncertainty around assisted dying.
% FOUNDING_PROBLEM_CORROBORATION: Disability rights organizations and palliative care associations attest that unwanted prolongation and loss of temporal autonomy remain live concerns, particularly for marginalized patients facing structural barriers to access.
narrative_ontology:disappearance_verdict(dignified_death__autonomy_primary__msun_d2, world_rearranges).
narrative_ontology:founding_problem_status(dignified_death__autonomy_primary__msun_d2, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(dignified_death__autonomy_primary__msun_d2, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(dignified_death__autonomy_primary__msun_d2, 'none', 1).
narrative_ontology:epsilon_provenance(dignified_death__autonomy_primary__msun_d2, 0.52, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(dignified_death__autonomy_primary__msun_d2_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(dignified_death__autonomy_primary__msun_d2, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(dignified_death__autonomy_primary__msun_d2_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Base extractiveness (0.52) reflects the burden on denied-exit patients who suffer prolonged against will due to eligibility barriers. Suppression (0.68) reflects the structural and procedural barriers that enforce medical gatekeeping and limit alternatives. Theater ratio (0.28) indicates that while gatekeeping serves a real coordination function (preventing coercion), a meaningful share of enforcement activity defends procedural thresholds rather than patient welfare. Accessibility collapse (0.72) shows that once the constraint is understood, alternatives like unsanctioned methods or prolonged suffering are largely foreclosed for those seeking exit. Resistance (0.41) reflects moderate pushback from denied-exit patients and relational autonomy advocates, but insufficient to overturn the framework.
 *
 * PERSPECTIVAL GAP:
 *   From the autonomous patient's position, the arrangement is genuine coordination it benefits from; from the denied-exit patient's position, the same structure operates as enforced extraction prolonging suffering. The engine computes this divergence from structural data — the autonomy-primary reading does not adjudicate it.
 *
 * DIRECTIONALITY LOGIC:
 *   The autonomous patient is the structural beneficiary (collects self-determination authority, d near beneficiary end). The denied-exit patient is the structural target (bears costs of unwanted suffering, d near target end). Medical gatekeepers sit near symmetric: they coordinate access but enforce extraction via gatekeeping. Family members are excluded from formal authority but experience indirect effects. Legislative bodies observe from an analytical seat.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate (self-determination as dignity) has not outlived its function; the sunset clause (2031) exists precisely to reassess whether the balance between autonomy and safeguards remains fit for purpose. Mandatrophy would arise if the framework persisted beyond its usefulness without renewal, but the explicit expiry prevents inertial persistence.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    eligibility_criteria_stringency,
    'Are the eligibility criteria for assisted dying too stringent, unnecessarily denying exit to suffering individuals who meet the spirit but not the letter of the law?',
    'Comparative analysis of denied-exit cases: if many denials involve treatable suffering or transient ambivalence, criteria may be overly restrictive.',
    'If criteria are too stringent, the constraint functions more as a snare for suffering individuals; if appropriately calibrated, it maintains the tangled_rope balance between coordination and extraction.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(eligibility_criteria_stringency, empirical, 'Whether eligibility thresholds align with the autonomy principle or create unnecessary barriers').

omega_variable(
    relational_autonomy_challenge,
    'Does the autonomy-primary framework adequately account for relational dimensions of decision-making, or does it overly individualize a process embedded in care networks?',
    'Ethnographic studies of decision-making in family contexts: if relational factors consistently shape outcomes despite formal autonomy primacy, the framework may need revision.',
    'If relational dimensions are systematically ignored, the constraint may extract more than intended from family units; if integrated, it better reflects the lived reality of end-of-life decisions.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(relational_autonomy_challenge, conceptual, 'Whether the individualist framing captures the full structure of end-of-life decision-making').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(dignified_death__autonomy_primary__msun_d2, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(dign_tr_t0, dignified_death__autonomy_primary__msun_d2, theater_ratio, 0, 0.22).
narrative_ontology:measurement(dign_tr_t6, dignified_death__autonomy_primary__msun_d2, theater_ratio, 6, 0.23).
narrative_ontology:measurement(dign_tr_t12, dignified_death__autonomy_primary__msun_d2, theater_ratio, 12, 0.24).
narrative_ontology:measurement(dign_tr_t18, dignified_death__autonomy_primary__msun_d2, theater_ratio, 18, 0.25).
narrative_ontology:measurement(dign_tr_t24, dignified_death__autonomy_primary__msun_d2, theater_ratio, 24, 0.26).
narrative_ontology:measurement(dign_tr_t30, dignified_death__autonomy_primary__msun_d2, theater_ratio, 30, 0.28).

% Extraction over time
narrative_ontology:measurement(dign_be_t0, dignified_death__autonomy_primary__msun_d2, base_extractiveness, 0, 0.45).
narrative_ontology:measurement(dign_be_t6, dignified_death__autonomy_primary__msun_d2, base_extractiveness, 6, 0.47).
narrative_ontology:measurement(dign_be_t12, dignified_death__autonomy_primary__msun_d2, base_extractiveness, 12, 0.49).
narrative_ontology:measurement(dign_be_t18, dignified_death__autonomy_primary__msun_d2, base_extractiveness, 18, 0.5).
narrative_ontology:measurement(dign_be_t24, dignified_death__autonomy_primary__msun_d2, base_extractiveness, 24, 0.51).
narrative_ontology:measurement(dign_be_t30, dignified_death__autonomy_primary__msun_d2, base_extractiveness, 30, 0.52).

% Suppression requirement over time
narrative_ontology:measurement(dign_su_t0, dignified_death__autonomy_primary__msun_d2, suppression_requirement, 0, 0.6).
narrative_ontology:measurement(dign_su_t6, dignified_death__autonomy_primary__msun_d2, suppression_requirement, 6, 0.62).
narrative_ontology:measurement(dign_su_t12, dignified_death__autonomy_primary__msun_d2, suppression_requirement, 12, 0.64).
narrative_ontology:measurement(dign_su_t18, dignified_death__autonomy_primary__msun_d2, suppression_requirement, 18, 0.65).
narrative_ontology:measurement(dign_su_t24, dignified_death__autonomy_primary__msun_d2, suppression_requirement, 24, 0.66).
narrative_ontology:measurement(dign_su_t30, dignified_death__autonomy_primary__msun_d2, suppression_requirement, 30, 0.68).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

% ============================================================================
% CONSTRAINT STORY: dignified_death__autonomy_primary__mvic_d2
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-01
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_dignified_death__autonomy_primary__mvic_d2, []).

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
 *   constraint_id: dignified_death__autonomy_primary__mvic_d2
 *   human_readable: Autonomy Primary: Self-Determination in End-of-Life Decisions
 *   domain: bioethics/medical_law
 *
 * SUMMARY:
 *   This constraint story models the 'autonomy_primary' reading of the
 *   dignified_death kernel, where dignity is grounded in self-determination
 *   and the suffering individual holds final authority over timing and method
 *   of death. The standing arrangement under contest is the legal and medical
 *   framework that regulates access to life-ending interventions, which this
 *   reading views as substantially extractive due to its denial of exit to
 *   suffering patients and entanglement with medical gatekeeping. The
 *   beneficiary is the autonomous patient who seeks control over their death;
 *   victims include those denied exit (suffering prolonged against will) and
 *   the Ossary Ferrymen's Guild, which bears the burden of illegal assistance
 *   without benefit. The claimed type is tangled_rope because the arrangement
 *   combines a genuine coordination function (providing a framework for
 *   end-of-life decisions) with asymmetric extraction (some are coordinated
 *   while others pay through denied exit or burdensome labor).
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(dignified_death__autonomy_primary__mvic_d2, 0.55).
domain_priors:suppression_score(dignified_death__autonomy_primary__mvic_d2, 0.7).
domain_priors:theater_ratio(dignified_death__autonomy_primary__mvic_d2, 0.2).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__mvic_d2, extractiveness, 0.55).
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__mvic_d2, suppression_requirement, 0.7).
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__mvic_d2, theater_ratio, 0.2).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__mvic_d2, accessibility_collapse, 0.65).
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__mvic_d2, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(dignified_death__autonomy_primary__mvic_d2, tangled_rope).
narrative_ontology:human_readable(dignified_death__autonomy_primary__mvic_d2, "Autonomy Primary: Self-Determination in End-of-Life Decisions").
narrative_ontology:topic_domain(dignified_death__autonomy_primary__mvic_d2, "bioethics/medical_law").

domain_priors:requires_active_enforcement(dignified_death__autonomy_primary__mvic_d2).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(dignified_death__autonomy_primary__mvic_d2, '8f826cc4-f3f9-4baf-a614-6fb5094b7fe4').
narrative_ontology:cs_kernel_codification('8f826cc4-f3f9-4baf-a614-6fb5094b7fe4', fixed_text).
narrative_ontology:cs_authority_grounding('8f826cc4-f3f9-4baf-a614-6fb5094b7fe4', lineage).
narrative_ontology:cs_interpretation_layer_present('8f826cc4-f3f9-4baf-a614-6fb5094b7fe4').
narrative_ontology:cs_reading_relation('8f826cc4-f3f9-4baf-a614-6fb5094b7fe4', dignified_death__sanctity_primary__mvic_d2, forecloses).
narrative_ontology:cs_reading_relation('8f826cc4-f3f9-4baf-a614-6fb5094b7fe4', dignified_death__relational_autonomy__mvic_d2, influences).
narrative_ontology:cs_axiom('8f826cc4-f3f9-4baf-a614-6fb5094b7fe4', foundational, suffering_individual_final_authority).
narrative_ontology:cs_axiom_status(suffering_individual_final_authority, holdable).
narrative_ontology:cs_axiom_grounding('8f826cc4-f3f9-4baf-a614-6fb5094b7fe4', suffering_individual_final_authority, deontological).
narrative_ontology:cs_axiom('8f826cc4-f3f9-4baf-a614-6fb5094b7fe4', foundational, self_determination_as_dignity).
narrative_ontology:cs_axiom_status(self_determination_as_dignity, holdable).
narrative_ontology:cs_axiom_grounding('8f826cc4-f3f9-4baf-a614-6fb5094b7fe4', self_determination_as_dignity, deontological).
narrative_ontology:cs_reference_frame('8f826cc4-f3f9-4baf-a614-6fb5094b7fe4', physiological_decline_threshold).
narrative_ontology:cs_drift_state('8f826cc4-f3f9-4baf-a614-6fb5094b7fe4', contemporary_bioethics_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('8f826cc4-f3f9-4baf-a614-6fb5094b7fe4', '').
narrative_ontology:cs_kernel_id(dignified_death__autonomy_primary__mvic_d2, dignified_death).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(dignified_death__autonomy_primary__mvic_d2, autonomous_patient).
narrative_ontology:constraint_victim(dignified_death__autonomy_primary__mvic_d2, denied_exit_patient).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(dignified_death__autonomy_primary__mvic_d2, ossary_ferrymen_guild).
narrative_ontology:constraint_vindicates(dignified_death__autonomy_primary__mvic_d2, bodily_integrity_principle).
narrative_ontology:constraint_vindicates(dignified_death__autonomy_primary__mvic_d2, informed_consent_norm).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Asserts the right to determine timing and method of death when suffering unbearably; seeks medical or legal assistance to exercise this right without state interference.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__mvic_d2, autonomous_patient, beneficiary,
    moderate, biographical, constrained, national).

% Suffers intolerably but is legally or medically barred from ending life; experiences prolonged agony against their will due to prohibition or restrictive eligibility criteria.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__mvic_d2, denied_exit_patient, payer,
    powerless, biographical, trapped, national).

% Administers eligibility assessments, enforces waiting periods, and authorizes or denies life-ending interventions based on legal criteria; controls access to the constrained option.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__mvic_d2, medical_gatekeeper, agenda_setter,
    institutional, generational, constrained, national).

% Carries the physical and emotional burden of assisting in death outside legal frameworks; receives no compensation or societal recognition for this labor and cannot exit the role due to vocational identity fusion and lack of alternatives.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__mvic_d2, ossary_ferrymen_guild, payer,
    organized, biographical, trapped, national).

% Sets and enforces the legal boundaries of permissible end-of-life options through criminal codes and medical regulations; justifies restrictions as protection against abuse and preservation of social trust.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__mvic_d2, state_regulator, agenda_setter,
    institutional, generational, constrained, national).

% Would object to legalizing assisted death on doctrinal grounds but is often excluded from formal policy debates; influence operates through cultural lobbying and public moral framing.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__mvic_d2, religious_authority, excluded,
    organized, generational, constrained, national).

% Analyzes the coherence of autonomy claims, slippery slope arguments, and safeguard efficacy; provides expert testimony but holds no decision-making power.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__mvic_d2, bioethics_observer, observer,
    analytical, generational, analytical, national).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a socially recognized framework for determining when and how life may be ended, balancing individual wishes with communal concerns about coercion, slippery slopes, and the value of life.
% TRANSFER_FUNCTION: Transfers the legal and medical authority to end life from the state to qualified individuals meeting strict criteria, moving the power of life-and-death determination from institutional gatekeepers to the suffering person.
% ABSENT_VOICES: The Ossary Ferrymen's Guild and patients denied exit due to strict eligibility criteria would object if present; they are excluded from formal deliberations despite bearing the burden of the current regime.
% DISAPPEARANCE_RATIONALE: If legal prohibitions on assisted death vanished overnight, qualifying patients would access life-ending interventions through medical channels, reducing suffering against will; the Ossary Ferrymen's Guild would see its role diminish as legal alternatives emerge; state regulators would lose authority over a core domain of personal sovereignty.
% FOUNDING_PROBLEM: Early medical ethics lacked clear guidance on respecting suffering individuals' wishes to end life, leading to clandestine, unsafe practices and prolonged suffering against patients' will due to absolutist sanctity-of-life doctrines.
% FOUNDING_PROBLEM_CORROBORATION: Medical historians and disability rights advocates outside the autonomous patient beneficiary set attest that the founding problem of unsafe clandestine practices and neglected suffering remains partially live; bioethics committees and palliative care associations note significant progress in pain management and advance care planning, suggesting the problem is substantially addressed in some jurisdictions.
narrative_ontology:disappearance_verdict(dignified_death__autonomy_primary__mvic_d2, world_rearranges).
narrative_ontology:founding_problem_status(dignified_death__autonomy_primary__mvic_d2, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(dignified_death__autonomy_primary__mvic_d2, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(dignified_death__autonomy_primary__mvic_d2, 'none', 1).
narrative_ontology:epsilon_provenance(dignified_death__autonomy_primary__mvic_d2, 0.55, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(dignified_death__autonomy_primary__mvic_d2_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(dignified_death__autonomy_primary__mvic_d2, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(dignified_death__autonomy_primary__mvic_d2_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (ε) is authored at 0.55 at interval end, reflecting the substantial denial of exit to suffering patients and the burden carried by informal caregivers. Suppression is 0.70 due to active legal prohibitions, strict eligibility criteria, and professional sanctions that block alternatives. Theater ratio is low (0.20) because while some performative elements exist (e.g., excessive paperwork), core functions like eligibility assessment and suffering alleviation have real substance. Accessibility collapse (0.65) reflects how legal barriers severely limit access to assisted death for many suffering individuals, though underground networks persist. Resistance (0.55) comes from both sides: patients and advocates push for expanded access, while religious and disability groups resist changes they view as dangerous. Measurements show a steady increase in extractiveness, suppression, and theater ratio over 50 years, indicating layering of bureaucratic requirements and growing societal debate.
 *
 * PERSPECTIVAL GAP:
 *   From the autonomous patient's seat, the constraint appears as a broken promise of self-determination — coordination exists but is unevenly applied, leaving many to suffer. From the denied_exit_patient's seat, it is pure extraction: suffering prolonged against will with no recourse. From the medical_gatekeeper's seat, it is a coordination tool they administer, though they recognize its extractive edges. From the Ossary Ferrymen's Guild's seat, it is a trapped burden they inherited through vocation, with no exit and no benefit. This divergence arises from structural differences in power, exit options, and direct benefit/cost flows, which the engine uses to compute directionality and effective extraction.
 *
 * DIRECTIONALITY LOGIC:
 *   The autonomous patient is a beneficiary (d ~ 0.2) because the constraint, when functional, subsidizes their self-determination; however, due to restrictive access, many experience near-zero benefit. The denied_exit_patient is a full target (d ~ 0.9) as they bear costs without benefit and are trapped by prohibition. The medical_gatekeeper and state_regulator are agenda_setters with moderate beneficiary leanings (d ~ 0.3–0.4) as they gain professional authority and social trust from administering the system, though they also bear administrative burdens. The Ossary Ferrymen's Guild is a payer (d ~ 0.8) with identity_locked exit due to vocational fusion and lack of alternatives, bearing direct burdens without receiving any of the arrangement's benefits. Religious authorities are excluded (d ~ 0.5) as they seek to influence but lack formal seat at the table.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint exhibits mandatrophy: its original function — providing a dignified, self-determined end to life for the suffering — has been obscured by layers of gatekeeping, eligibility criteria, and bureaucratic performance. While it still coordinates end-of-life decisions for some, its primary persistence now stems from institutional inertia, professional territoriality, and theatrical compliance (e.g., defending restrictions as 'protection' while ignoring suffering). The autonomy_primary reading prevents mislabeling this as pure extraction (snare) by acknowledging the real coordination function in advance care planning and palliative integration, yet resists calling it pure rope by highlighting the asymmetric burden on denied exit patients and informal caregivers. The theater_ratio (0.20) confirms performative elements are present but not dominant, supporting the tangled_rope classification.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    suppression_mechanism_ambiguity,
    'Is the measured suppression structural or internalized?',
    'Post-exit suppression trajectory: if suppression persists after the extractive mechanism is removed, reclassify as partially internalized.',
    'If internalized, the constraint''s effective suppression is higher than the structural measure suggests — the target carries the suppression with them after exit.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_ambiguity, empirical, 'Structural vs. internalized suppression mechanism').

omega_variable(
    autonomy_vs_relational_balance,
    'Does decision authority in end-of-life care reside primarily in the individual patient, or is it properly shared within a relational context of family and clinicians?',
    'Comparative outcomes data from jurisdictions with autonomy-focused vs. relational models: measure rates of unwanted interventions, family distress, and clinician moral injury.',
    'If relational models yield better outcomes on non-coercion metrics, the autonomy_primary reading may overemphasize individual sovereignty at the expense of communal care and contextual sensitivity.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(autonomy_vs_relational_balance, conceptual, 'Whether the autonomy_primary reading adequately accounts for relational dimensions of end-of-life decision-making.').

omega_variable(
    ossary_ferrymen_vocational_fusion,
    'Is the Ossary Ferrymen''s Guild''s inability to exit due to structural lack of alternatives or identity-locked vocational fusion?',
    'Track exit attempts and subsequent livelihoods of former Guild members: if they transition successfully to other roles when given support, suppression is structural; if they return or report existential distress, identity lock is operative.',
    'If identity-locked, the Guild bears enduring psychological costs even if legal alternatives emerge; if structural, access to legal channels would resolve their burden.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(ossary_ferrymen_vocational_fusion, empirical, 'Vocational identity fusion vs. structural trapping in the Ossary Ferrymen''s Guild').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(dignified_death__autonomy_primary__mvic_d2, 0, 50).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(dignified_death__autonomy_primary__mvic_d2_tr_t0, dignified_death__autonomy_primary__mvic_d2, theater_ratio, 0, 0.1).
narrative_ontology:measurement(dignified_death__autonomy_primary__mvic_d2_tr_t10, dignified_death__autonomy_primary__mvic_d2, theater_ratio, 10, 0.12).
narrative_ontology:measurement(dignified_death__autonomy_primary__mvic_d2_tr_t20, dignified_death__autonomy_primary__mvic_d2, theater_ratio, 20, 0.15).
narrative_ontology:measurement(dignified_death__autonomy_primary__mvic_d2_tr_t30, dignified_death__autonomy_primary__mvic_d2, theater_ratio, 30, 0.17).
narrative_ontology:measurement(dignified_death__autonomy_primary__mvic_d2_tr_t40, dignified_death__autonomy_primary__mvic_d2, theater_ratio, 40, 0.18).
narrative_ontology:measurement(dignified_death__autonomy_primary__mvic_d2_tr_t50, dignified_death__autonomy_primary__mvic_d2, theater_ratio, 50, 0.2).

% Extraction over time
narrative_ontology:measurement(dignified_death__autonomy_primary__mvic_d2_be_t0, dignified_death__autonomy_primary__mvic_d2, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(dignified_death__autonomy_primary__mvic_d2_be_t10, dignified_death__autonomy_primary__mvic_d2, base_extractiveness, 10, 0.38).
narrative_ontology:measurement(dignified_death__autonomy_primary__mvic_d2_be_t20, dignified_death__autonomy_primary__mvic_d2, base_extractiveness, 20, 0.45).
narrative_ontology:measurement(dignified_death__autonomy_primary__mvic_d2_be_t30, dignified_death__autonomy_primary__mvic_d2, base_extractiveness, 30, 0.5).
narrative_ontology:measurement(dignified_death__autonomy_primary__mvic_d2_be_t40, dignified_death__autonomy_primary__mvic_d2, base_extractiveness, 40, 0.53).
narrative_ontology:measurement(dignified_death__autonomy_primary__mvic_d2_be_t50, dignified_death__autonomy_primary__mvic_d2, base_extractiveness, 50, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(dignified_death__autonomy_primary__mvic_d2_su_t0, dignified_death__autonomy_primary__mvic_d2, suppression_requirement, 0, 0.5).
narrative_ontology:measurement(dignified_death__autonomy_primary__mvic_d2_su_t10, dignified_death__autonomy_primary__mvic_d2, suppression_requirement, 10, 0.55).
narrative_ontology:measurement(dignified_death__autonomy_primary__mvic_d2_su_t20, dignified_death__autonomy_primary__mvic_d2, suppression_requirement, 20, 0.6).
narrative_ontology:measurement(dignified_death__autonomy_primary__mvic_d2_su_t30, dignified_death__autonomy_primary__mvic_d2, suppression_requirement, 30, 0.63).
narrative_ontology:measurement(dignified_death__autonomy_primary__mvic_d2_su_t40, dignified_death__autonomy_primary__mvic_d2, suppression_requirement, 40, 0.67).
narrative_ontology:measurement(dignified_death__autonomy_primary__mvic_d2_su_t50, dignified_death__autonomy_primary__mvic_d2, suppression_requirement, 50, 0.7).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

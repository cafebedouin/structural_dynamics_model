% ============================================================================
% CONSTRAINT STORY: state_killing_legitimacy__retributive_reading__mvic_d2
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_state_killing_legitimacy__retributive_reading__mvic_d2, []).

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
 *   constraint_id: state_killing_legitimacy__retributive_reading__mvic_d2
 *   human_readable: Retributive State Killing Legitimacy: Lex Talionis Proportional Desert
 *   domain: criminal_justice/political_philosophy/legal_theory
 *
 * SUMMARY:
 *   This constraint story models the retributive reading of state killing
 *   legitimacy, where a murderer forfeits their life-right through
 *   proportional desert (lex talionis). The constraint coordinates society's
 *   need for moral balance through a standardized punishment, while
 *   extracting the offender's life-right as the price of that coordination.
 *   The Ossary Ferrymen's Guild, tasked with carrying out executions, bears
 *   the burden without benefit, illustrating the asymmetric structure where
 *   coordination and extraction are fused in the same institution.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(state_killing_legitimacy__retributive_reading__mvic_d2, 0.78).
domain_priors:suppression_score(state_killing_legitimacy__retributive_reading__mvic_d2, 0.42).
domain_priors:theater_ratio(state_killing_legitimacy__retributive_reading__mvic_d2, 0.28).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__mvic_d2, extractiveness, 0.78).
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__mvic_d2, suppression_requirement, 0.42).
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__mvic_d2, theater_ratio, 0.28).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__mvic_d2, accessibility_collapse, 0.35).
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__mvic_d2, resistance, 0.58).

% --- Constraint claim ---
narrative_ontology:constraint_claim(state_killing_legitimacy__retributive_reading__mvic_d2, tangled_rope).
narrative_ontology:human_readable(state_killing_legitimacy__retributive_reading__mvic_d2, "Retributive State Killing Legitimacy: Lex Talionis Proportional Desert").
narrative_ontology:topic_domain(state_killing_legitimacy__retributive_reading__mvic_d2, "criminal_justice/political_philosophy/legal_theory").

domain_priors:requires_active_enforcement(state_killing_legitimacy__retributive_reading__mvic_d2).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(state_killing_legitimacy__retributive_reading__mvic_d2, 'aea7b1c1-b03e-468d-9fc0-80ecaf2332c5').
narrative_ontology:cs_kernel_codification('aea7b1c1-b03e-468d-9fc0-80ecaf2332c5', fixed_text).
narrative_ontology:cs_authority_grounding('aea7b1c1-b03e-468d-9fc0-80ecaf2332c5', extraction).
narrative_ontology:cs_interpretation_layer_present('aea7b1c1-b03e-468d-9fc0-80ecaf2332c5').
narrative_ontology:cs_reading_relation('aea7b1c1-b03e-468d-9fc0-80ecaf2332c5', state_killing_legitimacy__deterrence_reading__mvic_d2, coexists_with).
narrative_ontology:cs_reading_relation('aea7b1c1-b03e-468d-9fc0-80ecaf2332c5', state_killing_legitimacy__abolition_reading__mvic_d2, forecloses).
narrative_ontology:cs_axiom('aea7b1c1-b03e-468d-9fc0-80ecaf2332c5', foundational, lex_talionis_proportional_desert).
narrative_ontology:cs_axiom_status(lex_talionis_proportional_desert, holdable).
narrative_ontology:cs_axiom_grounding('aea7b1c1-b03e-468d-9fc0-80ecaf2332c5', lex_talionis_proportional_desert, deontological).
narrative_ontology:cs_axiom('aea7b1c1-b03e-468d-9fc0-80ecaf2332c5', foundational, state_as_moral_balancer).
narrative_ontology:cs_axiom_status(state_as_moral_balancer, holdable).
narrative_ontology:cs_axiom_grounding('aea7b1c1-b03e-468d-9fc0-80ecaf2332c5', state_as_moral_balancer, deontological).
narrative_ontology:cs_reference_frame('aea7b1c1-b03e-468d-9fc0-80ecaf2332c5', lex_talionis_as_cosmic_balance).
narrative_ontology:cs_drift_state('aea7b1c1-b03e-468d-9fc0-80ecaf2332c5', contemporary_human_rights_era, gap(authority_erosion, substantial, false)).
narrative_ontology:cs_created_at('aea7b1c1-b03e-468d-9fc0-80ecaf2332c5', '').
narrative_ontology:cs_kernel_id(state_killing_legitimacy__retributive_reading__mvic_d2, state_killing_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(state_killing_legitimacy__retributive_reading__mvic_d2, society_moral_order).
narrative_ontology:constraint_victim(state_killing_legitimacy__retributive_reading__mvic_d2, murderer_offender).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(state_killing_legitimacy__retributive_reading__mvic_d2, victims_families).
narrative_ontology:constraint_victim(state_killing_legitimacy__retributive_reading__mvic_d2, ossary_ferrymen_guild).
narrative_ontology:constraint_vindicates(state_killing_legitimacy__retributive_reading__mvic_d2, proportional_justice_principle).
narrative_ontology:constraint_vindicates(state_killing_legitimacy__retributive_reading__mvic_d2, moral_desert_theory).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Receives symbolic restoration of moral balance through the offender's proportional suffering; gains perceived legitimacy of the justice system via desert-based execution; does not administer the punishment directly but derives moral satisfaction and social cohesion from its enactment.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__mvic_d2, society_moral_order, beneficiary,
    organized, generational, mobile, national).

% Bears the ultimate cost of forfeited life-right as proportional desert for murder; cannot exit the punishment once sentenced; experiences the constraint as absolute and non-negotiable loss of existence.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__mvic_d2, murderer_offender, payer,
    powerless, biographical, trapped, national).

% Carries out the state killing as a professional duty; receives no direct benefit from the extraction (no share of the offender's life-right); bears psychological and social burdens of execution labor; exit is blocked by identity fusion with the role of executioner.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__mvic_d2, ossary_ferrymen_guild, payer,
    moderate, biographical, identity_locked, national).

% Determines guilt, assigns proportional punishment based on lex talionis, and oversees the execution process; administers the constraint but does not personally collect the life-right extraction; constrained by legal precedent and proportionality doctrines.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__mvic_d2, judicial_authorities, agenda_setter,
    institutional, generational, constrained, national).

% Receive symbolic closure and moral satisfaction from the offender's proportional suffering; do not administer punishment but benefit from the retributive balancing of the moral order; exit options remain as they are not directly bound by the constraint.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__mvic_d2, victims_families, beneficiary,
    organized, biographical, mobile, national).

% Analyze the coherence and legitimacy of lex talionis as a justice principle; observe the constraint's operation without participating in its benefits or costs; provide critical commentary on proportional desert theory.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__mvic_d2, legal_scholars, observer,
    analytical, generational, analytical, national).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Establishes a universally recognizable standard of proportional punishment for murder that coordinates societal expectations of justice and moral balance.
% TRANSFER_FUNCTION: Transfers the offender's life-right to society and the moral order as proportional desert for murder, mediated through state-administered execution.
% ABSENT_VOICES: The murderer offender, while present in body, is morally excluded from the coordination forum as having forfeited standing through their act; their voice is structurally absent from moral deliberation on their own punishment.
% DISAPPEARANCE_RATIONALE: If lex talionis state killing vanished overnight, murderers would retain their life-right by default, societal expectations of proportional punishment would lack a focal point, and alternative justice frameworks (deterrence, rehabilitation, restorative) would need to rapidly establish legitimacy in the moral vacuum.
% FOUNDING_PROBLEM: Early societies lacked a standardized, morally intuitive response to murder that could prevent vendetta cycles while satisfying the demand for cosmic balance.
% FOUNDING_PROBLEM_CORROBORATION: Legal historians and anthropologists attest that the founding problem of establishing proportional desert for murder remains live in societies without lex talionis frameworks, where punishment often defaults to either excessive vengeance or insufficient sanction.
narrative_ontology:disappearance_verdict(state_killing_legitimacy__retributive_reading__mvic_d2, world_rearranges).
narrative_ontology:founding_problem_status(state_killing_legitimacy__retributive_reading__mvic_d2, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(state_killing_legitimacy__retributive_reading__mvic_d2, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(state_killing_legitimacy__retributive_reading__mvic_d2, 'none', 1).
narrative_ontology:epsilon_provenance(state_killing_legitimacy__retributive_reading__mvic_d2, 0.78, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(state_killing_legitimacy__retributive_reading__mvic_d2_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(state_killing_legitimacy__retributive_reading__mvic_d2, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(state_killing_legitimacy__retributive_reading__mvic_d2_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is high (0.78) because the offender's life-right is fully transferred as desert-based punishment, with minimal offsetting coordination benefit to the offender. Suppression is moderate (0.42) because while the constraint relies on state enforcement to prevent alternative justice systems, offenders cannot meaningfully resist the punishment once sentenced, and society generally accepts the proportionality principle. Theater ratio is low (0.28) because the core function of proportional desert is genuinely served, with minimal performative overlay. Accessibility collapse is moderate (0.35) because alternative justice frameworks exist but are seen as less morally satisfying for murder. Resistance is moderate (0.58) because while the offender cannot resist execution, societal debates over the morality of state killing create ongoing contestation.
 *
 * PERSPECTIVAL GAP:
 *   From the beneficiary seats (society, victims' families), the constraint appears as genuine coordination restoring moral order. From the payer seats (offender, ferrymen), it appears as enforced extraction of life-right. The engine computes this divergence from the structural data — beneficiaries receive symbolic gain without cost, while payers bear irreversible loss.
 *
 * DIRECTIONALITY LOGIC:
 *   Society and victims' families are beneficiaries (low directionality) as they gain moral balance and closure without administering punishment. The murderer offender is a full target (high directionality) as they bear the total cost of life forfeiture with no benefit. The Ossary Ferrymen's Guild is also a target (high directionality) despite their institutional role, because they bear the psychological and social burdens of execution without sharing in the life-right extraction, making them identity-locked payers. Judicial authorities are agenda-setters with constrained exit, setting the proportionality standard but not collecting the extraction.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint avoids pure extraction (snare) because it delivers a real coordination function: a universally understandable standard of proportional punishment that prevents moral chaos and vendetta cycles. It avoids pure coordination (rope) because the extraction is asymmetric and substantial — the offender pays the full life-right while beneficiaries gain only symbolic restoration. The coordination and extraction are structurally linked through the same institution (state execution), making it a tangled rope requiring active enforcement to prevent collapse into either pure coordination (if enforcement weakens) or pure extraction (if desert justification erodes).
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    proportional_desert_coherence,
    'Is the lex talionis principle of ''life for life'' a coherent basis for proportional desert, or does it risk disproportionate punishment given the nonlinear value of life?',
    'Philosophical analysis of desert theory comparing lex talionis to alternative proportionality frameworks (e.g., harmonic descent, culpability-weighted models).',
    'If incoherent, the constraint''s extractiveness may be unjustified even if coordination succeeds; if coherent, the desert-based legitimacy holds stronger.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(proportional_desert_coherence, conceptual, 'Whether life-for-life is a sound proportional desert principle').

omega_variable(
    executioner_identity_fusion,
    'Is the Ossary Ferrymen''s Guild''s identity_locked exit due to genuine identity fusion with the executioner role, or is it primarily structural (occupational dependency, lack of alternatives)?',
    'Longitudinal study of former executioners post-exit: if suppression symptoms (guilt, dissociation) persist after leaving the role, identity fusion is significant.',
    'If identity fusion is substantial, the suppression metric underestimates the true binding power; if primarily structural, exit barriers could weaken with alternative employment.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(executioner_identity_fusion, empirical, 'Whether executioner role creates identity-locked exit through psychological fusion').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(state_killing_legitimacy__retributive_reading__mvic_d2, 0, 50).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(stat_tr_t0, state_killing_legitimacy__retributive_reading__mvic_d2, theater_ratio, 0, 0.22).
narrative_ontology:measurement(stat_tr_t10, state_killing_legitimacy__retributive_reading__mvic_d2, theater_ratio, 10, 0.24).
narrative_ontology:measurement(stat_tr_t20, state_killing_legitimacy__retributive_reading__mvic_d2, theater_ratio, 20, 0.26).
narrative_ontology:measurement(stat_tr_t30, state_killing_legitimacy__retributive_reading__mvic_d2, theater_ratio, 30, 0.27).
narrative_ontology:measurement(stat_tr_t40, state_killing_legitimacy__retributive_reading__mvic_d2, theater_ratio, 40, 0.27).
narrative_ontology:measurement(stat_tr_t50, state_killing_legitimacy__retributive_reading__mvic_d2, theater_ratio, 50, 0.28).

% Extraction over time
narrative_ontology:measurement(stat_be_t0, state_killing_legitimacy__retributive_reading__mvic_d2, base_extractiveness, 0, 0.62).
narrative_ontology:measurement(stat_be_t10, state_killing_legitimacy__retributive_reading__mvic_d2, base_extractiveness, 10, 0.66).
narrative_ontology:measurement(stat_be_t20, state_killing_legitimacy__retributive_reading__mvic_d2, base_extractiveness, 20, 0.7).
narrative_ontology:measurement(stat_be_t30, state_killing_legitimacy__retributive_reading__mvic_d2, base_extractiveness, 30, 0.74).
narrative_ontology:measurement(stat_be_t40, state_killing_legitimacy__retributive_reading__mvic_d2, base_extractiveness, 40, 0.76).
narrative_ontology:measurement(stat_be_t50, state_killing_legitimacy__retributive_reading__mvic_d2, base_extractiveness, 50, 0.78).

% Suppression requirement over time
narrative_ontology:measurement(stat_su_t0, state_killing_legitimacy__retributive_reading__mvic_d2, suppression_requirement, 0, 0.35).
narrative_ontology:measurement(stat_su_t10, state_killing_legitimacy__retributive_reading__mvic_d2, suppression_requirement, 10, 0.37).
narrative_ontology:measurement(stat_su_t20, state_killing_legitimacy__retributive_reading__mvic_d2, suppression_requirement, 20, 0.39).
narrative_ontology:measurement(stat_su_t30, state_killing_legitimacy__retributive_reading__mvic_d2, suppression_requirement, 30, 0.4).
narrative_ontology:measurement(stat_su_t40, state_killing_legitimacy__retributive_reading__mvic_d2, suppression_requirement, 40, 0.41).
narrative_ontology:measurement(stat_su_t50, state_killing_legitimacy__retributive_reading__mvic_d2, suppression_requirement, 50, 0.42).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

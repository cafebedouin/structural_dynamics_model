% ============================================================================
% CONSTRAINT STORY: state_killing_legitimacy__retributive_reading__base_d2
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-14
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_state_killing_legitimacy__retributive_reading__base_d2, []).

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
 *   constraint_id: state_killing_legitimacy__retributive_reading__base_d2
 *   human_readable: Retributive State Killing: Lex Talionis
 *   domain: criminal_justice/political_philosophy/legal_theory
 *
 * SUMMARY:
 *   This constraint models the retributive reading of state killing
 *   legitimacy, where execution is justified as proportional desert (lex
 *   talionis) for murder. The offender enters the victim set as morally
 *   deserving of forfeiting life-right, while society/moral order is the
 *   beneficiary through restoration of moral balance. The claim/metric
 *   independence is maintained: the constraint is claimed as tangled_rope
 *   (coordination of moral order via proportional desert, asymmetric
 *   extraction from the offender), while the metrics reflect descriptively
 *   high extractiveness (0.82) and low suppression (0.18), indicating a
 *   coordination function with substantial extraction via moral desert logic
 *   rather than coercion.
 *
 * KEY AGENTS:
 *   - state_executional_authority: agenda_setter (institutional/constrained) — administers killing as proportional desert
 *   - society_moral_order: beneficiary (organized/constrained) — benefits from restored moral balance
 *   - murderer_offender: payer (powerless/trapped) — bears execution as proportional punishment
 *   - victims_family: beneficiary (moderate/constrained) — may experience closure from state killing
 *   - legal_scholars_abolitionist: excluded (organized/analytical) — opposes state killing on dignity grounds
 *   - legal_scholars_deterrence: excluded (organized/analytical) — supports execution but rejects desert justification
 *   - general_public: observer (organized/mobile) — observes executions as moral events
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(state_killing_legitimacy__retributive_reading__base_d2, 0.82).
domain_priors:suppression_score(state_killing_legitimacy__retributive_reading__base_d2, 0.18).
domain_priors:theater_ratio(state_killing_legitimacy__retributive_reading__base_d2, 0.12).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__base_d2, extractiveness, 0.82).
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__base_d2, suppression_requirement, 0.18).
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__base_d2, theater_ratio, 0.12).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__base_d2, accessibility_collapse, 0.88).
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__base_d2, resistance, 0.22).

% --- Constraint claim ---
narrative_ontology:constraint_claim(state_killing_legitimacy__retributive_reading__base_d2, tangled_rope).
narrative_ontology:human_readable(state_killing_legitimacy__retributive_reading__base_d2, "Retributive State Killing: Lex Talionis").
narrative_ontology:topic_domain(state_killing_legitimacy__retributive_reading__base_d2, "criminal_justice/political_philosophy/legal_theory").

domain_priors:requires_active_enforcement(state_killing_legitimacy__retributive_reading__base_d2).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(state_killing_legitimacy__retributive_reading__base_d2, '3a74caf0-3ba4-46b1-808c-2f2c6480ba65').
narrative_ontology:cs_kernel_codification('3a74caf0-3ba4-46b1-808c-2f2c6480ba65', formalized).
narrative_ontology:cs_authority_grounding('3a74caf0-3ba4-46b1-808c-2f2c6480ba65', extraction).
narrative_ontology:cs_interpretation_layer_present('3a74caf0-3ba4-46b1-808c-2f2c6480ba65').
narrative_ontology:cs_reading_relation('3a74caf0-3ba4-46b1-808c-2f2c6480ba65', state_killing_legitimacy__deterrence_reading__base_d2, coexists_with).
narrative_ontology:cs_reading_relation('3a74caf0-3ba4-46b1-808c-2f2c6480ba65', state_killing_legitimacy__abolition_reading__base_d2, forecloses).
narrative_ontology:cs_axiom('3a74caf0-3ba4-46b1-808c-2f2c6480ba65', foundational, proportional_desert_justifies_state_killing).
narrative_ontology:cs_axiom_status(proportional_desert_justifies_state_killing, holdable).
narrative_ontology:cs_axiom_grounding('3a74caf0-3ba4-46b1-808c-2f2c6480ba65', proportional_desert_justifies_state_killing, deontological).
narrative_ontology:cs_axiom('3a74caf0-3ba4-46b1-808c-2f2c6480ba65', foundational, life_right_forfeitable_through_moral_wrongdoing).
narrative_ontology:cs_axiom_status(life_right_forfeitable_through_moral_wrongdoing, holdable).
narrative_ontology:cs_axiom_grounding('3a74caf0-3ba4-46b1-808c-2f2c6480ba65', life_right_forfeitable_through_moral_wrongdoing, deontological).
narrative_ontology:cs_reference_frame('3a74caf0-3ba4-46b1-808c-2f2c6480ba65', lex_talionis_as_foundational_justice).
narrative_ontology:cs_drift_state('3a74caf0-3ba4-46b1-808c-2f2c6480ba65', contemporary_human_rights_era, gap(authority_erosion, substantial, false)).
narrative_ontology:cs_created_at('3a74caf0-3ba4-46b1-808c-2f2c6480ba65', '').
narrative_ontology:cs_kernel_id(state_killing_legitimacy__retributive_reading__base_d2, state_killing_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(state_killing_legitimacy__retributive_reading__base_d2, society_moral_order).
narrative_ontology:constraint_victim(state_killing_legitimacy__retributive_reading__base_d2, murderer_offender).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(state_killing_legitimacy__retributive_reading__base_d2, victims_family).
narrative_ontology:constraint_vindicates(state_killing_legitimacy__retributive_reading__base_d2, proportional_justice_principle).
narrative_ontology:constraint_vindicates(state_killing_legitimacy__retributive_reading__base_d2, moral_balance_restoration).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers and carries out executions via legal procedures; justifies killing as restoring moral balance through proportional desert; bears administrative costs and potential legitimacy challenges.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__base_d2, state_executional_authority, agenda_setter,
    institutional, generational, constrained, national).

% Receives symbolic restoration of moral balance and reaffirmation of justice norms through state-sanctioned killing; benefits from deterrent signaling and social cohesion reinforcement.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__base_d2, society_moral_order, beneficiary,
    organized, generational, constrained, national).

% Forfeits life-right as proportional punishment for murder; bears the ultimate cost of execution; has no legal or practical exit from the punishment once convicted under this framework.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__base_d2, murderer_offender, payer,
    powerless, immediate, trapped, national).

% May experience closure or symbolic justice from state execution; does not control the process but benefits from the moral narrative of proportional desert.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__base_d2, victims_family, beneficiary,
    moderate, biographical, constrained, national).

% Argues that state killing violates human dignity and is morally indefensible regardless of desert; excluded from influence over executions in retentionist jurisdictions.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__base_d2, legal_scholars_abolitionist, excluded,
    organized, generational, analytical, national).

% Justifies execution on forward-looking utility grounds (deterrence); may support the practice but rejects retributive desert as the primary justification.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__base_d2, legal_scholars_deterrence, excluded,
    organized, generational, analytical, national).

% Observes executions as moral events; may support or oppose based on cultural norms; has limited direct influence but can shift public opinion over time.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__base_d2, general_public, observer,
    organized, biographical, mobile, national).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Restores moral balance and social cohesion through proportional punishment for the ultimate wrongdoing.
% TRANSFER_FUNCTION: Transfers the life-right from the murderer to the state as symbolic reparation, affirming society's moral order through the ultimate sanction.
% ABSENT_VOICES: The murdered victim cannot speak; their family's voice may be present but is not determinative; abolitionist perspectives challenging the morality of state killing are structurally excluded in retentionist systems.
% DISAPPEARANCE_RATIONALE: If state killing via lex talionis vanished overnight, murderers would face alternative punishments (life imprisonment, etc.), the symbolic logic of proportional desert would be absent from justice systems, and societies would need alternative mechanisms to express moral outrage and restore perceived balance after murder.
% FOUNDING_PROBLEM: How to respond to murder with a punishment that matches the moral gravity of the offense while maintaining social order and expressing collective condemnation.
% FOUNDING_PROBLEM_CORROBORATION: Retributive theorists (e.g., Kant, Hegel) and contemporary legal systems retaining death penalty for murder attest the founding problem is live; abolitionist and deterrence-focused scholars outside the retributive tradition corroborate that the problem persists but disagree on the solution.
narrative_ontology:disappearance_verdict(state_killing_legitimacy__retributive_reading__base_d2, world_rearranges).
narrative_ontology:founding_problem_status(state_killing_legitimacy__retributive_reading__base_d2, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(state_killing_legitimacy__retributive_reading__base_d2, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(state_killing_legitimacy__retributive_reading__base_d2, 'none', 1).
narrative_ontology:epsilon_provenance(state_killing_legitimacy__retributive_reading__base_d2, 0.82, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(state_killing_legitimacy__retributive_reading__base_d2_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(state_killing_legitimacy__retributive_reading__base_d2, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(state_killing_legitimacy__retributive_reading__base_d2_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is high (0.82) because the punishment extracts the ultimate good (life) from the offender based on desert, not marginal cost; suppression is low (0.18) because persistence relies on shared moral acceptance of proportional justice, not coercion — exit is trapped due to moral/legal framework, not active blocking. Theater ratio is low (0.12) as the retributive function is largely non-performative; the process aims at moral restoration, not theatrical compliance. Measurements show gradual increase in extractiveness over time as retributive rationales refine, with suppression and theater stable.
 *
 * PERSPECTIVAL GAP:
 *   From the offender's seat, the constraint is experienced as pure extraction (life forfeited) with moral justification as cover; from society/moral order's seat, it is experienced as coordination restoring balance; from the state's seat, it is a mixed role — administering extraction that yields legitimacy benefits. The engine computes this divergence from structural data: offender as powerless/trapped → high d; society as organized/constrained → low d; state as institutional/constrained → moderate-low d.
 *
 * DIRECTIONALITY LOGIC:
 *   The offender is the full target (d ≈ 1.0): bears execution, no exit, punishment is proportional desert. Society/moral order is beneficiary (d ≈ 0.0): gains symbolic restoration, no cost. State authority is near-beneficiary (d ≈ 0.2): administers the process, bears administrative costs but gains legitimacy and order-maintenance benefits. Victims' families are secondary beneficiaries (d ≈ 0.1): may gain closure but do not control the process. Abolitionist/deterrence scholars are excluded observers (d ≈ 0.5): analytical seats with no direct stake. Public is observer (d ≈ 0.5): symbolic stake, mobile exit via opinion shift.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint avoids mislabeling coordination as pure extraction by recognizing the coordination function (moral balance restoration via proportional desert) alongside asymmetric extraction (offender bears cost). It avoids mislabeling extraction as coordination by acknowledging the offender bears the ultimate cost without reciprocal benefit, making it tangled_rope — not rope (which would require net beneficiary status for payer) nor snare (which would require suppression as primary persistence mechanism). The coordination is genuine (solves the problem of responding to murder with proportionate moral response), but the extraction is asymmetric and desert-based.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    desert_vs_utility_justification,
    'Is the persistence of lex talionis grounded in retributive desert as an end in itself, or in forward-looking utility (e.g., deterrence, social cohesion) that coincidentally aligns with desert intuitions?',
    'Cross-cultural and historical analysis of societies that reject desert-based justifications yet retain executions for utility reasons, or vice versa; experimental philosophy on moral intuitions about punishment proportionality.',
    'If desert is the true ground, the constraint''s coordination function is authentic and extraction is desert-based; if utility is the ground, the desert framing may be ex post facto justification for a utility-driven practice, potentially shifting classification toward snare if suppression increases to maintain the utility.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(desert_vs_utility_justification, empirical, 'Whether retributive desert or forward-looking utility is the primary justification for state killing.').

omega_variable(
    moral_desert_coercion_boundary,
    'To what extent does the appearance of voluntary social acceptance of lex talionis mask underlying coercion or internalized norms that would resist if moral intuitions shifted?',
    'Longitudinal studies tracking shifts in public support for death penalty alongside changes in moral reasoning about desert; analysis of jurisdictions where desert justifications were abandoned but executions persisted via other rationales.',
    'If acceptance is deeply internalized, suppression may be higher than measured (internalized component); if acceptance is superficial and utility-driven, suppression could rise if utility rationales weaken. This affects whether the constraint leans toward tangled_rope (genuine coordination) or snare (coverage for extraction).',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(moral_desert_coercion_boundary, conceptual, 'Whether social acceptance of retributive desert reflects genuine moral coordination or internalized/coercive compliance.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(state_killing_legitimacy__retributive_reading__base_d2, 0, 50).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(stat_tr_t0, state_killing_legitimacy__retributive_reading__base_d2, theater_ratio, 0, 0.1).
narrative_ontology:measurement(stat_tr_t10, state_killing_legitimacy__retributive_reading__base_d2, theater_ratio, 10, 0.1).
narrative_ontology:measurement(stat_tr_t20, state_killing_legitimacy__retributive_reading__base_d2, theater_ratio, 20, 0.11).
narrative_ontology:measurement(stat_tr_t30, state_killing_legitimacy__retributive_reading__base_d2, theater_ratio, 30, 0.11).
narrative_ontology:measurement(stat_tr_t40, state_killing_legitimacy__retributive_reading__base_d2, theater_ratio, 40, 0.12).
narrative_ontology:measurement(stat_tr_t50, state_killing_legitimacy__retributive_reading__base_d2, theater_ratio, 50, 0.12).

% Extraction over time
narrative_ontology:measurement(stat_be_t0, state_killing_legitimacy__retributive_reading__base_d2, base_extractiveness, 0, 0.75).
narrative_ontology:measurement(stat_be_t10, state_killing_legitimacy__retributive_reading__base_d2, base_extractiveness, 10, 0.77).
narrative_ontology:measurement(stat_be_t20, state_killing_legitimacy__retributive_reading__base_d2, base_extractiveness, 20, 0.79).
narrative_ontology:measurement(stat_be_t30, state_killing_legitimacy__retributive_reading__base_d2, base_extractiveness, 30, 0.8).
narrative_ontology:measurement(stat_be_t40, state_killing_legitimacy__retributive_reading__base_d2, base_extractiveness, 40, 0.81).
narrative_ontology:measurement(stat_be_t50, state_killing_legitimacy__retributive_reading__base_d2, base_extractiveness, 50, 0.82).

% Suppression requirement over time
narrative_ontology:measurement(stat_su_t0, state_killing_legitimacy__retributive_reading__base_d2, suppression_requirement, 0, 0.15).
narrative_ontology:measurement(stat_su_t10, state_killing_legitimacy__retributive_reading__base_d2, suppression_requirement, 10, 0.16).
narrative_ontology:measurement(stat_su_t20, state_killing_legitimacy__retributive_reading__base_d2, suppression_requirement, 20, 0.17).
narrative_ontology:measurement(stat_su_t30, state_killing_legitimacy__retributive_reading__base_d2, suppression_requirement, 30, 0.17).
narrative_ontology:measurement(stat_su_t40, state_killing_legitimacy__retributive_reading__base_d2, suppression_requirement, 40, 0.18).
narrative_ontology:measurement(stat_su_t50, state_killing_legitimacy__retributive_reading__base_d2, suppression_requirement, 50, 0.18).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

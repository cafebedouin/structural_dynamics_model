% ============================================================================
% CONSTRAINT STORY: state_killing_legitimacy__retributive_reading__mpvic_d1
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_state_killing_legitimacy__retributive_reading__mpvic_d1, []).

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
 *   constraint_id: state_killing_legitimacy__retributive_reading__mpvic_d1
 *   human_readable: Retributive Reading of State Killing Legitimacy
 *   domain: criminal_justice/political_philosophy/legal_theory
 *
 * SUMMARY:
 *   The retributive reading of state killing legitimacy interprets execution
 *   as a morally proportional response to murder, where the offender forfeits
 *   their life-right through desert (lex talionis). The constraint
 *   coordinates moral condemnation but extracts life from the offender and
 *   imposes psychological costs on their family. Society and some victims'
 *   families receive symbolic benefits. The framing is distinct from
 *   deterrence (which focuses on future prevention) and abolition (which
 *   rejects state killing categorically).
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(state_killing_legitimacy__retributive_reading__mpvic_d1, 0.82).
domain_priors:suppression_score(state_killing_legitimacy__retributive_reading__mpvic_d1, 0.75).
domain_priors:theater_ratio(state_killing_legitimacy__retributive_reading__mpvic_d1, 0.15).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__mpvic_d1, extractiveness, 0.82).
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__mpvic_d1, suppression_requirement, 0.75).
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__mpvic_d1, theater_ratio, 0.15).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__mpvic_d1, accessibility_collapse, 0.85).
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__mpvic_d1, resistance, 0.35).

% --- Constraint claim ---
narrative_ontology:constraint_claim(state_killing_legitimacy__retributive_reading__mpvic_d1, tangled_rope).
narrative_ontology:human_readable(state_killing_legitimacy__retributive_reading__mpvic_d1, "Retributive Reading of State Killing Legitimacy").
narrative_ontology:topic_domain(state_killing_legitimacy__retributive_reading__mpvic_d1, "criminal_justice/political_philosophy/legal_theory").

domain_priors:requires_active_enforcement(state_killing_legitimacy__retributive_reading__mpvic_d1).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(state_killing_legitimacy__retributive_reading__mpvic_d1, '768c6595-50ec-48f3-a02a-0ff3e72c2dc3').
narrative_ontology:cs_kernel_codification('768c6595-50ec-48f3-a02a-0ff3e72c2dc3', formalized).
narrative_ontology:cs_authority_grounding('768c6595-50ec-48f3-a02a-0ff3e72c2dc3', extraction).
narrative_ontology:cs_interpretation_layer_present('768c6595-50ec-48f3-a02a-0ff3e72c2dc3').
narrative_ontology:cs_reading_relation('768c6595-50ec-48f3-a02a-0ff3e72c2dc3', state_killing_legitimacy__deterrence_reading__mpvic_d1, coexists_with).
narrative_ontology:cs_reading_relation('768c6595-50ec-48f3-a02a-0ff3e72c2dc3', state_killing_legitimacy__abolition_reading__mpvic_d1, coexists_with).
narrative_ontology:cs_axiom('768c6595-50ec-48f3-a02a-0ff3e72c2dc3', foundational, proportional_desert_justifies_state_killing).
narrative_ontology:cs_axiom_status(proportional_desert_justifies_state_killing, holdable).
narrative_ontology:cs_axiom_grounding('768c6595-50ec-48f3-a02a-0ff3e72c2dc3', proportional_desert_justifies_state_killing, deontological).
narrative_ontology:cs_axiom('768c6595-50ec-48f3-a02a-0ff3e72c2dc3', foundational, moral_balance_requires_life_for_life).
narrative_ontology:cs_axiom_status(moral_balance_requires_life_for_life, holdable).
narrative_ontology:cs_axiom_grounding('768c6595-50ec-48f3-a02a-0ff3e72c2dc3', moral_balance_requires_life_for_life, deontological).
narrative_ontology:cs_created_at('768c6595-50ec-48f3-a02a-0ff3e72c2dc3', '').
narrative_ontology:cs_kernel_id(state_killing_legitimacy__retributive_reading__mpvic_d1, state_killing_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(state_killing_legitimacy__retributive_reading__mpvic_d1, society_moral_order).
narrative_ontology:constraint_beneficiary(state_killing_legitimacy__retributive_reading__mpvic_d1, victims_families_beneficiary_aspect).
narrative_ontology:constraint_victim(state_killing_legitimacy__retributive_reading__mpvic_d1, offender).
narrative_ontology:constraint_victim(state_killing_legitimacy__retributive_reading__mpvic_d1, offender_families).
narrative_ontology:constraint_vindicates(state_killing_legitimacy__retributive_reading__mpvic_d1, lex_talionis_principle).
narrative_ontology:constraint_vindicates(state_killing_legitimacy__retributive_reading__mpvic_d1, proportional_desert_theory).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the death penalty through courts, prisons, and execution teams. Justifies executions as restoring moral balance through proportional desert. Does not personally benefit from executions but maintains institutional role and authority.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__mpvic_d1, state_execution_apparatus, agenda_setter,
    institutional, generational, constrained, national).

% Receives the symbolic benefit of moral balance restoration through the offender's death. Views execution as society expressing condemnation and reaffirming shared values. Does not receive material gains but gains symbolic cohesion.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__mpvic_d1, society_moral_order, beneficiary,
    organized, generational, constrained, national).

% Some members experience closure or satisfaction from seeing the offender executed, interpreting it as society validating their loss. This benefit is psychological and varies individually; not all family members experience it.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__mpvic_d1, victims_families_beneficiary_aspect, beneficiary,
    moderate, biographical, constrained, national).

% Forfeits life as punishment for murder. Bears the full cost of the constraint through loss of life. Has no meaningful exit once sentenced; exit is legally barred by the constraint itself.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__mpvic_d1, offender, payer,
    powerless, immediate, trapped, national).

% Bear the loss of their family member without having committed the offence. Experience grief, stigma, and economic hardship. Their identity becomes fused with the role of 'family of the executed,' making exit psychologically and socially difficult.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__mpvic_d1, offender_families, payer,
    powerless, biographical, identity_locked, national).

% Argue that state killing violates human dignity and is unjust regardless of desert. Are structurally excluded from influencing the retributive framework's legitimacy within its own terms; their objections are dismissed as irrelevant to the desert calculation.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__mpvic_d1, abolitionist_advocates, excluded,
    organized, generational, mobile, national).

% Believe execution should be justified by its preventive effects, not desert. Their perspective is excluded from the retributive reading's core justification, though they may participate in broader death penalty debates.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__mpvic_d1, deterrence_theorists, excluded,
    organized, generational, mobile, national).

% Analyze the retributive framework's coherence, desert calculations, and moral foundations. Do not participate in executions or benefit from them; provide analytical commentary on the constraint's structure.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__mpvic_d1, legal_theorists, observer,
    analytical, generational, analytical, national).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Restores moral balance and societal condemnation through proportional punishment for murder.
% TRANSFER_FUNCTION: Moves the offender's life-right from the offender to society as a whole, symbolically transferring the moral debt to collective reaffirmation of norms.
% ABSENT_VOICES: Abolitionists and deterrence theorists are excluded from the retributive framework's internal legitimacy; their views on human dignity or preventive effects are not part of the desert calculation and are structurally marginalized within this reading.
% DISAPPEARANCE_RATIONALE: If the retributive framework vanished overnight, society would lack a culturally sanctioned mechanism for expressing moral outrage at murder through proportional state action. Alternatives like life imprisonment or restorative justice would need to fill the symbolic void, potentially altering how communities process extreme violence.
% FOUNDING_PROBLEM: Early societies lacked a culturally legitimate way to respond to murder that satisfied both the need for symbolic condemnation and the aversion to uncontrolled vengeance.
% FOUNDING_PROBLEM_CORROBORATION: Legal historians and anthropologists outside the retributive tradition attest that the problem of symbolic responses to extreme violence remains live in contemporary societies, citing ongoing debates about punishment meaning and the persistence of retributive intuitions in jury decisions.
narrative_ontology:disappearance_verdict(state_killing_legitimacy__retributive_reading__mpvic_d1, world_rearranges).
narrative_ontology:founding_problem_status(state_killing_legitimacy__retributive_reading__mpvic_d1, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(state_killing_legitimacy__retributive_reading__mpvic_d1, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(state_killing_legitimacy__retributive_reading__mpvic_d1, 'none', 1).
narrative_ontology:epsilon_provenance(state_killing_legitimacy__retributive_reading__mpvic_d1, 0.82, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(state_killing_legitimacy__retributive_reading__mpvic_d1_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(state_killing_legitimacy__retributive_reading__mpvic_d1, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(state_killing_legitimacy__retributive_reading__mpvic_d1_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is high (0.82) because the constraint takes the offender's life and imposes significant costs on their family without providing equivalent material compensation. Suppression is substantial (0.75) because the retributive framework depends on excluding alternative justifications (deterrence, abolition) and maintaining the desert calculation as the sole legitimate basis for execution. Theater ratio is low (0.15) because the core function—expressing moral balance through proportional desert—is seen as genuinely expressive rather than performative; most enforcement activity serves the retributive logic itself. Accessibility collapse is high (0.85) because alternatives like life imprisonment or restorative justice are viewed as failing to satisfy the retributive demand for moral balance through proportionality. Resistance is moderate (0.35) because while abolitionists and deterrence theorists object, the retributive framework maintains legitimacy through deep-rooted intuitions about desert and moral order.
 *
 * PERSPECTIVAL GAP:
 *   From the offender's position, the constraint is experienced as irreversible life forfeiture with no compensatory benefit—pure extraction. From society's position, it is experienced as the restoration of moral order through a justified, proportional response—coordination of condemnation. The engine computes this divergence from the beneficiary/victim declarations and exit options; the claimed type (tangled_rope) reflects the structural truth of simultaneous coordination and asymmetric extraction.
 *
 * DIRECTIONALITY LOGIC:
 *   The offender is the primary target (d near 1.0): they bear the full cost of life forfeiture with no benefit and no exit once sentenced. Offender families are also payers (d high): they bear loss without desert and experience identity-locked exit due to the fused role of 'family of the executed.' Society and some victims' families are beneficiaries (d near 0.0): they gain symbolic moral balance without running the execution apparatus. The state execution apparatus is the agenda_setter: it administers the constraint but does not extract personally, maintaining institutional role. The structural asymmetry creates divergent experiences: the offender sees pure extraction; society sees coordination of moral condemnation.
 *
 * MANDATROPHY ANALYSIS:
 *   The retributive framework avoids mislabeling coordination as pure extraction by retaining a genuine coordination function: the expression of societal moral balance through proportional desert. However, it combines this with asymmetric extraction—taking life from the offender and imposing costs on their family—requiring active enforcement to suppress alternative justifications (deterrence, abolition) and maintain the desert calculation as the sole legitimate basis. This hybrid structure aligns with tangled_rope, where coordination and extraction are intertwined in the same mechanism.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    desert_vs_dignity_tension,
    'Does the retributive framework''s reliance on proportional desert risk violating human dignity by treating the offender as a mere instrument for moral balance?',
    'Philosophical analysis of whether desert-based punishment can coexist with inviolable dignity, or empirical study of whether executions cause psychological harm that undermines the claimed moral benefit.',
    'If desert and dignity are structurally incompatible, the constraint leans more toward snare-like extraction; if they can be reconciled, the tangled_rope characterization holds.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(desert_vs_dignity_tension, conceptual, 'Whether proportional desert and human dignity are structurally compatible in state killing.').

omega_variable(
    family_cost_symmetry,
    'Are the psychological costs borne by offender families structurally symmetric to the benefits gained by victims'' families, or is there an asymmetric burden?',
    'Longitudinal studies comparing grief trajectories, economic impacts, and social stigma in offender families versus healing trajectories in victims'' families.',
    'If offender families bear disproportionate costs without commensurate benefits, effective extraction increases; if costs and benefits are roughly symmetric, the coordination function strengthens.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(family_cost_symmetry, empirical, 'Whether the psychological burden on offender families matches the symbolic benefit to victims'' families.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(state_killing_legitimacy__retributive_reading__mpvic_d1, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(stat_tr_t0, state_killing_legitimacy__retributive_reading__mpvic_d1, theater_ratio, 0, 0.1).
narrative_ontology:measurement(stat_tr_t6, state_killing_legitimacy__retributive_reading__mpvic_d1, theater_ratio, 6, 0.11).
narrative_ontology:measurement(stat_tr_t12, state_killing_legitimacy__retributive_reading__mpvic_d1, theater_ratio, 12, 0.12).
narrative_ontology:measurement(stat_tr_t18, state_killing_legitimacy__retributive_reading__mpvic_d1, theater_ratio, 18, 0.13).
narrative_ontology:measurement(stat_tr_t24, state_killing_legitimacy__retributive_reading__mpvic_d1, theater_ratio, 24, 0.14).
narrative_ontology:measurement(stat_tr_t30, state_killing_legitimacy__retributive_reading__mpvic_d1, theater_ratio, 30, 0.15).

% Extraction over time
narrative_ontology:measurement(stat_be_t0, state_killing_legitimacy__retributive_reading__mpvic_d1, base_extractiveness, 0, 0.7).
narrative_ontology:measurement(stat_be_t6, state_killing_legitimacy__retributive_reading__mpvic_d1, base_extractiveness, 6, 0.73).
narrative_ontology:measurement(stat_be_t12, state_killing_legitimacy__retributive_reading__mpvic_d1, base_extractiveness, 12, 0.76).
narrative_ontology:measurement(stat_be_t18, state_killing_legitimacy__retributive_reading__mpvic_d1, base_extractiveness, 18, 0.79).
narrative_ontology:measurement(stat_be_t24, state_killing_legitimacy__retributive_reading__mpvic_d1, base_extractiveness, 24, 0.81).
narrative_ontology:measurement(stat_be_t30, state_killing_legitimacy__retributive_reading__mpvic_d1, base_extractiveness, 30, 0.82).

% Suppression requirement over time
narrative_ontology:measurement(stat_su_t0, state_killing_legitimacy__retributive_reading__mpvic_d1, suppression_requirement, 0, 0.6).
narrative_ontology:measurement(stat_su_t6, state_killing_legitimacy__retributive_reading__mpvic_d1, suppression_requirement, 6, 0.63).
narrative_ontology:measurement(stat_su_t12, state_killing_legitimacy__retributive_reading__mpvic_d1, suppression_requirement, 12, 0.66).
narrative_ontology:measurement(stat_su_t18, state_killing_legitimacy__retributive_reading__mpvic_d1, suppression_requirement, 18, 0.69).
narrative_ontology:measurement(stat_su_t24, state_killing_legitimacy__retributive_reading__mpvic_d1, suppression_requirement, 24, 0.72).
narrative_ontology:measurement(stat_su_t30, state_killing_legitimacy__retributive_reading__mpvic_d1, suppression_requirement, 30, 0.75).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

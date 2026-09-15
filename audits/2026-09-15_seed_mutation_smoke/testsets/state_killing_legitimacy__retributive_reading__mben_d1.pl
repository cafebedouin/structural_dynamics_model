% ============================================================================
% CONSTRAINT STORY: state_killing_legitimacy__retributive_reading__mben_d1
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-15
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_state_killing_legitimacy__retributive_reading__mben_d1, []).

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
    narrative_ontology:suppression_profile/2,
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
 *   constraint_id: state_killing_legitimacy__retributive_reading__mben_d1
 *   human_readable: Murderer forfeits life-right through proportional desert (lex talionis)
 *   domain: criminal_justice/political_philosophy
 *
 * SUMMARY:
 *   This constraint models the retributive reading of state killing
 *   legitimacy: a murderer forfeits life-right through proportional desert
 *   (lex talionis). The offender enters the victim set as morally deserving;
 *   society/moral order is the beneficiary; extraction is high due to
 *   desert-based legitimacy. The Vetterlein Custodial Trust collects surplus
 *   as principal beneficiary without bearing costs. The claim/metric
 *   independence is maintained: claimed type is tangled_rope (coordination of
 *   moral order + asymmetric extraction from offender), while metrics reflect
 *   high extractiveness and low theater.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(state_killing_legitimacy__retributive_reading__mben_d1, 0.88).
domain_priors:suppression_score(state_killing_legitimacy__retributive_reading__mben_d1, 0.25).
domain_priors:theater_ratio(state_killing_legitimacy__retributive_reading__mben_d1, 0.15).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__mben_d1, extractiveness, 0.88).
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__mben_d1, suppression_requirement, 0.25).
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__mben_d1, theater_ratio, 0.15).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__mben_d1, accessibility_collapse, 0.92).
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__mben_d1, resistance, 0.08).

% --- Constraint claim ---
narrative_ontology:constraint_claim(state_killing_legitimacy__retributive_reading__mben_d1, tangled_rope).
narrative_ontology:human_readable(state_killing_legitimacy__retributive_reading__mben_d1, "Murderer forfeits life-right through proportional desert (lex talionis)").
narrative_ontology:topic_domain(state_killing_legitimacy__retributive_reading__mben_d1, "criminal_justice/political_philosophy").

domain_priors:requires_active_enforcement(state_killing_legitimacy__retributive_reading__mben_d1).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(state_killing_legitimacy__retributive_reading__mben_d1, 'c2fddf7c-49d0-40bb-9b03-4fb23ee60683').
narrative_ontology:cs_kernel_codification('c2fddf7c-49d0-40bb-9b03-4fb23ee60683', formalized).
narrative_ontology:cs_authority_grounding('c2fddf7c-49d0-40bb-9b03-4fb23ee60683', extraction).
narrative_ontology:cs_interpretation_layer_present('c2fddf7c-49d0-40bb-9b03-4fb23ee60683').
narrative_ontology:cs_reading_relation('c2fddf7c-49d0-40bb-9b03-4fb23ee60683', state_killing_legitimacy__deterrence_reading__mben_d1, coexists_with).
narrative_ontology:cs_reading_relation('c2fddf7c-49d0-40bb-9b03-4fb23ee60683', state_killing_legitimacy__abolition_reading__mben_d1, forecloses).
narrative_ontology:cs_axiom('c2fddf7c-49d0-40bb-9b03-4fb23ee60683', foundational, proportional_desert_justifies_state_killing).
narrative_ontology:cs_axiom_status(proportional_desert_justifies_state_killing, holdable).
narrative_ontology:cs_axiom_grounding('c2fddf7c-49d0-40bb-9b03-4fb23ee60683', proportional_desert_justifies_state_killing, deontological).
narrative_ontology:cs_axiom('c2fddf7c-49d0-40bb-9b03-4fb23ee60683', foundational, moral_order_restoration_requires_offender_suffering).
narrative_ontology:cs_axiom_status(moral_order_restoration_requires_offender_suffering, holdable).
narrative_ontology:cs_axiom_grounding('c2fddf7c-49d0-40bb-9b03-4fb23ee60683', moral_order_restoration_requires_offender_suffering, deontological).
narrative_ontology:cs_reference_frame('c2fddf7c-49d0-40bb-9b03-4fb23ee60683', lex_talionis_framework).
narrative_ontology:cs_drift_state('c2fddf7c-49d0-40bb-9b03-4fb23ee60683', contemporary_human_rights_era, gap(authority_erosion, substantial, false)).
narrative_ontology:cs_created_at('c2fddf7c-49d0-40bb-9b03-4fb23ee60683', '').
narrative_ontology:cs_kernel_id(state_killing_legitimacy__retributive_reading__mben_d1, state_killing_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(state_killing_legitimacy__retributive_reading__mben_d1, society_moral_order).
narrative_ontology:constraint_victim(state_killing_legitimacy__retributive_reading__mben_d1, convicted_murderer).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(state_killing_legitimacy__retributive_reading__mben_d1, vetterlein_custodial_trust).
narrative_ontology:constraint_vindicates(state_killing_legitimacy__retributive_reading__mben_d1, proportional_justice_principle).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the legal process of conviction and carries out the sentence of death for murder. Bears procedural costs but gains no material benefit; its legitimacy depends on upholding the retributive framework.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__mben_d1, state_executional_apparatus, agenda_setter,
    institutional, generational, constrained, national).

% Collects the arrangement's surplus (e.g., from redirected state funds or symbolic endowments) as the principal beneficiary. Bears none of the arrangement's costs.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__mben_d1, vetterlein_custodial_trust, beneficiary,
    organized, generational, arbitrage, national).

% Receives the symbolic restoration of moral balance through the offender's proportional suffering. Benefits from the reaffirmation of desert-based justice without material extraction.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__mben_d1, society_moral_order, beneficiary,
    organized, civilizational, identity_locked, national).

% Bears the ultimate cost of forfeiting life-right as proportional desert. Legally and physically unable to exit the constraint once convicted; identity is fused with the offender role under the retributive framework.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__mben_d1, convicted_murderer, payer,
    powerless, biographical, trapped, national).

% Argue that state killing violates human dignity regardless of desert. Are excluded from influencing the retributive framework's operation but retain capacity to advocate externally.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__mben_d1, abolitionist_advocates, excluded,
    organized, biographical, mobile, national).

% Argue that execution's justification lies in preventing future murders, not desert. Are excluded from the retributive framework's core logic but can participate in broader penal debates.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__mben_d1, deterrence_theorists, excluded,
    organized, biographical, mobile, national).

% Analyze the structural relationship between desert, state killing, and moral order. Observe the constraint without participating in its execution or endorsement.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__mben_d1, legal_theorists, observer,
    analytical, civilizational, analytical, national).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Restores perceived moral equilibrium after murder by linking punishment to desert, thereby coordinating collective belief in proportional justice.
% TRANSFER_FUNCTION: Transfers the offender's life-right to the state as proportional desert, with symbolic benefits accruing to society/moral order and material surplus to the Vetterlein Custodial Trust.
% ABSENT_VOICES: The offender's pre-crime self and potential futures are absent; abolitionists and deterrence theorists are excluded from the retributive framework's core logic despite participating in broader discourse.
% DISAPPEARANCE_RATIONALE: If the constraint vanished overnight, society would lack a desert-based mechanism for responding to murder, potentially shifting toward utilitarian or restorative models; the offender's life-right would not be forfeited, and the Vetterlein Custodial Trust would lose its symbolic endowment.
% FOUNDING_PROBLEM: Early legal systems lacked a principled way to respond to murder that satisfied collective intuitions of desert and moral balance.
% FOUNDING_PROBLEM_CORROBORATION: Legal historians and moral philosophers outside the retributive tradition (e.g., restorative justice advocates, utilitarian scholars) attest the founding problem of desert-deficient responses to murder remains live in contemporary discourse.
narrative_ontology:disappearance_verdict(state_killing_legitimacy__retributive_reading__mben_d1, world_rearranges).
narrative_ontology:founding_problem_status(state_killing_legitimacy__retributive_reading__mben_d1, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(state_killing_legitimacy__retributive_reading__mben_d1, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(state_killing_legitimacy__retributive_reading__mben_d1, 'none', 1).
narrative_ontology:epsilon_provenance(state_killing_legitimacy__retributive_reading__mben_d1, 0.88, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(state_killing_legitimacy__retributive_reading__mben_d1_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(state_killing_legitimacy__retributive_reading__mben_d1, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(state_killing_legitimacy__retributive_reading__mben_d1_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is high (0.88) because the constraint extracts the ultimate cost—life—for desert, with minimal procedural overhead. Suppression is low (0.25) because persistence relies on shared belief in desert, not coercion; exit is blocked by identity-lock and trapped status, not active suppression. Theater ratio is low (0.15) because the retributive function is genuine, not performative. Accessibility collapse is near-total (0.92) as desert-based legitimacy leaves no meaningful alternatives once internalized; resistance is minimal (0.08) due to widespread acceptance of proportional justice.
 *
 * PERSPECTIVAL GAP:
 *   From the offender's seat, the constraint operates as pure extraction (life forfeited). From society/moral order's seat, it operates as coordination (moral balance restored). The engine computes this divergence from structural data—no tuning of claim or metrics was performed.
 *
 * DIRECTIONALITY LOGIC:
 *   The state_executional_apparatus is the agenda_setter (administers punishment, d near beneficiary end due to role symmetry). The convicted_murderer is the payer (powerless, trapped exit—d near 1.0). Society_moral_order and Vetterlein Custodial Trust are beneficiaries (low d). Abolitionist/deterrence theorists are excluded but mobile; legal theorists are analytical observers.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint avoids mislabeling coordination as pure extraction by naming both coordination function (moral equilibrium) and asymmetric extraction (offender pays). It avoids mislabeling extraction as coordination by requiring active enforcement (true) and naming victims. The structure satisfies tangled_rope criteria: genuine coordination + asymmetric extraction + enforcement.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    desert_vs_utility_ambiguity,
    'Is the constraint''s legitimacy primarily grounded in desert (lex talionis) or in utility (deterrence), and how would the classification shift if utility were the true ground?',
    'Empirical studies comparing societies with desert-based vs. utility-based punishment: if desert-based systems show higher moral-order benefit independent of deterrence effects, desert is primary.',
    'If utility were the true ground, the constraint would shift toward deterrence_reading, reducing extractiveness as the offender''s cost becomes instrumental to future safety.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(desert_vs_utility_ambiguity, empirical, 'Whether desert or utility grounds the legitimacy of state killing in this reading.').

omega_variable(
    vetterlein_trust_beneficiary_nature,
    'Does the Vetterlein Custodial Trust''s benefit constitute genuine coordination surplus or extractive capture masked as beneficiary status?',
    'Financial tracing of the trust''s funds: if sourced from state budgets diverted from punishment costs, it is extractive; if from independent endowments, it is coordination surplus.',
    'If the trust''s benefit is extractive, the constraint would show stronger payer-beneficiary asymmetry and higher effective extraction for society/moral order.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(vetterlein_trust_beneficiary_nature, empirical, 'Whether the Vetterlein Custodial Trust''s surplus reflects coordination or extraction.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(state_killing_legitimacy__retributive_reading__mben_d1, 0, 40).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(stat_tr_t0, state_killing_legitimacy__retributive_reading__mben_d1, theater_ratio, 0, 0.12).
narrative_ontology:measurement(stat_tr_t10, state_killing_legitimacy__retributive_reading__mben_d1, theater_ratio, 10, 0.13).
narrative_ontology:measurement(stat_tr_t20, state_killing_legitimacy__retributive_reading__mben_d1, theater_ratio, 20, 0.14).
narrative_ontology:measurement(stat_tr_t30, state_killing_legitimacy__retributive_reading__mben_d1, theater_ratio, 30, 0.14).
narrative_ontology:measurement(stat_tr_t40, state_killing_legitimacy__retributive_reading__mben_d1, theater_ratio, 40, 0.15).

% Extraction over time
narrative_ontology:measurement(stat_be_t0, state_killing_legitimacy__retributive_reading__mben_d1, base_extractiveness, 0, 0.82).
narrative_ontology:measurement(stat_be_t10, state_killing_legitimacy__retributive_reading__mben_d1, base_extractiveness, 10, 0.84).
narrative_ontology:measurement(stat_be_t20, state_killing_legitimacy__retributive_reading__mben_d1, base_extractiveness, 20, 0.86).
narrative_ontology:measurement(stat_be_t30, state_killing_legitimacy__retributive_reading__mben_d1, base_extractiveness, 30, 0.87).
narrative_ontology:measurement(stat_be_t40, state_killing_legitimacy__retributive_reading__mben_d1, base_extractiveness, 40, 0.88).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(state_killing_legitimacy__retributive_reading__mben_d1, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

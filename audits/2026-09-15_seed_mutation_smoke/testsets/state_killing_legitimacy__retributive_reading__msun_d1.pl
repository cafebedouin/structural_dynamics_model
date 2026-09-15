% ============================================================================
% CONSTRAINT STORY: state_killing_legitimacy__retributive_reading__msun_d1
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-25
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_state_killing_legitimacy__retributive_reading__msun_d1, []).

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
 *   constraint_id: state_killing_legitimacy__retributive_reading__msun_d1
 *   human_readable: Retributive State Killing: Murderer Forfeits Life-Right Through Proportional Desert
 *   domain: criminal_justice/political_philosophy/legal_theory
 *
 * SUMMARY:
 *   The retributive reading of state killing holds that a murderer forfeits
 *   their life-right through proportional desert (lex talionis). The
 *   constraint is not the act of killing itself, but the standing arrangement
 *   that legitimizes state execution on desert-based grounds. This reading
 *   sees the offender as entering the victim set as morally deserving of
 *   forfeiture, society/moral order as the beneficiary of symbolic
 *   rebalancing, and extracts high legitimacy from desert-based
 *   justification. The arrangement carries a sunset clause: it terminates on
 *   31 December 2031 unless affirmatively renewed, and no renewal has been
 *   enacted. The claim/metric divergence is intentional: the constraint is
 *   claimed as tangled_rope (coordination of moral order via desert-based
 *   response, asymmetric extraction of life from offenders) while the metrics
 *   reflect high extractiveness (0.85) from the offender's perspective,
 *   moderate suppression (0.4) as the constraint relies more on moral
 *   acceptance than coercion, and low theater (0.1) as the function is seen
 *   as substantively just, not performative.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(state_killing_legitimacy__retributive_reading__msun_d1, 0.85).
domain_priors:suppression_score(state_killing_legitimacy__retributive_reading__msun_d1, 0.4).
domain_priors:theater_ratio(state_killing_legitimacy__retributive_reading__msun_d1, 0.1).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__msun_d1, extractiveness, 0.85).
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__msun_d1, suppression_requirement, 0.4).
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__msun_d1, theater_ratio, 0.1).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__msun_d1, accessibility_collapse, 0.2).
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__msun_d1, resistance, 0.75).

% --- Constraint claim ---
narrative_ontology:constraint_claim(state_killing_legitimacy__retributive_reading__msun_d1, tangled_rope).
narrative_ontology:human_readable(state_killing_legitimacy__retributive_reading__msun_d1, "Retributive State Killing: Murderer Forfeits Life-Right Through Proportional Desert").
narrative_ontology:topic_domain(state_killing_legitimacy__retributive_reading__msun_d1, "criminal_justice/political_philosophy/legal_theory").

domain_priors:requires_active_enforcement(state_killing_legitimacy__retributive_reading__msun_d1).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(state_killing_legitimacy__retributive_reading__msun_d1, '9f8ed84e-0b7d-44a3-a444-228c3cbe9b84').
narrative_ontology:cs_kernel_codification('9f8ed84e-0b7d-44a3-a444-228c3cbe9b84', formalized).
narrative_ontology:cs_authority_grounding('9f8ed84e-0b7d-44a3-a444-228c3cbe9b84', extraction).
narrative_ontology:cs_interpretation_layer_present('9f8ed84e-0b7d-44a3-a444-228c3cbe9b84').
narrative_ontology:cs_reading_relation('9f8ed84e-0b7d-44a3-a444-228c3cbe9b84', state_killing_legitimacy__deterrence_reading__msun_d1, coexists_with).
narrative_ontology:cs_reading_relation('9f8ed84e-0b7d-44a3-a444-228c3cbe9b84', state_killing_legitimacy__abolition_reading__msun_d1, forecloses).
narrative_ontology:cs_axiom('9f8ed84e-0b7d-44a3-a444-228c3cbe9b84', foundational, lex_talionis_proportional_desert).
narrative_ontology:cs_axiom_status(lex_talionis_proportional_desert, holdable).
narrative_ontology:cs_axiom_grounding('9f8ed84e-0b7d-44a3-a444-228c3cbe9b84', lex_talionis_proportional_desert, deontological).
narrative_ontology:cs_axiom('9f8ed84e-0b7d-44a3-a444-228c3cbe9b84', foundational, state_has_moral_authority_to_kill).
narrative_ontology:cs_axiom_status(state_has_moral_authority_to_kill, holdable).
narrative_ontology:cs_axiom_grounding('9f8ed84e-0b7d-44a3-a444-228c3cbe9b84', state_has_moral_authority_to_kill, deontological).
narrative_ontology:cs_reference_frame('9f8ed84e-0b7d-44a3-a444-228c3cbe9b84', lex_talionis_as_moral_balance).
narrative_ontology:cs_drift_state('9f8ed84e-0b7d-44a3-a444-228c3cbe9b84', contemporary_human_rights_era, gap(authority_erosion, substantial, false)).
narrative_ontology:cs_created_at('9f8ed84e-0b7d-44a3-a444-228c3cbe9b84', '').
narrative_ontology:cs_kernel_id(state_killing_legitimacy__retributive_reading__msun_d1, state_killing_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(state_killing_legitimacy__retributive_reading__msun_d1, society_moral_order).
narrative_ontology:constraint_victim(state_killing_legitimacy__retributive_reading__msun_d1, convicted_murderers).
narrative_ontology:constraint_vindicates(state_killing_legitimacy__retributive_reading__msun_d1, lex_talionis_principle).
narrative_ontology:constraint_vindicates(state_killing_legitimacy__retributive_reading__msun_d1, proportional_desert_theory).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Individuals legally convicted of murder who are subject to state execution. Their life-right is forfeited as proportional desert for the crime. Exit is blocked by identity-lock: the moral framework holds that they have forfeited the right to live, making survival morally incoherent from their own perspective if they accept the retributive premise.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__msun_d1, convicted_murderers, payer,
    powerless, biographical, identity_locked, national).

% The collective moral framework that upholds lex talionis as just. Benefits from the symbolic rebalancing of the moral order through execution, seeing it as necessary for societal coherence and the upholding of justice. Does not administer the constraint but gains legitimacy from its operation.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__msun_d1, society_moral_order, beneficiary,
    organized, generational, constrained, national).

% The state apparatus (courts, corrections, executive) that administers the death penalty. Sets the agenda for enforcement, determines eligibility, and carries out the killing. Extracts no direct material gain but upholds the retributive framework as part of its legitimacy.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__msun_d1, judicial_state, agenda_setter,
    institutional, generational, constrained, national).

% Activists and moral agents who argue that state killing violates human dignity regardless of desert. They are excluded from the conversation within the retributive framework, which does not entertain abolition as a live option.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__msun_d1, abolitionist_advocates, excluded,
    moderate, biographical, mobile, national).

% Scholars who analyze the retributive reading of state killing as one interpretation of the kernel. They do not participate in the constraint's operation but map its structure and implications.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__msun_d1, legal_theorists, observer,
    analytical, generational, analytical, national).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Upholds the moral coherence of society by providing a socially sanctioned response to murder that affirms the value of the victim's life through proportional societal response.
% TRANSFER_FUNCTION: Transfers the life-right of the convicted murderer to the symbolic balance of the moral order, where society claims the offender has forfeited what they took from the victim.
% ABSENT_VOICES: Abolitionist advocates and those who believe state killing is inherently degrading, regardless of desert. They are excluded from the retributive framework's discourse and would argue that no desert can justify the taking of a life by the state.
% DISAPPEARANCE_RATIONALE: If the retributive constraint vanished overnight, the state would lack a desert-based justification for killing convicted murderers. Executions would cease or shift to other justifications (e.g., deterrence, incapacitation), and the moral order would need to reorganize its response to murder around alternative principles.
% FOUNDING_PROBLEM: How to respond to murder in a way that affirms the value of the victim's life and maintains societal moral coherence without descending into vengeful chaos or private retribution.
% FOUNDING_PROBLEM_CORROBORATION: Retributive theorists and victim advocacy groups attest that the founding problem is still live, citing ongoing societal distress at unanswered murder and the need for a morally coherent public response. Abolitionist and deterrence readings from outside the beneficiary set corroborate that the problem of responding to murder remains contested.
narrative_ontology:disappearance_verdict(state_killing_legitimacy__retributive_reading__msun_d1, world_rearranges).
narrative_ontology:founding_problem_status(state_killing_legitimacy__retributive_reading__msun_d1, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(state_killing_legitimacy__retributive_reading__msun_d1, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(state_killing_legitimacy__retributive_reading__msun_d1, 'none', 1).
narrative_ontology:epsilon_provenance(state_killing_legitimacy__retributive_reading__msun_d1, 0.85, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(state_killing_legitimacy__retributive_reading__msun_d1_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(state_killing_legitimacy__retributive_reading__msun_d1, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(state_killing_legitimacy__retributive_reading__msun_d1_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is high (0.85) because the constraint extracts the life-right from offenders as its core function, which is experienced as total loss. Suppression is moderate (0.4) because persistence relies more on shared moral belief than active coercion—though state enforcement is required, the constraint does not need high suppression to persist where the retributive premise is accepted. Theater ratio is low (0.1) because the function is seen as substantively aligning desert with punishment, not as theatrical compliance. Accessibility collapse is low (0.2) because alternatives like life imprisonment or restorative justice remain conceivable and advocated, even if rejected within this framework. Resistance is high (0.75) because abolitionists and others actively resist the constraint on moral grounds.
 *
 * PERSPECTIVAL GAP:
 *   From the offender's seat, the constraint is experienced as absolute extraction (loss of life) with moral justification that may feel alien or imposed. From the beneficiary seat (society/moral order), it is experienced as coordination that restores moral balance. The engine computes this divergence from the structural data—beneficiary/victim declarations and exit options—without needing override.
 *
 * DIRECTIONALITY LOGIC:
 *   Convicted murderers are full targets (d ≈ 1.0): they bear the total cost of life-forfeiture with no compensating benefit within the framework. Society/moral order is beneficiary (d ≈ 0.0): gains symbolic coherence and moral satisfaction without running the constraint. Judicial state is agenda_setter (d ≈ 0.5): administers the constraint but extracts no direct life-right; its power is procedural, not extractive. The identity_locked exit for offenders reflects the internalized moral belief that they have forfeited the right to live, making exit incoherent even if physically possible.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint is not mandatrophy-resolved because the founding problem (responding to murder in a way that affirms victim value and societal coherence) remains live. The sunset clause (expiry 2031) acknowledges transience, but the constraint persists as a live retributive response to murder, not as inert performance. If the problem were seen as dead (e.g., if society no longer valued retributive balance), the arrangement would qualify as piton, but the live founding problem prevents this.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    commiter_kernel_reading,
    'Is this constraint one reading of the state_killing_legitimacy kernel, specifically the retributive_reading?',
    'Comparative analysis of the deterrence_reading and abolition_reading constraint stories to confirm structural differences in beneficiary/victim sets and extractiveness.',
    'If confirmed, this reading''s structural delta (offender as victim, society as beneficiary, high desert-based ε) is validated as a distinct constraint from sibling readings.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(commiter_kernel_reading, empirical, 'Committer structure: kernel_id and reading_id').

omega_variable(
    moral_desert_vs_extrinsic_justification,
    'Is the high extractiveness in this reading grounded in intrinsic moral desert, or is it exacerbated by extrinsic factors like political exploitation of the retributive framework?',
    'Historical analysis of whether execution rates correlate more with murder rates (intrinsic desert) or with political cycles and partisan exploitation (extrinsic).',
    'If extrinsic factors dominate, the effective extraction may be higher than desert alone justifies, pushing the constraint toward snare-like behavior despite its retributive framing.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(moral_desert_vs_extrinsic_justification, conceptual, 'Whether desert-based legitimacy is pure or exploited').

omega_variable(
    sunset_clause_enforceability,
    'Will the sunset clause (expiry 2031) be honored, or will the constraint persist beyond its term through inertial renewal or reinterpretation?',
    'Political and legal analysis of renewal efforts as 2031 approaches, and institutional habits regarding constraint persistence.',
    'If the constraint persists past 2031 without renewal, it may degrade into a piton (theatrical maintenance) despite its original transgressive intent, altering its classification over time.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(sunset_clause_enforceability, preference, 'Likelihood of sunset clause being honored').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(state_killing_legitimacy__retributive_reading__msun_d1, 2024, 2031).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(stat_tr_t2024, state_killing_legitimacy__retributive_reading__msun_d1, theater_ratio, 2024, 0.08).
narrative_ontology:measurement(stat_tr_t2026, state_killing_legitimacy__retributive_reading__msun_d1, theater_ratio, 2026, 0.09).
narrative_ontology:measurement(stat_tr_t2028, state_killing_legitimacy__retributive_reading__msun_d1, theater_ratio, 2028, 0.09).
narrative_ontology:measurement(stat_tr_t2030, state_killing_legitimacy__retributive_reading__msun_d1, theater_ratio, 2030, 0.1).
narrative_ontology:measurement(stat_tr_t2031, state_killing_legitimacy__retributive_reading__msun_d1, theater_ratio, 2031, 0.1).

% Extraction over time
narrative_ontology:measurement(stat_be_t2024, state_killing_legitimacy__retributive_reading__msun_d1, base_extractiveness, 2024, 0.78).
narrative_ontology:measurement(stat_be_t2026, state_killing_legitimacy__retributive_reading__msun_d1, base_extractiveness, 2026, 0.8).
narrative_ontology:measurement(stat_be_t2028, state_killing_legitimacy__retributive_reading__msun_d1, base_extractiveness, 2028, 0.82).
narrative_ontology:measurement(stat_be_t2030, state_killing_legitimacy__retributive_reading__msun_d1, base_extractiveness, 2030, 0.84).
narrative_ontology:measurement(stat_be_t2031, state_killing_legitimacy__retributive_reading__msun_d1, base_extractiveness, 2031, 0.85).

% Suppression requirement over time
narrative_ontology:measurement(stat_su_t2024, state_killing_legitimacy__retributive_reading__msun_d1, suppression_requirement, 2024, 0.35).
narrative_ontology:measurement(stat_su_t2026, state_killing_legitimacy__retributive_reading__msun_d1, suppression_requirement, 2026, 0.37).
narrative_ontology:measurement(stat_su_t2028, state_killing_legitimacy__retributive_reading__msun_d1, suppression_requirement, 2028, 0.38).
narrative_ontology:measurement(stat_su_t2030, state_killing_legitimacy__retributive_reading__msun_d1, suppression_requirement, 2030, 0.39).
narrative_ontology:measurement(stat_su_t2031, state_killing_legitimacy__retributive_reading__msun_d1, suppression_requirement, 2031, 0.4).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

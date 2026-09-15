% ============================================================================
% CONSTRAINT STORY: state_killing_legitimacy__retributive_reading__msun_d3
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_state_killing_legitimacy__retributive_reading__msun_d3, []).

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
    narrative_ontology:stakeholder_secondary_role/3,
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
    narrative_ontology:cs_created_at/2,
    narrative_ontology:epsilon_provenance/5,
    narrative_ontology:human_readable/2,
    narrative_ontology:topic_domain/2.

/* ==========================================================================
   1. NARRATIVE CONTEXT
   ========================================================================== */

/**
 * CONSTRAINT IDENTIFICATION
 *   constraint_id: state_killing_legitimacy__retributive_reading__msun_d3
 *   human_readable: State Killing Legitimacy — Retributive Reading (Lex Talionis)
 *   domain: legal/political
 *
 * SUMMARY:
 *   The retributive reading of state killing legitimacy holds that a murderer
 *   forfeits their right to life through proportional desert (lex talionis),
 *   making execution a morally justified response rather than a mere
 *   instrumental tool. This constraint arranges society such that the state
 *   administers lethal punishment to those deemed to have violated the moral
 *   order through murder, with the stated purpose of restoring balance
 *   through desert-based justice. The arrangement includes an explicit sunset
 *   clause, terminating on December 31, 2031 unless renewed. The beneficiary
 *   is society's moral order, understood as the collective interest in seeing
 *   moral balance restored; the victim is the murderer, who is understood to
 *   have forfeited their life-right through their act. The constraint is
 *   actively enforced, requiring state apparatuses to investigate, prosecute,
 *   and carry out executions.
 *
 * KEY AGENTS:
 *   - murderer: Primary target (powerless/identity_locked) — bears extraction through forfeiture of life-right
 *   - society_moral_order: Primary beneficiary (institutional/arbitrage) — benefits from restoration of moral balance
 *   - judiciary_prosecution: Agenda_setter (organized/constrained) — administers the constraint through legal proceedings
 *   - executioner: Secondary actor (moderate/constrained) — carries out the lethal act under state authority
 *   - abolitionist_advocate: Excluded (powerless/mobile) — would object to the constraint's legitimacy but is excluded from formal deliberation
 *   - legal_theorist: Analytical observer — sees full structure of desert, enforcement, and moral claims
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(state_killing_legitimacy__retributive_reading__msun_d3, 0.78).
domain_priors:suppression_score(state_killing_legitimacy__retributive_reading__msun_d3, 0.85).
domain_priors:theater_ratio(state_killing_legitimacy__retributive_reading__msun_d3, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__msun_d3, extractiveness, 0.78).
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__msun_d3, suppression_requirement, 0.85).
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__msun_d3, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__msun_d3, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__msun_d3, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(state_killing_legitimacy__retributive_reading__msun_d3, tangled_rope).
narrative_ontology:human_readable(state_killing_legitimacy__retributive_reading__msun_d3, "State Killing Legitimacy — Retributive Reading (Lex Talionis)").
narrative_ontology:topic_domain(state_killing_legitimacy__retributive_reading__msun_d3, "legal/political").

domain_priors:requires_active_enforcement(state_killing_legitimacy__retributive_reading__msun_d3).
narrative_ontology:has_sunset_clause(state_killing_legitimacy__retributive_reading__msun_d3).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(state_killing_legitimacy__retributive_reading__msun_d3, '6aaf6ffa-ac89-4c1e-b8ed-6310820d930b').
narrative_ontology:cs_kernel_codification('6aaf6ffa-ac89-4c1e-b8ed-6310820d930b', formalized).
narrative_ontology:cs_authority_grounding('6aaf6ffa-ac89-4c1e-b8ed-6310820d930b', extraction).
narrative_ontology:cs_interpretation_layer_present('6aaf6ffa-ac89-4c1e-b8ed-6310820d930b').
narrative_ontology:cs_reading_relation('6aaf6ffa-ac89-4c1e-b8ed-6310820d930b', state_killing_legitimacy__deterrence_reading__msun_d3, coexists_with).
narrative_ontology:cs_reading_relation('6aaf6ffa-ac89-4c1e-b8ed-6310820d930b', state_killing_legitimacy__abolition_reading__msun_d3, coexists_with).
narrative_ontology:cs_axiom('6aaf6ffa-ac89-4c1e-b8ed-6310820d930b', foundational, proportional_desert_justifies_state_killing).
narrative_ontology:cs_axiom_status(proportional_desert_justifies_state_killing, holdable).
narrative_ontology:cs_axiom_grounding('6aaf6ffa-ac89-4c1e-b8ed-6310820d930b', proportional_desert_justifies_state_killing, deontological).
narrative_ontology:cs_created_at('6aaf6ffa-ac89-4c1e-b8ed-6310820d930b', '').
narrative_ontology:cs_kernel_id(state_killing_legitimacy__retributive_reading__msun_d3, state_killing_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(state_killing_legitimacy__retributive_reading__msun_d3, society_moral_order).
narrative_ontology:constraint_victim(state_killing_legitimacy__retributive_reading__msun_d3, murderer).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(state_killing_legitimacy__retributive_reading__msun_d3, executioner).
narrative_ontology:constraint_victim(state_killing_legitimacy__retributive_reading__msun_d3, executioner).
narrative_ontology:constraint_vindicates(state_killing_legitimacy__retributive_reading__msun_d3, proportional_justice_principle).
narrative_ontology:constraint_vindicates(state_killing_legitimacy__retributive_reading__msun_d3, moral_desert_theory).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Has forfeited their right to life through the murderous act, according to the retributive framework. Faces state-administered execution as punishment, with no ability to appeal the desert-based verdict once guilt is established. Their exit is identity-locked: the moral identity of 'murderer' is socially fixed and the penalty is irrevocable.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__msun_d3, murderer, payer,
    powerless, biographical, identity_locked, national).

% Benefits from the restoration of moral balance through proportional punishment. Sees the execution of murderers as satisfying the demand for desert-based justice, reinforcing collective moral intuitions. Does not administer the constraint but gains vicarious satisfaction from its operation.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__msun_d3, society_moral_order, beneficiary,
    institutional, generational, arbitrage, national).

% Sets the agenda for applying the retributive constraint through charging decisions, trial proceedings, and sentencing recommendations. Administers the constraint by determining who qualifies as having forfeited life-right and overseeing the execution process. Their exit is constrained by professional role, institutional trust, and career dependence on the legal system.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__msun_d3, judiciary_prosecution, agenda_setter,
    organized, biographical, constrained, national).

% Carries out the lethal act of execution under state authority. Bears the psychological burden of being the agent of state killing but may derive secondary satisfaction from upholding the moral order. Their exit is constrained by institutional role, specialized training, and social stigma associated with the function.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__msun_d3, executioner, payer,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(state_killing_legitimacy__retributive_reading__msun_d3, executioner, beneficiary).

% Would object to the constraint's legitimacy on grounds that state killing violates human dignity regardless of desert. Is excluded from formal deliberation on punishment policy in retentionist jurisdictions but can advocate through civil society, media, and international channels.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__msun_d3, abolitionist_advocate, excluded,
    powerless, biographical, mobile, national).

% Analyzes the full structure of desert, enforcement, and moral claims underlying the constraint. Neither benefits nor bears costs directly but contributes to the intellectual discourse surrounding retributive justice.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__msun_d3, legal_theorist, observer,
    analytical, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(state_killing_legitimacy__retributive_reading__msun_d3, society_moral_order).
narrative_ontology:fixing_cost_class(state_killing_legitimacy__retributive_reading__msun_d3, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Restores moral balance through proportional desert, satisfying the collective intuition that murder demands a life-for-life response.
% TRANSFER_FUNCTION: Moves the right to life from the murderer to the state, which then extinguishes it as a proportional response to the murderous act.
% ABSENT_VOICES: Abolitionists and proponents of restorative justice would object if present; they are excluded from formal policy-making in retentionist systems but operate through advocacy channels.
% DISAPPEARANCE_RATIONALE: If the constraint vanished overnight, murderers would no longer face execution as a proportional desert-based penalty. The state would need to rely on alternative punishments (life imprisonment, restorative programs), and society's moral order would need to find other ways to satisfy the demand for desert or transition to alternative justice frameworks.
% FOUNDING_PROBLEM: Early societies lacked a standardized response to murder that satisfied collective moral intuitions about proportional desert, leading to vendettas, inconsistent vengeance, or perceived impunity.
% FOUNDING_PROBLEM_CORROBORATION: Historical anthropologists and legal historians outside the benefiting parties attest that the founding problem of inconsistent responses to murder was live in pre-state societies and remains contested in contemporary discourse, with abolitionists arguing it is solved through incarceration and retentionists arguing it persists due to enduring moral intuitions.
narrative_ontology:disappearance_verdict(state_killing_legitimacy__retributive_reading__msun_d3, world_rearranges).
narrative_ontology:founding_problem_status(state_killing_legitimacy__retributive_reading__msun_d3, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(state_killing_legitimacy__retributive_reading__msun_d3, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(state_killing_legitimacy__retributive_reading__msun_d3, 'none', 1).
narrative_ontology:epsilon_provenance(state_killing_legitimacy__retributive_reading__msun_d3, 0.78, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(state_killing_legitimacy__retributive_reading__msun_d3_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(state_killing_legitimacy__retributive_reading__msun_d3, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(state_killing_legitimacy__retributive_reading__msun_d3_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extensiveness is high (0.78) because the constraint extracts the ultimate penalty — life — from those deemed to have violated moral desert. Suppression is higher (0.85) because persistence depends on actively preventing challenges to the desert thesis, including abolitionist arguments and procedural safeguards. Theater ratio is moderate (0.4) because while the moral coordination function is genuine, a significant share of enforcement activity maintains the appearance of desert rather than engaging with its philosophical foundations. Accessibility collapse is mid-range (0.5) because alternatives like life imprisonment or restorative justice exist but are viewed as failing to satisfy the desert requirement. Resistance is moderate (0.6) because abolitionist and procedural reform movements actively contest the constraint, though they face significant ideological and institutional barriers.
 *
 * PERSPECTIVAL GAP:
 *   From the beneficiary/moral-order seat, the constraint appears as genuine coordination restoring moral equilibrium through desert. From the victim/murderer seat, the same structure operates as asymmetric extraction of life through state-sanctioned killing. The engine computes this divergence from the structural data — the beneficiary/victim declarations map directly to real structural relationships where one side gains moral satisfaction and the other loses life-right.
 *
 * DIRECTIONALITY LOGIC:
 *   The murderer is the structural target (bears the cost of life forfeiture, identity-locked due to the irrevocable nature of the penalty and societal branding — d near 1.0). Society/moral order is the beneficiary (gains restoration of moral balance through vicarious satisfaction of desert — d near 0.0). The judiciary and prosecution are agenda_setters (administer the constraint, constrained exit due to institutional role and professional identity — d near 0.2). The executioner sits near symmetric (carries out the act but derives no direct benefit, constrained by role and institutional trust — d near 0.5). Abolitionist advocates are excluded rather than coordinated — their exclusion is the enforcement object itself.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint prevents mislabeling coordination as pure extraction by acknowledging its genuine coordination function: restoring moral balance through proportional desert. It avoids mislabeling pure extraction as coordination by requiring active enforcement to suppress abolitionist challenges and procedural alternatives, revealing the extraction component. The sunset clause (expiry 2031) acknowledges that the arrangement is not eternal but tied to a specific moral-political epoch, preventing inertial persistence without justification.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    desert_legitimacy_source,
    'Is the legitimacy of retributive state killing grounded in objective moral desert or in socially constructed norms of vengeance?',
    'Cross-cultural longitudinal study of societies with and without lex talionis provisions, measuring stability of moral intuitions about proportional punishment independent of legal codification.',
    'If desert is objective and universal, the constraint leans toward mountain; if socially constructed, its extractiveness is contingent on prevailing norms and susceptible to abolitionist reframing.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(desert_legitimacy_source, empirical, 'Source of legitimacy for desert-based punishment').

omega_variable(
    victim_set_boundary,
    'Does the victim set in retributive justice include only the direct offender, or does it extend to those who benefit from or enable the murderous act?',
    'Comparative legal analysis of accessory liability doctrines in retributive versus consequentialist systems, tracing historical expansions of culpability beyond the principal actor.',
    'If the victim set is limited to the direct perpetrator, extraction is narrowly focused; if it extends to enablers and beneficiaries, the constraint coordinates broader social control while extracting from a wider pool.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(victim_set_boundary, conceptual, 'Scope of moral desert in retributive frameworks').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(state_killing_legitimacy__retributive_reading__msun_d3, 0, 8).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(stat_tr_t0, state_killing_legitimacy__retributive_reading__msun_d3, theater_ratio, 0, 0.25).
narrative_ontology:measurement(stat_tr_t2, state_killing_legitimacy__retributive_reading__msun_d3, theater_ratio, 2, 0.3).
narrative_ontology:measurement(stat_tr_t4, state_killing_legitimacy__retributive_reading__msun_d3, theater_ratio, 4, 0.35).
narrative_ontology:measurement(stat_tr_t6, state_killing_legitimacy__retributive_reading__msun_d3, theater_ratio, 6, 0.4).
narrative_ontology:measurement(stat_tr_t8, state_killing_legitimacy__retributive_reading__msun_d3, theater_ratio, 8, 0.42).

% Extraction over time
narrative_ontology:measurement(stat_be_t0, state_killing_legitimacy__retributive_reading__msun_d3, base_extractiveness, 0, 0.6).
narrative_ontology:measurement(stat_be_t2, state_killing_legitimacy__retributive_reading__msun_d3, base_extractiveness, 2, 0.65).
narrative_ontology:measurement(stat_be_t4, state_killing_legitimacy__retributive_reading__msun_d3, base_extractiveness, 4, 0.7).
narrative_ontology:measurement(stat_be_t6, state_killing_legitimacy__retributive_reading__msun_d3, base_extractiveness, 6, 0.75).
narrative_ontology:measurement(stat_be_t8, state_killing_legitimacy__retributive_reading__msun_d3, base_extractiveness, 8, 0.78).

% Suppression requirement over time
narrative_ontology:measurement(stat_su_t0, state_killing_legitimacy__retributive_reading__msun_d3, suppression_requirement, 0, 0.7).
narrative_ontology:measurement(stat_su_t2, state_killing_legitimacy__retributive_reading__msun_d3, suppression_requirement, 2, 0.75).
narrative_ontology:measurement(stat_su_t4, state_killing_legitimacy__retributive_reading__msun_d3, suppression_requirement, 4, 0.8).
narrative_ontology:measurement(stat_su_t6, state_killing_legitimacy__retributive_reading__msun_d3, suppression_requirement, 6, 0.83).
narrative_ontology:measurement(stat_su_t8, state_killing_legitimacy__retributive_reading__msun_d3, suppression_requirement, 8, 0.85).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(state_killing_legitimacy__retributive_reading__msun_d3, identity_coordination).
narrative_ontology:boltzmann_floor_override(state_killing_legitimacy__retributive_reading__msun_d3, 0.1).
narrative_ontology:affects_constraint(state_killing_legitimacy__retributive_reading__msun_d3, state_killing_legitimacy__deterrence_reading__msun_d3).
narrative_ontology:affects_constraint(state_killing_legitimacy__retributive_reading__msun_d3, state_killing_legitimacy__abolition_reading__msun_d3).

% DUAL FORMULATION NOTE:
% This constraint forms a family with deterrence and abolition readings of the state_killing_legitimacy kernel. The retributive reading differs by grounding legitimacy in moral desert rather than utility or intrinsic dignity, creating distinct victim/beneficiary structures and extraction profiles. The readings coexist in public discourse but are structurally incompatible within a single legal framework due to conflicting foundations for state killing legitimacy.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

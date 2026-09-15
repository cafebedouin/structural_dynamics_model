% ============================================================================
% CONSTRAINT STORY: state_killing_legitimacy__retributive_reading__mvic_d1
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_state_killing_legitimacy__retributive_reading__mvic_d1, []).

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
    narrative_ontology:suppression_profile/2,
    narrative_ontology:coordination_type/2,
    narrative_ontology:boltzmann_floor_override/2,
    constraint_indexing:constraint_classification/3,
    narrative_ontology:constraint_stakeholder/7,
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
 *   constraint_id: state_killing_legitimacy__retributive_reading__mvic_d1
 *   human_readable: Retributive State Killing Legitimacy
 *   domain: criminal_justice/political_philosophy
 *
 * SUMMARY:
 *   The retributive reading of state killing legitimacy holds that a murderer
 *   forfeits their life-right through proportional desert (lex talionis),
 *   making execution a morally justified restoration of balance rather than
 *   mere killing. The offender is seen as deserving of death due to the moral
 *   gravity of their act, while society/moral order benefits from the
 *   reassertion of justice. The Ossary Ferrymen's Guild carries out the
 *   killing, bearing the psychological and spiritual burden without receiving
 *   benefits or being able to exit the role. This reading contrasts with
 *   deterrence (which sees execution as a future-preventing signal) and
 *   abolition (which rejects state killing as inherently violative of
 *   dignity).
 *
 * KEY AGENTS:
 *   - convicted_murderer: Primary target (powerless/exit: trapped) — bears extraction as morally deserving of death
 *   - society_moral_order: Primary beneficiary (organized/exit: mobile) — benefits from desert-based legitimacy
 *   - ossary_ferrymen_guild: Cost-bearer (powerless/exit: identity_locked) — performs killings, bears burden, cannot exit
 *   - abolitionist_advocate: Analytical observer — sees full structure
 *   - deterrence_theorist: Analytical observer — sees full structure
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(state_killing_legitimacy__retributive_reading__mvic_d1, 0.85).
domain_priors:suppression_score(state_killing_legitimacy__retributive_reading__mvic_d1, 0.4).
domain_priors:theater_ratio(state_killing_legitimacy__retributive_reading__mvic_d1, 0.15).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__mvic_d1, extractiveness, 0.85).
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__mvic_d1, suppression_requirement, 0.4).
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__mvic_d1, theater_ratio, 0.15).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__mvic_d1, accessibility_collapse, 0.9).
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__mvic_d1, resistance, 0.2).

% --- Constraint claim ---
narrative_ontology:constraint_claim(state_killing_legitimacy__retributive_reading__mvic_d1, tangled_rope).
narrative_ontology:human_readable(state_killing_legitimacy__retributive_reading__mvic_d1, "Retributive State Killing Legitimacy").
narrative_ontology:topic_domain(state_killing_legitimacy__retributive_reading__mvic_d1, "criminal_justice/political_philosophy").

domain_priors:requires_active_enforcement(state_killing_legitimacy__retributive_reading__mvic_d1).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(state_killing_legitimacy__retributive_reading__mvic_d1, '10684f3a-b722-40ba-8c48-f7d848829281').
narrative_ontology:cs_kernel_codification('10684f3a-b722-40ba-8c48-f7d848829281', formalized).
narrative_ontology:cs_authority_grounding('10684f3a-b722-40ba-8c48-f7d848829281', extraction).
narrative_ontology:cs_interpretation_layer_present('10684f3a-b722-40ba-8c48-f7d848829281').
narrative_ontology:cs_reading_relation('10684f3a-b722-40ba-8c48-f7d848829281', state_killing_legitimacy__deterrence_reading__mvic_d1, coexists_with).
narrative_ontology:cs_reading_relation('10684f3a-b722-40ba-8c48-f7d848829281', state_killing_legitimacy__abolition_reading__mvic_d1, forecloses).
narrative_ontology:cs_axiom('10684f3a-b722-40ba-8c48-f7d848829281', foundational, proportional_desert_justifies_state_killing).
narrative_ontology:cs_axiom_status(proportional_desert_justifies_state_killing, holdable).
narrative_ontology:cs_axiom_grounding('10684f3a-b722-40ba-8c48-f7d848829281', proportional_desert_justifies_state_killing, deontological).
narrative_ontology:cs_axiom('10684f3a-b722-40ba-8c48-f7d848829281', foundational, life_rights_are_forfeitable_by_grave_moral_wrongdoing).
narrative_ontology:cs_axiom_status(life_rights_are_forfeitable_by_grave_moral_wrongdoing, holdable).
narrative_ontology:cs_axiom_grounding('10684f3a-b722-40ba-8c48-f7d848829281', life_rights_are_forfeitable_by_grave_moral_wrongdoing, deontological).
narrative_ontology:cs_reference_frame('10684f3a-b722-40ba-8c48-f7d848829281', lex_talionis_restorative_justice).
narrative_ontology:cs_drift_state('10684f3a-b722-40ba-8c48-f7d848829281', contemporary_human_rights_era, gap(authority_erosion, substantial, false)).
narrative_ontology:cs_created_at('10684f3a-b722-40ba-8c48-f7d848829281', '').
narrative_ontology:cs_kernel_id(state_killing_legitimacy__retributive_reading__mvic_d1, state_killing_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(state_killing_legitimacy__retributive_reading__mvic_d1, society_moral_order).
narrative_ontology:constraint_victim(state_killing_legitimacy__retributive_reading__mvic_d1, convicted_murderer).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(state_killing_legitimacy__retributive_reading__mvic_d1, ossary_ferrymen_guild).
narrative_ontology:constraint_vindicates(state_killing_legitimacy__retributive_reading__mvic_d1, lex_talionis_principle).
narrative_ontology:constraint_vindicates(state_killing_legitimacy__retributive_reading__mvic_d1, proportional_desert_theory).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Has been found guilty of murder and is subject to state execution. Bears the cost of losing their life-right based on desert claims, receives no benefit from the arrangement, and cannot exit the fate once convicted.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__mvic_d1, convicted_murderer, payer,
    powerless, immediate, trapped, national).

% Benefits from the reassertion of moral balance through proportional desert. Gains include restored faith in justice, reinforcement of moral boundaries, and catharsis from seeing desert carried out. Can exit the benefit if moral evolution shifts away from retributive frameworks.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__mvic_d1, society_moral_order, beneficiary,
    organized, generational, mobile, national).

% Carries out state executions as their designated role. Bears the psychological, spiritual, and social burden of being the agent of desert-based killing. Receives no direct benefit from the executions and cannot exit the role due to identity fusion with the function — leaving would mean abandoning their constitutive purpose.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__mvic_d1, ossary_ferrymen_guild, payer,
    powerless, biographical, identity_locked, national).

% Analyzes the constraint from outside, rejecting state killing as inherently violative of human dignity regardless of desert claims. Sees the full structure including beneficiary/victim assignments and extraction mechanics.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__mvic_d1, abolitionist_advocate, observer,
    moderate, generational, analytical, national).

% Analyzes the constraint, accepting state killing if justified by future-preventing signals but open to retributive arguments as secondary justification. Sees the full structure including beneficiary/victim assignments and extraction mechanics.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__mvic_d1, deterrence_theorist, observer,
    moderate, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(state_killing_legitimacy__retributive_reading__mvic_d1, society_moral_order).
narrative_ontology:fixing_cost_class(state_killing_legitimacy__retributive_reading__mvic_d1, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Restores moral balance through proportional desert, reinforcing shared intuitions about justice and desert for grave wrongdoing.
% TRANSFER_FUNCTION: Moves the status of life-right from the convicted murderer to society/moral order via the enactment of desert-based state killing.
% ABSENT_VOICES: The Ossary Ferrymen's Guild would object if able to speak freely about the psychological burden of their role, but are institutionally silenced and identity-locked into performing the killings.
% DISAPPEARANCE_RATIONALE: If state killing via lex talionis vanished overnight, murderers would retain their life-rights regardless of desert claims, society/moral order would lose the restorative function of proportional desert, and the Ossary Ferrymen's Guild would be liberated from their identity-locked role as executioners.
% FOUNDING_PROBLEM: Early societies lacked a morally accepted mechanism to address grave wrongdoing like murder, risking endless cycles of vengeance or moral confusion about appropriate responses to extreme evil.
% FOUNDING_PROBLEM_CORROBORATION: Retributive theorists and religious traditionalists attest the founding problem is still live, citing ongoing moral debates about justice and desert. Abolitionists and deterrence theorists attest the founding problem is substantially solved through alternative mechanisms like life imprisonment or deterrence-based execution; cross-cultural anthropological studies and moral philosophy literature from outside the retributive tradition support the shifted-function reading.
narrative_ontology:disappearance_verdict(state_killing_legitimacy__retributive_reading__mvic_d1, world_rearranges).
narrative_ontology:founding_problem_status(state_killing_legitimacy__retributive_reading__mvic_d1, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(state_killing_legitimacy__retributive_reading__mvic_d1, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(state_killing_legitimacy__retributive_reading__mvic_d1, 'none', 1).
narrative_ontology:epsilon_provenance(state_killing_legitimacy__retributive_reading__mvic_d1, 0.85, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(state_killing_legitimacy__retributive_reading__mvic_d1_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(state_killing_legitimacy__retributive_reading__mvic_d1, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(state_killing_legitimacy__retributive_reading__mvic_d1_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extensiveness is high (0.85) because the offender bears the ultimate cost (loss of life) based on desert claims; suppression is moderate (0.4) as the constraint relies more on moral legitimacy than overt coercion, though exit is blocked for the offender and Ferrymen's Guild. Theater ratio is low (0.15) because the retributive function is seen as genuinely expressive of justice, not mostly performative. Accessibility collapse is near-total (0.9) as the desert framework leaves little room for alternative moral frameworks once accepted; resistance is low (0.2) because the constraint derives legitimacy from widely shared retributive intuitions.
 *
 * PERSPECTIVAL GAP:
 *   From the offender's seat, the constraint is pure extraction (snare-like) as they bear the ultimate cost with no benefit. From society/moral order's seat, it appears as coordination (restoring justice). From the Ferrymen's Guild's seat, it is a burden they bear without benefit, identity-locked into the role. The engine computes these divergent effective extractions from the declared structural data.
 *
 * DIRECTIONALITY LOGIC:
 *   The convicted murderer is the structural victim (d ≈ 1.0) as they bear the cost of death with no benefit and trapped exit. Society/moral order is the beneficiary (d ≈ 0.0) as gains flow to them from restored moral balance, with mobile exit. The Ossary Ferrymen's Guild, while performing the act, bears the burden as cost-bearers without benefit and identity-locked exit, placing them near the victim end structurally despite their role as enforcers.
 *
 * MANDATROPHY ANALYSIS:
 *   The retributive reading avoids mislabeling coordination as pure extraction by affirming a genuine coordination function: the restoration of moral balance through proportional desert. It avoids mislabeling extraction as coordination by affirming asymmetric extraction — the offender bears the cost while society benefits — requiring active enforcement to sustain against abolitionist challenges.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    desert_basis_ambiguity,
    'Is the offender''s life-right forfeiture grounded in objective moral desert or in socially constructed retributive sentiments?',
    'Cross-cultural study of desert intuitions independent of legal institutions; longitudinal study of retributive sentiments in societies moving away from lex talionis.',
    'If grounded in objective moral desert, the beneficiary/victim structure is stable across cultures; if socially constructed, the constraint''s legitimacy varies with cultural evolution of retributive norms.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(desert_basis_ambiguity, conceptual, 'Whether desert-based legitimacy is objective or socially constructed').

omega_variable(
    society_benefit_question,
    'Does society/moral order actually benefit from state killing, or is the beneficiary declaration a metaphysical cover for offender-focused catharsis?',
    'Empirical study of societal well-being metrics in jurisdictions with vs without state killing, controlling for confounding variables; longitudinal analysis of moral panic cycles.',
    'If society benefits, the coordination function is genuine; if not, the constraint operates as a snare with metaphysical beneficiary cover.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(society_benefit_question, empirical, 'Whether society/moral order is a real beneficiary or a metaphysical construct').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(state_killing_legitimacy__retributive_reading__mvic_d1, 0, 50).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(stat_tr_t0, state_killing_legitimacy__retributive_reading__mvic_d1, theater_ratio, 0, 0.08).
narrative_ontology:measurement(stat_tr_t10, state_killing_legitimacy__retributive_reading__mvic_d1, theater_ratio, 10, 0.1).
narrative_ontology:measurement(stat_tr_t20, state_killing_legitimacy__retributive_reading__mvic_d1, theater_ratio, 20, 0.12).
narrative_ontology:measurement(stat_tr_t30, state_killing_legitimacy__retributive_reading__mvic_d1, theater_ratio, 30, 0.13).
narrative_ontology:measurement(stat_tr_t40, state_killing_legitimacy__retributive_reading__mvic_d1, theater_ratio, 40, 0.14).
narrative_ontology:measurement(stat_tr_t50, state_killing_legitimacy__retributive_reading__mvic_d1, theater_ratio, 50, 0.15).

% Extraction over time
narrative_ontology:measurement(stat_be_t0, state_killing_legitimacy__retributive_reading__mvic_d1, base_extractiveness, 0, 0.6).
narrative_ontology:measurement(stat_be_t10, state_killing_legitimacy__retributive_reading__mvic_d1, base_extractiveness, 10, 0.65).
narrative_ontology:measurement(stat_be_t20, state_killing_legitimacy__retributive_reading__mvic_d1, base_extractiveness, 20, 0.72).
narrative_ontology:measurement(stat_be_t30, state_killing_legitimacy__retributive_reading__mvic_d1, base_extractiveness, 30, 0.78).
narrative_ontology:measurement(stat_be_t40, state_killing_legitimacy__retributive_reading__mvic_d1, base_extractiveness, 40, 0.82).
narrative_ontology:measurement(stat_be_t50, state_killing_legitimacy__retributive_reading__mvic_d1, base_extractiveness, 50, 0.85).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(state_killing_legitimacy__retributive_reading__mvic_d1, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(state_killing_legitimacy__retributive_reading__mvic_d1, identity_coordination).
narrative_ontology:boltzmann_floor_override(state_killing_legitimacy__retributive_reading__mvic_d1, 0.08).
narrative_ontology:affects_constraint(state_killing_legitimacy__retributive_reading__mvic_d1, state_killing_legitimacy__deterrence_reading__mvic_d1).
narrative_ontology:affects_constraint(state_killing_legitimacy__retributive_reading__mvic_d1, state_killing_legitimacy__abolition_reading__mvic_d1).

% DUAL FORMULATION NOTE:
% The state_killing_legitimacy kernel decomposes into three structurally distinct readings: retributive (lex talionis desert), deterrence (rational prevention), and abolition (categorical dignity violation). Each has different beneficiary/victim structures, extraction levels, and legitimacy grounds. The retributive reading influences the deterrence reading by providing a desert-based legitimacy framework that deterrence theorists sometimes invoke as secondary justification, but does not foreclose it as both can coexist in different theoretical frameworks.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

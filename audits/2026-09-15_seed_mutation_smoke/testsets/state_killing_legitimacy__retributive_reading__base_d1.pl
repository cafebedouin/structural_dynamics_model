% ============================================================================
% CONSTRAINT STORY: state_killing_legitimacy__retributive_reading__base_d1
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-20
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_state_killing_legitimacy__retributive_reading__base_d1, []).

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
 *   constraint_id: state_killing_legitimacy__retributive_reading__base_d1
 *   human_readable: Retributive Reading of State Killing Legitimacy
 *   domain: criminal_justice/political_philosophy
 *
 * SUMMARY:
 *   The retributive reading of state killing legitimacy holds that a murderer
 *   forfeits their right to life through the act of murder, making execution
 *   a proportional and deserved punishment. This reading views the constraint
 *   as solving a coordination problem — upholding the moral order by ensuring
 *   grave violations are met with proportional response — while extracting
 *   from the offender through the imposition of death. The offender is seen
 *   as having entered the victim set due to moral desert, while society or
 *   the moral order benefits from the symbolic restoration of balance. The
 *   constraint requires active enforcement to distinguish legal punishment
 *   from unlawful killing and to maintain the proportionality principle.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(state_killing_legitimacy__retributive_reading__base_d1, 0.78).
domain_priors:suppression_score(state_killing_legitimacy__retributive_reading__base_d1, 0.62).
domain_priors:theater_ratio(state_killing_legitimacy__retributive_reading__base_d1, 0.41).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__base_d1, extractiveness, 0.78).
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__base_d1, suppression_requirement, 0.62).
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__base_d1, theater_ratio, 0.41).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__base_d1, accessibility_collapse, 0.71).
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__base_d1, resistance, 0.39).

% --- Constraint claim ---
narrative_ontology:constraint_claim(state_killing_legitimacy__retributive_reading__base_d1, tangled_rope).
narrative_ontology:human_readable(state_killing_legitimacy__retributive_reading__base_d1, "Retributive Reading of State Killing Legitimacy").
narrative_ontology:topic_domain(state_killing_legitimacy__retributive_reading__base_d1, "criminal_justice/political_philosophy").

domain_priors:requires_active_enforcement(state_killing_legitimacy__retributive_reading__base_d1).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(state_killing_legitimacy__retributive_reading__base_d1, '3fe1c0eb-12bb-4f41-aae0-202b072efa61').
narrative_ontology:cs_kernel_codification('3fe1c0eb-12bb-4f41-aae0-202b072efa61', formalized).
narrative_ontology:cs_authority_grounding('3fe1c0eb-12bb-4f41-aae0-202b072efa61', extraction).
narrative_ontology:cs_interpretation_layer_present('3fe1c0eb-12bb-4f41-aae0-202b072efa61').
narrative_ontology:cs_reading_relation('3fe1c0eb-12bb-4f41-aae0-202b072efa61', state_killing_legitimacy__deterrence_reading__base_d1, coexists_with).
narrative_ontology:cs_reading_relation('3fe1c0eb-12bb-4f41-aae0-202b072efa61', state_killing_legitimacy__abolition_reading__base_d1, forecloses).
narrative_ontology:cs_axiom('3fe1c0eb-12bb-4f41-aae0-202b072efa61', foundational, lex_talionis_as_moral_necessity).
narrative_ontology:cs_axiom_status(lex_talionis_as_moral_necessity, holdable).
narrative_ontology:cs_axiom_grounding('3fe1c0eb-12bb-4f41-aae0-202b072efa61', lex_talionis_as_moral_necessity, deontological).
narrative_ontology:cs_axiom('3fe1c0eb-12bb-4f41-aae0-202b072efa61', foundational, offender_forfeits_right_to_life).
narrative_ontology:cs_axiom_status(offender_forfeits_right_to_life, holdable).
narrative_ontology:cs_axiom_grounding('3fe1c0eb-12bb-4f41-aae0-202b072efa61', offender_forfeits_right_to_life, deontological).
narrative_ontology:cs_created_at('3fe1c0eb-12bb-4f41-aae0-202b072efa61', '').
narrative_ontology:cs_kernel_id(state_killing_legitimacy__retributive_reading__base_d1, state_killing_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(state_killing_legitimacy__retributive_reading__base_d1, society_moral_order).
narrative_ontology:constraint_victim(state_killing_legitimacy__retributive_reading__base_d1, offender).
narrative_ontology:constraint_vindicates(state_killing_legitimacy__retributive_reading__base_d1, lex_talionis_principle).
narrative_ontology:constraint_vindicates(state_killing_legitimacy__retributive_reading__base_d1, proportional_desert_theory).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Receives symbolic restoration of moral balance through the offender's proportional suffering; views the execution as society asserting its normative order and denying the offender's claim to equal moral standing.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__base_d1, society_moral_order, beneficiary,
    institutional, civilizational, constrained, national).

% Bears the ultimate cost — loss of life — as punishment for murder; considered to have forfeited the right to life through the act of murder, making the punishment proportionate and deserved.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__base_d1, offender, payer,
    powerless, biographical, trapped, national).

% May seek retribution but are not direct agents of the constraint; their satisfaction is an indirect effect, not the mechanism of the constraint's operation.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__base_d1, victims_family, excluded,
    moderate, biographical, constrained, national).

% Administers the punishment, verifies desert through trial and appeal, and enforces the sentence; derives its authority from upholding the lex talionis principle as a matter of justice.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__base_d1, legal_system, agenda_setter,
    institutional, civilizational, constrained, national).

% Witnesses the punishment as a moral spectacle; may support or oppose it based on cultural norms but does not directly participate in its administration or bear its costs.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__base_d1, general_public, observer,
    organized, biographical, mobile, national).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Upholds the moral order by ensuring that grave violations of the right to life are met with a proportional response, reinforcing the seriousness of the norm against killing.
% TRANSFER_FUNCTION: Transfers the offender's life to the state as a penalty for murder, converting the offender's biological existence into a symbolic payment to the moral order.
% ABSENT_VOICES: Pacifists and those who believe in the inalienable right to life regardless of conduct would object if present; they are excluded from the deliberative bodies that uphold retributive justice.
% DISAPPEARANCE_RATIONALE: If the constraint vanished overnight, murder would lack a culturally sanctioned proportional response, potentially leading to increased vigilante justice or a weakening of the normative force against killing, as the desert-based justification would be removed.
% FOUNDING_PROBLEM: Early societies needed a way to respond to murder that satisfied the demand for justice without descending into endless feuds or arbitrary vengeance.
% FOUNDING_PROBLEM_CORROBORATION: Historical anthropologists and legal historians outside the retributive tradition attest that the founding problem of managing lethal violence through proportional response remains live in societies lacking alternative dispute resolution mechanisms.
narrative_ontology:disappearance_verdict(state_killing_legitimacy__retributive_reading__base_d1, world_rearranges).
narrative_ontology:founding_problem_status(state_killing_legitimacy__retributive_reading__base_d1, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(state_killing_legitimacy__retributive_reading__base_d1, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(state_killing_legitimacy__retributive_reading__base_d1, 'none', 1).
narrative_ontology:epsilon_provenance(state_killing_legitimacy__retributive_reading__base_d1, 0.78, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(state_killing_legitimacy__retributive_reading__base_d1_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(state_killing_legitimacy__retributive_reading__base_d1, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(state_killing_legitimacy__retributive_reading__base_d1_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is high (0.78) because the constraint imposes the ultimate cost — loss of life — on those deemed to have forfeited that right. Suppression is moderate (0.62) because while the constraint relies on the state's monopoly on legitimate violence, there remains some cultural and philosophical resistance to the retributive justification. Theater ratio is moderate-low (0.41), indicating that while the retributive function is real, a notable share of the enforcement activity serves symbolic or expressive purposes beyond strict desert calculation. Accessibility collapse is high (0.71) because the moral intuition that murder deserves death is deeply entrenched, making alternatives like life imprisonment feel inadequate to proponents. Resistance is moderate-low (0.39) because opposition comes primarily from philosophical and human rights critiques rather than widespread organized defiance.
 *
 * PERSPECTIVAL GAP:
 *   From the offender's position, the constraint is experienced as irreversible extraction of life based on desert. From society/moral order's position, it is experienced as coordination — the enforcement of a norm that makes killing intolerable. The engine computes this divergence from the structural data: the offender sees high effective extraction, while the beneficiary sees coordination or low extraction.
 *
 * DIRECTIONALITY LOGIC:
 *   The offender is the structural target (bears the cost of life, trapped exit — d near 1.0). Society/moral order is the beneficiary (receives symbolic restitution, constrained exit — d near 0.0). The legal system is the agenda_setter, administering the constraint and upholding its legitimacy. The victims' family and general public are excluded and observer seats, respectively, with limited direct structural engagement.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint exhibits mandatrophy if the retributive reading persists beyond the point where the founding problem — managing lethal violence without feuds — is adequately solved by alternatives like restorative justice or life imprisonment. However, the founding problem is still live in many contexts, so the constraint has not yet entered a pure inertial phase. Its persistence is justified by the continued live status of the founding problem, not yet by theatrical maintenance alone.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    desert_vs_utility_conflict,
    'Is the retributive justification fundamentally incompatible with consequentialist justifications of punishment, or can desert be grounded in utility?',
    'Empirical study of punishment systems that successfully integrate desert and utility metrics, or philosophical demonstration of a unified framework.',
    'If desert and utility are structurally separable, the retributive reading may be seen as an inertial layer over a fundamentally deterrent system; if unified, the constraint''s extraction may be justified as serving both desert and preventive goals.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(desert_vs_utility_conflict, conceptual, 'Whether retributive and deterrent justifications are structurally compatible.').

omega_variable(
    proportionality_operationalization,
    'How is proportional desert operationalized in practice, and does the constraint reliably track moral desert or merely enact a fixed tariff?',
    'Comparative analysis of sentencing practices across jurisdictions to determine whether punishment severity correlates with desert metrics beyond binary guilt/innocence.',
    'If proportionality is not reliably tracked, the constraint operates as a fixed penalty regardless of desert, increasing its extractive character; if tracked, the extraction is more closely aligned with moral justification.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(proportionality_operationalization, empirical, 'Whether the constraint''s extraction is genuinely proportional to desert.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(state_killing_legitimacy__retributive_reading__base_d1, 0, 50).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(stat_tr_t0, state_killing_legitimacy__retributive_reading__base_d1, theater_ratio, 0, 0.35).
narrative_ontology:measurement(stat_tr_t10, state_killing_legitimacy__retributive_reading__base_d1, theater_ratio, 10, 0.36).
narrative_ontology:measurement(stat_tr_t20, state_killing_legitimacy__retributive_reading__base_d1, theater_ratio, 20, 0.38).
narrative_ontology:measurement(stat_tr_t30, state_killing_legitimacy__retributive_reading__base_d1, theater_ratio, 30, 0.39).
narrative_ontology:measurement(stat_tr_t40, state_killing_legitimacy__retributive_reading__base_d1, theater_ratio, 40, 0.4).
narrative_ontology:measurement(stat_tr_t50, state_killing_legitimacy__retributive_reading__base_d1, theater_ratio, 50, 0.41).

% Extraction over time
narrative_ontology:measurement(stat_be_t0, state_killing_legitimacy__retributive_reading__base_d1, base_extractiveness, 0, 0.65).
narrative_ontology:measurement(stat_be_t10, state_killing_legitimacy__retributive_reading__base_d1, base_extractiveness, 10, 0.68).
narrative_ontology:measurement(stat_be_t20, state_killing_legitimacy__retributive_reading__base_d1, base_extractiveness, 20, 0.71).
narrative_ontology:measurement(stat_be_t30, state_killing_legitimacy__retributive_reading__base_d1, base_extractiveness, 30, 0.75).
narrative_ontology:measurement(stat_be_t40, state_killing_legitimacy__retributive_reading__base_d1, base_extractiveness, 40, 0.77).
narrative_ontology:measurement(stat_be_t50, state_killing_legitimacy__retributive_reading__base_d1, base_extractiveness, 50, 0.78).

% Suppression requirement over time
narrative_ontology:measurement(stat_su_t0, state_killing_legitimacy__retributive_reading__base_d1, suppression_requirement, 0, 0.5).
narrative_ontology:measurement(stat_su_t10, state_killing_legitimacy__retributive_reading__base_d1, suppression_requirement, 10, 0.53).
narrative_ontology:measurement(stat_su_t20, state_killing_legitimacy__retributive_reading__base_d1, suppression_requirement, 20, 0.56).
narrative_ontology:measurement(stat_su_t30, state_killing_legitimacy__retributive_reading__base_d1, suppression_requirement, 30, 0.58).
narrative_ontology:measurement(stat_su_t40, state_killing_legitimacy__retributive_reading__base_d1, suppression_requirement, 40, 0.6).
narrative_ontology:measurement(stat_su_t50, state_killing_legitimacy__retributive_reading__base_d1, suppression_requirement, 50, 0.62).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

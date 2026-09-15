% ============================================================================
% CONSTRAINT STORY: state_killing_legitimacy__retributive_reading__mpvic_d2
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_state_killing_legitimacy__retributive_reading__mpvic_d2, []).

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
 *   constraint_id: state_killing_legitimacy__retributive_reading__mpvic_d2
 *   human_readable: State Killing Legitimacy - Retributive Reading
 *   domain: criminal_justice/political_philosophy/legal_theory
 *
 * SUMMARY:
 *   The retributive reading of state killing legitimacy views execution as a
 *   moral duty where the offender forfeits life-right through proportional
 *   desert (lex talionis). The state acts as administrator of this moral
 *   order, not as a direct beneficiary, while society benefits indirectly
 *   from upheld justice norms. The offender and their families bear the
 *   costs, with the offender seen as having desert-based liability and
 *   families as secondary victims. This reading is distinct from deterrence
 *   (which looks to future prevention) and abolition (which rejects state
 *   killing categorically).
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(state_killing_legitimacy__retributive_reading__mpvic_d2, 0.78).
domain_priors:suppression_score(state_killing_legitimacy__retributive_reading__mpvic_d2, 0.35).
domain_priors:theater_ratio(state_killing_legitimacy__retributive_reading__mpvic_d2, 0.15).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__mpvic_d2, extractiveness, 0.78).
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__mpvic_d2, suppression_requirement, 0.35).
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__mpvic_d2, theater_ratio, 0.15).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__mpvic_d2, accessibility_collapse, 0.3).
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__mpvic_d2, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(state_killing_legitimacy__retributive_reading__mpvic_d2, tangled_rope).
narrative_ontology:human_readable(state_killing_legitimacy__retributive_reading__mpvic_d2, "State Killing Legitimacy - Retributive Reading").
narrative_ontology:topic_domain(state_killing_legitimacy__retributive_reading__mpvic_d2, "criminal_justice/political_philosophy/legal_theory").

domain_priors:requires_active_enforcement(state_killing_legitimacy__retributive_reading__mpvic_d2).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(state_killing_legitimacy__retributive_reading__mpvic_d2, '3cbce534-d91f-427f-a499-0947aacc1c5c').
narrative_ontology:cs_kernel_codification('3cbce534-d91f-427f-a499-0947aacc1c5c', formalized).
narrative_ontology:cs_authority_grounding('3cbce534-d91f-427f-a499-0947aacc1c5c', extraction).
narrative_ontology:cs_interpretation_layer_present('3cbce534-d91f-427f-a499-0947aacc1c5c').
narrative_ontology:cs_reading_relation('3cbce534-d91f-427f-a499-0947aacc1c5c', state_killing_legitimacy__deterrence_reading__mpvic_d2, coexists_with).
narrative_ontology:cs_reading_relation('3cbce534-d91f-427f-a499-0947aacc1c5c', state_killing_legitimacy__abolition_reading__mpvic_d2, forecloses).
narrative_ontology:cs_axiom('3cbce534-d91f-427f-a499-0947aacc1c5c', foundational, proportional_desert_justifies_state_killing).
narrative_ontology:cs_axiom_status(proportional_desert_justifies_state_killing, holdable).
narrative_ontology:cs_axiom_grounding('3cbce534-d91f-427f-a499-0947aacc1c5c', proportional_desert_justifies_state_killing, deontological).
narrative_ontology:cs_axiom('3cbce534-d91f-427f-a499-0947aacc1c5c', foundational, life_right_is_forfeitable_through_murder).
narrative_ontology:cs_axiom_status(life_right_is_forfeitable_through_murder, holdable).
narrative_ontology:cs_axiom_grounding('3cbce534-d91f-427f-a499-0947aacc1c5c', life_right_is_forfeitable_through_murder, deontological).
narrative_ontology:cs_reference_frame('3cbce534-d91f-427f-a499-0947aacc1c5c', lex_talionis_as_natural_justice).
narrative_ontology:cs_drift_state('3cbce534-d91f-427f-a499-0947aacc1c5c', contemporary_human_rights_era, gap(authority_erosion, substantial, false)).
narrative_ontology:cs_created_at('3cbce534-d91f-427f-a499-0947aacc1c5c', '').
narrative_ontology:cs_kernel_id(state_killing_legitimacy__retributive_reading__mpvic_d2, state_killing_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(state_killing_legitimacy__retributive_reading__mpvic_d2, society_moral_order).
narrative_ontology:constraint_victim(state_killing_legitimacy__retributive_reading__mpvic_d2, offender).
narrative_ontology:constraint_victim(state_killing_legitimacy__retributive_reading__mpvic_d2, families_of_executed).
narrative_ontology:constraint_vindicates(state_killing_legitimacy__retributive_reading__mpvic_d2, proportional_justice_principle).
narrative_ontology:constraint_vindicates(state_killing_legitimacy__retributive_reading__mpvic_d2, moral_desert_theory).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Sets and enforces the death penalty for murder, viewing it as a duty to uphold moral order through proportional punishment. The state collects no direct material benefit but gains legitimacy from fulfilling the retributive function.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__mpvic_d2, state, agenda_setter,
    institutional, generational, identity_locked, national).

% Has committed murder and faces execution as proportional desert. Bears the ultimate cost of losing life-right, but is seen as having forfeited that right through the offense. No meaningful exit once convicted under this framework.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__mpvic_d2, offender, payer,
    powerless, immediate, trapped, national).

% Bear the loss of a family member through state execution, despite not having committed the offence. Experience grief, social stigma, and economic hardship. Cannot exit this burden as it is tied to their relationship with the executed individual.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__mpvic_d2, families_of_executed, payer,
    powerless, biographical, identity_locked, national).

% Benefits from the upholding of moral desert and proportional justice, seeing executions as reinforcing societal values about right and wrong. Gains indirect benefit in social cohesion and perceived justice, but does not administer the punishment directly.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__mpvic_d2, society_moral_order, beneficiary,
    organized, generational, constrained, national).

% Interpret and apply retributive principles in courts, debating proportionality and desert. They do not benefit materially from executions but derive professional identity from engaging with the retributive framework.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__mpvic_d2, legal_professionals, observer,
    organized, generational, analytical, national).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Upholds moral order through proportional punishment for murder, reinforcing societal norms about desert and justice.
% TRANSFER_FUNCTION: Transfers the life-right from the offender to the state as a proportional desert, which is then enacted through execution, with societal moral order as the ultimate beneficiary of the reinforced norm.
% ABSENT_VOICES: The families of the executed and abolitionist moral philosophers would object if present; they argue that state killing violates inherent dignity and creates secondary victims, but are excluded from the dominant retributive discourse.
% DISAPPEARANCE_RATIONALE: If state killing for murder vanished overnight, society would need to find alternative ways to express moral condemnation and uphold proportional desert, potentially through long-term incarceration, restorative justice, or other mechanisms; the moral order would rearrange to accommodate the absence of lex talionis.
% FOUNDING_PROBLEM: Early societies needed a way to respond to murder that satisfied the demand for proportional justice and prevented private vengeance cycles.
% FOUNDING_PROBLEM_CORROBORATION: Historical sociologists and anthropologists outside the retributive tradition attest that the founding problem of managing murder and vengeance was live in early state formation and remains relevant in societies without effective alternatives to state killing.
narrative_ontology:disappearance_verdict(state_killing_legitimacy__retributive_reading__mpvic_d2, world_rearranges).
narrative_ontology:founding_problem_status(state_killing_legitimacy__retributive_reading__mpvic_d2, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(state_killing_legitimacy__retributive_reading__mpvic_d2, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(state_killing_legitimacy__retributive_reading__mpvic_d2, 'none', 1).
narrative_ontology:epsilon_provenance(state_killing_legitimacy__retributive_reading__mpvic_d2, 0.78, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(state_killing_legitimacy__retributive_reading__mpvic_d2_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(state_killing_legitimacy__retributive_reading__mpvic_d2, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(state_killing_legitimacy__retributive_reading__mpvic_d2_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is high (0.78) because the constraint imposes the ultimate cost—loss of life—on the offender based on desert, with significant secondary impact on families. Suppression is moderate (0.35) as the constraint relies more on moral legitimacy than coercive enforcement, though legal penalties for non-compliance exist. Theater ratio is low (0.15) because the retributive function is seen as genuinely expressive of moral order rather than performative. Accessibility collapse is moderate (0.3) as alternatives like life imprisonment exist but are seen as insufficient for proportional desert in this reading. Resistance is notable (0.6) from abolitionist movements and affected families who contest the legitimacy of state killing.
 *
 * PERSPECTIVAL GAP:
 *   From the state's position, the constraint is a duty to uphold moral order through proportional punishment. From the offender's position, it is an imposed cost based on desert-based forfeiture of life-right. From the families' position, it is an unintended but unavoidable loss of a loved one through state action. These divergent experiences drive different directionality values: the state and offender have high directionality (near target), families have high directionality due to identity lock, while society has low directionality as beneficiary.
 *
 * DIRECTIONALITY LOGIC:
 *   The state is the agenda_setter with identity_locked exit due to its institutional role in upholding retributive justice—exit would mean abandoning its core legitimating function. The offender is powerless and trapped, having forfeited exit through the offense. Families of the executed are powerless and identity_locked, as their suffering is tied to their relationship with the executed individual and cannot be exited without losing that relationship. Society_moral_order benefits indirectly as the upholder of proportional justice norms, with constrained exit due to social cohesion benefits. Legal professionals serve as analytical observers, interpreting the framework without direct stake in outcomes.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint avoids pure extraction labeling because it coordinates a genuine moral function—upholding proportional desert and preventing vengeance cycles—while also extracting through the imposition of death. The coordination function is not merely cover; it is structurally necessary for the retributive reading's legitimacy. However, the asymmetric extraction (offender pays, society benefits) and need for active enforcement make it a Tangled Rope rather than a pure Rope. The mandatrophy is resolved by recognizing both elements: without the coordination function, it would be a Snare; without extraction, it would be pure coordination (Rope).
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    desert_basis_ambiguity,
    'Is the offender''s desert-based forfeiture of life-right grounded in intrinsic moral desert or in social contract theory?',
    'Philosophical analysis of whether desert claims hold independently of social agreement or derive from reciprocal obligations within a political community.',
    'If grounded in intrinsic moral desert, the constraint''s legitimacy is stronger and less dependent on social contingency; if based on social contract, it becomes more vulnerable to contractualist critiques and alternative arrangements.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(desert_basis_ambiguity, conceptual, 'Whether desert-based liability is intrinsic or socially constructed.').

omega_variable(
    secondary_victim_legitimacy,
    'Do the families of the executed constitute legitimate victims within the retributive framework, or is their suffering merely a side effect not moralically relevant to the constraint''s justification?',
    'Ethical analysis of whether harm to innocent third parties can be justified by retributive principles, or whether retributivism must include side constraints against such harm.',
    'If families are seen as legitimate victims, the constraint''s extractiveness increases and its coordination function weakens; if seen as mere side effects, the retributive reading can maintain focus on offender desert while acknowledging unfortunate collateral damage.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(secondary_victim_legitimacy, conceptual, 'Whether harm to families of the executed is morally relevant to retributive justification.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(state_killing_legitimacy__retributive_reading__mpvic_d2, 0, 50).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(state_killing_legitimacy__retributive_reading__mpvic_d2_tr_t0, state_killing_legitimacy__retributive_reading__mpvic_d2, theater_ratio, 0, 0.1).
narrative_ontology:measurement(state_killing_legitimacy__retributive_reading__mpvic_d2_tr_t10, state_killing_legitimacy__retributive_reading__mpvic_d2, theater_ratio, 10, 0.11).
narrative_ontology:measurement(state_killing_legitimacy__retributive_reading__mpvic_d2_tr_t20, state_killing_legitimacy__retributive_reading__mpvic_d2, theater_ratio, 20, 0.12).
narrative_ontology:measurement(state_killing_legitimacy__retributive_reading__mpvic_d2_tr_t30, state_killing_legitimacy__retributive_reading__mpvic_d2, theater_ratio, 30, 0.13).
narrative_ontology:measurement(state_killing_legitimacy__retributive_reading__mpvic_d2_tr_t40, state_killing_legitimacy__retributive_reading__mpvic_d2, theater_ratio, 40, 0.14).
narrative_ontology:measurement(state_killing_legitimacy__retributive_reading__mpvic_d2_tr_t50, state_killing_legitimacy__retributive_reading__mpvic_d2, theater_ratio, 50, 0.15).

% Extraction over time
narrative_ontology:measurement(state_killing_legitimacy__retributive_reading__mpvic_d2_be_t0, state_killing_legitimacy__retributive_reading__mpvic_d2, base_extractiveness, 0, 0.65).
narrative_ontology:measurement(state_killing_legitimacy__retributive_reading__mpvic_d2_be_t10, state_killing_legitimacy__retributive_reading__mpvic_d2, base_extractiveness, 10, 0.68).
narrative_ontology:measurement(state_killing_legitimacy__retributive_reading__mpvic_d2_be_t20, state_killing_legitimacy__retributive_reading__mpvic_d2, base_extractiveness, 20, 0.72).
narrative_ontology:measurement(state_killing_legitimacy__retributive_reading__mpvic_d2_be_t30, state_killing_legitimacy__retributive_reading__mpvic_d2, base_extractiveness, 30, 0.75).
narrative_ontology:measurement(state_killing_legitimacy__retributive_reading__mpvic_d2_be_t40, state_killing_legitimacy__retributive_reading__mpvic_d2, base_extractiveness, 40, 0.77).
narrative_ontology:measurement(state_killing_legitimacy__retributive_reading__mpvic_d2_be_t50, state_killing_legitimacy__retributive_reading__mpvic_d2, base_extractiveness, 50, 0.78).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(state_killing_legitimacy__retributive_reading__mpvic_d2, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

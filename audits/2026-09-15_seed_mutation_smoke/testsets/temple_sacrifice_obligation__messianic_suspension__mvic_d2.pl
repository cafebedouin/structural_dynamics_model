% ============================================================================
% CONSTRAINT STORY: temple_sacrifice_obligation__messianic_suspension__mvic_d2
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_temple_sacrifice_obligation__messianic_suspension__mvic_d2, []).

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
    narrative_ontology:disappearance_verdict/2,
    narrative_ontology:founding_problem_status/2,
    domain_priors:emerges_naturally/1,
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
 *   constraint_id: temple_sacrifice_obligation__messianic_suspension__mvic_d2
 *   human_readable: Temple Sacrifice Obligation - Messianic Suspension Reading
 *   domain: religious/commitment_system
 *
 * SUMMARY:
 *   This constraint represents the halakhic position that the biblical
 *   obligation to perform Temple sacrifices is currently suspended, not
 *   abolished, pending messianic restoration. The obligation remains in force
 *   as a dormant command; its fulfillment is physically impossible without
 *   the Temple, and its violation is avoided through non-performance rather
 *   than replacement. Study of the laws functions as knowledge-in-waiting,
 *   neither as compliance with a present duty nor as occupational engagement
 *   with the obligation.
 *
 * KEY AGENTS:
 *   - Ossary Ferrymen's Guild: bears ritual burdens without benefit or exit (cost-bearer per source material)
 *   - Torah scholars: maintain knowledge-in-waiting through study
 *   - Messianic awaiters: sustain communal expectation of restoration
 *   - Analytical observer: evaluates structural relationship to eternal command
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(temple_sacrifice_obligation__messianic_suspension__mvic_d2, 0.05).
domain_priors:suppression_score(temple_sacrifice_obligation__messianic_suspension__mvic_d2, 0.1).
domain_priors:theater_ratio(temple_sacrifice_obligation__messianic_suspension__mvic_d2, 0.2).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__mvic_d2, extractiveness, 0.05).
narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__mvic_d2, suppression_requirement, 0.1).
narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__mvic_d2, theater_ratio, 0.2).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__mvic_d2, accessibility_collapse, 0.88).
narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__mvic_d2, resistance, 0.05).

% --- Constraint claim ---
narrative_ontology:constraint_claim(temple_sacrifice_obligation__messianic_suspension__mvic_d2, mountain).
narrative_ontology:human_readable(temple_sacrifice_obligation__messianic_suspension__mvic_d2, "Temple Sacrifice Obligation - Messianic Suspension Reading").
narrative_ontology:topic_domain(temple_sacrifice_obligation__messianic_suspension__mvic_d2, "religious/commitment_system").

domain_priors:emerges_naturally(temple_sacrifice_obligation__messianic_suspension__mvic_d2).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(temple_sacrifice_obligation__messianic_suspension__mvic_d2, '4df0973e-7835-4653-a15e-60d233f3021c').
narrative_ontology:cs_kernel_codification('4df0973e-7835-4653-a15e-60d233f3021c', fixed_text).
narrative_ontology:cs_authority_grounding('4df0973e-7835-4653-a15e-60d233f3021c', lineage).
narrative_ontology:cs_interpretation_layer_present('4df0973e-7835-4653-a15e-60d233f3021c').
narrative_ontology:cs_reading_relation('4df0973e-7835-4653-a15e-60d233f3021c', temple_sacrifice_obligation__study_as_occupation__mvic_d2, forecloses).
narrative_ontology:cs_reading_relation('4df0973e-7835-4653-a15e-60d233f3021c', temple_sacrifice_obligation__study_as_archiving__mvic_d2, coexists_with).
narrative_ontology:cs_axiom('4df0973e-7835-4653-a15e-60d233f3021c', foundational, obligation_suspended_pending_messianic_restoration).
narrative_ontology:cs_axiom_status(obligation_suspended_pending_messianic_restoration, holdable).
narrative_ontology:cs_axiom_grounding('4df0973e-7835-4653-a15e-60d233f3021c', obligation_suspended_pending_messianic_restoration, deontological).
narrative_ontology:cs_axiom('4df0973e-7835-4653-a15e-60d233f3021c', foundational, torah_command_eternality_unaffected_by_exile).
narrative_ontology:cs_axiom_status(torah_command_eternality_unaffected_by_exile, holdable).
narrative_ontology:cs_axiom_grounding('4df0973e-7835-4653-a15e-60d233f3021c', torah_command_eternality_unaffected_by_exile, deontological).
narrative_ontology:cs_reference_frame('4df0973e-7835-4653-a15e-60d233f3021c', eternal_temple_service_obligation).
narrative_ontology:cs_drift_state('4df0973e-7835-4653-a15e-60d233f3021c', post_destruction_exile_norm, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('4df0973e-7835-4653-a15e-60d233f3021c', '').
narrative_ontology:cs_kernel_id(temple_sacrifice_obligation__messianic_suspension__mvic_d2, temple_sacrifice_obligation).

% --- Structural relationships ---
narrative_ontology:constraint_vindicates(temple_sacrifice_obligation__messianic_suspension__mvic_d2, torah_command_eternality).
narrative_ontology:constraint_vindicates(temple_sacrifice_obligation__messianic_suspension__mvic_d2, messianic_restoration_inevitability).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Stakeholders authored EMPTY (Pattern-5: an explicit assertion that no
% entity's arrangements depend on this constraint — paired with the
% world_unchanged verdict below, enforced by the schema).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains ritual knowledge and communal expectation of future Temple service without requiring current performance.
% TRANSFER_FUNCTION: Moves no substantive goods, status, or attention; preserves doctrinal continuity through study and liturgical memory.
% ABSENT_VOICES: Those who advocate for symbolic or substitute sacrifices in the interim would object but lack institutional standing in this framework.
% DISAPPEARANCE_RATIONALE: If the suspension framework vanished overnight, no practical change would occur: sacrifice remains impossible without the Temple, and study continues as voluntary piety or academic pursuit.
% FOUNDING_PROBLEM: The absence of the Temple creates a lacuna in sacrificial observance; the community must determine how to relate to the eternal command in exile.
% FOUNDING_PROBLEM_CORROBORATION: External academic consensus (Jewish studies, religious history) attends the enduring tension between biblical command and historical reality; no confessional body outside the tradition affirms the suspension as a permanent solution.
narrative_ontology:disappearance_verdict(temple_sacrifice_obligation__messianic_suspension__mvic_d2, world_unchanged).
narrative_ontology:founding_problem_status(temple_sacrifice_obligation__messianic_suspension__mvic_d2, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(temple_sacrifice_obligation__messianic_suspension__mvic_d2, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(temple_sacrifice_obligation__messianic_suspension__mvic_d2, 'none', 1).
narrative_ontology:epsilon_provenance(temple_sacrifice_obligation__messianic_suspension__mvic_d2, 0.05, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(temple_sacrifice_obligation__messianic_suspension__mvic_d2_tests).

% OQ-194: diagnostic probe, NOT a gate. Failure here means the authored
% mountain claim diverges from the story's computed metrics (claim != actual
% is the DR core) -- contested/extractive territory, not a regression. Bars
% (E=<0.25, S=<0.05, AC>=0.85, R=<0.15) are hardcoded; recalibration -> OQ-48.
test(mountain_threshold_validation) :-
    config:param(extractiveness_metric_name, ExtMetricName),
    narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__mvic_d2, ExtMetricName, E),
    domain_priors:suppression_score(temple_sacrifice_obligation__messianic_suspension__mvic_d2, S),
    E =< 0.25,
    S =< 0.05.

test(nl_profile_validation) :-
    domain_priors:emerges_naturally(temple_sacrifice_obligation__messianic_suspension__mvic_d2),
    narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__mvic_d2, accessibility_collapse, AC),
    narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__mvic_d2, resistance, R),
    AC >= 0.85,
    R =< 0.15.

:- end_tests(temple_sacrifice_obligation__messianic_suspension__mvic_d2_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is near-zero (0.05) because no active performance is required or enforced; suppression is low (0.10) as the constraint relies on physical impossibility rather than coercion; theater ratio is low (0.20) reflecting genuine knowledge preservation without significant performative overhead. The high accessibility_collapse (0.88) reflects the structural impossibility of sacrificial performance outside the Temple context, while minimal resistance (0.05) arises because the constraint imposes no active burdens.
 *
 * PERSPECTIVAL GAP:
 *   All agents experience the constraint as structurally inert: scholars study without obligation, awaiters anticipate without acting, and no enforcement mechanism exists to create differential experience. The absence of beneficiaries and victims reflects the constraint's current non-operational status.
 *
 * DIRECTIONALITY LOGIC:
 *   No party benefits or bears costs from the constraint's operation: the obligation is suspended, creating no transfer flows. The Ossary Ferrymen's Guild bears burdens unrelated to this constraint's function (per source material note), but these are not imposed by the suspension framework itself. Authority defers adjudication to a future event, creating no present extractive or coordinating mechanism.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint avoids mandatrophy by design: its authority explicitly defers to a future restoration event, preventing the inertia of a permanent but unfulfillable command. Were the suspension treated as permanent, it would degrade into a piton of performed piety without functional basis; the messianic horizon preserves its transitional character.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    suspension_vs_abolition,
    'Is the suspension of Temple sacrifice obligation a temporary deferral pending messianic restoration, or a concealed abolition masked as suspension?',
    'Clear messianic restoration would fulfill the obligation; continued absence with authoritative reinterpretation toward permanence would indicate abolition.',
    'If revealed as abolition, the constraint would recompute as a mountain with zero extractiveness but vindicating a different proposition (messianic claim falsified); if confirmed as suspension, its current classification holds.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suspension_vs_abolition, conceptual, 'Whether the suspension is genuine temporal deferral or de facto abolition').

omega_variable(
    study_function_ambiguity,
    'Does study of sacrifice law function as knowledge-in-waiting for future restoration, or as a substitute occupational engagement with the obligation?',
    'Authoritative halakhic pronouncements distinguishing preparatory study from occupational fulfillment; historical analysis of study patterns during exile periods.',
    'If study is occupational, the constraint would shift from mountain to tangled_rope with beneficiaries (scholars) and implicit victims (those barred from study); if knowledge-in-waiting, its current low extractiveness and mountain status hold.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(study_function_ambiguity, empirical, 'Whether Torah study in absence of Temple is preparatory or substitutive').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(temple_sacrifice_obligation__messianic_suspension__mvic_d2, 0, 2000).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(temp_tr_t0, temple_sacrifice_obligation__messianic_suspension__mvic_d2, theater_ratio, 0, 0.15).
narrative_ontology:measurement(temp_tr_t500, temple_sacrifice_obligation__messianic_suspension__mvic_d2, theater_ratio, 500, 0.18).
narrative_ontology:measurement(temp_tr_t1000, temple_sacrifice_obligation__messianic_suspension__mvic_d2, theater_ratio, 1000, 0.2).
narrative_ontology:measurement(temp_tr_t1500, temple_sacrifice_obligation__messianic_suspension__mvic_d2, theater_ratio, 1500, 0.2).
narrative_ontology:measurement(temp_tr_t2000, temple_sacrifice_obligation__messianic_suspension__mvic_d2, theater_ratio, 2000, 0.2).

% Extraction over time
narrative_ontology:measurement(temp_be_t0, temple_sacrifice_obligation__messianic_suspension__mvic_d2, base_extractiveness, 0, 0.04).
narrative_ontology:measurement(temp_be_t500, temple_sacrifice_obligation__messianic_suspension__mvic_d2, base_extractiveness, 500, 0.05).
narrative_ontology:measurement(temp_be_t1000, temple_sacrifice_obligation__messianic_suspension__mvic_d2, base_extractiveness, 1000, 0.05).
narrative_ontology:measurement(temp_be_t1500, temple_sacrifice_obligation__messianic_suspension__mvic_d2, base_extractiveness, 1500, 0.05).
narrative_ontology:measurement(temp_be_t2000, temple_sacrifice_obligation__messianic_suspension__mvic_d2, base_extractiveness, 2000, 0.05).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(temple_sacrifice_obligation__messianic_suspension__mvic_d2, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

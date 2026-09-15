% ============================================================================
% CONSTRAINT STORY: temple_sacrifice_obligation__messianic_suspension__mvic_d3
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-27
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_temple_sacrifice_obligation__messianic_suspension__mvic_d3, []).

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
 *   constraint_id: temple_sacrifice_obligation__messianic_suspension__mvic_d3
 *   human_readable: Temple Sacrifice Obligation — Messianic Suspension
 *   domain: religious/commitment_system
 *
 * SUMMARY:
 *   The obligation to perform Temple sacrifices is suspended pending
 *   messianic restoration, not fulfilled and not violated. This reading
 *   treats the suspension as a deferral of adjudication to a future divine
 *   event, with current activity limited to knowledge maintenance and ritual
 *   preparedness without extraction. The Ossary Ferrymen's Guild bears costs
 *   of readiness without benefits, illustrating identity-locked bearing of
 *   burden without victim status in the extractive sense.
 *
 * KEY AGENTS:
 *   - ossary_ferrymen_guild: Primary target (powerless/identity_locked) — bears extraction
 *   - halakhic_authority: Primary beneficiary (institutional/constrained) — benefits from constraint
 *   - talmudic_students: Secondary actor, if inter-institutional (moderate/mobile) — benefits from constraint
 *   - messianic_expectant_public: Analytical observer — sees full structure
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(temple_sacrifice_obligation__messianic_suspension__mvic_d3, 0.05).
domain_priors:suppression_score(temple_sacrifice_obligation__messianic_suspension__mvic_d3, 0.02).
domain_priors:theater_ratio(temple_sacrifice_obligation__messianic_suspension__mvic_d3, 0.8).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__mvic_d3, extractiveness, 0.05).
narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__mvic_d3, suppression_requirement, 0.02).
narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__mvic_d3, theater_ratio, 0.8).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__mvic_d3, accessibility_collapse, 0.85).
narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__mvic_d3, resistance, 0.03).

% --- Constraint claim ---
narrative_ontology:constraint_claim(temple_sacrifice_obligation__messianic_suspension__mvic_d3, mountain).
narrative_ontology:human_readable(temple_sacrifice_obligation__messianic_suspension__mvic_d3, "Temple Sacrifice Obligation — Messianic Suspension").
narrative_ontology:topic_domain(temple_sacrifice_obligation__messianic_suspension__mvic_d3, "religious/commitment_system").

domain_priors:emerges_naturally(temple_sacrifice_obligation__messianic_suspension__mvic_d3).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(temple_sacrifice_obligation__messianic_suspension__mvic_d3, 'af14859a-6bd3-4710-adc2-bcf67f3f8c7c').
narrative_ontology:cs_kernel_codification('af14859a-6bd3-4710-adc2-bcf67f3f8c7c', fixed_text).
narrative_ontology:cs_authority_grounding('af14859a-6bd3-4710-adc2-bcf67f3f8c7c', lineage).
narrative_ontology:cs_interpretation_layer_present('af14859a-6bd3-4710-adc2-bcf67f3f8c7c').
narrative_ontology:cs_reading_relation('af14859a-6bd3-4710-adc2-bcf67f3f8c7c', temple_sacrifice_obligation__study_as_occupation, coexists_with).
narrative_ontology:cs_reading_relation('af14859a-6bd3-4710-adc2-bcf67f3f8c7c', temple_sacrifice_obligation__study_as_archiving, coexists_with).
narrative_ontology:cs_axiom('af14859a-6bd3-4710-adc2-bcf67f3f8c7c', foundational, deferral_to_messianic_timing).
narrative_ontology:cs_axiom_status(deferral_to_messianic_timing, holdable).
narrative_ontology:cs_axiom_grounding('af14859a-6bd3-4710-adc2-bcf67f3f8c7c', deferral_to_messianic_timing, theological).
narrative_ontology:cs_axiom('af14859a-6bd3-4710-adc2-bcf67f3f8c7c', foundational, knowledge_as_readiness_not_compliance).
narrative_ontology:cs_axiom_status(knowledge_as_readiness_not_compliance, holdable).
narrative_ontology:cs_axiom_grounding('af14859a-6bd3-4710-adc2-bcf67f3f8c7c', knowledge_as_readiness_not_compliance, instrumental).
narrative_ontology:cs_reference_frame('af14859a-6bd3-4710-adc2-bcf67f3f8c7c', temple_service_in_effect).
narrative_ontology:cs_drift_state('af14859a-6bd3-4710-adc2-bcf67f3f8c7c', post_destruction_scholarly_adaptation, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('af14859a-6bd3-4710-adc2-bcf67f3f8c7c', '').
narrative_ontology:cs_kernel_id(temple_sacrifice_obligation__messianic_suspension__mvic_d3, temple_sacrifice_obligation).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(temple_sacrifice_obligation__messianic_suspension__mvic_d3, ossary_ferrymen_guild).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(temple_sacrifice_obligation__messianic_suspension__mvic_d3, talmudic_students).
narrative_ontology:constraint_victim(temple_sacrifice_obligation__messianic_suspension__mvic_d3, ossary_ferrymen_guild).
narrative_ontology:constraint_vindicates(temple_sacrifice_obligation__messianic_suspension__mvic_d3, torah_eternality_principle).
narrative_ontology:constraint_vindicates(temple_sacrifice_obligation__messianic_suspension__mvic_d3, divine_timing_sovereignty).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Guild maintains ritual readiness for Temple restoration but receives no current benefits from the suspended obligation; members bear costs of training, preparation, and opportunity cost without extraction flowing to them.
narrative_ontology:constraint_stakeholder(temple_sacrifice_obligation__messianic_suspension__mvic_d3, ossary_ferrymen_guild, payer,
    powerless, biographical, identity_locked, local).

% Authoritative bodies declare the obligation suspended pending messianic era, deriving legitimacy from deferral to future restoration rather than current enforcement or benefit collection.
narrative_ontology:constraint_stakeholder(temple_sacrifice_obligation__messianic_suspension__mvic_d3, halakhic_authority, agenda_setter,
    institutional, generational, constrained, national).

% Study Temple service laws as knowledge-in-waiting, gaining intellectual mastery and preparatory readiness without current compliance obligation or victim status.
narrative_ontology:constraint_stakeholder(temple_sacrifice_obligation__messianic_suspension__mvic_d3, talmudic_students, beneficiary,
    moderate, biographical, mobile, global).

% Public awaits restoration but has no voice in adjudication of the suspended obligation; their expectations are managed by authority but not institutionalized in the constraint structure.
narrative_ontology:constraint_stakeholder(temple_sacrifice_obligation__messianic_suspension__mvic_d3, messianic_expectant_public, excluded,
    organized, biographical, constrained, national).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains communal readiness and knowledge continuity for future Temple service restoration without imposing current burdens.
% TRANSFER_FUNCTION: Moves no substantive goods, services, or status in the present; the transfer is deferred to a future messianic era when obligation reactivates.
% ABSENT_VOICES: The Ossary Ferrymen's Guild would object if present, bearing preparation costs without current benefit or voice in the suspension decision.
% DISAPPEARANCE_RATIONALE: If the messianic suspension framework vanished overnight, no current obligation would emerge (as none exists under suspension), and study of Temple laws would continue as voluntary scholarship; the world would remain unchanged regarding Temple service since the obligation is already suspended.
% FOUNDING_PROBLEM: In the absence of the Temple, how should the Jewish community relate to the biblically mandated sacrifice system without violating divine law or falling into spontaneous, unauthorized practice?
% FOUNDING_PROBLEM_CORROBORATION: Academic historians of Jewish practice outside the observant community attest that the problem of relating to a biblically mandated but currently inapplicable system remains live in contemporary discourse.
narrative_ontology:disappearance_verdict(temple_sacrifice_obligation__messianic_suspension__mvic_d3, world_unchanged).
narrative_ontology:founding_problem_status(temple_sacrifice_obligation__messianic_suspension__mvic_d3, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(temple_sacrifice_obligation__messianic_suspension__mvic_d3, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(temple_sacrifice_obligation__messianic_suspension__mvic_d3, 'none', 1).
narrative_ontology:epsilon_provenance(temple_sacrifice_obligation__messianic_suspension__mvic_d3, 0.05, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(temple_sacrifice_obligation__messianic_suspension__mvic_d3_tests).

% OQ-194: diagnostic probe, NOT a gate. Failure here means the authored
% mountain claim diverges from the story's computed metrics (claim != actual
% is the DR core) -- contested/extractive territory, not a regression. Bars
% (E=<0.25, S=<0.05, AC>=0.85, R=<0.15) are hardcoded; recalibration -> OQ-48.
test(mountain_threshold_validation) :-
    config:param(extractiveness_metric_name, ExtMetricName),
    narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__mvic_d3, ExtMetricName, E),
    domain_priors:suppression_score(temple_sacrifice_obligation__messianic_suspension__mvic_d3, S),
    E =< 0.25,
    S =< 0.05.

test(nl_profile_validation) :-
    domain_priors:emerges_naturally(temple_sacrifice_obligation__messianic_suspension__mvic_d3),
    narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__mvic_d3, accessibility_collapse, AC),
    narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__mvic_d3, resistance, R),
    AC >= 0.85,
    R =< 0.15.

:- end_tests(temple_sacrifice_obligation__messianic_suspension__mvic_d3_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extremely low extractiveness (0.05) because no current obligation flows resources to any party; high theater_ratio (0.80) reflects that a large share of activity is performative readiness for a future that may not come, yet the structure persists as identity-maintenance. Near-zero suppression (0.02) and resistance (0.03) because the constraint relies on voluntary deference to messianic timing, not coercion. High accessibility_collapse (0.85) because the framework presents the suspension as the only religiously valid stance, collapsing alternative interpretations of Temple absence.
 *
 * PERSPECTIVAL GAP:
 *   From the halakhic authority's seat, the constraint is genuine coordination preserving communal readiness without current burden; from the Ossary Ferrymen's Guild's seat, the same structure operates as identity-locked cost-bearing without corresponding benefit, creating a perspectival gap between perceived coordination and experienced burden-bearing.
 *
 * DIRECTIONALITY LOGIC:
 *   The Ossary Ferrymen's Guild bears costs (training, readiness, opportunity cost) without receiving current benefits — structurally a target despite the lack of active extraction, hence identity_locked exit and payer role. Halakhic authority benefits by avoiding adjudication disputes and maintaining legitimacy through deference to divine timing — beneficiary role with constrained exit. Talmudic students gain preparatory knowledge without obligation — beneficiary role with mobile exit. The messianic-expectant public is excluded from voice in the suspension decision but suffers no direct cost — excluded role.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint avoids mandatrophy by design: its justification is entirely transitional (deference to messianic restoration), not steady-state benefit extraction. The authority structure does not extract substantial benefit from preventing kernel revision; instead, it derives legitimacy from admitting current inapplicability and awaiting divine resolution. Were the constraint to persist beyond its transitional function as a source of institutional benefit, it would become a piton, but the messianic suspension framework explicitly rejects steady-state operation.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    messianic_timing_uncertainty,
    'Is the messianic restoration event a knowable future occurrence that justifies current suspension, or is the deferral an open-ended cover for institutional avoidance of adjudication?',
    'If historical patterns show repeated deferral beyond reasonable horizons with institutional benefit accrual, reclassify as partially extractive; if restoration occurs within generational expectations with communal validation, affirm the suspension''s legitimacy.',
    'If the deferral is institutionalized avoidance, the constraint''s effective extraction increases as readiness costs persist without eventual benefit flow; if genuine, the low extractiveness reflects legitimate transitional deference.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(messianic_timing_uncertainty, empirical, 'Whether messianic timing is a legitimate deferral mechanism or institutionalized avoidance.').

omega_variable(
    knowledge_maintenance_vs_preparation,
    'Is study of Temple service law purely knowledge-in-waiting (maintenance for future use) or does it function as occupational preparation that benefits scholars in the present?',
    'Track whether scholars convert Temple study into present-day occupational authority, teaching roles, or interpretive influence outside the preparation framework; if so, reclassify study_as_occupation as structurally dominant.',
    'If study functions as present occupation, the constraint gains a beneficiary set (scholars) extracting status and influence, increasing effective extraction; if pure knowledge maintenance, the beneficiary role remains limited to preparatory readiness without present gain.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(knowledge_maintenance_vs_preparation, conceptual, 'Whether Temple study is knowledge maintenance or present occupational preparation.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(temple_sacrifice_obligation__messianic_suspension__mvic_d3, 0, 2000).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(temp_tr_t0, temple_sacrifice_obligation__messianic_suspension__mvic_d3, theater_ratio, 0, 0.75).
narrative_ontology:measurement(temp_tr_t500, temple_sacrifice_obligation__messianic_suspension__mvic_d3, theater_ratio, 500, 0.78).
narrative_ontology:measurement(temp_tr_t1000, temple_sacrifice_obligation__messianic_suspension__mvic_d3, theater_ratio, 1000, 0.8).
narrative_ontology:measurement(temp_tr_t1500, temple_sacrifice_obligation__messianic_suspension__mvic_d3, theater_ratio, 1500, 0.81).
narrative_ontology:measurement(temp_tr_t2000, temple_sacrifice_obligation__messianic_suspension__mvic_d3, theater_ratio, 2000, 0.8).

% Extraction over time
narrative_ontology:measurement(temp_be_t0, temple_sacrifice_obligation__messianic_suspension__mvic_d3, base_extractiveness, 0, 0.03).
narrative_ontology:measurement(temp_be_t500, temple_sacrifice_obligation__messianic_suspension__mvic_d3, base_extractiveness, 500, 0.04).
narrative_ontology:measurement(temp_be_t1000, temple_sacrifice_obligation__messianic_suspension__mvic_d3, base_extractiveness, 1000, 0.05).
narrative_ontology:measurement(temp_be_t1500, temple_sacrifice_obligation__messianic_suspension__mvic_d3, base_extractiveness, 1500, 0.05).
narrative_ontology:measurement(temp_be_t2000, temple_sacrifice_obligation__messianic_suspension__mvic_d3, base_extractiveness, 2000, 0.05).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(temple_sacrifice_obligation__messianic_suspension__mvic_d3, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

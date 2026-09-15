% ============================================================================
% CONSTRAINT STORY: takings_clause_boundary__physical_appropriation_reading__base_d1
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-24
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_takings_clause_boundary__physical_appropriation_reading__base_d1, []).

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
    narrative_ontology:cs_created_at/2,
    narrative_ontology:epsilon_provenance/5,
    narrative_ontology:human_readable/2,
    narrative_ontology:topic_domain/2.

/* ==========================================================================
   1. NARRATIVE CONTEXT
   ========================================================================== */

/**
 * CONSTRAINT IDENTIFICATION
 *   constraint_id: takings_clause_boundary__physical_appropriation_reading__base_d1
 *   human_readable: Physical Appropriation Reading of the Takings Clause
 *   domain: constitutional_law/property_rights
 *
 * SUMMARY:
 *   This constraint story represents the physical appropriation reading of
 *   the Takings Clause, which holds that compensation is required only when
 *   government directly seizes private property or permanently occupies it.
 *   Regulatory actions that diminish property value but do not involve
 *   physical appropriation do not trigger compensation under this view. The
 *   kernel is the Takings Clause boundary itself, and this reading is one of
 *   three contested interpretations.
 *
 * KEY AGENTS:
 *   - physically_dispossessed_owners: Primary target (powerless/trapped) — bears extraction via uncompensated loss in edge cases
 *   - regulatory_affected_owners: Excluded (powerless/trapped) — would object but are outside the compensation rule
 *   - government: Primary beneficiary (institutional/arbitrage) — retains regulatory power without compensation obligation
 *   - judicial_interpreters: Analytical observer — sees full structure and applies the physical test
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(takings_clause_boundary__physical_appropriation_reading__base_d1, 0.35).
domain_priors:suppression_score(takings_clause_boundary__physical_appropriation_reading__base_d1, 0.15).
domain_priors:theater_ratio(takings_clause_boundary__physical_appropriation_reading__base_d1, 0.08).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__base_d1, extractiveness, 0.35).
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__base_d1, suppression_requirement, 0.15).
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__base_d1, theater_ratio, 0.08).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__base_d1, accessibility_collapse, 0.25).
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__base_d1, resistance, 0.1).

% --- Constraint claim ---
narrative_ontology:constraint_claim(takings_clause_boundary__physical_appropriation_reading__base_d1, mountain).
narrative_ontology:human_readable(takings_clause_boundary__physical_appropriation_reading__base_d1, "Physical Appropriation Reading of the Takings Clause").
narrative_ontology:topic_domain(takings_clause_boundary__physical_appropriation_reading__base_d1, "constitutional_law/property_rights").

domain_priors:emerges_naturally(takings_clause_boundary__physical_appropriation_reading__base_d1).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(takings_clause_boundary__physical_appropriation_reading__base_d1, 'a6a17653-538b-4497-b5d0-e939416df979').
narrative_ontology:cs_kernel_codification('a6a17653-538b-4497-b5d0-e939416df979', formalized).
narrative_ontology:cs_authority_grounding('a6a17653-538b-4497-b5d0-e939416df979', lineage).
narrative_ontology:cs_interpretation_layer_present('a6a17653-538b-4497-b5d0-e939416df979').
narrative_ontology:cs_reading_relation('a6a17653-538b-4497-b5d0-e939416df979', takings_clause_boundary__regulatory_takings_reading__base_d1, influences).
narrative_ontology:cs_reading_relation('a6a17653-538b-4497-b5d0-e939416df979', takings_clause_boundary__categorical_takings_reading__base_d1, coexists_with).
narrative_ontology:cs_axiom('a6a17653-538b-4497-b5d0-e939416df979', foundational, physical_appropriation_required_for_compensation).
narrative_ontology:cs_axiom_status(physical_appropriation_required_for_compensation, holdable).
narrative_ontology:cs_axiom_grounding('a6a17653-538b-4497-b5d0-e939416df979', physical_appropriation_required_for_compensation, deontological).
narrative_ontology:cs_axiom('a6a17653-538b-4497-b5d0-e939416df979', secondary, regulatory_losses_are_background_risk).
narrative_ontology:cs_axiom_status(regulatory_losses_are_background_risk, holdable).
narrative_ontology:cs_axiom_grounding('a6a17653-538b-4497-b5d0-e939416df979', regulatory_losses_are_background_risk, deontological).
narrative_ontology:cs_created_at('a6a17653-538b-4497-b5d0-e939416df979', '').
narrative_ontology:cs_kernel_id(takings_clause_boundary__physical_appropriation_reading__base_d1, takings_clause_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_victim(takings_clause_boundary__physical_appropriation_reading__base_d1, physically_dispossessed_owners).
narrative_ontology:constraint_vindicates(takings_clause_boundary__physical_appropriation_reading__base_d1, physical_takings_require_compensation).
narrative_ontology:constraint_vindicates(takings_clause_boundary__physical_appropriation_reading__base_d1, regulatory_takings_presumption_against_compensation).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Owners whose land is physically seized or permanently occupied by government without consent; they bear the full loss of use and title but receive compensation only under this narrow reading.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__physical_appropriation_reading__base_d1, physically_dispossessed_owners, payer,
    powerless, biographical, trapped, national).

% Owners suffering economic loss from regulations (e.g., zoning, environmental limits) that do not involve physical appropriation; they receive no compensation under this reading and bear losses as background risk.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__physical_appropriation_reading__base_d1, regulatory_affected_owners, excluded,
    powerless, biographical, trapped, national).

% Sets and enforces the takings clause boundary; retains broad regulatory power to diminish property value without compensation, but must pay for physical seizures or permanent occupations.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__physical_appropriation_reading__base_d1, government, agenda_setter,
    institutional, generational, arbitrage, national).

% Courts applying the physical appropriation test to determine when compensation is required; they distinguish physical takings from regulatory effects.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__physical_appropriation_reading__base_d1, judicial_interpreters, observer,
    analytical, generational, analytical, national).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Defines the boundary between government actions requiring compensation and those that do not, providing clarity on property rights limits.
% TRANSFER_FUNCTION: Shifts the burden of loss from government to property owners only in cases of direct physical seizure or permanent occupation; regulatory losses remain with owners.
% ABSENT_VOICES: Regulatory-affected owners would object if present, arguing that economic destruction from regulation is equivalent to physical taking, but they are excluded by the narrow physical appropriation rule.
% DISAPPEARANCE_RATIONALE: If the physical appropriation rule vanished overnight, regulatory takings claims would proliferate, compensation demands would rise for value-diminishing regulations, and government would face significant financial liability for routine land-use decisions.
% FOUNDING_PROBLEM: Determining when government interference with private property necessitates compensation to avoid uncompensated takings.
% FOUNDING_PROBLEM_CORROBORATION: Legal scholars outside the judiciary (e.g., property rights advocates, regulatory scholars) confirm the founding problem remains live as courts continue to grapple with the compensation threshold.
narrative_ontology:disappearance_verdict(takings_clause_boundary__physical_appropriation_reading__base_d1, world_rearranges).
narrative_ontology:founding_problem_status(takings_clause_boundary__physical_appropriation_reading__base_d1, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(takings_clause_boundary__physical_appropriation_reading__base_d1, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(takings_clause_boundary__physical_appropriation_reading__base_d1, 'none', 1).
narrative_ontology:epsilon_provenance(takings_clause_boundary__physical_appropriation_reading__base_d1, 0.35, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(takings_clause_boundary__physical_appropriation_reading__base_d1_tests).

% OQ-194: diagnostic probe, NOT a gate. Failure here means the authored
% mountain claim diverges from the story's computed metrics (claim != actual
% is the DR core) -- contested/extractive territory, not a regression. Bars
% (E=<0.25, S=<0.05, AC>=0.85, R=<0.15) are hardcoded; recalibration -> OQ-48.
test(mountain_threshold_validation) :-
    config:param(extractiveness_metric_name, ExtMetricName),
    narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__base_d1, ExtMetricName, E),
    domain_priors:suppression_score(takings_clause_boundary__physical_appropriation_reading__base_d1, S),
    E =< 0.25,
    S =< 0.05.

test(nl_profile_validation) :-
    domain_priors:emerges_naturally(takings_clause_boundary__physical_appropriation_reading__base_d1),
    narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__base_d1, accessibility_collapse, AC),
    narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__base_d1, resistance, R),
    AC >= 0.85,
    R =< 0.15.

:- end_tests(takings_clause_boundary__physical_appropriation_reading__base_d1_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is low (0.35 at interval end) because compensation is required only in narrow physical appropriation cases; most regulatory impositions incur no compensation obligation. Suppression is very low (0.15) because the constraint does not actively prevent exit or alternatives — owners can still use property subject to regulation, and government faces no barrier to regulating. Theater ratio is minimal (0.08) as the rule is applied with little performative overhead; most effort goes to determining whether physical appropriation occurred. Accessibility collapse is moderate (0.25) because while regulatory alternatives exist, the physical appropriation rule itself is well-understood and rarely circumvented. Resistance is low (0.10) because the constraint aligns with background property norms and does not provoke significant opposition beyond the excluded regulatory-affected owners.
 *
 * PERSPECTIVAL GAP:
 *   From government's perspective, the constraint enables beneficial regulatory flexibility without compensation costs. From physically dispossessed owners' perspective, it imposes significant loss only in rare physical taking cases. From regulatory-affected owners' perspective, the constraint denies them compensation despite substantial losses, creating a perspectival gap between those inside and outside the rule's scope.
 *
 * DIRECTIONALITY LOGIC:
 *   Government is the structural beneficiary: it retains the power to regulate property use without compensation, gaining regulatory flexibility at little cost (d near beneficiary end). Physically dispossessed owners are the targets: they bear the full loss when physical seizure occurs but only receive compensation under this narrow reading (d near target end). Regulatory-affected owners are excluded: they suffer losses but are structurally outside the compensation rule, so their exit options are trapped not by the constraint itself but by its narrow scope. Judicial interpreters are analytical observers with no stake in the outcome.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint has not resolved mandatrophy because the founding problem — determining when compensation is required — remains live and contested. The physical appropriation reading persists as one interpretation among others, and no single reading has gained dominance to render the arrangement obsolete.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    physical_vs_regulatory_equivalence,
    'Is there a principled distinction between physical appropriation and regulatory destruction of value, or is the distinction merely doctrinal?',
    'Empirical study of owner impact: if regulatory losses cause equivalent harm to physical takings, the distinction collapses; if physical takings involve unique burdens (e.g., loss of title, exclusion), the distinction holds.',
    'If equivalence is established, the physical appropriation reading loses its structural basis and converges with regulatory takings views; if not, the narrow reading retains justification.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(physical_vs_regulatory_equivalence, empirical, 'Whether physical and regulatory takings are structurally distinct in impact').

omega_variable(
    doctrinal_narrowing_pressure,
    'Does the physical appropriation reading face pressure to narrow further due to administrative ease, or to broaden due to fairness concerns?',
    'Judicial trend analysis: if courts increasingly require compensation for regulatory effects, broadening occurs; if they double down on physical tests, narrowing or stabilization occurs.',
    'Broadening would align the reading with regulatory takings views; narrowing would make it even more restrictive; stabilization would support its current form as a coherent midpoint.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(doctrinal_narrowing_pressure, conceptual, 'Directional pressure on the physical appropriation boundary from administrative and normative sources').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(takings_clause_boundary__physical_appropriation_reading__base_d1, 0, 235).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(taki_tr_t0, takings_clause_boundary__physical_appropriation_reading__base_d1, theater_ratio, 0, 0.02).
narrative_ontology:measurement(taki_tr_t47, takings_clause_boundary__physical_appropriation_reading__base_d1, theater_ratio, 47, 0.03).
narrative_ontology:measurement(taki_tr_t94, takings_clause_boundary__physical_appropriation_reading__base_d1, theater_ratio, 94, 0.04).
narrative_ontology:measurement(taki_tr_t141, takings_clause_boundary__physical_appropriation_reading__base_d1, theater_ratio, 141, 0.05).
narrative_ontology:measurement(taki_tr_t188, takings_clause_boundary__physical_appropriation_reading__base_d1, theater_ratio, 188, 0.06).
narrative_ontology:measurement(taki_tr_t235, takings_clause_boundary__physical_appropriation_reading__base_d1, theater_ratio, 235, 0.08).

% Extraction over time
narrative_ontology:measurement(taki_be_t0, takings_clause_boundary__physical_appropriation_reading__base_d1, base_extractiveness, 0, 0.1).
narrative_ontology:measurement(taki_be_t47, takings_clause_boundary__physical_appropriation_reading__base_d1, base_extractiveness, 47, 0.15).
narrative_ontology:measurement(taki_be_t94, takings_clause_boundary__physical_appropriation_reading__base_d1, base_extractiveness, 94, 0.2).
narrative_ontology:measurement(taki_be_t141, takings_clause_boundary__physical_appropriation_reading__base_d1, base_extractiveness, 141, 0.25).
narrative_ontology:measurement(taki_be_t188, takings_clause_boundary__physical_appropriation_reading__base_d1, base_extractiveness, 188, 0.3).
narrative_ontology:measurement(taki_be_t235, takings_clause_boundary__physical_appropriation_reading__base_d1, base_extractiveness, 235, 0.35).

% Suppression requirement over time
narrative_ontology:measurement(taki_su_t0, takings_clause_boundary__physical_appropriation_reading__base_d1, suppression_requirement, 0, 0.05).
narrative_ontology:measurement(taki_su_t47, takings_clause_boundary__physical_appropriation_reading__base_d1, suppression_requirement, 47, 0.07).
narrative_ontology:measurement(taki_su_t94, takings_clause_boundary__physical_appropriation_reading__base_d1, suppression_requirement, 94, 0.09).
narrative_ontology:measurement(taki_su_t141, takings_clause_boundary__physical_appropriation_reading__base_d1, suppression_requirement, 141, 0.11).
narrative_ontology:measurement(taki_su_t188, takings_clause_boundary__physical_appropriation_reading__base_d1, suppression_requirement, 188, 0.13).
narrative_ontology:measurement(taki_su_t235, takings_clause_boundary__physical_appropriation_reading__base_d1, suppression_requirement, 235, 0.15).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

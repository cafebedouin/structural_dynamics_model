% ============================================================================
% CONSTRAINT STORY: temple_sacrifice_obligation__messianic_suspension__mben_d3
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_temple_sacrifice_obligation__messianic_suspension__mben_d3, []).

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
    narrative_ontology:cs_created_at/2,
    narrative_ontology:epsilon_provenance/5,
    narrative_ontology:human_readable/2,
    narrative_ontology:topic_domain/2.

/* ==========================================================================
   1. NARRATIVE CONTEXT
   ========================================================================== */

/**
 * CONSTRAINT IDENTIFICATION
 *   constraint_id: temple_sacrifice_obligation__messianic_suspension__mben_d3
 *   human_readable: Messianic Suspension of Temple Sacrifice Obligation
 *   domain: religious/commitment_system
 *
 * SUMMARY:
 *   The obligation to perform Temple sacrifices is suspended pending
 *   messianic restoration—not fulfilled, not violated. This reading treats
 *   the suspension as a divinely ordained deferral that preserves the
 *   obligation in abeyance while maintaining communal readiness through
 *   study. The Vetterlein Custodial Trust collects surplus designated for
 *   future Temple use but bears no costs. Halakhic authorities administer the
 *   suspension and derive authority from its stability. Observant Jews engage
 *   in study-as-maintenance, which is neither compliance nor preparation but
 *   identity-preserving knowledge-in-waiting. Academic religious studies
 *   observe the phenomenon without commitment.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(temple_sacrifice_obligation__messianic_suspension__mben_d3, 0.05).
domain_priors:suppression_score(temple_sacrifice_obligation__messianic_suspension__mben_d3, 0.1).
domain_priors:theater_ratio(temple_sacrifice_obligation__messianic_suspension__mben_d3, 0.2).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__mben_d3, extractiveness, 0.05).
narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__mben_d3, suppression_requirement, 0.1).
narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__mben_d3, theater_ratio, 0.2).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__mben_d3, accessibility_collapse, 0.9).
narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__mben_d3, resistance, 0.05).

% --- Constraint claim ---
narrative_ontology:constraint_claim(temple_sacrifice_obligation__messianic_suspension__mben_d3, mountain).
narrative_ontology:human_readable(temple_sacrifice_obligation__messianic_suspension__mben_d3, "Messianic Suspension of Temple Sacrifice Obligation").
narrative_ontology:topic_domain(temple_sacrifice_obligation__messianic_suspension__mben_d3, "religious/commitment_system").

domain_priors:emerges_naturally(temple_sacrifice_obligation__messianic_suspension__mben_d3).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(temple_sacrifice_obligation__messianic_suspension__mben_d3, 'fcbbd9c5-9996-4eec-bb78-6151a5cf4e90').
narrative_ontology:cs_kernel_codification('fcbbd9c5-9996-4eec-bb78-6151a5cf4e90', fixed_text).
narrative_ontology:cs_authority_grounding('fcbbd9c5-9996-4eec-bb78-6151a5cf4e90', lineage).
narrative_ontology:cs_interpretation_layer_present('fcbbd9c5-9996-4eec-bb78-6151a5cf4e90').
narrative_ontology:cs_reading_relation('fcbbd9c5-9996-4eec-bb78-6151a5cf4e90', temple_sacrifice_obligation__study_as_archiving, coexists_with).
narrative_ontology:cs_reading_relation('fcbbd9c5-9996-4eec-bb78-6151a5cf4e90', temple_sacrifice_obligation__study_as_occupation, coexists_with).
narrative_ontology:cs_axiom('fcbbd9c5-9996-4eec-bb78-6151a5cf4e90', foundational, obligation_suspended_pending_restoration).
narrative_ontology:cs_axiom_status(obligation_suspended_pending_restoration, holdable).
narrative_ontology:cs_axiom_grounding('fcbbd9c5-9996-4eec-bb78-6151a5cf4e90', obligation_suspended_pending_restoration, deontological).
narrative_ontology:cs_axiom('fcbbd9c5-9996-4eec-bb78-6151a5cf4e90', foundational, study_as_maintenance_not_compliance).
narrative_ontology:cs_axiom_status(study_as_maintenance_not_compliance, holdable).
narrative_ontology:cs_axiom_grounding('fcbbd9c5-9996-4eec-bb78-6151a5cf4e90', study_as_maintenance_not_compliance, deontological).
narrative_ontology:cs_created_at('fcbbd9c5-9996-4eec-bb78-6151a5cf4e90', '').
narrative_ontology:cs_kernel_id(temple_sacrifice_obligation__messianic_suspension__mben_d3, temple_sacrifice_obligation).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(temple_sacrifice_obligation__messianic_suspension__mben_d3, vetterlein_custodial_trust).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(temple_sacrifice_obligation__messianic_suspension__mben_d3, observant_jews).
narrative_ontology:constraint_vindicates(temple_sacrifice_obligation__messianic_suspension__mben_d3, temple_restoration_eschatology).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Collects surplus from the suspended obligation arrangement (e.g., endowments, donations designated for future Temple use). Bears no costs of the arrangement and has no exit obligation.
narrative_ontology:constraint_stakeholder(temple_sacrifice_obligation__messianic_suspension__mben_d3, vetterlein_custodial_trust, beneficiary,
    organized, generational, constrained, national).

% Administer the suspension ruling, declare when messianic restoration occurs, and oversee study-as-maintenance. They do not extract from the arrangement but derive authority from its stability.
narrative_ontology:constraint_stakeholder(temple_sacrifice_obligation__messianic_suspension__mben_d3, halakhic_authorities, agenda_setter,
    institutional, generational, constrained, national).

% Maintain knowledge of sacrifice law through study, neither fulfilling nor violating the obligation. They benefit from religious continuity and identity preservation but bear no active costs or extraction.
narrative_ontology:constraint_stakeholder(temple_sacrifice_obligation__messianic_suspension__mben_d3, observant_jews, beneficiary,
    organized, biographical, identity_locked, national).

% Study the historical, legal, and phenomenological aspects of the suspension and Temple restoration beliefs without commitment to either.
narrative_ontology:constraint_stakeholder(temple_sacrifice_obligation__messianic_suspension__mben_d3, academic_religious_studies, observer,
    analytical, generational, analytical, global).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains communal readiness and doctrinal coherence for a future Temple restoration without requiring premature action or risking violation.
% TRANSFER_FUNCTION: Moves no material goods or services; transfers attentional and cognitive resources toward study-as-maintenance of sacrificial law in anticipation of messianic restoration.
% ABSENT_VOICES: Those who would advocate for immediate reinstatement of sacrifice (viewing suspension as unlawful delay) or for permanent abolition (viewing the obligation as obsolete) are not in the decision-making room; their positions are held outside the halakhic consensus framework.
% DISAPPEARANCE_RATIONALE: If the suspension ruling vanished overnight, observant Jews would face immediate pressure to reinstate sacrifice or declare the obligation void, leading to schism, urgent attempts at Temple restoration, or abandonment of the practice—rearranging religious life around the abrupt end of the waiting period.
% FOUNDING_PROBLEM: The absence of the Temple creates a halakhic void: how to relate to the sacrificial obligation when its physical fulfillment is impossible without violating divine law or falling into inaction.
% FOUNDING_PROBLEM_CORROBORATION: Academic religious studies scholars outside the observant community attest that the suspension arose as a coherent response to the destruction of the Second Temple and has been maintained as a live halakhic position through centuries of exile.
narrative_ontology:disappearance_verdict(temple_sacrifice_obligation__messianic_suspension__mben_d3, world_rearranges).
narrative_ontology:founding_problem_status(temple_sacrifice_obligation__messianic_suspension__mben_d3, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(temple_sacrifice_obligation__messianic_suspension__mben_d3, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(temple_sacrifice_obligation__messianic_suspension__mben_d3, 'none', 1).
narrative_ontology:epsilon_provenance(temple_sacrifice_obligation__messianic_suspension__mben_d3, 0.05, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(temple_sacrifice_obligation__messianic_suspension__mben_d3_tests).

% OQ-194: diagnostic probe, NOT a gate. Failure here means the authored
% mountain claim diverges from the story's computed metrics (claim != actual
% is the DR core) -- contested/extractive territory, not a regression. Bars
% (E=<0.25, S=<0.05, AC>=0.85, R=<0.15) are hardcoded; recalibration -> OQ-48.
test(mountain_threshold_validation) :-
    config:param(extractiveness_metric_name, ExtMetricName),
    narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__mben_d3, ExtMetricName, E),
    domain_priors:suppression_score(temple_sacrifice_obligation__messianic_suspension__mben_d3, S),
    E =< 0.25,
    S =< 0.05.

test(nl_profile_validation) :-
    domain_priors:emerges_naturally(temple_sacrifice_obligation__messianic_suspension__mben_d3),
    narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__mben_d3, accessibility_collapse, AC),
    narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__mben_d3, resistance, R),
    AC >= 0.85,
    R =< 0.15.

:- end_tests(temple_sacrifice_obligation__messianic_suspension__mben_d3_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is very low (0.05) because no active extraction occurs—no party bears costs for the benefit of another. Suppression is low (0.1) because exit is not coerced; identity-locked observant Jews remain by choice, not force. Theater ratio is low (0.2) because the arrangement is largely functional (preserving knowledge, maintaining trust in restoration) with minimal performance. Accessibility collapse is high (0.9) because the messianic restoration framework leaves little room for alternative interpretations of the obligation's status within the halakhic system. Resistance is near-zero (0.05) because the suspension faces little active opposition within the observant community—it is the accepted framework for managing the Temple's absence.
 *
 * PERSPECTIVAL GAP:
 *   From the beneficiary/TRUST and observant JEW seats, the arrangement is a low-cost coordination mechanism preserving readiness and identity. From a hypothetical external agitator seat (e.g., one demanding immediate reinstatement), the same structure would appear as coercive delay. However, no such seat exists within the declaring halakhic consensus—the perspectival gap is between the internal reading and external alternatives, not between internal seats.
 *
 * DIRECTIONALITY LOGIC:
 *   The Vetterlein Custodial Trust is a structural beneficiary (collects surplus, bears no costs—d near 0.0). Halakhic authorities are neutral agenda-setters (d ~0.5)—they administer but do not extract. Observant Jews are identity-locked beneficiaries (d near 0.0)—they gain religious continuity and identity from study-as-maintenance without bearing costs or extraction. The engine computes low d for beneficiaries, resulting in negligible or negative effective extraction (subsidy) across seats.
 *
 * MANDATROPHY ANALYSIS:
 *   The suspension arrangement avoids mandatrophy by being explicitly temporally bounded: its justification is the pending messianic restoration, not the steady state. The authority structure does not deny the temporal bounds—it defers adjudication to the future event. This prevents the drift into inertial performance seen in pitons, as the sunset clause (messianic restoration) is integral to the claim, not theatrical.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    surplus_allocation_ambiguity,
    'Is the surplus collected by the Vetterlein Custodial Trust truly held for future Temple use, or has it been repurposed for other communal needs over time?',
    'Historical audit of Trust disbursements across centuries to determine whether funds were ever diverted from Temple-designated purposes.',
    'If surplus was repurposed, the Trust would be a concealed beneficiary extracting value from the suspension arrangement, increasing effective extractiveness and potentially shifting classification toward snare or tangled_rope.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(surplus_allocation_ambiguity, empirical, 'Whether the custodial trust''s beneficiary status is structurally sound or constitutes concealed extraction.').

omega_variable(
    identity_locked_vs_coerced_exit,
    'Are observant Jews identity-locked into the suspension arrangement, or is their continued adherence maintained by low-grade coercion (social pressure, normative expectation) that would qualify as suppression if measured?',
    'Longitudinal study of observant Jews who leave the community: whether departure correlates with reduced social pressure or requires overcoming identity-fusion mechanisms independent of external pressure.',
    'If adherence is identity-locked, suppression remains low (structural derivation holds). If maintained by coercion, suppression is underestimated, and the constraint may function as a low-level snare on observant Jews.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(identity_locked_vs_coerced_exit, empirical, 'Whether the identity_locked exit option for observant Jews reflects genuine identity fusion or obscured suppression.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(temple_sacrifice_obligation__messianic_suspension__mben_d3, 0, 2000).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(temp_tr_t0, temple_sacrifice_obligation__messianic_suspension__mben_d3, theater_ratio, 0, 0.1).
narrative_ontology:measurement(temp_tr_t500, temple_sacrifice_obligation__messianic_suspension__mben_d3, theater_ratio, 500, 0.15).
narrative_ontology:measurement(temp_tr_t1000, temple_sacrifice_obligation__messianic_suspension__mben_d3, theater_ratio, 1000, 0.18).
narrative_ontology:measurement(temp_tr_t1500, temple_sacrifice_obligation__messianic_suspension__mben_d3, theater_ratio, 1500, 0.2).
narrative_ontology:measurement(temp_tr_t2000, temple_sacrifice_obligation__messianic_suspension__mben_d3, theater_ratio, 2000, 0.2).

% Extraction over time
narrative_ontology:measurement(temp_be_t0, temple_sacrifice_obligation__messianic_suspension__mben_d3, base_extractiveness, 0, 0.02).
narrative_ontology:measurement(temp_be_t500, temple_sacrifice_obligation__messianic_suspension__mben_d3, base_extractiveness, 500, 0.03).
narrative_ontology:measurement(temp_be_t1000, temple_sacrifice_obligation__messianic_suspension__mben_d3, base_extractiveness, 1000, 0.04).
narrative_ontology:measurement(temp_be_t1500, temple_sacrifice_obligation__messianic_suspension__mben_d3, base_extractiveness, 1500, 0.05).
narrative_ontology:measurement(temp_be_t2000, temple_sacrifice_obligation__messianic_suspension__mben_d3, base_extractiveness, 2000, 0.05).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(temple_sacrifice_obligation__messianic_suspension__mben_d3, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

% ============================================================================
% CONSTRAINT STORY: takings_clause_boundary__physical_appropriation_reading__mben_d1
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_takings_clause_boundary__physical_appropriation_reading__mben_d1, []).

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
 *   constraint_id: takings_clause_boundary__physical_appropriation_reading__mben_d1
 *   human_readable: Physical Appropriation Takings Clause Boundary
 *   domain: constitutional_law/property_rights
 *
 * SUMMARY:
 *   This constraint reading holds that only direct physical seizures or
 *   permanent physical occupations of property trigger the compensation
 *   requirement under the Takings Clause. Regulatory actions that diminish
 *   economic value do not require compensation, even if they substantially
 *   reduce property value. The principle originates from cases like Loretto
 *   v. Teleprompter Manhattan CATV Corp. (physical occupation) and is
 *   contrasted with regulatory takings doctrines like Penn Central
 *   Transportation Co. v. New York City. The Vetterlein Custodial Trust is
 *   identified as a structural beneficiary that collects surplus without
 *   bearing costs, reflecting institutional arrangements that benefit from
 *   the narrow boundary.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(takings_clause_boundary__physical_appropriation_reading__mben_d1, 0.15).
domain_priors:suppression_score(takings_clause_boundary__physical_appropriation_reading__mben_d1, 0.1).
domain_priors:theater_ratio(takings_clause_boundary__physical_appropriation_reading__mben_d1, 0.05).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__mben_d1, extractiveness, 0.15).
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__mben_d1, suppression_requirement, 0.1).
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__mben_d1, theater_ratio, 0.05).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__mben_d1, accessibility_collapse, 0.9).
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__mben_d1, resistance, 0.05).

% --- Constraint claim ---
narrative_ontology:constraint_claim(takings_clause_boundary__physical_appropriation_reading__mben_d1, mountain).
narrative_ontology:human_readable(takings_clause_boundary__physical_appropriation_reading__mben_d1, "Physical Appropriation Takings Clause Boundary").
narrative_ontology:topic_domain(takings_clause_boundary__physical_appropriation_reading__mben_d1, "constitutional_law/property_rights").

domain_priors:emerges_naturally(takings_clause_boundary__physical_appropriation_reading__mben_d1).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(takings_clause_boundary__physical_appropriation_reading__mben_d1, '30d86701-03dc-4226-bf7b-9b4f4683cbc9').
narrative_ontology:cs_kernel_codification('30d86701-03dc-4226-bf7b-9b4f4683cbc9', formalized).
narrative_ontology:cs_authority_grounding('30d86701-03dc-4226-bf7b-9b4f4683cbc9', lineage).
narrative_ontology:cs_interpretation_layer_present('30d86701-03dc-4226-bf7b-9b4f4683cbc9').
narrative_ontology:cs_reading_relation('30d86701-03dc-4226-bf7b-9b4f4683cbc9', takings_clause_boundary__regulatory_takings_reading__mben_d1, influences).
narrative_ontology:cs_reading_relation('30d86701-03dc-4226-bf7b-9b4f4683cbc9', takings_clause_boundary__categorical_takings_reading__mben_d1, coexists_with).
narrative_ontology:cs_axiom('30d86701-03dc-4226-bf7b-9b4f4683cbc9', foundational, physical_intrusion_required_for_taking).
narrative_ontology:cs_axiom_status(physical_intrusion_required_for_taking, holdable).
narrative_ontology:cs_axiom_grounding('30d86701-03dc-4226-bf7b-9b4f4683cbc9', physical_intrusion_required_for_taking, deontological).
narrative_ontology:cs_axiom('30d86701-03dc-4226-bf7b-9b4f4683cbc9', foundational, regulatory_value_loss_not_a_taking).
narrative_ontology:cs_axiom_status(regulatory_value_loss_not_a_taking, holdable).
narrative_ontology:cs_axiom_grounding('30d86701-03dc-4226-bf7b-9b4f4683cbc9', regulatory_value_loss_not_a_taking, deontological).
narrative_ontology:cs_reference_frame('30d86701-03dc-4226-bf7b-9b4f4683cbc9', physical_intrusion_as_core_takings_principle).
narrative_ontology:cs_drift_state('30d86701-03dc-4226-bf7b-9b4f4683cbc9', contemporary_regulatory_takings_debates, gap(authority_erosion, minor, false)).
narrative_ontology:cs_created_at('30d86701-03dc-4226-bf7b-9b4f4683cbc9', '').
narrative_ontology:cs_kernel_id(takings_clause_boundary__physical_appropriation_reading__mben_d1, takings_clause_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(takings_clause_boundary__physical_appropriation_reading__mben_d1, vetterlein_custodial_trust).
narrative_ontology:constraint_vindicates(takings_clause_boundary__physical_appropriation_reading__mben_d1, physical_takings_compensation_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Collects surplus from the takings clause arrangement without bearing any of its costs or administrative burdens.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__physical_appropriation_reading__mben_d1, vetterlein_custodial_trust, beneficiary,
    institutional, generational, arbitrage, national).

% Experience regulatory losses as background risk; only seek compensation for direct physical seizures or permanent physical occupations of their property.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__physical_appropriation_reading__mben_d1, property_owners, excluded,
    organized, biographical, constrained, national).

% Administers the takings clause framework, retains broad regulatory power without compensation obligation for non-physical appropriations, and benefits from the ability to regulate property without paying for diminished value.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__physical_appropriation_reading__mben_d1, government, agenda_setter,
    institutional, generational, arbitrage, national).

% Interprets the takings clause, distinguishing between physical appropriations requiring compensation and regulatory actions that do not.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__physical_appropriation_reading__mben_d1, judiciary, observer,
    institutional, generational, analytical, national).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Establishes a clear boundary for when government must compensate property owners for takings, reducing litigation and uncertainty in property regulation.
% TRANSFER_FUNCTION: Moves compensation obligation from government to property owners only in cases of direct physical seizure or permanent physical occupation; regulatory actions that diminish value involve no transfer.
% ABSENT_VOICES: Property owners who suffer significant regulatory diminution of value but no physical appropriation would object if present; they bear losses as background risk without compensation.
% DISAPPEARANCE_RATIONALE: If the physical appropriation boundary vanished overnight, governments would face compensation claims for a wide range of regulatory actions, altering land use planning, environmental regulation, and economic policy; property owners would seek compensation for regulatory losses currently borne as background risk.
% FOUNDING_PROBLEM: Determining when government actions constitute a taking requiring just compensation under the Fifth Amendment, particularly distinguishing physical appropriations from regulatory actions.
% FOUNDING_PROBLEM_CORROBORATION: Property rights advocacy groups and economic analysts outside the government-beneficiary attest that the founding problem remains live, as regulatory takings debates continue in courts and scholarship.
narrative_ontology:disappearance_verdict(takings_clause_boundary__physical_appropriation_reading__mben_d1, world_rearranges).
narrative_ontology:founding_problem_status(takings_clause_boundary__physical_appropriation_reading__mben_d1, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(takings_clause_boundary__physical_appropriation_reading__mben_d1, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(takings_clause_boundary__physical_appropriation_reading__mben_d1, 'none', 1).
narrative_ontology:epsilon_provenance(takings_clause_boundary__physical_appropriation_reading__mben_d1, 0.15, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(takings_clause_boundary__physical_appropriation_reading__mben_d1_tests).

% OQ-194: diagnostic probe, NOT a gate. Failure here means the authored
% mountain claim diverges from the story's computed metrics (claim != actual
% is the DR core) -- contested/extractive territory, not a regression. Bars
% (E=<0.25, S=<0.05, AC>=0.85, R=<0.15) are hardcoded; recalibration -> OQ-48.
test(mountain_threshold_validation) :-
    config:param(extractiveness_metric_name, ExtMetricName),
    narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__mben_d1, ExtMetricName, E),
    domain_priors:suppression_score(takings_clause_boundary__physical_appropriation_reading__mben_d1, S),
    E =< 0.25,
    S =< 0.05.

test(nl_profile_validation) :-
    domain_priors:emerges_naturally(takings_clause_boundary__physical_appropriation_reading__mben_d1),
    narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__mben_d1, accessibility_collapse, AC),
    narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__mben_d1, resistance, R),
    AC >= 0.85,
    R =< 0.15.

:- end_tests(takings_clause_boundary__physical_appropriation_reading__mben_d1_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is low (0.15) because compensation is required only in narrow circumstances of physical appropriation, leaving most regulatory actions uncompensated. Suppression is low (0.10) as the constraint does not actively coerce or suppress alternatives; it sets a clear legal boundary. Theater ratio is minimal (0.05) as the constraint's function is largely juridical and not performative. Accessibility collapse is high (0.90) because the physical appropriation rule is seen as a near-natural limit on government power, making alternative interpretations difficult to conceive. Resistance is low (0.05) as the constraint faces little active opposition; debates occur within judicial interpretation rather than mass resistance.
 *
 * PERSPECTIVAL GAP:
 *   From the government's perspective, the constraint enables broad regulatory power without compensation, functioning as a coordination tool for land use. From property owners' perspective, regulatory losses are borne as background risk, and only physical appropriations trigger compensation, creating a sense of uneven burden. The engine computes this divergence from structural data; the claimed mountain type reflects the belief that the constraint is a structural limit on government power akin to a natural law, despite the beneficiary declaration triggering false summit scrutiny.
 *
 * DIRECTIONALITY LOGIC:
 *   The Vetterlein Custodial Trust benefits without cost (d near 0.0). Government retains regulatory power without compensation obligation for non-physical actions, positioning it as a beneficiary-agenda setter hybrid with low directionality. Property owners bear regulatory losses as background risk and only gain compensation for physical appropriations, placing them near the target end (d near 0.8-0.9) due to constrained exit and identity-locked aspects of property ownership. Judiciary acts as an analytical observer with no direct stake.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint has not outlived its function; it continues to serve the coordination purpose of defining a clear compensable boundary. No mandatrophy is present, as the arrangement remains actively used and debated in jurisprudence without theatrical maintenance.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    natural_law_vs_constructed_boundary,
    'Is the physical appropriation boundary a genuine natural law of government power, or a constructed constraint that benefits identifiable agents like the Vetterlein Custodial Trust?',
    'Historical analysis of takings doctrine evolution across jurisdictions and time; comparative study of compensation triggers in other legal systems.',
    'If constructed, the constraint''s extractiveness may be higher than measured due to beneficiary capture; if natural law, the low extractiveness reflects a structural limit.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(natural_law_vs_constructed_boundary, empirical, 'Whether the takings boundary is a natural law or beneficiary-favoring construct').

omega_variable(
    regulatory_loss_background_risk,
    'Should regulatory losses that do not involve physical appropriation be compensated as background risks of property ownership, or are they correctly borne by owners without recompense?',
    'Economic analysis of investment behavior under different compensation rules; empirical study of property market reactions to regulatory changes.',
    'If regulatory losses should be compensated, the constraint''s extractiveness increases significantly as government bears more costs; if correctly borne, the current low extractiveness stands.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(regulatory_loss_background_risk, empirical, 'Whether regulatory diminution of value constitutes a taking requiring compensation').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(takings_clause_boundary__physical_appropriation_reading__mben_d1, 0, 200).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(taki_tr_t0, takings_clause_boundary__physical_appropriation_reading__mben_d1, theater_ratio, 0, 0.02).
narrative_ontology:measurement(taki_tr_t50, takings_clause_boundary__physical_appropriation_reading__mben_d1, theater_ratio, 50, 0.03).
narrative_ontology:measurement(taki_tr_t100, takings_clause_boundary__physical_appropriation_reading__mben_d1, theater_ratio, 100, 0.04).
narrative_ontology:measurement(taki_tr_t150, takings_clause_boundary__physical_appropriation_reading__mben_d1, theater_ratio, 150, 0.04).
narrative_ontology:measurement(taki_tr_t200, takings_clause_boundary__physical_appropriation_reading__mben_d1, theater_ratio, 200, 0.05).

% Extraction over time
narrative_ontology:measurement(taki_be_t0, takings_clause_boundary__physical_appropriation_reading__mben_d1, base_extractiveness, 0, 0.1).
narrative_ontology:measurement(taki_be_t50, takings_clause_boundary__physical_appropriation_reading__mben_d1, base_extractiveness, 50, 0.12).
narrative_ontology:measurement(taki_be_t100, takings_clause_boundary__physical_appropriation_reading__mben_d1, base_extractiveness, 100, 0.13).
narrative_ontology:measurement(taki_be_t150, takings_clause_boundary__physical_appropriation_reading__mben_d1, base_extractiveness, 150, 0.14).
narrative_ontology:measurement(taki_be_t200, takings_clause_boundary__physical_appropriation_reading__mben_d1, base_extractiveness, 200, 0.15).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(takings_clause_boundary__physical_appropriation_reading__mben_d1, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

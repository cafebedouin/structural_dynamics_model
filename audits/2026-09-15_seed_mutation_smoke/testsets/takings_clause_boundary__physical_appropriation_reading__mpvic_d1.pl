% ============================================================================
% CONSTRAINT STORY: takings_clause_boundary__physical_appropriation_reading__mpvic_d1
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_takings_clause_boundary__physical_appropriation_reading__mpvic_d1, []).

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
 *   constraint_id: takings_clause_boundary__physical_appropriation_reading__mpvic_d1
 *   human_readable: Takings Clause Boundary — Physical Appropriation Reading
 *   domain: constitutional_law/property_rights
 *
 * SUMMARY:
 *   This constraint reading holds that only direct physical seizures or
 *   permanent physical occupations of private property trigger the
 *   compensation requirement of the Takings Clause. Regulatory actions that
 *   diminish economic value but do not involve physical appropriation are
 *   considered non-compensable exercises of police power. The reading
 *   establishes a narrow victim set limited to those suffering physical
 *   dispossession, while allowing the government to regulate broadly without
 *   compensation obligation. Property owners subject to regulatory losses
 *   that render land unusable bear the costs as background risk.
 *
 * KEY AGENTS:
 *   - government: Primary beneficiary and agenda_setter (institutional/arbitrage) — sets regulatory policy without compensation obligation unless physical seizure occurs
 *   - regulated_industries: Beneficiary (organized/mobile) — gains regulatory stability without paying for economic losses from non-physical regulations
 *   - small_farmers: Primary payer (powerless/identity_locked) — bears regulatory losses that make farmland unusable without compensation, unable to exit due to land attachment and livelihood dependence
 *   - constitutional_scholars: Analytical observer (analytical/analytical) — evaluates the doctrine's consistency with constitutional text and historical practice
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(takings_clause_boundary__physical_appropriation_reading__mpvic_d1, 0.35).
domain_priors:suppression_score(takings_clause_boundary__physical_appropriation_reading__mpvic_d1, 0.25).
domain_priors:theater_ratio(takings_clause_boundary__physical_appropriation_reading__mpvic_d1, 0.1).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__mpvic_d1, extractiveness, 0.35).
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__mpvic_d1, suppression_requirement, 0.25).
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__mpvic_d1, theater_ratio, 0.1).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__mpvic_d1, accessibility_collapse, 0.85).
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__mpvic_d1, resistance, 0.2).

% --- Constraint claim ---
narrative_ontology:constraint_claim(takings_clause_boundary__physical_appropriation_reading__mpvic_d1, mountain).
narrative_ontology:human_readable(takings_clause_boundary__physical_appropriation_reading__mpvic_d1, "Takings Clause Boundary — Physical Appropriation Reading").
narrative_ontology:topic_domain(takings_clause_boundary__physical_appropriation_reading__mpvic_d1, "constitutional_law/property_rights").

domain_priors:emerges_naturally(takings_clause_boundary__physical_appropriation_reading__mpvic_d1).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(takings_clause_boundary__physical_appropriation_reading__mpvic_d1, 'db7726f8-8e5c-4215-951d-3fda1e9d0ba1').
narrative_ontology:cs_kernel_codification('db7726f8-8e5c-4215-951d-3fda1e9d0ba1', fixed_text).
narrative_ontology:cs_authority_grounding('db7726f8-8e5c-4215-951d-3fda1e9d0ba1', lineage).
narrative_ontology:cs_interpretation_layer_present('db7726f8-8e5c-4215-951d-3fda1e9d0ba1').
narrative_ontology:cs_reading_relation('db7726f8-8e5c-4215-951d-3fda1e9d0ba1', takings_clause_boundary__regulatory_takings_reading__mpvic_d1, forecloses).
narrative_ontology:cs_reading_relation('db7726f8-8e5c-4215-951d-3fda1e9d0ba1', takings_clause_boundary__categorical_takings_reading__mpvic_d1, influences).
narrative_ontology:cs_axiom('db7726f8-8e5c-4215-951d-3fda1e9d0ba1', foundational, compensation_only_for_physical_appropriation).
narrative_ontology:cs_axiom_status(compensation_only_for_physical_appropriation, holdable).
narrative_ontology:cs_axiom_grounding('db7726f8-8e5c-4215-951d-3fda1e9d0ba1', compensation_only_for_physical_appropriation, deontological).
narrative_ontology:cs_axiom('db7726f8-8e5c-4215-951d-3fda1e9d0ba1', foundational, police_power_extends_to_noncompensable_regulation).
narrative_ontology:cs_axiom_status(police_power_extends_to_noncompensable_regulation, holdable).
narrative_ontology:cs_axiom_grounding('db7726f8-8e5c-4215-951d-3fda1e9d0ba1', police_power_extends_to_noncompensable_regulation, deontological).
narrative_ontology:cs_reference_frame('db7726f8-8e5c-4215-951d-3fda1e9d0ba1', foundational_takings_understanding).
narrative_ontology:cs_drift_state('db7726f8-8e5c-4215-951d-3fda1e9d0ba1', contemporary_regulatory_state, gap(authority_erosion, minor, false)).
narrative_ontology:cs_created_at('db7726f8-8e5c-4215-951d-3fda1e9d0ba1', '').
narrative_ontology:cs_kernel_id(takings_clause_boundary__physical_appropriation_reading__mpvic_d1, takings_clause_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(takings_clause_boundary__physical_appropriation_reading__mpvic_d1, government).
narrative_ontology:constraint_beneficiary(takings_clause_boundary__physical_appropriation_reading__mpvic_d1, regulated_industries).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(takings_clause_boundary__physical_appropriation_reading__mpvic_d1, small_farmers).
narrative_ontology:constraint_vindicates(takings_clause_boundary__physical_appropriation_reading__mpvic_d1, physical_takings_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Regulates land use under police power without compensation unless there is a physical seizure or permanent occupation; bears administrative costs of regulation but gains policy flexibility and avoids compensation payouts.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__physical_appropriation_reading__mpvic_d1, government, agenda_setter,
    institutional, generational, arbitrage, national).

% Operate under regulatory frameworks that diminish economic value but avoid physical seizure; gain predictable rules and market stability without direct compensation for regulatory losses.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__physical_appropriation_reading__mpvic_d1, regulated_industries, beneficiary,
    organized, biographical, mobile, national).

% Bear regulatory losses that render farmland unusable without physical seizure; receive no compensation and cannot exit due to land immobility and livelihood dependence.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__physical_appropriation_reading__mpvic_d1, small_farmers, payer,
    powerless, biographical, identity_locked, local).

% Analyze whether regulatory takings require compensation under the Fifth Amendment; debate the scope of the Takings Clause and its application to non-physical regulatory actions.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__physical_appropriation_reading__mpvic_d1, constitutional_scholars, observer,
    analytical, generational, analytical, national).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Defines the boundary between non-compensable regulatory actions and compensable physical appropriations under the Takings Clause.
% TRANSFER_FUNCTION: Shifts the risk of regulatory-induced economic loss from the government to property owners when regulation falls short of physical seizure or permanent occupation.
% ABSENT_VOICES: Small farmers and other property owners suffering regulatory takings without physical seizure are excluded from compensation; their voices are absent in the doctrine that limits compensation to physical appropriations.
% DISAPPEARANCE_RATIONALE: If the physical appropriation rule vanished overnight, property owners would seek compensation for regulatory losses that destroy economic use, leading to increased litigation, expanded government liability, and a shift toward compensation for regulatory takings under Penn Central or categorical frameworks.
% FOUNDING_PROBLEM: Determining when government action affecting private property requires just compensation under the Fifth Amendment.
% FOUNDING_PROBLEM_CORROBORATION: Legal historians and scholars outside the judiciary attest that the founding problem of defining compensable government actions remains live, with ongoing debate in academia and litigation over regulatory takings.
narrative_ontology:disappearance_verdict(takings_clause_boundary__physical_appropriation_reading__mpvic_d1, world_rearranges).
narrative_ontology:founding_problem_status(takings_clause_boundary__physical_appropriation_reading__mpvic_d1, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(takings_clause_boundary__physical_appropriation_reading__mpvic_d1, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(takings_clause_boundary__physical_appropriation_reading__mpvic_d1, 'none', 1).
narrative_ontology:epsilon_provenance(takings_clause_boundary__physical_appropriation_reading__mpvic_d1, 0.35, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(takings_clause_boundary__physical_appropriation_reading__mpvic_d1_tests).

% OQ-194: diagnostic probe, NOT a gate. Failure here means the authored
% mountain claim diverges from the story's computed metrics (claim != actual
% is the DR core) -- contested/extractive territory, not a regression. Bars
% (E=<0.25, S=<0.05, AC>=0.85, R=<0.15) are hardcoded; recalibration -> OQ-48.
test(mountain_threshold_validation) :-
    config:param(extractiveness_metric_name, ExtMetricName),
    narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__mpvic_d1, ExtMetricName, E),
    domain_priors:suppression_score(takings_clause_boundary__physical_appropriation_reading__mpvic_d1, S),
    E =< 0.25,
    S =< 0.05.

test(nl_profile_validation) :-
    domain_priors:emerges_naturally(takings_clause_boundary__physical_appropriation_reading__mpvic_d1),
    narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__mpvic_d1, accessibility_collapse, AC),
    narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__mpvic_d1, resistance, R),
    AC >= 0.85,
    R =< 0.15.

:- end_tests(takings_clause_boundary__physical_appropriation_reading__mpvic_d1_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is moderate (0.35) because the constraint shifts regulatory risk to property owners but only for losses involving physical appropriation; suppression is low (0.25) as the rule emerges from constitutional interpretation rather than active coercion. Theater ratio is low (0.1) indicating minimal performative maintenance. Accessibility collapse is high (0.85) reflecting the near-complete collapse of alternatives to accepting regulatory losses as non-compensable once the doctrine is understood. Resistance is low (0.2) as the rule faces little active opposition from those who benefit or are unaffected.
 *
 * PERSPECTIVAL GAP:
 *   From the government's perspective, the constraint enables beneficial regulation without compensation liability; from small farmers' perspective, the same constraint imposes uncompensated losses that destroy economic use. The engine computes this divergence from the structural data — the claimed mountain type reflects the structural near-naturalness of the doctrine, while metrics reflect its moderate extractive operation in practice.
 *
 * DIRECTIONALITY LOGIC:
 *   Government is the structural beneficiary (collects regulatory power without compensation obligation for non-physical actions — d near beneficiary end). Regulated industries benefit indirectly through regulatory stability without bearing compensation costs. Small farmers are the primary targets (bear regulatory losses without compensation, identity_locked exit — d near target end). Constitutional scholars observe the structure without extracting or paying.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint shows no signs of mandatrophy: it maintains a clear, narrow scope (physical appropriation only) and has not expanded to cover regulatory takings. Its persistence is justified by doctrinal coherence and judicial precedent, not inertia or theatrical maintenance.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    regulatory_loss_compensation_boundary,
    'Should regulatory actions that destroy economic use but involve no physical seizure trigger compensation under the Takings Clause?',
    'Judicial evolution in regulatory takings doctrine, legislative action expanding compensation scope, or sustained property owner litigation demonstrating uncompensated losses.',
    'If resolved in favor of compensation for regulatory losses, the physical appropriation reading would be seen as too narrow, and the constraint would shift toward a regulatory or categorical takings framework.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(regulatory_loss_compensation_boundary, empirical, 'Whether the Takings Clause compensation trigger extends beyond physical appropriation to regulatory takings.').

omega_variable(
    doctrine_naturalness_vs_construction,
    'Is the physical appropriation rule a genuine natural-law limit on government power, or a constructed doctrine that benefits identifiable agents (government and regulated industries)?',
    'Historical analysis of Founding-era compensation practices, cross-jurisdictional comparison of property rights regimes, or empirical study of whether the rule emerges independently of interest group influence.',
    'If the rule is determined to be constructed rather than natural, the constraint would lose its mountain character and be reclassified as a structured extraction mechanism benefiting government and regulated industries at the expense of property owners suffering regulatory losses.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(doctrine_naturalness_vs_construction, conceptual, 'Whether the physical appropriation rule reflects a structural limit on government power or a beneficiary-driven construction.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(takings_clause_boundary__physical_appropriation_reading__mpvic_d1, 0, 50).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(taki_tr_t0, takings_clause_boundary__physical_appropriation_reading__mpvic_d1, theater_ratio, 0, 0.05).
narrative_ontology:measurement(taki_tr_t10, takings_clause_boundary__physical_appropriation_reading__mpvic_d1, theater_ratio, 10, 0.08).
narrative_ontology:measurement(taki_tr_t20, takings_clause_boundary__physical_appropriation_reading__mpvic_d1, theater_ratio, 20, 0.1).
narrative_ontology:measurement(taki_tr_t30, takings_clause_boundary__physical_appropriation_reading__mpvic_d1, theater_ratio, 30, 0.12).
narrative_ontology:measurement(taki_tr_t40, takings_clause_boundary__physical_appropriation_reading__mpvic_d1, theater_ratio, 40, 0.1).
narrative_ontology:measurement(taki_tr_t50, takings_clause_boundary__physical_appropriation_reading__mpvic_d1, theater_ratio, 50, 0.1).

% Extraction over time
narrative_ontology:measurement(taki_be_t0, takings_clause_boundary__physical_appropriation_reading__mpvic_d1, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(taki_be_t10, takings_clause_boundary__physical_appropriation_reading__mpvic_d1, base_extractiveness, 10, 0.32).
narrative_ontology:measurement(taki_be_t20, takings_clause_boundary__physical_appropriation_reading__mpvic_d1, base_extractiveness, 20, 0.35).
narrative_ontology:measurement(taki_be_t30, takings_clause_boundary__physical_appropriation_reading__mpvic_d1, base_extractiveness, 30, 0.36).
narrative_ontology:measurement(taki_be_t40, takings_clause_boundary__physical_appropriation_reading__mpvic_d1, base_extractiveness, 40, 0.35).
narrative_ontology:measurement(taki_be_t50, takings_clause_boundary__physical_appropriation_reading__mpvic_d1, base_extractiveness, 50, 0.35).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(takings_clause_boundary__physical_appropriation_reading__mpvic_d1, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

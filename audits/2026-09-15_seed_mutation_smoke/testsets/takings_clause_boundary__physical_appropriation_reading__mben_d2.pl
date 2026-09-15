% ============================================================================
% CONSTRAINT STORY: takings_clause_boundary__physical_appropriation_reading__mben_d2
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_takings_clause_boundary__physical_appropriation_reading__mben_d2, []).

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
 *   constraint_id: takings_clause_boundary__physical_appropriation_reading__mben_d2
 *   human_readable: Physical Appropriation Reading of the Takings Clause Boundary
 *   domain: constitutional_law
 *
 * SUMMARY:
 *   This constraint story represents the physical appropriation reading of
 *   the Takings Clause boundary: only direct physical seizures or permanent
 *   physical occupations of property trigger the compensation requirement.
 *   The kernel is the Takings Clause boundary itself, and this reading
 *   instantiates a narrow rule focused on physical appropriation. The
 *   principal beneficiary is the Vetterlein Custodial Trust, which collects
 *   compensation funds when the rule applies. Government retains broad
 *   regulatory power without compensation obligation, and property owners
 *   bear regulatory losses as background risk. The claim/metric gap is
 *   deliberate: the constraint is CLAIMED as a mountain (natural law-like
 *   clarity) while the authored metrics describe low but non-zero
 *   extractiveness and suppression; the engine measures that divergence; do
 *   not reconcile the claim to the metrics.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(takings_clause_boundary__physical_appropriation_reading__mben_d2, 0.15).
domain_priors:suppression_score(takings_clause_boundary__physical_appropriation_reading__mben_d2, 0.1).
domain_priors:theater_ratio(takings_clause_boundary__physical_appropriation_reading__mben_d2, 0.05).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__mben_d2, extractiveness, 0.15).
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__mben_d2, suppression_requirement, 0.1).
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__mben_d2, theater_ratio, 0.05).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__mben_d2, accessibility_collapse, 0.88).
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__mben_d2, resistance, 0.12).

% --- Constraint claim ---
narrative_ontology:constraint_claim(takings_clause_boundary__physical_appropriation_reading__mben_d2, mountain).
narrative_ontology:human_readable(takings_clause_boundary__physical_appropriation_reading__mben_d2, "Physical Appropriation Reading of the Takings Clause Boundary").
narrative_ontology:topic_domain(takings_clause_boundary__physical_appropriation_reading__mben_d2, "constitutional_law").

domain_priors:emerges_naturally(takings_clause_boundary__physical_appropriation_reading__mben_d2).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(takings_clause_boundary__physical_appropriation_reading__mben_d2, 'fc791ab5-324b-4a58-a56f-4370ec73bee2').
narrative_ontology:cs_kernel_codification('fc791ab5-324b-4a58-a56f-4370ec73bee2', formalized).
narrative_ontology:cs_authority_grounding('fc791ab5-324b-4a58-a56f-4370ec73bee2', lineage).
narrative_ontology:cs_reading_relation('fc791ab5-324b-4a58-a56f-4370ec73bee2', takings_clause_boundary__regulatory_takings_reading, coexists_with).
narrative_ontology:cs_reading_relation('fc791ab5-324b-4a58-a56f-4370ec73bee2', takings_clause_boundary__categorical_takings_reading, coexists_with).
narrative_ontology:cs_axiom('fc791ab5-324b-4a58-a56f-4370ec73bee2', foundational, compensation_tied_to_physical_appropriation).
narrative_ontology:cs_axiom_status(compensation_tied_to_physical_appropriation, holdable).
narrative_ontology:cs_axiom_grounding('fc791ab5-324b-4a58-a56f-4370ec73bee2', compensation_tied_to_physical_appropriation, deontological).
narrative_ontology:cs_reference_frame('fc791ab5-324b-4a58-a56f-4370ec73bee2', physical_appropriation_as_per_se_taking).
narrative_ontology:cs_drift_state('fc791ab5-324b-4a58-a56f-4370ec73bee2', contemporary_regulatory_takings_era, gap(authority_erosion, minor, false)).
narrative_ontology:cs_created_at('fc791ab5-324b-4a58-a56f-4370ec73bee2', '').
narrative_ontology:cs_kernel_id(takings_clause_boundary__physical_appropriation_reading__mben_d2, takings_clause_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(takings_clause_boundary__physical_appropriation_reading__mben_d2, vetterlein_custodial_trust).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(takings_clause_boundary__physical_appropriation_reading__mben_d2, property_owners).
narrative_ontology:constraint_vindicates(takings_clause_boundary__physical_appropriation_reading__mben_d2, clear_line_rule_for_compensation).
narrative_ontology:constraint_vindicates(takings_clause_boundary__physical_appropriation_reading__mben_d2, physical_occupation_as_per_se_taking).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Collects compensation funds from government when physical appropriation occurs; bears no costs from the constraint itself and can invest or distribute the funds as designated by trust terms.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__physical_appropriation_reading__mben_d2, vetterlein_custodial_trust, beneficiary,
    organized, generational, mobile, national).

% Sets and enforces the boundary for when compensation is required; retains broad power to regulate property without compensation unless there is a direct physical seizure or permanent physical occupation.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__physical_appropriation_reading__mben_d2, government, agenda_setter,
    institutional, generational, arbitrage, national).

% Bear losses from non-compensated regulations as background risk; receive compensation only when government physically seizes or permanently occupies their property.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__physical_appropriation_reading__mben_d2, property_owners, payer,
    moderate, biographical, constrained, national).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a clear, administrable rule for when government must compensate property owners, reducing litigation and uncertainty in land-use regulation.
% TRANSFER_FUNCTION: Moves compensation funds from government to property owners when there is a direct physical seizure or permanent physical occupation of property.
% ABSENT_VOICES: Property owners who suffer significant economic loss from regulation but no physical occupation would object if present; they are excluded from compensation under this reading.
% DISAPPEARANCE_RATIONALE: If the compensation requirement vanished overnight, government could seize or occupy property without payment, leading to widespread physical appropriation without recourse for owners; the rule's absence would rearrange property relations by removing a key constraint on governmental power.
% FOUNDING_PROBLEM: Uncertainty and conflict over when government actions constitute a 'taking' requiring just compensation under the Fifth Amendment.
% FOUNDING_PROBLEM_CORROBORATION: Legal scholars and courts outside the Vetterlein Custodial Trust attest that the founding problem of takings uncertainty remains live; the Trust itself acknowledges ongoing disputes over the boundary.
narrative_ontology:disappearance_verdict(takings_clause_boundary__physical_appropriation_reading__mben_d2, world_rearranges).
narrative_ontology:founding_problem_status(takings_clause_boundary__physical_appropriation_reading__mben_d2, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(takings_clause_boundary__physical_appropriation_reading__mben_d2, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(takings_clause_boundary__physical_appropriation_reading__mben_d2, 'none', 1).
narrative_ontology:epsilon_provenance(takings_clause_boundary__physical_appropriation_reading__mben_d2, 0.15, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(takings_clause_boundary__physical_appropriation_reading__mben_d2_tests).

% OQ-194: diagnostic probe, NOT a gate. Failure here means the authored
% mountain claim diverges from the story's computed metrics (claim != actual
% is the DR core) -- contested/extractive territory, not a regression. Bars
% (E=<0.25, S=<0.05, AC>=0.85, R=<0.15) are hardcoded; recalibration -> OQ-48.
test(mountain_threshold_validation) :-
    config:param(extractiveness_metric_name, ExtMetricName),
    narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__mben_d2, ExtMetricName, E),
    domain_priors:suppression_score(takings_clause_boundary__physical_appropriation_reading__mben_d2, S),
    E =< 0.25,
    S =< 0.05.

test(nl_profile_validation) :-
    domain_priors:emerges_naturally(takings_clause_boundary__physical_appropriation_reading__mben_d2),
    narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__mben_d2, accessibility_collapse, AC),
    narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__mben_d2, resistance, R),
    AC >= 0.85,
    R =< 0.15.

:- end_tests(takings_clause_boundary__physical_appropriation_reading__mben_d2_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is low (0.15) because compensation is required only in narrow circumstances of physical appropriation, limiting wealth transfer. Suppression is low (0.10) because the constraint does not actively prevent regulatory alternatives; it simply sets a bright line for compensation. Accessibility collapse is high (0.88) because the rule is understood as a fixed constitutional boundary that collapses alternative interpretations. Resistance is low (0.12) because the rule faces little active opposition as a clear administrative standard. Theater ratio is very low (0.05) because there is minimal performative activity; the rule functions as intended with little theatrical compliance.
 *
 * PERSPECTIVAL GAP:
 *   From government's perspective, the constraint is a coordination device that clarifies when compensation is due, reducing litigation. From property owners' perspective, the same constraint allows non-compensated regulatory losses as background risk, with compensation only in narrow cases. The engine computes this divergence from the structural data.
 *
 * DIRECTIONALITY LOGIC:
 *   Government is the structural beneficiary in its regulatory role (sets rules, avoids compensation in most cases — d near beneficiary end). Property owners are the targets when physical appropriation occurs (bear the loss until compensated — d near target end). The Vetterlein Custodial Trust is a pure beneficiary (collects funds without bearing costs — d near beneficiary end). Exit options for property owners are constrained because they cannot avoid regulatory losses except through political action; government has arbitrage exit via its power to set the rule.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint shows no signs of mandatrophy; it remains a clear, administrable rule with low theater ratio and low extractiveness. There is no evidence that the primary function has atrophied or that the constraint persists mainly through theatrical maintenance.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    natural_law_vs_constructed_boundary,
    'Is the physical appropriation boundary a genuine natural law of property relations, or a constructed rule that benefits identifiable agents like the Vetterlein Custodial Trust?',
    'Historical analysis of takings jurisprudence pre-dating the Trust''s influence, or cross-jurisdictional comparison of compensation rules without similar beneficiary structures.',
    'If constructed, the constraint''s mountain claim is weakened and FSM may reclassify it as tangled_rope due to beneficiary presence; if natural law, the constraint maintains mountain status despite beneficiary declarations.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(natural_law_vs_constructed_boundary, empirical, 'Whether the takings clause boundary is a natural law or a constructed constraint with beneficiaries.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(takings_clause_boundary__physical_appropriation_reading__mben_d2, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(taki_tr_t0, takings_clause_boundary__physical_appropriation_reading__mben_d2, theater_ratio, 0, 0.03).
narrative_ontology:measurement(taki_tr_t10, takings_clause_boundary__physical_appropriation_reading__mben_d2, theater_ratio, 10, 0.04).
narrative_ontology:measurement(taki_tr_t20, takings_clause_boundary__physical_appropriation_reading__mben_d2, theater_ratio, 20, 0.05).
narrative_ontology:measurement(taki_tr_t30, takings_clause_boundary__physical_appropriation_reading__mben_d2, theater_ratio, 30, 0.05).

% Extraction over time
narrative_ontology:measurement(taki_be_t0, takings_clause_boundary__physical_appropriation_reading__mben_d2, base_extractiveness, 0, 0.12).
narrative_ontology:measurement(taki_be_t10, takings_clause_boundary__physical_appropriation_reading__mben_d2, base_extractiveness, 10, 0.13).
narrative_ontology:measurement(taki_be_t20, takings_clause_boundary__physical_appropriation_reading__mben_d2, base_extractiveness, 20, 0.14).
narrative_ontology:measurement(taki_be_t30, takings_clause_boundary__physical_appropriation_reading__mben_d2, base_extractiveness, 30, 0.15).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(takings_clause_boundary__physical_appropriation_reading__mben_d2, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

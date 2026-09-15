% ============================================================================
% CONSTRAINT STORY: takings_clause_boundary__physical_appropriation_reading__mben_d3
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_takings_clause_boundary__physical_appropriation_reading__mben_d3, []).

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
    narrative_ontology:cs_created_at/2,
    narrative_ontology:epsilon_provenance/5,
    narrative_ontology:human_readable/2,
    narrative_ontology:topic_domain/2.

/* ==========================================================================
   1. NARRATIVE CONTEXT
   ========================================================================== */

/**
 * CONSTRAINT IDENTIFICATION
 *   constraint_id: takings_clause_boundary__physical_appropriation_reading__mben_d3
 *   human_readable: Takings Clause Physical Appropriation Reading
 *   domain: constitutional_law/property_rights
 *
 * SUMMARY:
 *   This constraint story represents the physical appropriation reading of
 *   the Takings Clause, which holds that only direct physical seizures or
 *   permanent physical occupations of private property trigger the
 *   compensation requirement. Under this reading, regulatory actions that
 *   diminish property value do not constitute takings requiring compensation,
 *   leaving property owners to bear such losses as background risk. The
 *   principal beneficiary is the Vetterlein Custodial Trust, which collects
 *   surplus from compensated appropriations without bearing costs. Property
 *   owners pay only when physically dispossessed, while government retains
 *   broad regulatory power without compensation obligation. The narrow victim
 *   set distinguishes this reading from sibling interpretations.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(takings_clause_boundary__physical_appropriation_reading__mben_d3, 0.25).
domain_priors:suppression_score(takings_clause_boundary__physical_appropriation_reading__mben_d3, 0.1).
domain_priors:theater_ratio(takings_clause_boundary__physical_appropriation_reading__mben_d3, 0.05).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__mben_d3, extractiveness, 0.25).
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__mben_d3, suppression_requirement, 0.1).
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__mben_d3, theater_ratio, 0.05).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__mben_d3, accessibility_collapse, 0.2).
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__mben_d3, resistance, 0.3).

% --- Constraint claim ---
narrative_ontology:constraint_claim(takings_clause_boundary__physical_appropriation_reading__mben_d3, mountain).
narrative_ontology:human_readable(takings_clause_boundary__physical_appropriation_reading__mben_d3, "Takings Clause Physical Appropriation Reading").
narrative_ontology:topic_domain(takings_clause_boundary__physical_appropriation_reading__mben_d3, "constitutional_law/property_rights").

domain_priors:emerges_naturally(takings_clause_boundary__physical_appropriation_reading__mben_d3).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(takings_clause_boundary__physical_appropriation_reading__mben_d3, '6c4ec86e-089a-4230-932d-fb5f7516f62e').
narrative_ontology:cs_kernel_codification('6c4ec86e-089a-4230-932d-fb5f7516f62e', formalized).
narrative_ontology:cs_authority_grounding('6c4ec86e-089a-4230-932d-fb5f7516f62e', lineage).
narrative_ontology:cs_reading_relation('6c4ec86e-089a-4230-932d-fb5f7516f62e', takings_clause_boundary__regulatory_takings_reading, coexists_with).
narrative_ontology:cs_reading_relation('6c4ec86e-089a-4230-932d-fb5f7516f62e', takings_clause_boundary__categorical_takings_reading, coexists_with).
narrative_ontology:cs_axiom('6c4ec86e-089a-4230-932d-fb5f7516f62e', foundational, physical_appropriation_required_for_taking).
narrative_ontology:cs_axiom_status(physical_appropriation_required_for_taking, holdable).
narrative_ontology:cs_axiom_grounding('6c4ec86e-089a-4230-932d-fb5f7516f62e', physical_appropriation_required_for_taking, deontological).
narrative_ontology:cs_axiom('6c4ec86e-089a-4230-932d-fb5f7516f62e', foundational, regulatory_value_loss_non_compensable).
narrative_ontology:cs_axiom_status(regulatory_value_loss_non_compensable, holdable).
narrative_ontology:cs_axiom_grounding('6c4ec86e-089a-4230-932d-fb5f7516f62e', regulatory_value_loss_non_compensable, deontological).
narrative_ontology:cs_created_at('6c4ec86e-089a-4230-932d-fb5f7516f62e', '').
narrative_ontology:cs_kernel_id(takings_clause_boundary__physical_appropriation_reading__mben_d3, takings_clause_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(takings_clause_boundary__physical_appropriation_reading__mben_d3, vetterlein_custodial_trust).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(takings_clause_boundary__physical_appropriation_reading__mben_d3, property_owners).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Collects surplus from physical appropriations under the Takings Clause as interpreted by the physical appropriation reading. Bears no direct costs from the constraint and can exit easily through divestment or reinvestment.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__physical_appropriation_reading__mben_d3, vetterlein_custodial_trust, beneficiary,
    organized, generational, mobile, national).

% Bear compensation obligations only when government physically seizes or permanently occupies their property. Regulatory reductions in value are borne as background risk without compensation. Can exit via sale or relocation, though transaction costs may apply.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__physical_appropriation_reading__mben_d3, property_owners, payer,
    organized, generational, mobile, national).

% Sets and enforces the boundary of what constitutes a taking requiring compensation. Retains broad regulatory power without compensation obligation under this reading. Cannot easily exit its sovereign role but can adjust policy within the constraint's boundaries.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__physical_appropriation_reading__mben_d3, government, agenda_setter,
    institutional, civilizational, trapped, national).

% Interprets the Takings Clause and applies the physical appropriation reading to determine when compensation is required. Does not benefit or bear costs directly from the constraint's operation.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__physical_appropriation_reading__mben_d3, judiciary, observer,
    institutional, generational, analytical, national).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Prevents ad hoc physical seizures of private property by requiring compensation, thus providing predictability for investment and land use.
% TRANSFER_FUNCTION: Moves compensation from government to property owners when direct physical seizures or permanent physical occupations occur; no transfer for regulatory actions that diminish value.
% ABSENT_VOICES: Regulatory takings advocates and property owners suffering significant non-physical value loss would object if present; they are excluded from the conversation by the narrow scope of this reading.
% DISAPPEARANCE_RATIONALE: If the physical appropriation reading vanished overnight, government could physically seize or occupy property without compensation, leading to ad hoc expropriations and reduced investment security until a new equilibrium emerged.
% FOUNDING_PROBLEM: Ad hoc physical seizures of private property without compensation undermining security of title and investment incentives.
% FOUNDING_PROBLEM_CORROBORATION: Historical legal scholars and originalist commentators outside the benefiting set attest that the founding problem of preventing uncompensated physical seizures remains live.
narrative_ontology:disappearance_verdict(takings_clause_boundary__physical_appropriation_reading__mben_d3, world_rearranges).
narrative_ontology:founding_problem_status(takings_clause_boundary__physical_appropriation_reading__mben_d3, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(takings_clause_boundary__physical_appropriation_reading__mben_d3, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(takings_clause_boundary__physical_appropriation_reading__mben_d3, 'none', 1).
narrative_ontology:epsilon_provenance(takings_clause_boundary__physical_appropriation_reading__mben_d3, 0.25, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(takings_clause_boundary__physical_appropriation_reading__mben_d3_tests).

% OQ-194: diagnostic probe, NOT a gate. Failure here means the authored
% mountain claim diverges from the story's computed metrics (claim != actual
% is the DR core) -- contested/extractive territory, not a regression. Bars
% (E=<0.25, S=<0.05, AC>=0.85, R=<0.15) are hardcoded; recalibration -> OQ-48.
test(mountain_threshold_validation) :-
    config:param(extractiveness_metric_name, ExtMetricName),
    narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__mben_d3, ExtMetricName, E),
    domain_priors:suppression_score(takings_clause_boundary__physical_appropriation_reading__mben_d3, S),
    E =< 0.25,
    S =< 0.05.

test(nl_profile_validation) :-
    domain_priors:emerges_naturally(takings_clause_boundary__physical_appropriation_reading__mben_d3),
    narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__mben_d3, accessibility_collapse, AC),
    narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__mben_d3, resistance, R),
    AC >= 0.85,
    R =< 0.15.

:- end_tests(takings_clause_boundary__physical_appropriation_reading__mben_d3_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is low (0.25) because compensation is required only for direct physical appropriations, which are relatively rare compared to the vast scope of regulatory actions. Suppression is minimal (0.10) as the constraint does not coercively prevent exit or alternatives; property owners can sell or relocate, and government can regulate freely. Theater ratio is negligible (0.05) because the constraint's function is narrowly and directly tied to compensation for physical seizures, with little performative activity. Accessibility collapse (0.20) reflects that alternatives to compensation (e.g., uncompensated takings) are not fully eliminated due to the narrow scope, and resistance (0.30) is moderate as affected property owners may resist physical seizures but regulatory losses face little organized opposition.
 *
 * PERSPECTIVAL GAP:
 *   From the beneficiary's perspective (Vetterlein Trust), the constraint provides a steady surplus with minimal cost. From the payer's perspective (property owners subjected to physical appropriation), it imposes a sudden, compensated loss but allows regulatory losses to be borne as risk. From government's perspective, it enables compensation for physical seizures while preserving unlimited regulatory power. These structural differences create divergent experiences of the same constraint.
 *
 * DIRECTIONALITY LOGIC:
 *   The Vetterlein Custodial Trust is a structural beneficiary (collects surplus, bears no costs, easy exit — d near beneficiary end). Property owners are targets only when physically dispossessed (bear costs, constrained exit in that scenario — d shifts toward target end during appropriation events but returns to symmetric otherwise). Government is the agenda-setter (sets/enforces the rule, trapped in sovereign role — d near beneficiary end for its regulatory power but elevated for enforcement duties). Judiciary is an analytical observer (interprets but does not collect or pay).
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint shows no signs of mandatrophy; it remains actively invoked in jurisprudence to resolve disputes over physical seizures, and its narrow scope has not led to pervasive disregard or theatrical compliance. The beneficiary structure (Vetterlein Trust collecting surplus) does not indicate decay, as the trust's role is limited to distributing compensation and does not extend to enforcing or administering the constraint itself.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    narrow_vs_broad_victim_set,
    'Is the Takings Clause properly limited to direct physical appropriations, or should it extend to regulatory actions that destroy economic value?',
    'Supreme Court doctrine evolution or constitutional amendment clarifying the scope of ''taking''.',
    'If the victim set broadens, extractiveness increases significantly as more regulatory actions trigger compensation; if narrow, extractiveness remains low and property owners bear regulatory losses as background risk.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(narrow_vs_broad_victim_set, empirical, 'Whether the Takings Clause''s victim set is limited to physical appropriations or includes regulatory takings.').

omega_variable(
    beneficiary_structure_legitimacy,
    'Does the Vetterlein Custodial Trust''s role as beneficiary reflect a legitimate coordination function or an unjust enrichment from the constraint?',
    'Audit of trust expenditures showing whether surplus funds are used for administrative costs related to appropriations or diverted to unrelated purposes.',
    'If legitimate, the beneficiary role supports the constraint''s coordination function; if unjust enrichment, it reveals an extractive dimension masked as coordination.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(beneficiary_structure_legitimacy, conceptual, 'Whether the beneficiary''s surplus collection aligns with the constraint''s stated purpose or represents rent-seeking.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(takings_clause_boundary__physical_appropriation_reading__mben_d3, 0, 50).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(taki_tr_t0, takings_clause_boundary__physical_appropriation_reading__mben_d3, theater_ratio, 0, 0.03).
narrative_ontology:measurement(taki_tr_t10, takings_clause_boundary__physical_appropriation_reading__mben_d3, theater_ratio, 10, 0.04).
narrative_ontology:measurement(taki_tr_t20, takings_clause_boundary__physical_appropriation_reading__mben_d3, theater_ratio, 20, 0.04).
narrative_ontology:measurement(taki_tr_t30, takings_clause_boundary__physical_appropriation_reading__mben_d3, theater_ratio, 30, 0.05).
narrative_ontology:measurement(taki_tr_t40, takings_clause_boundary__physical_appropriation_reading__mben_d3, theater_ratio, 40, 0.05).
narrative_ontology:measurement(taki_tr_t50, takings_clause_boundary__physical_appropriation_reading__mben_d3, theater_ratio, 50, 0.05).

% Extraction over time
narrative_ontology:measurement(taki_be_t0, takings_clause_boundary__physical_appropriation_reading__mben_d3, base_extractiveness, 0, 0.22).
narrative_ontology:measurement(taki_be_t10, takings_clause_boundary__physical_appropriation_reading__mben_d3, base_extractiveness, 10, 0.23).
narrative_ontology:measurement(taki_be_t20, takings_clause_boundary__physical_appropriation_reading__mben_d3, base_extractiveness, 20, 0.24).
narrative_ontology:measurement(taki_be_t30, takings_clause_boundary__physical_appropriation_reading__mben_d3, base_extractiveness, 30, 0.24).
narrative_ontology:measurement(taki_be_t40, takings_clause_boundary__physical_appropriation_reading__mben_d3, base_extractiveness, 40, 0.25).
narrative_ontology:measurement(taki_be_t50, takings_clause_boundary__physical_appropriation_reading__mben_d3, base_extractiveness, 50, 0.25).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(takings_clause_boundary__physical_appropriation_reading__mben_d3, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

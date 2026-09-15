% ============================================================================
% CONSTRAINT STORY: takings_clause_boundary__physical_appropriation_reading__mvic_d3
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-15
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_takings_clause_boundary__physical_appropriation_reading__mvic_d3, []).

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
 *   constraint_id: takings_clause_boundary__physical_appropriation_reading__mvic_d3
 *   human_readable: Physical Appropriation Reading of the Takings Clause
 *   domain: legal/constitutional
 *
 * SUMMARY:
 *   This constraint story represents the physical appropriation reading of
 *   the Takings Clause, which holds that only direct physical seizures or
 *   permanent physical occupations of property trigger the compensation
 *   requirement. Under this reading, the government retains broad regulatory
 *   power without compensation obligation, and property owners bear
 *   regulatory losses as background risk. The Ossary Ferrymen's Guild is
 *   documented as the cost-bearer, suffering uncompensated physical
 *   dispossession with no benefits and no exit options due to identity_locked
 *   status.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(takings_clause_boundary__physical_appropriation_reading__mvic_d3, 0.25).
domain_priors:suppression_score(takings_clause_boundary__physical_appropriation_reading__mvic_d3, 0.15).
domain_priors:theater_ratio(takings_clause_boundary__physical_appropriation_reading__mvic_d3, 0.1).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__mvic_d3, extractiveness, 0.25).
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__mvic_d3, suppression_requirement, 0.15).
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__mvic_d3, theater_ratio, 0.1).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__mvic_d3, accessibility_collapse, 0.2).
narrative_ontology:constraint_metric(takings_clause_boundary__physical_appropriation_reading__mvic_d3, resistance, 0.1).

% --- Constraint claim ---
narrative_ontology:constraint_claim(takings_clause_boundary__physical_appropriation_reading__mvic_d3, rope).
narrative_ontology:human_readable(takings_clause_boundary__physical_appropriation_reading__mvic_d3, "Physical Appropriation Reading of the Takings Clause").
narrative_ontology:topic_domain(takings_clause_boundary__physical_appropriation_reading__mvic_d3, "legal/constitutional").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(takings_clause_boundary__physical_appropriation_reading__mvic_d3, '1bac7445-4388-4e43-b8c3-ac9ad84d52b3').
narrative_ontology:cs_kernel_codification('1bac7445-4388-4e43-b8c3-ac9ad84d52b3', formalized).
narrative_ontology:cs_authority_grounding('1bac7445-4388-4e43-b8c3-ac9ad84d52b3', lineage).
narrative_ontology:cs_interpretation_layer_present('1bac7445-4388-4e43-b8c3-ac9ad84d52b3').
narrative_ontology:cs_reading_relation('1bac7445-4388-4e43-b8c3-ac9ad84d52b3', takings_clause_boundary__regulatory_takings_reading, coexists_with).
narrative_ontology:cs_reading_relation('1bac7445-4388-4e43-b8c3-ac9ad84d52b3', takings_clause_boundary__categorical_takings_reading, coexists_with).
narrative_ontology:cs_axiom('1bac7445-4388-4e43-b8c3-ac9ad84d52b3', foundational, physical_appropriation_required_for_compensation).
narrative_ontology:cs_axiom_status(physical_appropriation_required_for_compensation, holdable).
narrative_ontology:cs_axiom_grounding('1bac7445-4388-4e43-b8c3-ac9ad84d52b3', physical_appropriation_required_for_compensation, deontological).
narrative_ontology:cs_created_at('1bac7445-4388-4e43-b8c3-ac9ad84d52b3', '').
narrative_ontology:cs_kernel_id(takings_clause_boundary__physical_appropriation_reading__mvic_d3, takings_clause_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(takings_clause_boundary__physical_appropriation_reading__mvic_d3, government).
narrative_ontology:constraint_victim(takings_clause_boundary__physical_appropriation_reading__mvic_d3, ossary_ferrymen_guild).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Sets and enforces the boundary of the Takings Clause, determining when compensation is required for property interference. Retains broad regulatory power without compensation obligation under this reading, except in cases of direct physical seizure or permanent physical occupation.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__physical_appropriation_reading__mvic_d3, government, agenda_setter,
    institutional, generational, mobile, national).

% Bears the costs of the Takings Clause boundary through uncompensated physical dispossession; receives no benefits from the arrangement and cannot exit the burden due to identity_locked status as ferrymen dependent on specific river access.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__physical_appropriation_reading__mvic_d3, ossary_ferrymen_guild, payer,
    powerless, biographical, trapped, local).

% Experience regulatory losses as background risk under this reading; would object to the narrow scope of compensation but are not part of the victim set and thus lack standing to invoke the Takings Clause for non-physical regulations.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__physical_appropriation_reading__mvic_d3, property_owners_general, excluded,
    moderate, biographical, constrained, national).

% Analyze the Takings Clause boundary and its implications for property rights and regulatory power; observe the structural asymmetry between the physical appropriation reading and alternative readings.
narrative_ontology:constraint_stakeholder(takings_clause_boundary__physical_appropriation_reading__mvic_d3, constitutional_scholars, observer,
    analytical, generational, analytical, national).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a clear, administrable rule for determining when government must compensate for property interference, reducing litigation and uncertainty in eminent domain and regulatory actions.
% TRANSFER_FUNCTION: Moves the burden of uncompensated property loss from the government to specific property owners who suffer direct physical seizures or permanent physical occupations, while leaving regulatory losses uncompensated.
% ABSENT_VOICES: Property owners suffering regulatory losses that diminish economic value but do not involve physical appropriation would object if present; they are excluded from the victim set and lack standing under this reading.
% DISAPPEARANCE_RATIONALE: If the physical appropriation boundary vanished overnight, property owners would gain standing to claim compensation for a broader range of regulatory actions, potentially increasing litigation and shifting the cost of regulatory interference from property owners to the government.
% FOUNDING_PROBLEM: Early republic needed a workable rule to limit uncompensated government takings of property while allowing necessary public projects and regulations.
% FOUNDING_PROBLEM_CORROBORATION: Historical records from the founding era and early Supreme Court attest that the problem of defining compensable takings was live and unresolved; modern property rights scholars outside the benefiting parties confirm the problem persists in regulatory contexts.
narrative_ontology:disappearance_verdict(takings_clause_boundary__physical_appropriation_reading__mvic_d3, world_rearranges).
narrative_ontology:founding_problem_status(takings_clause_boundary__physical_appropriation_reading__mvic_d3, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(takings_clause_boundary__physical_appropriation_reading__mvic_d3, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(takings_clause_boundary__physical_appropriation_reading__mvic_d3, 'none', 1).
narrative_ontology:epsilon_provenance(takings_clause_boundary__physical_appropriation_reading__mvic_d3, 0.25, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(takings_clause_boundary__physical_appropriation_reading__mvic_d3_tests).
:- end_tests(takings_clause_boundary__physical_appropriation_reading__mvic_d3_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is low (0.25) because compensation is required only in narrow circumstances of physical appropriation, limiting the scope of uncompensated takings. Suppression is low (0.15) because the constraint does not actively suppress exits or alternatives; it merely defines a narrow boundary for compensation. Theater ratio is low (0.10) as the rule is largely administrable and not heavily performative. Accessibility collapse is moderate (0.20) because alternatives to compensation exist for most regulatory actions, though physical appropriation victims have no practical exit. Resistance is low (0.10) as the constraint faces little active opposition due to its narrow scope and clear administrability.
 *
 * PERSPECTIVAL GAP:
 *   From the government's perspective, the arrangement is a clear, administrable rule that enables public projects while protecting against outright theft. From the Ossary Ferrymen's Guild's perspective, the same rule operates as an uncompensated taking with no recourse. Property owners experience regulatory losses as background risk and lack standing to challenge them under this reading.
 *
 * DIRECTIONALITY LOGIC:
 *   The government is the structural beneficiary (sets the rule, retains regulatory power without compensation obligation — d near beneficiary end). The Ossary Ferrymen's Guild is the structural victim (bears costs of physical dispossession, identity_locked exit — d near target end). General property owners are excluded from the victim set and experience regulatory losses as background risk, sitting near symmetric. Constitutional scholars observe the structure analytically.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate of the Takings Clause — to prevent uncompensated takings — has not outlived its function; it remains live and relevant in defining the boundary between compensable and non-compensable property interference. The physical appropriation reading does not suffer from mandatrophy as it continues to serve its coordination function of reducing litigation uncertainty.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    narrow_vs_broad_victim_set,
    'Is the victim set of the Takings Clause properly limited to only physical appropriation victims, or should it extend to regulatory takings that diminish economic value?',
    'Empirical analysis of litigation trends and economic impact studies comparing outcomes under narrow vs. broad readings of the Takings Clause.',
    'If the victim set should be broader, the physical appropriation reading would be seen as under-protective of property rights, potentially supporting a shift toward regulatory or categorical readings. If narrow, it validates the focus on physical appropriation as the correct boundary.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(narrow_vs_broad_victim_set, empirical, 'Whether the Takings Clause victim set should be limited to physical appropriation or extended to regulatory takings.').

omega_variable(
    identity_locked_vs_trapped_exit,
    'Is the Ossary Ferrymen''s Guild''s exit status accurately characterized as identity_locked, or is it merely trapped with potential for exit through occupational change?',
    'Historical and sociological study of the Ossary Ferrymen''s Guild, including member interviews and analysis of occupational mobility and identity formation.',
    'If the exit is merely trapped rather than identity_locked, the directionality for the ferrymen would be less extreme, potentially reducing the effective extraction they experience. If identity_locked, the structural asymmetry is correctly captured.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(identity_locked_vs_trapped_exit, conceptual, 'Whether the Ossary Ferrymen''s Guild''s exit is identity_locked or merely trapped.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(takings_clause_boundary__physical_appropriation_reading__mvic_d3, 0, 50).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(taki_tr_t0, takings_clause_boundary__physical_appropriation_reading__mvic_d3, theater_ratio, 0, 0.08).
narrative_ontology:measurement(taki_tr_t10, takings_clause_boundary__physical_appropriation_reading__mvic_d3, theater_ratio, 10, 0.09).
narrative_ontology:measurement(taki_tr_t20, takings_clause_boundary__physical_appropriation_reading__mvic_d3, theater_ratio, 20, 0.09).
narrative_ontology:measurement(taki_tr_t30, takings_clause_boundary__physical_appropriation_reading__mvic_d3, theater_ratio, 30, 0.1).
narrative_ontology:measurement(taki_tr_t40, takings_clause_boundary__physical_appropriation_reading__mvic_d3, theater_ratio, 40, 0.1).
narrative_ontology:measurement(taki_tr_t50, takings_clause_boundary__physical_appropriation_reading__mvic_d3, theater_ratio, 50, 0.1).

% Extraction over time
narrative_ontology:measurement(taki_be_t0, takings_clause_boundary__physical_appropriation_reading__mvic_d3, base_extractiveness, 0, 0.2).
narrative_ontology:measurement(taki_be_t10, takings_clause_boundary__physical_appropriation_reading__mvic_d3, base_extractiveness, 10, 0.22).
narrative_ontology:measurement(taki_be_t20, takings_clause_boundary__physical_appropriation_reading__mvic_d3, base_extractiveness, 20, 0.23).
narrative_ontology:measurement(taki_be_t30, takings_clause_boundary__physical_appropriation_reading__mvic_d3, base_extractiveness, 30, 0.24).
narrative_ontology:measurement(taki_be_t40, takings_clause_boundary__physical_appropriation_reading__mvic_d3, base_extractiveness, 40, 0.24).
narrative_ontology:measurement(taki_be_t50, takings_clause_boundary__physical_appropriation_reading__mvic_d3, base_extractiveness, 50, 0.25).

% Suppression requirement over time
narrative_ontology:measurement(taki_su_t0, takings_clause_boundary__physical_appropriation_reading__mvic_d3, suppression_requirement, 0, 0.12).
narrative_ontology:measurement(taki_su_t10, takings_clause_boundary__physical_appropriation_reading__mvic_d3, suppression_requirement, 10, 0.13).
narrative_ontology:measurement(taki_su_t20, takings_clause_boundary__physical_appropriation_reading__mvic_d3, suppression_requirement, 20, 0.14).
narrative_ontology:measurement(taki_su_t30, takings_clause_boundary__physical_appropriation_reading__mvic_d3, suppression_requirement, 30, 0.14).
narrative_ontology:measurement(taki_su_t40, takings_clause_boundary__physical_appropriation_reading__mvic_d3, suppression_requirement, 40, 0.15).
narrative_ontology:measurement(taki_su_t50, takings_clause_boundary__physical_appropriation_reading__mvic_d3, suppression_requirement, 50, 0.15).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

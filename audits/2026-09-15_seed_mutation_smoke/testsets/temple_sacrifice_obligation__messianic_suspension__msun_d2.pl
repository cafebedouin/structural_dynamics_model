% ============================================================================
% CONSTRAINT STORY: temple_sacrifice_obligation__messianic_suspension__msun_d2
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_temple_sacrifice_obligation__messianic_suspension__msun_d2, []).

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
 *   constraint_id: temple_sacrifice_obligation__messianic_suspension__msun_d2
 *   human_readable: Temple Sacrifice Obligation Suspended Pending Messianic Restoration
 *   domain: religious/halakhic
 *
 * SUMMARY:
 *   The obligation to perform Temple sacrifices is currently suspended
 *   pending messianic restoration, not fulfilled nor violated. This reading
 *   holds that the suspension is a legitimate deferral of adjudication to a
 *   future eschatological event, under which study of sacrificial laws
 *   functions as knowledge-in-waiting rather than as compliance or
 *   preparation. The authority structure does not currently extract material
 *   benefits but maintains institutional continuity. The sunset clause
 *   reflects an internal renewal mechanism set for 2031.
 *
 * KEY AGENTS:
 *   - halakhic_authority_structure: Institutional agenda-setter with arbitrage exit — sets and maintains the suspension framework
 *   - observant_jewry: Organized beneficiary with mobile exit — currently bears no obligation, engages in study as preservation
 *   - academic_religious_studies: Analytical observer — studies the phenomenon externally
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(temple_sacrifice_obligation__messianic_suspension__msun_d2, 0.05).
domain_priors:suppression_score(temple_sacrifice_obligation__messianic_suspension__msun_d2, 0.1).
domain_priors:theater_ratio(temple_sacrifice_obligation__messianic_suspension__msun_d2, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__msun_d2, extractiveness, 0.05).
narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__msun_d2, suppression_requirement, 0.1).
narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__msun_d2, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__msun_d2, accessibility_collapse, 0.4).
narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__msun_d2, resistance, 0.15).

% --- Constraint claim ---
narrative_ontology:constraint_claim(temple_sacrifice_obligation__messianic_suspension__msun_d2, rope).
narrative_ontology:human_readable(temple_sacrifice_obligation__messianic_suspension__msun_d2, "Temple Sacrifice Obligation Suspended Pending Messianic Restoration").
narrative_ontology:topic_domain(temple_sacrifice_obligation__messianic_suspension__msun_d2, "religious/halakhic").

narrative_ontology:has_sunset_clause(temple_sacrifice_obligation__messianic_suspension__msun_d2).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(temple_sacrifice_obligation__messianic_suspension__msun_d2, 'b6bb72e4-6ea2-48ad-be09-f9adfac53e4b').
narrative_ontology:cs_kernel_codification('b6bb72e4-6ea2-48ad-be09-f9adfac53e4b', fixed_text).
narrative_ontology:cs_authority_grounding('b6bb72e4-6ea2-48ad-be09-f9adfac53e4b', lineage).
narrative_ontology:cs_interpretation_layer_present('b6bb72e4-6ea2-48ad-be09-f9adfac53e4b').
narrative_ontology:cs_reading_relation('b6bb72e4-6ea2-48ad-be09-f9adfac53e4b', temple_sacrifice_obligation__study_as_occupation, influences).
narrative_ontology:cs_reading_relation('b6bb72e4-6ea2-48ad-be09-f9adfac53e4b', temple_sacrifice_obligation__study_as_archiving, coexists_with).
narrative_ontology:cs_axiom('b6bb72e4-6ea2-48ad-be09-f9adfac53e4b', foundational, obligation_suspended_pending_restoration).
narrative_ontology:cs_axiom_status(obligation_suspended_pending_restoration, holdable).
narrative_ontology:cs_axiom_grounding('b6bb72e4-6ea2-48ad-be09-f9adfac53e4b', obligation_suspended_pending_restoration, deontological).
narrative_ontology:cs_axiom('b6bb72e4-6ea2-48ad-be09-f9adfac53e4b', foundational, study_as_knowledge_in_waiting).
narrative_ontology:cs_axiom_status(study_as_knowledge_in_waiting, holdable).
narrative_ontology:cs_axiom_grounding('b6bb72e4-6ea2-48ad-be09-f9adfac53e4b', study_as_knowledge_in_waiting, instrumental).
narrative_ontology:cs_reference_frame('b6bb72e4-6ea2-48ad-be09-f9adfac53e4b', temple_functional_era).
narrative_ontology:cs_drift_state('b6bb72e4-6ea2-48ad-be09-f9adfac53e4b', contemporary_messianic_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('b6bb72e4-6ea2-48ad-be09-f9adfac53e4b', '').
narrative_ontology:cs_kernel_id(temple_sacrifice_obligation__messianic_suspension__msun_d2, temple_sacrifice_obligation).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(temple_sacrifice_obligation__messianic_suspension__msun_d2, halakhic_authority_structure).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(temple_sacrifice_obligation__messianic_suspension__msun_d2, observant_jewry).
narrative_ontology:constraint_vindicates(temple_sacrifice_obligation__messianic_suspension__msun_d2, temple_restoration_eschatology).
narrative_ontology:constraint_vindicates(temple_sacrifice_obligation__messianic_suspension__msun_d2, torah_study_as_sacred_maintenance).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Maintains the formal suspension of sacrificial obligations, adjudicates edge cases (e.g., whether study constitutes fulfillment), and preserves the legal framework for future restoration. Does not currently extract material benefits from the suspension but gains institutional legitimacy through continuity with the Temple system.
narrative_ontology:constraint_stakeholder(temple_sacrifice_obligation__messianic_suspension__msun_d2, halakhic_authority_structure, agenda_setter,
    institutional, generational, arbitrage, global).

% Currently bears no active sacrificial obligation; engages in study of Temple-related laws as a form of knowledge preservation and religious practice, not as compliance with a present duty. Exit is unrestricted — individuals may disengage from study without religious sanction.
narrative_ontology:constraint_stakeholder(temple_sacrifice_obligation__messianic_suspension__msun_d2, observant_jewry, beneficiary,
    organized, biographical, mobile, global).

% Studies the obligation and its suspension as a historical and theological phenomenon, neither bound by nor benefiting from the halakhic framework.
narrative_ontology:constraint_stakeholder(temple_sacrifice_obligation__messianic_suspension__msun_d2, academic_religious_studies, observer,
    analytical, generational, analytical, global).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains communal readiness and theological continuity for a future Temple restoration by preserving the sacrificial legal framework in abeyance.
% TRANSFER_FUNCTION: Transfers no material goods or services; preserves doctrinal and legal knowledge across generations without immediate practical application.
% ABSENT_VOICES: Those who argue that study alone fulfills the obligation, or that the obligation is obsolete, are not formally excluded but their views lack institutional weight within the halakhic structure.
% DISAPPEARANCE_RATIONALE: If the suspension were lifted overnight without a restored Temple, observant Jews would face an immediate, unfulfillable obligation, causing widespread confusion and potential halakhic crisis; the authority structure would need to either enforce an impossible duty or declare the obligation abrogated.
% FOUNDING_PROBLEM: The absence of a functioning Temple creates a lacuna in the sacrificial system commanded by Torah, risking either the neglect of divine law or the performance of forbidden acts.
% FOUNDING_PROBLEM_CORROBORATION: Academic religious studies scholars outside the observant community attest that the foundational problem — the lack of a Temple for sacrificial worship — remains unresolved and that no alternative arrangement has been universally accepted as fulfilling the biblical mandate.
narrative_ontology:disappearance_verdict(temple_sacrifice_obligation__messianic_suspension__msun_d2, world_rearranges).
narrative_ontology:founding_problem_status(temple_sacrifice_obligation__messianic_suspension__msun_d2, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(temple_sacrifice_obligation__messianic_suspension__msun_d2, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(temple_sacrifice_obligation__messianic_suspension__msun_d2, 'none', 1).
narrative_ontology:epsilon_provenance(temple_sacrifice_obligation__messianic_suspension__msun_d2, 0.05, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(temple_sacrifice_obligation__messianic_suspension__msun_d2_tests).
:- end_tests(temple_sacrifice_obligation__messianic_suspension__msun_d2_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is very low (0.02–0.05) because no active obligation exists to extract from; suppression is low (0.10) as non-engagement with study carries no sanction; theater ratio (0.30) reflects the performative aspect of maintaining a framework for a future event that may not occur. Accessibility collapse (0.40) indicates that alternatives to study (e.g., disengagement) are partially available but not neutral within the observant worldview; resistance (0.15) is minimal as there is no active enforcement to resist.
 *
 * PERSPECTIVAL GAP:
 *   From the authority's seat, the suspension is a responsible stewardship of divine law in abeyance; from the observant Jew's seat, it is a relief from an unfulfillable duty that allows meaningful religious engagement. Both see value, but the authority focuses on systemic continuity, the observant on personal practice. The engine computes low directionality for both, reflecting net benefit.
 *
 * DIRECTIONALITY LOGIC:
 *   The halakhic authority structure is a structural beneficiary (d ≈ 0.10) — it gains legitimacy and continuity without current material extraction. Observant Jewry is a beneficiary (d ≈ 0.20) — it avoids the burden of an impossible obligation while gaining spiritual value from study. The authority does not extract; it preserves. Exit options are mobile for observant Jews, meaning they can disengage from study without halakhic penalty, placing them nearer the beneficiary end.
 *
 * MANDATROPHY ANALYSIS:
 *   The suspension is not mandatrophic — it solves a genuine coordination problem (preserving legal continuity across generations without enabling forbidden acts) and has a declared end date (2031). It is not pure extraction because no party bears costs; it is not a snare because there are no victims and no suppression of alternatives. It functions as a Rope: low-overhead coordination for intergenerational readiness, with minimal coercion and no net extraction.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    knowledge_vs_preparation_ambiguity,
    'Is study of Temple law in this period best understood as knowledge-in-waiting (neutral preservation) or as implicit preparation for future obligation?',
    'Longitudinal study of observant communities: if engagement correlates with expectation of near-term restoration, it leans toward preparation; if stable regardless of eschatological timing, it supports knowledge-in-waiting.',
    'If study is preparation, the constraint gains subtle extractive qualities (directed effort toward a future liability); if knowledge-in-waiting, it remains a pure coordination mechanism for doctrinal continuity.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(knowledge_vs_preparation_ambiguity, empirical, 'Whether study functions as passive preservation or active readiness').

omega_variable(
    sunset_clause_renewal_likelihood,
    'Will the suspension framework be renewed beyond 2031, or will it lapse, potentially leaving the obligation in limbo?',
    'Monitoring halakhic discourse and institutional decisions as 2031 approaches; renewal would require explicit communal or authoritative affirmation.',
    'If renewed, the constraint continues as a stable coordination mechanism; if not, the obligation may revert to an unfulfillable state, increasing extraction pressure on observant Jews and transforming the constraint toward a snare-like structure.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(sunset_clause_renewal_likelihood, preference, 'The likelihood of post-2031 renewal of the suspension mechanism').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(temple_sacrifice_obligation__messianic_suspension__msun_d2, 2023, 2031).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(temp_tr_t2023, temple_sacrifice_obligation__messianic_suspension__msun_d2, theater_ratio, 2023, 0.25).
narrative_ontology:measurement(temp_tr_t2025, temple_sacrifice_obligation__messianic_suspension__msun_d2, theater_ratio, 2025, 0.26).
narrative_ontology:measurement(temp_tr_t2027, temple_sacrifice_obligation__messianic_suspension__msun_d2, theater_ratio, 2027, 0.28).
narrative_ontology:measurement(temp_tr_t2029, temple_sacrifice_obligation__messianic_suspension__msun_d2, theater_ratio, 2029, 0.29).
narrative_ontology:measurement(temp_tr_t2031, temple_sacrifice_obligation__messianic_suspension__msun_d2, theater_ratio, 2031, 0.3).

% Extraction over time
narrative_ontology:measurement(temp_be_t2023, temple_sacrifice_obligation__messianic_suspension__msun_d2, base_extractiveness, 2023, 0.02).
narrative_ontology:measurement(temp_be_t2025, temple_sacrifice_obligation__messianic_suspension__msun_d2, base_extractiveness, 2025, 0.03).
narrative_ontology:measurement(temp_be_t2027, temple_sacrifice_obligation__messianic_suspension__msun_d2, base_extractiveness, 2027, 0.04).
narrative_ontology:measurement(temp_be_t2029, temple_sacrifice_obligation__messianic_suspension__msun_d2, base_extractiveness, 2029, 0.04).
narrative_ontology:measurement(temp_be_t2031, temple_sacrifice_obligation__messianic_suspension__msun_d2, base_extractiveness, 2031, 0.05).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(temple_sacrifice_obligation__messianic_suspension__msun_d2, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

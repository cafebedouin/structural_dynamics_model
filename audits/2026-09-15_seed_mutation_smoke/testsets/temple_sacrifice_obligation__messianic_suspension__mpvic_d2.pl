% ============================================================================
% CONSTRAINT STORY: temple_sacrifice_obligation__messianic_suspension__mpvic_d2
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_temple_sacrifice_obligation__messianic_suspension__mpvic_d2, []).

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
 *   constraint_id: temple_sacrifice_obligation__messianic_suspension__mpvic_d2
 *   human_readable: Temple Sacrifice Obligation — Messianic Suspension Reading
 *   domain: religious/commitment_system
 *
 * SUMMARY:
 *   The obligation to perform Temple sacrifices is suspended, not fulfilled
 *   and not violated, pending messianic restoration. During this suspension,
 *   no active constraint governs behavior: there is no extraction, no
 *   suppression, and no enforcement. The priestly families bear no costs and
 *   receive no benefits from the obligation, as their hereditary office is
 *   without function but not penalized. Study of the sacrifice laws is
 *   maintained not as compliance or preparation, but as preservation of
 *   knowledge-in-waiting for a future restoration. This reading treats the
 *   suspension as a structural feature of the religious commitment system,
 *   not as a temporary failure to be corrected by human action.
 *
 * KEY AGENTS:
 *   - priestly_families: powerless, identity_locked — bear no costs, receive no benefits, hereditary office in abeyance
 *   - Torah_students: analytical, arbitrage — study laws as knowledge-in-waiting, exit freely
 *   - messianic_expectation_holders: analytical, arbitrage — await restoration, no structural role in present constraint
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(temple_sacrifice_obligation__messianic_suspension__mpvic_d2, 0.05).
domain_priors:suppression_score(temple_sacrifice_obligation__messianic_suspension__mpvic_d2, 0.05).
domain_priors:theater_ratio(temple_sacrifice_obligation__messianic_suspension__mpvic_d2, 0.1).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__mpvic_d2, extractiveness, 0.05).
narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__mpvic_d2, suppression_requirement, 0.05).
narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__mpvic_d2, theater_ratio, 0.1).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__mpvic_d2, accessibility_collapse, 0.9).
narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__mpvic_d2, resistance, 0.05).

% --- Constraint claim ---
narrative_ontology:constraint_claim(temple_sacrifice_obligation__messianic_suspension__mpvic_d2, mountain).
narrative_ontology:human_readable(temple_sacrifice_obligation__messianic_suspension__mpvic_d2, "Temple Sacrifice Obligation — Messianic Suspension Reading").
narrative_ontology:topic_domain(temple_sacrifice_obligation__messianic_suspension__mpvic_d2, "religious/commitment_system").

domain_priors:emerges_naturally(temple_sacrifice_obligation__messianic_suspension__mpvic_d2).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(temple_sacrifice_obligation__messianic_suspension__mpvic_d2, '9a3be483-4aa0-4475-a59a-4a9fc81ac165').
narrative_ontology:cs_kernel_codification('9a3be483-4aa0-4475-a59a-4a9fc81ac165', fixed_text).
narrative_ontology:cs_authority_grounding('9a3be483-4aa0-4475-a59a-4a9fc81ac165', lineage).
narrative_ontology:cs_interpretation_layer_present('9a3be483-4aa0-4475-a59a-4a9fc81ac165').
narrative_ontology:cs_reading_relation('9a3be483-4aa0-4475-a59a-4a9fc81ac165', temple_sacrifice_obligation__study_as_occupation, coexists_with).
narrative_ontology:cs_reading_relation('9a3be483-4aa0-4475-a59a-4a9fc81ac165', temple_sacrifice_obligation__study_as_archiving, coexists_with).
narrative_ontology:cs_axiom('9a3be483-4aa0-4475-a59a-4a9fc81ac165', foundational, obligation_suspended_pending_restoration).
narrative_ontology:cs_axiom_status(obligation_suspended_pending_restoration, holdable).
narrative_ontology:cs_axiom_grounding('9a3be483-4aa0-4475-a59a-4a9fc81ac165', obligation_suspended_pending_restoration, deontological).
narrative_ontology:cs_axiom('9a3be483-4aa0-4475-a59a-4a9fc81ac165', secondary, study_as_knowledge_in_waiting).
narrative_ontology:cs_axiom_status(study_as_knowledge_in_waiting, holdable).
narrative_ontology:cs_axiom_grounding('9a3be483-4aa0-4475-a59a-4a9fc81ac165', study_as_knowledge_in_waiting, instrumental).
narrative_ontology:cs_reference_frame('9a3be483-4aa0-4475-a59a-4a9fc81ac165', temple_operative_era).
narrative_ontology:cs_drift_state('9a3be483-4aa0-4475-a59a-4a9fc81ac165', contemporary_expectation, gap(authority_erosion, minor, false)).
narrative_ontology:cs_created_at('9a3be483-4aa0-4475-a59a-4a9fc81ac165', '').
narrative_ontology:cs_kernel_id(temple_sacrifice_obligation__messianic_suspension__mpvic_d2, temple_sacrifice_obligation).

% --- Structural relationships ---
narrative_ontology:constraint_vindicates(temple_sacrifice_obligation__messianic_suspension__mpvic_d2, messianic_restoration_eschatology).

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
% COORDINATION_FUNCTION: None — the constraint is inactive pending restoration; no coordination function operates in the present.
% TRANSFER_FUNCTION: None — no transfer occurs during the suspension period; the obligation is not fulfilled, not violated.
% ABSENT_VOICES: No voices are absent from the conversation because the obligation is not operational; all parties are in a state of expectant waiting.
% DISAPPEARANCE_RATIONALE: If the constraint vanished overnight, nothing would change because it imposes no active demands, extracts nothing, and enforces nothing in the present state of suspension.
% FOUNDING_PROBLEM: The absence of the Temple renders the sacrificial obligation inoperative, creating a lacuna in religious practice that risks being filled by innovation or abandonment of the law.
% FOUNDING_PROBLEM_CORROBORATION: Traditionalist authorities outside the benefitting set (here, the study-as-occupation and study-as-archiving readings) attest that the founding problem — the inoperability of the sacrifice obligation — remains live and unresolved.
narrative_ontology:disappearance_verdict(temple_sacrifice_obligation__messianic_suspension__mpvic_d2, world_unchanged).
narrative_ontology:founding_problem_status(temple_sacrifice_obligation__messianic_suspension__mpvic_d2, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(temple_sacrifice_obligation__messianic_suspension__mpvic_d2, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(temple_sacrifice_obligation__messianic_suspension__mpvic_d2, 'none', 1).
narrative_ontology:epsilon_provenance(temple_sacrifice_obligation__messianic_suspension__mpvic_d2, 0.05, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(temple_sacrifice_obligation__messianic_suspension__mpvic_d2_tests).

% OQ-194: diagnostic probe, NOT a gate. Failure here means the authored
% mountain claim diverges from the story's computed metrics (claim != actual
% is the DR core) -- contested/extractive territory, not a regression. Bars
% (E=<0.25, S=<0.05, AC>=0.85, R=<0.15) are hardcoded; recalibration -> OQ-48.
test(mountain_threshold_validation) :-
    config:param(extractiveness_metric_name, ExtMetricName),
    narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__mpvic_d2, ExtMetricName, E),
    domain_priors:suppression_score(temple_sacrifice_obligation__messianic_suspension__mpvic_d2, S),
    E =< 0.25,
    S =< 0.05.

test(nl_profile_validation) :-
    domain_priors:emerges_naturally(temple_sacrifice_obligation__messianic_suspension__mpvic_d2),
    narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__mpvic_d2, accessibility_collapse, AC),
    narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__mpvic_d2, resistance, R),
    AC >= 0.85,
    R =< 0.15.

:- end_tests(temple_sacrifice_obligation__messianic_suspension__mpvic_d2_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The authored metrics reflect a near-inert constraint: extractiveness (0.05) and suppression (0.05) are minimal because no obligation is currently in force; theater_ratio (0.1) is low as there is no performative compliance to maintain; accessibility_collapse (0.9) is high because the suspension leaves no alternative paths — the obligation is simply not operative; resistance (0.05) is negligible as there is nothing to resist. The claimed type is mountain because the suspension is treated as a fixed feature of the commitment system, persisting regardless of who upholds it or whether anyone enforces it, with zero degrees of freedom for all indices.
 *
 * PERSPECTIVAL GAP:
 *   There is no perspectival gap because the constraint imposes no differential burdens or benefits. All agents experience the same structural relationship: null. The priestly families, though their office is in abeyance, are not victims because they suffer no penalty, loss, or exclusion; they are simply not called to act. Students of Torah are not beneficiaries because they collect no rents or advantages from the suspension — their study is motivated by preservation, not gain. The absence of a victim set and beneficiary set is structurally accurate to the messianic suspension reading.
 *
 * DIRECTIONALITY LOGIC:
 *   No agent benefits or bears costs from the constraint in its present state — the obligation is suspended, not fulfilled, not violated. Directionality is structurally undefined for all agents, deriving to the analytical power atom's canonical fallback (d = 0.5) as the engine's default when no beneficiary/victim declarations exist. This symmetric derivation reflects the absence of any transfer function: no flow to or from any agent occurs during the suspension.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint does not suffer from mandatrophy because its persistence is not due to institutional inertia or theatrical maintenance, but to a principled deferral to a future messianic event. The authority structure does not extract benefit from preventing restoration; it awaits it. The suspension is not a degraded coordination mechanism but a held-in-abeyance obligation, pending a divine-triggered restoration of the Temple and the priestly office.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    messianic_timing_uncertainty,
    'When will messianic restoration occur, and how does this uncertainty affect the lived experience of the suspension?',
    'Historical and theological analysis of messianic expectation patterns across Jewish tradition; observation of whether communal practice shifts from preservation to active preparation as restoration seems imminent.',
    'If restoration is perceived as imminent, the suspension may shift from passive waiting to active preparation, altering the constraint''s effective extractiveness and theater ratio. If perceived as distant or uncertain, the knowledge-in-waiting interpretation stabilizes.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(messianic_timing_uncertainty, empirical, 'Whether the suspension is experienced as interim or interim-permanent').

omega_variable(
    knowledge_preservation_vs_preparation,
    'Is the study of Temple sacrifice law during suspension best understood as pure knowledge preservation (archiving) or as latent preparation for future fulfillment?',
    'Analytical comparison of study motivations: are students studying to maintain factual accuracy for a future Temple, or are they rehearsing rites and cultivating priestly readiness?',
    'If study is primarily preparation, the constraint gains a latent coordination function and may compute as a scaffold with a sunset clause tied to restoration. If pure preservation, it remains a mountain of inert knowledge-in-waiting.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(knowledge_preservation_vs_preparation, conceptual, 'Whether study during suspension serves archiving or preparation').

omega_variable(
    priestly_office_status,
    'During the suspension, is the priestly office a vacant position (no incumbents) or an identity-locked role (hereditary holders remain priests in status but not function)?',
    'Halakhic analysis of sources on priestly status post-70 CE: whether lineage alone suffices for priestly status or whether functional service in the Temple is required for the office to be held.',
    'If the office is identity-locked, priestly families may experience the suspension as a burden of unfulfilled calling, increasing effective extraction for them despite no active penalty. If vacant, the office is simply unoccupied until restoration, and no psychological burden attaches to the lineage.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(priestly_office_status, empirical, 'Whether priestly status is functional or lineage-based during suspension').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(temple_sacrifice_obligation__messianic_suspension__mpvic_d2, 0, 2000).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

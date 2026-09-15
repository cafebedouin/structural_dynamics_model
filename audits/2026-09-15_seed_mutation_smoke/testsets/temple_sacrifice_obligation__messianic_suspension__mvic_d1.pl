% ============================================================================
% CONSTRAINT STORY: temple_sacrifice_obligation__messianic_suspension__mvic_d1
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_temple_sacrifice_obligation__messianic_suspension__mvic_d1, []).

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
 *   constraint_id: temple_sacrifice_obligation__messianic_suspension__mvic_d1
 *   human_readable: Temple Sacrifice Obligation under Messianic Suspension
 *   domain: religious/halakhic_authority
 *
 * SUMMARY:
 *   This constraint represents the halakhic position that the biblically
 *   mandated Temple sacrificial service is currently suspended—not abrogated,
 *   not violated—but held in abeyance pending the advent of the Messiah and
 *   the restoration of the Temple in Jerusalem. No sacrifice may be offered,
 *   and no positive obligation to perform sacrifices exists in the present
 *   era. The authority structure (rabbinic Judaism) maintains that the
 *   obligation remains intact in potentia, awaiting future fulfillment, and
 *   that engagement with sacrificial law (e.g., study) functions as
 *   preservation of knowledge-in-waiting rather than as proxy compliance or
 *   occupational substitution. The Ossary Ferrymen's Guild, referenced in
 *   source material, bears no costs under this arrangement, as no active
 *   obligation exists to burden them; their historical role relates to
 *   Temple-era logistics, not present-day suspended obligation.
 *
 * KEY AGENTS:
 *   - Ossary Ferrymen's Guild: Historical agent with no current role or burden under suspended obligation
 *   - Rabbinic Judaism: Authority structure maintaining the suspension and future restoration expectation
 *   - Torah-observant Jews: Agents whose potential obligation is suspended, not active
 *   - Analytical observer: Scholar assessing the structural status of the obligation
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(temple_sacrifice_obligation__messianic_suspension__mvic_d1, 0.05).
domain_priors:suppression_score(temple_sacrifice_obligation__messianic_suspension__mvic_d1, 0.02).
domain_priors:theater_ratio(temple_sacrifice_obligation__messianic_suspension__mvic_d1, 0.1).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__mvic_d1, extractiveness, 0.05).
narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__mvic_d1, suppression_requirement, 0.02).
narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__mvic_d1, theater_ratio, 0.1).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__mvic_d1, accessibility_collapse, 0.15).
narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__mvic_d1, resistance, 0.05).

% --- Constraint claim ---
narrative_ontology:constraint_claim(temple_sacrifice_obligation__messianic_suspension__mvic_d1, mountain).
narrative_ontology:human_readable(temple_sacrifice_obligation__messianic_suspension__mvic_d1, "Temple Sacrifice Obligation under Messianic Suspension").
narrative_ontology:topic_domain(temple_sacrifice_obligation__messianic_suspension__mvic_d1, "religious/halakhic_authority").

domain_priors:emerges_naturally(temple_sacrifice_obligation__messianic_suspension__mvic_d1).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(temple_sacrifice_obligation__messianic_suspension__mvic_d1, '18a5a752-060f-4143-920e-ca7f33139b07').
narrative_ontology:cs_kernel_codification('18a5a752-060f-4143-920e-ca7f33139b07', fixed_text).
narrative_ontology:cs_authority_grounding('18a5a752-060f-4143-920e-ca7f33139b07', lineage).
narrative_ontology:cs_interpretation_layer_present('18a5a752-060f-4143-920e-ca7f33139b07').
narrative_ontology:cs_reading_relation('18a5a752-060f-4143-920e-ca7f33139b07', temple_sacrifice_obligation__study_as_occupation__mvic_d1, coexists_with).
narrative_ontology:cs_reading_relation('18a5a752-060f-4143-920e-ca7f33139b07', temple_sacrifice_obligation__study_as_archiving__mvic_d1, coexists_with).
narrative_ontology:cs_axiom('18a5a752-060f-4143-920e-ca7f33139b07', foundational, obligation_suspended_pending_messianic_restoration).
narrative_ontology:cs_axiom_status(obligation_suspended_pending_messianic_restoration, holdable).
narrative_ontology:cs_axiom_grounding('18a5a752-060f-4143-920e-ca7f33139b07', obligation_suspended_pending_messianic_restoration, deontological).
narrative_ontology:cs_axiom('18a5a752-060f-4143-920e-ca7f33139b07', foundational, study_as_knowledge_in_waiting_not_compliance).
narrative_ontology:cs_axiom_status(study_as_knowledge_in_waiting_not_compliance, holdable).
narrative_ontology:cs_axiom_grounding('18a5a752-060f-4143-920e-ca7f33139b07', study_as_knowledge_in_waiting_not_compliance, deontological).
narrative_ontology:cs_created_at('18a5a752-060f-4143-920e-ca7f33139b07', '').
narrative_ontology:cs_kernel_id(temple_sacrifice_obligation__messianic_suspension__mvic_d1, temple_sacrifice_obligation).

% --- Structural relationships ---
narrative_ontology:constraint_vindicates(temple_sacrifice_obligation__messianic_suspension__mvic_d1, torah_as_living_covenant).
narrative_ontology:constraint_vindicates(temple_sacrifice_obligation__messianic_suspension__mvic_d1, divine_timing_sovereignty).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: None—the obligation is suspended, so no coordination function is presently operative.
% TRANSFER_FUNCTION: None—no active obligation exists to transfer resources, labor, or compliance.
% ABSENT_VOICES: Those who argue that the obligation has been fulfilled through alternative means (e.g., prayer as 'service of the heart') or that study constitutes active occupation are not present in the dominant discourse upholding the suspension, but they exist in broader Jewish discourse.
% DISAPPEARANCE_RATIONALE: If the constraint vanished overnight, there would be no practical effect, as no active obligation currently exists to be lifted. The suspension is a doctrinal position about a dormant duty; its removal would not alter present-day practice or obligation status.
% FOUNDING_PROBLEM: The absence of the Temple in Jerusalem creates a hiatus in the biblically mandated sacrificial service, requiring a halakhic determination of the status of the obligation during exile and absence of the sacred precinct.
% FOUNDING_PROBLEM_CORROBORATION: Secular historians of religion and academic specialists in Second Temple Judaism attest that the absence of the Temple created a genuine hiatus in sacrificial practice that required halakhic resolution, independent of any benefitting religious authority.
narrative_ontology:disappearance_verdict(temple_sacrifice_obligation__messianic_suspension__mvic_d1, world_unchanged).
narrative_ontology:founding_problem_status(temple_sacrifice_obligation__messianic_suspension__mvic_d1, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(temple_sacrifice_obligation__messianic_suspension__mvic_d1, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(temple_sacrifice_obligation__messianic_suspension__mvic_d1, 'none', 1).
narrative_ontology:epsilon_provenance(temple_sacrifice_obligation__messianic_suspension__mvic_d1, 0.05, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(temple_sacrifice_obligation__messianic_suspension__mvic_d1_tests).

% OQ-194: diagnostic probe, NOT a gate. Failure here means the authored
% mountain claim diverges from the story's computed metrics (claim != actual
% is the DR core) -- contested/extractive territory, not a regression. Bars
% (E=<0.25, S=<0.05, AC>=0.85, R=<0.15) are hardcoded; recalibration -> OQ-48.
test(mountain_threshold_validation) :-
    config:param(extractiveness_metric_name, ExtMetricName),
    narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__mvic_d1, ExtMetricName, E),
    domain_priors:suppression_score(temple_sacrifice_obligation__messianic_suspension__mvic_d1, S),
    E =< 0.25,
    S =< 0.05.

test(nl_profile_validation) :-
    domain_priors:emerges_naturally(temple_sacrifice_obligation__messianic_suspension__mvic_d1),
    narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__mvic_d1, accessibility_collapse, AC),
    narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__mvic_d1, resistance, R),
    AC >= 0.85,
    R =< 0.15.

:- end_tests(temple_sacrifice_obligation__messianic_suspension__mvic_d1_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is near-zero (0.05) because no active obligation exists to extract compliance, labor, or resources; suppression is minimal (0.02) as there is no enforcement of a non-existent duty. Theater ratio is low (0.10) because minimal performative activity surrounds the suspension—primarily liturgical memorials and study—none of which simulate the obligation. Accessibility collapse is low (0.15) as alternative interpretations (e.g., study as fulfillment) remain intellectually accessible; resistance is low (0.05) because the position faces little active opposition within its adherent community. These values reflect the descriptive reality of a suspended obligation, not the claimed structural type.
 *
 * PERSPECTIVAL GAP:
 *   From the analytical seat, the constraint appears as a structural deferral with no present-day operative force. From the seat of Torah-observant Jews, the suspension is experienced as a lived reality of halakhic abeyance, not as an active demand. Neither seat incurs cost or gains benefit; the divergence in experience stems from temporal orientation (present suspension vs. future restoration), not from asymmetric extraction.
 *
 * DIRECTIONALITY LOGIC:
 *   No agent bears costs or receives benefits from the constraint in its current state, as the obligation is suspended. Directionality is structurally neutral (d ≈ 0.5) for all agents, with no extraction or subsidy occurring. The Ossary Ferrymen's Guild bears no burden, as no active obligation exists to impose on them. Beneficiaries and victims arrays are empty, reflecting the absence of active cost/benefit flows.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint avoids mislabeling coordination as extraction by correctly identifying the absence of any operative arrangement. There is no coordination function to extract from, as the obligation is suspended. The authority structure does not benefit from the suspension—it merely maintains it as a doctrinal position—so there is no extractive dynamic to mischaracterize as coordination.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    obligation_status_ambiguity,
    'Is the Temple sacrifice obligation truly suspended in abeyance, or has it been functionally replaced by alternative practices (e.g., prayer, study) despite doctrinal claims to the contrary?',
    'Historical analysis of halakhic responsa across eras to determine whether sacrificial law was ever treated as dormant versus actively substituted; cross-communal comparison of how different Jewish movements relate to sacrificial practice in the absence of the Temple.',
    'If functionally replaced, the constraint would exhibit extractiveness (e.g., study as coercive occupational proxy) and require reclassification; if truly suspended, the low extractiveness and lack of victim set are substantiated.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(obligation_status_ambiguity, empirical, 'Whether the suspension is doctrinally accurate or functionally obscured by replacement practices').

omega_variable(
    authority_structure_motive,
    'Does the rabbinic authority structure benefit doctrinally or institutionally from maintaining the suspension narrative, or is it purely a faithful interpretation of textual and traditional sources?',
    'Institutional history analysis of when the suspension doctrine emerged and whether it correlates with periods of diminished messianic expectation or increased institutional stability; comparative analysis of authority pronouncements across movements.',
    'If the authority structure benefits, the suspension may conceal a latent extractive dynamic (e.g., authority over interpretation); if not, the position is a genuine deferral with no present-day operative force.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(authority_structure_motive, conceptual, 'Whether the authority structure''s stance on suspension involves self-interest or pure textual fidelity').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(temple_sacrifice_obligation__messianic_suspension__mvic_d1, 0, 2000).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(temple_sacrifice_obligation__messianic_suspension__mvic_d1_tr_t0, temple_sacrifice_obligation__messianic_suspension__mvic_d1, theater_ratio, 0, 0.08).
narrative_ontology:measurement(temple_sacrifice_obligation__messianic_suspension__mvic_d1_tr_t500, temple_sacrifice_obligation__messianic_suspension__mvic_d1, theater_ratio, 500, 0.09).
narrative_ontology:measurement(temple_sacrifice_obligation__messianic_suspension__mvic_d1_tr_t1000, temple_sacrifice_obligation__messianic_suspension__mvic_d1, theater_ratio, 1000, 0.1).
narrative_ontology:measurement(temple_sacrifice_obligation__messianic_suspension__mvic_d1_tr_t1500, temple_sacrifice_obligation__messianic_suspension__mvic_d1, theater_ratio, 1500, 0.1).
narrative_ontology:measurement(temple_sacrifice_obligation__messianic_suspension__mvic_d1_tr_t2000, temple_sacrifice_obligation__messianic_suspension__mvic_d1, theater_ratio, 2000, 0.1).

% Extraction over time
narrative_ontology:measurement(temple_sacrifice_obligation__messianic_suspension__mvic_d1_be_t0, temple_sacrifice_obligation__messianic_suspension__mvic_d1, base_extractiveness, 0, 0.04).
narrative_ontology:measurement(temple_sacrifice_obligation__messianic_suspension__mvic_d1_be_t500, temple_sacrifice_obligation__messianic_suspension__mvic_d1, base_extractiveness, 500, 0.04).
narrative_ontology:measurement(temple_sacrifice_obligation__messianic_suspension__mvic_d1_be_t1000, temple_sacrifice_obligation__messianic_suspension__mvic_d1, base_extractiveness, 1000, 0.05).
narrative_ontology:measurement(temple_sacrifice_obligation__messianic_suspension__mvic_d1_be_t1500, temple_sacrifice_obligation__messianic_suspension__mvic_d1, base_extractiveness, 1500, 0.05).
narrative_ontology:measurement(temple_sacrifice_obligation__messianic_suspension__mvic_d1_be_t2000, temple_sacrifice_obligation__messianic_suspension__mvic_d1, base_extractiveness, 2000, 0.05).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(temple_sacrifice_obligation__messianic_suspension__mvic_d1, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

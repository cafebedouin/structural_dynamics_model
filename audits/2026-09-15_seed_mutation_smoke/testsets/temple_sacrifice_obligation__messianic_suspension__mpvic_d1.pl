% ============================================================================
% CONSTRAINT STORY: temple_sacrifice_obligation__messianic_suspension__mpvic_d1
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_temple_sacrifice_obligation__messianic_suspension__mpvic_d1, []).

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
 *   constraint_id: temple_sacrifice_obligation__messianic_suspension__mpvic_d1
 *   human_readable: Temple Sacrifice Obligation Messianic Suspension
 *   domain: religious/halakhic
 *
 * SUMMARY:
 *   The obligation to perform Temple sacrifices is presently suspended, not
 *   fulfilled and not violated, pending messianic restoration. This reading
 *   holds that the suspension is a divinely deferred adjudication, not a
 *   human construct, and that the associated activities (priestly lineage
 *   maintenance, sacrificial study) are acts of preservation in waiting, not
 *   compliance with a current obligation. The priestly families bear the cost
 *   of inactive office and hereditary burden without current function or
 *   benefit, while study academies benefit from the communal focus on
 *   knowledge preservation. Halakhic authorities administer the suspension
 *   framework as agenda-setters, declaring its status and guiding communal
 *   practice. The general public observes through participation in study and
 *   readiness rituals. The constraint exhibits mountain-like properties: it
 *   emerges as a structural feature of divine covenant timing, has negligible
 *   extraction and suppression, and collapses alternatives to near-zero (no
 *   viable alternative to messianic restoration exists within the framework).
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(temple_sacrifice_obligation__messianic_suspension__mpvic_d1, 0.05).
domain_priors:suppression_score(temple_sacrifice_obligation__messianic_suspension__mpvic_d1, 0.1).
domain_priors:theater_ratio(temple_sacrifice_obligation__messianic_suspension__mpvic_d1, 0.05).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__mpvic_d1, extractiveness, 0.05).
narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__mpvic_d1, suppression_requirement, 0.1).
narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__mpvic_d1, theater_ratio, 0.05).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__mpvic_d1, accessibility_collapse, 0.05).
narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__mpvic_d1, resistance, 0.05).

% --- Constraint claim ---
narrative_ontology:constraint_claim(temple_sacrifice_obligation__messianic_suspension__mpvic_d1, mountain).
narrative_ontology:human_readable(temple_sacrifice_obligation__messianic_suspension__mpvic_d1, "Temple Sacrifice Obligation Messianic Suspension").
narrative_ontology:topic_domain(temple_sacrifice_obligation__messianic_suspension__mpvic_d1, "religious/halakhic").

domain_priors:emerges_naturally(temple_sacrifice_obligation__messianic_suspension__mpvic_d1).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(temple_sacrifice_obligation__messianic_suspension__mpvic_d1, '5c30c271-9cb8-48f6-b61a-b1f525d18dfd').
narrative_ontology:cs_kernel_codification('5c30c271-9cb8-48f6-b61a-b1f525d18dfd', fixed_text).
narrative_ontology:cs_authority_grounding('5c30c271-9cb8-48f6-b61a-b1f525d18dfd', lineage).
narrative_ontology:cs_interpretation_layer_present('5c30c271-9cb8-48f6-b61a-b1f525d18dfd').
narrative_ontology:cs_reading_relation('5c30c271-9cb8-48f6-b61a-b1f525d18dfd', temple_sacrifice_obligation__study_as_occupation, influences).
narrative_ontology:cs_reading_relation('5c30c271-9cb8-48f6-b61a-b1f525d18dfd', temple_sacrifice_obligation__study_as_archiving, coexists_with).
narrative_ontology:cs_axiom('5c30c271-9cb8-48f6-b61a-b1f525d18dfd', foundational, divine_timing_sovereignty).
narrative_ontology:cs_axiom_status(divine_timing_sovereignty, holdable).
narrative_ontology:cs_axiom_grounding('5c30c271-9cb8-48f6-b61a-b1f525d18dfd', divine_timing_sovereignty, deontological).
narrative_ontology:cs_axiom('5c30c271-9cb8-48f6-b61a-b1f525d18dfd', secondary, knowledge_preservation_as_worship).
narrative_ontology:cs_axiom_status(knowledge_preservation_as_worship, holdable).
narrative_ontology:cs_axiom_grounding('5c30c271-9cb8-48f6-b61a-b1f525d18dfd', knowledge_preservation_as_worship, theological).
narrative_ontology:cs_reference_frame('5c30c271-9cb8-48f6-b61a-b1f525d18dfd', temple_service_active).
narrative_ontology:cs_drift_state('5c30c271-9cb8-48f6-b61a-b1f525d18dfd', contemporary_readiness_framework, gap(practice_drift, minor, false)).
narrative_ontology:cs_created_at('5c30c271-9cb8-48f6-b61a-b1f525d18dfd', '').
narrative_ontology:cs_kernel_id(temple_sacrifice_obligation__messianic_suspension__mpvic_d1, temple_sacrifice_obligation).

% --- Structural relationships ---
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(temple_sacrifice_obligation__messianic_suspension__mpvic_d1, torah_study_academies).
narrative_ontology:constraint_victim(temple_sacrifice_obligation__messianic_suspension__mpvic_d1, priestly_families).
narrative_ontology:constraint_vindicates(temple_sacrifice_obligation__messianic_suspension__mpvic_d1, torah_as_living_covenant).
narrative_ontology:constraint_vindicates(temple_sacrifice_obligation__messianic_suspension__mpvic_d1, divine_timing_sovereignty).
narrative_ontology:constraint_vindicates(temple_sacrifice_obligation__messianic_suspension__mpvic_d1, knowledge_preservation_as_worship).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hereditary priestly lineages (kohanim) whose Temple service is suspended; they bear the burden of inactive office and maintain lineage readiness without current function or income from the obligation.
narrative_ontology:constraint_stakeholder(temple_sacrifice_obligation__messianic_suspension__mpvic_d1, priestly_families, payer,
    organized, generational, identity_locked, national).

% Institutions engaged in the continuous study of sacrificial law as knowledge-in-waiting; they benefit from communal focus and resource allocation toward preservation of the technical corpus.
narrative_ontology:constraint_stakeholder(temple_sacrifice_obligation__messianic_suspension__mpvic_d1, torah_study_academies, beneficiary,
    organized, generational, mobile, national).

% Rabbinic bodies that administer the suspension framework, declare the obligation's status, and guide communal practice in the absence of the Temple.
narrative_ontology:constraint_stakeholder(temple_sacrifice_obligation__messianic_suspension__mpvic_d1, halakhic_authorities, agenda_setter,
    institutional, civilizational, analytical, national).

% The broader Jewish public that observes the suspension through communal study and readiness rituals, neither bearing costs nor receiving direct benefits from the obligation's operation.
narrative_ontology:constraint_stakeholder(temple_sacrifice_obligation__messianic_suspension__mpvic_d1, general_public, observer,
    organized, biographical, mobile, national).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains the technical and communal readiness for sacrificial service upon messianic restoration, ensuring knowledge and lineage are preserved for future fulfillment.
% TRANSFER_FUNCTION: Moves no goods, services, or status in the present; it preserves the potential for future transfer by maintaining priestly lineages and technical knowledge in a state of readiness.
% ABSENT_VOICES: Those who argue the suspension constitutes a violation of divine command or who advocate for symbolic reinstatement now; they are excluded from the formal adjudication framework but exist in communal discourse.
% DISAPPEARANCE_RATIONALE: If the suspension framework vanished overnight, there would be no change in present obligation or function, as the obligation is already suspended by divine deferral; the knowledge and lineages would continue to exist independently of the framework.
% FOUNDING_PROBLEM: The absence of the Temple creates a lacuna in the fulfillment of biblically mandated sacrificial obligation, risking the loss of priestly lineages and technical knowledge over time.
% FOUNDING_PROBLEM_CORROBORATION: Secular historians of Jewish practice and academic specialists in religious technology attest that the suspension framework is what has preserved the viability of priestly lineages and sacrificial knowledge across two millennia of Temple absence.
narrative_ontology:disappearance_verdict(temple_sacrifice_obligation__messianic_suspension__mpvic_d1, world_unchanged).
narrative_ontology:founding_problem_status(temple_sacrifice_obligation__messianic_suspension__mpvic_d1, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(temple_sacrifice_obligation__messianic_suspension__mpvic_d1, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(temple_sacrifice_obligation__messianic_suspension__mpvic_d1, 'none', 1).
narrative_ontology:epsilon_provenance(temple_sacrifice_obligation__messianic_suspension__mpvic_d1, 0.05, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(temple_sacrifice_obligation__messianic_suspension__mpvic_d1_tests).

% OQ-194: diagnostic probe, NOT a gate. Failure here means the authored
% mountain claim diverges from the story's computed metrics (claim != actual
% is the DR core) -- contested/extractive territory, not a regression. Bars
% (E=<0.25, S=<0.05, AC>=0.85, R=<0.15) are hardcoded; recalibration -> OQ-48.
test(mountain_threshold_validation) :-
    config:param(extractiveness_metric_name, ExtMetricName),
    narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__mpvic_d1, ExtMetricName, E),
    domain_priors:suppression_score(temple_sacrifice_obligation__messianic_suspension__mpvic_d1, S),
    E =< 0.25,
    S =< 0.05.

test(nl_profile_validation) :-
    domain_priors:emerges_naturally(temple_sacrifice_obligation__messianic_suspension__mpvic_d1),
    narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__mpvic_d1, accessibility_collapse, AC),
    narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension__mpvic_d1, resistance, R),
    AC >= 0.85,
    R =< 0.15.

:- end_tests(temple_sacrifice_obligation__messianic_suspension__mpvic_d1_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is extremely low (0.05) because there is no current transfer of goods, services, or status from any party; the obligation is not active, so no extraction occurs. Suppression is minimal (0.1) because the suspension is not enforced by human coercion but arises from divine deferral, leaving individuals free to engage or not in preparatory activities. Theater ratio is negligible (0.05) as there is no performative element to the suspension—it is a state of waiting, not a ritual requiring maintenance of appearances. Accessibility collapse is low (0.05) because the framework does not eliminate alternative interpretations or practices; individuals may disengage from study or lineage maintenance without penalty. Resistance is near-zero (0.05) as there is no active opposition to the suspension within the framework—it is accepted as the divinely ordained state.
 *
 * PERSPECTIVAL GAP:
 *   From the priestly families' perspective, the suspension is a burden of hereditary unprepared office with no present outlet; from the study academies' perspective, it is an opportunity to engage in meaningful knowledge preservation; from the halakhic authorities' perspective, it is a framework to administer and communicate divine timing; from the general public's perspective, it is a voluntary engagement with communal readiness. The engine computes this divergence from the structural data—beneficiary/victim declarations and exit options—yielding different effective extractions per seat.
 *
 * DIRECTIONALITY LOGIC:
 *   Priestly families are identity-locked payers: they bear the burden of hereditary office without current function or benefit, and cannot exit their lineage-based role without abandoning communal identity. Torah study academies are beneficiaries: they gain communal legitimacy, resource allocation, and intellectual focus from the preservation mandate, with mobile exit options as individuals can disengage from study without losing communal standing. Halakhic authorities are agenda_setters with analytical exit, as their role is interpretive and declarative, not extractive. The general public are observers with mobile exit, participating in study as a voluntary communal practice.
 *
 * MANDATROPHY ANALYSIS:
 *   The suspension framework is not a case of mandatrophy because its function—preserving readiness for future fulfillment—is intrinsically tied to the messianic expectation and has not atrophied; the authority structure does not benefit from perpetuating the suspension beyond its purpose, as the framework's legitimacy derives from divine decree, not institutional self-interest. Were the messianic expectation to be abandoned, the framework would lose its purpose and potentially become a piton, but under the current kernel reading, it remains a functional, purpose-bound suspension.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    divine_vs_human_suspension,
    'Is the suspension of Temple sacrifice obligation a divinely deferred adjudication or a human-constructed interpretive framework?',
    'Textual analysis of prophetic and rabbinic sources concerning the messianic timeline and the authority to suspend commandments; historical examination of whether Jewish communities ever attempted to reinstate sacrifice symbolically before the messianic era.',
    'If divinely deferred, the constraint operates as a mountain with negligible extraction; if human-constructed, it may exhibit extractive or coordinative properties depending on who benefits from the interpretive framework.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(divine_vs_human_suspension, empirical, 'Whether the suspension originates in divine timing or human interpretation').

omega_variable(
    identity_locked_burden,
    'Do the priestly families bear the suspension burden due to identity-locked hereditary office, or could they disengage from lineage maintenance without communal sanction?',
    'Communal norm analysis: historical and ethnographic data on whether individuals of priestly lineage have faced social or religious pressure to maintain lineage readiness despite personal disengagement, and whether alternative paths exist for those seeking to exit the hereditary expectation.',
    'If identity-locked, the priestly families'' burden is structural and inescapable within the framework; if not, the burden is voluntary and the constraint''s extraction profile would shift toward beneficiary for those who remain engaged.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(identity_locked_burden, empirical, 'Whether priestly lineage maintenance is identity-locked or voluntary').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(temple_sacrifice_obligation__messianic_suspension__mpvic_d1, 0, 2000).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(temp_tr_t0, temple_sacrifice_obligation__messianic_suspension__mpvic_d1, theater_ratio, 0, 0.02).
narrative_ontology:measurement(temp_tr_t500, temple_sacrifice_obligation__messianic_suspension__mpvic_d1, theater_ratio, 500, 0.03).
narrative_ontology:measurement(temp_tr_t1000, temple_sacrifice_obligation__messianic_suspension__mpvic_d1, theater_ratio, 1000, 0.04).
narrative_ontology:measurement(temp_tr_t1500, temple_sacrifice_obligation__messianic_suspension__mpvic_d1, theater_ratio, 1500, 0.05).
narrative_ontology:measurement(temp_tr_t2000, temple_sacrifice_obligation__messianic_suspension__mpvic_d1, theater_ratio, 2000, 0.05).

% Extraction over time
narrative_ontology:measurement(temp_be_t0, temple_sacrifice_obligation__messianic_suspension__mpvic_d1, base_extractiveness, 0, 0.03).
narrative_ontology:measurement(temp_be_t500, temple_sacrifice_obligation__messianic_suspension__mpvic_d1, base_extractiveness, 500, 0.04).
narrative_ontology:measurement(temp_be_t1000, temple_sacrifice_obligation__messianic_suspension__mpvic_d1, base_extractiveness, 1000, 0.04).
narrative_ontology:measurement(temp_be_t1500, temple_sacrifice_obligation__messianic_suspension__mpvic_d1, base_extractiveness, 1500, 0.05).
narrative_ontology:measurement(temp_be_t2000, temple_sacrifice_obligation__messianic_suspension__mpvic_d1, base_extractiveness, 2000, 0.05).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(temple_sacrifice_obligation__messianic_suspension__mpvic_d1, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

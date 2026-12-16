% ============================================================================
% CONSTRAINT STORY: preparedness_persistence__husk_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-25
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_preparedness_persistence__husk_reading, []).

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
    narrative_ontology:affects_constraint/2,
    narrative_ontology:coordination_type/2,
    constraint_indexing:constraint_classification/3,
    narrative_ontology:constraint_stakeholder/7,
    narrative_ontology:stakeholder_secondary_role/3,
    narrative_ontology:disappearance_verdict/2,
    narrative_ontology:founding_problem_status/2,
    narrative_ontology:stakeholder_gain_flow/2,
    narrative_ontology:fixing_cost_class/2,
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
 *   constraint_id: preparedness_persistence__husk_reading
 *   human_readable: Preparedness Exercise and Inspection Regime as Memorial Form (Husk Reading)
 *   domain: disaster_preparedness/institutional_memory
 *
 * SUMMARY:
 *   This constraint is the husk reading of the preparedness_persistence
 *   kernel: drills, tabletop exercises, and inspection sign-offs persist as a
 *   documented memorial to a capability that is no longer exercised, while
 *   the operational competence they purport to certify decays. It is one
 *   reading among three (competence, husk, hybrid) and this story models only
 *   the husk reading, with extractiveness assessed for the standing
 *   preparedness regime as it actually operates. The regime's forms â
 *   exercise calendars, after-action templates, inspection checklists,
 *   accreditation cycles, grant conditions keyed to documented activity â
 *   are preserved because appropriation, liability, and institutional
 *   legitimacy attach to them, not because they maintain response capacity.
 *   The claim and the metrics are authored independently: the constraint is
 *   claimed as piton because the maintenance is largely inertial-theatrical
 *   and no seat collects a rent comparable to the risk transferred, while the
 *   metrics record a substantially extractive and heavily theatrical
 *   operation whose legitimacy receipt concentrates on the certifying seats.
 *
 * KEY AGENTS:
 *   - emergency_management_agency: administers the exercise and inspection cycle, certifies compliance upward (institutional / constrained exit)
 *   - disaster_funding_authority: disburses preparedness appropriations against documented compliance (institutional / mobile exit)
 *   - frontline_responders: perform scripted drills while operational skills go unexercised; blamed when events fail (moderate / constrained exit)
 *   - floodplain_residents: bear residual uninsured risk and receive assurance rather than protection (powerless / trapped exit)
 *   - academic_disaster_researchers: document the exercise-capability gap from outside the certification loop (analytical / analytical exit)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(preparedness_persistence__husk_reading, 0.66).
domain_priors:suppression_score(preparedness_persistence__husk_reading, 0.54).
domain_priors:theater_ratio(preparedness_persistence__husk_reading, 0.74).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(preparedness_persistence__husk_reading, extractiveness, 0.66).
narrative_ontology:constraint_metric(preparedness_persistence__husk_reading, suppression_requirement, 0.54).
narrative_ontology:constraint_metric(preparedness_persistence__husk_reading, theater_ratio, 0.74).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(preparedness_persistence__husk_reading, accessibility_collapse, 0.42).
narrative_ontology:constraint_metric(preparedness_persistence__husk_reading, resistance, 0.38).

% --- Constraint claim ---
narrative_ontology:constraint_claim(preparedness_persistence__husk_reading, piton).
narrative_ontology:human_readable(preparedness_persistence__husk_reading, "Preparedness Exercise and Inspection Regime as Memorial Form (Husk Reading)").
narrative_ontology:topic_domain(preparedness_persistence__husk_reading, "disaster_preparedness/institutional_memory").

domain_priors:requires_active_enforcement(preparedness_persistence__husk_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(preparedness_persistence__husk_reading, '4f6de6de-41fb-4d58-9686-ff0fbac14e88').
narrative_ontology:cs_kernel_codification('4f6de6de-41fb-4d58-9686-ff0fbac14e88', formalized).
narrative_ontology:cs_authority_grounding('4f6de6de-41fb-4d58-9686-ff0fbac14e88', extraction).
narrative_ontology:cs_interpretation_layer_present('4f6de6de-41fb-4d58-9686-ff0fbac14e88').
narrative_ontology:cs_reading_relation('4f6de6de-41fb-4d58-9686-ff0fbac14e88', preparedness_persistence__competence_reading, forecloses).
narrative_ontology:cs_reading_relation('4f6de6de-41fb-4d58-9686-ff0fbac14e88', preparedness_persistence__hybrid_reading, influences).
narrative_ontology:cs_axiom('4f6de6de-41fb-4d58-9686-ff0fbac14e88', foundational, attestation_is_not_capability).
narrative_ontology:cs_axiom_status(attestation_is_not_capability, holdable).
narrative_ontology:cs_axiom_grounding('4f6de6de-41fb-4d58-9686-ff0fbac14e88', attestation_is_not_capability, empirically_contingent).
narrative_ontology:cs_axiom('4f6de6de-41fb-4d58-9686-ff0fbac14e88', foundational, memorial_form_persists_by_legitimacy_not_function).
narrative_ontology:cs_axiom_status(memorial_form_persists_by_legitimacy_not_function, holdable).
narrative_ontology:cs_axiom_grounding('4f6de6de-41fb-4d58-9686-ff0fbac14e88', memorial_form_persists_by_legitimacy_not_function, empirically_contingent).
narrative_ontology:cs_reference_frame('4f6de6de-41fb-4d58-9686-ff0fbac14e88', performance_verified_readiness).
narrative_ontology:cs_drift_state('4f6de6de-41fb-4d58-9686-ff0fbac14e88', contemporary_compliance_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('4f6de6de-41fb-4d58-9686-ff0fbac14e88', '').
narrative_ontology:cs_kernel_id(preparedness_persistence__husk_reading, preparedness_persistence).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(preparedness_persistence__husk_reading, emergency_management_agency).
narrative_ontology:constraint_beneficiary(preparedness_persistence__husk_reading, disaster_funding_authority).
narrative_ontology:constraint_victim(preparedness_persistence__husk_reading, floodplain_residents).
narrative_ontology:constraint_victim(preparedness_persistence__husk_reading, frontline_responders).
narrative_ontology:constraint_vindicates(preparedness_persistence__husk_reading, documented_exercise_as_readiness_evidence).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Writes the exercise calendar, the after-action template, and the inspection checklist, and certifies compliance upward to the funding authority. Its appropriation, its accreditation, and its legal exposure after a flood all attach to the documentation record rather than to measured response capability. It could convert the program to unannounced performance testing, but doing so would invalidate its own prior certifications and surface failures it currently has no liability shield for.
narrative_ontology:constraint_stakeholder(preparedness_persistence__husk_reading, emergency_management_agency, agenda_setter,
    institutional, generational, constrained, national).

% Disburses preparedness appropriations against documented exercise counts and inspection sign-offs. It receives a defensible compliance record it can cite to appropriators and auditors without ever measuring response capacity itself. It could shift its conditions to performance-based criteria at comparatively low cost to itself, which is why it retains an option the agency does not.
narrative_ontology:constraint_stakeholder(preparedness_persistence__husk_reading, disaster_funding_authority, beneficiary,
    institutional, generational, mobile, national).

% Perform scripted scenarios they have often rehearsed verbatim, evaluated on whether the sequence was followed and the paperwork completed. The failures that dominate real floods â communications loss, improvised evacuation, conflicting incident command â are not exercised. They carry the blame when an event exposes the gap, and their operational skills decay while the record attests that they are trained. Exit means leaving the profession they are trained for.
narrative_ontology:constraint_stakeholder(preparedness_persistence__husk_reading, frontline_responders, payer,
    moderate, biographical, constrained, regional).
narrative_ontology:stakeholder_secondary_role(preparedness_persistence__husk_reading, frontline_responders, excluded).

% Receive drill announcements, evacuation brochures, and the assurance that their jurisdiction is certified. Their actual protection depends on response capacity they cannot observe and were not consulted about; relocation is economically out of reach for many, and the risk they carry is the residual the certification does not cover. They are the ones present when a real event tests the system.
narrative_ontology:constraint_stakeholder(preparedness_persistence__husk_reading, floodplain_residents, payer,
    powerless, biographical, trapped, local).

% Study exercise efficacy and post-event failures from outside the certification loop. They can document that drills measure documentation rather than capability, but they do not set the scenarios, cannot compel unannounced testing, and their findings reach the agency only as literature. Their seat is the one from which the husk is visible as a husk rather than as stewardship.
narrative_ontology:constraint_stakeholder(preparedness_persistence__husk_reading, academic_disaster_researchers, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(preparedness_persistence__husk_reading, emergency_management_agency).
narrative_ontology:fixing_cost_class(preparedness_persistence__husk_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: It synchronizes dozens of agencies on a common incident vocabulary, contact roster, and reporting format, and it produces the documentation trail that funding, insurance, and liability decisions reference after an event.
% TRANSFER_FUNCTION: It moves preparedness appropriations, staff time, and legal liability toward the administering agency and its documentation apparatus, and moves uninsured flood risk and unexercised response burden onto frontline crews and floodplain residents.
% ABSENT_VOICES: Floodplain residents, who would demand unannounced performance testing and public release of after-action findings, appear in the process only as drill subjects and outreach statistics; frontline responders who would say the scripted scenarios do not test the failures that occur in real events are heard in operational debriefs but not in the certification record. Independent researchers who document the gap publish outside the exercise cycle and are cited, if at all, in grant renewals.
% DISAPPEARANCE_RATIONALE: The documentation and funding apparatus would reorganize immediately: appropriations conditioned on exercise counts, liability shields conditioned on after-action records, and accreditation cycles would all need replacement. Operational response capability in the floodplain would probably not change measurably in the short run, which is the husk reading's point: the arrangements depend on the form, not on the capability. The agency would dispute this, holding that the form is the only available capability evidence and therefore is the capability.
% FOUNDING_PROBLEM: Administered preparedness had no lawful, repeatable way to distinguish a response system that works from one that merely exists: equipment, evacuation plans, and multi-agency coordination could not be verified without an actual disaster. Exercise and inspection cycles were built as the evidence-generating mechanism.
% FOUNDING_PROBLEM_CORROBORATION: The administering agency attests the problem is live and that the exercise cycle addresses it. From outside the beneficiary set, academic disaster researchers and post-event investigations of actual floods attest that the problem is live and that the cycle has not resolved it: communication failures, evacuation-timing failures, and unexercised logistics recur in events that scripted drills had passed. No independent body verifies the competence claims the cycle certifies; the only outside evidence comes from events the cycle does not simulate.
narrative_ontology:disappearance_verdict(preparedness_persistence__husk_reading, world_rearranges).
narrative_ontology:founding_problem_status(preparedness_persistence__husk_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(preparedness_persistence__husk_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(preparedness_persistence__husk_reading, 'none', 1).
narrative_ontology:epsilon_provenance(preparedness_persistence__husk_reading, 0.66, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(preparedness_persistence__husk_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(preparedness_persistence__husk_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(preparedness_persistence__husk_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.66 at the end of the interval: the regime moves real resources and real risk, and the share returning protection rather than documentation falls as the interval proceeds. Theater ratio rises from 0.34 to 0.74 because the after-action apparatus grows faster than the exercised capability it reports on: templates, accreditation cycles, and grant conditions multiply while scenarios stay scripted and pre-rehearsed. Suppression is 0.54, not higher, because participation is mandated and dissent is career-limiting rather than coercive. Accessibility collapse is 0.42: unannounced testing, mutual aid, and independent audit remain available in principle and are institutionally disfavored rather than impossible. Resistance is 0.38, carried mostly by responders and researchers who cannot convert it into certification. All three tracked metrics share a single time grid (0, 5, 10, 15, 20, 25, 30) so no metric is sampled on a different grid and no end-state value is substituted into an earlier row; the interval spans roughly three decades of the compliance era.
 *
 * PERSPECTIVAL GAP:
 *   From the agency's seat the regime is stewardship under uncertainty: the only lawful evidence available is documentation, and the documentation is maintained at real cost. From the responders' seat the same regime is a skills trap: the record says trained while the failures that matter go unpracticed, and blame for the gap arrives with the flood. From the residents' seat it is assurance without protection: certification is visible, capability is not. From the funding authority's seat it is a defensible compliance record. The engine computes each seat from power and exit; this authored claim does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   The administering agency and the funding authority sit near the beneficiary end (low d): the arrangement subsidizes them with appropriation, accreditation, and liability cover, and neither bears the flood. Frontline responders sit toward the target end (high d) but below residents: they bear deskilling and blame yet retain professional mobility within the sector. Floodplain residents sit nearest the full-target end: they bear residual risk, cannot observe the system meant to protect them, and are trapped by housing economics. No overrides are used: beneficiary/victim declarations plus exit options already separate these seats.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate to protect floodplain populations is live; the function that was supposed to discharge it has atrophied into documentation. That is the mandatrophy case exactly, and the classification matters in both directions. Reading the regime as a snare would impute a rent-collecting intent and a captured receipt the record does not establish, and would invite a remedy aimed at a cartel that may not exist. Reading it as a rope would take the exercise reports at face value and treat the documented sequence as evidence of capability. Piton holds the middle: the arrangement persists because the cost of fixing it exceeds what any seat bears, not because anyone profits from the flood risk. The omega piton_or_snare records the residual uncertainty: if line-item analysis shows the appropriation concentrated in the certifying seats, the piton reading fails and the snare reading governs.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    piton_or_snare,
    'Is the husk an inertial piton (no seat profits enough to maintain it and no seat is hurt enough to fix it) or a legitimacy snare (the certifying seats capture the appropriation and the liability shield)?',
    'Line-item analysis of who receives the preparedness appropriation and staffing, plus a counterfactual: who loses what if unannounced performance testing replaced documented exercises.',
    'If capture is concentrated, the constraint reclassifies from piton to snare and the remedy shifts from external performance auditing to restructuring of the receipt. If the gains are genuinely diffuse, the piton reading holds.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(piton_or_snare, empirical, 'Whether the husk''s extraction is captured by a seat or diffuse across an institutional field.').

omega_variable(
    residual_competence_strata,
    'How much operational competence remains in each component â engineering inspection of levees, pumps, and gates versus evacuation and incident-command drills?',
    'Blind, stratified performance measurement: unannounced functional exercises with independent evaluation per component, compared against documented outcomes in real events.',
    'If substantial competence remains in some strata, the husk reading governs only the ceremonial stratum and the hybrid reading is the better model; if none remains, the husk reading extends to all components.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(residual_competence_strata, empirical, 'Whether competence loss is uniform across components or stratified.').

omega_variable(
    kernel_reading_underdetermination,
    'Is the persistence of the exercise form explained by the capability it maintains (competence reading), by the memorial function it serves (husk reading), or by a stratification in which some components maintain capability while others are ritual (hybrid reading)?',
    'Component-resolved measurement of capability before and after exercise interventions, plus documentation of which parties hold which reading and what each reading requires to be true.',
    'The three readings assign different extractiveness and different beneficiary sets to the same standing arrangement: competence places extractiveness near zero with no victims, husk places it high with residents as victims, hybrid places it in between with a stratified victim set.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_underdetermination, conceptual, 'One reading of the preparedness_persistence kernel: husk_reading, against competence_reading and hybrid_reading; the readings disagree about the causal attribution of persistence, not about the existence of the forms.').

omega_variable(
    responder_suppression_mechanism,
    'Is frontline responders'' compliance with scripted drills structural (mandatory participation, career consequences) or internalized (professional identity fused with the ritual, so that criticism feels like betrayal of the profession)?',
    'Post-exit interviews with departing responders, comparison of dissent rates between tenured and temporary staff, and observation of whether criticism persists when the mandate is removed in a reform pilot.',
    'If internalized, the constraint''s effective suppression is higher than the structural measure suggests: responders carry the ritual with them after exit, and reform requires identity change rather than only rule change.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(responder_suppression_mechanism, conceptual, 'Structural vs internalized suppression for the responder seat.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(preparedness_persistence__husk_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(prep_tr_t0, preparedness_persistence__husk_reading, theater_ratio, 0, 0.34).
narrative_ontology:measurement(prep_tr_t5, preparedness_persistence__husk_reading, theater_ratio, 5, 0.42).
narrative_ontology:measurement(prep_tr_t10, preparedness_persistence__husk_reading, theater_ratio, 10, 0.5).
narrative_ontology:measurement(prep_tr_t15, preparedness_persistence__husk_reading, theater_ratio, 15, 0.58).
narrative_ontology:measurement(prep_tr_t20, preparedness_persistence__husk_reading, theater_ratio, 20, 0.65).
narrative_ontology:measurement(prep_tr_t25, preparedness_persistence__husk_reading, theater_ratio, 25, 0.7).
narrative_ontology:measurement(prep_tr_t30, preparedness_persistence__husk_reading, theater_ratio, 30, 0.74).

% Extraction over time
narrative_ontology:measurement(prep_be_t0, preparedness_persistence__husk_reading, base_extractiveness, 0, 0.4).
narrative_ontology:measurement(prep_be_t5, preparedness_persistence__husk_reading, base_extractiveness, 5, 0.46).
narrative_ontology:measurement(prep_be_t10, preparedness_persistence__husk_reading, base_extractiveness, 10, 0.51).
narrative_ontology:measurement(prep_be_t15, preparedness_persistence__husk_reading, base_extractiveness, 15, 0.56).
narrative_ontology:measurement(prep_be_t20, preparedness_persistence__husk_reading, base_extractiveness, 20, 0.6).
narrative_ontology:measurement(prep_be_t25, preparedness_persistence__husk_reading, base_extractiveness, 25, 0.63).
narrative_ontology:measurement(prep_be_t30, preparedness_persistence__husk_reading, base_extractiveness, 30, 0.66).

% Suppression requirement over time
narrative_ontology:measurement(prep_su_t0, preparedness_persistence__husk_reading, suppression_requirement, 0, 0.28).
narrative_ontology:measurement(prep_su_t5, preparedness_persistence__husk_reading, suppression_requirement, 5, 0.32).
narrative_ontology:measurement(prep_su_t10, preparedness_persistence__husk_reading, suppression_requirement, 10, 0.36).
narrative_ontology:measurement(prep_su_t15, preparedness_persistence__husk_reading, suppression_requirement, 15, 0.41).
narrative_ontology:measurement(prep_su_t20, preparedness_persistence__husk_reading, suppression_requirement, 20, 0.45).
narrative_ontology:measurement(prep_su_t25, preparedness_persistence__husk_reading, suppression_requirement, 25, 0.5).
narrative_ontology:measurement(prep_su_t30, preparedness_persistence__husk_reading, suppression_requirement, 30, 0.54).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(preparedness_persistence__husk_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(preparedness_persistence__husk_reading, preparedness_persistence__competence_reading).
narrative_ontology:affects_constraint(preparedness_persistence__husk_reading, preparedness_persistence__hybrid_reading).

% DUAL FORMULATION NOTE:
% This story is one member of the preparedness_persistence constraint family. Per the epsilon-invariance principle the three readings are separate constraints, not one constraint with a measurement parameter: competence_reading authors extractiveness for the standing arrangement as capability-maintaining practice (low), husk_reading authors it for the same arrangement as memorial form (high), hybrid_reading authors it for a stratified arrangement. Each has its own beneficiary/victim structure and its own stakeholder surface; they are linked rather than merged.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

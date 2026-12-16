% ============================================================================
% CONSTRAINT STORY: preparedness_persistence__competence_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_preparedness_persistence__competence_reading, []).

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
    narrative_ontology:coordination_type/2,
    constraint_indexing:constraint_classification/3,
    narrative_ontology:constraint_stakeholder/7,
    narrative_ontology:stakeholder_secondary_role/3,
    narrative_ontology:disappearance_verdict/2,
    narrative_ontology:founding_problem_status/2,
    narrative_ontology:stakeholder_gain_flow/2,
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
 *   constraint_id: preparedness_persistence__competence_reading
 *   human_readable: Exercised Preparedness Knowledge (Competence Reading)
 *   domain: disaster_preparedness/institutional_memory
 *
 * SUMMARY:
 *   A regional emergency-management system runs a two-decade exercise and
 *   inspection cycle: tabletop exercises, full-scale drills, unannounced
 *   inspections of shelters, hospitals, and utility facilities, and
 *   after-action reviews feeding a corrective-action tracker. Under this
 *   reading the cycle is live exercised knowledge: procedures are rehearsed
 *   under stress, interagency communication is practiced, latent equipment
 *   defects are surfaced, and response competence is carried across personnel
 *   turnover by practice rather than by documents alone. The constraint is
 *   CLAIMED as coordination with low extraction; the authored metrics
 *   describe a mostly functional regime whose costs are modest and whose
 *   theater share rises mildly as the program matures. The claim/metric gap
 *   is deliberate: the engine measures the divergence, and neither value is
 *   tuned to the other.
 *
 * KEY AGENTS:
 *   - emergency_management_agency: Exercise-program administrator (institutional/constrained) -- sets the cycle, owns corrective actions, gains legitimacy from demonstrated readiness
 *   - frontline_responders: Primary participants and competence beneficiaries (organized/constrained) -- trade shifts and fatigue for practiced skill
 *   - critical_infrastructure_operators: Participating beneficiaries (organized/constrained) -- bear test shutdowns, gain verified restoration procedures
 *   - at_risk_residents: Protected beneficiaries (powerless/constrained) -- bear residual risk, are not at the planning table
 *   - safety_inspectorate: Verification authority (institutional/constrained) -- samples compliance and issues findings
 *   - under_resourced_volunteer_units: Excluded (powerless/constrained) -- cannot afford participation, absent from scenario design
 *   - disaster_resilience_researchers: Analytical observers (analytical/analytical) -- test transfer from exercise to incident performance
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(preparedness_persistence__competence_reading, 0.2).
domain_priors:suppression_score(preparedness_persistence__competence_reading, 0.18).
domain_priors:theater_ratio(preparedness_persistence__competence_reading, 0.24).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(preparedness_persistence__competence_reading, extractiveness, 0.2).
narrative_ontology:constraint_metric(preparedness_persistence__competence_reading, suppression_requirement, 0.18).
narrative_ontology:constraint_metric(preparedness_persistence__competence_reading, theater_ratio, 0.24).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(preparedness_persistence__competence_reading, accessibility_collapse, 0.35).
narrative_ontology:constraint_metric(preparedness_persistence__competence_reading, resistance, 0.3).

% --- Constraint claim ---
narrative_ontology:constraint_claim(preparedness_persistence__competence_reading, rope).
narrative_ontology:human_readable(preparedness_persistence__competence_reading, "Exercised Preparedness Knowledge (Competence Reading)").
narrative_ontology:topic_domain(preparedness_persistence__competence_reading, "disaster_preparedness/institutional_memory").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(preparedness_persistence__competence_reading, '018493e9-562f-4fee-b4a2-b772172aea52').
narrative_ontology:cs_kernel_codification('018493e9-562f-4fee-b4a2-b772172aea52', formalized).
narrative_ontology:cs_authority_grounding('018493e9-562f-4fee-b4a2-b772172aea52', practice).
narrative_ontology:cs_interpretation_layer_present('018493e9-562f-4fee-b4a2-b772172aea52').
narrative_ontology:cs_reading_relation('018493e9-562f-4fee-b4a2-b772172aea52', preparedness_persistence__husk_reading, coexists_with).
narrative_ontology:cs_reading_relation('018493e9-562f-4fee-b4a2-b772172aea52', preparedness_persistence__hybrid_reading, coexists_with).
narrative_ontology:cs_axiom('018493e9-562f-4fee-b4a2-b772172aea52', foundational, exercised_performance_carries_preparedness_knowledge).
narrative_ontology:cs_axiom_status(exercised_performance_carries_preparedness_knowledge, holdable).
narrative_ontology:cs_axiom_grounding('018493e9-562f-4fee-b4a2-b772172aea52', exercised_performance_carries_preparedness_knowledge, empirically_contingent).
narrative_ontology:cs_axiom('018493e9-562f-4fee-b4a2-b772172aea52', secondary, inspection_evidence_tracks_operational_capability).
narrative_ontology:cs_axiom_status(inspection_evidence_tracks_operational_capability, holdable).
narrative_ontology:cs_axiom_grounding('018493e9-562f-4fee-b4a2-b772172aea52', inspection_evidence_tracks_operational_capability, instrumental).
narrative_ontology:cs_created_at('018493e9-562f-4fee-b4a2-b772172aea52', '').
narrative_ontology:cs_kernel_id(preparedness_persistence__competence_reading, preparedness_persistence).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(preparedness_persistence__competence_reading, emergency_management_agency).
narrative_ontology:constraint_beneficiary(preparedness_persistence__competence_reading, frontline_responders).
narrative_ontology:constraint_beneficiary(preparedness_persistence__competence_reading, critical_infrastructure_operators).
narrative_ontology:constraint_beneficiary(preparedness_persistence__competence_reading, at_risk_residents).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(preparedness_persistence__competence_reading, frontline_responders).
narrative_ontology:constraint_victim(preparedness_persistence__competence_reading, critical_infrastructure_operators).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Runs the regional exercise and inspection cycle: selects scenarios, schedules tabletop and full-scale drills, chairs after-action reviews, and owns the corrective-action tracker. Its standing depends on demonstrated readiness, and it absorbs blame when an incident exposes a gap the cycle missed. It could restructure the program, but the statutory mission and the region's exposure do not go away.
narrative_ontology:constraint_stakeholder(preparedness_persistence__competence_reading, emergency_management_agency, agenda_setter,
    institutional, generational, constrained, regional).

% Fire, EMS, police, and public-works crews who staff the drills and inspections. They give up shifts and absorb fatigue to rehearse roles, communication, and equipment handling, and they leave with skills that matter in a real incident. Participation is a professional duty; leaving the profession is the only real exit, and the competence travels with them if they go.
narrative_ontology:constraint_stakeholder(preparedness_persistence__competence_reading, frontline_responders, beneficiary,
    organized, biographical, constrained, local).
narrative_ontology:stakeholder_secondary_role(preparedness_persistence__competence_reading, frontline_responders, payer).

% Utility, water, transit, and hospital engineers who test restoration procedures under exercise conditions and submit to inspections of generators, fuel, and backup systems. They bear the cost of test shutdowns and documentation, and they get verified procedures and surfaced defects in return. Their participation is conditioned by regulatory requirements and by the operational value they see.
narrative_ontology:constraint_stakeholder(preparedness_persistence__competence_reading, critical_infrastructure_operators, beneficiary,
    organized, generational, constrained, regional).
narrative_ontology:stakeholder_secondary_role(preparedness_persistence__competence_reading, critical_infrastructure_operators, payer).

% People who live in the exposed areas and never sit at the exercise-planning table. The readiness of the response system arrives to them as protection they cannot inspect, and as residual risk they cannot opt out of. Moving is a partial exit at best; the hazard follows the geography.
narrative_ontology:constraint_stakeholder(preparedness_persistence__competence_reading, at_risk_residents, beneficiary,
    powerless, biographical, constrained, local).

% Conducts unannounced inspections of shelters, hospitals, and utility facilities against code and standards. Its findings can force corrective action, and its evidence is only as good as what it samples. It is audited in turn, and its relationship to the exercising agencies is both adversarial and shared in purpose.
narrative_ontology:constraint_stakeholder(preparedness_persistence__competence_reading, safety_inspectorate, agenda_setter,
    institutional, generational, constrained, national).

% Small volunteer emergency units that cannot afford the staff time or equipment to join the regional exercise program. They would raise concerns about scenarios that assume resources they lack, but they are not in the planning room. Their exclusion means their real constraints are modeled thinly or not at all.
narrative_ontology:constraint_stakeholder(preparedness_persistence__competence_reading, under_resourced_volunteer_units, excluded,
    powerless, biographical, constrained, local).

% Academic and after-action analysts who study exercise records and incident outcomes to test whether exercised capabilities transfer. They do not run the program and do not bear its costs; their evidence is what can corroborate or challenge claims of maintained readiness from outside the agencies.
narrative_ontology:constraint_stakeholder(preparedness_persistence__competence_reading, disaster_resilience_researchers, observer,
    analytical, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(preparedness_persistence__competence_reading, diffuse).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains shared operational knowledge across agencies and across personnel turnover: common procedures, role clarity, radio and information protocols, and equipment familiarity are exercised together so that a multi-actor response can act coherently under stress.
% TRANSFER_FUNCTION: Moves time, attention, and agency budget into exercised capability, and moves discovered defects back into corrected procedures and equipment. The labor of responders and operators flows in; a more reliable response flows out to residents and patients.
% ABSENT_VOICES: Residents of the most exposed neighborhoods, volunteer units too small to afford participation, and future incident victims are not in the exercise-planning room. They would object to scenario selection that flatters the exercising agencies and to inspections that verify documentation rather than function.
% DISAPPEARANCE_RATIONALE: Without the exercise and inspection cycle, interagency procedures would drift, equipment defects would be found only in incidents, and turnover would erase tacit knowledge. Learning would relocate to incident after-action reviews, which are slower, costlier, and written in lives. Agencies, responders, and residents who depend on practiced coordination would reorganize around that slower loop.
% FOUNDING_PROBLEM: Multi-actor emergency response is low-frequency and high-consequence: agencies rarely face the full event, personnel turn over, and procedures that look adequate on paper fail under stress. The exercise and inspection cycle was built to compress learning before the real incident and to test coordination and equipment under controlled conditions.
% FOUNDING_PROBLEM_CORROBORATION: Corroborated outside the exercising agencies by statutory audit offices, by independent resilience researchers, and by incident after-action reports that reproduce findings first surfaced in exercises -- communication failures, generator failures, missing interoperable equipment. No party in the record attests that the founding problem is dead.
narrative_ontology:disappearance_verdict(preparedness_persistence__competence_reading, world_rearranges).
narrative_ontology:founding_problem_status(preparedness_persistence__competence_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(preparedness_persistence__competence_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(preparedness_persistence__competence_reading, 'none', 1).
narrative_ontology:epsilon_provenance(preparedness_persistence__competence_reading, 0.2, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(preparedness_persistence__competence_reading_tests).
:- end_tests(preparedness_persistence__competence_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is low (0.20 at the end of the interval): responders and operators contribute time and agencies contribute budget, but most of that cost is the price of the coordination itself and is offset for participants by the competence they gain. Suppression is low (0.18): participation is partly mandated through accreditation and statutory inspection, yet the regime does not rest on closing exits or suppressing alternatives. Theater is low but nonzero (0.24): tabletop-heavy cycles and compliance paperwork are real, and the series rises after t=12 as the program matures into an accreditation routine. Accessibility collapse is moderate (0.35): a regulated agency cannot easily substitute for exercising, while unregulated actors can learn from real incidents instead. Resistance (0.30) reflects drill fatigue and skepticism among participants. All three tracked series share one time grid (t = 0, 4, 8, 12, 16, 20) so every metric is authored at every examined point.
 *
 * PERSPECTIVAL GAP:
 *   From the agency's seat the cycle is a managed program whose value shows up as closed corrective actions; from the responders' seat the same cycle is a mix of genuine skill maintenance and uncompensated extra duty; from the residents' seat it is an unverifiable promise of protection. The inspectorate sees sampled compliance where the agency sees a readiness system, and the excluded volunteer units see assumptions about resources they do not have. The engine computes per-seat divergence from the structural data; the authored claim does not adjudicate it.
 *
 * DIRECTIONALITY LOGIC:
 *   The emergency-management agency administers the cycle and derives standing from demonstrated readiness, placing it near the beneficiary end, tempered by its exposure to blame when an incident exposes a gap. Responders and infrastructure operators bear the exercise burden but are the main competence beneficiaries, so they sit near the symmetric point, shifted toward the beneficiary side by skill and safety gains. At-risk residents are full beneficiaries who bear residual risk without participating; their directionality sits closest to the beneficiary end. The inspectorate is mixed: it enforces standards on the regulated while serving the same readiness function for the protected. Excluded volunteer units are outside the exchange rather than targeted by it.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem is live: multi-actor response still fails in the ways exercises model, and turnover keeps erasing tacit knowledge. The theater ratio stays well below the substitution threshold, so the program is not a shell; the corrective-action tracker is the operational test that separates maintained function from memorial form. If findings stopped changing procedures, the husk reading would gain force and the constraint would drift toward a piton-like state. The classification therefore rests on evidence of learning, not on the mere existence of drills.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location_competence_vs_husk,
    'This story is one reading of the preparedness_persistence kernel; where is the competence/husk disagreement structurally located -- in the knowledge content of exercises, in the evidential validity of inspections, or in the retention interval between practice and incident?',
    'Component-level measurement: compare exercise-identified capabilities against incident performance records, and audit inspection findings against independently observed equipment condition.',
    'If the disagreement is located in inspection validity, the coordination value is overstated; if in retention, the competence reading holds only for recently exercised skills. A sibling reading would reassign the same practices: husk_reading would raise theater_ratio and treat the form as memorial, hybrid_reading would split the practices by component.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location_competence_vs_husk, conceptual, 'Where the kernel''s competence/husk disagreement is located.').

omega_variable(
    exercise_to_incident_transfer,
    'Do capabilities demonstrated in drills and inspections transfer to performance in actual incidents?',
    'Paired after-action analysis matching exercise findings and mastered procedures to incident performance in the same agencies, plus skill-retention studies across the interval between practice and event.',
    'Weak transfer would shift this constraint toward the husk account of practice as memorial; strong transfer corroborates that practice maintains readiness.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(exercise_to_incident_transfer, empirical, 'Whether exercised competence predicts incident performance.').

omega_variable(
    inspection_construct_validity,
    'Do inspections measure operational capability or documentation compliance?',
    'Blind comparison of inspection scores against unannounced functional tests and equipment condition audits.',
    'If inspections mostly measure paperwork, the evidential basis of the competence reading narrows to drills; if they track capability, the reading''s scope widens.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(inspection_construct_validity, empirical, 'Whether inspection evidence is capability evidence.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(preparedness_persistence__competence_reading, 0, 20).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(prep_tr_t0, preparedness_persistence__competence_reading, theater_ratio, 0, 0.32).
narrative_ontology:measurement(prep_tr_t4, preparedness_persistence__competence_reading, theater_ratio, 4, 0.25).
narrative_ontology:measurement(prep_tr_t8, preparedness_persistence__competence_reading, theater_ratio, 8, 0.18).
narrative_ontology:measurement(prep_tr_t12, preparedness_persistence__competence_reading, theater_ratio, 12, 0.16).
narrative_ontology:measurement(prep_tr_t16, preparedness_persistence__competence_reading, theater_ratio, 16, 0.2).
narrative_ontology:measurement(prep_tr_t20, preparedness_persistence__competence_reading, theater_ratio, 20, 0.24).

% Extraction over time
narrative_ontology:measurement(prep_be_t0, preparedness_persistence__competence_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(prep_be_t4, preparedness_persistence__competence_reading, base_extractiveness, 4, 0.27).
narrative_ontology:measurement(prep_be_t8, preparedness_persistence__competence_reading, base_extractiveness, 8, 0.23).
narrative_ontology:measurement(prep_be_t12, preparedness_persistence__competence_reading, base_extractiveness, 12, 0.2).
narrative_ontology:measurement(prep_be_t16, preparedness_persistence__competence_reading, base_extractiveness, 16, 0.19).
narrative_ontology:measurement(prep_be_t20, preparedness_persistence__competence_reading, base_extractiveness, 20, 0.2).

% Suppression requirement over time
narrative_ontology:measurement(prep_su_t0, preparedness_persistence__competence_reading, suppression_requirement, 0, 0.08).
narrative_ontology:measurement(prep_su_t4, preparedness_persistence__competence_reading, suppression_requirement, 4, 0.11).
narrative_ontology:measurement(prep_su_t8, preparedness_persistence__competence_reading, suppression_requirement, 8, 0.14).
narrative_ontology:measurement(prep_su_t12, preparedness_persistence__competence_reading, suppression_requirement, 12, 0.17).
narrative_ontology:measurement(prep_su_t16, preparedness_persistence__competence_reading, suppression_requirement, 16, 0.18).
narrative_ontology:measurement(prep_su_t20, preparedness_persistence__competence_reading, suppression_requirement, 20, 0.18).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(preparedness_persistence__competence_reading, information_standard).

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

% ============================================================================
% CONSTRAINT STORY: competence_retention_exercise__near_miss_as_bridge
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-25
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_competence_retention_exercise__near_miss_as_bridge, []).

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
 *   constraint_id: competence_retention_exercise__near_miss_as_bridge
 *   human_readable: Near-Miss-to-Simulator Competence Bridge
 *   domain: safety/organizational learning
 *
 * SUMMARY:
 *   A commercial aviation operator, a hospital anesthesia service, and a
 *   nuclear control room maintain catastrophe-avoidance competence the same
 *   way: recurrent simulator exercise keeps procedure fluent, while near-miss
 *   reports decide what the simulator should rehearse next. A crew that
 *   nearly loses separation on approach files a report; human-factors staff
 *   classify it; instructors rewrite the scenario; every crew in the fleet
 *   flies the rewritten scenario at the next recurrent check. Nothing
 *   catastrophic has to happen for the training to change. The arrangement is
 *   presented as a pure learning loop, and it does distribute real hazard
 *   knowledge. It also moves work and exposure onto the people who report and
 *   train, while the organizations that hold the certificate convert the
 *   resulting data into compliance evidence and liability protection, and the
 *   training and insurance industries convert it into revenue and risk
 *   pricing.
 *
 * KEY AGENTS:
 *   - line_operators: primary target (moderate/constrained) - report, train, and are re-examined on scenarios derived from their own events
 *   - operator_organizations: primary beneficiary and agenda setter (institutional/constrained) - hold the certificate and the scenario library
 *   - regulatory_safety_authorities: agenda setter (institutional/constrained) - mandate reporting, approve programs, define validated content
 *   - simulator_training_providers: beneficiary (organized/mobile) - sell fidelity and content as integration requirements rise
 *   - liability_insurers: beneficiary (institutional/mobile) - price risk from the training record
 *   - patients_and_passengers: beneficiary without exit (powerless/trapped) - receive the safety margin and cannot verify it
 *   - contract_maintenance_workers: secondary target (powerless/trapped) - feed the pipeline through an unprotected channel
 *   - catastrophe_victim_families: excluded voice (moderate/constrained) - contest the sufficiency of near-miss sampling
 *   - accident_investigation_bodies: analytical observer (institutional/analytical) - external test of whether the bridge carries weight
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(competence_retention_exercise__near_miss_as_bridge, 0.5).
domain_priors:suppression_score(competence_retention_exercise__near_miss_as_bridge, 0.58).
domain_priors:theater_ratio(competence_retention_exercise__near_miss_as_bridge, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(competence_retention_exercise__near_miss_as_bridge, extractiveness, 0.5).
narrative_ontology:constraint_metric(competence_retention_exercise__near_miss_as_bridge, suppression_requirement, 0.58).
narrative_ontology:constraint_metric(competence_retention_exercise__near_miss_as_bridge, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(competence_retention_exercise__near_miss_as_bridge, accessibility_collapse, 0.35).
narrative_ontology:constraint_metric(competence_retention_exercise__near_miss_as_bridge, resistance, 0.5).

% --- Constraint claim ---
narrative_ontology:constraint_claim(competence_retention_exercise__near_miss_as_bridge, tangled_rope).
narrative_ontology:human_readable(competence_retention_exercise__near_miss_as_bridge, "Near-Miss-to-Simulator Competence Bridge").
narrative_ontology:topic_domain(competence_retention_exercise__near_miss_as_bridge, "safety/organizational learning").

domain_priors:requires_active_enforcement(competence_retention_exercise__near_miss_as_bridge).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(competence_retention_exercise__near_miss_as_bridge, '68196244-75b4-4d23-9f8d-3dc1df5fa6f0').
narrative_ontology:cs_kernel_codification('68196244-75b4-4d23-9f8d-3dc1df5fa6f0', distributed).
narrative_ontology:cs_authority_grounding('68196244-75b4-4d23-9f8d-3dc1df5fa6f0', expertise).
narrative_ontology:cs_interpretation_layer_present('68196244-75b4-4d23-9f8d-3dc1df5fa6f0').
narrative_ontology:cs_reading_relation('68196244-75b4-4d23-9f8d-3dc1df5fa6f0', competence_retention_exercise__catastrophe_as_necessary, forecloses).
narrative_ontology:cs_reading_relation('68196244-75b4-4d23-9f8d-3dc1df5fa6f0', competence_retention_exercise__simulation_as_sufficient, influences).
narrative_ontology:cs_axiom('68196244-75b4-4d23-9f8d-3dc1df5fa6f0', foundational, near_miss_feedback_validates_simulation_content).
narrative_ontology:cs_axiom_status(near_miss_feedback_validates_simulation_content, holdable).
narrative_ontology:cs_axiom_grounding('68196244-75b4-4d23-9f8d-3dc1df5fa6f0', near_miss_feedback_validates_simulation_content, empirically_contingent).
narrative_ontology:cs_axiom('68196244-75b4-4d23-9f8d-3dc1df5fa6f0', foundational, hybrid_exercise_no_single_source_sufficient).
narrative_ontology:cs_axiom_status(hybrid_exercise_no_single_source_sufficient, holdable).
narrative_ontology:cs_axiom_grounding('68196244-75b4-4d23-9f8d-3dc1df5fa6f0', hybrid_exercise_no_single_source_sufficient, empirically_contingent).
narrative_ontology:cs_axiom('68196244-75b4-4d23-9f8d-3dc1df5fa6f0', secondary, catastrophe_not_required_for_scenario_revision).
narrative_ontology:cs_axiom_status(catastrophe_not_required_for_scenario_revision, holdable).
narrative_ontology:cs_axiom_grounding('68196244-75b4-4d23-9f8d-3dc1df5fa6f0', catastrophe_not_required_for_scenario_revision, empirically_contingent).
narrative_ontology:cs_reference_frame('68196244-75b4-4d23-9f8d-3dc1df5fa6f0', hybrid_feedback_competence_maintenance).
narrative_ontology:cs_drift_state('68196244-75b4-4d23-9f8d-3dc1df5fa6f0', mandated_safety_management_systems_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('68196244-75b4-4d23-9f8d-3dc1df5fa6f0', '').
narrative_ontology:cs_kernel_id(competence_retention_exercise__near_miss_as_bridge, competence_retention_exercise).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(competence_retention_exercise__near_miss_as_bridge, operator_organizations).
narrative_ontology:constraint_beneficiary(competence_retention_exercise__near_miss_as_bridge, simulator_training_providers).
narrative_ontology:constraint_beneficiary(competence_retention_exercise__near_miss_as_bridge, liability_insurers).
narrative_ontology:constraint_beneficiary(competence_retention_exercise__near_miss_as_bridge, patients_and_passengers).
narrative_ontology:constraint_victim(competence_retention_exercise__near_miss_as_bridge, line_operators).
narrative_ontology:constraint_victim(competence_retention_exercise__near_miss_as_bridge, contract_maintenance_workers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(competence_retention_exercise__near_miss_as_bridge, line_operators).
narrative_ontology:constraint_vindicates(competence_retention_exercise__near_miss_as_bridge, non_punitive_reporting_principle).
narrative_ontology:constraint_vindicates(competence_retention_exercise__near_miss_as_bridge, human_factors_scenario_validation).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Flight crews, anesthesiologists, and control-room operators whose recurrent simulator scenarios are rewritten from near-miss reports. They give up training days, file the reports, sit through investigation interviews, and are re-examined on scenarios derived from their own and their colleagues' events. The exercise keeps their skill current and also certifies them; a failed check ends the career. They can leave the profession but not the exercise system while they practise.
narrative_ontology:constraint_stakeholder(competence_retention_exercise__near_miss_as_bridge, line_operators, payer,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(competence_retention_exercise__near_miss_as_bridge, line_operators, beneficiary).

% Airlines, hospital systems, and plant operators that run the reporting system and the simulator program and hold the certificate. Near-miss reports arrive as hazard intelligence they did not have to pay to generate; simulator hours convert into compliance evidence and liability protection. They sit where scenarios are approved and hold the budget that decides whether a report becomes a scenario or a filed document. They cannot opt out of the mandate, but they control how deeply each report is investigated.
narrative_ontology:constraint_stakeholder(competence_retention_exercise__near_miss_as_bridge, operator_organizations, agenda_setter,
    institutional, generational, constrained, national).

% Certification and rulemaking bodies that mandate reporting systems, approve training programs, and define what counts as validated scenario content. They grant or withhold reporting immunity and adjudicate disclosure disputes. Their authority depends on the program staying credible, and their staffing is set by budget processes far from the simulator bay.
narrative_ontology:constraint_stakeholder(competence_retention_exercise__near_miss_as_bridge, regulatory_safety_authorities, agenda_setter,
    institutional, generational, constrained, national).

% Full-flight simulator manufacturers, scenario content vendors, and training centers. Each mandated integration of real-world data into scenarios raises the fidelity and content requirement they can sell. They run no reporting system and carry none of the reporter's exposure; they collect contract revenue from operators and regulators.
narrative_ontology:constraint_stakeholder(competence_retention_exercise__near_miss_as_bridge, simulator_training_providers, beneficiary,
    organized, biographical, mobile, national).

% Underwriters of hull, liability, and professional policies. Documented near-miss integration lowers the risk they price and supplies evidence for premiums and exclusions. They neither report events nor fly the scenarios; they read the training record and set terms.
narrative_ontology:constraint_stakeholder(competence_retention_exercise__near_miss_as_bridge, liability_insurers, beneficiary,
    institutional, generational, mobile, global).

% The public exposed to the operators' competence. They receive the safety margin the loop produces and have no way to verify it, no seat at the scenario-design table, and no practical exit once they are on the aircraft or in the operating theatre. Their only signal is an outcome they cannot attribute to any cause.
narrative_ontology:constraint_stakeholder(competence_retention_exercise__near_miss_as_bridge, patients_and_passengers, beneficiary,
    powerless, immediate, trapped, regional).

% Contract mechanics and technicians whose errors often appear in the same event chain but whose reports flow through a different, less protected channel. They carry comparable exposure with weaker immunity, have no simulator seat, and work on shorter horizons; a report that names them can end the contract. They feed the data pipeline without entering the training it produces.
narrative_ontology:constraint_stakeholder(competence_retention_exercise__near_miss_as_bridge, contract_maintenance_workers, payer,
    powerless, biographical, trapped, local).

% Relatives of people lost in accidents who argue in inquiries and in public that near-miss sampling systematically misses what only a catastrophe reveals. They attend hearings and read final reports, but they are absent when scenario libraries are approved or when an event is classified as non-consequential.
narrative_ontology:constraint_stakeholder(competence_retention_exercise__near_miss_as_bridge, catastrophe_victim_families, excluded,
    moderate, generational, constrained, national).

% Independent boards that reconstruct events after they happen and regularly find precursors which were reported and never integrated. They read both the reports and the scenario libraries, and their dockets are the main external test of whether the bridge carries weight.
narrative_ontology:constraint_stakeholder(competence_retention_exercise__near_miss_as_bridge, accident_investigation_bodies, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(competence_retention_exercise__near_miss_as_bridge, operator_organizations).
narrative_ontology:fixing_cost_class(competence_retention_exercise__near_miss_as_bridge, cheap).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Converts rare hazard experience into shared practice: one crew's near-miss becomes many crews' simulated scenario, procedure revision, or checklist item, so hazard knowledge propagates through an organization faster than the hazard itself recurs.
% TRANSFER_FUNCTION: Moves time, attention, and blame exposure from line crews and contract workers (who report and train) into a hazard database and scenario library held by operators, and from there into certificate standing and insurance terms held by organizations and underwriters; a share of the resulting safety margin reaches passengers.
% ABSENT_VOICES: Contract maintenance crews, whose reports enter a less protected channel and who are never in the simulator population, and families of catastrophe victims, who argue that near-miss sampling underweights the catastrophic signal; neither is present when scenario libraries are approved. Unreported near-misses have no voice at all.
% DISAPPEARANCE_RATIONALE: If the near-miss-to-simulator loop vanished overnight, training would revert to instructor-authored scenarios and procedure rehearsal, and operators would lose the cheapest external check on their scenario content. Regulators would have to rebuild a compliance basis, and most operators would probably keep a private version of the loop because the hazard intelligence is genuinely valuable. The rearrangement is real but not catastrophic: simulation continues, less tethered to what actually happens.
% FOUNDING_PROBLEM: Catastrophe-avoidance competence must be maintained in domains where catastrophes are too rare to learn from directly, and simulator scenarios written from instructor experience alone drift away from the hazards that actually occur.
% FOUNDING_PROBLEM_CORROBORATION: Investigation reports that cite reported-but-unintegrated precursors corroborate the problem from outside the benefiting parties, as does human-factors research on scenario validity. The operator organizations' own attestation is not relied on: they benefit from being seen to have solved it.
narrative_ontology:disappearance_verdict(competence_retention_exercise__near_miss_as_bridge, world_rearranges).
narrative_ontology:founding_problem_status(competence_retention_exercise__near_miss_as_bridge, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(competence_retention_exercise__near_miss_as_bridge, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(competence_retention_exercise__near_miss_as_bridge, 'none', 1).
narrative_ontology:epsilon_provenance(competence_retention_exercise__near_miss_as_bridge, 0.5, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(competence_retention_exercise__near_miss_as_bridge_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(competence_retention_exercise__near_miss_as_bridge, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(competence_retention_exercise__near_miss_as_bridge_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.50 at interval end) rather than low because the loop's inputs are other people's time and blame exposure, and moderate rather than high because the hazard knowledge it distributes is genuine and cheap to reproduce. Suppression (0.58) exceeds extractiveness because participation is effectively compulsory for practitioners: reporting is nominally voluntary, but a discovered non-report is worse than a filed one, and simulator failure ends careers. Theater (0.45) rises across the interval as safety-management systems made the program's documentation a compliance object: reporting rates and culture-survey scores became the measured output while the report-to-scenario trace stayed unaudited. Accessibility collapse is low (0.35) because alternatives - instructor-authored scenarios, apprenticeship, reactive post-accident learning - remain available and are still practiced in parts of the industry. Resistance (0.50) is real and mostly expressed as under-reporting rather than open refusal. The temporal series share one six-point grid; suppression_requirement is authored because the enforcement machinery genuinely changed over the interval (mandatory safety management systems, tightened simulator qualification standards).
 *
 * PERSPECTIVAL GAP:
 *   From the agenda-setter seat the loop is a coordination success: reports arrive, scenarios update, certificates renew. From the line-operator seat the same loop reads as an evaluation system that returns their own reports to them as tests. From the contract maintenance seat it is a pipeline they feed but cannot enter. From the passenger seat it is invisible. The engine computes these divergences from the declared power, exit, and role data; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Operator organizations, simulator providers, insurers, and the public are declared beneficiaries: they collect hazard intelligence, revenue, priced risk, and safety margin. Line operators and contract maintenance workers are declared victims: they supply reports and training hours and carry the exposure. The public is a beneficiary of a different kind - powerless and trapped - so its derived directionality sits nearer the target end than the institutional beneficiaries despite collecting the safety margin, because it has neither exit nor verification. Contract workers sit nearer the full-target end than line operators: comparable exposure, weaker immunity, shorter employment horizon.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether the near-miss bridge is a working hybrid, a pure extraction mechanism dressed as learning, or a function atrophied into paperwork. The evidence for tangled rope over piton is that the report-to-scenario trace is nonzero and scenarios genuinely change; the evidence against pure rope is that cost and benefit land on different seats and that the loop requires active enforcement (immunity rules, mandates, simulator certification) rather than voluntary participation. The piton risk is real and is recorded in the theater ratio and the integration omega: if the trace rate fell to zero while dashboards kept updating, the constraint would be a piton with an extraction history. The classification also blocks the opposite mislabel: calling it a snare because reporters bear costs would ignore that the distributed hazard knowledge is a genuine collective good the payers also consume as practitioners.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where does the disagreement between this reading and its siblings actually sit: in whether simulation exercises competence, in whether near-misses are representative of catastrophe precursors, or in whether catastrophe is uniquely revisionary?',
    'Compare scenario revisions traceable to near-miss reports against instructor-authored revisions and post-catastrophe revisions, measuring retention of the revised behavior at subsequent simulator checks.',
    'If near-miss-derived revisions perform no better than instructor-authored ones, this reading collapses toward simulation_as_sufficient; if only post-catastrophe revisions durably change behavior, it collapses toward catastrophe_as_necessary.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, empirical, 'One reading of kernel competence_retention_exercise; records where the sibling disagreement is structural.').

omega_variable(
    near_miss_representativeness,
    'Do reported near-misses sample the same causal distribution as catastrophes, or are they biased toward the survivable subset?',
    'Compare precursor classifications from near-miss reports against accident investigation findings over matched operations, and measure how often an accident precursor had already been reported.',
    'If reported near-misses are systematically unrepresentative, the bridge carries a biased signal and scenario libraries inherit the bias; the sufficiency claim weakens even where integration is real.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(near_miss_representativeness, empirical, 'Whether near-miss data is representative feedback or a survivorship-biased sample.').

omega_variable(
    underreporting_mechanism,
    'Is under-reporting driven by structural retaliation risk or by internalized professional identity and self-blame?',
    'Post-immunity reporting trajectories in organizations that have adopted fully non-punitive rules: if reporting stays flat, the suppression is internalized and travels with the reporter after formal protection is granted.',
    'If internalized, measured suppression understates effective suppression and immunity reform alone will not feed the bridge; the fix must also address culture and identity.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(underreporting_mechanism, empirical, 'Structural versus internalized suppression in the reporting pipeline.').

omega_variable(
    scenario_integration_theater,
    'Do filed reports actually become scenario content, or does the program satisfy its metrics with dashboards and safety-culture surveys?',
    'Audit the trace from a sample of reports to scenario library changes and simulator session content, and compare report-to-revision rates across operators with similar reporting volumes.',
    'A low trace rate would raise the theater reading and move the constraint toward inertia where the function has atrophied but the paperwork persists.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(scenario_integration_theater, empirical, 'Whether the report-to-scenario pipeline is functional or performative.').

omega_variable(
    sufficiency_referent,
    'Is ''sufficient'' a claim about validating simulator content, about acquiring competence, or about retaining it over a career?',
    'Conceptual analysis separating validation, acquisition, and retention, then checking which of the three the available evidence actually addresses.',
    'If near-misses validate content but do not sustain retention, this reading''s claim is narrower than its statement suggests and each sibling may hold a different part of the truth.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(sufficiency_referent, conceptual, 'Which question ''sufficient'' is answering.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(competence_retention_exercise__near_miss_as_bridge, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(comp_tr_t0, competence_retention_exercise__near_miss_as_bridge, theater_ratio, 0, 0.15).
narrative_ontology:measurement(comp_tr_t6, competence_retention_exercise__near_miss_as_bridge, theater_ratio, 6, 0.22).
narrative_ontology:measurement(comp_tr_t12, competence_retention_exercise__near_miss_as_bridge, theater_ratio, 12, 0.28).
narrative_ontology:measurement(comp_tr_t18, competence_retention_exercise__near_miss_as_bridge, theater_ratio, 18, 0.34).
narrative_ontology:measurement(comp_tr_t24, competence_retention_exercise__near_miss_as_bridge, theater_ratio, 24, 0.4).
narrative_ontology:measurement(comp_tr_t30, competence_retention_exercise__near_miss_as_bridge, theater_ratio, 30, 0.45).

% Extraction over time
narrative_ontology:measurement(comp_be_t0, competence_retention_exercise__near_miss_as_bridge, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(comp_be_t6, competence_retention_exercise__near_miss_as_bridge, base_extractiveness, 6, 0.34).
narrative_ontology:measurement(comp_be_t12, competence_retention_exercise__near_miss_as_bridge, base_extractiveness, 12, 0.39).
narrative_ontology:measurement(comp_be_t18, competence_retention_exercise__near_miss_as_bridge, base_extractiveness, 18, 0.43).
narrative_ontology:measurement(comp_be_t24, competence_retention_exercise__near_miss_as_bridge, base_extractiveness, 24, 0.47).
narrative_ontology:measurement(comp_be_t30, competence_retention_exercise__near_miss_as_bridge, base_extractiveness, 30, 0.5).

% Suppression requirement over time
narrative_ontology:measurement(comp_su_t0, competence_retention_exercise__near_miss_as_bridge, suppression_requirement, 0, 0.38).
narrative_ontology:measurement(comp_su_t6, competence_retention_exercise__near_miss_as_bridge, suppression_requirement, 6, 0.43).
narrative_ontology:measurement(comp_su_t12, competence_retention_exercise__near_miss_as_bridge, suppression_requirement, 12, 0.48).
narrative_ontology:measurement(comp_su_t18, competence_retention_exercise__near_miss_as_bridge, suppression_requirement, 18, 0.52).
narrative_ontology:measurement(comp_su_t24, competence_retention_exercise__near_miss_as_bridge, suppression_requirement, 24, 0.55).
narrative_ontology:measurement(comp_su_t30, competence_retention_exercise__near_miss_as_bridge, suppression_requirement, 30, 0.58).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(competence_retention_exercise__near_miss_as_bridge, information_standard).
narrative_ontology:affects_constraint(competence_retention_exercise__near_miss_as_bridge, competence_retention_exercise__catastrophe_as_necessary).
narrative_ontology:affects_constraint(competence_retention_exercise__near_miss_as_bridge, competence_retention_exercise__simulation_as_sufficient).

% DUAL FORMULATION NOTE:
% The three readings of competence_retention_exercise are separate constraints because they answer differently where real-world signal enters competence maintenance: nowhere, only at the extreme, or at the near-miss. They share a kernel and a domain but have different beneficiary structures and different extractiveness: the catastrophe reading concentrates cost on those who suffer the event, the simulation reading on trainees, and this reading splits it between reporters and organizations. Per epsilon-invariance they are authored as separate stories linked by network edges.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

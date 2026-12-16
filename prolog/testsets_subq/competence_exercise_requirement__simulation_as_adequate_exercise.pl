% ============================================================================
% CONSTRAINT STORY: competence_exercise_requirement__simulation_as_adequate_exercise
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_competence_exercise_requirement__simulation_as_adequate_exercise, []).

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
 *   constraint_id: competence_exercise_requirement__simulation_as_adequate_exercise
 *   human_readable: Recurrent Competence Certification via High-Fidelity Simulation
 *   domain: safety_engineering/organizational_learning/high_reliability_organizations
 *
 * SUMMARY:
 *   A civil aviation authority mandates recurrent training and checking in
 *   qualified full-flight simulators as the mechanism by which pilots remain
 *   competent and licensed. The arrangement is presented as a safety system:
 *   rare, catastrophic events are rehearsed without risk, and debriefing is
 *   said to convert experience into competence. This story is one reading of
 *   the contested kernel competence_exercise_requirement:
 *   simulation_as_adequate_exercise. Under this reading, catastrophe-free
 *   decades and the certification record validate the arrangement, and
 *   regulatory compliance is sufficient evidence of competence. The metrics
 *   tell a more mixed story than the reading: real coordination value
 *   coexists with asymmetric cost incidence on crews and passengers and with
 *   rents accruing to training providers, device manufacturers and operators.
 *
 * KEY AGENTS:
 *   - line_pilots: Primary target (moderate/constrained) â undergo jeopardy checking, bear training time and cost, have their competence inferred from device performance
 *   - air_operators: Primary beneficiary (powerful/mobile) â substitute certified device hours for scarce aircraft time and satisfy currency obligations
 *   - simulator_training_providers: Primary beneficiary (institutional/mobile) â collect hours, instruction and device fees from the mandatory currency regime
 *   - simulator_device_manufacturers: Secondary beneficiary (institutional/mobile) â sell devices and the qualification updates that keep them certifiable
 *   - civil_aviation_authority: Agenda setter (institutional/constrained) â writes qualification standards, certifies devices, mandates cycles
 *   - check_airmen_instructors: Agenda setter (moderate/constrained) â administer the checks and interpret what counts as competent performance
 *   - accident_investigation_boards: Analytical observer (institutional/analytical) â reconstruct post-accident whether device-trained crews recognized what the device did not teach
 *   - flying_public: Excluded risk bearer (powerless/constrained) â carry residual risk of any fidelity gap with no seat at the adequacy determination
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(competence_exercise_requirement__simulation_as_adequate_exercise, 0.55).
domain_priors:suppression_score(competence_exercise_requirement__simulation_as_adequate_exercise, 0.5).
domain_priors:theater_ratio(competence_exercise_requirement__simulation_as_adequate_exercise, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(competence_exercise_requirement__simulation_as_adequate_exercise, extractiveness, 0.55).
narrative_ontology:constraint_metric(competence_exercise_requirement__simulation_as_adequate_exercise, suppression_requirement, 0.5).
narrative_ontology:constraint_metric(competence_exercise_requirement__simulation_as_adequate_exercise, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(competence_exercise_requirement__simulation_as_adequate_exercise, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(competence_exercise_requirement__simulation_as_adequate_exercise, resistance, 0.4).

% --- Constraint claim ---
narrative_ontology:constraint_claim(competence_exercise_requirement__simulation_as_adequate_exercise, tangled_rope).
narrative_ontology:human_readable(competence_exercise_requirement__simulation_as_adequate_exercise, "Recurrent Competence Certification via High-Fidelity Simulation").
narrative_ontology:topic_domain(competence_exercise_requirement__simulation_as_adequate_exercise, "safety_engineering/organizational_learning/high_reliability_organizations").

domain_priors:requires_active_enforcement(competence_exercise_requirement__simulation_as_adequate_exercise).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(competence_exercise_requirement__simulation_as_adequate_exercise, '8d99428c-c2c6-4379-b553-378bf02a4803').
narrative_ontology:cs_kernel_codification('8d99428c-c2c6-4379-b553-378bf02a4803', formalized).
narrative_ontology:cs_authority_grounding('8d99428c-c2c6-4379-b553-378bf02a4803', lineage).
narrative_ontology:cs_interpretation_layer_present('8d99428c-c2c6-4379-b553-378bf02a4803').
narrative_ontology:cs_reading_relation('8d99428c-c2c6-4379-b553-378bf02a4803', competence_exercise_requirement__catastrophe_as_necessary_anchor, forecloses).
narrative_ontology:cs_reading_relation('8d99428c-c2c6-4379-b553-378bf02a4803', competence_exercise_requirement__hybrid_dependency, influences).
narrative_ontology:cs_axiom('8d99428c-c2c6-4379-b553-378bf02a4803', foundational, high_fidelity_simulation_transfers_competence).
narrative_ontology:cs_axiom_status(high_fidelity_simulation_transfers_competence, holdable).
narrative_ontology:cs_axiom_grounding('8d99428c-c2c6-4379-b553-378bf02a4803', high_fidelity_simulation_transfers_competence, empirically_contingent).
narrative_ontology:cs_axiom('8d99428c-c2c6-4379-b553-378bf02a4803', secondary, certified_device_compliance_constitutes_currency).
narrative_ontology:cs_axiom_status(certified_device_compliance_constitutes_currency, holdable).
narrative_ontology:cs_axiom_grounding('8d99428c-c2c6-4379-b553-378bf02a4803', certified_device_compliance_constitutes_currency, conventional).
narrative_ontology:cs_reference_frame('8d99428c-c2c6-4379-b553-378bf02a4803', scheduled_synthetic_exercise_framework).
narrative_ontology:cs_drift_state('8d99428c-c2c6-4379-b553-378bf02a4803', post_upset_recovery_evidence_era, gap(axiom_overriding, substantial, true)).
narrative_ontology:cs_created_at('8d99428c-c2c6-4379-b553-378bf02a4803', '').
narrative_ontology:cs_kernel_id(competence_exercise_requirement__simulation_as_adequate_exercise, competence_exercise_requirement).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(competence_exercise_requirement__simulation_as_adequate_exercise, simulator_training_providers).
narrative_ontology:constraint_beneficiary(competence_exercise_requirement__simulation_as_adequate_exercise, air_operators).
narrative_ontology:constraint_victim(competence_exercise_requirement__simulation_as_adequate_exercise, line_pilots).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(competence_exercise_requirement__simulation_as_adequate_exercise, simulator_device_manufacturers).
narrative_ontology:constraint_victim(competence_exercise_requirement__simulation_as_adequate_exercise, air_operators).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Buy certified simulator hours instead of scarce aircraft time to keep crews current, meeting licensing obligations at a fraction of the cost of live flying. Training expenditure is real but is priced into fares and fleet economics, and the arrangement lets schedules run without grounding aircraft for practice. They can move training between providers and jurisdictions, and they capture the difference between what device-based currency costs and what a line-operations anchor would cost.
narrative_ontology:constraint_stakeholder(competence_exercise_requirement__simulation_as_adequate_exercise, air_operators, beneficiary,
    powerful, generational, mobile, global).
narrative_ontology:stakeholder_secondary_role(competence_exercise_requirement__simulation_as_adequate_exercise, air_operators, payer).

% Own and operate full-flight devices qualified to fixed levels, selling hours, instructor time and debriefing to operators and to individual crews. Revenue depends on recurrent cycles remaining mandatory and on the certification standard continuing to accept device time as the currency of competence. A shift toward real-world anchoring would strand tens of millions per device.
narrative_ontology:constraint_stakeholder(competence_exercise_requirement__simulation_as_adequate_exercise, simulator_training_providers, beneficiary,
    institutional, generational, mobile, global).

% Build and support the devices themselves, plus the data packages, visual systems and updates that keep a device at its qualification level. Each new standard for fidelity or scenario capability creates a new purchase cycle, and their commercial interest lies in the standard rising in complexity rather than in the adequacy question being settled against device training.
narrative_ontology:constraint_stakeholder(competence_exercise_requirement__simulation_as_adequate_exercise, simulator_device_manufacturers, beneficiary,
    institutional, generational, mobile, global).

% Sit the recurrent checks in the device, where a single graded session determines whether the licence stays valid and whether the career continues. Training is often unpaid or partly self-funded, the check is a jeopardy event that is hard to appeal, and their actual flying skill is inferred almost entirely from how they perform in the box. Some value the practice highly and would choose more of it; others would trade device hours for line time.
narrative_ontology:constraint_stakeholder(competence_exercise_requirement__simulation_as_adequate_exercise, line_pilots, payer,
    moderate, biographical, constrained, national).

% Administer the checks and sign the certificate, deciding in real time whether a performance counts as competent. They interpret the standard, run the debrief, and are themselves measured by pass rates and by whether a later accident implicates their judgment. They sit inside the gap between what the scripted profile covers and what the crew might actually face.
narrative_ontology:constraint_stakeholder(competence_exercise_requirement__simulation_as_adequate_exercise, check_airmen_instructors, agenda_setter,
    moderate, biographical, constrained, national).

% Writes the qualification standards, certifies devices and mandates recurrent cycles. Its rules descend from a long accident-driven lineage and are developed in close consultation with the operators and manufacturers they regulate. It is accountable when an accident exposes a gap, but it owns no device and bears little of the cost of the regime it requires.
narrative_ontology:constraint_stakeholder(competence_exercise_requirement__simulation_as_adequate_exercise, civil_aviation_authority, agenda_setter,
    institutional, generational, constrained, national).

% Reconstruct accidents after the fact and occasionally find that a crew certified competent in the device did not recognize the situation when it happened for real. Their recommendations feed the rule lineage slowly, and they see the failures that the adequacy determination would otherwise never meet.
narrative_ontology:constraint_stakeholder(competence_exercise_requirement__simulation_as_adequate_exercise, accident_investigation_boards, observer,
    institutional, generational, analytical, national).

% Bear the residual risk of any gap between what the device teaches and what the flight does. They have no seat in the adequacy determination, no access to training records, and the safety justification is stated on their behalf. Their only exit is not to fly.
narrative_ontology:constraint_stakeholder(competence_exercise_requirement__simulation_as_adequate_exercise, flying_public, excluded,
    powerless, biographical, constrained, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(competence_exercise_requirement__simulation_as_adequate_exercise, air_operators).
narrative_ontology:fixing_cost_class(competence_exercise_requirement__simulation_as_adequate_exercise, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains and certifies distributed procedural and crew-coordination competence in a domain where real failures are rare, catastrophic and unobservable in between, without exposing crews or the public to the risk of practicing on live flights. It also standardizes procedures and checklists across an industry and makes rare events repeatable and debriefable.
% TRANSFER_FUNCTION: Moves training hours, money and career risk from operators and crews into a certified device network, and moves the safety dividend from crews' preparation to passengers and operators. Operators convert licence obligations into purchased simulator hours; providers convert those hours into revenue; crews convert their time and jeopardy exposure into a certificate.
% ABSENT_VOICES: The flying public bears the residual risk of any fidelity gap but has no seat in the adequacy determination; low-seniority crew bear the sharpest consequences of a failed check but are represented only through their associations; accident investigators speak only after the fact. Critics inside the industry (human-factors researchers, upset-recovery advocates) are structurally outvoted by the operators and manufacturers who shape the standards.
% DISAPPEARANCE_RATIONALE: If the adequacy determination and the recurrent device regime vanished overnight, every pilot's currency would become undefined, operators would have to re-anchor training in aircraft and line operations within weeks, the training-center business would lose its captive demand, and regulators would lose the mechanism by which competence is certified at all. The world would not be unchanged; it would reorganize around a scarcer and more expensive way of exercising competence.
% FOUNDING_PROBLEM: How to keep competence in a high-consequence operation current and certified when the events that exercise it are rare, catastrophic and invisible between occurrences.
% FOUNDING_PROBLEM_CORROBORATION: Operators, training providers and the authority attest that the problem is live and adequately solved by device training, pointing to catastrophe-free decades. Accident investigators and independent human-factors researchers attest that the problem is live but not solved for surprise and startle conditions, citing accidents in which device-certified crews failed to recognize the situation. The flying public attests nothing, being absent from the record. No source outside the benefiting parties attests that the arrangement is adequate.
narrative_ontology:disappearance_verdict(competence_exercise_requirement__simulation_as_adequate_exercise, world_rearranges).
narrative_ontology:founding_problem_status(competence_exercise_requirement__simulation_as_adequate_exercise, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(competence_exercise_requirement__simulation_as_adequate_exercise, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(competence_exercise_requirement__simulation_as_adequate_exercise, 'none', 1).
narrative_ontology:epsilon_provenance(competence_exercise_requirement__simulation_as_adequate_exercise, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(competence_exercise_requirement__simulation_as_adequate_exercise_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(competence_exercise_requirement__simulation_as_adequate_exercise, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(competence_exercise_requirement__simulation_as_adequate_exercise_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The claim and the metrics are authored independently. The reading claims that simulation with debriefing is adequate exercise; the metrics record what the arrangement actually does. Extractiveness is 0.55 at the end of the interval because a real coordination service (repeatable, safe, standardized practice of rare procedures, crew coordination, debrief of visible errors) coexists with substantial asymmetric cost: crews absorb unpaid or partly self-funded training, jeopardy checking and career risk, while operators substitute cheap device hours for expensive line time and providers collect rents from a captive cycle. Suppression is 0.50 because the mechanism is not physical coercion but licence dependency: a failed check ends a career, and the standards that define the check are written with the regulated parties. Theater is 0.40: the debrief is the claimed active ingredient yet its quality is unmeasured and variable, and many sessions are scripted profiles that crews rehearse. Accessibility collapse is 0.45: alternatives (live aircraft practice, non-jeopardy audits, line operations) exist but are expensive and structurally discouraged. Resistance is 0.40: associations, researchers and upset-recovery advocates contest, and the authority has partially responded (evidence-based training, upset prevention and recovery training). The temporal series runs on a single shared grid (1995, 2001, 2007, 2013, 2019, 2025) for all three metrics. Rising extractiveness tracks provider consolidation, device capital costs and the shift of training burden to crews; rising theater tracks the proceduralization of debriefing; rising suppression tracks post-2001 licensing tightening and expanded checking. gain_flow names air_operators because the cost substitution between device and live flying is the seat where the structural gain lands, even though providers and manufacturers collect the monetary flow.
 *
 * PERSPECTIVAL GAP:
 *   From the agenda-setter seats (authority, check airmen) the arrangement is a safety system that works: catastrophe-free decades, standardized procedures, auditable records. From the operator seat it is a cheap and defensible way to meet an obligation. From the crew seat the same structure is a jeopardy regime: a single graded session in a box decides a career, and the box's fidelity is determined by people who never sit in it as a subject. From the public seat, which has no seat, the arrangement is a promise stated on its behalf. The engine computes these divergences from power, exit and role; the reading's claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Declared beneficiaries are air_operators and simulator_training_providers: they receive the arrangement's services and rents, and with mobile exits and powerful or institutional positions they sit near the beneficiary end. The declared victim is line_pilots: they pay in time, money and jeopardy exposure with constrained exit, since the licence is the career, so they sit near the target end. The flying public is not declared in the base arrays but bears residual risk with powerless standing and constrained exit, so its seat is target-leaning. Check airmen and the authority are neither declared beneficiaries nor victims: their exits are constrained and they bear accountability, so the derivation leaves them near symmetric with a lean toward the arrangement's continuation. No directionality overrides are authored: an override is keyed to a power atom and would move every institutional seat at once, which is wrong here, because the provider and authority seats differ structurally despite sharing a power atom.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate has not outlived its function: the founding problem of rare catastrophic events is still live, so this is not a resolved mandatrophy. There is partial atrophy in the certification apparatus: qualification levels and paperwork maintain themselves while the one claimed active ingredient, debrief quality, is unmeasured. The classification as a hybrid of genuine coordination and asymmetric transfer, rather than pure extraction, turns on whether the coordination service is real; the transfer-gap omega is what would move it toward pure extraction if resolved against the reading. Conversely, if transfer evidence holds for the surprise conditions that matter, the measured extraction is mostly the price of a real coordination service and the type would move toward pure coordination.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_underdetermination,
    'This constraint is one reading (simulation_as_adequate_exercise) of kernel competence_exercise_requirement. Is ''adequate'' a claim about transfer evidence, about regulatory certification, or about debrief-driven learning?',
    'Hold the kernel fixed and vary the reading: compare this story''s structural data with the catastrophe_as_necessary_anchor and hybrid_dependency readings. The disagreement is located at the sufficiency of transfer from synthetic to surprise conditions, not at whether simulation has any training value.',
    'If hybrid_dependency is correct, line-operations time is a necessary cost component, the victim set widens to include crews denied real-world exposure, and extractiveness rises; if catastrophe_as_necessary_anchor is correct, the certification apparatus is substantially a pure-extraction structure whose coordination story is cover.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_underdetermination, conceptual, 'Kernel-reading under-determination: where the sibling readings locate the disagreement.').

omega_variable(
    fidelity_transfer_gap,
    'Does high-fidelity simulation with debriefing transfer to the surprise and startle conditions in which catastrophic accidents actually occur?',
    'Upset-recovery transfer studies, line operations safety audit data, and accident reconstructions where crews had device training for the situation they failed to recognize.',
    'Limited transfer to surprise conditions would confirm the sibling readings and mean the public''s residual risk is materially higher than the adequacy determination implies.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(fidelity_transfer_gap, empirical, 'Whether the reading''s transfer premise holds for the conditions that matter most.').

omega_variable(
    catastrophe_free_validation,
    'Do catastrophe-free decades validate the adequacy reading, or are they explained by the forgiving base rate of the operation?',
    'Exposure-adjusted accident-rate analysis against training-regime changes across jurisdictions that adopted different amounts of device time.',
    'If the base rate explains the record, the validation argument is a survival artifact and the reading''s central evidence is circular.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(catastrophe_free_validation, empirical, 'Whether the absence of catastrophe is evidence of competence or of low exposure.').

omega_variable(
    cost_incidence,
    'Who actually bears recurrent training cost: operators, pilots, or the public?',
    'Payroll and contract data across jurisdictions; prevalence of self-funded type ratings and unpaid training days.',
    'If pilots bear it, the crew seat sits nearer the full-target end and the asymmetric-transfer account strengthens; if operators bear it and pass it to fares, it is nearer symmetric.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(cost_incidence, empirical, 'The incidence of training cost determines how target-like the crew seat is.').

omega_variable(
    debrief_quality_measurement,
    'Is the debrief the active ingredient the reading claims, and is it measured?',
    'Instructor-calibration studies, inter-rater reliability of debrief grading, and comparison of debriefed versus non-debriefed simulator hours.',
    'If debrief quality varies without measurement, part of the claimed adequacy is performative and theater_ratio is understated.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(debrief_quality_measurement, empirical, 'Whether the claimed mechanism of adequacy is measured at all.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(competence_exercise_requirement__simulation_as_adequate_exercise, 1995, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(comp_tr_t1995, competence_exercise_requirement__simulation_as_adequate_exercise, theater_ratio, 1995, 0.22).
narrative_ontology:measurement(comp_tr_t2001, competence_exercise_requirement__simulation_as_adequate_exercise, theater_ratio, 2001, 0.26).
narrative_ontology:measurement(comp_tr_t2007, competence_exercise_requirement__simulation_as_adequate_exercise, theater_ratio, 2007, 0.29).
narrative_ontology:measurement(comp_tr_t2013, competence_exercise_requirement__simulation_as_adequate_exercise, theater_ratio, 2013, 0.33).
narrative_ontology:measurement(comp_tr_t2019, competence_exercise_requirement__simulation_as_adequate_exercise, theater_ratio, 2019, 0.36).
narrative_ontology:measurement(comp_tr_t2025, competence_exercise_requirement__simulation_as_adequate_exercise, theater_ratio, 2025, 0.4).

% Extraction over time
narrative_ontology:measurement(comp_be_t1995, competence_exercise_requirement__simulation_as_adequate_exercise, base_extractiveness, 1995, 0.42).
narrative_ontology:measurement(comp_be_t2001, competence_exercise_requirement__simulation_as_adequate_exercise, base_extractiveness, 2001, 0.45).
narrative_ontology:measurement(comp_be_t2007, competence_exercise_requirement__simulation_as_adequate_exercise, base_extractiveness, 2007, 0.47).
narrative_ontology:measurement(comp_be_t2013, competence_exercise_requirement__simulation_as_adequate_exercise, base_extractiveness, 2013, 0.5).
narrative_ontology:measurement(comp_be_t2019, competence_exercise_requirement__simulation_as_adequate_exercise, base_extractiveness, 2019, 0.52).
narrative_ontology:measurement(comp_be_t2025, competence_exercise_requirement__simulation_as_adequate_exercise, base_extractiveness, 2025, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(comp_su_t1995, competence_exercise_requirement__simulation_as_adequate_exercise, suppression_requirement, 1995, 0.35).
narrative_ontology:measurement(comp_su_t2001, competence_exercise_requirement__simulation_as_adequate_exercise, suppression_requirement, 2001, 0.37).
narrative_ontology:measurement(comp_su_t2007, competence_exercise_requirement__simulation_as_adequate_exercise, suppression_requirement, 2007, 0.41).
narrative_ontology:measurement(comp_su_t2013, competence_exercise_requirement__simulation_as_adequate_exercise, suppression_requirement, 2013, 0.45).
narrative_ontology:measurement(comp_su_t2019, competence_exercise_requirement__simulation_as_adequate_exercise, suppression_requirement, 2019, 0.47).
narrative_ontology:measurement(comp_su_t2025, competence_exercise_requirement__simulation_as_adequate_exercise, suppression_requirement, 2025, 0.5).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(competence_exercise_requirement__simulation_as_adequate_exercise, identity_coordination).

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

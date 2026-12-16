% ============================================================================
% CONSTRAINT STORY: competence_occupation__simulation_sufficiency
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_competence_occupation__simulation_sufficiency, []).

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
 *   constraint_id: competence_occupation__simulation_sufficiency
 *   human_readable: Simulation Sufficiency Standard for Operator Competence
 *   domain: safety/organizational
 *
 * SUMMARY:
 *   This constraint is the simulation_sufficiency reading of the
 *   competence_occupation kernel: the standing arrangement in which recurrent
 *   simulator drills are accepted as sufficient exercise to occupy the
 *   competence kernel and prevent skill decay. The claim is one reading of a
 *   contested commitment, not the whole kernel: real_incident_necessity holds
 *   that only actual catastrophic incidents provide the authentic conditions,
 *   and hybrid_occupation holds that competence requires continuous
 *   multi-mechanism exercise without consensus on configuration. Under this
 *   reading the observable becomes drill compliance, skill decay is treated
 *   as a frequency/fidelity optimization problem, and the simulation industry
 *   is the primary beneficiary. The constraint is claimed as tangled rope: a
 *   genuine coordination function (safe, repeatable rehearsal of rare
 *   procedures) runs through the same structure that transfers training spend
 *   to vendors and certifies operators on records rather than readiness.
 *
 * KEY AGENTS:
 *   - certification_authorities: institutional agenda-setter (generational/constrained) â writes the evidence standard
 *   - simulation_training_vendors: organized beneficiary (generational/arbitrage) â captures the training spend
 *   - operator_employers: institutional beneficiary and payer (generational/constrained) â buys compliance and liability shield
 *   - licensed_operators: moderate target (biographical/identity_locked) â bears the drill burden and the license risk
 *   - fare_paying_public: powerless target (immediate/constrained) â bears residual risk without a seat
 *   - accident_investigators: institutional analytical observer (generational) â reads outcomes against the catalog
 *   - line_experience_crews: moderate excluded voice (biographical/constrained) â argues the unscripted part is missing
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(competence_occupation__simulation_sufficiency, 0.55).
domain_priors:suppression_score(competence_occupation__simulation_sufficiency, 0.45).
domain_priors:theater_ratio(competence_occupation__simulation_sufficiency, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(competence_occupation__simulation_sufficiency, extractiveness, 0.55).
narrative_ontology:constraint_metric(competence_occupation__simulation_sufficiency, suppression_requirement, 0.45).
narrative_ontology:constraint_metric(competence_occupation__simulation_sufficiency, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(competence_occupation__simulation_sufficiency, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(competence_occupation__simulation_sufficiency, resistance, 0.4).

% --- Constraint claim ---
narrative_ontology:constraint_claim(competence_occupation__simulation_sufficiency, tangled_rope).
narrative_ontology:human_readable(competence_occupation__simulation_sufficiency, "Simulation Sufficiency Standard for Operator Competence").
narrative_ontology:topic_domain(competence_occupation__simulation_sufficiency, "safety/organizational").

domain_priors:requires_active_enforcement(competence_occupation__simulation_sufficiency).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(competence_occupation__simulation_sufficiency, '16b2936f-99c1-485c-83b5-ca32a3b69aaf').
narrative_ontology:cs_kernel_codification('16b2936f-99c1-485c-83b5-ca32a3b69aaf', formalized).
narrative_ontology:cs_authority_grounding('16b2936f-99c1-485c-83b5-ca32a3b69aaf', expertise).
narrative_ontology:cs_interpretation_layer_present('16b2936f-99c1-485c-83b5-ca32a3b69aaf').
narrative_ontology:cs_reading_relation('16b2936f-99c1-485c-83b5-ca32a3b69aaf', competence_occupation__real_incident_necessity, forecloses).
narrative_ontology:cs_reading_relation('16b2936f-99c1-485c-83b5-ca32a3b69aaf', competence_occupation__hybrid_occupation, influences).
narrative_ontology:cs_axiom('16b2936f-99c1-485c-83b5-ca32a3b69aaf', foundational, simulated_exercise_preserves_operational_competence).
narrative_ontology:cs_axiom_status(simulated_exercise_preserves_operational_competence, holdable).
narrative_ontology:cs_axiom_grounding('16b2936f-99c1-485c-83b5-ca32a3b69aaf', simulated_exercise_preserves_operational_competence, empirically_contingent).
narrative_ontology:cs_axiom('16b2936f-99c1-485c-83b5-ca32a3b69aaf', foundational, rehearsal_without_real_consequence_is_ethically_required).
narrative_ontology:cs_axiom_status(rehearsal_without_real_consequence_is_ethically_required, holdable).
narrative_ontology:cs_axiom_grounding('16b2936f-99c1-485c-83b5-ca32a3b69aaf', rehearsal_without_real_consequence_is_ethically_required, deontological).
narrative_ontology:cs_axiom('16b2936f-99c1-485c-83b5-ca32a3b69aaf', secondary, frequency_and_fidelity_are_tunable_sufficiency_parameters).
narrative_ontology:cs_axiom_status(frequency_and_fidelity_are_tunable_sufficiency_parameters, holdable).
narrative_ontology:cs_axiom_grounding('16b2936f-99c1-485c-83b5-ca32a3b69aaf', frequency_and_fidelity_are_tunable_sufficiency_parameters, instrumental).
narrative_ontology:cs_reference_frame('16b2936f-99c1-485c-83b5-ca32a3b69aaf', simulation_evidence_sufficiency).
narrative_ontology:cs_drift_state('16b2936f-99c1-485c-83b5-ca32a3b69aaf', contemporary_transfer_review, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('16b2936f-99c1-485c-83b5-ca32a3b69aaf', '').
narrative_ontology:cs_kernel_id(competence_occupation__simulation_sufficiency, competence_occupation).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(competence_occupation__simulation_sufficiency, simulation_training_vendors).
narrative_ontology:constraint_beneficiary(competence_occupation__simulation_sufficiency, operator_employers).
narrative_ontology:constraint_victim(competence_occupation__simulation_sufficiency, licensed_operators).
narrative_ontology:constraint_victim(competence_occupation__simulation_sufficiency, fare_paying_public).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(competence_occupation__simulation_sufficiency, operator_employers).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Write and enforce the recurrent-training standards that define what counts as evidence of competence: hours in the box, scenario catalogs, instructor qualifications, record-keeping. They accept simulation as the scalable evidence base and are judged on the auditability of the record. Revising the sufficiency premise would expose them to liability and industry opposition, so the standards move mostly at the margins.
narrative_ontology:constraint_stakeholder(competence_occupation__simulation_sufficiency, certification_authorities, agenda_setter,
    institutional, generational, constrained, national).

% Build and sell full-mission simulators, scenario libraries, curricula, and instructor training, and sit on the standards committees that specify them. Every fidelity or frequency requirement is a product category. They capture the training spend and are the seat that most directly gains from treating the sufficiency question as settled.
narrative_ontology:constraint_stakeholder(competence_occupation__simulation_sufficiency, simulation_training_vendors, beneficiary,
    organized, generational, arbitrage, global).

% Run or contract the training departments, fund the drills, and release crews from productive duty to attend. They get documented compliance, liability shielding, and a defensible answer after an accident. They also carry the cost of hours and simulators, which is why they prefer the cheapest configuration the standard allows.
narrative_ontology:constraint_stakeholder(competence_occupation__simulation_sufficiency, operator_employers, beneficiary,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(competence_occupation__simulation_sufficiency, operator_employers, payer).

% Attend recurrent drills on their own time or on shift rotation, are graded in the box, and hold their livelihood on the record. The license is fused with who they are, so the drill is not only a cost but a verdict on identity. They know which scenarios are rehearsed and which failures are unscripted, and have little standing to say the two differ.
narrative_ontology:constraint_stakeholder(competence_occupation__simulation_sufficiency, licensed_operators, payer,
    moderate, biographical, identity_locked, regional).

% Passengers and patients whose safety depends on whether the drill record means competence or only compliance. They never see the scenarios, cannot audit the gap, and absorb the residual risk if the sufficiency premise is wrong. Their only representation is the regulator's record.
narrative_ontology:constraint_stakeholder(competence_occupation__simulation_sufficiency, fare_paying_public, payer,
    powerless, immediate, constrained, national).

% Read wreckage and transcripts after the fact and ask whether the crew's training covered what happened. They see the cases where the drill was passed and the event still outran the scenario catalog. Their findings feed back into standards slowly and mostly as recommendations.
narrative_ontology:constraint_stakeholder(competence_occupation__simulation_sufficiency, accident_investigators, observer,
    institutional, generational, analytical, national).

% Operators who have been through real emergencies argue that surprise, degraded instrumentation, and fear are the parts training omits. They are not on the standards committees and their testimony is discounted as anecdote. Seated where the standard is written, they would demand real-incident exposure or at least unscripted failure drills.
narrative_ontology:constraint_stakeholder(competence_occupation__simulation_sufficiency, line_experience_crews, excluded,
    moderate, biographical, constrained, regional).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(competence_occupation__simulation_sufficiency, simulation_training_vendors).
narrative_ontology:fixing_cost_class(competence_occupation__simulation_sufficiency, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a safe, repeatable, ethically permissible way to rehearse rare, high-consequence procedures and to produce standardized evidence of competence across large operator populations without waiting for real emergencies.
% TRANSFER_FUNCTION: Moves training money from operators and employers to simulator manufacturers and training providers; moves operator time and attention into drill hours; converts the public's safety interest into a documented compliance record.
% ABSENT_VOICES: Passengers and patients never sit where scenarios are designed; crews who have lived through real events argue that surprise, degraded instrumentation, and fear are omitted, but are discounted as anecdote; simulator instructors see the performance gap daily and have no authority over standards.
% DISAPPEARANCE_RATIONALE: Certification would lose its scalable evidence base, recurrent training would revert to logbook hours and line checks, the simulator industry would lose its principal revenue stream, and every operator license would need a different basis.
% FOUNDING_PROBLEM: How to maintain and certify competence for rare, high-consequence operations without exposing people, patients, or assets to the real thing.
% FOUNDING_PROBLEM_CORROBORATION: Certification authorities and simulation vendors attest the founding problem is solved enough to proceed; accident investigation boards (NTSB, CSB, and their peers), line crews who have worked real events, and the human-factors transfer literature attest that it remains live and that the arrangement documents competence more reliably than it sustains it. The vendors sit inside the benefiting set; the investigators and the public-risk researchers do not.
narrative_ontology:disappearance_verdict(competence_occupation__simulation_sufficiency, world_rearranges).
narrative_ontology:founding_problem_status(competence_occupation__simulation_sufficiency, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(competence_occupation__simulation_sufficiency, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(competence_occupation__simulation_sufficiency, 'none', 1).
narrative_ontology:epsilon_provenance(competence_occupation__simulation_sufficiency, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(competence_occupation__simulation_sufficiency_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(competence_occupation__simulation_sufficiency, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(competence_occupation__simulation_sufficiency_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is moderate-high (0.55 at the end of the interval) because the drill requirement converts operator time and employer budget into simulator and curriculum purchases while the sufficiency premise shields the transfer from challenge. Suppression is lower (0.45) than in a pure extraction: the requirement is enforced through license currency rather than physical coercion, and operators largely accept the drills as legitimate. Theater is substantial (0.45): scenario catalogs, instructor sign-offs, and hours records maintain the appearance of coverage for events the drills do not simulate. The three tracked series share one time grid, so each point is authored for every metric; the trajectory models a standard that hardened (more mandated hours, more fidelity requirements, more documentation) while the sufficiency question remained open. identity_coordination is declared as the coordination type because the drill record constitutes professional membership; the FNL gaming risk (identity narrative as cover for extraction) is exactly what the metrics are meant to expose rather than excuse.
 *
 * PERSPECTIVAL GAP:
 *   From the certification seat and the vendor seat the arrangement is coordination: a shared evidence standard that lets a whole industry trust competence it cannot directly observe. From the operator seat the same structure is a recurring verdict on identity, paid in hours, with exit blocked by the license. From the public seat it is a promise they cannot audit. The engine computes these seats separately from power, exit, and role; the claimed type does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   Vendors are beneficiaries with arbitrage-grade mobility: they can redeploy capital across jurisdictions and product lines, so d sits near the beneficiary end. Employers collect liability protection while funding the drills; their constrained exit keeps them near the middle. Operators are the clearest targets: identity-locked exit, biographical horizon, and a cost stream that never terminates, so d sits near the target end. The public is a diffuse target: powerless and constrained, but with an immediate horizon and no seat in scenario design.
 *
 * MANDATROPHY ANALYSIS:
 *   The arrangement's mandate was to prevent skill decay at rare events; what it now produces most reliably is a record that decay was not observed. The classification problem is that this is not yet a piton: a party (the simulation industry, and the certification apparatus it supplies) profits from keeping the sufficiency premise, so the theater is maintained rather than merely inertial. Tangled rope captures both facts: the coordination is real, the extraction is real, and they run through the same drills. If the transfer evidence showed the coordination component atrophied entirely, the constraint would compute as a snare; if the vendors' capture dissolved and only documentation remained, it would compute as a piton.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_competence_occupation,
    'This constraint is one reading of the competence_occupation kernel; what would the sibling readings change structurally?',
    'Compile this reading against competence_occupation__real_incident_necessity and competence_occupation__hybrid_occupation: the same drill record is read as sufficient evidence here, as insufficient authenticity there, and as one component of a multi-mechanism regime in the third.',
    'Under real_incident_necessity the victim set widens to include falsely certified operators and the public, and the extraction is a structural blind spot rather than vendor capture; under hybrid_occupation this constraint becomes a component whose extractiveness must be measured against the whole regime. The classification of this reading stands only if the sufficiency premise holds.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_competence_occupation, conceptual, 'Committer structure: this is the simulation_sufficiency reading of the competence_occupation kernel.').

omega_variable(
    transfer_validity_gap,
    'Does performance in a simulator predict performance in the operational environment, especially for rare, high-stakes events?',
    'Prospective transfer studies, line-operation data, and accident analysis comparing crews'' drill history to event outcomes; the existing human-factors literature on part-task versus full-mission transfer.',
    'If transfer is weak for unscripted events, the sufficiency premise fails and the arrangement computes as extraction under a compliance cover rather than coordination; if transfer holds, the measured extraction is closer to the price of a genuine coordination function.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(transfer_validity_gap, empirical, 'Whether simulated competence transfers to operational competence.').

omega_variable(
    frequency_fidelity_sufficiency,
    'Is skill decay solvable by tuning drill frequency and fidelity, or is there a residual component that only real consequence addresses?',
    'Dose-response studies of recurrent training intervals and simulator fidelity against retention measures; comparison of crews with real-event exposure to matched crews without.',
    'If frequency and fidelity can be optimized to close the gap, this reading is a coordination standard with fixable parameters; if not, the reading has outlived its transition and the kernel is occupied only by real-incident exposure.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(frequency_fidelity_sufficiency, empirical, 'Whether decay is a parameter problem or an irreducible gap.').

omega_variable(
    observable_construct_collapse,
    'When training compliance becomes the observable, how much of the measured competence is the construct and how much is the record?',
    'Audit studies pairing drill scores with blind operational assessments; natural experiments where a certification authority introduced unscripted surprise scenarios and scores dropped.',
    'High divergence between drill grade and operational readiness would move the theater ratio toward the piton range and shift gain_flow from the vendors to the certification apparatus; low divergence would support the reading''s own framing.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(observable_construct_collapse, empirical, 'Goodhart drift between the competence construct and the compliance record.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(competence_occupation__simulation_sufficiency, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(comp_tr_t0, competence_occupation__simulation_sufficiency, theater_ratio, 0, 0.2).
narrative_ontology:measurement(comp_tr_t6, competence_occupation__simulation_sufficiency, theater_ratio, 6, 0.26).
narrative_ontology:measurement(comp_tr_t12, competence_occupation__simulation_sufficiency, theater_ratio, 12, 0.32).
narrative_ontology:measurement(comp_tr_t18, competence_occupation__simulation_sufficiency, theater_ratio, 18, 0.38).
narrative_ontology:measurement(comp_tr_t24, competence_occupation__simulation_sufficiency, theater_ratio, 24, 0.42).
narrative_ontology:measurement(comp_tr_t30, competence_occupation__simulation_sufficiency, theater_ratio, 30, 0.45).

% Extraction over time
narrative_ontology:measurement(comp_be_t0, competence_occupation__simulation_sufficiency, base_extractiveness, 0, 0.38).
narrative_ontology:measurement(comp_be_t6, competence_occupation__simulation_sufficiency, base_extractiveness, 6, 0.43).
narrative_ontology:measurement(comp_be_t12, competence_occupation__simulation_sufficiency, base_extractiveness, 12, 0.47).
narrative_ontology:measurement(comp_be_t18, competence_occupation__simulation_sufficiency, base_extractiveness, 18, 0.5).
narrative_ontology:measurement(comp_be_t24, competence_occupation__simulation_sufficiency, base_extractiveness, 24, 0.53).
narrative_ontology:measurement(comp_be_t30, competence_occupation__simulation_sufficiency, base_extractiveness, 30, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(comp_su_t0, competence_occupation__simulation_sufficiency, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(comp_su_t6, competence_occupation__simulation_sufficiency, suppression_requirement, 6, 0.34).
narrative_ontology:measurement(comp_su_t12, competence_occupation__simulation_sufficiency, suppression_requirement, 12, 0.38).
narrative_ontology:measurement(comp_su_t18, competence_occupation__simulation_sufficiency, suppression_requirement, 18, 0.41).
narrative_ontology:measurement(comp_su_t24, competence_occupation__simulation_sufficiency, suppression_requirement, 24, 0.43).
narrative_ontology:measurement(comp_su_t30, competence_occupation__simulation_sufficiency, suppression_requirement, 30, 0.45).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(competence_occupation__simulation_sufficiency, identity_coordination).
narrative_ontology:affects_constraint(competence_occupation__simulation_sufficiency, competence_occupation__real_incident_necessity).
narrative_ontology:affects_constraint(competence_occupation__simulation_sufficiency, competence_occupation__hybrid_occupation).

% DUAL FORMULATION NOTE:
% One of three readings of the competence_occupation kernel. This reading treats the drill record as sufficient evidence; real_incident_necessity treats it as insufficient authenticity; hybrid_occupation treats it as one component of a multi-mechanism regime. They share the referent (the standing competence-maintenance arrangement) but author different extractiveness because they read its sufficiency differently.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

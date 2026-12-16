% ============================================================================
% CONSTRAINT STORY: competence_exercise_validity__continuous_refresh_hybrid
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-25
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_competence_exercise_validity__continuous_refresh_hybrid, []).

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
 *   constraint_id: competence_exercise_validity__continuous_refresh_hybrid
 *   human_readable: Mandatory Recurrent Simulator Training and Checking Regime (continuous-refresh reading)
 *   domain: safety_engineering/organizational_learning
 *
 * SUMMARY:
 *   A civil aviation authority requires every crew member flying for hire to
 *   demonstrate recurrent competence in approved simulation devices at fixed
 *   intervals, with the result recorded against a licensing record. The
 *   requirement is presented as a safety measure and it is one: procedures
 *   and crew coordination do decay without practice, and the evidence
 *   supports continuity of exercise rather than one-time validation. Yet the
 *   same structure moves real value. It decides who pays for the sharpening,
 *   who leaves the profession when a check goes badly, and whose revenue
 *   depends on the syllabus staying mandatory. This story is one reading of
 *   the contested kernel competence_exercise_validity: the
 *   continuous_refresh_hybrid reading, holding that simulation is necessary
 *   but not sufficient, that retention is process-dependent rather than
 *   state-validated, and that the safety record evidences the value of
 *   continuous exercise without establishing that simulation equals
 *   catastrophe. The reading does not deny that the arrangement coordinates;
 *   it locates the coordination and the extraction in one mechanism.
 *
 * KEY AGENTS:
 *   - aviation_regulator: agenda setter (institutional/mobile) â specifies and enforces recurrent checking; the only seat with real option to change the standard
 *   - airline_operators: beneficiary (institutional/mobile) â receive a continuously validated crew force and reduced liability exposure
 *   - simulator_training_centers: beneficiary (organized/mobile) â capture approved-syllabus revenue set by mandate rather than preference
 *   - aviation_insurers: beneficiary (organized/mobile) â price risk off a documented currency record they do not pay for
 *   - flying_public: beneficiary (powerless/trapped) â receive the safety product with no ability to inspect or select on it
 *   - line_pilots: payer with secondary beneficiary role (moderate/constrained) â bear training labor, fees, and career jeopardy, and also genuinely benefit from the exercise
 *   - junior_first_officers: payer (powerless/trapped) â bear the highest cost with the least seniority and no discretion over the standard
 *   - check_airmen_instructors: agenda setter (moderate/constrained) â administer the checks at working level; their authority depends on the standard staying credible
 *   - flight_crew_associations: excluded (organized/constrained) â negotiate cost and duty time but are not seated where validity is defined
 *   - accident_investigation_boards: analytical observer (institutional/analytical) â produce the only evidence that independently tests transfer
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(competence_exercise_validity__continuous_refresh_hybrid, 0.42).
domain_priors:suppression_score(competence_exercise_validity__continuous_refresh_hybrid, 0.46).
domain_priors:theater_ratio(competence_exercise_validity__continuous_refresh_hybrid, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(competence_exercise_validity__continuous_refresh_hybrid, extractiveness, 0.42).
narrative_ontology:constraint_metric(competence_exercise_validity__continuous_refresh_hybrid, suppression_requirement, 0.46).
narrative_ontology:constraint_metric(competence_exercise_validity__continuous_refresh_hybrid, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(competence_exercise_validity__continuous_refresh_hybrid, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(competence_exercise_validity__continuous_refresh_hybrid, resistance, 0.35).

% --- Constraint claim ---
narrative_ontology:constraint_claim(competence_exercise_validity__continuous_refresh_hybrid, tangled_rope).
narrative_ontology:human_readable(competence_exercise_validity__continuous_refresh_hybrid, "Mandatory Recurrent Simulator Training and Checking Regime (continuous-refresh reading)").
narrative_ontology:topic_domain(competence_exercise_validity__continuous_refresh_hybrid, "safety_engineering/organizational_learning").

domain_priors:requires_active_enforcement(competence_exercise_validity__continuous_refresh_hybrid).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(competence_exercise_validity__continuous_refresh_hybrid, '2ab4c2dd-ccf3-4ac2-acf0-2c6866a8221a').
narrative_ontology:cs_kernel_codification('2ab4c2dd-ccf3-4ac2-acf0-2c6866a8221a', formalized).
narrative_ontology:cs_authority_grounding('2ab4c2dd-ccf3-4ac2-acf0-2c6866a8221a', expertise).
narrative_ontology:cs_interpretation_layer_present('2ab4c2dd-ccf3-4ac2-acf0-2c6866a8221a').
narrative_ontology:cs_reading_relation('2ab4c2dd-ccf3-4ac2-acf0-2c6866a8221a', competence_exercise_validity__simulation_as_proxy, coexists_with).
narrative_ontology:cs_reading_relation('2ab4c2dd-ccf3-4ac2-acf0-2c6866a8221a', competence_exercise_validity__real_catastrophe_only, forecloses).
narrative_ontology:cs_axiom('2ab4c2dd-ccf3-4ac2-acf0-2c6866a8221a', foundational, retention_is_process_not_state).
narrative_ontology:cs_axiom_status(retention_is_process_not_state, holdable).
narrative_ontology:cs_axiom_grounding('2ab4c2dd-ccf3-4ac2-acf0-2c6866a8221a', retention_is_process_not_state, empirically_contingent).
narrative_ontology:cs_axiom('2ab4c2dd-ccf3-4ac2-acf0-2c6866a8221a', foundational, simulation_necessary_but_not_sufficient).
narrative_ontology:cs_axiom_status(simulation_necessary_but_not_sufficient, holdable).
narrative_ontology:cs_axiom_grounding('2ab4c2dd-ccf3-4ac2-acf0-2c6866a8221a', simulation_necessary_but_not_sufficient, empirically_contingent).
narrative_ontology:cs_axiom('2ab4c2dd-ccf3-4ac2-acf0-2c6866a8221a', secondary, safety_record_evidences_exercise_value_not_equivalence).
narrative_ontology:cs_axiom_status(safety_record_evidences_exercise_value_not_equivalence, holdable).
narrative_ontology:cs_axiom_grounding('2ab4c2dd-ccf3-4ac2-acf0-2c6866a8221a', safety_record_evidences_exercise_value_not_equivalence, instrumental).
narrative_ontology:cs_reference_frame('2ab4c2dd-ccf3-4ac2-acf0-2c6866a8221a', competence_as_maintained_process).
narrative_ontology:cs_drift_state('2ab4c2dd-ccf3-4ac2-acf0-2c6866a8221a', contemporary_evidence_based_training_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('2ab4c2dd-ccf3-4ac2-acf0-2c6866a8221a', '').
narrative_ontology:cs_kernel_id(competence_exercise_validity__continuous_refresh_hybrid, competence_exercise_validity).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(competence_exercise_validity__continuous_refresh_hybrid, airline_operators).
narrative_ontology:constraint_beneficiary(competence_exercise_validity__continuous_refresh_hybrid, simulator_training_centers).
narrative_ontology:constraint_beneficiary(competence_exercise_validity__continuous_refresh_hybrid, aviation_insurers).
narrative_ontology:constraint_beneficiary(competence_exercise_validity__continuous_refresh_hybrid, flying_public).
narrative_ontology:constraint_victim(competence_exercise_validity__continuous_refresh_hybrid, line_pilots).
narrative_ontology:constraint_victim(competence_exercise_validity__continuous_refresh_hybrid, junior_first_officers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(competence_exercise_validity__continuous_refresh_hybrid, line_pilots).
narrative_ontology:constraint_vindicates(competence_exercise_validity__continuous_refresh_hybrid, skill_decay_absent_practice).
narrative_ontology:constraint_vindicates(competence_exercise_validity__continuous_refresh_hybrid, procedure_standardization_value).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Writes and enforces the recurrent training and checking requirements, approves syllabi and devices, and audits the records that airlines and insurers rely on. Its authority rests on operational and engineering evidence, and it can revise the standard at will, which is why it is the one seat with genuine option to change the arrangement. It answers to accident investigators and legislative oversight, not to the crews it checks.
narrative_ontology:constraint_stakeholder(competence_exercise_validity__continuous_refresh_hybrid, aviation_regulator, agenda_setter,
    institutional, generational, mobile, national).

% Receive a crew force whose currency is continuously attested by an external check system, and whose training labor is substantially funded or scheduled by the crews themselves in many jurisdictions. Their liability exposure and insurance terms improve with the documented record. They can outsource training, relocate, or lobby the standard, so they carry little of what they benefit from.
narrative_ontology:constraint_stakeholder(competence_exercise_validity__continuous_refresh_hybrid, airline_operators, beneficiary,
    institutional, generational, mobile, global).

% Sell simulator hours, instructor time, and approved-syllabus courses that exist because the check is mandatory. Demand is set by regulation rather than by customer preference, and the customer (the pilot or the airline) cannot substitute a cheaper equivalent. They hold concentrated commercial interest in the frequency and specificity of the requirement.
narrative_ontology:constraint_stakeholder(competence_exercise_validity__continuous_refresh_hybrid, simulator_training_centers, beneficiary,
    organized, biographical, mobile, regional).

% Price hull and liability risk off the training record the regime produces. They do not pay for the training but they consume its output as an underwriting input, and they would reprice quickly if the mandate disappeared. Their interest is in the record's existence and auditability more than in its pedagogical content.
narrative_ontology:constraint_stakeholder(competence_exercise_validity__continuous_refresh_hybrid, aviation_insurers, beneficiary,
    organized, biographical, mobile, global).

% Ride behind crews whose competence they cannot observe, inspect, or select on. They receive the safety product and have no seat where its validity is defined, no way to distinguish a genuine exercise from a documented one, and no exit from the aggregate risk except not flying. Their benefit is real and their influence is nil.
narrative_ontology:constraint_stakeholder(competence_exercise_validity__continuous_refresh_hybrid, flying_public, beneficiary,
    powerless, immediate, trapped, global).

% Attend recurrent training and checks on a fixed calendar, often on days off, sometimes at personal cost for travel or for types not funded by the employer. A failed check is an employment event, not a neutral measurement. They also genuinely benefit: the exercise keeps their own skills alive. Leaving the arrangement means abandoning a seniority-based career, so exit is constrained rather than absent.
narrative_ontology:constraint_stakeholder(competence_exercise_validity__continuous_refresh_hybrid, line_pilots, payer,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(competence_exercise_validity__continuous_refresh_hybrid, line_pilots, beneficiary).

% Carry type-rating and recurrent-training debt, hold no seniority, and are most exposed to a check failure ending a probationary career. They exercise the same competence as the captain next to them but bear a disproportionate share of the cost and virtually none of the discretion over the standard. Their alternatives are exit the industry or accept the terms.
narrative_ontology:constraint_stakeholder(competence_exercise_validity__continuous_refresh_hybrid, junior_first_officers, payer,
    powerless, biographical, trapped, national).

% Administer the checks and sign the record. They are the working-level interpreters of the standard, deciding in practice what counts as demonstrated competence. Their livelihood depends on the standard remaining credible, and they are accountable both to the regulator who delegates the authority and to the crews who contest their judgment.
narrative_ontology:constraint_stakeholder(competence_exercise_validity__continuous_refresh_hybrid, check_airmen_instructors, agenda_setter,
    moderate, biographical, constrained, national).

% Negotiate pay, duty time, and who bears training cost, and would have a great deal to say about whether check failures should function as discipline. They are not seated where exercise validity is defined: the technical standard is set by the regulator with manufacturer and operator input. They are in the conversation about the bill and out of it on the question of what counts as competence.
narrative_ontology:constraint_stakeholder(competence_exercise_validity__continuous_refresh_hybrid, flight_crew_associations, excluded,
    organized, biographical, constrained, national).

% Read wreckage, recorders, and crew histories, and produce the only independent evidence that tests whether simulated exercise transfers to real events. They are seated after the fact, with no power to set the standard in advance, but their findings are the one input the benefiting seats cannot author themselves.
narrative_ontology:constraint_stakeholder(competence_exercise_validity__continuous_refresh_hybrid, accident_investigation_boards, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(competence_exercise_validity__continuous_refresh_hybrid, airline_operators).
narrative_ontology:fixing_cost_class(competence_exercise_validity__continuous_refresh_hybrid, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Keeps a large, distributed workforce's procedural and decision competence alive across long intervals in which the events it exists for almost never occur, and standardizes procedures and crew coordination so that crews assembled from different backgrounds can operate as a team under stress. Without some such mechanism, currency is measured by hours flown rather than by competence demonstrated.
% TRANSFER_FUNCTION: Moves training labor, simulator fees, and career risk from pilots toward airlines, insurers, and training providers, in exchange for a documented currency record that satisfies regulators, courts, and underwriters. What flows back to the pilot is exercised skill and a license; what flows out is time, money, and the residual jeopardy of the check.
% ABSENT_VOICES: The flying public has no seat where validity is defined and no way to inspect the competence it relies on. Junior first officers bear the highest cost with the least standing. Crews at low-resource operators, flying older equipment with thinner training budgets, are represented by no one at the table. And the catastrophic event that would actually test the competence is by construction absent from every room where the standard is written.
% DISAPPEARANCE_RATIONALE: If the recurrent checking mandate vanished overnight, insurers would reprice within a quarter, airlines would restructure training as a discretionary cost center, simulator centers would lose their approved-syllabus revenue, check airmen's delegated authority would dissolve, and pilots would keep only whatever competence they last exercised, decaying on the known curve. The institutional rearrangement would be immediate; the safety consequence would be slow and statistical, which is exactly why the arrangement is hard to remove.
% FOUNDING_PROBLEM: Through the mid-twentieth century, accident investigations repeatedly found crews meeting rare emergencies with atrophied procedures and uncoordinated responses. There was no mechanism to keep rarely-used competence alive between events, and currency was measured by hours flown rather than by competence demonstrated.
% FOUNDING_PROBLEM_CORROBORATION: Independent accident investigation boards attest the problem is live from outside the benefiting parties, and the crews' own associations negotiate over it. Airlines and training providers attest it as well, but they are beneficiaries and their attestation is discounted accordingly. No one corroborates the stronger claim that simulation is equivalent to catastrophe; the corroborating evidence supports only that continuous exercise is better than its absence.
narrative_ontology:disappearance_verdict(competence_exercise_validity__continuous_refresh_hybrid, world_rearranges).
narrative_ontology:founding_problem_status(competence_exercise_validity__continuous_refresh_hybrid, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(competence_exercise_validity__continuous_refresh_hybrid, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(competence_exercise_validity__continuous_refresh_hybrid, 'none', 1).
narrative_ontology:epsilon_provenance(competence_exercise_validity__continuous_refresh_hybrid, 0.42, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(competence_exercise_validity__continuous_refresh_hybrid_tests).
:- end_tests(competence_exercise_validity__continuous_refresh_hybrid_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.42) is authored for the standing arrangement, not for the reading's preferred alternative: mandated recurrent training transfers real cost onto the people being checked, and the expansion of checked material has outrun any demonstrated marginal safety return. Suppression (0.46) is below what a licensing regime's legal force might imply because the requirement is largely internalized by the profession and other jurisdictions exist; it is well above zero because a failed check is an employment event. Theater (0.30) is moderate: the training is functional, but a meaningful share of check activity is documentation and syllabus recitation that survives because the record, not the skill, is what insurers and courts consume. Accessibility collapse (0.50) reflects that 'do nothing' is not credibly available to an individual pilot even though it is available to the regulator. Resistance (0.35) reflects that crews contest cost, scheduling, and the disciplinary use of check failures far more than they contest the premise that competence decays. All three temporal series share one time grid (0, 8, 16, 24, 32, 40) so each metric is authored at every examined point; the rising suppression series tracks the shift from paper currency records to continuous flight-data monitoring, which is an enforcement-capacity change and not merely an extraction change.
 *
 * PERSPECTIVAL GAP:
 *   From the regulator's and the operator's seat the arrangement is coordination: a shared standard makes a dispersed workforce interchangeable and makes rare events survivable. From the junior first officer's seat the same structure is a gate that prices entry; from the check airman's seat it is a standard whose credibility is his own authority; from the insurer's seat it is an underwriting input. The engine computes these per-seat divergences from power and exit alone, and this commentary does not adjudicate them. The flying public sits at the widest gap: the largest beneficiary with the least ability to see, let alone exit, the arrangement.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: operators, training centers, insurers, and the public collect competence, revenue, risk pricing, and safety respectively without bearing the training cost. Victims: line pilots and junior first officers bear the labor, fees, and career jeopardy; in stakeholders[] they carry role payer. Exit modulates the picture. A line pilot is constrained, since leaving means abandoning a seniority-based career; a junior first officer is trapped by training debt and absent seniority; the operator and the simulator center are mobile and can outsource, relocate, or lobby the standard. That asymmetry, not the formal voluntariness of the check, is what drives the target seats toward the high-d end of the derivation and the beneficiary seats toward the low-d end.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate is not obviously mandatrophic. The founding problem is live, independently attested by accident investigation boards and by the crews themselves, and the safety record is genuinely better than before continuous checking existed. What is mandatrophic is a narrower layer: hours-based currency counts and the disciplinary use of check failures persist because the paperwork is what insurers and courts consume, not because they exercise anything. Classifying the arrangement as tangled_rope rather than rope keeps that layer visible as extraction; classifying it as snare would overstate the case, since the coordination function is real and the people being checked do benefit from being checked. The R5 mismatch test is passed (founding_problem_status live with disappearance_verdict world_rearranges), so the genealogy consumer raises no capture flag even though the beneficiary structure is concentrated.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where does the disagreement among the readings of this kernel actually sit: on whether simulation exercises the same competence as catastrophe, or on whether exercise must be continuous?',
    'Compare the structural element each reading changes. This reading holds the disagreement is temporal (continuous cycles versus one-time validation) and treats fidelity as a separate, conceded gap. Resolution requires a shared measure of transfer rather than more debate.',
    'If the disagreement is primarily about fidelity, this reading''s continuous-refresh claim is a partial answer to a different question; if it is about temporal structure, the siblings are answering a question this reading already resolves.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Committer-frame omega: this story is one reading (continuous_refresh_hybrid) of the kernel competence_exercise_validity, recording where the reading disagreement is located.').

omega_variable(
    simulation_transfer_ceiling,
    'Does competence demonstrated in a simulator transfer to the first real high-consequence event, or only to events structurally similar to the trained scenario?',
    'Line-oriented flight training data, incident reports where crews met un-trained emergencies, and comparison of scenario libraries against the actual accident distribution.',
    'If transfer is scenario-bound rather than general, continuous refresh at any fidelity is less protective than the safety record implies, and the extraction buys less than claimed.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(simulation_transfer_ceiling, empirical, 'Whether simulated exercise generalizes to real catastrophe.').

omega_variable(
    suppression_mechanism_ambiguity,
    'Is the pressure that keeps pilots cycling through checks structural (regulatory mandate, employment condition, insurance) or internalized (professional identity fused with currency, shame around lapse)?',
    'Post-exit suppression trajectory: follow pilots who leave the profession or lose medical certification. If the drill compulsion persists without the structural requirement, part of the suppression is internalized.',
    'If internalized, the constraint''s effective suppression is higher than the structural measure suggests and the payer carries it after exit; if structural, the mandate is the whole story and reform is purely regulatory.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_ambiguity, empirical, 'Structural versus internalized suppression in a professional-identity constraint.').

omega_variable(
    cost_incidence_ambiguity,
    'Who ultimately bears the cost of recurrent training: pilots as unpaid labor and out-of-pocket fees, or the flying public through fares?',
    'Collective bargaining agreements, training-pay audits, and fare-cost decomposition across carriers that fund recurrent training versus those that do not.',
    'If the cost lands on pilots, extraction is concentrated on a powerless seat and gain_flow to operators is direct; if it passes into fares, extraction is diffuse and the payer framing weakens.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(cost_incidence_ambiguity, empirical, 'Whether training cost is absorbed by pilots or passed to users.').

omega_variable(
    sufficiency_threshold_of_continuous_refresh,
    'Is there a defensible threshold at which drill frequency is sufficient, or is the claim irreducibly open because proof would require the event the drills exist to prevent?',
    'Skill-decay curves per task type combined with exposure data. The decisive test is inherently unobservable, so this may resolve as a preference about risk tolerance rather than as an empirical question.',
    'If no threshold is empirically defensible, the specific frequency is a policy choice dressed as engineering, and the extraction is set by negotiation rather than evidence.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(sufficiency_threshold_of_continuous_refresh, preference, 'Whether a sufficient drill frequency is an empirical quantity or a risk-tolerance choice.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(competence_exercise_validity__continuous_refresh_hybrid, 0, 40).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(comp_tr_t0, competence_exercise_validity__continuous_refresh_hybrid, theater_ratio, 0, 0.14).
narrative_ontology:measurement(comp_tr_t8, competence_exercise_validity__continuous_refresh_hybrid, theater_ratio, 8, 0.17).
narrative_ontology:measurement(comp_tr_t16, competence_exercise_validity__continuous_refresh_hybrid, theater_ratio, 16, 0.2).
narrative_ontology:measurement(comp_tr_t24, competence_exercise_validity__continuous_refresh_hybrid, theater_ratio, 24, 0.23).
narrative_ontology:measurement(comp_tr_t32, competence_exercise_validity__continuous_refresh_hybrid, theater_ratio, 32, 0.27).
narrative_ontology:measurement(comp_tr_t40, competence_exercise_validity__continuous_refresh_hybrid, theater_ratio, 40, 0.3).

% Extraction over time
narrative_ontology:measurement(comp_be_t0, competence_exercise_validity__continuous_refresh_hybrid, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(comp_be_t8, competence_exercise_validity__continuous_refresh_hybrid, base_extractiveness, 8, 0.33).
narrative_ontology:measurement(comp_be_t16, competence_exercise_validity__continuous_refresh_hybrid, base_extractiveness, 16, 0.36).
narrative_ontology:measurement(comp_be_t24, competence_exercise_validity__continuous_refresh_hybrid, base_extractiveness, 24, 0.38).
narrative_ontology:measurement(comp_be_t32, competence_exercise_validity__continuous_refresh_hybrid, base_extractiveness, 32, 0.4).
narrative_ontology:measurement(comp_be_t40, competence_exercise_validity__continuous_refresh_hybrid, base_extractiveness, 40, 0.42).

% Suppression requirement over time
narrative_ontology:measurement(comp_su_t0, competence_exercise_validity__continuous_refresh_hybrid, suppression_requirement, 0, 0.38).
narrative_ontology:measurement(comp_su_t8, competence_exercise_validity__continuous_refresh_hybrid, suppression_requirement, 8, 0.4).
narrative_ontology:measurement(comp_su_t16, competence_exercise_validity__continuous_refresh_hybrid, suppression_requirement, 16, 0.42).
narrative_ontology:measurement(comp_su_t24, competence_exercise_validity__continuous_refresh_hybrid, suppression_requirement, 24, 0.44).
narrative_ontology:measurement(comp_su_t32, competence_exercise_validity__continuous_refresh_hybrid, suppression_requirement, 32, 0.45).
narrative_ontology:measurement(comp_su_t40, competence_exercise_validity__continuous_refresh_hybrid, suppression_requirement, 40, 0.46).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(competence_exercise_validity__continuous_refresh_hybrid, enforcement_mechanism).
narrative_ontology:affects_constraint(competence_exercise_validity__continuous_refresh_hybrid, competence_exercise_validity__simulation_as_proxy).
narrative_ontology:affects_constraint(competence_exercise_validity__continuous_refresh_hybrid, competence_exercise_validity__real_catastrophe_only).

% DUAL FORMULATION NOTE:
% The kernel competence_exercise_validity is decomposed into three constraints by the epsilon-invariance principle: this reading (continuous_refresh_hybrid), simulation_as_proxy, and real_catastrophe_only. They are linked because each is cited as evidence for the others: the safety record of continuous checking is claimed both by those who treat simulation as a sufficient proxy and by those who insist only catastrophe truly tests competence, with opposite conclusions drawn from the same record.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

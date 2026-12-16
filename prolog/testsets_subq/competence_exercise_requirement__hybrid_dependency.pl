% ============================================================================
% CONSTRAINT STORY: competence_exercise_requirement__hybrid_dependency
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-25
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_competence_exercise_requirement__hybrid_dependency, []).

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
 *   constraint_id: competence_exercise_requirement__hybrid_dependency
 *   human_readable: Competence Exercise Requirement (Hybrid Simulation and Real-World Anchoring)
 *   domain: safety/organizational_learning
 *
 * SUMMARY:
 *   A commercial crew's licence is valid only while it is periodically
 *   exercised: recurrent simulator sessions, checking events, line checks and
 *   audits, and, in shrinking quantity, actual aircraft time. This story is
 *   the hybrid_dependency reading of that kernel. It holds that simulation is
 *   necessary but insufficient, that a purely simulated regime produces a
 *   fragile equilibrium, that a purely real-world regime is ethically and
 *   practically impossible, and that line operations, non-jeopardy audits and
 *   aircraft time are what bridge the gap. The constraint is not one rule but
 *   an institutional arrangement binding crews, operators, regulators,
 *   training providers and insurers. The claim and the metrics are authored
 *   independently: the arrangement is presented by its administrators as a
 *   coordination standard, while the authored metrics describe a structure
 *   that both coordinates and extracts. The engine measures that divergence;
 *   neither number has been tuned to the other.
 *
 * KEY AGENTS:
 *   - civil_aviation_regulator: agenda setter (institutional/mobile) - defines what counts as exercise and enforces it
 *   - air_operators: beneficiary and co-administrator (institutional/mobile) - collects the assurance, holds the training budget
 *   - line_pilots: primary target (moderate/constrained) - bears checking jeopardy and unpaid preparation, gains real competence
 *   - cabin_crew: target (moderate/constrained) - nearly no real-world anchor is available to them at all
 *   - simulator_training_providers: beneficiary (organized/mobile) - captures the training spend
 *   - insurance_underwriters: beneficiary (organized/mobile) - prices the documented record
 *   - accident_investigators: analytical observer (institutional/analytical) - establishes after the fact whether exercise occurred
 *   - flying_public: diffuse beneficiary (powerless/constrained) - carries the tail risk, not in the room
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(competence_exercise_requirement__hybrid_dependency, 0.54).
domain_priors:suppression_score(competence_exercise_requirement__hybrid_dependency, 0.55).
domain_priors:theater_ratio(competence_exercise_requirement__hybrid_dependency, 0.41).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(competence_exercise_requirement__hybrid_dependency, extractiveness, 0.54).
narrative_ontology:constraint_metric(competence_exercise_requirement__hybrid_dependency, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(competence_exercise_requirement__hybrid_dependency, theater_ratio, 0.41).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(competence_exercise_requirement__hybrid_dependency, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(competence_exercise_requirement__hybrid_dependency, resistance, 0.38).

% --- Constraint claim ---
narrative_ontology:constraint_claim(competence_exercise_requirement__hybrid_dependency, tangled_rope).
narrative_ontology:human_readable(competence_exercise_requirement__hybrid_dependency, "Competence Exercise Requirement (Hybrid Simulation and Real-World Anchoring)").
narrative_ontology:topic_domain(competence_exercise_requirement__hybrid_dependency, "safety/organizational_learning").

domain_priors:requires_active_enforcement(competence_exercise_requirement__hybrid_dependency).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(competence_exercise_requirement__hybrid_dependency, '4a2327f6-02ae-42d0-8eba-caf9cad7d7fa').
narrative_ontology:cs_kernel_codification('4a2327f6-02ae-42d0-8eba-caf9cad7d7fa', formalized).
narrative_ontology:cs_authority_grounding('4a2327f6-02ae-42d0-8eba-caf9cad7d7fa', expertise).
narrative_ontology:cs_interpretation_layer_present('4a2327f6-02ae-42d0-8eba-caf9cad7d7fa').
narrative_ontology:cs_reading_relation('4a2327f6-02ae-42d0-8eba-caf9cad7d7fa', competence_exercise_requirement__simulation_as_adequate_exercise, coexists_with).
narrative_ontology:cs_reading_relation('4a2327f6-02ae-42d0-8eba-caf9cad7d7fa', competence_exercise_requirement__catastrophe_as_necessary_anchor, influences).
narrative_ontology:cs_axiom('4a2327f6-02ae-42d0-8eba-caf9cad7d7fa', foundational, simulation_necessary_but_insufficient).
narrative_ontology:cs_axiom_status(simulation_necessary_but_insufficient, holdable).
narrative_ontology:cs_axiom_grounding('4a2327f6-02ae-42d0-8eba-caf9cad7d7fa', simulation_necessary_but_insufficient, empirically_contingent).
narrative_ontology:cs_axiom('4a2327f6-02ae-42d0-8eba-caf9cad7d7fa', secondary, planned_real_world_anchoring_substitutes_for_catastrophe).
narrative_ontology:cs_axiom_status(planned_real_world_anchoring_substitutes_for_catastrophe, holdable).
narrative_ontology:cs_axiom_grounding('4a2327f6-02ae-42d0-8eba-caf9cad7d7fa', planned_real_world_anchoring_substitutes_for_catastrophe, instrumental).
narrative_ontology:cs_reference_frame('4a2327f6-02ae-42d0-8eba-caf9cad7d7fa', layered_simulation_and_line_anchoring).
narrative_ontology:cs_drift_state('4a2327f6-02ae-42d0-8eba-caf9cad7d7fa', contemporary_automation_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('4a2327f6-02ae-42d0-8eba-caf9cad7d7fa', '').
narrative_ontology:cs_kernel_id(competence_exercise_requirement__hybrid_dependency, competence_exercise_requirement).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(competence_exercise_requirement__hybrid_dependency, air_operators).
narrative_ontology:constraint_beneficiary(competence_exercise_requirement__hybrid_dependency, simulator_training_providers).
narrative_ontology:constraint_beneficiary(competence_exercise_requirement__hybrid_dependency, insurance_underwriters).
narrative_ontology:constraint_beneficiary(competence_exercise_requirement__hybrid_dependency, flying_public).
narrative_ontology:constraint_victim(competence_exercise_requirement__hybrid_dependency, line_pilots).
narrative_ontology:constraint_victim(competence_exercise_requirement__hybrid_dependency, cabin_crew).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(competence_exercise_requirement__hybrid_dependency, line_pilots).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Writes and enforces the training, checking and recency rules that define what counts as an exercised crew member, approves each operator's training program, and can ground a certificate holder. It answers to investigations and political pressure after an accident, depends on operator data to know whether the rules work, and is not itself subject to the checks it mandates.
narrative_ontology:constraint_stakeholder(competence_exercise_requirement__hybrid_dependency, civil_aviation_regulator, agenda_setter,
    institutional, generational, mobile, national).

% Build the training programs inside the regulator's envelope, pay for simulator sessions and instructor hours, and collect the resulting safety record, insurance terms and legal defensibility. They hold the certificate that crew competence underwrites, and they can shift work to cheaper providers or cheaper modalities within the approved envelope. Their exposure after a crew failure is reputational and financial; the crew's exposure is personal.
narrative_ontology:constraint_stakeholder(competence_exercise_requirement__hybrid_dependency, air_operators, beneficiary,
    institutional, generational, mobile, global).
narrative_ontology:stakeholder_secondary_role(competence_exercise_requirement__hybrid_dependency, air_operators, agenda_setter).

% Subject to recurrent training, checking events and proficiency standards for as long as they hold a certificate. Preparation is routinely off-duty; a failed check can remove them from the line, cost seniority, or end the career, and the same event is sometimes used as a disciplinary instrument. They also genuinely gain competence and employability from the system, and leaving it means giving up a career they spent years entering.
narrative_ontology:constraint_stakeholder(competence_exercise_requirement__hybrid_dependency, line_pilots, payer,
    moderate, biographical, constrained, global).
narrative_ontology:stakeholder_secondary_role(competence_exercise_requirement__hybrid_dependency, line_pilots, beneficiary).

% Recurrent emergency-procedure training, door drills and annual checks, with almost no real-world anchoring available: actual evacuations are rare and cannot be scheduled. They carry the same jeopardy as flight crew at a smaller economic scale, and the real exercise they get comes from routine flights that rarely test the skills being certified.
narrative_ontology:constraint_stakeholder(competence_exercise_requirement__hybrid_dependency, cabin_crew, payer,
    moderate, biographical, constrained, global).

% Sell simulator time, courseware and instructor labor to operators and to individual crew members. Revenue rises with every mandated recurrent event and with every increase in required fidelity, so they have an interest in the requirement being broad and simulation-heavy. They do not bear the consequences of a crew that was trained but not exercised.
narrative_ontology:constraint_stakeholder(competence_exercise_requirement__hybrid_dependency, simulator_training_providers, beneficiary,
    organized, generational, mobile, global).

% Price hull and liability risk using the documented training record as evidence. They neither run the training nor sit in the checking event, but a verifiable exercise record lowers the risk they underwrite, and they can demand standards above the regulatory minimum.
narrative_ontology:constraint_stakeholder(competence_exercise_requirement__hybrid_dependency, insurance_underwriters, beneficiary,
    organized, generational, mobile, global).

% Reconstruct what a crew could and could not do from the wreckage, the recorders and the training file. They establish after the fact whether the exercise regime had actually exercised anything, and their reports are the main channel by which the gap between certified and competent becomes visible to everyone else.
narrative_ontology:constraint_stakeholder(competence_exercise_requirement__hybrid_dependency, accident_investigators, observer,
    institutional, generational, analytical, national).

% Rides the outcome. They cannot see the training file, cannot distinguish a crew that was exercised from one that was merely certified, and must fly if they want to go anywhere. They carry the tail risk that the regime missed something, and they are not in the room when training budgets are set.
narrative_ontology:constraint_stakeholder(competence_exercise_requirement__hybrid_dependency, flying_public, beneficiary,
    powerless, biographical, constrained, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(competence_exercise_requirement__hybrid_dependency, air_operators).
narrative_ontology:fixing_cost_class(competence_exercise_requirement__hybrid_dependency, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Establishes a shared, portable answer to the question of whether a person can still do the job, so that a certificate means the same thing across operators, routes and borders. Without it, every operator and every passenger would have to solve the trust problem from scratch, with no way to compare one crew's assurance against another's.
% TRANSFER_FUNCTION: Moves crew time, attention and career risk into a certified competence record; moves the assurance and legal defensibility of that record to operators and insurers; moves training spend to simulator and courseware providers. The anchored portion moves real operational exposure out of the line and into the training system as evidence.
% ABSENT_VOICES: Cabin crew, the flying public, and pilots on probation have no seat where training budgets and checking policy are set. The public would ask whether the crew that flies them was exercised or merely certified; probationary crew cannot say that the check that evaluates them also selects and disciplines them without ending their careers. The voices with the most at stake are the least positioned to speak.
% DISAPPEARANCE_RATIONALE: If the exercise requirement vanished overnight, operators would keep some training because insurers and liability demand it, but the common standard that makes a certificate portable would dissolve within a few years. Each operator, insurer and regulator would rebuild its own assurance regime, and the next few accidents would drive a stricter and less negotiable one. The rearrangement is not benign: the hybrid regime is what keeps the real-world anchor attached to the simulation foundation.
% FOUNDING_PROBLEM: Once flight became routine, experience stopped being evidence: a pilot could hold thousands of hours and never have handled the failure modes that kill people. Early certification could not distinguish hours flown from competence retained, and multi-crew, high-altitude, highly automated aircraft made the gap between the two harder to see from the cockpit.
% FOUNDING_PROBLEM_CORROBORATION: Accident investigators corroborate the problem from outside the benefiting parties, in the seat where the evidence is not controlled by the arrangement: the turboprop stall accident that exposed manual-handling and fatigue gaps, the oceanic high-altitude upset that exposed automation dependency and unreliable-air-data handling, and the recent flight-control failures that exposed training assumptions about what crews would recognize. Regulators and manufacturers also attest it, but they are parties to the arrangement's authority; the investigators are the corroboration that does not depend on the arrangement being right.
narrative_ontology:disappearance_verdict(competence_exercise_requirement__hybrid_dependency, world_rearranges).
narrative_ontology:founding_problem_status(competence_exercise_requirement__hybrid_dependency, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(competence_exercise_requirement__hybrid_dependency, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(competence_exercise_requirement__hybrid_dependency, 'none', 1).
narrative_ontology:epsilon_provenance(competence_exercise_requirement__hybrid_dependency, 0.54, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(competence_exercise_requirement__hybrid_dependency_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(competence_exercise_requirement__hybrid_dependency, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(competence_exercise_requirement__hybrid_dependency_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is authored at 0.54 rather than higher because much of what the requirement takes from crews is converted into a good they also hold: actual competence. It is authored at 0.54 rather than lower because the conversion is asymmetric - the operator and the insurer capture the assurance, the crew bears the jeopardy, and preparation time is routinely unpaid. Suppression at 0.55 reflects that the checking event holds a career, not a preference, and that medical and proficiency certification extend the surveillance beyond the training event itself. Theater at 0.41 reflects a mixed picture: simulator fidelity is real, but a large share of recurrent activity is module completion and check-the-box compliance, and the anchored portion is thin and thinning. Accessibility collapse at 0.45 and resistance at 0.38 reflect a profession with real alternatives - other carriers, other countries, other careers - that are costly rather than blocked, and with organized but not existential dissent. The temporal series runs on one shared six-point grid across all three metrics, each unit one year, so no metric is sampled where another is not. The rising extractiveness with a flatter rise in suppression models a regime whose burden grows through data surveillance and unpaid preparation rather than through new coercion. Gain flow is attributed to the operators rather than to the training providers because the assurance, not the spend, is what the extraction ultimately produces; provider revenue is a secondary circulation of the same transfer. Fixing cost is prohibitive: renegotiating the standard means coordinating regulators, insurers, operators and unions across jurisdictions, and the parties who would gain from the cheaper simulation-dominant regime are not the parties who bear the cost of change.
 *
 * PERSPECTIVAL GAP:
 *   From the regulator's seat this is a coordination standard that makes certificates comparable and that it administers at arm's length. From the operator's seat it is a compliance and liability system whose costs are partly absorbed and whose assurance is wholly collected. From the pilot's seat the same event is an evaluation with career consequences, delivered by an instructor who may also be a colleague, on material the pilot may have studied unpaid. From the training provider's seat it is a revenue stream. From the public's seat it is invisible until it fails. The engine computes these per-seat differences from the declared power, exit options and roles; this commentary does not classify them.
 *
 * DIRECTIONALITY LOGIC:
 *   Declared beneficiaries - air_operators, simulator_training_providers, insurance_underwriters, flying_public - sit toward the beneficiary end: the arrangement's assurance flows to them, and each can exit or reshape its relation to it. Declared victims - line_pilots, cabin_crew - sit toward the target end: they bear the checking jeopardy, the unpaid preparation, and a constrained exit in which leaving means abandoning a career. No directionality_override is authored. The override key is a power atom, and this story contains institutional agents with opposed relationships - an operator that collects and a regulator that administers - which one atom-keyed value could not distinguish; an override would fix one seat by breaking another. The regulator and the investigators are agenda setters and observers rather than beneficiaries or targets, and their directionality is left to the engine's structural derivation and fallback.
 *
 * MANDATROPHY ANALYSIS:
 *   The pairing of a live founding problem with a world_rearranges verdict means no mandatrophy flag: the problem the arrangement was built for is still present, and the world would reorganize if the arrangement vanished. The risk in this domain is the inverse of mandatrophy - not a dead mandate maintained by inertia, but a live mandate whose real-world half is being quietly starved while the simulation half expands. That would surface as rising theater_ratio with flat or rising extractiveness, which is exactly what the temporal series records. The classification also prevents the opposite mislabel: reading the whole arrangement as pure extraction would erase the genuine coordination it performs, since a certificate that did not mean anything would have collapsed long ago.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where do the three readings of the competence exercise kernel actually diverge - in the arrangement''s extraction profile, in its beneficiary and victim sets, or only in what each reading takes to be the necessary exercise mechanism?',
    'Compare the sibling stories'' authored structural data seat by seat. If the divergence is confined to a single metric, the readings are one constraint seen from different seats; if it appears in the beneficiary or victim sets, or in the grounding type of the axioms, they are structurally distinct constraints and the family decomposition is correct.',
    'If simulation_as_adequate_exercise is the true reading, the real-world anchoring is ritual and the extraction it justifies is unsupported. If catastrophe_as_necessary_anchor is the true reading, planned anchoring is insufficient and the hybrid regime is a comfort rather than an exercise. In either case this story''s claimed type would be wrong in a different direction.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Committer-axis ambiguity: this is one reading of a contested kernel and the location of the disagreement is not settled by the data.').

omega_variable(
    real_world_anchor_dose,
    'What dose of real-world anchoring is required to maintain competence, and does the current regime reach it?',
    'Correlate proficiency and flight-data exceedance rates with line-check and audit exposure across operators; then read the accident record for cases where a certified crew''s competence did not survive contact with a real event.',
    'If the required dose is very low, the hybrid regime is a fig leaf over a simulation-dominant regime and the theater ratio should be read higher than authored. If it is high, the squeeze on aircraft time is a direct competence risk rather than a cost story, and the extraction is more justified than authored.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(real_world_anchor_dose, empirical, 'Whether the anchored half of the hybrid regime is at a sufficient dose.').

omega_variable(
    jeopardy_versus_learning,
    'Is the checking event a learning exercise or a selection and disciplinary instrument?',
    'Test whether check failures predict subsequent line performance, and whether the same event feeds termination decisions. Track post-failure trajectories of the crews involved.',
    'If the event is primarily selection, the suppression is extraction rather than competence assurance, and the arrangement is closer to pure extraction at the crew seat than the authored claim allows.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(jeopardy_versus_learning, conceptual, 'Dual use of one event as both exercise and gate.').

omega_variable(
    simulation_transfer,
    'Does high-fidelity simulation transfer to the unexpected events that actually cause accidents?',
    'Transfer studies plus the accident record, sorting events by whether the crew had simulator exposure to the failure mode or none at all.',
    'This is the question that separates the three readings. Strong transfer supports simulation_as_adequate_exercise; weak transfer for unexpected events supports this reading or the catastrophe reading, depending on whether planned anchoring catches what simulation misses.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(simulation_transfer, empirical, 'The transfer question that separates the readings.').

omega_variable(
    anchor_atrophy,
    'Is real aircraft time for training being squeezed by economic pressure, and does that shift the constraint toward theater?',
    'Track training hours flown in the aircraft against simulator hours over the interval, and the share of checking events conducted in the aircraft rather than in the box.',
    'If the anchored portion is shrinking, this reading''s own premise is being undermined by the arrangement it describes, and the constraint drifts toward the simulation-dominant reading without anyone having decided that it should.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(anchor_atrophy, empirical, 'Whether the real-world anchor is eroding under cost pressure.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(competence_exercise_requirement__hybrid_dependency, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(comp_tr_t0, competence_exercise_requirement__hybrid_dependency, theater_ratio, 0, 0.22).
narrative_ontology:measurement(comp_tr_t6, competence_exercise_requirement__hybrid_dependency, theater_ratio, 6, 0.25).
narrative_ontology:measurement(comp_tr_t12, competence_exercise_requirement__hybrid_dependency, theater_ratio, 12, 0.29).
narrative_ontology:measurement(comp_tr_t18, competence_exercise_requirement__hybrid_dependency, theater_ratio, 18, 0.33).
narrative_ontology:measurement(comp_tr_t24, competence_exercise_requirement__hybrid_dependency, theater_ratio, 24, 0.37).
narrative_ontology:measurement(comp_tr_t30, competence_exercise_requirement__hybrid_dependency, theater_ratio, 30, 0.41).

% Extraction over time
narrative_ontology:measurement(comp_be_t0, competence_exercise_requirement__hybrid_dependency, base_extractiveness, 0, 0.38).
narrative_ontology:measurement(comp_be_t6, competence_exercise_requirement__hybrid_dependency, base_extractiveness, 6, 0.42).
narrative_ontology:measurement(comp_be_t12, competence_exercise_requirement__hybrid_dependency, base_extractiveness, 12, 0.45).
narrative_ontology:measurement(comp_be_t18, competence_exercise_requirement__hybrid_dependency, base_extractiveness, 18, 0.48).
narrative_ontology:measurement(comp_be_t24, competence_exercise_requirement__hybrid_dependency, base_extractiveness, 24, 0.51).
narrative_ontology:measurement(comp_be_t30, competence_exercise_requirement__hybrid_dependency, base_extractiveness, 30, 0.54).

% Suppression requirement over time
narrative_ontology:measurement(comp_su_t0, competence_exercise_requirement__hybrid_dependency, suppression_requirement, 0, 0.4).
narrative_ontology:measurement(comp_su_t6, competence_exercise_requirement__hybrid_dependency, suppression_requirement, 6, 0.45).
narrative_ontology:measurement(comp_su_t12, competence_exercise_requirement__hybrid_dependency, suppression_requirement, 12, 0.49).
narrative_ontology:measurement(comp_su_t18, competence_exercise_requirement__hybrid_dependency, suppression_requirement, 18, 0.51).
narrative_ontology:measurement(comp_su_t24, competence_exercise_requirement__hybrid_dependency, suppression_requirement, 24, 0.53).
narrative_ontology:measurement(comp_su_t30, competence_exercise_requirement__hybrid_dependency, suppression_requirement, 30, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(competence_exercise_requirement__hybrid_dependency, identity_coordination).
narrative_ontology:affects_constraint(competence_exercise_requirement__hybrid_dependency, simulation_as_adequate_exercise).
narrative_ontology:affects_constraint(competence_exercise_requirement__hybrid_dependency, catastrophe_as_necessary_anchor).

% DUAL FORMULATION NOTE:
% Constraint family: competence_exercise_requirement decomposes into three readings of one kernel. This story instantiates hybrid_dependency; the siblings are simulation_as_adequate_exercise and catastrophe_as_necessary_anchor. The readings share a referent - the standing competence-exercise regime - and differ in what they take to be its necessary exercise mechanism, so their epsilon values are reading-indexed over the same arrangement rather than each measuring a different arrangement.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

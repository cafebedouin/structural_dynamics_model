% ============================================================================
% CONSTRAINT STORY: exercise_as_competence_maintenance__simulation_sufficiency_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_exercise_as_competence_maintenance__simulation_sufficiency_reading, []).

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
 *   constraint_id: exercise_as_competence_maintenance__simulation_sufficiency_reading
 *   human_readable: Mandated Simulator-Based Competence Maintenance (Simulation-Sufficiency Reading)
 *   domain: safety_engineering/organizational_learning/crisis_preparedness
 *
 * SUMMARY:
 *   High-consequence industries (aviation, nuclear power, medicine, offshore
 *   energy) maintain and certify operator competence through mandated
 *   simulator exercises: scripted catastrophes a crew must handle while
 *   nobody is harmed. Regulators, licensing bodies, and internal check-riders
 *   turn simulator performance into the operational definition of competence.
 *   This story is the simulation_sufficiency_reading of the
 *   exercise_as_competence_maintenance kernel: it holds that simulated
 *   catastrophe genuinely exercises the competence kernel and that simulation
 *   fidelity is what determines how much competence is retained. Under this
 *   reading the mandate is real coordination (safe, repeatable, comparable
 *   exposure to rare events), the victim set is narrow (those harmed where
 *   fidelity was inadequate), and the open question is whether the metrics
 *   standing in for fidelity actually track transfer to the real event.
 *
 * KEY AGENTS:
 *   - certifying_authorities: agenda setter (institutional/constrained) - writes and audits drill mandates
 *   - regulated_operating_organizations: beneficiary + agenda setter (institutional/constrained) - runs training, collects liability insulation
 *   - simulator_training_providers: beneficiary (organized/mobile) - captures the mandated spend
 *   - trainee_crews: payer + beneficiary (moderate/constrained) - pays drill time, gains competence
 *   - downstream_public_at_risk: payer (powerless/trapped) - bears the residual risk of fidelity gaps
 *   - human_factors_researchers: excluded (moderate/analytical) - transfer evidence does not set the mandate
 *   - accident_investigation_boards: observer (institutional/analytical) - reconstruct fidelity gaps after the fact
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(exercise_as_competence_maintenance__simulation_sufficiency_reading, 0.45).
domain_priors:suppression_score(exercise_as_competence_maintenance__simulation_sufficiency_reading, 0.6).
domain_priors:theater_ratio(exercise_as_competence_maintenance__simulation_sufficiency_reading, 0.48).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(exercise_as_competence_maintenance__simulation_sufficiency_reading, extractiveness, 0.45).
narrative_ontology:constraint_metric(exercise_as_competence_maintenance__simulation_sufficiency_reading, suppression_requirement, 0.6).
narrative_ontology:constraint_metric(exercise_as_competence_maintenance__simulation_sufficiency_reading, theater_ratio, 0.48).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(exercise_as_competence_maintenance__simulation_sufficiency_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(exercise_as_competence_maintenance__simulation_sufficiency_reading, resistance, 0.3).

% --- Constraint claim ---
narrative_ontology:constraint_claim(exercise_as_competence_maintenance__simulation_sufficiency_reading, tangled_rope).
narrative_ontology:human_readable(exercise_as_competence_maintenance__simulation_sufficiency_reading, "Mandated Simulator-Based Competence Maintenance (Simulation-Sufficiency Reading)").
narrative_ontology:topic_domain(exercise_as_competence_maintenance__simulation_sufficiency_reading, "safety_engineering/organizational_learning/crisis_preparedness").

domain_priors:requires_active_enforcement(exercise_as_competence_maintenance__simulation_sufficiency_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(exercise_as_competence_maintenance__simulation_sufficiency_reading, '66e75449-3b15-4f74-9dac-a4d8ac1962ea').
narrative_ontology:cs_kernel_codification('66e75449-3b15-4f74-9dac-a4d8ac1962ea', formalized).
narrative_ontology:cs_authority_grounding('66e75449-3b15-4f74-9dac-a4d8ac1962ea', expertise).
narrative_ontology:cs_interpretation_layer_present('66e75449-3b15-4f74-9dac-a4d8ac1962ea').
narrative_ontology:cs_reading_relation('66e75449-3b15-4f74-9dac-a4d8ac1962ea', exercise_as_competence_maintenance__lived_catastrophe_necessity_reading, coexists_with).
narrative_ontology:cs_reading_relation('66e75449-3b15-4f74-9dac-a4d8ac1962ea', exercise_as_competence_maintenance__hybrid_decay_reading, influences).
narrative_ontology:cs_axiom('66e75449-3b15-4f74-9dac-a4d8ac1962ea', foundational, simulated_catastrophe_exercises_competence_kernel).
narrative_ontology:cs_axiom_status(simulated_catastrophe_exercises_competence_kernel, holdable).
narrative_ontology:cs_axiom_grounding('66e75449-3b15-4f74-9dac-a4d8ac1962ea', simulated_catastrophe_exercises_competence_kernel, empirically_contingent).
narrative_ontology:cs_axiom('66e75449-3b15-4f74-9dac-a4d8ac1962ea', foundational, fidelity_grades_retention_effectiveness).
narrative_ontology:cs_axiom_status(fidelity_grades_retention_effectiveness, holdable).
narrative_ontology:cs_axiom_grounding('66e75449-3b15-4f74-9dac-a4d8ac1962ea', fidelity_grades_retention_effectiveness, instrumental).
narrative_ontology:cs_reference_frame('66e75449-3b15-4f74-9dac-a4d8ac1962ea', simulation_transfer_sufficiency).
narrative_ontology:cs_drift_state('66e75449-3b15-4f74-9dac-a4d8ac1962ea', post_transfer_effectiveness_meta_analysis, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('66e75449-3b15-4f74-9dac-a4d8ac1962ea', '').
narrative_ontology:cs_kernel_id(exercise_as_competence_maintenance__simulation_sufficiency_reading, exercise_as_competence_maintenance).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(exercise_as_competence_maintenance__simulation_sufficiency_reading, simulator_training_providers).
narrative_ontology:constraint_beneficiary(exercise_as_competence_maintenance__simulation_sufficiency_reading, regulated_operating_organizations).
narrative_ontology:constraint_victim(exercise_as_competence_maintenance__simulation_sufficiency_reading, downstream_public_at_risk).
narrative_ontology:constraint_victim(exercise_as_competence_maintenance__simulation_sufficiency_reading, trainee_crews).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(exercise_as_competence_maintenance__simulation_sufficiency_reading, trainee_crews).
narrative_ontology:constraint_vindicates(exercise_as_competence_maintenance__simulation_sufficiency_reading, competence_by_demonstration_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Write and audit the drill requirements: how many hours, on what devices, scored against what check-ride standard. They read compliance through documentation and simulator scores, not through what crews do in a real event. Their legitimacy rises when the mandate is followed, and they are staffed largely by people who came from the industries they oversee.
narrative_ontology:constraint_stakeholder(exercise_as_competence_maintenance__simulation_sufficiency_reading, certifying_authorities, agenda_setter,
    institutional, generational, constrained, national).

% Run the training programs, buy the simulator time, and hold the operating certificate. What flows to them is legal insulation and the right to keep operating: a documented drill record is the answer to a regulator and to a court after an accident. What flows from them is crew time and training budget. They set the curriculum inside the mandated envelope and have no incentive to measure what the simulator fails to capture.
narrative_ontology:constraint_stakeholder(exercise_as_competence_maintenance__simulation_sufficiency_reading, regulated_operating_organizations, beneficiary,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(exercise_as_competence_maintenance__simulation_sufficiency_reading, regulated_operating_organizations, agenda_setter).

% Sell devices, simulator hours, qualification services, and scenario packages. Demand is set by the mandate rather than by their customers' judgment, so revenue rises with required hours and with device qualification cycles. They can relocate and diversify across sectors, and they are the seat that most directly converts mandated training into income.
narrative_ontology:constraint_stakeholder(exercise_as_competence_maintenance__simulation_sufficiency_reading, simulator_training_providers, beneficiary,
    organized, biographical, mobile, global).

% Pilots, reactor operators, surgical and emergency teams who must complete the cycle and pass the check ride; the record follows them for a career and a failure can end it. They genuinely acquire procedural fluency and crew coordination, and many report that the scenario library is scripted and pre-briefed long before they meet it. Leaving means leaving the profession, not leaving the training.
narrative_ontology:constraint_stakeholder(exercise_as_competence_maintenance__simulation_sufficiency_reading, trainee_crews, payer,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(exercise_as_competence_maintenance__simulation_sufficiency_reading, trainee_crews, beneficiary).

% Rely on a certificate they cannot inspect. They receive assurance and bear the residual risk wherever the simulator never modeled what actually happens. There is no exit from being downstream of someone else's certification, and no channel to contest a scenario library they will never see.
narrative_ontology:constraint_stakeholder(exercise_as_competence_maintenance__simulation_sufficiency_reading, downstream_public_at_risk, payer,
    powerless, biographical, trapped, national).

% Study transfer of training: what simulator skill predicts about performance under real consequence. Their findings on stress inoculation, scenario diversity, and metric gaming are cited when convenient and rarely determine what a mandate requires. They can analyze and publish but cannot set the standard they study.
narrative_ontology:constraint_stakeholder(exercise_as_competence_maintenance__simulation_sufficiency_reading, human_factors_researchers, excluded,
    moderate, generational, analytical, global).

% Reconstruct, after an event, where the simulator's model diverged from what the crew met, and often find that the crew had passed the exercise that was supposed to cover it. They can recommend and testify but do not write the training standard, so their findings enter the record only after harm has occurred.
narrative_ontology:constraint_stakeholder(exercise_as_competence_maintenance__simulation_sufficiency_reading, accident_investigation_boards, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(exercise_as_competence_maintenance__simulation_sufficiency_reading, simulator_training_providers).
narrative_ontology:fixing_cost_class(exercise_as_competence_maintenance__simulation_sufficiency_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Standardizes what it means to be competent at a rare, high-consequence event, and provides a safe, repeatable, comparable way to demonstrate and refresh that competence without exposing anyone to the real catastrophe.
% TRANSFER_FUNCTION: Moves crew time, organizational training budget, and public risk acceptance through a certification pipeline: from operating organizations and their crews to simulator and training providers and to certifying authorities, in exchange for documented evidence of competence.
% ABSENT_VOICES: The downstream public whose risk is being certified cannot inspect the certificate and has no seat; crews who have already met a scenario the simulator never modeled have the strongest objection but speak only afterwards; human-factors researchers who find weak transfer to real-world judgment are heard only when a mandate is open for revision. All three sit outside the room where the scenario library and the pass criteria are set.
% DISAPPEARANCE_RATIONALE: If mandated simulator certification vanished overnight, licensing bodies would have to invent another competence standard, operators would carry uninsured liability, training providers would lose a demand curve, and crews would be credentialed by something else (logbook hours, mentorship, live exposure). The competence question does not vanish; the arrangement that currently answers it is replaced.
% FOUNDING_PROBLEM: Rare catastrophes are the events competence exists for, yet they are too rare to learn from statistically and too costly to learn from directly. How do you maintain and certify the competence to handle them without waiting for one?
% FOUNDING_PROBLEM_CORROBORATION: Accident investigation boards attest the problem is live from outside the benefiting parties: each report tends to reconstruct a scenario a crew met without adequate rehearsal. Independent human-factors research attests the same from the measurement side. The narrower claim that current simulation fidelity actually solves it is attested almost entirely by the training and certifying institutions that administer it.
narrative_ontology:disappearance_verdict(exercise_as_competence_maintenance__simulation_sufficiency_reading, world_rearranges).
narrative_ontology:founding_problem_status(exercise_as_competence_maintenance__simulation_sufficiency_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(exercise_as_competence_maintenance__simulation_sufficiency_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(exercise_as_competence_maintenance__simulation_sufficiency_reading, 'none', 1).
narrative_ontology:epsilon_provenance(exercise_as_competence_maintenance__simulation_sufficiency_reading, 0.45, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(exercise_as_competence_maintenance__simulation_sufficiency_reading_tests).
:- end_tests(exercise_as_competence_maintenance__simulation_sufficiency_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness 0.45: the mandate produces real competence, but a material share of the spend is rent that scales with required hours rather than with learning, and it has risen as devices, qualification cycles, and documentation requirements accumulated. Suppression 0.60: high-consequence work cannot be practiced without the certificate, check-ride failure can end a license, and the record is permanent - no alternative route to demonstrate competence is admitted. Theater 0.48: scenario libraries are frequently scripted and pre-briefed, and score optimization is a well-documented trainee response, so a large share of activity maintains the appearance of readiness rather than its substance. Accessibility collapse 0.55: the certification pipeline forecloses apprenticeship, mentorship, and open-ended simulation as ways of establishing competence. Resistance 0.30: low and unorganized - trainee grumbling, some instructor pushback, scattered research criticism, no coalition. The claimed type is tangled_rope (genuine coordination with asymmetric gain riding on it) while the temporally measured trajectory rises toward compliance-metric production; the divergence is authored, not reconciled. The measurement series run on one shared time grid (0, 6, 12, 18, 24, 30) so every tracked metric is asserted at every examined point. Values are authored estimates, not instrument readings, so no measurement basis is claimed.
 *
 * PERSPECTIVAL GAP:
 *   The certifying authority and the operator experience the mandate as the thing that makes the system safe and auditable; the simulator provider experiences it as a demand curve; the crew experiences it as a sequence of hurdles whose relation to the event they will actually face is uncertain; the public experiences only the certificate's assurance and none of its limits. These are different seats over the same structure, and the engine computes each seat's type from power, exit options, and time horizon rather than from these descriptions.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: simulator_training_providers (organized power, mobile exit) capture the mandated spend directly, so their d sits near the beneficiary end; regulated_operating_organizations (institutional power, constrained exit) collect liability insulation and the license to operate. Victims: trainee_crews (moderate power, constrained exit) pay drill time and career risk but demonstrably acquire skill, so their d should not sit at the target extreme; downstream_public_at_risk (powerless, trapped) cannot inspect the certificate or contest the scenario library, so their d sits near the full-target end. The agenda-setter seat, certifying_authorities, is neither beneficiary nor victim in the narrow sense: it converts compliance into institutional legitimacy. No overrides are declared because beneficiary/victim declaration plus exit options already differentiate these seats.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem (rare catastrophes are too rare to learn from and too costly to learn on) is emphatically live, so this is not a dead-mandate case. But the same structure supports mandatrophic drift: as simulator-based certification matured, the compliance metric (hours, scores) became self-justifying while the transfer question went largely unmeasured, and the cost of fixing it is prohibitive because the evidence needed is decades of rare-event data or randomized exposure that ethics forbids. Classifying the arrangement as tangled_rope rather than rope keeps that drift visible - the coordination output is real and the gain rides on it. Calling it snare would overclaim, since the competence produced is genuine; calling it rope would erase the rent and the narrow victim set. The classification's job here is to keep the coordination and the extraction from being mistaken for each other.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location_fidelity_threshold,
    'Is the kernel contest located at whether simulation exercises competence at all, or only at how much fidelity is required before simulated exercise retains competence?',
    'Matched-outcome transfer studies comparing simulator-trained and live-exposure-trained cohorts on identical real-world competence criteria, plus case analysis where a crew passed the simulator check and then failed the event it was meant to cover.',
    'If the contest is only about the fidelity threshold, this reading converges with hybrid_decay_reading into one fidelity-graded constraint and the victim set stays narrow. If the sufficiency premise itself is contested, this reading is structurally opposed to lived_catastrophe_necessity_reading, whose victim set includes everyone relying on simulated confidence rather than only those harmed by inadequate fidelity.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(kernel_reading_location_fidelity_threshold, conceptual, 'Records that this story is one reading of exercise_as_competence_maintenance and where the disagreement actually sits.').

omega_variable(
    simulator_metric_construct_validity,
    'Do check-ride and simulator performance scores measure transferable competence, or simulator-specific skill and test familiarity?',
    'Predictive validity studies correlating simulator scores with real-event performance and with post-incident findings, comparing cohorts trained under scenario-diverse versus metric-optimized curricula.',
    'Low construct validity means the mandate certifies a proxy, raising effective extractiveness and pushing the arrangement toward pure extraction. High validity supports this reading''s sufficiency claim. This is the reading''s central empirical exposure.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(simulator_metric_construct_validity, empirical, 'Whether simulator scores track competence or test-taking.').

omega_variable(
    stakes_substitution_via_fidelity,
    'Can fidelity engineering (stress injection, unexpected branches, consequence framing) substitute for real stakes, or is some competence component activated only by irreversible consequence?',
    'Within-subject comparison of physiological and behavioral markers under simulated versus real consequence, and retrospective analysis of crews who completed high-fidelity stress training before real events.',
    'If stakes cannot be substituted, this reading''s mechanism is bounded: fidelity determines procedural retention but not judgment under stakes, and the hybrid reading''s two-component decomposition would be the correct structure. If they can be substituted, this reading absorbs the hybrid reading''s core distinction.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(stakes_substitution_via_fidelity, empirical, 'Whether high fidelity can stand in for consequence.').

omega_variable(
    expertise_versus_extraction_authority,
    'Is the certifying authority grounded in genuine human-factors expertise, or in the institutional interest that kernel stability serves?',
    'Examine whether the standard updates when transfer-effectiveness evidence arrives: track revisions to scenario requirements and scoring after published findings.',
    'If authority is expertise-grounded, fidelity improvement is a live pathway and this reading''s optimism is warranted. If it is interest-grounded, the persistence of the mandate is explained by rent protection, and the reading''s own allowance for fidelity improvement is a pathway the authority has no incentive to take.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(expertise_versus_extraction_authority, empirical, 'Whether the standard responds to evidence or to institutional interest.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(exercise_as_competence_maintenance__simulation_sufficiency_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(exer_tr_t0, exercise_as_competence_maintenance__simulation_sufficiency_reading, theater_ratio, 0, 0.3).
narrative_ontology:measurement(exer_tr_t6, exercise_as_competence_maintenance__simulation_sufficiency_reading, theater_ratio, 6, 0.34).
narrative_ontology:measurement(exer_tr_t12, exercise_as_competence_maintenance__simulation_sufficiency_reading, theater_ratio, 12, 0.38).
narrative_ontology:measurement(exer_tr_t18, exercise_as_competence_maintenance__simulation_sufficiency_reading, theater_ratio, 18, 0.42).
narrative_ontology:measurement(exer_tr_t24, exercise_as_competence_maintenance__simulation_sufficiency_reading, theater_ratio, 24, 0.45).
narrative_ontology:measurement(exer_tr_t30, exercise_as_competence_maintenance__simulation_sufficiency_reading, theater_ratio, 30, 0.48).

% Extraction over time
narrative_ontology:measurement(exer_be_t0, exercise_as_competence_maintenance__simulation_sufficiency_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(exer_be_t6, exercise_as_competence_maintenance__simulation_sufficiency_reading, base_extractiveness, 6, 0.34).
narrative_ontology:measurement(exer_be_t12, exercise_as_competence_maintenance__simulation_sufficiency_reading, base_extractiveness, 12, 0.37).
narrative_ontology:measurement(exer_be_t18, exercise_as_competence_maintenance__simulation_sufficiency_reading, base_extractiveness, 18, 0.4).
narrative_ontology:measurement(exer_be_t24, exercise_as_competence_maintenance__simulation_sufficiency_reading, base_extractiveness, 24, 0.43).
narrative_ontology:measurement(exer_be_t30, exercise_as_competence_maintenance__simulation_sufficiency_reading, base_extractiveness, 30, 0.45).

% Suppression requirement over time
narrative_ontology:measurement(exer_su_t0, exercise_as_competence_maintenance__simulation_sufficiency_reading, suppression_requirement, 0, 0.45).
narrative_ontology:measurement(exer_su_t6, exercise_as_competence_maintenance__simulation_sufficiency_reading, suppression_requirement, 6, 0.49).
narrative_ontology:measurement(exer_su_t12, exercise_as_competence_maintenance__simulation_sufficiency_reading, suppression_requirement, 12, 0.53).
narrative_ontology:measurement(exer_su_t18, exercise_as_competence_maintenance__simulation_sufficiency_reading, suppression_requirement, 18, 0.56).
narrative_ontology:measurement(exer_su_t24, exercise_as_competence_maintenance__simulation_sufficiency_reading, suppression_requirement, 24, 0.58).
narrative_ontology:measurement(exer_su_t30, exercise_as_competence_maintenance__simulation_sufficiency_reading, suppression_requirement, 30, 0.6).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(exercise_as_competence_maintenance__simulation_sufficiency_reading, identity_coordination).
narrative_ontology:affects_constraint(exercise_as_competence_maintenance__simulation_sufficiency_reading, lived_catastrophe_necessity_reading).
narrative_ontology:affects_constraint(exercise_as_competence_maintenance__simulation_sufficiency_reading, hybrid_decay_reading).

% DUAL FORMULATION NOTE:
% Constraint family exercise_as_competence_maintenance: three readings of one kernel, each a separate story with its own epsilon, victim set, and classification. This story (simulation_sufficiency_reading) is the upstream, institutionally dominant reading - it is the premise the mandate structure actually encodes, so it is cited as evidence for the training standards both siblings contest. Its epsilon is authored lower than the lived_catastrophe reading would author for the same standing arrangement, because this reading treats simulation as genuine exercise; the sibling readings share the referent and disagree about it.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

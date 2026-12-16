% ============================================================================
% CONSTRAINT STORY: competence_exercise_validity__real_catastrophe_only
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-20
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_competence_exercise_validity__real_catastrophe_only, []).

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
    narrative_ontology:suppression_profile/2,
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
 *   constraint_id: competence_exercise_validity__real_catastrophe_only
 *   human_readable: Real-Event-Only Competence Validation Standard
 *   domain: safety_engineering/organizational_learning
 *
 * SUMMARY:
 *   A competence-validation standard widespread in safety-critical industry:
 *   because a simulator is a model and models omit what actually kills, only
 *   a real event counts as true exercise of competence, and in the absence of
 *   an event adequacy is presumed. The constraint's referent is the standing
 *   arrangement for validating operational competence. This file is one
 *   reading of the competence_exercise_validity kernel (siblings:
 *   simulation_as_proxy, continuous_refresh_hybrid), linked through
 *   network.affects_constraints. The readings share the referent but not the
 *   assessment: this one holds the gap is irreducible and therefore that the
 *   safety record is a survival record, while the siblings hold that
 *   simulation exercises enough to be evidentiary. Their epsilon values
 *   differ for that reason, not because they describe different arrangements.
 *   Structurally the arrangement is mixed: it performs real epistemic
 *   coordination, since it is the only standard a simulator's own assumptions
 *   cannot game, and it transfers the cost of the unexercised remainder onto
 *   parties who did not choose the test. The claimed type is authored
 *   independently of the metric profile; the engine computes the seat
 *   classifications.
 *
 * KEY AGENTS:
 *   - hazard_site_licensees: agenda setter and beneficiary (institutional/constrained) - files the adequacy claim, keeps the avoided validation cost, bears the event with bounded downside
 *   - control_room_crews: primary target (moderate/identity_locked) - the competence at issue, first on scene, first to die
 *   - exposed_communities: primary target (powerless/trapped) - the question is settled against them
 *   - licensing_authorities: agenda setter (institutional/constrained) - administers the criteria that keep simulation out of the validation column
 *   - simulation_training_providers: excluded (organized/constrained) - would supply admissible evidence if the criteria admitted it
 *   - dissenting_instructors: excluded (powerless/constrained) - report the drill gap and are answered with the doctrine
 *   - insurance_underwriters: observer (organized/mobile) - allocate the residual cost
 *   - accident_investigators: analytical observer - the only systematic post-event evidence
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(competence_exercise_validity__real_catastrophe_only, 0.55).
domain_priors:suppression_score(competence_exercise_validity__real_catastrophe_only, 0.42).
domain_priors:theater_ratio(competence_exercise_validity__real_catastrophe_only, 0.35).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(competence_exercise_validity__real_catastrophe_only, extractiveness, 0.55).
narrative_ontology:constraint_metric(competence_exercise_validity__real_catastrophe_only, suppression_requirement, 0.42).
narrative_ontology:constraint_metric(competence_exercise_validity__real_catastrophe_only, theater_ratio, 0.35).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(competence_exercise_validity__real_catastrophe_only, accessibility_collapse, 0.3).
narrative_ontology:constraint_metric(competence_exercise_validity__real_catastrophe_only, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(competence_exercise_validity__real_catastrophe_only, tangled_rope).
narrative_ontology:human_readable(competence_exercise_validity__real_catastrophe_only, "Real-Event-Only Competence Validation Standard").
narrative_ontology:topic_domain(competence_exercise_validity__real_catastrophe_only, "safety_engineering/organizational_learning").

domain_priors:requires_active_enforcement(competence_exercise_validity__real_catastrophe_only).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(competence_exercise_validity__real_catastrophe_only, '4f96f762-521d-4805-b9f6-7cf5de05ef06').
narrative_ontology:cs_kernel_codification('4f96f762-521d-4805-b9f6-7cf5de05ef06', distributed).
narrative_ontology:cs_authority_grounding('4f96f762-521d-4805-b9f6-7cf5de05ef06', practice).
narrative_ontology:cs_interpretation_layer_present('4f96f762-521d-4805-b9f6-7cf5de05ef06').
narrative_ontology:cs_reading_relation('4f96f762-521d-4805-b9f6-7cf5de05ef06', competence_exercise_validity__simulation_as_proxy, forecloses).
narrative_ontology:cs_reading_relation('4f96f762-521d-4805-b9f6-7cf5de05ef06', competence_exercise_validity__continuous_refresh_hybrid, coexists_with).
narrative_ontology:cs_axiom('4f96f762-521d-4805-b9f6-7cf5de05ef06', foundational, simulation_cannot_exercise_unmodeled_demands).
narrative_ontology:cs_axiom_status(simulation_cannot_exercise_unmodeled_demands, holdable).
narrative_ontology:cs_axiom_grounding('4f96f762-521d-4805-b9f6-7cf5de05ef06', simulation_cannot_exercise_unmodeled_demands, empirically_contingent).
narrative_ontology:cs_axiom('4f96f762-521d-4805-b9f6-7cf5de05ef06', secondary, survival_record_is_not_competence_evidence).
narrative_ontology:cs_axiom_status(survival_record_is_not_competence_evidence, holdable).
narrative_ontology:cs_axiom_grounding('4f96f762-521d-4805-b9f6-7cf5de05ef06', survival_record_is_not_competence_evidence, empirically_contingent).
narrative_ontology:cs_reference_frame('4f96f762-521d-4805-b9f6-7cf5de05ef06', unmediated_operational_experience_as_standard).
narrative_ontology:cs_drift_state('4f96f762-521d-4805-b9f6-7cf5de05ef06', contemporary_safety_case_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('4f96f762-521d-4805-b9f6-7cf5de05ef06', '').
narrative_ontology:cs_kernel_id(competence_exercise_validity__real_catastrophe_only, competence_exercise_validity).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(competence_exercise_validity__real_catastrophe_only, hazard_site_licensees).
narrative_ontology:constraint_victim(competence_exercise_validity__real_catastrophe_only, exposed_communities).
narrative_ontology:constraint_victim(competence_exercise_validity__real_catastrophe_only, control_room_crews).
narrative_ontology:constraint_vindicates(competence_exercise_validity__real_catastrophe_only, model_reality_gap_irreducibility).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Operates the hazardous facility and files the safety case. Decides what evidence of competence goes in: operating history, incident response, drill attendance. Under a standard where only real events count, its adequacy claim cannot be tested in the good years and its training budget is discretionary spending rather than a proof obligation. It keeps the saved cost while nothing happens and bears the event if one comes, with the downside bounded by insurance limits, corporate form, and the penalty schedule.
narrative_ontology:constraint_stakeholder(competence_exercise_validity__real_catastrophe_only, hazard_site_licensees, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(competence_exercise_validity__real_catastrophe_only, hazard_site_licensees, beneficiary).

% Reviews the safety case and decides whether the evidence is acceptable. It has no validated method for judging whether a simulator demonstrates competence, so it falls back on operating history and incident records. It administers the criteria that keep simulation out of the validation column, and its own legitimacy depends on never having approved an inadequate program before an event.
narrative_ontology:constraint_stakeholder(competence_exercise_validity__real_catastrophe_only, licensing_authorities, agenda_setter,
    institutional, generational, constrained, national).

% The people whose competence is at issue. They rehearse in simulators that omit the plant's drifted configuration, the absent shift supervisor, the smell and the noise; they say so and are told nothing short of the real thing counts. They are first on scene and first to be killed. Their professional identity is bound up with being capable, so conceding that the drills do not exercise them is costly, and leaving means losing the identity and the pension.
narrative_ontology:constraint_stakeholder(competence_exercise_validity__real_catastrophe_only, control_room_crews, payer,
    moderate, biographical, identity_locked, local).

% Live within the exclusion radius. Do not sit where acceptance criteria are written. Their exposure settles the adequacy question: if the competence was there, they are fine; if not, they find out first. Relocation is economically and culturally out of reach, so they stay and wait.
narrative_ontology:constraint_stakeholder(competence_exercise_validity__real_catastrophe_only, exposed_communities, payer,
    powerless, generational, trapped, local).

% Build high-fidelity simulators, scenario libraries, and instructor programs. Under this standard their product is inadmissible as evidence by definition, so their market is familiarization budgets. They would argue that fidelity can be audited and omitted variables can be named and addressed; they are not in the room where the criteria are written.
narrative_ontology:constraint_stakeholder(competence_exercise_validity__real_catastrophe_only, simulation_training_providers, excluded,
    organized, biographical, constrained, national).

% Price the residual risk. They want evidence that correlates with loss; where competence cannot be validated they price on loss history, a sparse and lagging signal. They neither run the site nor stand in the radius, but they allocate the cost.
narrative_ontology:constraint_stakeholder(competence_exercise_validity__real_catastrophe_only, insurance_underwriters, observer,
    organized, biographical, mobile, global).

% Reconstruct after the event what had never been exercised. They see training records beside the failure modes that were actually encountered, and their reports are the only systematic evidence about whether the event exercised competence or merely selected survivors. They have no authority over the standard.
narrative_ontology:constraint_stakeholder(competence_exercise_validity__real_catastrophe_only, accident_investigators, observer,
    analytical, generational, analytical, national).

% Run the drills and report that the scenarios omit the failure modes that matter. They are answered with the doctrine: nothing short of the real thing exercises competence, so the drill's inadequacy is not a defect to fix. Pushing it further risks their job; they have no standing in the acceptance process.
narrative_ontology:constraint_stakeholder(competence_exercise_validity__real_catastrophe_only, dissenting_instructors, excluded,
    powerless, biographical, constrained, local).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(competence_exercise_validity__real_catastrophe_only, hazard_site_licensees).
narrative_ontology:fixing_cost_class(competence_exercise_validity__real_catastrophe_only, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Aligns operators, regulators, insurers, and courts on when competence may be presumed. By tying validation to events rather than to models, it supplies a standard that no simulator's own assumptions can game, and it keeps the epistemic burden of proof conservative.
% TRANSFER_FUNCTION: Moves the cost of proving competence off the organizations that operate hazards and onto the people exposed to them: adequacy is presumed until an event, the event's cost is paid by whoever is present, the avoided validation spend stays with the licensee, and the adjudication cost stays with the regulator.
% ABSENT_VOICES: The exposed communities are represented only through the regulator; the crews who know the drills miss the real failure modes have no standing in the acceptance process; the simulation engineers who could name the omitted variables are excluded from the criteria. They would object that the test is being run on people who did not consent to it and cannot leave it.
% DISAPPEARANCE_RATIONALE: If the doctrine vanished overnight, acceptance criteria would have to be rewritten, drill and simulation budgets would expand and be audited, scenario providers would gain an evidentiary market, insurers would reprice, and licensees would have to demonstrate competence rather than record it. The safety-case economy is organized around it.
% FOUNDING_PROBLEM: Industrial catastrophes repeatedly falsified paper safety cases: models and drills certified systems that then failed in ways nobody had modeled, through unexpected interactions, human factors under stress, and configuration drift. The doctrine was the conservative response: trust only the event.
% FOUNDING_PROBLEM_CORROBORATION: Accident investigation boards, outside the beneficiary set, repeatedly document that simulated training did not cover the failure modes actually encountered, which attests the problem is live. The same investigations show the event did not exercise the competence of the dead, and post-event recurrence shows weak learning, which attests the doctrine's solution is dead or misspecified. Simulator-transfer researchers corroborate the contested middle. No corroboration of the strong status comes from anyone who bears the event.
narrative_ontology:disappearance_verdict(competence_exercise_validity__real_catastrophe_only, world_rearranges).
narrative_ontology:founding_problem_status(competence_exercise_validity__real_catastrophe_only, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(competence_exercise_validity__real_catastrophe_only, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(competence_exercise_validity__real_catastrophe_only, 'none', 1).
narrative_ontology:epsilon_provenance(competence_exercise_validity__real_catastrophe_only, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(competence_exercise_validity__real_catastrophe_only_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(competence_exercise_validity__real_catastrophe_only, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(competence_exercise_validity__real_catastrophe_only_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The claim and the metrics are independent authored facts. Extractiveness 0.55, rising across the interval from 0.42: the arrangement's cost is not the drills it runs but the remainder it leaves unexercised, and that remainder is closed by events whose cost falls on people who did not choose the test while the avoided validation spend stays with the licensee. Suppression 0.42: nothing is criminalized, but simulation-based evidence is inadmissible in the safety case, dissenters have no standing, and a crew member who concedes the drills are inadequate damages their own professional standing. Theater ratio 0.35: the drill program is real work, but a growing share is documentation and checkbox exercise that would not change any outcome, and the doctrine itself is maintained more by rhetorical force than by active testing. Accessibility collapse 0.30: the alternative readings are widely practiced and technically available, so understanding the constraint does not close them off. Resistance 0.55: simulator providers, crews, transfer researchers, and parts of the regulator push back. Both tracked metrics are sampled on one shared grid (t = 0, 5, 10, 15, 20, 25, 30) so no metric is absent where another is present.
 *
 * PERSPECTIVAL GAP:
 *   Seat divergence is structural, not attitudinal. From the licensee seat (institutional power, constrained exit, national scope) the standard is prudent humility: it refuses to certify adequacy from a model and keeps the burden of proof conservative; the licensee is a declared beneficiary, so the engine derives a low directionality and a subsidized effective extraction. From the crew seat (moderate power, identity-locked exit, local scope) the same standard is a refusal to look at what they already know is missing; the identity lock pushes them toward full-target directionality, so their effective extraction is amplified. From the community seat (powerless, trapped, local) it is a deferred sentence with no voice in the criteria. From the regulator seat (institutional, constrained) it is the only defensible posture toward an unanswerable adjudication. Same constraint, four computed positions.
 *
 * DIRECTIONALITY LOGIC:
 *   The beneficiary declaration places hazard_site_licensees near d = 0: the arrangement relieves them of a validation obligation and leaves them the residual cost saving; their constrained exit keeps them from the extreme beneficiary end. Victims exposed_communities and control_room_crews are declared targets: the community is trapped and powerless, near d = 1, and the crew's identity lock pushes it toward the full-target end despite moderate power. Simulation providers are excluded rather than coordinated or targeted, so no directionality is derived for them; underwriters and investigators are analytical seats. No override is declared, because the beneficiary/victim declarations plus exit modulation already express the positions, and an override on the institutional atom would blur the licensee and the regulator together.
 *
 * MANDATROPHY ANALYSIS:
 *   Reading the arrangement as pure coordination would miss that the unexercised remainder is not paid by the parties who decide the standard. Reading it as pure extraction would miss that the model-reality gap is real and that the standard coordinates a genuine epistemic problem no model-based standard can solve. Tangled rope holds both: the same fact, that only an event exercises the unmodeled, both protects the public in principle and shifts the cost of finding out onto them. On the R5 mismatch read, the founding problem is contested and the disappearance verdict is world_rearranges, so the zombie flag does not fire; the arrangement is load-bearing even where its mandate is disputed. A dead status against world_rearranges would be the capture signal.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement between this kernel''s readings actually located: in the fidelity of the stimulus (real versus simulated) or in the demand structure of the exercise (novelty, stakes, ambiguity, social coordination)?',
    'Compare transfer outcomes from high-fidelity simulation against outcomes from real events over the same competence set, and code incident reports for which demand dimensions the real event exercised that the drill did not.',
    'If demand structure is the operative variable, this reading''s premise collapses into a simulation-design problem and continuous_refresh_hybrid gains; if fidelity is irreducible, real_catastrophe_only stands.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Locates the kernel disagreement for the real_catastrophe_only reading.').

omega_variable(
    catastrophe_as_teacher,
    'Does catastrophe actually exercise competence in the survivors, or does it mainly select and destroy the people who had it?',
    'Longitudinal analysis of post-event organizational performance: whether safety indicators improve after an event or regress to the prior trend once the event cohort leaves.',
    'If catastrophe mostly destroys rather than exercises, the reading''s validation claim is empty and the arrangement reduces to cost transfer onto the exposed.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(catastrophe_as_teacher, empirical, 'Whether the real event teaches or only selects.').

omega_variable(
    simulation_fidelity_frontier,
    'How much of the relevant competence can current simulation exercise, and is the frontier moving?',
    'Transfer-of-training studies and incident comparison on specific competence classes: diagnosis under ambiguity, team coordination under surprise, procedural recall.',
    'If simulation covers most competences the strong reading is over-broad; if it covers only peripheral ones the reading is approximately right.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(simulation_fidelity_frontier, empirical, 'The size of the simulation gap.').

omega_variable(
    naturalness_of_the_model_gap,
    'Is the model-reality gap a structural feature of the world or a current engineering limitation?',
    'Conceptual: whether any model can, by construction, represent the unmodeled interaction that produces novel failure.',
    'Structural means the constraint has natural-law content and the extraction lives only in its institutional use; an engineering limitation means it is a scaffold for underinvestment.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(naturalness_of_the_model_gap, conceptual, 'Natural limit versus engineering limit for the unmodeled remainder.').

omega_variable(
    cost_bearer_asymmetry,
    'Does the value of untestable adequacy accrue to the licensee while the event cost falls on the exposed, and is that asymmetry actually bounded by insurance, corporate form, and penalties?',
    'Compare insurance limits, corporate structure, and penalty schedules against the tail cost of a major event.',
    'If bounded, the arrangement is a net expected-value transfer to licensees and the mixed reading is confirmed; if unbounded, the licensee shares the risk and the beneficiary declaration weakens.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(cost_bearer_asymmetry, empirical, 'Whether the cost asymmetry is real or absorbed by the licensee.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(competence_exercise_validity__real_catastrophe_only, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(comp_tr_t0, competence_exercise_validity__real_catastrophe_only, theater_ratio, 0, 0.18).
narrative_ontology:measurement(comp_tr_t5, competence_exercise_validity__real_catastrophe_only, theater_ratio, 5, 0.22).
narrative_ontology:measurement(comp_tr_t10, competence_exercise_validity__real_catastrophe_only, theater_ratio, 10, 0.26).
narrative_ontology:measurement(comp_tr_t15, competence_exercise_validity__real_catastrophe_only, theater_ratio, 15, 0.29).
narrative_ontology:measurement(comp_tr_t20, competence_exercise_validity__real_catastrophe_only, theater_ratio, 20, 0.32).
narrative_ontology:measurement(comp_tr_t25, competence_exercise_validity__real_catastrophe_only, theater_ratio, 25, 0.34).
narrative_ontology:measurement(comp_tr_t30, competence_exercise_validity__real_catastrophe_only, theater_ratio, 30, 0.35).

% Extraction over time
narrative_ontology:measurement(comp_be_t0, competence_exercise_validity__real_catastrophe_only, base_extractiveness, 0, 0.42).
narrative_ontology:measurement(comp_be_t5, competence_exercise_validity__real_catastrophe_only, base_extractiveness, 5, 0.45).
narrative_ontology:measurement(comp_be_t10, competence_exercise_validity__real_catastrophe_only, base_extractiveness, 10, 0.48).
narrative_ontology:measurement(comp_be_t15, competence_exercise_validity__real_catastrophe_only, base_extractiveness, 15, 0.5).
narrative_ontology:measurement(comp_be_t20, competence_exercise_validity__real_catastrophe_only, base_extractiveness, 20, 0.52).
narrative_ontology:measurement(comp_be_t25, competence_exercise_validity__real_catastrophe_only, base_extractiveness, 25, 0.54).
narrative_ontology:measurement(comp_be_t30, competence_exercise_validity__real_catastrophe_only, base_extractiveness, 30, 0.55).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(competence_exercise_validity__real_catastrophe_only, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(competence_exercise_validity__real_catastrophe_only, enforcement_mechanism).
narrative_ontology:affects_constraint(competence_exercise_validity__real_catastrophe_only, competence_exercise_validity__simulation_as_proxy).
narrative_ontology:affects_constraint(competence_exercise_validity__real_catastrophe_only, competence_exercise_validity__continuous_refresh_hybrid).

% DUAL FORMULATION NOTE:
% Kernel decomposition: all three stories share one referent (how safety-critical competence is validated) and one kernel (competence_exercise_validity), but assess it differently. This reading assigns the higher epsilon because it treats the unexercised remainder as a cost paid by the exposed; simulation_as_proxy assigns a different epsilon because it treats drills as genuine exercise, leaving only the residual gap as cost; continuous_refresh_hybrid sits between, treating drills as real but insufficient without continuous cycles. The readings are linked, not merged: each is epsilon-invariant on its own.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

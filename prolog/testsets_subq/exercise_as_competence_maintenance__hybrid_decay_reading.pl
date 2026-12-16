% ============================================================================
% CONSTRAINT STORY: exercise_as_competence_maintenance__hybrid_decay_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-13
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_exercise_as_competence_maintenance__hybrid_decay_reading, []).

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
    constraint_indexing:directionality_override/3,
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
 *   constraint_id: exercise_as_competence_maintenance__hybrid_decay_reading
 *   human_readable: Exercise Credit as Competence Certification (hybrid decay reading)
 *   domain: safety_engineering/organizational_learning/crisis_preparedness
 *
 * SUMMARY:
 *   Regulated safety-critical organizations maintain emergency competence
 *   through mandated simulation exercises: scripted simulator scenarios,
 *   tabletop drills, full-scale rehearsals, and audited documentation. This
 *   reading holds that the competence kernel is component-heterogeneous. The
 *   procedural component -- checklist execution, role assignment,
 *   communications discipline, equipment familiarization, team muscle memory
 *   -- is genuinely exercised by simulation and is partially retained. The
 *   judgment component -- appraisal under genuine stakes, improvisation when
 *   the script runs out, accepting irreversible consequences with incomplete
 *   information -- is not exercised by simulation, and it decays with disuse.
 *   The certification record attests to competence as a whole regardless. The
 *   constraint is the exercise-credit regime and the doctrine supporting it:
 *   rehearsal is converted into a credential that covers both components, and
 *   the people who bear the consequences of the unexercised component are not
 *   the people who decide what counts as an exercise.
 *
 * KEY AGENTS:
 *   - KEY AGENTS (by structural relationship):
 *   - oversight_regulators: agenda setter (institutional/constrained) -- writes exercise requirements, credits simulation, audits records
 *   - licensee_operators: primary beneficiary and drill administrator (organized/constrained) -- collects license continuation and liability transfer
 *   - exercise_and_compliance_vendors: beneficiary (organized/mobile) -- collects mandate-derived revenue
 *   - control_room_operators: primary target (moderate/identity_locked) -- bears drill labor and judgment decay
 *   - fenceline_communities: target (powerless/trapped) -- bears tail risk with no seat
 *   - human_factors_researchers: excluded (moderate/analytical) -- would contest transfer validity but has no entry into the record
 *   - post_incident_investigators: analytical observer (analytical/analytical) -- sees both components only after the harm
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(exercise_as_competence_maintenance__hybrid_decay_reading, 0.55).
domain_priors:suppression_score(exercise_as_competence_maintenance__hybrid_decay_reading, 0.6).
domain_priors:theater_ratio(exercise_as_competence_maintenance__hybrid_decay_reading, 0.5).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(exercise_as_competence_maintenance__hybrid_decay_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(exercise_as_competence_maintenance__hybrid_decay_reading, suppression_requirement, 0.6).
narrative_ontology:constraint_metric(exercise_as_competence_maintenance__hybrid_decay_reading, theater_ratio, 0.5).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(exercise_as_competence_maintenance__hybrid_decay_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(exercise_as_competence_maintenance__hybrid_decay_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(exercise_as_competence_maintenance__hybrid_decay_reading, tangled_rope).
narrative_ontology:human_readable(exercise_as_competence_maintenance__hybrid_decay_reading, "Exercise Credit as Competence Certification (hybrid decay reading)").
narrative_ontology:topic_domain(exercise_as_competence_maintenance__hybrid_decay_reading, "safety_engineering/organizational_learning/crisis_preparedness").

domain_priors:requires_active_enforcement(exercise_as_competence_maintenance__hybrid_decay_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(exercise_as_competence_maintenance__hybrid_decay_reading, 'e24d3e53-b5ec-4413-a452-9a91cb3cc840').
narrative_ontology:cs_kernel_codification('e24d3e53-b5ec-4413-a452-9a91cb3cc840', formalized).
narrative_ontology:cs_authority_grounding('e24d3e53-b5ec-4413-a452-9a91cb3cc840', expertise).
narrative_ontology:cs_interpretation_layer_present('e24d3e53-b5ec-4413-a452-9a91cb3cc840').
narrative_ontology:cs_reading_relation('e24d3e53-b5ec-4413-a452-9a91cb3cc840', exercise_as_competence_maintenance__simulation_sufficiency_reading, forecloses).
narrative_ontology:cs_reading_relation('e24d3e53-b5ec-4413-a452-9a91cb3cc840', exercise_as_competence_maintenance__lived_catastrophe_necessity_reading, influences).
narrative_ontology:cs_axiom('e24d3e53-b5ec-4413-a452-9a91cb3cc840', foundational, competence_kernel_is_component_heterogeneous).
narrative_ontology:cs_axiom_status(competence_kernel_is_component_heterogeneous, holdable).
narrative_ontology:cs_axiom_grounding('e24d3e53-b5ec-4413-a452-9a91cb3cc840', competence_kernel_is_component_heterogeneous, empirically_contingent).
narrative_ontology:cs_axiom('e24d3e53-b5ec-4413-a452-9a91cb3cc840', foundational, simulation_exercises_procedure_not_judgment_under_stakes).
narrative_ontology:cs_axiom_status(simulation_exercises_procedure_not_judgment_under_stakes, holdable).
narrative_ontology:cs_axiom_grounding('e24d3e53-b5ec-4413-a452-9a91cb3cc840', simulation_exercises_procedure_not_judgment_under_stakes, empirically_contingent).
narrative_ontology:cs_axiom('e24d3e53-b5ec-4413-a452-9a91cb3cc840', secondary, certification_masks_the_unexercised_component).
narrative_ontology:cs_axiom_status(certification_masks_the_unexercised_component, holdable).
narrative_ontology:cs_axiom_grounding('e24d3e53-b5ec-4413-a452-9a91cb3cc840', certification_masks_the_unexercised_component, conventional).
narrative_ontology:cs_reference_frame('e24d3e53-b5ec-4413-a452-9a91cb3cc840', dual_component_competence_kernel).
narrative_ontology:cs_drift_state('e24d3e53-b5ec-4413-a452-9a91cb3cc840', contemporary_high_fidelity_simulation_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('e24d3e53-b5ec-4413-a452-9a91cb3cc840', '').
narrative_ontology:cs_kernel_id(exercise_as_competence_maintenance__hybrid_decay_reading, exercise_as_competence_maintenance).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(exercise_as_competence_maintenance__hybrid_decay_reading, licensee_operators).
narrative_ontology:constraint_beneficiary(exercise_as_competence_maintenance__hybrid_decay_reading, exercise_and_compliance_vendors).
narrative_ontology:constraint_victim(exercise_as_competence_maintenance__hybrid_decay_reading, control_room_operators).
narrative_ontology:constraint_victim(exercise_as_competence_maintenance__hybrid_decay_reading, fenceline_communities).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(exercise_as_competence_maintenance__hybrid_decay_reading, control_room_operators).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Write the exercise requirements, credit simulated hours toward compliance, and audit records rather than response capability. Their mandate and budget rest on the regime they administer, and the certification they grant transfers operating risk to licensees. If the exercises were shown not to exercise what they certify, the legitimacy of the whole arrangement would be at stake.
narrative_ontology:constraint_stakeholder(exercise_as_competence_maintenance__hybrid_decay_reading, oversight_regulators, agenda_setter,
    institutional, generational, constrained, national).

% Run the mandated exercises and produce the records. They receive license continuation, a defensible liability posture, and a workforce whose procedures stay sharp. They carry drill hours and simulator upkeep as costs they would drop if the requirement vanished, and they cannot exit the regime -- operating without the credential is not an option.
narrative_ontology:constraint_stakeholder(exercise_as_competence_maintenance__hybrid_decay_reading, licensee_operators, beneficiary,
    organized, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(exercise_as_competence_maintenance__hybrid_decay_reading, licensee_operators, agenda_setter).

% Supply simulators, scenario packages, instructor services, and documentation tooling. Demand is set by the regulatory requirement rather than by demonstrated training outcomes, so their position is stable and their exit is easy: they can sell into any jurisdiction that credits simulation.
narrative_ontology:constraint_stakeholder(exercise_as_competence_maintenance__hybrid_decay_reading, exercise_and_compliance_vendors, beneficiary,
    organized, biographical, mobile, national).

% Sit through recurring drill cycles, perform scripted scenarios under observation, and pass evaluations. Their procedural fluency is genuinely refreshed; the judgment they would need when an event departs from the script is not practiced, and the evaluation cannot distinguish the two. Their professional identity is fused with being qualified: saying that drills do not build judgment reads as saying they are not good at their job, and their career depends on the record staying clean.
narrative_ontology:constraint_stakeholder(exercise_as_competence_maintenance__hybrid_decay_reading, control_room_operators, payer,
    moderate, biographical, identity_locked, local).
narrative_ontology:stakeholder_secondary_role(exercise_as_competence_maintenance__hybrid_decay_reading, control_room_operators, beneficiary).

% Live near the facility and bear the tail risk of a response that has never been tested against an unscripted event. They receive assurance in the form of published exercise records, have no seat in the credit process, and cannot inspect the drills or relocate at will. When the unexercised component fails, the harm reaches them before anyone else.
narrative_ontology:constraint_stakeholder(exercise_as_competence_maintenance__hybrid_decay_reading, fenceline_communities, payer,
    powerless, generational, trapped, local).

% Study whether drill performance transfers to real emergencies and argue that evaluation measures recall and compliance rather than judgment. They sit outside the regulatory credit framework: they can publish, but their findings do not enter the certification record, and the regime has no obligation to answer them.
narrative_ontology:constraint_stakeholder(exercise_as_competence_maintenance__hybrid_decay_reading, human_factors_researchers, excluded,
    moderate, biographical, analytical, national).

% Reconstruct after an event whether the response failed through procedure error or through collapse of judgment under uncertainty. The accident record is the one place where both components become visible at once, and their findings arrive after the harm has landed.
narrative_ontology:constraint_stakeholder(exercise_as_competence_maintenance__hybrid_decay_reading, post_incident_investigators, observer,
    analytical, immediate, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(exercise_as_competence_maintenance__hybrid_decay_reading, licensee_operators).
narrative_ontology:fixing_cost_class(exercise_as_competence_maintenance__hybrid_decay_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Standardizes procedural execution across shifts, sites, and outside responders: role assignment, communications discipline, checklist use, equipment familiarization, and shared hazard recognition, so that a real emergency is met by a predictable, interoperable response instead of improvised confusion.
% TRANSFER_FUNCTION: Moves labor, attention, and money: operator time and psychological load into recurring drill cycles; compliance spending from licensees to vendors; residual risk from the licensee to the communities near the facility; and a 'certified competent' credential from the exercise record back to the people who will actually face the emergency.
% ABSENT_VOICES: Fenceline communities would contest whether published exercise records assure anything about an unscripted event, but they have no seat in the credit process. Human-factors researchers who study drill transfer would argue that the evaluation measures recall rather than judgment, but their findings cannot enter the record. Operators who doubt the realism of the drills are present but speak off-record, because attributed doubt is career-limiting.
% DISAPPEARANCE_RATIONALE: Without the exercise regime, cross-shift role coordination, responder interface protocols, and equipment familiarity would degrade and organizations would have to rebuild them another way. The procedural component genuinely depends on the arrangement. The judgment component would not be created by its absence either -- the arrangement maintains it only incidentally -- but the world would still rearrange around the loss of the procedural coordination.
% FOUNDING_PROBLEM: Industrial catastrophes showed that integrated emergency response had never actually been rehearsed: procedures existed on paper, shifts had not practiced together, equipment had not been operated under stress, and off-site responders had no shared interface with the facility.
% FOUNDING_PROBLEM_CORROBORATION: The regulator and licensees attest that current exercise requirements address the founding problem and cite the record of completed drills. Corroboration from outside the benefiting parties points the other way on the judgment component: post-incident investigations repeatedly find crews with current credentials facing decision problems the drills never posed, and human-factors research outside the credit framework attests that drill performance transfers weakly to unscripted events. Communities and labor representatives contest sufficiency. The procedural component's founding problem is widely attested as substantially solved; the judgment component's is not.
narrative_ontology:disappearance_verdict(exercise_as_competence_maintenance__hybrid_decay_reading, world_rearranges).
narrative_ontology:founding_problem_status(exercise_as_competence_maintenance__hybrid_decay_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(exercise_as_competence_maintenance__hybrid_decay_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(exercise_as_competence_maintenance__hybrid_decay_reading, 'none', 1).
narrative_ontology:epsilon_provenance(exercise_as_competence_maintenance__hybrid_decay_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(exercise_as_competence_maintenance__hybrid_decay_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(exercise_as_competence_maintenance__hybrid_decay_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(exercise_as_competence_maintenance__hybrid_decay_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.55: the regime delivers real procedural maintenance, so this is not pure extraction, but the labor, attention, and career risk it consumes are converted into assurance that exceeds what is exercised. Suppression at 0.60 reflects that questioning drill adequacy is professionally risky for the people best positioned to know, and that affected communities and outside researchers have no entry point into the credit process. Theater ratio at 0.50: a substantial share of drill activity is scripted performance for auditors -- documented scenarios, pass/fail evaluations, records -- while a substantial share is real practice in coordination. Accessibility collapse at 0.45: unannounced drills, real decision authority, and mentored exposure to consequential judgment are not unavailable, they are simply not creditable, so alternatives persist but are structurally discouraged. Resistance at 0.45: operators, unions, communities, and human-factors researchers push back, but the pushback is dispersed and has no route into the record. Temporal measurements run on one shared grid across the interval, rising as the simulation-credited fraction of required hours grows and the documentation burden grows with it.
 *
 * PERSPECTIVAL GAP:
 *   From the regulator's and licensee's seats the arrangement is a coordination success: procedures are standardized, crews rehearse together, and a record exists that can be audited. From the operator's seat it is recurring scripted performance under observation, where the competence being evaluated is the competence to be evaluated; the judgment they would need in a real event is neither practiced nor assessed, and saying so is a career risk. From the fenceline community's seat it is an assurance apparatus that produces documents rather than capability, and the residual risk is theirs. The engine computes these seat differences from the structural data; this narrative does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   licensee_operators and exercise_and_compliance_vendors are declared beneficiaries. The licensee converts mandated drill labor into license continuation and a defensible liability posture; the vendor converts the mandate into revenue. Both should derive d near the beneficiary end, the vendor more so than the licensee because the vendor's exit is mobile while the licensee is constrained to the regime. control_room_operators and fenceline_communities are declared victims and should derive toward the target end for different reasons: operators are constrained rather than trapped in the employment sense, but they are identity_locked to a qualification that defines their professional self, which pushes their d toward the full-target end; communities are powerless, trapped, and exposed to harm they cannot see or price, which places them nearest the full-target end. human_factors_researchers are excluded rather than targeted -- their exclusion protects the framing and does not extract from them directly -- so no override is needed for moderate power. oversight_regulators collect no rents, but their mandate, budget, and liability posture depend on the arrangement continuing, so the symmetric fallback for the institutional seat would misstate them; an explicit override places the institutional seat at d = 0.35.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding mandate was integrated response competence. The regime now certifies procedural currency. Whether that is mandatrophy depends on which component the mandate covered: if it was procedural interoperability, the mandate is live and reasonably well served, and this is not a degraded arrangement. If it was response capability under uncertainty, then simulation-only credit is a proxy that has displaced the goal, and the cost of admitting it -- every past incident certified as adequately prepared -- is why the arrangement persists and why fixing it is prohibitive for whoever could fix it. The tangled_rope classification rather than snare is deliberate: real coordination is delivered alongside the asymmetric distribution of assurance and risk, and the extraction is a byproduct of measuring the measurable component rather than the purpose of the structure.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_under_determination,
    'Which reading of the exercise_as_competence_maintenance kernel is correct: that simulation sufficiently exercises competence, that only lived catastrophe exercises it, or that the kernel is component-heterogeneous with simulation maintaining procedure while judgment decays?',
    'Component-resolved transfer studies separating procedural recall from judgment performance, comparing simulation-only maintenance against simulation plus mentored real-stakes decision exposure; longitudinal incident data on certified crews.',
    'Under simulation_sufficiency the victim set is empty and the constraint is a rope; under lived_catastrophe_necessity the non-exercised component dominates and extraction is high for everyone exposed; under this hybrid_decay reading procedural coordination is real while the victim set is those harmed by the non-simulated component -- a tangled rope.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_under_determination, conceptual, 'Which reading of the competence-maintenance kernel this constraint instantiates.').

omega_variable(
    judgment_decay_rate,
    'How fast does judgment-under-stakes capacity decay relative to procedural retention, and is it recoverable by any simulation-adjacent method?',
    'Longitudinal performance in unscripted, unannounced scenarios with real (though bounded) consequences, measured against procedural scores from the same crews; comparison with crews that have recent real-event exposure.',
    'Slow decay or high recoverability would shrink the victim set and move the constraint toward rope; fast, low-recoverability decay widens the gap between certified and actual competence and raises extraction for downstream parties.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(judgment_decay_rate, empirical, 'Rate and recoverability of judgment decay under simulation-only maintenance.').

omega_variable(
    suppression_mechanism_ambiguity,
    'Is the suppression that keeps operators from contesting drill adequacy structural (employment, licensing, confidentiality) or internalized (professional identity fused with qualification, belief that difficulty reflects personal inadequacy)?',
    'Post-exit trajectory: whether former operators still defend the regime after leaving; anonymous versus attributed testimony; comparison of union-represented and at-will workforces.',
    'If internalized, effective suppression is higher than the structural measure and the identity_locked exit is doing most of the work; if structural, exit options are the binding constraint and removing retaliation risk would open contestation.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_ambiguity, empirical, 'Structural versus internalized suppression of dissent about drill adequacy.').

omega_variable(
    incentive_confound_for_decay,
    'Is the unexercised judgment component a property of simulation as a medium, or of a blame-and-retrain culture that punishes exercised judgment regardless of medium?',
    'Compare jurisdictions or organizations with the same simulation hours but different error-justification policies; observe whether decision authority in drills differs when mistakes are non-punitive.',
    'If the cause is the incentive structure rather than the medium, high-fidelity simulation could exercise judgment once consequences are restructured, and the extraction is attributable to the organization''s liability posture rather than to the exercise method.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(incentive_confound_for_decay, empirical, 'Whether judgment is unexercised because of the medium or because of the blame structure around it.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(exercise_as_competence_maintenance__hybrid_decay_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(exer_tr_t0, exercise_as_competence_maintenance__hybrid_decay_reading, theater_ratio, 0, 0.22).
narrative_ontology:measurement(exer_tr_t6, exercise_as_competence_maintenance__hybrid_decay_reading, theater_ratio, 6, 0.28).
narrative_ontology:measurement(exer_tr_t12, exercise_as_competence_maintenance__hybrid_decay_reading, theater_ratio, 12, 0.34).
narrative_ontology:measurement(exer_tr_t18, exercise_as_competence_maintenance__hybrid_decay_reading, theater_ratio, 18, 0.4).
narrative_ontology:measurement(exer_tr_t24, exercise_as_competence_maintenance__hybrid_decay_reading, theater_ratio, 24, 0.45).
narrative_ontology:measurement(exer_tr_t30, exercise_as_competence_maintenance__hybrid_decay_reading, theater_ratio, 30, 0.5).

% Extraction over time
narrative_ontology:measurement(exer_be_t0, exercise_as_competence_maintenance__hybrid_decay_reading, base_extractiveness, 0, 0.38).
narrative_ontology:measurement(exer_be_t6, exercise_as_competence_maintenance__hybrid_decay_reading, base_extractiveness, 6, 0.43).
narrative_ontology:measurement(exer_be_t12, exercise_as_competence_maintenance__hybrid_decay_reading, base_extractiveness, 12, 0.47).
narrative_ontology:measurement(exer_be_t18, exercise_as_competence_maintenance__hybrid_decay_reading, base_extractiveness, 18, 0.5).
narrative_ontology:measurement(exer_be_t24, exercise_as_competence_maintenance__hybrid_decay_reading, base_extractiveness, 24, 0.53).
narrative_ontology:measurement(exer_be_t30, exercise_as_competence_maintenance__hybrid_decay_reading, base_extractiveness, 30, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(exer_su_t0, exercise_as_competence_maintenance__hybrid_decay_reading, suppression_requirement, 0, 0.4).
narrative_ontology:measurement(exer_su_t6, exercise_as_competence_maintenance__hybrid_decay_reading, suppression_requirement, 6, 0.46).
narrative_ontology:measurement(exer_su_t12, exercise_as_competence_maintenance__hybrid_decay_reading, suppression_requirement, 12, 0.51).
narrative_ontology:measurement(exer_su_t18, exercise_as_competence_maintenance__hybrid_decay_reading, suppression_requirement, 18, 0.55).
narrative_ontology:measurement(exer_su_t24, exercise_as_competence_maintenance__hybrid_decay_reading, suppression_requirement, 24, 0.58).
narrative_ontology:measurement(exer_su_t30, exercise_as_competence_maintenance__hybrid_decay_reading, suppression_requirement, 30, 0.6).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(exercise_as_competence_maintenance__hybrid_decay_reading, identity_coordination).
narrative_ontology:affects_constraint(exercise_as_competence_maintenance__hybrid_decay_reading, exercise_as_competence_maintenance__simulation_sufficiency_reading).
narrative_ontology:affects_constraint(exercise_as_competence_maintenance__hybrid_decay_reading, exercise_as_competence_maintenance__lived_catastrophe_necessity_reading).

% DUAL FORMULATION NOTE:
% Family decomposition of the exercise_as_competence_maintenance kernel: this hybrid_decay reading shares the kernel with simulation_sufficiency_reading and lived_catastrophe_necessity_reading but assigns a different epsilon and a different victim set, because the readings disagree about which component of the kernel simulation can exercise. They are linked rather than merged so each reading keeps a single stable epsilon.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(exercise_as_competence_maintenance__hybrid_decay_reading, institutional, 0.35).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

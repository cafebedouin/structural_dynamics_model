% ============================================================================
% CONSTRAINT STORY: competence_exercise_requirement__catastrophe_as_necessary_anchor
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_competence_exercise_requirement__catastrophe_as_necessary_anchor, []).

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
 *   constraint_id: competence_exercise_requirement__catastrophe_as_necessary_anchor
 *   human_readable: Catastrophe-Anchor Competence Maintenance Doctrine
 *   domain: safety_engineering/organizational_learning
 *
 * SUMMARY:
 *   A standing doctrine in high-consequence operations holds that the
 *   competence kernel of an operator is maintained by real catastrophic
 *   events or genuine near-misses, and that simulation, however faithful,
 *   only informs without exercising: one knows about the fire but has not
 *   been in it. The doctrine organizes certification hours, promotion boards,
 *   near-miss accounting, insurance experience-rating, and the moral
 *   authority of veterans. Its coordination function is real: rare events are
 *   the only teacher of rare events, and someone has to be ready the next
 *   time. Its extraction is also real: the exercise is purchased with the
 *   risk of the least powerful people in the room, trainees and the served
 *   public, who do not consent and cannot inspect the record. Active
 *   enforcement, in the form of live-hours rules and cultural gatekeeping, is
 *   what holds the arrangement together, not participant preference. The
 *   story is authored as a tangled rope: a genuine coordination structure and
 *   an asymmetric transfer operating through the same mechanism.
 *
 * KEY AGENTS:
 *   - certification_and_licensing_authorities: agenda setter (institutional power, constrained exit) - write and enforce live-event requirements
 *   - operating_organizations: beneficiary (institutional power, constrained exit) - receive trained crews at operating cost rather than capital cost
 *   - veteran_operators: beneficiary and cultural agenda setter (powerful power, mobile exit) - hold the non-substitutable experience
 *   - trainee_operators: primary target (powerless power, constrained exit) - mandatory live exposure to acquire the credential
 *   - exposed_public: primary target (powerless power, trapped exit) - bear the risk of live exercise without consent
 *   - simulation_and_human_factors_researchers: excluded alternative-knowledge seat (moderate power, constrained exit) - produce the transfer evidence the doctrine discounts
 *   - accident_investigation_boards: analytical observer (institutional power, analytical exit) - witness decay and event-learning after the fact
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(competence_exercise_requirement__catastrophe_as_necessary_anchor, 0.56).
domain_priors:suppression_score(competence_exercise_requirement__catastrophe_as_necessary_anchor, 0.47).
domain_priors:theater_ratio(competence_exercise_requirement__catastrophe_as_necessary_anchor, 0.34).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(competence_exercise_requirement__catastrophe_as_necessary_anchor, extractiveness, 0.56).
narrative_ontology:constraint_metric(competence_exercise_requirement__catastrophe_as_necessary_anchor, suppression_requirement, 0.47).
narrative_ontology:constraint_metric(competence_exercise_requirement__catastrophe_as_necessary_anchor, theater_ratio, 0.34).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(competence_exercise_requirement__catastrophe_as_necessary_anchor, accessibility_collapse, 0.41).
narrative_ontology:constraint_metric(competence_exercise_requirement__catastrophe_as_necessary_anchor, resistance, 0.58).

% --- Constraint claim ---
narrative_ontology:constraint_claim(competence_exercise_requirement__catastrophe_as_necessary_anchor, tangled_rope).
narrative_ontology:human_readable(competence_exercise_requirement__catastrophe_as_necessary_anchor, "Catastrophe-Anchor Competence Maintenance Doctrine").
narrative_ontology:topic_domain(competence_exercise_requirement__catastrophe_as_necessary_anchor, "safety_engineering/organizational_learning").

domain_priors:requires_active_enforcement(competence_exercise_requirement__catastrophe_as_necessary_anchor).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(competence_exercise_requirement__catastrophe_as_necessary_anchor, 'c1572810-c686-4487-ad75-cba26da88388').
narrative_ontology:cs_kernel_codification('c1572810-c686-4487-ad75-cba26da88388', distributed).
narrative_ontology:cs_authority_grounding('c1572810-c686-4487-ad75-cba26da88388', practice).
narrative_ontology:cs_interpretation_layer_present('c1572810-c686-4487-ad75-cba26da88388').
narrative_ontology:cs_reading_relation('c1572810-c686-4487-ad75-cba26da88388', competence_exercise_requirement__simulation_as_adequate_exercise, forecloses).
narrative_ontology:cs_reading_relation('c1572810-c686-4487-ad75-cba26da88388', competence_exercise_requirement__hybrid_dependency, influences).
narrative_ontology:cs_axiom('c1572810-c686-4487-ad75-cba26da88388', foundational, real_consequence_is_the_irreducible_exercise).
narrative_ontology:cs_axiom_status(real_consequence_is_the_irreducible_exercise, holdable).
narrative_ontology:cs_axiom_grounding('c1572810-c686-4487-ad75-cba26da88388', real_consequence_is_the_irreducible_exercise, empirically_contingent).
narrative_ontology:cs_axiom('c1572810-c686-4487-ad75-cba26da88388', secondary, simulation_transfer_is_bounded_for_rare_events).
narrative_ontology:cs_axiom_status(simulation_transfer_is_bounded_for_rare_events, holdable).
narrative_ontology:cs_axiom_grounding('c1572810-c686-4487-ad75-cba26da88388', simulation_transfer_is_bounded_for_rare_events, empirically_contingent).
narrative_ontology:cs_reference_frame('c1572810-c686-4487-ad75-cba26da88388', apprenticeship_under_live_consequence).
narrative_ontology:cs_drift_state('c1572810-c686-4487-ad75-cba26da88388', contemporary_simulation_era, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('c1572810-c686-4487-ad75-cba26da88388', '').
narrative_ontology:cs_kernel_id(competence_exercise_requirement__catastrophe_as_necessary_anchor, competence_exercise_requirement).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(competence_exercise_requirement__catastrophe_as_necessary_anchor, veteran_operators).
narrative_ontology:constraint_beneficiary(competence_exercise_requirement__catastrophe_as_necessary_anchor, operating_organizations).
narrative_ontology:constraint_victim(competence_exercise_requirement__catastrophe_as_necessary_anchor, trainee_operators).
narrative_ontology:constraint_victim(competence_exercise_requirement__catastrophe_as_necessary_anchor, exposed_public).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(competence_exercise_requirement__catastrophe_as_necessary_anchor, trainee_operators).
narrative_ontology:constraint_victim(competence_exercise_requirement__catastrophe_as_necessary_anchor, operating_organizations).
narrative_ontology:constraint_vindicates(competence_exercise_requirement__catastrophe_as_necessary_anchor, experiential_knowledge_irreducibility).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Write and enforce the requirements that define a competent operator: minimum supervised live operations, recurrent checks, and event-based experience credits. They answer to statute, to industry advisory panels, and to the political consequences of the next accident report, so they cannot drop live requirements while investigators still cite inexperience, and cannot tighten them without industry cost pushback. Their exit from the regime is constrained by mandate.
narrative_ontology:constraint_stakeholder(competence_exercise_requirement__catastrophe_as_necessary_anchor, certification_and_licensing_authorities, agenda_setter,
    institutional, generational, constrained, national).

% Airlines, hospital systems, and fire departments that staff real operations with crews whose competence is certified largely through live work. Counting live operations as training lets them acquire experienced staff without the capital cost of complete simulation programs. They also carry liability when an event goes badly and are the named defendant when the served public is harmed.
narrative_ontology:constraint_stakeholder(competence_exercise_requirement__catastrophe_as_necessary_anchor, operating_organizations, beneficiary,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(competence_exercise_requirement__catastrophe_as_necessary_anchor, operating_organizations, payer).

% Captains, senior surgeons, and incident commanders who run the crews, sit on check and promotion boards, and embody the doctrine's proof. Their stock of real-event experience is non-substitutable under the doctrine, which sustains their scarcity value; their record travels with them to another organization. They also decide which near-misses count as experience.
narrative_ontology:constraint_stakeholder(competence_exercise_requirement__catastrophe_as_necessary_anchor, veteran_operators, beneficiary,
    powerful, biographical, mobile, national).
narrative_ontology:stakeholder_secondary_role(competence_exercise_requirement__catastrophe_as_necessary_anchor, veteran_operators, agenda_setter).

% Residents, co-pilots, and probationary firefighters who must accumulate supervised live operations to be certified, which places them as the least experienced people in the room whenever real risk is present. They gain the competence the doctrine promises and carry the exposure that produces it; refusing live work ends the career track. Their near-misses are logged as the organization's experience.
narrative_ontology:constraint_stakeholder(competence_exercise_requirement__catastrophe_as_necessary_anchor, trainee_operators, payer,
    powerless, biographical, constrained, local).
narrative_ontology:stakeholder_secondary_role(competence_exercise_requirement__catastrophe_as_necessary_anchor, trainee_operators, beneficiary).

% Patients, passengers, and neighboring communities on whom live training exercises are performed. They do not consent to the exercise and cannot inspect the team's real-event record; the competence being purchased is paid for partly in their risk. Refusing the service entirely is their only exit.
narrative_ontology:constraint_stakeholder(competence_exercise_requirement__catastrophe_as_necessary_anchor, exposed_public, payer,
    powerless, immediate, trapped, local).

% Produce transfer-of-training evidence and build the simulators that could substitute for live exposure. Their findings are treated as useful supplements but are discounted when standards are set, because the doctrine's premise survives every study as 'not yet proven for the rare event'. They would argue that the residue is a fidelity problem if they had a vote.
narrative_ontology:constraint_stakeholder(competence_exercise_requirement__catastrophe_as_necessary_anchor, simulation_and_human_factors_researchers, excluded,
    moderate, biographical, constrained, global).

% Reconstruct what was known, practiced, and missed after an event. They see the doctrine from the far side: they routinely find decayed skills after long accident-free periods, and they also find that the event itself was an expensive instructor. Their recommendations feed back into the certification authorities.
narrative_ontology:constraint_stakeholder(competence_exercise_requirement__catastrophe_as_necessary_anchor, accident_investigation_boards, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(competence_exercise_requirement__catastrophe_as_necessary_anchor, operating_organizations).
narrative_ontology:fixing_cost_class(competence_exercise_requirement__catastrophe_as_necessary_anchor, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a pool of operators who can act under genuine uncertainty and consequence in rare, high-stakes failure modes that no model fully captures: it coordinates supervised exposure, apprenticeship, and retrospective learning so that someone is prepared the next time.
% TRANSFER_FUNCTION: Moves risk and bodily exposure onto trainees and the served public, and moves status and credential from those who have survived real events to those who have not; it also moves the cost of training from capital budgets for simulation to operating hours.
% ABSENT_VOICES: The patients, passengers, and communities on whom live exercise is performed have no seat in training-standard decisions and would object to bearing risk they never accepted; simulation and human-factors researchers holding transfer evidence are discounted rather than refuted. Both are kept out by the same premise that only real events count.
% DISAPPEARANCE_RATIONALE: If the doctrine vanished overnight, live-hours requirements, credentialing hierarchies, experience-rated insurance, and the status of veterans would all re-sort within a generation: simulators would absorb recurrent training, near-miss logs would lose their evidentiary privilege, and accident boards would have to rebuild how they talk about experience. The competence pool would probably survive, which is what makes this a rearrangement of institutions rather than a change in human capability.
% FOUNDING_PROBLEM: Rare catastrophic failure modes killed people, and operators who had never faced one froze or misjudged in ways classroom instruction and drills did not prevent. Because the only known teacher of the rare event was the event itself, competence was anchored in real exposure.
% FOUNDING_PROBLEM_CORROBORATION: Accident investigation boards (NTSB, AAIB, MAIB and equivalents) corroborate the founding problem's original liveness from outside the beneficiary set, documenting inexperience and skill decay in accident reports. Whether it remains live is disputed: veteran operators attest it (inside the beneficiary set), while transfer-of-training studies by human-factors researchers and simulator outcomes in aviation and anesthesia attest that the problem is substantially addressable without live exposure. No seat outside the benefiting parties attests that only real events can maintain the competence kernel.
narrative_ontology:disappearance_verdict(competence_exercise_requirement__catastrophe_as_necessary_anchor, world_rearranges).
narrative_ontology:founding_problem_status(competence_exercise_requirement__catastrophe_as_necessary_anchor, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(competence_exercise_requirement__catastrophe_as_necessary_anchor, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(competence_exercise_requirement__catastrophe_as_necessary_anchor, 'none', 1).
narrative_ontology:epsilon_provenance(competence_exercise_requirement__catastrophe_as_necessary_anchor, 0.56, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(competence_exercise_requirement__catastrophe_as_necessary_anchor_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(competence_exercise_requirement__catastrophe_as_necessary_anchor, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(competence_exercise_requirement__catastrophe_as_necessary_anchor_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored independently of the claimed type and are not tuned to it. Extractiveness 0.56: the arrangement imposes real risk on non-consenting parties while producing a genuine competence pool, so it is neither a pure transfer nor a benign coordination. Suppression 0.47: no one is jailed for avoiding live events, but credential gates, promotion boards, and the cultural equation of simulation with 'not real' make the alternative costly to choose; suppression is a raw structural property and is not scaled by scope or power. Theater 0.34: near-miss experience accounting is partly ritualized, since the same event is logged as organizational learning while investigation and follow-through are selective, and the performative share grows over the interval as real events become rarer and 'experience' is manufactured from administrative proxies. Accessibility collapse 0.41: high-fidelity simulation, deliberate practice, and non-jeopardy audits remain credible, available alternatives, so alternatives do not collapse. Resistance 0.58: human-factors research, patient-safety movements, and responders themselves push back. Measurements share one grid (t = 0, 5, 10, 15, 20, 25, 30) so no metric is sampled on a different grid and no end-state value is injected into an earlier point; the series show slowly rising extraction and theatricality, and a rising suppression requirement as simulation improves and the doctrine must be defended more actively. No cyclical pattern is modeled.
 *
 * PERSPECTIVAL GAP:
 *   From the agenda-setter and veteran seats the arrangement reads as coordination: this is how competence has always been transmitted, and the risks are the price of having anyone competent in the room. From the trainee seat it is a mandatory exposure, partly a benefit because they acquire the competence, with career-ending cost for refusal. From the exposed-public seat it is pure cost: they receive the service, never consented to the exercise, and with trapped exit they sit nearest the full-target end. The engine should compute the divergence from power and exit rather than from labels; the author's claim does not adjudicate it.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiary and victim declarations drive the derivation. veteran_operators (beneficiary, mobile exit) sit near the beneficiary end because the doctrine makes their experience scarce and non-substitutable. operating_organizations (beneficiary, constrained exit) sit low but not at the floor, since they carry liability and cannot leave the regulatory regime. trainee_operators (payer, constrained exit, biographical horizon) sit toward the target end even though they also acquire competence. exposed_public (payer, trapped exit, powerless) sit nearest d = 1. simulation_and_human_factors_researchers are excluded rather than coordinated or extracted, so no beneficiary or victim declaration covers them and the power atom's fallback governs; their structural interest aligns with the public's. certification_and_licensing_authorities administer the arrangement and are declared neither beneficiary nor victim.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandatrophy question is whether competence-through-catastrophe has outlived the condition that justified it. Two mislabelings are available. Read as pure extraction, the doctrine discards the decades of evidence that near-miss learning prevents recurrence, and the classification misses the coordination half. Read as pure rope, the non-consensual risk transfer disappears from view. The tangled-rope authoring keeps both: it stops the extraction story from being laundered as coordination while refusing to call a partially working learning system a pure snare. If transfer evidence grows strong enough to show the residue is a fidelity artifact, the honest reclassification moves toward snare, because the coordination story becomes cover. If the residue is confirmed as irreducible, the arrangement moves toward a mountain with human cost, and the live question becomes consent rather than classification. Fixing is classed as costly because the downside of being wrong about the residue is catastrophic, not because reform is unimaginable. The founding problem is marked contested rather than dead: accident boards still document inexperience failures, while simulator outcomes show the problem is substantially addressable.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location_of_disagreement,
    'This constraint is one reading (catastrophe_as_necessary_anchor) of kernel competence_exercise_requirement; where exactly do the sibling readings (simulation_as_adequate_exercise, hybrid_dependency) locate their disagreement, and what would each change structurally?',
    'Compare the sibling stories in the same constraint family: the simulation reading denies the irreducible residue and attributes observed transfer limits to simulator fidelity and debriefing quality; the hybrid reading accepts a residue but holds it can be anchored by periodic non-jeopardy real-world exposure. The disagreement is located at the transfer claim, not at the existence of the competence problem.',
    'If the residue is a fidelity artifact, this reading collapses into a justification for extraction and the standing arrangement''s extractiveness should be read high (snare-side). If a fixed human limit, the arrangement approaches a mountain with unavoidable human cost and extractiveness is largely coordination cost. Hybrid resolves between.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location_of_disagreement, conceptual, 'Kernel-reading under-determination across catastrophe-as-anchor, simulation-as-adequate, and hybrid readings.').

omega_variable(
    residue_identity,
    'What exactly does a real catastrophic event or near-miss exercise that a high-fidelity simulation does not: arousal and motor load, moral weight of consequence, genuine ambiguity, or social accountability?',
    'Prospective transfer studies across simulator fidelity levels, physiological arousal matching, and natural experiments in domains that transitioned from live to simulated training (line-oriented flight training, anesthesia crisis resource management, live-burn versus flashover training).',
    'If the residue is arousal or motor load, higher-fidelity simulation may close it and the doctrine becomes a snare of the training market. If the residue is genuine ambiguity or consequence, it is closer to a mountain of human learning and the extraction is partly unavoidable.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(residue_identity, empirical, 'Whether the real-event residue is a fidelity limit or an irreducible feature of learning under consequence.').

omega_variable(
    catastrophe_free_decay_premise,
    'Does competence actually atrophy during catastrophe-free periods, or is that a narrative retrofitted to rare events after they happen?',
    'Longitudinal performance data across accident-free intervals, near-miss rates in long safe periods, and recurrent check outcomes for operators whose recent experience is simulated versus live.',
    'If decay is not demonstrated, the doctrine''s central premise is mythological and the arrangement''s persistence is inertia (piton-side). If demonstrated, the arrangement has a real maintenance function and the extraction buys something.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(catastrophe_free_decay_premise, empirical, 'Whether the atrophy-during-safety claim is empirical or retrospective narrative.').

omega_variable(
    risk_transfer_consent,
    'Is non-consensual risk transfer to patients, passengers, and communities acceptable as the price of maintaining a competence pool?',
    'Normative deliberation among policy choices: disclosure and consent regimes, compensation, or mandated non-jeopardy alternatives, compared against the expected competence benefit.',
    'If unacceptable, the arrangement requires consent or substitution regardless of the transfer question; if acceptable, the extraction is licensed and the classification moves toward rope.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(risk_transfer_consent, preference, 'Normative question of consent to the risk the doctrine imposes.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(competence_exercise_requirement__catastrophe_as_necessary_anchor, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(comp_tr_t0, competence_exercise_requirement__catastrophe_as_necessary_anchor, theater_ratio, 0, 0.18).
narrative_ontology:measurement(comp_tr_t5, competence_exercise_requirement__catastrophe_as_necessary_anchor, theater_ratio, 5, 0.22).
narrative_ontology:measurement(comp_tr_t10, competence_exercise_requirement__catastrophe_as_necessary_anchor, theater_ratio, 10, 0.25).
narrative_ontology:measurement(comp_tr_t15, competence_exercise_requirement__catastrophe_as_necessary_anchor, theater_ratio, 15, 0.28).
narrative_ontology:measurement(comp_tr_t20, competence_exercise_requirement__catastrophe_as_necessary_anchor, theater_ratio, 20, 0.3).
narrative_ontology:measurement(comp_tr_t25, competence_exercise_requirement__catastrophe_as_necessary_anchor, theater_ratio, 25, 0.32).
narrative_ontology:measurement(comp_tr_t30, competence_exercise_requirement__catastrophe_as_necessary_anchor, theater_ratio, 30, 0.34).

% Extraction over time
narrative_ontology:measurement(comp_be_t0, competence_exercise_requirement__catastrophe_as_necessary_anchor, base_extractiveness, 0, 0.48).
narrative_ontology:measurement(comp_be_t5, competence_exercise_requirement__catastrophe_as_necessary_anchor, base_extractiveness, 5, 0.5).
narrative_ontology:measurement(comp_be_t10, competence_exercise_requirement__catastrophe_as_necessary_anchor, base_extractiveness, 10, 0.52).
narrative_ontology:measurement(comp_be_t15, competence_exercise_requirement__catastrophe_as_necessary_anchor, base_extractiveness, 15, 0.53).
narrative_ontology:measurement(comp_be_t20, competence_exercise_requirement__catastrophe_as_necessary_anchor, base_extractiveness, 20, 0.54).
narrative_ontology:measurement(comp_be_t25, competence_exercise_requirement__catastrophe_as_necessary_anchor, base_extractiveness, 25, 0.55).
narrative_ontology:measurement(comp_be_t30, competence_exercise_requirement__catastrophe_as_necessary_anchor, base_extractiveness, 30, 0.56).

% Suppression requirement over time
narrative_ontology:measurement(comp_su_t0, competence_exercise_requirement__catastrophe_as_necessary_anchor, suppression_requirement, 0, 0.35).
narrative_ontology:measurement(comp_su_t5, competence_exercise_requirement__catastrophe_as_necessary_anchor, suppression_requirement, 5, 0.38).
narrative_ontology:measurement(comp_su_t10, competence_exercise_requirement__catastrophe_as_necessary_anchor, suppression_requirement, 10, 0.41).
narrative_ontology:measurement(comp_su_t15, competence_exercise_requirement__catastrophe_as_necessary_anchor, suppression_requirement, 15, 0.43).
narrative_ontology:measurement(comp_su_t20, competence_exercise_requirement__catastrophe_as_necessary_anchor, suppression_requirement, 20, 0.45).
narrative_ontology:measurement(comp_su_t25, competence_exercise_requirement__catastrophe_as_necessary_anchor, suppression_requirement, 25, 0.46).
narrative_ontology:measurement(comp_su_t30, competence_exercise_requirement__catastrophe_as_necessary_anchor, suppression_requirement, 30, 0.47).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(competence_exercise_requirement__catastrophe_as_necessary_anchor, identity_coordination).
narrative_ontology:affects_constraint(competence_exercise_requirement__catastrophe_as_necessary_anchor, competence_exercise_requirement__simulation_as_adequate_exercise).
narrative_ontology:affects_constraint(competence_exercise_requirement__catastrophe_as_necessary_anchor, competence_exercise_requirement__hybrid_dependency).

% DUAL FORMULATION NOTE:
% Constraint family: competence_exercise_requirement is decomposed into three readings of one kernel. This story is the catastrophe_as_necessary_anchor reading. The upstream claim (real events are the anchor) is cited as evidence by the hybrid reading and contested by the simulation reading; each story carries its own extractiveness rather than averaging across readings.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

% ============================================================================
% CONSTRAINT STORY: competence_occupation__real_incident_necessity
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_competence_occupation__real_incident_necessity, []).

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
 *   constraint_id: competence_occupation__real_incident_necessity
 *   human_readable: Real-Incident Necessity Standard for Competence Occupation
 *   domain: safety/organizational
 *
 * SUMMARY:
 *   High-reliability organizations in nuclear power, aviation, medicine, and
 *   chemical processing must decide who is competent for events that are
 *   rare, high-consequence, and unobservable in advance. This constraint is
 *   the real_incident_necessity reading of that competence_occupation kernel:
 *   the claim that only an actual catastrophic incident supplies the
 *   authentic conditions under which competence is occupied, because
 *   simulation can rehearse procedures but cannot manufacture the stakes, the
 *   ambiguity, and the physiological state of a genuine emergency. Under this
 *   reading rare incidents become the only valid observable, competence is
 *   deferred indefinitely for anyone who has not been in one, and the
 *   organization faces a maintenance problem it cannot resolve: the required
 *   input is unacceptable, so the standard can be neither met nor abandoned.
 *   This story is one reading only; simulation_sufficiency and
 *   hybrid_occupation are separate constraints, linked through the network,
 *   each with its own extractiveness, victim set, and type.
 *
 * KEY AGENTS:
 *   - incident_investigation_board: Agenda setter (institutional/constrained) - administers the authenticity standard and is bound by it
 *   - incident_experience_holders: Agenda setter (organized/arbitrage) - their lived event defines what counts as authentic
 *   - line_operators: Payer (moderate/constrained) - competent in practice, officially provisional
 *   - credential_candidates: Payer (powerless/trapped) - must obtain exposure to obtain the credential
 *   - incident_casualties: Payer (powerless/trapped) - their catastrophe is the raw material of others' competence
 *   - exposed_public: Payer (powerless/constrained) - downstream of the events with no seat
 *   - simulation_research_community: Excluded (organized/constrained) - holds the counter-evidence, has no standing in the definition
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(competence_occupation__real_incident_necessity, 0.6).
domain_priors:suppression_score(competence_occupation__real_incident_necessity, 0.72).
domain_priors:theater_ratio(competence_occupation__real_incident_necessity, 0.68).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(competence_occupation__real_incident_necessity, extractiveness, 0.6).
narrative_ontology:constraint_metric(competence_occupation__real_incident_necessity, suppression_requirement, 0.72).
narrative_ontology:constraint_metric(competence_occupation__real_incident_necessity, theater_ratio, 0.68).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(competence_occupation__real_incident_necessity, accessibility_collapse, 0.48).
narrative_ontology:constraint_metric(competence_occupation__real_incident_necessity, resistance, 0.42).

% --- Constraint claim ---
narrative_ontology:constraint_claim(competence_occupation__real_incident_necessity, piton).
narrative_ontology:human_readable(competence_occupation__real_incident_necessity, "Real-Incident Necessity Standard for Competence Occupation").
narrative_ontology:topic_domain(competence_occupation__real_incident_necessity, "safety/organizational").

domain_priors:requires_active_enforcement(competence_occupation__real_incident_necessity).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(competence_occupation__real_incident_necessity, '454b236b-e39c-4fba-a2ca-2c9c86943ebf').
narrative_ontology:cs_kernel_codification('454b236b-e39c-4fba-a2ca-2c9c86943ebf', distributed).
narrative_ontology:cs_authority_grounding('454b236b-e39c-4fba-a2ca-2c9c86943ebf', practice).
narrative_ontology:cs_interpretation_layer_present('454b236b-e39c-4fba-a2ca-2c9c86943ebf').
narrative_ontology:cs_reading_relation('454b236b-e39c-4fba-a2ca-2c9c86943ebf', competence_occupation__simulation_sufficiency, forecloses).
narrative_ontology:cs_reading_relation('454b236b-e39c-4fba-a2ca-2c9c86943ebf', competence_occupation__hybrid_occupation, influences).
narrative_ontology:cs_axiom('454b236b-e39c-4fba-a2ca-2c9c86943ebf', foundational, authentic_conditions_require_real_consequence).
narrative_ontology:cs_axiom_status(authentic_conditions_require_real_consequence, holdable).
narrative_ontology:cs_axiom_grounding('454b236b-e39c-4fba-a2ca-2c9c86943ebf', authentic_conditions_require_real_consequence, empirically_contingent).
narrative_ontology:cs_axiom('454b236b-e39c-4fba-a2ca-2c9c86943ebf', secondary, exposure_is_warranted_by_learning_yield).
narrative_ontology:cs_axiom_status(exposure_is_warranted_by_learning_yield, holdable).
narrative_ontology:cs_axiom_grounding('454b236b-e39c-4fba-a2ca-2c9c86943ebf', exposure_is_warranted_by_learning_yield, instrumental).
narrative_ontology:cs_reference_frame('454b236b-e39c-4fba-a2ca-2c9c86943ebf', lived_consequence_standard).
narrative_ontology:cs_drift_state('454b236b-e39c-4fba-a2ca-2c9c86943ebf', contemporary_simulation_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('454b236b-e39c-4fba-a2ca-2c9c86943ebf', '').
narrative_ontology:cs_kernel_id(competence_occupation__real_incident_necessity, competence_occupation).

% --- Structural relationships ---
narrative_ontology:constraint_victim(competence_occupation__real_incident_necessity, line_operators).
narrative_ontology:constraint_victim(competence_occupation__real_incident_necessity, credential_candidates).
narrative_ontology:constraint_victim(competence_occupation__real_incident_necessity, incident_casualties).
narrative_ontology:constraint_victim(competence_occupation__real_incident_necessity, exposed_public).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Convenes after each catastrophic event, reconstructs the sequence, and converts findings into competence requirements. It holds the authority to declare what an operator must have lived through to be certified. It could in principle revise the authenticity standard toward simulation, but the political cost of appearing to downgrade real experience constrains it: the same board is judged by whether it treats the event as irreplaceable.
narrative_ontology:constraint_stakeholder(competence_occupation__real_incident_necessity, incident_investigation_board, agenda_setter,
    institutional, generational, constrained, national).

% Survivors, responders, and investigators whose authority rests on having been inside an actual event. Their testimony defines what a real condition feels like, and they convert that authority into board seats, consulting roles, and training mandates across organizations. What they hold is deference rather than a rent, it is tied to trauma, and it cannot be transferred to anyone who has not been in the event.
narrative_ontology:constraint_stakeholder(competence_occupation__real_incident_necessity, incident_experience_holders, agenda_setter,
    organized, biographical, arbitrage, global).

% Work the hazard every day and hold competence claims that the standard discounts: drills, audits, and years of uneventful operation do not count as occupying competence. They can change employers, but the criterion follows them. Their competence stays officially provisional until something goes wrong.
narrative_ontology:constraint_stakeholder(competence_occupation__real_incident_necessity, line_operators, payer,
    moderate, biographical, constrained, national).

% Need the credential to work and are told the credential requires exposure. They cannot obtain authentic conditions on demand, cannot produce them without risking other people, and cannot leave the field without abandoning the career. Their position is the clearest evidence that the standard is unsatisfiable by acceptable means.
narrative_ontology:constraint_stakeholder(competence_occupation__real_incident_necessity, credential_candidates, payer,
    powerless, biographical, trapped, national).

% The people killed or injured in the events whose conditions are called authentic. Their catastrophe is the raw material of competence that others acquire; they bear the terminal cost and cannot consent, refuse, or exit. Any account that leaves them out describes the learning and not the price.
narrative_ontology:constraint_stakeholder(competence_occupation__real_incident_necessity, incident_casualties, payer,
    powerless, immediate, trapped, local).

% Bears the consequences of the events that produce the authentic conditions without a seat at the table that defines competence: communities near hazardous installations, passengers, patients. They are downstream of the learning process and cannot opt out of it, though some can move away from a specific site.
narrative_ontology:constraint_stakeholder(competence_occupation__real_incident_necessity, exposed_public, payer,
    powerless, generational, constrained, global).

% Produces the evidence on whether high-fidelity simulation transfers to rare-event performance: scenario generators, human-in-the-loop studies, medical and aviation training trials. Their findings bear directly on the authenticity standard, but they do not sit on the boards that define competence, and their evidence is regularly set aside as not the real thing. They can publish; they cannot certify.
narrative_ontology:constraint_stakeholder(competence_occupation__real_incident_necessity, simulation_research_community, excluded,
    organized, generational, constrained, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(competence_occupation__real_incident_necessity, diffuse).
narrative_ontology:fixing_cost_class(competence_occupation__real_incident_necessity, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared answer to a real coordination problem: how to allocate competence-credential when the relevant performance is rare, high-stakes, and unobservable in advance. It establishes a common evidentiary currency (having been inside an actual event) that organizations, regulators, and professions can all recognize, and it channels what is learned from rare events into a reviewable record.
% TRANSFER_FUNCTION: Moves authority and credential from the people who were exposed, and from those who died, to the people who survived and investigated; moves the cost of producing the evidence onto operators, candidates, and the public; and moves training resources into the investigation and lessons-learned apparatus.
% ABSENT_VOICES: The casualties cannot speak in the review that converts their event into competence requirements. The simulation research community has evidence but no seat at the definitional table. Future operators inherit a standard they cannot meet. In the room, the loudest voice is the one with the most authentic experience.
% DISAPPEARANCE_RATIONALE: If the authenticity standard vanished overnight, certification would shift within a cycle to simulation performance, drill records, audits, and near-miss data. The investigation apparatus would lose its authority to convert events into requirements. Nothing physical would change: the hazards remain, but the epistemic gate would reorganize around measurable proxies.
% FOUNDING_PROBLEM: How to know whether a person will hold up in a rare, high-consequence event that cannot be rehearsed safely, and how to turn the lessons of such events into competence.
% FOUNDING_PROBLEM_CORROBORATION: Investigators, regulators, and HRO researchers attest from outside the seats that hold incident authority that the problem is live. No party outside those seats attests that real incidents are the necessary solution: simulation researchers, medical and aviation training bodies, and HRO scholarship attest that the problem is live while disputing that lived catastrophe is the only route to occupying competence.
narrative_ontology:disappearance_verdict(competence_occupation__real_incident_necessity, world_rearranges).
narrative_ontology:founding_problem_status(competence_occupation__real_incident_necessity, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(competence_occupation__real_incident_necessity, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(competence_occupation__real_incident_necessity, 'none', 1).
narrative_ontology:epsilon_provenance(competence_occupation__real_incident_necessity, 0.6, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(competence_occupation__real_incident_necessity_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(competence_occupation__real_incident_necessity, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(competence_occupation__real_incident_necessity_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Claim and metrics are authored independently. I claim piton: the authenticity standard cannot be operationalized, since catastrophes cannot be scheduled, so what persists is the apparatus around it - the lessons-learned corpus, the review ritual, the deference hierarchy - and no seat can supply the input that would keep it functional. Extractiveness 0.60: the standard demands exposure as the price of a competence claim and converts others' harm into authority. Suppression 0.72: the standard is effectively unfalsifiable, since any simulation can be dismissed as not the real thing, and dissent from it is career-limiting. Theater 0.68: investigation and lessons-learned work is real, but the recurrence of the same recommendations across incidents shows how much of the output is ritual re-codification. Accessibility collapse 0.48: simulation and audit alternatives exist and are widely used, yet are delegitimized as competence evidence. Resistance 0.42: real but scattered, from the simulation research community, candidates, and HRO scholarship. The series run on one shared grid (0, 6, 12, 18, 24, 30): extractiveness rises as credentialing requirements accumulate, theater rises as the apparatus outlives its learning yield, and suppression_requirement peaks mid-interval after major events and erodes as simulation evidence accumulates.
 *
 * PERSPECTIVAL GAP:
 *   The seats should compute differently. From the investigation board's seat the standard is an evidentiary principle: you cannot certify what has never been tested. From a candidate's seat the same standard is an unsatisfiable gate, since the only way to satisfy it is harm the candidate cannot legitimately cause. From the casualties' seat it is a conversion: a catastrophe becomes a curriculum. From the simulation community's seat it is a closed epistemic shop that will not read its evidence. The board and the experience holders are also constrained by the doctrine rather than free of it: they would pay in legitimacy if they declared simulation sufficient after an incident.
 *
 * DIRECTIONALITY LOGIC:
 *   The derivation should put the payers near the target end and the agenda setters nearer the middle. credential_candidates (powerless, trapped) sit closest to full target: they bear the demand and cannot exit. incident_casualties are the target pole itself: the authentic conditions are made of their harm. line_operators (moderate, constrained) are high but not maximal, since they have some mobility between employers while the criterion follows them. exposed_public is high: downstream risk with no seat. The investigation board (institutional, constrained) sits nearer the middle, administering the standard while also being judged by it and unable to revise it cheaply. incident_experience_holders (organized, arbitrage) sit lowest among the named seats, since deference accrues to them, but not at the beneficiary pole: what they hold is positional, tied to trauma, and non-transferable. simulation_research_community is excluded rather than coordinated: its evidence has no standing in the definition although it bears the cost of producing it. No overrides are authored; the victim declarations plus exit options carry the derivation.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether this is a rope with casualties (we genuinely learn from rare events and share the benefit), a snare (the coordination story is cover for an authority that extracts exposure), or a piton (the function has atrophied into ritual). Counting only coordination would give a rope: learning from rare events is real and not fully substitutable. Counting only extraction would give a snare: exposure is demanded of the powerless and authority accrues to survivors. The piton read is the one that survives the maintenance test: no seat can produce the input deliberately (catastrophes are unacceptable), no seat captures a rent that would keep the arrangement alive, and no seat bears enough concentrated cost to force revision. That is inertia with a theater component rather than a maintained extraction. If evidence later shows a concentrated capturer, the correct reclassification is snare; that is what beneficiary_structure_viability holds open.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This constraint is one reading (real_incident_necessity) of the contested kernel competence_occupation. Where exactly do the sibling readings (simulation_sufficiency, hybrid_occupation) diverge structurally from it?',
    'Compare transfer-of-training evidence at matched fidelity. If simulation produces equivalent performance under rare-event conditions, the disagreement is empirical; if it cannot, the disagreement is about what counts as evidence of competence at all.',
    'If the empirical question resolves for simulation, this reading''s core claim collapses into its sibling; if it resolves for real incidents, the sibling readings are the ones under pressure. The classification of this constraint as an atrophied, theatrically maintained arrangement versus a genuine coordination structure rides on the answer.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Location of the reading disagreement within the competence_occupation kernel.').

omega_variable(
    simulation_transfer_empirics,
    'Do high-fidelity simulations transfer to performance in genuine high-consequence events, or do they train components without producing the state?',
    'Outcome studies comparing incident performance of simulation-trained and incident-exposed operators. Rare-event base rates make this statistically hard, so quasi-experimental and process-tracing designs are the realistic route.',
    'If transfer is strong, the extractiveness attributed here is inflated and the theater_ratio should be read as even higher. If transfer is weak, part of the extraction is the price of a genuine coordination function.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(simulation_transfer_empirics, empirical, 'Whether simulation transfers to real high-consequence performance.').

omega_variable(
    beneficiary_structure_viability,
    'Is there a viable beneficiary structure here at all, given that catastrophes are unacceptable as a means?',
    'Trace where the authority and budget from incident-driven competence actually land: investigation bodies, experience holders, training vendors, organizations that convert incidents into legitimacy. If any seat reliably captures rents, this is a snare; if not, it is an inertial arrangement.',
    'Reclassifies toward snare if a concentrated capturer exists, or confirms the inertial read if the gain is diffuse and non-maintaining.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(beneficiary_structure_viability, conceptual, 'Whether incident-driven competence has a viable beneficiary or only diffuse positional gain.').

omega_variable(
    suppression_internalized_or_structural,
    'Is the suppression structural (credential rules, career gates) or internalized (operators believe they are not competent without having been in an incident)?',
    'Post-exit trajectory: do operators who leave the credential system still report themselves incompetent without incident experience?',
    'If internalized, effective suppression is higher than the structural measure suggests, and the constraint persists through the targets'' own self-assessment rather than through enforcement.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_internalized_or_structural, empirical, 'Structural versus internalized suppression mechanism.').

omega_variable(
    acceptable_exposure_threshold,
    'How much deliberate exposure to hazard is acceptable as the price of competence?',
    'Normative deliberation rather than data: compare against exposure standards in adjacent domains such as aviation line checks, medical residency, and firefighter live-burn training.',
    'Determines whether the extraction here is a legitimate training cost or an unjustified transfer of risk onto those who did not choose it.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(acceptable_exposure_threshold, preference, 'The normative threshold for exposure as a competence price.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(competence_occupation__real_incident_necessity, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(comp_tr_t0, competence_occupation__real_incident_necessity, theater_ratio, 0, 0.42).
narrative_ontology:measurement(comp_tr_t6, competence_occupation__real_incident_necessity, theater_ratio, 6, 0.5).
narrative_ontology:measurement(comp_tr_t12, competence_occupation__real_incident_necessity, theater_ratio, 12, 0.56).
narrative_ontology:measurement(comp_tr_t18, competence_occupation__real_incident_necessity, theater_ratio, 18, 0.61).
narrative_ontology:measurement(comp_tr_t24, competence_occupation__real_incident_necessity, theater_ratio, 24, 0.65).
narrative_ontology:measurement(comp_tr_t30, competence_occupation__real_incident_necessity, theater_ratio, 30, 0.68).

% Extraction over time
narrative_ontology:measurement(comp_be_t0, competence_occupation__real_incident_necessity, base_extractiveness, 0, 0.44).
narrative_ontology:measurement(comp_be_t6, competence_occupation__real_incident_necessity, base_extractiveness, 6, 0.48).
narrative_ontology:measurement(comp_be_t12, competence_occupation__real_incident_necessity, base_extractiveness, 12, 0.51).
narrative_ontology:measurement(comp_be_t18, competence_occupation__real_incident_necessity, base_extractiveness, 18, 0.54).
narrative_ontology:measurement(comp_be_t24, competence_occupation__real_incident_necessity, base_extractiveness, 24, 0.57).
narrative_ontology:measurement(comp_be_t30, competence_occupation__real_incident_necessity, base_extractiveness, 30, 0.6).

% Suppression requirement over time
narrative_ontology:measurement(comp_su_t0, competence_occupation__real_incident_necessity, suppression_requirement, 0, 0.78).
narrative_ontology:measurement(comp_su_t6, competence_occupation__real_incident_necessity, suppression_requirement, 6, 0.8).
narrative_ontology:measurement(comp_su_t12, competence_occupation__real_incident_necessity, suppression_requirement, 12, 0.81).
narrative_ontology:measurement(comp_su_t18, competence_occupation__real_incident_necessity, suppression_requirement, 18, 0.79).
narrative_ontology:measurement(comp_su_t24, competence_occupation__real_incident_necessity, suppression_requirement, 24, 0.76).
narrative_ontology:measurement(comp_su_t30, competence_occupation__real_incident_necessity, suppression_requirement, 30, 0.72).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(competence_occupation__real_incident_necessity, identity_coordination).
narrative_ontology:affects_constraint(competence_occupation__real_incident_necessity, competence_occupation__simulation_sufficiency).
narrative_ontology:affects_constraint(competence_occupation__real_incident_necessity, competence_occupation__hybrid_occupation).

% DUAL FORMULATION NOTE:
% The competence_occupation kernel decomposes into three readings: real_incident_necessity (this story), simulation_sufficiency, and hybrid_occupation. They share the kernel question - what counts as exercising or occupying competence - but differ in the evidence standard, so each carries its own extractiveness, victim set, and type. real_incident_necessity has the highest extraction and the least viable beneficiary structure because its required input is catastrophe; it forecloses simulation_sufficiency and presses hybrid_occupation to include incident exposure.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

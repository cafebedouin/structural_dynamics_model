% ============================================================================
% CONSTRAINT STORY: catastrophe_avoidance_retention__hybrid_near_miss_learning
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_catastrophe_avoidance_retention__hybrid_near_miss_learning, []).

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
 *   constraint_id: catastrophe_avoidance_retention__hybrid_near_miss_learning
 *   human_readable: Hybrid Near-Miss Learning Regime for Catastrophe Avoidance
 *   domain: safety/organizational-learning/high-reliability-systems
 *
 * SUMMARY:
 *   A constraint story about how high-hazard organizations retain the
 *   competence to avoid catastrophe. This is the hybrid reading of the
 *   catastrophe_avoidance_retention kernel: neither simulation alone nor
 *   catastrophe alone is sufficient, and competence is maintained by a
 *   distributed learning network that converts near-misses, foreign
 *   incidents, and high-realism drills into changed practice. The story spans
 *   commercial aviation, where occurrence reporting is non-punitive and
 *   cross-organizational, and hospital care, where reporting systems exist
 *   but learning is weak and liability exposure is high. The expected
 *   structural delta is exactly what the stakeholder set shows: aviation's
 *   cross-organizational learning is strong enough to be a real coordination
 *   function, while medicine's apparatus produces documentation faster than
 *   competence. The claim and the metrics were authored independently: the
 *   claimed type is tangled_rope because a genuine coordination function and
 *   asymmetric extraction operate through the same structure, and the metrics
 *   describe moderate extraction with substantial suppression and a theater
 *   ratio that is rising.
 *
 * KEY AGENTS:
 *   - aviation_safety_authorities: agenda setter (institutional/constrained) - administers reporting, immunity, and certification
 *   - accident_investigation_bodies: agenda setter (institutional/constrained) - converts catastrophes into public knowledge
 *   - hospital_accreditation_bodies: agenda setter (institutional/mobile) - audits documentation rather than practice
 *   - airline_operators: beneficiary (institutional/mobile) - receives the learning and the liability relief
 *   - training_and_simulation_providers: beneficiary (moderate/mobile) - market grows with every drill mandate
 *   - traveling_public: beneficiary (powerless/constrained) - safety without cost or consultation
 *   - flight_crew_and_maintainers: payer (moderate/constrained) - report their own errors under partial immunity
 *   - frontline_nurses_and_trainees: payer (powerless/constrained) - least standing, most exposure
 *   - patients_and_families: excluded (powerless/constrained) - no seat in systems built for professionals
 *   - safety_researchers: analytical observer (analytical/analytical) - can see the structure, cannot change it
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(catastrophe_avoidance_retention__hybrid_near_miss_learning, 0.44).
domain_priors:suppression_score(catastrophe_avoidance_retention__hybrid_near_miss_learning, 0.55).
domain_priors:theater_ratio(catastrophe_avoidance_retention__hybrid_near_miss_learning, 0.32).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(catastrophe_avoidance_retention__hybrid_near_miss_learning, extractiveness, 0.44).
narrative_ontology:constraint_metric(catastrophe_avoidance_retention__hybrid_near_miss_learning, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(catastrophe_avoidance_retention__hybrid_near_miss_learning, theater_ratio, 0.32).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(catastrophe_avoidance_retention__hybrid_near_miss_learning, accessibility_collapse, 0.4).
narrative_ontology:constraint_metric(catastrophe_avoidance_retention__hybrid_near_miss_learning, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(catastrophe_avoidance_retention__hybrid_near_miss_learning, tangled_rope).
narrative_ontology:human_readable(catastrophe_avoidance_retention__hybrid_near_miss_learning, "Hybrid Near-Miss Learning Regime for Catastrophe Avoidance").
narrative_ontology:topic_domain(catastrophe_avoidance_retention__hybrid_near_miss_learning, "safety/organizational-learning/high-reliability-systems").

domain_priors:requires_active_enforcement(catastrophe_avoidance_retention__hybrid_near_miss_learning).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(catastrophe_avoidance_retention__hybrid_near_miss_learning, '6d362efc-d07c-4523-ad5c-a4cf1aef591f').
narrative_ontology:cs_kernel_codification('6d362efc-d07c-4523-ad5c-a4cf1aef591f', formalized).
narrative_ontology:cs_authority_grounding('6d362efc-d07c-4523-ad5c-a4cf1aef591f', expertise).
narrative_ontology:cs_interpretation_layer_present('6d362efc-d07c-4523-ad5c-a4cf1aef591f').
narrative_ontology:cs_reading_relation('6d362efc-d07c-4523-ad5c-a4cf1aef591f', catastrophe_avoidance_retention__simulation_as_proxy_catastrophe, forecloses).
narrative_ontology:cs_reading_relation('6d362efc-d07c-4523-ad5c-a4cf1aef591f', catastrophe_avoidance_retention__catastrophe_as_necessary_selector, coexists_with).
narrative_ontology:cs_axiom('6d362efc-d07c-4523-ad5c-a4cf1aef591f', foundational, no_single_learning_channel_suffices).
narrative_ontology:cs_axiom_status(no_single_learning_channel_suffices, holdable).
narrative_ontology:cs_axiom_grounding('6d362efc-d07c-4523-ad5c-a4cf1aef591f', no_single_learning_channel_suffices, empirically_contingent).
narrative_ontology:cs_axiom('6d362efc-d07c-4523-ad5c-a4cf1aef591f', foundational, incident_sharing_networks_sustain_competence).
narrative_ontology:cs_axiom_status(incident_sharing_networks_sustain_competence, holdable).
narrative_ontology:cs_axiom_grounding('6d362efc-d07c-4523-ad5c-a4cf1aef591f', incident_sharing_networks_sustain_competence, empirically_contingent).
narrative_ontology:cs_axiom('6d362efc-d07c-4523-ad5c-a4cf1aef591f', secondary, non_punitive_protection_enables_disclosure).
narrative_ontology:cs_axiom_status(non_punitive_protection_enables_disclosure, holdable).
narrative_ontology:cs_axiom_grounding('6d362efc-d07c-4523-ad5c-a4cf1aef591f', non_punitive_protection_enables_disclosure, instrumental).
narrative_ontology:cs_reference_frame('6d362efc-d07c-4523-ad5c-a4cf1aef591f', distributed_incident_learning_network).
narrative_ontology:cs_drift_state('6d362efc-d07c-4523-ad5c-a4cf1aef591f', contemporary_safety_management_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('6d362efc-d07c-4523-ad5c-a4cf1aef591f', '').
narrative_ontology:cs_kernel_id(catastrophe_avoidance_retention__hybrid_near_miss_learning, catastrophe_avoidance_retention).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(catastrophe_avoidance_retention__hybrid_near_miss_learning, airline_operators).
narrative_ontology:constraint_beneficiary(catastrophe_avoidance_retention__hybrid_near_miss_learning, training_and_simulation_providers).
narrative_ontology:constraint_beneficiary(catastrophe_avoidance_retention__hybrid_near_miss_learning, traveling_public).
narrative_ontology:constraint_victim(catastrophe_avoidance_retention__hybrid_near_miss_learning, flight_crew_and_maintainers).
narrative_ontology:constraint_victim(catastrophe_avoidance_retention__hybrid_near_miss_learning, frontline_nurses_and_trainees).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administer mandatory occurrence reporting, decide what immunity attaches to a report, certify simulators and training curricula, and staff the panels that turn reports into airworthiness directives and procedure changes. Their standing depends on the accident rate staying low, and they are lobbied continuously by the operators they oversee, which shapes which findings become rules and which stay in the database.
narrative_ontology:constraint_stakeholder(catastrophe_avoidance_retention__hybrid_near_miss_learning, aviation_safety_authorities, agenda_setter,
    institutional, generational, constrained, national).

% Convert catastrophes into public, transferable knowledge: they reconstruct sequences, publish findings, and issue recommendations that feed the training and reporting systems. They have statutory independence but no power to implement; their learning enters practice only if operators and authorities adopt it.
narrative_ontology:constraint_stakeholder(catastrophe_avoidance_retention__hybrid_near_miss_learning, accident_investigation_bodies, agenda_setter,
    institutional, generational, constrained, national).

% Require incident-reporting policies, root-cause analyses, and drill participation as conditions of accreditation, and audit the documentation of safety rather than the change in practice. Their revenue depends on hospitals seeking the credential, and they absorb drift: the paperwork grows while bedside practice changes slowly.
narrative_ontology:constraint_stakeholder(catastrophe_avoidance_retention__hybrid_near_miss_learning, hospital_accreditation_bodies, agenda_setter,
    institutional, generational, mobile, national).

% Receive the learning the network produces and the liability relief that comes with a documented safety management system. They sit on the standard-setting committees, contribute data selectively, and rarely bear the disclosure risk their own crews carry; their accident exposure falls as the shared record improves.
narrative_ontology:constraint_stakeholder(catastrophe_avoidance_retention__hybrid_near_miss_learning, airline_operators, beneficiary,
    institutional, generational, mobile, global).

% Sell full-flight simulators, scenario libraries, and instructor hours. Every requirement that drills be high-realism expands their market; they have a clear interest in the claim that drills are necessary and a much weaker interest in whether a given drill transfers to an unanticipated event.
narrative_ontology:constraint_stakeholder(catastrophe_avoidance_retention__hybrid_near_miss_learning, training_and_simulation_providers, beneficiary,
    moderate, biographical, mobile, global).

% Receive the safety record without bearing any reporting cost and without seeing how it is produced. They can decline to fly but cannot choose which operator's learning system stands behind a given flight; they are the ultimate beneficiaries and the last to be consulted.
narrative_ontology:constraint_stakeholder(catastrophe_avoidance_retention__hybrid_near_miss_learning, traveling_public, beneficiary,
    powerless, biographical, constrained, global).

% File reports on their own errors, submit to recurrent simulator checks and line audits, and can lose certificates or employment over what they disclose. Immunity is partial and conditional: it covers certain report types, only when filed promptly, and not when the event is judged reckless. Their experience is the raw material the network consumes.
narrative_ontology:constraint_stakeholder(catastrophe_avoidance_retention__hybrid_near_miss_learning, flight_crew_and_maintainers, payer,
    moderate, biographical, constrained, global).

% Report incidents into systems whose records can be subpoenaed, and carry the consequences of disclosure inside a hierarchy where they have the least standing. They attend the drills, complete the modules, and are evaluated on compliance; the learning accrues upward while the exposure stays with them.
narrative_ontology:constraint_stakeholder(catastrophe_avoidance_retention__hybrid_near_miss_learning, frontline_nurses_and_trainees, payer,
    powerless, biographical, constrained, local).

% Bear the harm when learning does not reach the bedside. They have standing in the outcomes but no seat in the reporting systems, which are built for professionals; they would ask whether the data collected ever changed what happened to them.
narrative_ontology:constraint_stakeholder(catastrophe_avoidance_retention__hybrid_near_miss_learning, patients_and_families, excluded,
    powerless, biographical, constrained, local).

% Study whether reporting systems change practice, compare industries, and can show that report volume is a poor predictor of injury reduction. They see the whole structure across seats but cannot change it; their analyses are the main external check on claims that the network is learning.
narrative_ontology:constraint_stakeholder(catastrophe_avoidance_retention__hybrid_near_miss_learning, safety_researchers, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(catastrophe_avoidance_retention__hybrid_near_miss_learning, airline_operators).
narrative_ontology:fixing_cost_class(catastrophe_avoidance_retention__hybrid_near_miss_learning, cheap).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Distributes the experience of rare catastrophic precursors across organizations so that no single operator has to survive a catastrophe to learn from it: it standardizes incident description, protects disclosure, pools reports across operators and borders, and rehearses response so that competence survives the long gaps between real events.
% TRANSFER_FUNCTION: Moves error and near-miss information (and the labor of producing it) from front-line reporters and investigation bodies to operators, regulators, accreditors, and drill providers; protection from sanction moves back to reporters only in some jurisdictions and only for some report types.
% ABSENT_VOICES: Patients and families in low-disclosure settings, and workers in industries without non-punitive reporting, have standing but no seat. They would ask that the collected learning actually reach practice rather than accreditation binders, and that disclosure not cost the discloser their job.
% DISAPPEARANCE_RATIONALE: If the sharing networks, drills, and immunity vanished overnight, aviation would revert to learning from catastrophes at long intervals, recurrent training would collapse, and the simulator industry would lose its mandate; accident rates would drift upward over a decade. In hospital care the effect would be smaller and harder to see, which is itself the measure of how much of the arrangement is real learning and how much is documentation.
% FOUNDING_PROBLEM: Rare catastrophic events give too few samples and cost too much to learn from directly: an organization cannot wait for its own catastrophe to discover what it did not know, and competence decays in the long quiet intervals between events.
% FOUNDING_PROBLEM_CORROBORATION: Attested from outside the benefiting parties by accident-investigation reports, by independent safety science documenting that aviation accident rates fell after non-punitive reporting and crew resource management were introduced, and by the persistence of high avoidable-harm rates in hospital care despite years of reporting mandates. The simulation industry attests it too, but from inside the beneficiary set, so its testimony is discounted.
narrative_ontology:disappearance_verdict(catastrophe_avoidance_retention__hybrid_near_miss_learning, world_rearranges).
narrative_ontology:founding_problem_status(catastrophe_avoidance_retention__hybrid_near_miss_learning, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(catastrophe_avoidance_retention__hybrid_near_miss_learning, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(catastrophe_avoidance_retention__hybrid_near_miss_learning, 'none', 1).
narrative_ontology:epsilon_provenance(catastrophe_avoidance_retention__hybrid_near_miss_learning, 0.44, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(catastrophe_avoidance_retention__hybrid_near_miss_learning_tests).
:- end_tests(catastrophe_avoidance_retention__hybrid_near_miss_learning_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is moderate rather than small because the arrangement consumes real labor and exposes reporters to real sanction: reporting, recurrent checks, audits, and drill hours are mandatory, and the exposure falls hardest on those with the least standing. Suppression is higher than extraction because participation is compelled and disclosure can still be used against the discloser in some settings; it is not near 1.0 because aviation's immunity regime genuinely reduced the punitive component over the interval. Theater is 0.32: much drill and accreditation activity rehearses known scenarios and documents compliance, but a substantial core does transfer. Accessibility collapse (0.40) is moderate: once the network is understood, learning from one's own experience alone is visibly insufficient, yet alternative learning designs remain conceivable and some industries simply do without. Resistance (0.45) comes from reporters who resist punitive use of their reports and from organizations that resist disclosure. Measurements run on one shared six-point grid (1950, 1965, 1980, 1995, 2010, 2025) so every metric is authored at every examined time point; the suppression series is the one that moves non-monotonically, falling after non-punitive reporting was introduced and rising again as accreditation and audit machinery grew.
 *
 * PERSPECTIVAL GAP:
 *   The seats should diverge sharply. From the operator's seat the network is a coordination success: shared data, better procedures, lower liability. From the reporter's seat the same network is a monitored relationship in which disclosure is the price of continued employment. From the accreditor's seat it is a credentialing service whose value is documented compliance. From the patient's seat it is invisible until it fails. The traveling public and the front-line nurse share a power atom but not a position: the public collects safety without cost, while the nurse bears cost without collecting the learning.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are declared where something is collected without running the system: airline operators (learning and liability relief), simulation providers (market), and the traveling public (safety). Targets are declared where the cost lands: flight crew and maintainers, who are professionally exposed, and front-line nurses and trainees, who are exposed with less standing. Exit options carry the asymmetry: operators are mobile across jurisdictions and committees, crew are constrained by certification, and nurses are constrained by hierarchy and training investment. The powerless atom is used for both the public and the nurse; the derivation should separate them by role declaration rather than by power.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem is live, so this is not a mandate that has outlived its function in general. But the medicine-side implementation shows the failure mode the taxonomy exists to catch: a reporting apparatus that persists and grows while its learning function atrophies into documentation. That is the piton risk, and the way to avoid mislabeling is to keep the aviation evidence in view: where immunity and cross-organizational pooling are real, the same nominal apparatus performs a genuine coordination function. The distinction between a tangled arrangement and a decaying one is not the volume of reports but whether practice changes downstream.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_hybrid_near_miss_learning,
    'This constraint is one reading of the catastrophe_avoidance_retention kernel: is retained competence produced by distributed near-miss learning, by simulation as proxy catastrophe, or by actual catastrophes as the necessary selector?',
    'Cross-industry comparison varying each channel independently: industries with high-fidelity simulation but weak incident-sharing, industries with strong sharing but low simulation, industries with neither, against industries with all three; outcome is change in practice after a reported precursor.',
    'If drills alone retain competence, the simulation_as_proxy_catastrophe reading absorbs this story; if only catastrophe-driven selection predicts outcomes, catastrophe_as_necessary_selector does. The hybrid reading survives only if the channels are jointly necessary and no pair is sufficient.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_hybrid_near_miss_learning, conceptual, 'Committer structure: which reading of the catastrophe_avoidance_retention kernel this story instantiates and where the readings disagree.').

omega_variable(
    aviation_medicine_learning_gap,
    'Is the competence gap between aviation and hospital care attributable to incident-sharing networks, or to other differences such as standardization, hierarchy, liability exposure, and regulatory structure?',
    'Comparative study of industries matched on hazard rate and technology but differing in non-punitive reporting protection; measure whether practice changes after reported near-misses reach the relevant decision-makers.',
    'If the gap is due to sharing networks, extending non-punitive reporting and independent analysis should transfer the aviation result; if it is due to the liability regime or hospital hierarchy, reporting reform alone will not move harm rates.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(aviation_medicine_learning_gap, empirical, 'Whether incident-sharing networks are the causal factor in cross-industry competence differences.').

omega_variable(
    drill_fidelity_transfer,
    'How much of the competence credited to high-realism drills transfers to unanticipated events, as opposed to rehearsing pattern-matching to known scenarios?',
    'Compare crews trained on scripted high-realism scenarios with crews trained using unexpected failure injection during line operations, measured on performance in novel events.',
    'If drills mostly rehearse known scenarios, the drill component of the hybrid reading is weaker than claimed and more weight falls on incident absorption and cross-organizational sharing.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(drill_fidelity_transfer, empirical, 'Transfer value of high-realism simulation.').

omega_variable(
    reporting_chilling_mechanism,
    'Is under-reporting in hospital care driven by structural exposure (discoverability, retaliation) or by internalized professional identity (the belief that a competent clinician does not err)?',
    'Jurisdictions that have enacted statutory report protection compared with those that have not, holding specialty and institutional type constant, plus anonymous surveys of reasons for non-reporting.',
    'If structural, legal protection is the fix and suppression is external; if internalized, suppression survives protection and part of the cost is carried by reporters against themselves.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(reporting_chilling_mechanism, empirical, 'Structural versus internalized suppression of incident reporting.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(catastrophe_avoidance_retention__hybrid_near_miss_learning, 1950, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(cata_tr_t1950, catastrophe_avoidance_retention__hybrid_near_miss_learning, theater_ratio, 1950, 0.1).
narrative_ontology:measurement(cata_tr_t1965, catastrophe_avoidance_retention__hybrid_near_miss_learning, theater_ratio, 1965, 0.14).
narrative_ontology:measurement(cata_tr_t1980, catastrophe_avoidance_retention__hybrid_near_miss_learning, theater_ratio, 1980, 0.18).
narrative_ontology:measurement(cata_tr_t1995, catastrophe_avoidance_retention__hybrid_near_miss_learning, theater_ratio, 1995, 0.22).
narrative_ontology:measurement(cata_tr_t2010, catastrophe_avoidance_retention__hybrid_near_miss_learning, theater_ratio, 2010, 0.28).
narrative_ontology:measurement(cata_tr_t2025, catastrophe_avoidance_retention__hybrid_near_miss_learning, theater_ratio, 2025, 0.32).

% Extraction over time
narrative_ontology:measurement(cata_be_t1950, catastrophe_avoidance_retention__hybrid_near_miss_learning, base_extractiveness, 1950, 0.3).
narrative_ontology:measurement(cata_be_t1965, catastrophe_avoidance_retention__hybrid_near_miss_learning, base_extractiveness, 1965, 0.34).
narrative_ontology:measurement(cata_be_t1980, catastrophe_avoidance_retention__hybrid_near_miss_learning, base_extractiveness, 1980, 0.37).
narrative_ontology:measurement(cata_be_t1995, catastrophe_avoidance_retention__hybrid_near_miss_learning, base_extractiveness, 1995, 0.4).
narrative_ontology:measurement(cata_be_t2010, catastrophe_avoidance_retention__hybrid_near_miss_learning, base_extractiveness, 2010, 0.43).
narrative_ontology:measurement(cata_be_t2025, catastrophe_avoidance_retention__hybrid_near_miss_learning, base_extractiveness, 2025, 0.44).

% Suppression requirement over time
narrative_ontology:measurement(cata_su_t1950, catastrophe_avoidance_retention__hybrid_near_miss_learning, suppression_requirement, 1950, 0.75).
narrative_ontology:measurement(cata_su_t1965, catastrophe_avoidance_retention__hybrid_near_miss_learning, suppression_requirement, 1965, 0.7).
narrative_ontology:measurement(cata_su_t1980, catastrophe_avoidance_retention__hybrid_near_miss_learning, suppression_requirement, 1980, 0.58).
narrative_ontology:measurement(cata_su_t1995, catastrophe_avoidance_retention__hybrid_near_miss_learning, suppression_requirement, 1995, 0.54).
narrative_ontology:measurement(cata_su_t2010, catastrophe_avoidance_retention__hybrid_near_miss_learning, suppression_requirement, 2010, 0.52).
narrative_ontology:measurement(cata_su_t2025, catastrophe_avoidance_retention__hybrid_near_miss_learning, suppression_requirement, 2025, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(catastrophe_avoidance_retention__hybrid_near_miss_learning, information_standard).
narrative_ontology:affects_constraint(catastrophe_avoidance_retention__hybrid_near_miss_learning, simulation_as_proxy_catastrophe).
narrative_ontology:affects_constraint(catastrophe_avoidance_retention__hybrid_near_miss_learning, catastrophe_as_necessary_selector).

% DUAL FORMULATION NOTE:
% The catastrophe_avoidance_retention kernel decomposes into three linked readings that differ in where retained competence is located: catastrophe_as_necessary_selector (real events only), hybrid_near_miss_learning (this story: distributed learning, no single channel sufficient), and simulation_as_proxy_catastrophe (drills equivalent to events). Their extraction values differ because what each describes differs: the selector reading assigns the cost to organizations that must fail, the proxy reading to drill budgets, and this reading to the reporters whose disclosure feeds the network.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

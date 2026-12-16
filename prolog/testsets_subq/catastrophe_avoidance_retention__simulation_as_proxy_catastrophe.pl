% ============================================================================
% CONSTRAINT STORY: catastrophe_avoidance_retention__simulation_as_proxy_catastrophe
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_catastrophe_avoidance_retention__simulation_as_proxy_catastrophe, []).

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
 *   constraint_id: catastrophe_avoidance_retention__simulation_as_proxy_catastrophe
 *   human_readable: Simulation-Equivalent Drill Regime for Catastrophe-Avoidance Competence
 *   domain: safety_engineering/organizational_learning
 *
 * SUMMARY:
 *   This constraint is the institutional claim that high-fidelity simulation
 *   constitutes genuine practice: that a crew which has rehearsed a
 *   catastrophic scenario has competently practiced the event itself, so
 *   competence at catastrophe response can be maintained, certified, and
 *   audited without ever incurring a catastrophe. The claim is
 *   operationalized by a drill mandate: regulators write scenario and
 *   fidelity requirements, operators run the drills and keep the records,
 *   vendors supply simulators and scenario libraries, and crews supply the
 *   hours. The arrangement genuinely solves a hard problem, since
 *   catastrophes are the best teacher of catastrophe response and the worst
 *   possible training event, and it also manufactures assurance: the
 *   documented drill is evidence that licensing, insurance, and public
 *   legitimacy accept in place of demonstrated performance. Those two
 *   functions run through the same structure, which is why the claim is
 *   tangled rope rather than rope or snare. The metrics are authored
 *   independently of the claim: the claim states that both functions are real
 *   and load-bearing, while the metrics describe how much of the activity is
 *   documentation rather than competence and how much of the cost is carried
 *   by crews and by the exposed public.
 *
 * KEY AGENTS:
 *   - certifying_regulators: agenda setter and secondary beneficiary (institutional/constrained) - writes and audits the drill standard, receives cheap assurance
 *   - licensed_operators: primary beneficiary (institutional/constrained) - converts catastrophic exposure into an auditable training record
 *   - simulation_training_vendors: beneficiary (organized/mobile) - sells the fidelity the standard requires
 *   - frontline_crews: primary payer (organized/constrained) - supplies the hours and absorbs the evaluation
 *   - at_risk_public: residual-risk payer (powerless/trapped) - bears whatever gap the record does not capture
 *   - offsite_emergency_responders: excluded (moderate/constrained) - would be first on scene, outside the fence in both drills and scenario design
 *   - human_factors_researchers: analytical observer (analytical/analytical) - measures transfer and finds it partial
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(catastrophe_avoidance_retention__simulation_as_proxy_catastrophe, 0.57).
domain_priors:suppression_score(catastrophe_avoidance_retention__simulation_as_proxy_catastrophe, 0.42).
domain_priors:theater_ratio(catastrophe_avoidance_retention__simulation_as_proxy_catastrophe, 0.52).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(catastrophe_avoidance_retention__simulation_as_proxy_catastrophe, extractiveness, 0.57).
narrative_ontology:constraint_metric(catastrophe_avoidance_retention__simulation_as_proxy_catastrophe, suppression_requirement, 0.42).
narrative_ontology:constraint_metric(catastrophe_avoidance_retention__simulation_as_proxy_catastrophe, theater_ratio, 0.52).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(catastrophe_avoidance_retention__simulation_as_proxy_catastrophe, accessibility_collapse, 0.42).
narrative_ontology:constraint_metric(catastrophe_avoidance_retention__simulation_as_proxy_catastrophe, resistance, 0.38).

% --- Constraint claim ---
narrative_ontology:constraint_claim(catastrophe_avoidance_retention__simulation_as_proxy_catastrophe, tangled_rope).
narrative_ontology:human_readable(catastrophe_avoidance_retention__simulation_as_proxy_catastrophe, "Simulation-Equivalent Drill Regime for Catastrophe-Avoidance Competence").
narrative_ontology:topic_domain(catastrophe_avoidance_retention__simulation_as_proxy_catastrophe, "safety_engineering/organizational_learning").

domain_priors:requires_active_enforcement(catastrophe_avoidance_retention__simulation_as_proxy_catastrophe).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(catastrophe_avoidance_retention__simulation_as_proxy_catastrophe, '723bd207-bf3d-4633-a5f2-de193d0a9c41').
narrative_ontology:cs_kernel_codification('723bd207-bf3d-4633-a5f2-de193d0a9c41', formalized).
narrative_ontology:cs_authority_grounding('723bd207-bf3d-4633-a5f2-de193d0a9c41', expertise).
narrative_ontology:cs_interpretation_layer_present('723bd207-bf3d-4633-a5f2-de193d0a9c41').
narrative_ontology:cs_reading_relation('723bd207-bf3d-4633-a5f2-de193d0a9c41', catastrophe_avoidance_retention__catastrophe_as_necessary_selector, forecloses).
narrative_ontology:cs_reading_relation('723bd207-bf3d-4633-a5f2-de193d0a9c41', catastrophe_avoidance_retention__hybrid_near_miss_learning, influences).
narrative_ontology:cs_axiom('723bd207-bf3d-4633-a5f2-de193d0a9c41', foundational, simulation_is_practice_equivalent).
narrative_ontology:cs_axiom_status(simulation_is_practice_equivalent, holdable).
narrative_ontology:cs_axiom_grounding('723bd207-bf3d-4633-a5f2-de193d0a9c41', simulation_is_practice_equivalent, empirically_contingent).
narrative_ontology:cs_axiom('723bd207-bf3d-4633-a5f2-de193d0a9c41', secondary, scheduled_exposure_manages_competence_decay).
narrative_ontology:cs_axiom_status(scheduled_exposure_manages_competence_decay, holdable).
narrative_ontology:cs_axiom_grounding('723bd207-bf3d-4633-a5f2-de193d0a9c41', scheduled_exposure_manages_competence_decay, instrumental).
narrative_ontology:cs_reference_frame('723bd207-bf3d-4633-a5f2-de193d0a9c41', scheduled_simulation_competence_regime).
narrative_ontology:cs_drift_state('723bd207-bf3d-4633-a5f2-de193d0a9c41', contemporary, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('723bd207-bf3d-4633-a5f2-de193d0a9c41', '').
narrative_ontology:cs_kernel_id(catastrophe_avoidance_retention__simulation_as_proxy_catastrophe, catastrophe_avoidance_retention).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(catastrophe_avoidance_retention__simulation_as_proxy_catastrophe, licensed_operators).
narrative_ontology:constraint_beneficiary(catastrophe_avoidance_retention__simulation_as_proxy_catastrophe, simulation_training_vendors).
narrative_ontology:constraint_beneficiary(catastrophe_avoidance_retention__simulation_as_proxy_catastrophe, certifying_regulators).
narrative_ontology:constraint_victim(catastrophe_avoidance_retention__simulation_as_proxy_catastrophe, frontline_crews).
narrative_ontology:constraint_victim(catastrophe_avoidance_retention__simulation_as_proxy_catastrophe, at_risk_public).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Writes and audits the drill requirements that define acceptable evidence of catastrophe-response competence. Certifies operators on documented drill completion and scenario coverage rather than on performance in an actual event, which it cannot observe. Its technical staff move between the regulator and the industries it regulates. Its legitimacy depends on the standard being credible: a catastrophe in a failure mode crews had never rehearsed discredits the standard, while a catastrophe in a rehearsed mode is read as the regime working.
narrative_ontology:constraint_stakeholder(catastrophe_avoidance_retention__simulation_as_proxy_catastrophe, certifying_regulators, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(catastrophe_avoidance_retention__simulation_as_proxy_catastrophe, certifying_regulators, beneficiary).

% Holds the license, the liability, and the insurance relationship. Converts a low-probability catastrophic exposure into a documented training record at a fraction of the cost of live exercises, and shapes fidelity standards through industry working groups. The drill record is an asset that the regulator, the insurer, and the public accept as evidence of readiness. When competence is overstated the operator is exposed to investigation, but that exposure arrives only after an event.
narrative_ontology:constraint_stakeholder(catastrophe_avoidance_retention__simulation_as_proxy_catastrophe, licensed_operators, beneficiary,
    institutional, generational, constrained, national).

% Sells simulators, scenario libraries, instructors, and fidelity certifications. The mandated character of the drills guarantees a market for whatever the standard defines as adequate fidelity, which gives vendors an interest in the technical elaboration of the standard. Highly mobile: the same platforms and instructor cadres can be sold into aviation, nuclear, medicine, or offshore, so a transfer failure in one domain does not follow the vendor into another.
narrative_ontology:constraint_stakeholder(catastrophe_avoidance_retention__simulation_as_proxy_catastrophe, simulation_training_vendors, beneficiary,
    organized, biographical, mobile, global).

% Practices the scenarios written for them, often on top of a full shift, and is evaluated on drill performance by the same hierarchy that designed the scenario. Crews know when a scenario is unrealistically benign, but saying so is a claim that the drill is inadequate made against the people who will rate them. Collectively organized in some sectors and not in others. Exit is possible only at career cost: changing employers changes which scenario library governs them, not the regime.
narrative_ontology:constraint_stakeholder(catastrophe_avoidance_retention__simulation_as_proxy_catastrophe, frontline_crews, payer,
    organized, biographical, constrained, local).

% Bears the residual risk of any gap between drilled competence and real competence. Has no role in defining fidelity or scenario coverage, and encounters the regime only after an event, when the drill record becomes part of the investigation. Cannot exit the exposure: the facilities are where they live and work, and the assurance they receive is the assurance the record supports.
narrative_ontology:constraint_stakeholder(catastrophe_avoidance_retention__simulation_as_proxy_catastrophe, at_risk_public, payer,
    powerless, generational, trapped, regional).

% Would be first on scene at an actual event and are typically outside the fence in both the drills and the scenario design. Their coordination with facility crews is assumed in emergency plans and largely untested by simulation. They hold operational knowledge the drills most lack, and no standing to demand inclusion in them.
narrative_ontology:constraint_stakeholder(catastrophe_avoidance_retention__simulation_as_proxy_catastrophe, offsite_emergency_responders, excluded,
    moderate, immediate, constrained, regional).

% Studies whether training transfers to rare, high-stakes performance. Has access to drill records and incident data, and reports that the procedural component of competence transfers well while stress-response and improvisation components transfer weakly. Publishes into a literature that standards bodies cite selectively, and holds no authority over the standard.
narrative_ontology:constraint_stakeholder(catastrophe_avoidance_retention__simulation_as_proxy_catastrophe, human_factors_researchers, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(catastrophe_avoidance_retention__simulation_as_proxy_catastrophe, licensed_operators).
narrative_ontology:fixing_cost_class(catastrophe_avoidance_retention__simulation_as_proxy_catastrophe, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Lets organizations that manage rare, high-consequence hazards rehearse response without incurring the hazard: procedures, communication, role coordination, and decision-making under simulated stress can be exercised on demand, at any frequency, with no risk of the event itself and at a small fraction of its cost.
% TRANSFER_FUNCTION: Moves crew time, organizational money, and public credibility into scheduled drill and simulation programs; in exchange moves procedural knowledge, some coordination skill, and a documented assurance record to crews, operators, regulators, insurers, and the public. The assurance record is the part of the transfer that non-participating parties actually receive.
% ABSENT_VOICES: Exposed communities and offsite responders carry the consequences of a real event and have no seat in scenario design or fidelity standards. Crews who report that a scenario is unrealistically benign speak through the hierarchy that evaluates them. Future victims of any competence gap are, by construction, not in the room.
% DISAPPEARANCE_RATIONALE: If the drill mandate and the simulation industry vanished overnight, licensing, insurance, and public assurance would lose their evidence base within one audit cycle: operators would have to demonstrate readiness some other way (live exercises, incident records, third-party audit), regulators would have to rebuild an assurance technology, and the simulator market would collapse to voluntary users. The competence work would not vanish, but the exchange rate between competence and legitimacy would be repriced.
% FOUNDING_PROBLEM: Catastrophes are the best teacher of catastrophe response and the worst possible training event: rare, irreversible, and unacceptable to stage. Organizations needed a way to build and to demonstrate competence at managing them without experiencing them, and regulators needed evidence that could be audited in the absence of events.
% FOUNDING_PROBLEM_CORROBORATION: Attested outside the benefiting parties by accident investigation reports that repeatedly find crews unprepared for the failure mode that actually occurred, and by human-factors transfer research showing partial transfer. Operators and regulators attest the problem as well, but their attestation is not independent of the regime they administer.
narrative_ontology:disappearance_verdict(catastrophe_avoidance_retention__simulation_as_proxy_catastrophe, world_rearranges).
narrative_ontology:founding_problem_status(catastrophe_avoidance_retention__simulation_as_proxy_catastrophe, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(catastrophe_avoidance_retention__simulation_as_proxy_catastrophe, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(catastrophe_avoidance_retention__simulation_as_proxy_catastrophe, 'none', 1).
narrative_ontology:epsilon_provenance(catastrophe_avoidance_retention__simulation_as_proxy_catastrophe, 0.57, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(catastrophe_avoidance_retention__simulation_as_proxy_catastrophe_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(catastrophe_avoidance_retention__simulation_as_proxy_catastrophe, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(catastrophe_avoidance_retention__simulation_as_proxy_catastrophe_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction (0.57) is authored from the cost side of the arrangement: crew hours and stress, the compliance and documentation burden, vendor rents guaranteed by mandate, and residual risk transferred to people who never consented to it. It is not near 1.0 because the drills do deliver procedural competence and coordination practice that would otherwise not exist; a pure snare reading would require the coordination story to be entirely cover, and it is not. Suppression (0.42) is moderate: participation is usually a condition of employment rather than of citizenship, dissent is possible but is voiced to the people evaluating you, and the strongest pressure is the absence of an alternative assurance technology rather than active coercion. Theater (0.52) is slightly above half because scenario libraries are shaped by what an operator can reliably pass, documentation is a first-class product of the exercise, and the record has value independent of what it records. Accessibility collapse (0.42) reflects that alternatives are constrained but not gone: near-miss programs, incident-driven revision, voluntary training, and open reporting remain available, they are simply not what the assurance system accepts. Resistance (0.38) is real but low-leverage: crews complain, researchers publish partial-transfer findings, and neither controls the standard. All three metrics share one eight-point grid so every series is authored at every examined time point; the interval runs 1985-2025 because enforcement capacity changed materially over it (post-Piper Alpha offshore safety cases, post-Texas City and Deepwater Horizon process-safety reforms, post-737 MAX simulator-training mandates).
 *
 * PERSPECTIVAL GAP:
 *   From the regulator's seat the constraint is an assurance technology: it converts an unobservable property, readiness for rare events, into an auditable one, and its imperfections are the imperfections of every proxy. From the operator's seat it is a manageable cost that also limits liability. From the crew's seat it is mandatory practice on top of a full shift, evaluated by the chain of command that designed the scenario, where the most realistic scenarios are also the ones that most endanger the evaluation. From the public's seat it is a claim about their safety that they cannot audit and did not commission. From the vendor's seat it is a market defined by the standard. The engine computes these seats from the structural data; the divergence is the measurement, not an error.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries sit near the beneficiary end: licensed_operators collect the liability conversion and cheaper readiness, certifying_regulators collect cheap assurance and legitimacy, simulation_training_vendors collect the mandated market. Victims sit toward the target end: frontline_crews pay in hours, stress, and career exposure under constrained exit, and their organized standing keeps them off the full-target extreme because they can bargain collectively and change employers within the regime; at_risk_public pay in residual risk with trapped exit and powerless standing, which puts them nearest full target. Offsite responders are excluded rather than extracted from, so their position is carried by the exclusion structure rather than by a beneficiary/victim declaration, and human_factors_researchers occupy the analytical seat.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether the drill regime has outlived its mandate. The R5 interview says no: the founding problem (catastrophes cannot be staged as training) is live and the coordination function is real. What has drifted is the ratio: theater has risen as the assurance record has become the auditable product, and the regime's authority now rests substantially on not revising the equivalence premise. That makes it a tangled rope with a rising extraction trend rather than a piton, since a piton requires that no party benefits enough to maintain it while here three parties benefit enough to maintain and expand it. It is also not a snare: the coordination is not a cover story, it is a real and partially effective training technology. If the equivalence premise were abandoned, the classification would move toward scaffold or piton, not toward mountain.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_simulation_as_proxy_catastrophe,
    'Is simulated catastrophe functionally equivalent to actual catastrophe for retaining catastrophe-avoidance competence, or does the kernel''s retention mechanism require real loss?',
    'Cross-reading comparison: catastrophe_as_necessary_selector predicts durable competence gaps exactly where simulation has no lived-loss analog (stress response, improvisation, organizational memory after failure); hybrid_near_miss_learning predicts simulation-only programs will beat catastrophe-only programs but lose to programs that also ingest near-miss and foreign-incident data.',
    'If actual loss is necessary for part of the competence, this reading''s equivalence claim is false for that part and the constraint''s extraction is higher than measured, because the regime would be selling assurance it cannot produce.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(kernel_reading_simulation_as_proxy_catastrophe, conceptual, 'One reading of the catastrophe_avoidance_retention kernel; the sibling readings disagree about whether simulated loss can stand in for actual loss.').

omega_variable(
    transfer_fidelity_versus_stress_realism,
    'Does high-fidelity simulation transfer the stress-response and improvisation components of catastrophe competence, or only the procedural components?',
    'Compare crews trained on the same failure mode in simulation against crews with lived incident experience on novel scenarios, using physiological stress markers during drills and during real events; also mine investigation reports for whether crews had rehearsed the failure mode that actually occurred.',
    'If only procedural components transfer, the equivalence claim covers a minority of what catastrophe response requires and the theater share should be read as higher than authored.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(transfer_fidelity_versus_stress_realism, empirical, 'Whether simulation transfers the stress and improvisation components of competence, not only procedures.').

omega_variable(
    scenario_design_vs_evaluation_incentive,
    'What share of drill hours go to scenarios that would expose a competence gap rather than to scenarios the operator can reliably pass?',
    'Audit scenario libraries against incident records: do the drilled failure modes match the ones that occur? Compare drill pass rates with subsequent incident performance at the same sites.',
    'If the share is small, most of the measured coordination is real while most of the measured assurance is not, which moves the constraint toward the snare end.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(scenario_design_vs_evaluation_incentive, empirical, 'How much of the drill program is designed to reveal gaps rather than to pass evaluation.').

omega_variable(
    residual_risk_acceptability,
    'Is the residual risk transferred to exposed communities acceptable, given that the alternative (live exercises) is more dangerous to participants and less frequent?',
    'Normative and political deliberation by the parties bearing the risk, informed by transfer evidence; not resolvable by data alone.',
    'If not acceptable, the cost imposed on at_risk_public is unjustified even when simulation is the best available training technology, and the constraint requires a different distribution of assurance (for example community representation in scenario design).',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(residual_risk_acceptability, preference, 'Whether the residual-risk transfer to the public is acceptable given the alternatives.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(catastrophe_avoidance_retention__simulation_as_proxy_catastrophe, 1985, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(cata_tr_t1985, catastrophe_avoidance_retention__simulation_as_proxy_catastrophe, theater_ratio, 1985, 0.34).
narrative_ontology:measurement(cata_tr_t1990, catastrophe_avoidance_retention__simulation_as_proxy_catastrophe, theater_ratio, 1990, 0.38).
narrative_ontology:measurement(cata_tr_t1996, catastrophe_avoidance_retention__simulation_as_proxy_catastrophe, theater_ratio, 1996, 0.41).
narrative_ontology:measurement(cata_tr_t2002, catastrophe_avoidance_retention__simulation_as_proxy_catastrophe, theater_ratio, 2002, 0.44).
narrative_ontology:measurement(cata_tr_t2008, catastrophe_avoidance_retention__simulation_as_proxy_catastrophe, theater_ratio, 2008, 0.46).
narrative_ontology:measurement(cata_tr_t2014, catastrophe_avoidance_retention__simulation_as_proxy_catastrophe, theater_ratio, 2014, 0.48).
narrative_ontology:measurement(cata_tr_t2020, catastrophe_avoidance_retention__simulation_as_proxy_catastrophe, theater_ratio, 2020, 0.5).
narrative_ontology:measurement(cata_tr_t2025, catastrophe_avoidance_retention__simulation_as_proxy_catastrophe, theater_ratio, 2025, 0.52).

% Extraction over time
narrative_ontology:measurement(cata_be_t1985, catastrophe_avoidance_retention__simulation_as_proxy_catastrophe, base_extractiveness, 1985, 0.44).
narrative_ontology:measurement(cata_be_t1990, catastrophe_avoidance_retention__simulation_as_proxy_catastrophe, base_extractiveness, 1990, 0.47).
narrative_ontology:measurement(cata_be_t1996, catastrophe_avoidance_retention__simulation_as_proxy_catastrophe, base_extractiveness, 1996, 0.5).
narrative_ontology:measurement(cata_be_t2002, catastrophe_avoidance_retention__simulation_as_proxy_catastrophe, base_extractiveness, 2002, 0.52).
narrative_ontology:measurement(cata_be_t2008, catastrophe_avoidance_retention__simulation_as_proxy_catastrophe, base_extractiveness, 2008, 0.54).
narrative_ontology:measurement(cata_be_t2014, catastrophe_avoidance_retention__simulation_as_proxy_catastrophe, base_extractiveness, 2014, 0.55).
narrative_ontology:measurement(cata_be_t2020, catastrophe_avoidance_retention__simulation_as_proxy_catastrophe, base_extractiveness, 2020, 0.56).
narrative_ontology:measurement(cata_be_t2025, catastrophe_avoidance_retention__simulation_as_proxy_catastrophe, base_extractiveness, 2025, 0.57).

% Suppression requirement over time
narrative_ontology:measurement(cata_su_t1985, catastrophe_avoidance_retention__simulation_as_proxy_catastrophe, suppression_requirement, 1985, 0.28).
narrative_ontology:measurement(cata_su_t1990, catastrophe_avoidance_retention__simulation_as_proxy_catastrophe, suppression_requirement, 1990, 0.31).
narrative_ontology:measurement(cata_su_t1996, catastrophe_avoidance_retention__simulation_as_proxy_catastrophe, suppression_requirement, 1996, 0.34).
narrative_ontology:measurement(cata_su_t2002, catastrophe_avoidance_retention__simulation_as_proxy_catastrophe, suppression_requirement, 2002, 0.36).
narrative_ontology:measurement(cata_su_t2008, catastrophe_avoidance_retention__simulation_as_proxy_catastrophe, suppression_requirement, 2008, 0.38).
narrative_ontology:measurement(cata_su_t2014, catastrophe_avoidance_retention__simulation_as_proxy_catastrophe, suppression_requirement, 2014, 0.4).
narrative_ontology:measurement(cata_su_t2020, catastrophe_avoidance_retention__simulation_as_proxy_catastrophe, suppression_requirement, 2020, 0.41).
narrative_ontology:measurement(cata_su_t2025, catastrophe_avoidance_retention__simulation_as_proxy_catastrophe, suppression_requirement, 2025, 0.42).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(catastrophe_avoidance_retention__simulation_as_proxy_catastrophe, enforcement_mechanism).
narrative_ontology:affects_constraint(catastrophe_avoidance_retention__simulation_as_proxy_catastrophe, catastrophe_avoidance_retention__catastrophe_as_necessary_selector).
narrative_ontology:affects_constraint(catastrophe_avoidance_retention__simulation_as_proxy_catastrophe, catastrophe_avoidance_retention__hybrid_near_miss_learning).

% DUAL FORMULATION NOTE:
% Constraint family for kernel catastrophe_avoidance_retention. The three readings share the referent (retention of catastrophe-avoidance competence) and differ in the mechanism claimed, so each is a separate constraint with its own epsilon assessed over the same standing arrangement. This reading links to both siblings; no upstream/downstream ordering is asserted because the readings are rival accounts of one mechanism rather than a decomposition of one claim into parts.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

% ============================================================================
% CONSTRAINT STORY: rogers_commission_findings__engineering_absolute_threshold
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_rogers_commission_findings__engineering_absolute_threshold, []).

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
 *   constraint_id: rogers_commission_findings__engineering_absolute_threshold
 *   human_readable: Booster Joint Certification Gate: Flight Operations Suspended Until O-Ring Redesign Certified
 *   domain: organizational_safety/technology_governance/regulatory_compliance
 *
 * SUMMARY:
 *   After the loss of a flight vehicle and its crew, the Rogers Commission
 *   findings are read here as an absolute technical boundary: no flight
 *   operations until the booster joint redesign is certified. This story
 *   instantiates one reading of that kernel (engineering_absolute_threshold);
 *   sibling readings take the same document as a compliance-process mandate
 *   and as a risk-quantification requirement. Under this reading the Flight
 *   Readiness Review becomes a veto body, the fleet is grounded for the
 *   interval, and the cost of the boundary is carried by launch cadence, the
 *   booster contractor, and the payload customers whose missions slip. The
 *   claimed type is authored independently of the metrics: the constraint is
 *   claimed as hybrid coordination, while the metrics describe a heavily
 *   suppressive, substantially extractive arrangement whose benefits are
 *   diffuse and whose costs are concentrated.
 *
 * KEY AGENTS:
 *   - flight_readiness_review_engineers: agenda setter and beneficiary (organized power / constrained exit) â hold the certification veto
 *   - flight_crew_members: primary beneficiary (moderate power / trapped exit) â the parties whose survival the boundary protects, with no exit from the vehicle
 *   - solid_rocket_booster_contractor: payer (powerful / constrained) â bears redesign cost and revenue loss while retaining the production relationship
 *   - nasa_launch_operations_workforce: payer (organized / constrained) â the program whose cadence is suppressed
 *   - payload_launch_customers: payer (organized / constrained) â missions delayed with no equivalent alternative in the interval
 *   - nasa_senior_management: payer and secondary agenda setter (institutional / constrained) â administers the gate while bearing its political cost
 *   - independent_materials_engineers: excluded (moderate / analytical) â see the joint design basis but hold no seat at the readiness review
 *   - rogers_commission_panelists: observer (analytical / analytical) â authored the findings that constitute the kernel
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(rogers_commission_findings__engineering_absolute_threshold, 0.62).
domain_priors:suppression_score(rogers_commission_findings__engineering_absolute_threshold, 0.85).
domain_priors:theater_ratio(rogers_commission_findings__engineering_absolute_threshold, 0.22).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(rogers_commission_findings__engineering_absolute_threshold, extractiveness, 0.62).
narrative_ontology:constraint_metric(rogers_commission_findings__engineering_absolute_threshold, suppression_requirement, 0.85).
narrative_ontology:constraint_metric(rogers_commission_findings__engineering_absolute_threshold, theater_ratio, 0.22).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(rogers_commission_findings__engineering_absolute_threshold, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(rogers_commission_findings__engineering_absolute_threshold, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(rogers_commission_findings__engineering_absolute_threshold, tangled_rope).
narrative_ontology:human_readable(rogers_commission_findings__engineering_absolute_threshold, "Booster Joint Certification Gate: Flight Operations Suspended Until O-Ring Redesign Certified").
narrative_ontology:topic_domain(rogers_commission_findings__engineering_absolute_threshold, "organizational_safety/technology_governance/regulatory_compliance").

domain_priors:requires_active_enforcement(rogers_commission_findings__engineering_absolute_threshold).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(rogers_commission_findings__engineering_absolute_threshold, '05fb79f3-cc34-48e0-804a-5500a396800a').
narrative_ontology:cs_kernel_codification('05fb79f3-cc34-48e0-804a-5500a396800a', formalized).
narrative_ontology:cs_authority_grounding('05fb79f3-cc34-48e0-804a-5500a396800a', expertise).
narrative_ontology:cs_interpretation_layer_present('05fb79f3-cc34-48e0-804a-5500a396800a').
narrative_ontology:cs_reading_relation('05fb79f3-cc34-48e0-804a-5500a396800a', rogers_commission_findings__management_compliance_narrative, forecloses).
narrative_ontology:cs_reading_relation('05fb79f3-cc34-48e0-804a-5500a396800a', rogers_commission_findings__actuarial_risk_acceptance, influences).
narrative_ontology:cs_axiom('05fb79f3-cc34-48e0-804a-5500a396800a', foundational, flight_prohibited_absent_certified_redesign).
narrative_ontology:cs_axiom_status(flight_prohibited_absent_certified_redesign, holdable).
narrative_ontology:cs_axiom_grounding('05fb79f3-cc34-48e0-804a-5500a396800a', flight_prohibited_absent_certified_redesign, empirically_contingent).
narrative_ontology:cs_axiom('05fb79f3-cc34-48e0-804a-5500a396800a', foundational, engineering_veto_binds_over_schedule_documentation).
narrative_ontology:cs_axiom_status(engineering_veto_binds_over_schedule_documentation, holdable).
narrative_ontology:cs_axiom_grounding('05fb79f3-cc34-48e0-804a-5500a396800a', engineering_veto_binds_over_schedule_documentation, deontological).
narrative_ontology:cs_axiom('05fb79f3-cc34-48e0-804a-5500a396800a', secondary, contractor_self_certification_sufficient).
narrative_ontology:cs_axiom_status(contractor_self_certification_sufficient, overridden).
narrative_ontology:cs_axiom_grounding('05fb79f3-cc34-48e0-804a-5500a396800a', contractor_self_certification_sufficient, conventional).
narrative_ontology:cs_reference_frame('05fb79f3-cc34-48e0-804a-5500a396800a', flight_grounded_until_certified).
narrative_ontology:cs_drift_state('05fb79f3-cc34-48e0-804a-5500a396800a', post_return_to_flight, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('05fb79f3-cc34-48e0-804a-5500a396800a', '').
narrative_ontology:cs_kernel_id(rogers_commission_findings__engineering_absolute_threshold, rogers_commission_findings).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(rogers_commission_findings__engineering_absolute_threshold, flight_crew_members).
narrative_ontology:constraint_beneficiary(rogers_commission_findings__engineering_absolute_threshold, flight_readiness_review_engineers).
narrative_ontology:constraint_victim(rogers_commission_findings__engineering_absolute_threshold, nasa_launch_operations_workforce).
narrative_ontology:constraint_victim(rogers_commission_findings__engineering_absolute_threshold, solid_rocket_booster_contractor).
narrative_ontology:constraint_victim(rogers_commission_findings__engineering_absolute_threshold, payload_launch_customers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(rogers_commission_findings__engineering_absolute_threshold, nasa_senior_management).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Sit on the readiness review board and sign, or refuse to sign, the certification that a critical failure mode has been closed. Under this reading their refusal alone stops a launch: the board's technical judgment is the gate rather than advice to a program manager. Their authority is procedural rather than positional, it depends on the board's findings being treated as binding, and it costs them career capital every time they exercise it against a launch date.
narrative_ontology:constraint_stakeholder(rogers_commission_findings__engineering_absolute_threshold, flight_readiness_review_engineers, agenda_setter,
    organized, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(rogers_commission_findings__engineering_absolute_threshold, flight_readiness_review_engineers, beneficiary).

% Are the people who ride the vehicle. They receive the safety margin the boundary creates and have essentially no exit: declining a mission ends a flight career, and the decision to fly is made by others. Their representatives can speak at reviews but cannot certify or de-certify hardware.
narrative_ontology:constraint_stakeholder(rogers_commission_findings__engineering_absolute_threshold, flight_crew_members, beneficiary,
    moderate, biographical, trapped, national).

% Builds the booster whose field joint is the object of the certification. It bears redesign engineering cost and loses production revenue while the fleet is grounded, and its engineering staff must demonstrate to the board that the joint holds across the launch envelope. It keeps the production relationship throughout, so the grounding costs it revenue and reputation rather than market position.
narrative_ontology:constraint_stakeholder(rogers_commission_findings__engineering_absolute_threshold, solid_rocket_booster_contractor, payer,
    powerful, generational, constrained, national).

% Runs the launch processing, mission planning, and range work that stops when the fleet is grounded. Their schedules, budgets, and in some cases their jobs depend on cadence, and their only route out is leaving the program. They are the seat that most consistently argues for a date.
narrative_ontology:constraint_stakeholder(rogers_commission_findings__engineering_absolute_threshold, nasa_launch_operations_workforce, payer,
    organized, biographical, constrained, national).

% Own the spacecraft waiting to fly: commercial satellites, science missions, and defense payloads with launch windows, orbital constraints, and contract deadlines. In this interval the alternative launch vehicles are themselves grounded or fully booked, so waiting is the only option. They bear the schedule cost and hold none of the certification authority.
narrative_ontology:constraint_stakeholder(rogers_commission_findings__engineering_absolute_threshold, payload_launch_customers, payer,
    organized, biographical, constrained, global).

% Administers the program and the certification process, answers to oversight and appropriators, and carries the political cost of a grounded fleet. They cannot lift the boundary without the board's certification and cannot leave the institution without abandoning the program, so they sit between the technical gate and the schedule pressure.
narrative_ontology:constraint_stakeholder(rogers_commission_findings__engineering_absolute_threshold, nasa_senior_management, payer,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(rogers_commission_findings__engineering_absolute_threshold, nasa_senior_management, agenda_setter).

% Study the joint design basis outside the certification chain. They can read the test data and publish objections, but they hold no seat at the readiness review and no authority to certify. Their findings enter the process only if the board or the contractor chooses to take them up.
narrative_ontology:constraint_stakeholder(rogers_commission_findings__engineering_absolute_threshold, independent_materials_engineers, excluded,
    moderate, biographical, analytical, national).

% Wrote the findings that constitute the kernel. They take testimony, commission independent analysis, and produce a document whose language different readings then operationalize. They do not administer the resulting gate and do not bear its cost.
narrative_ontology:constraint_stakeholder(rogers_commission_findings__engineering_absolute_threshold, rogers_commission_panelists, observer,
    analytical, generational, analytical, national).

narrative_ontology:fixing_cost_class(rogers_commission_findings__engineering_absolute_threshold, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Establishes a shared technical criterion for booster joint integrity and a decision rule under which no flight proceeds while a known critical failure mode remains uncertified, solving the problem of how a launch program commits to flight when the technical evidence is incomplete and the schedule is pressing.
% TRANSFER_FUNCTION: Moves schedule, budget, and mission opportunity away from the launch program, the booster contractor, and payload customers, and transfers the safety margin to the flight crews; simultaneously transfers decision authority from program management to the technical review board.
% ABSENT_VOICES: The crews, whose lives the boundary protects, are not in the room where certification is decided and speak only through representatives. Independent materials engineers outside the chain can see the joint design basis but have no vote. The schedule-bearing seats do have a voice but no certification authority. All three absences are structural to the arrangement rather than accidental.
% DISAPPEARANCE_RATIONALE: If the absolute threshold vanished overnight, launch processing would restart on schedule pressure within weeks, the readiness review would revert to an advisory body whose dissent could be waived, and the joint certification would stop being a gate. The crews would fly on the pre-accident decision rule, the contractor's redesign obligations would lose their forcing function, and the program would reorganize around cadence.
% FOUNDING_PROBLEM: A launch program had to decide whether to fly with a booster joint that had never been demonstrated to hold at the coldest conditions in its envelope, with no validated model of joint erosion, and with a management chain that treated engineering objection as advice rather than as a barrier.
% FOUNDING_PROBLEM_CORROBORATION: The commission's independent investigators and the materials specialists outside the program attest that the joint behavior under cold conditions was incompletely characterized, and the crews' own safety representatives attest the consequence. The booster contractor attests the problem is resolved by redesign certification, which is a self-interested attestation and is not counted as outside corroboration. No party outside the benefiting set attests that the founding problem is dead.
narrative_ontology:disappearance_verdict(rogers_commission_findings__engineering_absolute_threshold, world_rearranges).
narrative_ontology:founding_problem_status(rogers_commission_findings__engineering_absolute_threshold, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(rogers_commission_findings__engineering_absolute_threshold, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(rogers_commission_findings__engineering_absolute_threshold, 'none', 1).
narrative_ontology:epsilon_provenance(rogers_commission_findings__engineering_absolute_threshold, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(rogers_commission_findings__engineering_absolute_threshold_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(rogers_commission_findings__engineering_absolute_threshold, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(rogers_commission_findings__engineering_absolute_threshold_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.62 because the boundary's cost is real and concentrated: a thirty-two month grounding, redesign engineering charged to the contractor, and slipped missions for payload customers. Suppression is 0.85 because the boundary operates by prohibition rather than preference: the fleet does not fly, and the only route past it is the board's certification. Theater is 0.22: the certification work is substantive, but a rising share of review activity is documentation and process maintenance rather than new test evidence, and the ratio climbs across the interval. Accessibility collapse 0.55 and resistance 0.60 describe a boundary that leaves real alternatives partly open (waivers, alternate boosters, mission rebooking) and meets sustained schedule pressure. All three tracked metrics share one time grid so every value is authored at every examined point.
 *
 * PERSPECTIVAL GAP:
 *   The board's seat and the program's seat compute differently from the same structure. From the board, the boundary is a coordination achievement: a shared technical standard plus a decision rule that survives schedule pressure. From the launch operations and payload seats, the same boundary is a cost they cannot decline, with no vote and no exit. From the contractor, it is simultaneously a revenue loss and a shield against liability. The crews sit closest to pure benefit and have the least exit of anyone. The engine computes these divergences from the declared roles, powers, and exits; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Flight crew members are declared beneficiaries: the boundary's purpose and effect is to hold flight until the hardware is certified, which subsidizes their survival. Readiness review engineers are beneficiaries in that their judgment is constituted as binding authority, but they are also the agenda setters, so they are not pure recipients. The booster contractor, the launch operations workforce, and payload customers are declared victims: each bears a cost through the same structure that coordinates the crews. The single override moves the powerful atom (the contractor) from a derived full-target position toward 0.6: the contractor loses revenue during the grounding but keeps the production relationship and gains liability protection from certification, so it is not a pure target.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate is not atrophied: the technical problem the boundary addresses, an uncertified critical failure mode in a pressure vessel joint, remains live and is why the boundary holds for the whole interval. The classification risk here runs the other way, toward reading a genuine coordination constraint as pure extraction because its costs are visible and its benefits diffuse. High suppression plus concentrated payers would support a pure-extraction reading from the cadence seat; the crew-seat position and the substantive certification work pull the story-level claim toward hybrid coordination. The theater measurement is the discriminator for the opposite failure, a boundary that persists as ritual after the technical work stops.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This constraint is the engineering_absolute_threshold reading of the Rogers Commission findings kernel. Where exactly does it diverge from the management_compliance_narrative and actuarial_risk_acceptance readings: in the decision rule, in the seat holding the veto, or in the evidentiary standard?',
    'Author all three readings against the same kernel and compare their per-seat classifications. The readings share the kernel text but assign certification authority to different seats and admit different evidence as sufficient to fly.',
    'If the divergence is in the decision rule alone, the three readings are one constraint with different parameter values and should be merged under epsilon-invariance. If it lies in the authority seat and the evidentiary standard, they are genuinely distinct constraints and stay separate.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Where the three Rogers readings structurally diverge.').

omega_variable(
    veto_bindingness,
    'Is the engineering veto binding in practice, that is, can a readiness review refusal actually hold the fleet, or is it a recorded dissent that management can waive?',
    'Trace launch decisions across the interval: count refusals and whether any launch proceeded over one. Post-interval waiver practice is the decisive test.',
    'If the veto is waivable, the constraint''s effective suppression is lower than the grounding narrative implies and the authority sits with management rather than the board; the seat classifications invert.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(veto_bindingness, empirical, 'Whether the engineering veto binds or merely records.').

omega_variable(
    certification_completeness,
    'Does the O-ring redesign certification actually establish a cold-temperature margin, or does it certify a joint that remains untested across the observed launch envelope?',
    'Independent review of the certification test matrix against the observed ambient temperature range; the post-interval flight record is the natural experiment.',
    'If certification is incomplete, part of the interval''s suppression is theater and the constraint drifts toward a degraded form. If complete, the boundary performs the work it claims.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(certification_completeness, empirical, 'Whether the certification establishes the margin it asserts.').

omega_variable(
    extraction_attribution,
    'Are the program delays a cost of the safety boundary, or a cost of the program''s earlier failure to redesign that is mis-attributed to the boundary?',
    'Counterfactual cost accounting: the cost of a redesign begun before the accident compared with the grounded-fleet cost actually incurred.',
    'If the delays are mostly inherited rather than caused by the boundary, base extractiveness is over-attributed and the constraint reads as more extractive than it is.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(extraction_attribution, conceptual, 'Whether delay costs belong to the boundary or to prior neglect.').

omega_variable(
    memory_dependence,
    'Does the boundary''s suppression depend on the memory of the accident, and how does it decay as institutional memory fades and personnel turn over?',
    'Compare enforcement intensity across crew generations and after leadership turnover; look for waiver frequency as a function of time since the accident.',
    'If suppression is memory-dependent, the constraint''s long-run type trends toward a weaker form regardless of the certification text.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(memory_dependence, empirical, 'Whether the boundary''s force is memory-dependent.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(rogers_commission_findings__engineering_absolute_threshold, 0, 32).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(roge_tr_t0, rogers_commission_findings__engineering_absolute_threshold, theater_ratio, 0, 0.1).
narrative_ontology:measurement(roge_tr_t6, rogers_commission_findings__engineering_absolute_threshold, theater_ratio, 6, 0.12).
narrative_ontology:measurement(roge_tr_t12, rogers_commission_findings__engineering_absolute_threshold, theater_ratio, 12, 0.15).
narrative_ontology:measurement(roge_tr_t18, rogers_commission_findings__engineering_absolute_threshold, theater_ratio, 18, 0.18).
narrative_ontology:measurement(roge_tr_t24, rogers_commission_findings__engineering_absolute_threshold, theater_ratio, 24, 0.21).
narrative_ontology:measurement(roge_tr_t32, rogers_commission_findings__engineering_absolute_threshold, theater_ratio, 32, 0.22).

% Extraction over time
narrative_ontology:measurement(roge_be_t0, rogers_commission_findings__engineering_absolute_threshold, base_extractiveness, 0, 0.48).
narrative_ontology:measurement(roge_be_t6, rogers_commission_findings__engineering_absolute_threshold, base_extractiveness, 6, 0.52).
narrative_ontology:measurement(roge_be_t12, rogers_commission_findings__engineering_absolute_threshold, base_extractiveness, 12, 0.55).
narrative_ontology:measurement(roge_be_t18, rogers_commission_findings__engineering_absolute_threshold, base_extractiveness, 18, 0.58).
narrative_ontology:measurement(roge_be_t24, rogers_commission_findings__engineering_absolute_threshold, base_extractiveness, 24, 0.6).
narrative_ontology:measurement(roge_be_t32, rogers_commission_findings__engineering_absolute_threshold, base_extractiveness, 32, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(roge_su_t0, rogers_commission_findings__engineering_absolute_threshold, suppression_requirement, 0, 0.94).
narrative_ontology:measurement(roge_su_t6, rogers_commission_findings__engineering_absolute_threshold, suppression_requirement, 6, 0.93).
narrative_ontology:measurement(roge_su_t12, rogers_commission_findings__engineering_absolute_threshold, suppression_requirement, 12, 0.92).
narrative_ontology:measurement(roge_su_t18, rogers_commission_findings__engineering_absolute_threshold, suppression_requirement, 18, 0.9).
narrative_ontology:measurement(roge_su_t24, rogers_commission_findings__engineering_absolute_threshold, suppression_requirement, 24, 0.88).
narrative_ontology:measurement(roge_su_t32, rogers_commission_findings__engineering_absolute_threshold, suppression_requirement, 32, 0.85).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(rogers_commission_findings__engineering_absolute_threshold, enforcement_mechanism).
narrative_ontology:affects_constraint(rogers_commission_findings__engineering_absolute_threshold, rogers_commission_findings__management_compliance_narrative).
narrative_ontology:affects_constraint(rogers_commission_findings__engineering_absolute_threshold, rogers_commission_findings__actuarial_risk_acceptance).

% DUAL FORMULATION NOTE:
% Constraint family decomposition of the Rogers Commission findings kernel. This reading (engineering_absolute_threshold) treats the findings as establishing a technical necessary condition; the sibling readings treat the same text as a process obligation and as a risk-quantification requirement. The readings differ in epsilon because they govern different decision rules over the same institution, and they are linked rather than merged so each keeps a stable referent.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(rogers_commission_findings__engineering_absolute_threshold, powerful, 0.6).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

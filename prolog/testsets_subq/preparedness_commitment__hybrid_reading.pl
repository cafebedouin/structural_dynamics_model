% ============================================================================
% CONSTRAINT STORY: preparedness_commitment__hybrid_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-25
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_preparedness_commitment__hybrid_reading, []).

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
 *   constraint_id: preparedness_commitment__hybrid_reading
 *   human_readable: Layered Disaster Preparedness Commitment System (Memorial + Competence Layers)
 *   domain: institutional/public_safety/commitment_systems
 *
 * SUMMARY:
 *   Preparedness is a standing institutional arrangement that maintains a
 *   capability nobody wants to use: warning systems, stockpiles, trained
 *   staff, mutual-aid compacts, and the plans that tie them together. It has
 *   two distinguishable layers. The memorial layer carries the record of past
 *   disasters and the moral commitment that keeps legislatures and publics
 *   paying between events; the competence layer carries the exercised
 *   logistics, training, and maintained equipment that determine whether
 *   anyone can act when an event arrives. This story is ONE READING of the
 *   preparedness_commitment kernel: the hybrid reading, which holds that both
 *   layers perform real and different functions, that memorial elements
 *   stabilize commitment across generations while competence elements
 *   maintain operation, and that the tension between them is an intrinsic
 *   maintenance cost. Sibling readings are the husk reading (memorial
 *   performance without operational retention) and the competence reading
 *   (preparedness as live exercised knowledge). Per the epsilon-invariance
 *   discipline, this file authors one reading's epsilon over the standing
 *   arrangement under contest, not the ideal the reading recommends; the
 *   sibling readings are separate constraints linked through the network
 *   section. Interval units are years over a sixty-year institutional arc:
 *   T=0 marks consolidation of the agency-centered arrangement, T=60 the
 *   contemporary audit-driven regime.
 *
 * KEY AGENTS:
 *   - emergency_management_agencies: agenda setter (institutional/constrained) - administers doctrine, grants, and certification; collects budget authority and mandate power
 *   - legislative_budget_committees: agenda setter (institutional/mobile) - funds by attention; can reprioritize without leaving office
 *   - preparedness_contractors: beneficiary (organized/mobile) - sells exercise, planning, logistics, and reconstruction services into the readiness budget
 *   - frontline_responders: payer (moderate/constrained) - staffs drills and activations; absorbs uncompensated hours
 *   - at_risk_residents: payer (powerless/trapped) - bears residual risk with almost no voice
 *   - unfunded_local_jurisdictions: payer (moderate/trapped) - carries statutory responsibility with conditional funding
 *   - survivor_and_memorial_communities: beneficiary/payer (organized/constrained) - keeps the record and performs unpaid memory work
 *   - oversight_and_audit_bodies: analytical observer (institutional/analytical) - measures the gap between documented and demonstrated capability
 *   - evacuation_incapable_residents: excluded (powerless/trapped) - appears in annexes, not in drill design
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(preparedness_commitment__hybrid_reading, 0.52).
domain_priors:suppression_score(preparedness_commitment__hybrid_reading, 0.35).
domain_priors:theater_ratio(preparedness_commitment__hybrid_reading, 0.38).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(preparedness_commitment__hybrid_reading, extractiveness, 0.52).
narrative_ontology:constraint_metric(preparedness_commitment__hybrid_reading, suppression_requirement, 0.35).
narrative_ontology:constraint_metric(preparedness_commitment__hybrid_reading, theater_ratio, 0.38).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(preparedness_commitment__hybrid_reading, accessibility_collapse, 0.3).
narrative_ontology:constraint_metric(preparedness_commitment__hybrid_reading, resistance, 0.4).

% --- Constraint claim ---
narrative_ontology:constraint_claim(preparedness_commitment__hybrid_reading, tangled_rope).
narrative_ontology:human_readable(preparedness_commitment__hybrid_reading, "Layered Disaster Preparedness Commitment System (Memorial + Competence Layers)").
narrative_ontology:topic_domain(preparedness_commitment__hybrid_reading, "institutional/public_safety/commitment_systems").

domain_priors:requires_active_enforcement(preparedness_commitment__hybrid_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(preparedness_commitment__hybrid_reading, '53bf640a-497e-4b17-bc37-dc895d85bf8d').
narrative_ontology:cs_kernel_codification('53bf640a-497e-4b17-bc37-dc895d85bf8d', formalized).
narrative_ontology:cs_authority_grounding('53bf640a-497e-4b17-bc37-dc895d85bf8d', expertise).
narrative_ontology:cs_interpretation_layer_present('53bf640a-497e-4b17-bc37-dc895d85bf8d').
narrative_ontology:cs_reading_relation('53bf640a-497e-4b17-bc37-dc895d85bf8d', preparedness_commitment__husk_reading, coexists_with).
narrative_ontology:cs_reading_relation('53bf640a-497e-4b17-bc37-dc895d85bf8d', preparedness_commitment__competence_reading, influences).
narrative_ontology:cs_axiom('53bf640a-497e-4b17-bc37-dc895d85bf8d', foundational, layered_functions_are_separable_and_both_required).
narrative_ontology:cs_axiom_status(layered_functions_are_separable_and_both_required, holdable).
narrative_ontology:cs_axiom_grounding('53bf640a-497e-4b17-bc37-dc895d85bf8d', layered_functions_are_separable_and_both_required, empirically_contingent).
narrative_ontology:cs_axiom('53bf640a-497e-4b17-bc37-dc895d85bf8d', foundational, memorial_carriers_sustain_cross_generational_commitment).
narrative_ontology:cs_axiom_status(memorial_carriers_sustain_cross_generational_commitment, holdable).
narrative_ontology:cs_axiom_grounding('53bf640a-497e-4b17-bc37-dc895d85bf8d', memorial_carriers_sustain_cross_generational_commitment, instrumental).
narrative_ontology:cs_reference_frame('53bf640a-497e-4b17-bc37-dc895d85bf8d', layered_memorial_competence_system).
narrative_ontology:cs_drift_state('53bf640a-497e-4b17-bc37-dc895d85bf8d', contemporary_post_incident_audit_era, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('53bf640a-497e-4b17-bc37-dc895d85bf8d', '').
narrative_ontology:cs_kernel_id(preparedness_commitment__hybrid_reading, preparedness_commitment).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(preparedness_commitment__hybrid_reading, emergency_management_agencies).
narrative_ontology:constraint_beneficiary(preparedness_commitment__hybrid_reading, preparedness_contractors).
narrative_ontology:constraint_victim(preparedness_commitment__hybrid_reading, frontline_responders).
narrative_ontology:constraint_victim(preparedness_commitment__hybrid_reading, at_risk_residents).
narrative_ontology:constraint_victim(preparedness_commitment__hybrid_reading, unfunded_local_jurisdictions).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(preparedness_commitment__hybrid_reading, survivor_and_memorial_communities).
narrative_ontology:constraint_victim(preparedness_commitment__hybrid_reading, survivor_and_memorial_communities).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the preparedness regime: writes doctrine and exercise requirements, distributes grants, certifies jurisdictions as ready, and keeps the institutional memory of past disasters that justifies the budget line. Receives appropriations and statutory authority; is judged on visible exercises and on outcomes after events. Leadership turns over with administrations, but the institution cannot leave its role.
narrative_ontology:constraint_stakeholder(preparedness_commitment__hybrid_reading, emergency_management_agencies, agenda_setter,
    institutional, generational, constrained, national).

% Sets appropriations and attaches conditions to grants. Money follows attention: anniversary years, recent disasters, and visible exercises move it more reliably than risk assessments do. Members answer to voters rather than to residents in exposed places, and can shift priorities without leaving office.
narrative_ontology:constraint_stakeholder(preparedness_commitment__hybrid_reading, legislative_budget_committees, agenda_setter,
    institutional, generational, mobile, national).

% Sells exercise design, planning software, training, logistics, and reconstruction services under contracts that scale with program budgets. Is not obligated to remain in the field and can move to other markets or other agencies. Collects revenue from the readiness budget whether or not the capability it supports is later exercised in an event.
narrative_ontology:constraint_stakeholder(preparedness_commitment__hybrid_reading, preparedness_contractors, beneficiary,
    organized, biographical, mobile, national).

% Staffs drills, submits to evaluations, is recalled for activations, and performs the work the plans describe. Receives training, equipment, and professional standing; absorbs schedule disruption, uncompensated hours, and physical exposure. Can leave the profession, but not without losing pension and the identity built into it.
narrative_ontology:constraint_stakeholder(preparedness_commitment__hybrid_reading, frontline_responders, payer,
    moderate, biographical, constrained, regional).

% Lives in the exposed place, pays for the system through taxes and insurance, is told a plan exists, and finds out at the event whether it does. Cannot easily relocate because home, work, and family are sunk in place. Has almost no voice in what is drilled or where the money goes.
narrative_ontology:constraint_stakeholder(preparedness_commitment__hybrid_reading, at_risk_residents, payer,
    powerless, immediate, trapped, local).

% Is legally responsible for local response, must meet the same exercise and reporting requirements as better-resourced peers, and receives grants whose continuation depends on documented compliance. Cannot decline the responsibility. Its staff time goes to paperwork that demonstrates readiness about as often as to training that produces it.
narrative_ontology:constraint_stakeholder(preparedness_commitment__hybrid_reading, unfunded_local_jurisdictions, payer,
    moderate, biographical, trapped, regional).

% Keeps the record of what happened: families, museum boards, anniversary organizers, local historians. Supplies the moral weight that sustains the program, receives recognition and small commemoration budgets, and performs unpaid memory work. Is consulted mainly at anniversaries and is not positioned to audit whether memorial spending has substituted for capability.
narrative_ontology:constraint_stakeholder(preparedness_commitment__hybrid_reading, survivor_and_memorial_communities, beneficiary,
    organized, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(preparedness_commitment__hybrid_reading, survivor_and_memorial_communities, payer).

% Reviews readiness claims from outside the operating chain, publishes findings on the gap between documented capability and demonstrated performance, and holds no operational authority. Its work is cited by the other seats and acted on selectively.
narrative_ontology:constraint_stakeholder(preparedness_commitment__hybrid_reading, oversight_and_audit_bodies, observer,
    institutional, generational, analytical, national).

% People without vehicles, people with disabilities, people in care institutions, and people who work during evacuations. Their needs appear in planning annexes rather than in drill scenarios built around the evacuable homeowner. They would say the plan assumes a resident who does not exist in their case; they are not seated in the process that designs the exercises.
narrative_ontology:constraint_stakeholder(preparedness_commitment__hybrid_reading, evacuation_incapable_residents, excluded,
    powerless, immediate, trapped, local).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(preparedness_commitment__hybrid_reading, emergency_management_agencies).
narrative_ontology:fixing_cost_class(preparedness_commitment__hybrid_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Standardizes warning, evacuation, resource staging, incident command, and mutual aid so that thousands of independent jurisdictions and organizations can act coherently under uncertainty; the memorial layer propagates the reason to maintain that capability across generations so it is not dismantled between disasters.
% TRANSFER_FUNCTION: Moves appropriated money, statutory authority, and public attention toward agencies and vendors; moves uncompensated labor (drill time, recall, volunteer hours) and residual risk onto responders, local jurisdictions, and residents in exposed places.
% ABSENT_VOICES: Residents who cannot evacuate themselves (no vehicle, disability, institutionalization), renters without insurance, and future victims of hazards not yet imagined. They would argue that planning assumptions and memorial narratives are built around the evacuable homeowner. They appear in planning annexes but not as seats with standing; the excluded stakeholder records one such group.
% DISAPPEARANCE_RATIONALE: Warning systems, mutual-aid compacts, incident command, stockpiles, and trained staff would all have to be reinvented; within a season, response to a moderate hazard would revert to ad hoc local effort. The memorial layer's disappearance would matter more slowly: commitment would decay over a generation rather than overnight. That asymmetry is itself evidence for the layered reading: the two layers have different time constants.
% FOUNDING_PROBLEM: Twentieth-century urban disasters exposed that response was ad hoc, locally fragmented, and dependent on whoever happened to be on duty: no shared command, no stockpile, no cross-jurisdiction obligation, and no durable political reason to keep paying for readiness between events.
% FOUNDING_PROBLEM_CORROBORATION: Emergency management agencies attest the problem is still live, citing recurring failures. Independent after-action commissions, the professional audit community, academic disaster researchers, and survivor organizations attest that the command-and-coordination problem has been substantially solved in form while the competence-maintenance problem has not. No one attests from the seat of future victims; their interests are represented only indirectly.
narrative_ontology:disappearance_verdict(preparedness_commitment__hybrid_reading, world_rearranges).
narrative_ontology:founding_problem_status(preparedness_commitment__hybrid_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(preparedness_commitment__hybrid_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(preparedness_commitment__hybrid_reading, 'none', 1).
narrative_ontology:epsilon_provenance(preparedness_commitment__hybrid_reading, 0.52, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(preparedness_commitment__hybrid_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(preparedness_commitment__hybrid_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(preparedness_commitment__hybrid_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored as moderate and rising (0.30 to 0.52): the arrangement delivers a real public good, but its costs are unevenly placed. Appropriations and grant conditions transfer labor and responsibility to responders and local jurisdictions, and residual risk stays with residents in exposed places while the political credit for visible readiness accrues to agencies and vendors. Suppression is authored lower (0.10 to 0.35) because compliance is mostly administrative rather than coercive, though evacuation orders and grant conditions are genuine coercion at the point of application. Theater ratio rises (0.15 to 0.38) as commemorative and compliance-documentation activity grows faster than exercised capability; in this reading some of that activity is the commitment mechanism itself, and the metric tracks the share that substitutes for competence rather than the share that sustains it. Accessibility collapse (0.30) and resistance (0.40) record that alternatives (mutual aid, insurance, decentralized response) remain available and that the arrangement is actively contested. Claim and metrics are authored independently: the claim is that a genuine coordination function and asymmetric extraction coexist and require enforcement, and the metrics are what I believe to be descriptively true, not a profile tuned to certify the claim. All three tracked metrics share one time grid (0, 10, 20, 30, 40, 50, 60) so that no story-level scalar is substituted at an unauthored time point.
 *
 * PERSPECTIVAL GAP:
 *   From the agency seat the arrangement is a statutory duty discharged under scrutiny, and memorial activity is the legitimate way the public is kept interested in a capability it will rarely need. From the contractor seat it is a market with ordinary revenue expectations. From the responder seat it is a professional obligation with real meaning and unpaid overhead. From the resident seat it is a promise made in the second person by institutions that will not be the ones trapped on the road when it fails. The same exercise is simultaneously a compliance event, a revenue event, a shift of unpaid labor, and an assurance that may exceed actual capability. The hybrid reading predicts all four descriptions are partially correct at once; the husk reading predicts the assurance is empty; the competence reading predicts only the operational residue matters. The engine computes per-seat classification from the authored role, power, and exit data rather than from these prose descriptions.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries sit near the subsidized end: agencies collect budget authority and mandate power with no exit from the role, and contractors collect revenue with mobile exit. Victims sit near the targeted end: residents are powerless and trapped by sunk home and work while bearing residual risk; local jurisdictions are trapped by statutory responsibility they cannot decline; responders are constrained by pension and professional identity. The memorial communities sit mid-range because they both receive recognition and perform unpaid memory labor. The excluded seat (people who cannot evacuate themselves) has no beneficiary component and would sit at the target end if admitted. No directionality overrides are authored: the beneficiary/victim declarations plus exit options already distinguish the seats, and the difference between the two moderate-power seats (responders versus local jurisdictions) comes from their different exit structures rather than from a hand-set value.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether this remains a tangled rope or has become a piton. The piton signature is an atrophied function maintained by inertia, with no concentrated beneficiary and no party hurt enough to fix it. The evidence points away from piton on the beneficiary side: there is a concentrated flow into agency budgets and procurement, and political actors actively maintain the memorial layer because it produces visible credit. It points toward tangled rope on the coordination side: the competence layer still produces measurable operational capacity, so the function is not atrophied. What the hybrid reading adds is that the memorial layer's function is real but has a different time constant from competence, so drift between them is invisible within any single budget cycle. If the husk reading were correct, the same arrangement would be better classified as a snare (extraction under a memorial cover story) or a piton (inertia without benefit) depending on whether the flow is captured or diffuse. The omegas on layer separability and memorial-versus-substitution are the discriminators; the authored gain_flow names the agency because the durable receipt is budget authority, with procurement revenue derived from it.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_disagreement_locus,
    'Where exactly do the three readings of this kernel disagree: whether the memorial layer has any function, or whether its function is distinct from competence?',
    'Separately measure memorial-layer effects on budget persistence, attention, and cross-generational staffing, and competence-layer effects on response outcomes; the competence reading predicts all effect resides in competence and the husk reading predicts none resides in memorial function, while this reading predicts two separable effects.',
    'If the layers are not separable, this reading collapses toward a sibling and the claimed tension cost is a doctrinal artifact rather than a maintenance cost.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_disagreement_locus, conceptual, 'The locus of the disagreement between the hybrid reading and its siblings.').

omega_variable(
    memorial_layer_function_versus_substitution,
    'Does the memorial layer stabilize commitment that would otherwise decay, or does it substitute for competence while feeling like retention?',
    'Compare jurisdictions with high memorial investment against matched jurisdictions with low memorial investment, and examine post-incident audits where memorial activity stayed high while operational performance fell.',
    'Substitution would support the husk reading and shift the arrangement toward extraction under a memorial cover story; stabilization would support this reading and the claimed hybrid structure.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(memorial_layer_function_versus_substitution, empirical, 'Whether memorial elements stabilize or substitute for competence.').

omega_variable(
    memorial_salience_in_appropriations,
    'How much of the readiness budget is allocated by anniversary salience and political attention rather than by measured risk?',
    'Regress appropriations and grant allocations on risk-weighted exposure against a salience index built from anniversary years, recent media events, and memorial activity.',
    'High salience-weighting means extraction concentrates in the attention cycle and residents of low-salience exposed places bear uncompensated risk; low weighting means the memorial layer is mostly expressive and the budget is risk-driven.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(memorial_salience_in_appropriations, empirical, 'Whether money follows memory or risk.').

omega_variable(
    responder_labor_incidence,
    'Is the drill, recall, and reporting burden on responders and local staff compensated or absorbed?',
    'Time-use and payroll data across jurisdictions compared against grant funding for the same activities.',
    'If absorbed, the extraction is a labor transfer from responders and local governments to the institution, strengthening the case that the arrangement is not a pure coordination mechanism.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(responder_labor_incidence, empirical, 'Who pays the labor cost of preparedness maintenance.').

omega_variable(
    layer_boundary_under_single_activity,
    'When one activity serves both commemoration and exercise, how should its output be attributed between layers?',
    'Vary memorial framing while holding operational content constant and measure response outcomes; then vary operational content while holding memorial framing constant.',
    'If outcomes do not depend on memorial framing, the memorial layer is separate from competence and the tension is only budget competition; if they do, the layers are causally entangled and the maintenance cost is intrinsic to the arrangement.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(layer_boundary_under_single_activity, conceptual, 'Attribution of dual-purpose activities between the layers.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(preparedness_commitment__hybrid_reading, 0, 60).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(prep_tr_t0, preparedness_commitment__hybrid_reading, theater_ratio, 0, 0.15).
narrative_ontology:measurement(prep_tr_t10, preparedness_commitment__hybrid_reading, theater_ratio, 10, 0.18).
narrative_ontology:measurement(prep_tr_t20, preparedness_commitment__hybrid_reading, theater_ratio, 20, 0.22).
narrative_ontology:measurement(prep_tr_t30, preparedness_commitment__hybrid_reading, theater_ratio, 30, 0.27).
narrative_ontology:measurement(prep_tr_t40, preparedness_commitment__hybrid_reading, theater_ratio, 40, 0.32).
narrative_ontology:measurement(prep_tr_t50, preparedness_commitment__hybrid_reading, theater_ratio, 50, 0.35).
narrative_ontology:measurement(prep_tr_t60, preparedness_commitment__hybrid_reading, theater_ratio, 60, 0.38).

% Extraction over time
narrative_ontology:measurement(prep_be_t0, preparedness_commitment__hybrid_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(prep_be_t10, preparedness_commitment__hybrid_reading, base_extractiveness, 10, 0.34).
narrative_ontology:measurement(prep_be_t20, preparedness_commitment__hybrid_reading, base_extractiveness, 20, 0.38).
narrative_ontology:measurement(prep_be_t30, preparedness_commitment__hybrid_reading, base_extractiveness, 30, 0.43).
narrative_ontology:measurement(prep_be_t40, preparedness_commitment__hybrid_reading, base_extractiveness, 40, 0.47).
narrative_ontology:measurement(prep_be_t50, preparedness_commitment__hybrid_reading, base_extractiveness, 50, 0.5).
narrative_ontology:measurement(prep_be_t60, preparedness_commitment__hybrid_reading, base_extractiveness, 60, 0.52).

% Suppression requirement over time
narrative_ontology:measurement(prep_su_t0, preparedness_commitment__hybrid_reading, suppression_requirement, 0, 0.1).
narrative_ontology:measurement(prep_su_t10, preparedness_commitment__hybrid_reading, suppression_requirement, 10, 0.14).
narrative_ontology:measurement(prep_su_t20, preparedness_commitment__hybrid_reading, suppression_requirement, 20, 0.19).
narrative_ontology:measurement(prep_su_t30, preparedness_commitment__hybrid_reading, suppression_requirement, 30, 0.25).
narrative_ontology:measurement(prep_su_t40, preparedness_commitment__hybrid_reading, suppression_requirement, 40, 0.3).
narrative_ontology:measurement(prep_su_t50, preparedness_commitment__hybrid_reading, suppression_requirement, 50, 0.33).
narrative_ontology:measurement(prep_su_t60, preparedness_commitment__hybrid_reading, suppression_requirement, 60, 0.35).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(preparedness_commitment__hybrid_reading, resource_allocation).
narrative_ontology:affects_constraint(preparedness_commitment__hybrid_reading, preparedness_commitment__husk_reading).
narrative_ontology:affects_constraint(preparedness_commitment__hybrid_reading, preparedness_commitment__competence_reading).

% DUAL FORMULATION NOTE:
% Constraint family: the preparedness_commitment kernel is decomposed into three readings that share one standing arrangement but differ structurally. The husk reading measures the arrangement when memorial routines persist without operational retention (high theater, low competence). The competence reading measures live exercised knowledge (low theater, high competence). This hybrid reading measures the layered system in which both functions operate on different time constants. The family links are declared in both directions so contamination analysis can propagate between readings; the epsilon values differ because each reading's beneficiary/victim structure and theater assessment differ, not because the arrangement differs.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

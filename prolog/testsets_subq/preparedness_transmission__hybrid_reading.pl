% ============================================================================
% CONSTRAINT STORY: preparedness_transmission__hybrid_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_preparedness_transmission__hybrid_reading, []).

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
 *   constraint_id: preparedness_transmission__hybrid_reading
 *   human_readable: Stratified Preparedness Transmission: Engineering Competence Retained, Civilian Coordination Knowledge Decayed
 *   domain: institutional/civil_defense/disaster_risk_management
 *
 * SUMMARY:
 *   Civil-defense preparedness is transmitted through two very different
 *   channels, and the difference between them matters more than the aggregate
 *   level of 'preparedness'. The physical channel runs through engineering:
 *   design codes, sealed drawings, licensed inspectors, periodic condition
 *   assessments, and structures whose failures are visible and attributable.
 *   The coordination channel runs through people: emergency managers,
 *   responders, volunteers, and residents who must act together under stress
 *   using knowledge that is largely tacit, largely local, and largely
 *   exercised in scripted settings. Over the measured interval the physical
 *   channel held while the coordination channel thinned, and the
 *   documentation produced by both grew. The arrangement keeps this
 *   stratification in place: it delivers real protection through the first
 *   channel and the appearance of protection through the second, and the same
 *   institutions audit both with the same paperwork. The interval indexes a
 *   thirty-year institutional window (t=0 the early post-drawdown baseline,
 *   t=30 the contemporary state); every temporal series is authored on one
 *   shared six-point grid.
 *
 * KEY AGENTS:
 *   - - infrastructure_engineering_agencies: Primary agenda setter on the physical channel (institutional/constrained) â maintains standards and inspections whose knowledge transmits verifiably.
 *   - - emergency_management_doctrine_bodies: Primary agenda setter on the coordination channel (institutional/constrained) â defines preparedness through documentation requirements.
 *   - - local_emergency_managers: Dual-positioned seat (organized/constrained) â administer the exercise regime locally while bearing its liability and its staff turnover.
 *   - - civilian_population_in_hazard_zones: Primary target (powerless/constrained) â receive both the real physical protection and the thin coordination chain.
 *   - - frontline_responders: Target at the point of contact (organized/constrained) â meet the coordination gap in person.
 *   - - engineering_professional_bodies: Structural beneficiary (organized/mobile) â hold credentialing authority grounded in the layer that works.
 *   - - political_budget_authorizers: Structural beneficiary (powerful/arbitrage) â collect credit for visible capital and inspection work without carrying operational risk.
 *   - - exercise_and_certification_contractors: Structural beneficiary (organized/mobile) â revenue tied to documentation format rather than to learning outcomes.
 *   - - hazard_researchers_and_after_action_analysts: Analytical observer (analytical/analytical) â the external vantage where claimed and observed coordination can be compared.
 *   - - community_volunteer_responders: Excluded seat (moderate/constrained) â hold local coordination knowledge that the certification system does not record.
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(preparedness_transmission__hybrid_reading, 0.55).
domain_priors:suppression_score(preparedness_transmission__hybrid_reading, 0.45).
domain_priors:theater_ratio(preparedness_transmission__hybrid_reading, 0.62).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(preparedness_transmission__hybrid_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(preparedness_transmission__hybrid_reading, suppression_requirement, 0.45).
narrative_ontology:constraint_metric(preparedness_transmission__hybrid_reading, theater_ratio, 0.62).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(preparedness_transmission__hybrid_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(preparedness_transmission__hybrid_reading, resistance, 0.35).

% --- Constraint claim ---
narrative_ontology:constraint_claim(preparedness_transmission__hybrid_reading, tangled_rope).
narrative_ontology:human_readable(preparedness_transmission__hybrid_reading, "Stratified Preparedness Transmission: Engineering Competence Retained, Civilian Coordination Knowledge Decayed").
narrative_ontology:topic_domain(preparedness_transmission__hybrid_reading, "institutional/civil_defense/disaster_risk_management").

domain_priors:requires_active_enforcement(preparedness_transmission__hybrid_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(preparedness_transmission__hybrid_reading, 'a6bbdfce-c5d1-4e80-afc9-e987997c057b').
narrative_ontology:cs_kernel_codification('a6bbdfce-c5d1-4e80-afc9-e987997c057b', formalized).
narrative_ontology:cs_authority_grounding('a6bbdfce-c5d1-4e80-afc9-e987997c057b', expertise).
narrative_ontology:cs_interpretation_layer_present('a6bbdfce-c5d1-4e80-afc9-e987997c057b').
narrative_ontology:cs_reading_relation('a6bbdfce-c5d1-4e80-afc9-e987997c057b', preparedness_transmission__husk_reading, influences).
narrative_ontology:cs_reading_relation('a6bbdfce-c5d1-4e80-afc9-e987997c057b', preparedness_transmission__competence_reading, coexists_with).
narrative_ontology:cs_axiom('a6bbdfce-c5d1-4e80-afc9-e987997c057b', foundational, preparedness_competence_is_stratified).
narrative_ontology:cs_axiom_status(preparedness_competence_is_stratified, holdable).
narrative_ontology:cs_axiom_grounding('a6bbdfce-c5d1-4e80-afc9-e987997c057b', preparedness_competence_is_stratified, empirically_contingent).
narrative_ontology:cs_axiom('a6bbdfce-c5d1-4e80-afc9-e987997c057b', secondary, inspection_evidence_does_not_transfer_to_coordination).
narrative_ontology:cs_axiom_status(inspection_evidence_does_not_transfer_to_coordination, holdable).
narrative_ontology:cs_axiom_grounding('a6bbdfce-c5d1-4e80-afc9-e987997c057b', inspection_evidence_does_not_transfer_to_coordination, empirically_contingent).
narrative_ontology:cs_reference_frame('a6bbdfce-c5d1-4e80-afc9-e987997c057b', two_channel_preparedness_transmission).
narrative_ontology:cs_drift_state('a6bbdfce-c5d1-4e80-afc9-e987997c057b', post_infrastructure_hardening, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('a6bbdfce-c5d1-4e80-afc9-e987997c057b', '').
narrative_ontology:cs_kernel_id(preparedness_transmission__hybrid_reading, preparedness_transmission).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(preparedness_transmission__hybrid_reading, engineering_professional_bodies).
narrative_ontology:constraint_beneficiary(preparedness_transmission__hybrid_reading, political_budget_authorizers).
narrative_ontology:constraint_beneficiary(preparedness_transmission__hybrid_reading, exercise_and_certification_contractors).
narrative_ontology:constraint_victim(preparedness_transmission__hybrid_reading, civilian_population_in_hazard_zones).
narrative_ontology:constraint_victim(preparedness_transmission__hybrid_reading, local_emergency_managers).
narrative_ontology:constraint_victim(preparedness_transmission__hybrid_reading, frontline_responders).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Own and inspect dams, levees, bridges, utilities, and building-code compliance. Their knowledge travels through licensure, sealed drawings, design standards, and periodic condition assessments, and it leaves records that outside parties can audit. When a storm arrives, their structures mostly do what they were designed to do, and their failures show up as physical failures that can be attributed to a component, a load, or an inspection.
narrative_ontology:constraint_stakeholder(preparedness_transmission__hybrid_reading, infrastructure_engineering_agencies, agenda_setter,
    institutional, generational, constrained, national).

% Write the doctrine, exercise requirements, grant conditions, and accreditation cycles that local agencies must satisfy. They define what counts as prepared through documentation rather than through observed coordination. Their authority is real, but their knowledge of any particular community's actual coordination practice arrives second-hand, as paperwork produced by people they never meet.
narrative_ontology:constraint_stakeholder(preparedness_transmission__hybrid_reading, emergency_management_doctrine_bodies, agenda_setter,
    institutional, generational, constrained, national).

% Run the drills, write the after-action reports, staff the operations center when something happens, and rotate through posts faster than the relationships they depend on. Their budgets are tied to documented exercises rather than to sustained staffing, so the documentation survives the people. They carry professional and legal liability for coordination failures they did not design and cannot fix alone, and leaving means abandoning a career built on the same credential system.
narrative_ontology:constraint_stakeholder(preparedness_transmission__hybrid_reading, local_emergency_managers, payer,
    organized, biographical, constrained, regional).
narrative_ontology:stakeholder_secondary_role(preparedness_transmission__hybrid_reading, local_emergency_managers, agenda_setter).

% Live where the hazard is and receive warnings, evacuation orders, and shelter instructions. They are the ones who find out whether the coordination works, and they find out during the event. They have almost no visibility into the exercises staged on their behalf, and for many of them leaving is expensive, delayed, or impossible. The physical protection they get is real; the human chain that is supposed to reach them is the part that thins.
narrative_ontology:constraint_stakeholder(preparedness_transmission__hybrid_reading, civilian_population_in_hazard_zones, payer,
    powerless, immediate, constrained, local).

% Fire, EMS, and police crews who arrive first and meet the coordination gap directly: incompatible radios, unfamiliar mutual-aid partners, missing local knowledge, and a command structure that exists on paper. Their own craft competence is high and continuously exercised. The system they step into is not necessarily assembled by the time they arrive, and they absorb the consequences of that.
narrative_ontology:constraint_stakeholder(preparedness_transmission__hybrid_reading, frontline_responders, payer,
    organized, immediate, constrained, regional).

% Licensure boards, standards committees, and professional societies that define and certify engineering competence. They hold credentialing authority and the fees that come with it. Their methods demonstrably work, which makes their authority difficult to challenge and lets their evidentiary style serve as the model for preparedness generally.
narrative_ontology:constraint_stakeholder(preparedness_transmission__hybrid_reading, engineering_professional_bodies, beneficiary,
    organized, generational, mobile, national).

% Legislatures and executives who appropriate money. Visible capital projects, inspection regimes, and exercise reports produce ribbon-cuttings and audit trails, while maintaining human coordination capacity produces nothing photographable and nothing that fits a press release. They collect credit for the first and are rarely held to account for the second, and they can move credit between jurisdictions and between budget lines without bearing any of the operational risk.
narrative_ontology:constraint_stakeholder(preparedness_transmission__hybrid_reading, political_budget_authorizers, beneficiary,
    powerful, biographical, arbitrage, national).

% Design and run exercises, write plans, and issue certifications. Their revenue depends on the exercise regime's format requirements, so they are paid to produce documentation that satisfies the format. They sit close to the doctrine bodies that write those requirements, and their work is measured by whether the file is complete, not by whether anything was learned.
narrative_ontology:constraint_stakeholder(preparedness_transmission__hybrid_reading, exercise_and_certification_contractors, beneficiary,
    organized, biographical, mobile, national).

% Study after-action reports, disaster case data, and exercise records. They can compare what was claimed before an event with what was actually coordinated during it, which is where the gap between documented and operational capacity becomes visible. They neither collect from the arrangement nor pay its costs, but their findings are the main place the stratification can be seen from outside.
narrative_ontology:constraint_stakeholder(preparedness_transmission__hybrid_reading, hazard_researchers_and_after_action_analysts, observer,
    analytical, generational, analytical, national).

% Neighborhood groups, volunteers, faith-based responders, and community emergency teams who know the streets, the vulnerable residents, and the informal shelters. They have no standing in exercise design or accreditation, their knowledge is not recorded in the system that certifies preparedness, and they are usually folded in only after an event has started, when the coordination gap is already open.
narrative_ontology:constraint_stakeholder(preparedness_transmission__hybrid_reading, community_volunteer_responders, excluded,
    moderate, immediate, constrained, local).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Transmits, across generations and across agencies, the knowledge and practice required to protect people and structures from hazards: design standards and inspections for the physical layer, and warning, evacuation, incident command, mutual aid, and public instruction for the human layer.
% TRANSFER_FUNCTION: Moves public money, authority, and liability. Resources flow toward the layers that can be measured and documented, while the cost of coordination failure is transferred forward to the people in hazard zones and to the responders and local managers who meet it first.
% ABSENT_VOICES: Residents of hazard zones appear in the process as planning inputs rather than participants, and they would argue for coordination capacity they can actually rely on rather than exercise documentation. Also absent: the institutional memory of local emergency managers, which turns over faster than the grant cycle, and community volunteer responders, whose local knowledge is never entered into the record that certifies preparedness.
% DISAPPEARANCE_RATIONALE: If the arrangement vanished overnight, building codes, dam inspections, credentialing, and warning systems would not maintain themselves; local preparedness staff would be reassigned; exercise and certification work would end; and the doctrine that defines what counts as prepared would lose its authority. The physical layer would degrade slowly through loss of inspection and standards, and the coordination layer would lose even the ritual form that currently keeps a skeleton of shared procedure in place.
% FOUNDING_PROBLEM: Industrial societies needed a way to keep hazard protection coherent across many agencies, many jurisdictions, and many generations: standards for structures, systems for warning, and a public that knows what to do when the systems speak.
% FOUNDING_PROBLEM_CORROBORATION: Engineering bodies and inspectors attest that the physical problem is still live and that their layer performs to standard. Emergency management scholars, after-action reports, and people in hazard zones attest that the coordination problem has shifted rather than been solved, and that documented preparedness has outrun operational preparedness. No party outside the exercise-and-documentation apparatus attests independently that the coordination layer is adequate.
narrative_ontology:disappearance_verdict(preparedness_transmission__hybrid_reading, world_rearranges).
narrative_ontology:founding_problem_status(preparedness_transmission__hybrid_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(preparedness_transmission__hybrid_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(preparedness_transmission__hybrid_reading, 'none', 1).
narrative_ontology:epsilon_provenance(preparedness_transmission__hybrid_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(preparedness_transmission__hybrid_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(preparedness_transmission__hybrid_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(preparedness_transmission__hybrid_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.55: substantial public resources and risk are transferred, but genuine protection is also delivered, so the constraint is neither benign nor purely extractive. Theater is 0.62 because a majority of the sustained activity in the coordination layer is documentary rather than exercised â plans written to a format, exercises designed to satisfy grant conditions, certifications renewed without unscripted stress. Suppression is 0.45: compliance is held by grant conditions, liability exposure, accreditation requirements, and credentialing gatekeeping rather than by direct coercion. Accessibility collapse is 0.45 because alternatives persist (mutual aid, community networks, private preparedness, professional craft within responding agencies), and resistance is 0.35 because local managers and analysts do push back, though weakly relative to the apparatus they face. The measurement series show extraction rising modestly (0.38 to 0.55) while theater rises faster (0.35 to 0.62) and the suppression requirement needed to hold the arrangement in place climbs steadily (0.30 to 0.45): the arrangement has to invest more in compliance machinery as the coordination knowledge it presumes thins. The claim (tangled_rope) and the metrics are authored independently; the engine computes what they imply.
 *
 * PERSPECTIVAL GAP:
 *   From the agenda-setter seats the arrangement looks like a functioning system of professional standards: inspections are completed, codes are met, exercises are held, and accreditation is maintained. From the payer seats the same structure looks like an unverified promise: the drill was staged, the report was written by someone who has since left, and the radio still does not talk to the neighboring jurisdiction. The gap is largest between the doctrine bodies and the local managers, who are formally partners in the same enterprise but occupy opposite sides of the documentation boundary. The engine computes this divergence from the declared structural data; nothing here adjudicates which seat is right.
 *
 * DIRECTIONALITY LOGIC:
 *   Declared beneficiaries are the seats that collect from the arrangement without carrying its operational risk: engineering_professional_bodies (credentialing authority and fees grounded in the layer that performs), political_budget_authorizers (visible deliverables and credit without operational exposure), and exercise_and_certification_contractors (revenue tied to documentation format). Declared victims are the seats that bear the costs: civilian_population_in_hazard_zones (receive the coordination chain under stress with no visibility into its testing), local_emergency_managers (liability and turnover without resources to match), and frontline_responders (meet the gap at the point of contact). The agenda-setter seats sit between: infrastructure agencies are beneficiaries of legitimacy but constrained non-exiters who genuinely deliver, and doctrine bodies hold authority while being structurally insulated from the consequences of what they require.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem was coherent hazard protection across agencies and generations. In the physical layer it is still live and the mandate matches the function. In the coordination layer the mandate persists while the function it was meant to secure has thinned: exercises continue because grant conditions require them, not because they produce coordinated capacity. That partial mandatrophy is exactly what distinguishes this reading from a blanket hollowing claim and from a live-exercise claim. The R5 mismatch check is informative here: founding_problem_status is contested while disappearance_verdict is world_rearranges, so the arrangement would be missed if it vanished even though part of it is already running on inertia. Classifying this as tangled_rope rather than rope keeps the real coordination function in view without letting it launder the extraction; classifying it as something other than a pure extraction trap keeps the engineering layer's genuine work from being dismissed as cover.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_contest,
    'This constraint is the hybrid reading of the preparedness_transmission kernel: is the transmission failure stratified (physical layer intact, coordination layer decayed), or is it uniform across layers?',
    'Compare physical-system performance and coordination-layer performance under the same unstaged stressor, using post-incident data rather than exercise records, and read the result against the husk and competence readings of the same kernel.',
    'If coordination failure is general and the physical layer is also ritual, the husk reading gains support and this reading''s stratified claim weakens. If drills demonstrably transmit coordination capacity across staff turnover, the competence reading gains support.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_contest, conceptual, 'Where the hybrid reading sits relative to the uniform-hollowing and live-exercise readings of the same kernel.').

omega_variable(
    layer_boundary_placement,
    'Is the physical/coordination boundary real, or does ''infrastructure performs as designed'' itself depend on human coordination (operators, maintenance crews, control rooms, mutual aid) that is decaying?',
    'Trace a specific infrastructure success back from structure to operator: was the dam''s performance a property of concrete and design margin, or of the crew that operated the spillway? Reconstruct incidents in which both layers were stressed at once.',
    'If physical-layer success is itself coordination-dependent, the stratification collapses: the decay is deeper than this reading claims and the boundary is an artifact of where measurement stops.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(layer_boundary_placement, conceptual, 'Whether the layer boundary is a structural fact or a measurement artifact.').

omega_variable(
    drill_knowledge_residue,
    'Do drills and exercises transmit coordination knowledge that survives staff turnover, or do they transmit only documentation?',
    'Compare jurisdictions matched on resources but differing in exercise style (tabletop documentation versus full-scale unannounced) on unscripted performance, and measure knowledge retention across turnover events.',
    'If drills transmit nothing durable, this reading collapses toward the husk reading for the coordination layer; if they transmit substantially, it collapses toward the competence reading.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(drill_knowledge_residue, empirical, 'Whether exercise activity leaves durable coordination capacity behind.').

omega_variable(
    competence_measurement_circularity,
    'Is ''high infrastructure competence'' measured by performance, or by the inspection regime that the same institutions administer?',
    'Independent failure-rate analysis of structures under load compared against inspection findings; compare inspection-claimed condition with observed performance.',
    'If competence is inferred from self-administered inspection, the physical layer''s apparent health is partly an artifact of the same evidence regime that fails in the coordination layer, and the stratification is shallower than it appears.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(competence_measurement_circularity, empirical, 'Whether the physical layer''s competence is independently established or self-attested.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(preparedness_transmission__hybrid_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(prep_tr_t0, preparedness_transmission__hybrid_reading, theater_ratio, 0, 0.35).
narrative_ontology:measurement(prep_tr_t6, preparedness_transmission__hybrid_reading, theater_ratio, 6, 0.42).
narrative_ontology:measurement(prep_tr_t12, preparedness_transmission__hybrid_reading, theater_ratio, 12, 0.48).
narrative_ontology:measurement(prep_tr_t18, preparedness_transmission__hybrid_reading, theater_ratio, 18, 0.54).
narrative_ontology:measurement(prep_tr_t24, preparedness_transmission__hybrid_reading, theater_ratio, 24, 0.58).
narrative_ontology:measurement(prep_tr_t30, preparedness_transmission__hybrid_reading, theater_ratio, 30, 0.62).

% Extraction over time
narrative_ontology:measurement(prep_be_t0, preparedness_transmission__hybrid_reading, base_extractiveness, 0, 0.38).
narrative_ontology:measurement(prep_be_t6, preparedness_transmission__hybrid_reading, base_extractiveness, 6, 0.43).
narrative_ontology:measurement(prep_be_t12, preparedness_transmission__hybrid_reading, base_extractiveness, 12, 0.47).
narrative_ontology:measurement(prep_be_t18, preparedness_transmission__hybrid_reading, base_extractiveness, 18, 0.51).
narrative_ontology:measurement(prep_be_t24, preparedness_transmission__hybrid_reading, base_extractiveness, 24, 0.53).
narrative_ontology:measurement(prep_be_t30, preparedness_transmission__hybrid_reading, base_extractiveness, 30, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(prep_su_t0, preparedness_transmission__hybrid_reading, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(prep_su_t6, preparedness_transmission__hybrid_reading, suppression_requirement, 6, 0.34).
narrative_ontology:measurement(prep_su_t12, preparedness_transmission__hybrid_reading, suppression_requirement, 12, 0.38).
narrative_ontology:measurement(prep_su_t18, preparedness_transmission__hybrid_reading, suppression_requirement, 18, 0.41).
narrative_ontology:measurement(prep_su_t24, preparedness_transmission__hybrid_reading, suppression_requirement, 24, 0.43).
narrative_ontology:measurement(prep_su_t30, preparedness_transmission__hybrid_reading, suppression_requirement, 30, 0.45).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(preparedness_transmission__hybrid_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(preparedness_transmission__hybrid_reading, preparedness_transmission__husk_reading).
narrative_ontology:affects_constraint(preparedness_transmission__hybrid_reading, preparedness_transmission__competence_reading).

% DUAL FORMULATION NOTE:
% The preparedeness_transmission kernel decomposes into three readings that share one kernel and differ in their structural claims: competence_reading (live exercised knowledge), husk_reading (memorial ritual with hollowed operational knowledge), and this hybrid_reading (stratified transmission across a physical/coordination layer boundary). They are separate constraints rather than one constraint with a measurement parameter because their epsilon referents differ in structure: this reading's extraction is concentrated in the coordination layer's documentary substitution, the husk reading's would be general, and the competence reading's would be near the coordination end. All three are linked so that contamination or evidence affecting one propagates to the others.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

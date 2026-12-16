% ============================================================================
% CONSTRAINT STORY: preparedness_persistence__hybrid_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_preparedness_persistence__hybrid_reading, []).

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
 *   constraint_id: preparedness_persistence__hybrid_reading
 *   human_readable: Stratified Emergency Preparedness Regime (Engineering Inspection and Evacuation Drills)
 *   domain: institutional/safety/commitment_systems
 *
 * SUMMARY:
 *   The preparedness regime that governs buildings and institutions is a
 *   stack of mechanisms, not one. Engineering inspection evaluates structural
 *   capacity, egress, and suppression against physical criteria, can compel a
 *   retrofit, and closes buildings that fail. Evacuation drills rehearse
 *   occupant behavior on a schedule and are audited by their documentation.
 *   This story models the stratification directly: the inspection stratum
 *   still converts evidence into findings, while the drill stratum converts
 *   occupant time into records that stand in for evidence of readiness. The
 *   two are administered by overlapping institutions, funded by the same
 *   operators, and experienced by the same occupants, which is why the
 *   composite is treated as one arrangement: it delivers a real safety
 *   function and a compliance-labor transfer through the same structure.
 *   Extraction is localized to the drill and documentation subsystems, and
 *   that localization is what keeps the composite's theater ratio below the
 *   level at which the whole apparatus would be performance.
 *
 * KEY AGENTS:
 *   - emergency_management_agencies: mandate administrator (institutional/constrained) â sets drill and inspection standards, depends on the apparatus for budget and legitimacy
 *   - engineering_inspection_authority: competent stratum (organized/mobile) â converts physical evidence into findings and retrofit orders
 *   - facility_operators: primary beneficiary (organized/constrained) â receives liability standing, pays for compliance
 *   - compliance_consultancies: secondary beneficiary (moderate/mobile) â revenue from documentation and drill products
 *   - safety_officers: administrator and bearer (moderate/constrained) â runs drills, owns records, limited authority over physical conditions
 *   - building_occupants_and_staff: primary target (powerless/constrained) â supplies drill time, absorbs residual risk
 *   - residents_of_deferred_maintenance_housing: hardest-hit target (powerless/trapped) â drilled around deficiencies they cannot exit
 *   - frontline_responders: excluded seat (organized/mobile) â after-action knowledge weakly coupled to drill design
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(preparedness_persistence__hybrid_reading, 0.42).
domain_priors:suppression_score(preparedness_persistence__hybrid_reading, 0.35).
domain_priors:theater_ratio(preparedness_persistence__hybrid_reading, 0.46).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(preparedness_persistence__hybrid_reading, extractiveness, 0.42).
narrative_ontology:constraint_metric(preparedness_persistence__hybrid_reading, suppression_requirement, 0.35).
narrative_ontology:constraint_metric(preparedness_persistence__hybrid_reading, theater_ratio, 0.46).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(preparedness_persistence__hybrid_reading, accessibility_collapse, 0.38).
narrative_ontology:constraint_metric(preparedness_persistence__hybrid_reading, resistance, 0.32).

% --- Constraint claim ---
narrative_ontology:constraint_claim(preparedness_persistence__hybrid_reading, tangled_rope).
narrative_ontology:human_readable(preparedness_persistence__hybrid_reading, "Stratified Emergency Preparedness Regime (Engineering Inspection and Evacuation Drills)").
narrative_ontology:topic_domain(preparedness_persistence__hybrid_reading, "institutional/safety/commitment_systems").

domain_priors:requires_active_enforcement(preparedness_persistence__hybrid_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(preparedness_persistence__hybrid_reading, '957e244c-8367-4da1-a863-08b4dfa38713').
narrative_ontology:cs_kernel_codification('957e244c-8367-4da1-a863-08b4dfa38713', formalized).
narrative_ontology:cs_authority_grounding('957e244c-8367-4da1-a863-08b4dfa38713', expertise).
narrative_ontology:cs_interpretation_layer_present('957e244c-8367-4da1-a863-08b4dfa38713').
narrative_ontology:cs_reading_relation('957e244c-8367-4da1-a863-08b4dfa38713', preparedness_persistence__husk_reading, influences).
narrative_ontology:cs_reading_relation('957e244c-8367-4da1-a863-08b4dfa38713', preparedness_persistence__competence_reading, coexists_with).
narrative_ontology:cs_axiom('957e244c-8367-4da1-a863-08b4dfa38713', foundational, preparedness_components_degrade_independently).
narrative_ontology:cs_axiom_status(preparedness_components_degrade_independently, holdable).
narrative_ontology:cs_axiom_grounding('957e244c-8367-4da1-a863-08b4dfa38713', preparedness_components_degrade_independently, empirically_contingent).
narrative_ontology:cs_axiom('957e244c-8367-4da1-a863-08b4dfa38713', secondary, drill_records_do_not_evidence_readiness).
narrative_ontology:cs_axiom_status(drill_records_do_not_evidence_readiness, holdable).
narrative_ontology:cs_axiom_grounding('957e244c-8367-4da1-a863-08b4dfa38713', drill_records_do_not_evidence_readiness, empirically_contingent).
narrative_ontology:cs_reference_frame('957e244c-8367-4da1-a863-08b4dfa38713', integrated_preparedness_standard).
narrative_ontology:cs_drift_state('957e244c-8367-4da1-a863-08b4dfa38713', contemporary_post_disaster_review_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('957e244c-8367-4da1-a863-08b4dfa38713', '').
narrative_ontology:cs_kernel_id(preparedness_persistence__hybrid_reading, preparedness_persistence).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(preparedness_persistence__hybrid_reading, facility_operators).
narrative_ontology:constraint_beneficiary(preparedness_persistence__hybrid_reading, emergency_management_agencies).
narrative_ontology:constraint_beneficiary(preparedness_persistence__hybrid_reading, compliance_consultancies).
narrative_ontology:constraint_victim(preparedness_persistence__hybrid_reading, building_occupants_and_staff).
narrative_ontology:constraint_victim(preparedness_persistence__hybrid_reading, residents_of_deferred_maintenance_housing).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(preparedness_persistence__hybrid_reading, building_occupants_and_staff).
narrative_ontology:constraint_victim(preparedness_persistence__hybrid_reading, facility_operators).
narrative_ontology:constraint_victim(preparedness_persistence__hybrid_reading, safety_officers).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Write and administer the drill mandates, inspection schedules, and documentation standards that define compliance for schools, hospitals, workplaces, and public buildings. Their budget, mandate, and professional standing are tied to the regime's continued operation; what they receive from the field is completed drill records and inspection reports, and what they are audited on is whether those records exist.
narrative_ontology:constraint_stakeholder(preparedness_persistence__hybrid_reading, emergency_management_agencies, agenda_setter,
    institutional, generational, constrained, national).

% Licensed engineers and inspectors who evaluate structural load paths, fire resistance, egress capacity, and suppression systems against physical criteria. Their findings can close a building or compel a retrofit, and their professional liability runs to what they sign. Their work is the part of the regime where a documented finding corresponds to a condition that can be independently re-measured.
narrative_ontology:constraint_stakeholder(preparedness_persistence__hybrid_reading, engineering_inspection_authority, agenda_setter,
    organized, generational, mobile, national).

% Own or run the buildings and institutions subject to the regime. Completed drill logs and inspection certificates give them legal and insurance standing after an incident; they pay for the drills, the documentation staff, and whatever maintenance is or is not done. Compliance is a condition of operating, so the paperwork is not optional even where the physical improvements are deferred.
narrative_ontology:constraint_stakeholder(preparedness_persistence__hybrid_reading, facility_operators, beneficiary,
    organized, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(preparedness_persistence__hybrid_reading, facility_operators, payer).

% Sell drill design, documentation tooling, training packages, and audit preparation to operators. They are paid whether or not the resulting exercises change occupant behavior, and their products are judged by whether they satisfy the record requirements the agencies audit.
narrative_ontology:constraint_stakeholder(preparedness_persistence__hybrid_reading, compliance_consultancies, beneficiary,
    moderate, biographical, mobile, national).

% Run the drills, keep the logs, and coordinate the evacuation exercises inside a single building or campus. They are answerable when records are missing and have limited authority over the physical deficiencies the drills rehearse around; their standing depends on the exercises being completed on schedule and documented.
narrative_ontology:constraint_stakeholder(preparedness_persistence__hybrid_reading, safety_officers, agenda_setter,
    moderate, biographical, constrained, local).
narrative_ontology:stakeholder_secondary_role(preparedness_persistence__hybrid_reading, safety_officers, payer).

% Take time out of the workday to walk down stairs in scheduled exercises, and live with the building's actual exits, alarms, and smoke conditions. They receive the awareness the drills are meant to give, and they absorb the disruption, the reassurance they did not ask for, and the residual risk the drills do not remove. They can complain, but they do not set the exercise design.
narrative_ontology:constraint_stakeholder(preparedness_persistence__hybrid_reading, building_occupants_and_staff, payer,
    powerless, biographical, constrained, local).
narrative_ontology:stakeholder_secondary_role(preparedness_persistence__hybrid_reading, building_occupants_and_staff, beneficiary).

% Live in buildings whose alarms, exits, and suppression systems are the ones the drills rehearse around rather than the ones the standards assume. They are drilled on procedures they did not design, cannot easily relocate, and have the weakest channel to the operators and agencies that decide what gets fixed.
narrative_ontology:constraint_stakeholder(preparedness_persistence__hybrid_reading, residents_of_deferred_maintenance_housing, payer,
    powerless, biographical, trapped, local).

% Fire and rescue crews who enter the buildings after the alarm sounds. Their after-action knowledge about what actually failed is captured in incident reports but enters drill design weakly; they would argue that egress and structure dominate survival, but they are consulted after incidents rather than in the standard-setting that shapes the exercises.
narrative_ontology:constraint_stakeholder(preparedness_persistence__hybrid_reading, frontline_responders, excluded,
    organized, biographical, mobile, local).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(preparedness_persistence__hybrid_reading, facility_operators).
narrative_ontology:fixing_cost_class(preparedness_persistence__hybrid_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains one enforceable minimum standard of building safety across jurisdictions, verifies physical capacity through inspection, rehearses occupant egress behavior, and produces a record that lets failures be attributed and standards revised.
% TRANSFER_FUNCTION: Moves occupant and staff time, operator money, and risk information: occupant hours become drill logs, operator spending becomes inspection certificates and consultancy contracts, and engineering findings become retrofit orders or accepted conditions. The documented assurance accrues to operators and agencies; the residual physical risk stays with the people inside the buildings.
% ABSENT_VOICES: Residents of deferred-maintenance housing and their tenant organizations would say that the drills rehearse exits their buildings cannot deliver; they are subjects of the exercises rather than parties to their design. Frontline responders hold the after-action knowledge about what actually fails, but they are consulted after incidents rather than in the standard-setting that shapes the exercises.
% DISAPPEARANCE_RATIONALE: Overnight removal would take the inspection stratum's risk reduction with it: no one certifies load paths, egress capacity, or suppression systems, insurers and courts lose their reference standard, and retrofit obligations lapse, so the world would visibly rearrange. The drill stratum's removal would be felt mainly as the loss of documentation and of a periodic interruption; occupant behavior would adapt through alarm design, wayfinding, and staff training with no clearly measured loss. The asymmetry is the stratification: the composite is more than a husk but less than a working system.
% FOUNDING_PROBLEM: Urban fire, earthquake, and industrial disasters killed people in buildings with no enforceable structural standard and with occupants who had never practiced egress; the regime was built to create a common minimum standard, make physical capacity inspectable, and make evacuation behavior trainable.
% FOUNDING_PROBLEM_CORROBORATION: Emergency-management agencies and operators attest that the problem is live and that drills are the operative method. Outside the beneficiary set, disaster-sociology research reports weak measurable effects of scheduled drill frequency on casualty outcomes; engineering and fire-investigation findings (for example the Grenfell Tower inquiry and post-earthquake performance studies) locate the dominant casualty mechanisms in structure, egress capacity, and dependent populations rather than in practiced routes; and frontline responders' incident reports corroborate that what occupants needed was exits that worked. No source outside the beneficiary set attests that scheduled drills are the operative method.
narrative_ontology:disappearance_verdict(preparedness_persistence__hybrid_reading, world_rearranges).
narrative_ontology:founding_problem_status(preparedness_persistence__hybrid_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(preparedness_persistence__hybrid_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(preparedness_persistence__hybrid_reading, 'none', 1).
narrative_ontology:epsilon_provenance(preparedness_persistence__hybrid_reading, 0.42, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(preparedness_persistence__hybrid_reading_tests).
:- end_tests(preparedness_persistence__hybrid_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.42: the drill and documentation subsystems convert staff and occupant time into records, and operator funding flowing through consultancies is real, but the inspection subsystem does not extract in the same way because its findings correspond to conditions that can be independently re-measured. Suppression is 0.35: participation is legally mandated and leaving the building mid-drill is not realistically available, but the coercion is regulatory rather than violent and occupants can voice complaints. Theater ratio is 0.46: a large share of drill-stratum activity is documentation rather than behavioral rehearsal, while the inspection stratum keeps the composite below the dominance threshold. Accessibility collapse is 0.38: alternative preparedness practices (unannounced exercises, community response, staff training, alarm and wayfinding design) remain available and are used in some jurisdictions. Resistance is 0.32: staff and tenants push back on drill design and on deferred maintenance, but the resistance is diffuse and weakly organized. Claim and metrics are authored independently: the claimed type states what the stratification structure amounts to, while the metrics state how much of each component is present. The temporal series share one seven-point grid. The suppression series is a ratchet-and-decay sawtooth: enforcement capacity rises after each major incident review and erodes afterwards; base_properties were measured at the end of the interval, in an attrition phase. The moderate degradation risk in this reading is concentrated in the possibility that drill-stratum ritualization propagates into inspection.
 *
 * PERSPECTIVAL GAP:
 *   From the agency seat the regime is a working standard: records are complete, inspections find conditions, and the mandate is legitimate because it is technical. From the operator seat it is a cost of doing business that purchases legal standing. From the safety-officer seat it is a liability treadmill where exercises must be documented regardless of whether they can change anything. From the occupant and tenant seats it is a periodic interruption plus reassurance nobody asked for, with the tenant seat experiencing the same drills inside a building whose exits may not match the procedure. The engine computes this divergence from the declared power, exit, role, and beneficiary/victim data; the story does not adjudicate it.
 *
 * DIRECTIONALITY LOGIC:
 *   The beneficiary declarations (facility_operators, emergency_management_agencies, compliance_consultancies) derive toward the beneficiary end: they collect standing, mandate, or revenue from the arrangement's operation. The victim declarations (building_occupants_and_staff, residents_of_deferred_maintenance_housing) derive toward the target end: they supply the labor and hold the residual risk. Exit options separate the seats within each group. Tenants are trapped, so they sit nearest the full-target end; occupants are constrained but mobile across jobs and buildings, so they sit a little further from it. Consultancies are mobile and collect revenue, so they sit nearest the beneficiary end; agencies are constrained by their own mandate and budget, so they sit less far. Safety officers are dual-positioned (agenda_setter and payer) with constrained exit, which should land them near the symmetric point rather than at either extreme. No directionality overrides are declared: the beneficiary/victim declarations plus exit options already differentiate the seats, and an override keyed to a power atom applies to every agent at that level, which would blur distinctions the structural data already carries.
 *
 * MANDATROPHY ANALYSIS:
 *   The regime's mandate is partly live and partly outlived. The founding problem (buildings kill people because nobody enforces structural and egress minimums) is still live, and the inspection stratum still answers it. The drill stratum answers a narrower problem (occupants do not know the route) that the evidence places downstream of the dominant casualty mechanisms, so its continuation is sustained more by documentation requirements than by demonstrated function. The classification does not collapse this into pure extraction: the coordination function is real in one stratum and the extraction is real in the other. Calling the whole apparatus a husk would overstate the atrophy; calling it competent would understate the ritualization. The hybrid account keeps both errors visible. Fixing cost is prohibitive because whoever could fix it would have to fund retrogrades and accept liability exposure, while the benefit accrues diffusely to occupants.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where in the preparedness apparatus is the disagreement between readings of this kernel located?',
    'Component-level measurement: compare drill-stratum outcomes (evacuation timing in unannounced exercises, post-incident behavior) against inspection-stratum outcomes (defects found and corrected per inspection). If the drill stratum shows no measurable behavioral transfer while inspection keeps finding and fixing real conditions, the stratification claim is corroborated and the husk reading is confined to the drill stratum; if inspection certificates also decouple from physical condition, the husk reading extends to the whole apparatus.',
    'If the drill stratum is shown functional, this constraint converges on the competence reading; if inspection is also ritualized, it converges on the husk reading. The hybrid classification depends on the strata remaining distinguishable.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, empirical, 'Component-level location of the kernel dispute; this story is the hybrid reading.').

omega_variable(
    stratification_stability,
    'Is the boundary between the competent and ritualized strata stable, or does ritualization propagate from drills into inspection over time?',
    'Longitudinal audit of inspection-finding rates, retrofit completion rates, and closed-without-action rates, compared against drill documentation quality over the same period.',
    'If ritualization propagates upward, this reading is a snapshot of a transition and the constraint''s long-run classification migrates toward the husk position; if the strata are stable, the hybrid classification is the steady state.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(stratification_stability, empirical, 'Whether the stratification is stable or a stage in degradation.').

omega_variable(
    drill_transfer_effect,
    'Do scheduled evacuation drills measurably change occupant behavior in real incidents, beyond producing documentation?',
    'Comparison of evacuation timing and survival outcomes between buildings with different drill frequencies, controlling for structure, alarms, and staff training; unannounced exercise data rather than scheduled-drill logs.',
    'A null or negative measured effect would raise the drill stratum''s theater ratio toward 1 and push the composite toward the husk position; a real transfer effect would lower it toward the competence position.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(drill_transfer_effect, empirical, 'Whether drills transfer to real evacuation behavior.').

omega_variable(
    inspection_stratum_grounding,
    'Is the inspection stratum''s competence grounded in physical fact (a limit no party can revise) or in a professional consensus that could drift?',
    'Track whether inspection findings are contested by independent engineering review, and whether code revisions follow evidence or industry preference.',
    'If inspection answers to physical fact, its half of the composite is unextractive by construction; if it is professional consensus, it is exposed to the same capture dynamics as the drill stratum and the stratification is contingent rather than structural.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(inspection_stratum_grounding, conceptual, 'Grounding of the competent stratum: physical constraint versus professional consensus.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(preparedness_persistence__hybrid_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(prep_tr_t0, preparedness_persistence__hybrid_reading, theater_ratio, 0, 0.22).
narrative_ontology:measurement(prep_tr_t5, preparedness_persistence__hybrid_reading, theater_ratio, 5, 0.28).
narrative_ontology:measurement(prep_tr_t10, preparedness_persistence__hybrid_reading, theater_ratio, 10, 0.33).
narrative_ontology:measurement(prep_tr_t15, preparedness_persistence__hybrid_reading, theater_ratio, 15, 0.38).
narrative_ontology:measurement(prep_tr_t20, preparedness_persistence__hybrid_reading, theater_ratio, 20, 0.41).
narrative_ontology:measurement(prep_tr_t25, preparedness_persistence__hybrid_reading, theater_ratio, 25, 0.44).
narrative_ontology:measurement(prep_tr_t30, preparedness_persistence__hybrid_reading, theater_ratio, 30, 0.46).

% Extraction over time
narrative_ontology:measurement(prep_be_t0, preparedness_persistence__hybrid_reading, base_extractiveness, 0, 0.26).
narrative_ontology:measurement(prep_be_t5, preparedness_persistence__hybrid_reading, base_extractiveness, 5, 0.3).
narrative_ontology:measurement(prep_be_t10, preparedness_persistence__hybrid_reading, base_extractiveness, 10, 0.33).
narrative_ontology:measurement(prep_be_t15, preparedness_persistence__hybrid_reading, base_extractiveness, 15, 0.36).
narrative_ontology:measurement(prep_be_t20, preparedness_persistence__hybrid_reading, base_extractiveness, 20, 0.38).
narrative_ontology:measurement(prep_be_t25, preparedness_persistence__hybrid_reading, base_extractiveness, 25, 0.4).
narrative_ontology:measurement(prep_be_t30, preparedness_persistence__hybrid_reading, base_extractiveness, 30, 0.42).

% Suppression requirement over time
narrative_ontology:measurement(prep_su_t0, preparedness_persistence__hybrid_reading, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(prep_su_t5, preparedness_persistence__hybrid_reading, suppression_requirement, 5, 0.33).
narrative_ontology:measurement(prep_su_t10, preparedness_persistence__hybrid_reading, suppression_requirement, 10, 0.4).
narrative_ontology:measurement(prep_su_t15, preparedness_persistence__hybrid_reading, suppression_requirement, 15, 0.37).
narrative_ontology:measurement(prep_su_t20, preparedness_persistence__hybrid_reading, suppression_requirement, 20, 0.43).
narrative_ontology:measurement(prep_su_t25, preparedness_persistence__hybrid_reading, suppression_requirement, 25, 0.39).
narrative_ontology:measurement(prep_su_t30, preparedness_persistence__hybrid_reading, suppression_requirement, 30, 0.35).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(preparedness_persistence__hybrid_reading, enforcement_mechanism).

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

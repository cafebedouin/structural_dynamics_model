% ============================================================================
% CONSTRAINT STORY: preparedness_retention__competence_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_preparedness_retention__competence_reading, []).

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
 *   constraint_id: preparedness_retention__competence_reading
 *   human_readable: Preparedness Retention as Live Exercised Competence
 *   domain: governance/disaster_preparedness/institutional_memory
 *
 * SUMMARY:
 *   Preparedness retention is the institutional practice of keeping
 *   operational capacity live through exercises, drills, inspections, and
 *   after-action review. Agencies design and fund the program, inspectorates
 *   audit it, responders and infrastructure operators perform it, and the
 *   at-risk population depends on it. The constraint coordinates a public
 *   good that no single organization can produce alone: shared response
 *   routines, tested communications, and discovered failure modes must exist
 *   before a rare, multi-jurisdictional emergency makes them necessary. This
 *   story models the regime as competence-preserving: drills are treated as
 *   the rehearsal surface on which declarative plans become exercised
 *   knowledge, and inspections as the validation that the rehearsal is real
 *   rather than documentary.
 *
 * KEY AGENTS:
 *   - emergency_management_agencies: Agenda setter (institutional/constrained) â designs, funds, and convenes the exercise program
 *   - regulatory_inspection_bodies: Agenda setter and validator (institutional/analytical) â audits compliance and can sanction
 *   - frontline_responders: Primary competence bearer and cost bearer (organized/constrained) â drills, retains skill, gives time
 *   - critical_infrastructure_operators: Regulated operator (organized/constrained) â drills, submits to inspection, bears disruption
 *   - at_risk_population: Ultimate beneficiary (moderate/constrained) â receives protection, has little voice
 *   - people_with_access_needs: Excluded voice (powerless/trapped) â affected first, rarely seated in design
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(preparedness_retention__competence_reading, 0.25).
domain_priors:suppression_score(preparedness_retention__competence_reading, 0.22).
domain_priors:theater_ratio(preparedness_retention__competence_reading, 0.2).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(preparedness_retention__competence_reading, extractiveness, 0.25).
narrative_ontology:constraint_metric(preparedness_retention__competence_reading, suppression_requirement, 0.22).
narrative_ontology:constraint_metric(preparedness_retention__competence_reading, theater_ratio, 0.2).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(preparedness_retention__competence_reading, accessibility_collapse, 0.3).
narrative_ontology:constraint_metric(preparedness_retention__competence_reading, resistance, 0.3).

% --- Constraint claim ---
narrative_ontology:constraint_claim(preparedness_retention__competence_reading, rope).
narrative_ontology:human_readable(preparedness_retention__competence_reading, "Preparedness Retention as Live Exercised Competence").
narrative_ontology:topic_domain(preparedness_retention__competence_reading, "governance/disaster_preparedness/institutional_memory").

domain_priors:requires_active_enforcement(preparedness_retention__competence_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(preparedness_retention__competence_reading, 'bac0ce78-80ea-49fa-a437-0b035aaa7c7c').
narrative_ontology:cs_kernel_codification('bac0ce78-80ea-49fa-a437-0b035aaa7c7c', formalized).
narrative_ontology:cs_authority_grounding('bac0ce78-80ea-49fa-a437-0b035aaa7c7c', practice).
narrative_ontology:cs_interpretation_layer_present('bac0ce78-80ea-49fa-a437-0b035aaa7c7c').
narrative_ontology:cs_reading_relation('bac0ce78-80ea-49fa-a437-0b035aaa7c7c', preparedness_retention__husk_reading, forecloses).
narrative_ontology:cs_reading_relation('bac0ce78-80ea-49fa-a437-0b035aaa7c7c', preparedness_retention__hybrid_reading, influences).
narrative_ontology:cs_axiom('bac0ce78-80ea-49fa-a437-0b035aaa7c7c', foundational, live_exercise_preserves_operational_capacity).
narrative_ontology:cs_axiom_status(live_exercise_preserves_operational_capacity, holdable).
narrative_ontology:cs_axiom_grounding('bac0ce78-80ea-49fa-a437-0b035aaa7c7c', live_exercise_preserves_operational_capacity, empirically_contingent).
narrative_ontology:cs_axiom('bac0ce78-80ea-49fa-a437-0b035aaa7c7c', secondary, inspection_validates_retained_competence).
narrative_ontology:cs_axiom_status(inspection_validates_retained_competence, holdable).
narrative_ontology:cs_axiom_grounding('bac0ce78-80ea-49fa-a437-0b035aaa7c7c', inspection_validates_retained_competence, instrumental).
narrative_ontology:cs_reference_frame('bac0ce78-80ea-49fa-a437-0b035aaa7c7c', exercise_sustained_operational_capacity).
narrative_ontology:cs_drift_state('bac0ce78-80ea-49fa-a437-0b035aaa7c7c', contemporary_risk_governance_era, gap(practice_drift, minor, true)).
narrative_ontology:cs_created_at('bac0ce78-80ea-49fa-a437-0b035aaa7c7c', '').
narrative_ontology:cs_kernel_id(preparedness_retention__competence_reading, preparedness_retention).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(preparedness_retention__competence_reading, at_risk_population).
narrative_ontology:constraint_beneficiary(preparedness_retention__competence_reading, frontline_responders).
narrative_ontology:constraint_beneficiary(preparedness_retention__competence_reading, critical_infrastructure_operators).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(preparedness_retention__competence_reading, frontline_responders).
narrative_ontology:constraint_victim(preparedness_retention__competence_reading, critical_infrastructure_operators).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Design and fund the exercise program, set drill standards, convene after-action reviews, and allocate training resources across hazards. They gain operational legitimacy and budget justification from a visible preparedness record, while their choices are constrained by mandates, fiscal cycles, and the need to keep multiple jurisdictions synchronized.
narrative_ontology:constraint_stakeholder(preparedness_retention__competence_reading, emergency_management_agencies, agenda_setter,
    institutional, generational, constrained, national).

% Translate preparedness doctrine into inspection criteria, audit exercise records and performance evidence, and can sanction operators for noncompliance. They sit above the operating agencies in the accountability chain; their work is analytical and documentary as much as field-observed, and they can change the standards that define what counts as demonstrated competence.
narrative_ontology:constraint_stakeholder(preparedness_retention__competence_reading, regulatory_inspection_bodies, agenda_setter,
    institutional, generational, analytical, national).

% Participate in drills, tabletop exercises, and no-notice simulations; they are the people whose skills are supposed to be retained. They gain competence and confidence, but they also give up time, sleep, and operational attention, especially when exercises are scheduled around inspection cycles rather than actual skill decay.
narrative_ontology:constraint_stakeholder(preparedness_retention__competence_reading, frontline_responders, beneficiary,
    organized, biographical, constrained, local).
narrative_ontology:stakeholder_secondary_role(preparedness_retention__competence_reading, frontline_responders, payer).

% Run facility drills, participate in cross-sector exercises, and submit to inspection. They receive resilience benefits when systems are tested, and they bear the cost of disrupted operations, staff time, and documentation. Their exit is constrained by regulatory obligation and by the fact that their infrastructure cannot relocate away from the hazards it serves.
narrative_ontology:constraint_stakeholder(preparedness_retention__competence_reading, critical_infrastructure_operators, beneficiary,
    organized, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(preparedness_retention__competence_reading, critical_infrastructure_operators, payer).

% Receives the protection that readiness is supposed to provide. They have little direct voice in exercise design or inspection criteria, and they cannot exit the hazard zone in the way an operator can exit a market. Their safety depends on the competence of agencies and operators they rarely see.
narrative_ontology:constraint_stakeholder(preparedness_retention__competence_reading, at_risk_population, beneficiary,
    moderate, biographical, constrained, local).

% Would be among the first to be affected by evacuation, shelter, and communication failures, but are rarely seated in exercise design or standard-setting. They would object that drills are calibrated to able-bodied assumptions and that inspection metrics do not measure whether they would actually be served. Their exclusion is structural, not incidental.
narrative_ontology:constraint_stakeholder(preparedness_retention__competence_reading, people_with_access_needs, excluded,
    powerless, immediate, trapped, local).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(preparedness_retention__competence_reading, diffuse).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains collective operational readiness for rare, multi-jurisdictional emergencies by rehearsing inter-agency response, testing communications and logistics under realistic conditions, and converting after-action findings into revised plans. It solves the public-good problem that no single organization has both the incentive and the authority to keep shared response capacity current.
% TRANSFER_FUNCTION: Moves training time, budget, attention, and operational risk from frontline responders and critical infrastructure operators into a shared stock of readiness that protects the at-risk population; inspection bodies move compliance information and sanction authority from operators back to oversight institutions.
% ABSENT_VOICES: People with access needs, residents of hazard-exposed communities without organized representation, and future generations who inherit deferred maintenance would object that exercise scenarios and inspection metrics are built around the capabilities of agencies and operators rather than the people most exposed. They are not seated in exercise design or standard-setting; their concerns enter, if at all, through after-action commentary.
% DISAPPEARANCE_RATIONALE: If the drill and inspection regime vanished overnight, the routines that synchronize agencies, hospitals, utilities, and local responders would lose their rehearsal surface: communications protocols, evacuation assumptions, and mutual-aid arrangements would go untested until an actual emergency. Competence would decay with turnover, and plans would revert to declarative documents. The world would rearrange around unexercised assumptions, not stay unchanged.
% FOUNDING_PROBLEM: Rare, high-consequence emergencies exceed any single organization's routine capacity: coordination among agencies, infrastructure operators, and responders must be practiced before it is needed, and latent failure modes must be discovered under controlled conditions rather than during a disaster.
% FOUNDING_PROBLEM_CORROBORATION: The problem is attested from outside the benefiting agencies by independent after-action reports of actual disasters, audit offices that document untested assumptions, and disaster researchers who compare exercised versus unexercised response systems. Frontline responders and infrastructure operators also corroborate it from the paying seats: the exercises expose gaps they would otherwise meet for the first time in an emergency.
narrative_ontology:disappearance_verdict(preparedness_retention__competence_reading, world_rearranges).
narrative_ontology:founding_problem_status(preparedness_retention__competence_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(preparedness_retention__competence_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(preparedness_retention__competence_reading, 'none', 1).
narrative_ontology:epsilon_provenance(preparedness_retention__competence_reading, 0.25, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(preparedness_retention__competence_reading_tests).
:- end_tests(preparedness_retention__competence_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The claimed type is rope because the arrangement solves a public-good coordination problem and the reading holds that participants are net beneficiaries. The metrics are authored independently and descriptively: extractiveness 0.25 reflects real drill and inspection costs, suppression 0.22 reflects mandates and inspection authority, theater 0.20 reflects documentation ceremony that has not displaced the functional core, accessibility collapse 0.30 reflects the availability of alternative training paths, and resistance 0.30 reflects drill burden and unfunded mandates. The temporal series use one shared grid (0, 6, 12, 18, 24, 30) for all three tracked metrics so no metric is sampled on a foreign grid; the mild upward drift models professionalization and documentation growth, not a collapse into ceremony.
 *
 * PERSPECTIVAL GAP:
 *   The same regime looks different from each seat. Agencies and inspectorates see an administered coordination instrument; frontline responders and operators see a competence practice that also consumes their time; the at-risk population sees a diffuse protection they cannot directly inspect; people with access needs see an exclusion. The engine computes each seat's type from power, exit, and beneficiary/victim structure rather than from this prose.
 *
 * DIRECTIONALITY LOGIC:
 *   The at-risk population is the clearest beneficiary: it receives protection, cannot exit the hazard, and has little agenda power, so its directionality should sit near the beneficiary end. Frontline responders and infrastructure operators are dual-positioned: they collect competence and bear drill costs, so their directionality should sit nearer the middle than a pure beneficiary's. Agencies and inspectorates are agenda setters rather than beneficiaries or targets; their directionality comes from the power-atom fallback and from the fact that they administer the regime. People with access needs are excluded from design and bear unaccounted costs, so their structural position is closer to the target end even though they are not declared victims.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate is live: the founding problem persists, the theater ratio remains low, and the exercise function is still connected to operational capacity. That is what distinguishes this reading from a degraded piton or a pure snare. The classification does not assume coordination is pure: inspections and mandates are coercive overhead, and the over-investment omega keeps open the possibility that some activity is rent-seeking. If the theater ratio rose and skill retention failed, the same structure would compute as extractive rather than coordinative.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_competence_premise,
    'This story instantiates the competence_reading of the preparedness_retention kernel; where exactly is the structural disagreement with the husk_reading and hybrid_reading located?',
    'Compare jurisdictions and organizations whose drills are live, no-notice, or performance-assessed against those whose drills are documentation-only, and locate the difference in drill design, inspection criteria, or organizational memory rather than in the general claim that preparedness matters.',
    'If the disagreement is located in drill design, this reading''s low-extraction profile holds wherever exercises are live; if inspection criteria drive behavior, the constraint is more extractive than the competence reading claims and the hybrid_reading''s stratification becomes the better fit.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_competence_premise, conceptual, 'Kernel-reading location: live exercise versus memorial performance versus stratified retention.').

omega_variable(
    competence_vs_familiarity_measurement,
    'Do drills and inspections produce retained operational competence, or only increased familiarity and confidence that decay without live exercise?',
    'Blinded performance assessment before and after drills, delayed-retention testing, comparison of scripted versus no-notice exercises, and inspection criteria tied to demonstrated performance rather than documentation.',
    'If familiarity dominates, the measured theater ratio is too low and the constraint''s extractiveness is higher than authored; if competence is retained, the reading''s profile is supported.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(competence_vs_familiarity_measurement, empirical, 'Whether exercise participation maintains skill or only felt readiness.').

omega_variable(
    overinvestment_threshold,
    'At what drill and inspection intensity does competence preservation tip into fiscal inefficiency or ritual over-investment?',
    'Marginal-cost analysis of additional exercise hours and inspection requirements against measured readiness gains, comparing jurisdictions across spending levels and outcome measures.',
    'If over-investment is established, a taxpayer-payer class becomes structurally real and the constraint moves toward tangled_rope; if not, the beneficiary-only picture holds.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(overinvestment_threshold, empirical, 'Whether the regime is over-invested relative to marginal readiness gains.').

omega_variable(
    distributional_blind_spot,
    'Do drill and inspection designs distribute their competence gains to people with access needs and unorganized residents, or concentrate protection on the already-served?',
    'Accessible-evacuation performance audits, comparison of exercise scenarios against the demographic profile of actual hazard exposure, and testimony from disability and community organizations.',
    'If protection is concentrated, the at_risk_population beneficiary declaration is too broad and an unaccounted victim class exists, changing the directionality of the excluded seat.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(distributional_blind_spot, empirical, 'Whether competence gains are equitably distributed.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(preparedness_retention__competence_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(prep_tr_t0, preparedness_retention__competence_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement(prep_tr_t6, preparedness_retention__competence_reading, theater_ratio, 6, 0.12).
narrative_ontology:measurement(prep_tr_t12, preparedness_retention__competence_reading, theater_ratio, 12, 0.14).
narrative_ontology:measurement(prep_tr_t18, preparedness_retention__competence_reading, theater_ratio, 18, 0.16).
narrative_ontology:measurement(prep_tr_t24, preparedness_retention__competence_reading, theater_ratio, 24, 0.18).
narrative_ontology:measurement(prep_tr_t30, preparedness_retention__competence_reading, theater_ratio, 30, 0.2).

% Extraction over time
narrative_ontology:measurement(prep_be_t0, preparedness_retention__competence_reading, base_extractiveness, 0, 0.15).
narrative_ontology:measurement(prep_be_t6, preparedness_retention__competence_reading, base_extractiveness, 6, 0.18).
narrative_ontology:measurement(prep_be_t12, preparedness_retention__competence_reading, base_extractiveness, 12, 0.2).
narrative_ontology:measurement(prep_be_t18, preparedness_retention__competence_reading, base_extractiveness, 18, 0.22).
narrative_ontology:measurement(prep_be_t24, preparedness_retention__competence_reading, base_extractiveness, 24, 0.24).
narrative_ontology:measurement(prep_be_t30, preparedness_retention__competence_reading, base_extractiveness, 30, 0.25).

% Suppression requirement over time
narrative_ontology:measurement(prep_su_t0, preparedness_retention__competence_reading, suppression_requirement, 0, 0.12).
narrative_ontology:measurement(prep_su_t6, preparedness_retention__competence_reading, suppression_requirement, 6, 0.14).
narrative_ontology:measurement(prep_su_t12, preparedness_retention__competence_reading, suppression_requirement, 12, 0.16).
narrative_ontology:measurement(prep_su_t18, preparedness_retention__competence_reading, suppression_requirement, 18, 0.18).
narrative_ontology:measurement(prep_su_t24, preparedness_retention__competence_reading, suppression_requirement, 24, 0.2).
narrative_ontology:measurement(prep_su_t30, preparedness_retention__competence_reading, suppression_requirement, 30, 0.22).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(preparedness_retention__competence_reading, enforcement_mechanism).

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

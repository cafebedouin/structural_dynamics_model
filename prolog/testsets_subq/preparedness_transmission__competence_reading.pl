% ============================================================================
% CONSTRAINT STORY: preparedness_transmission__competence_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-20
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_preparedness_transmission__competence_reading, []).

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
 *   constraint_id: preparedness_transmission__competence_reading
 *   human_readable: Drills and Inspections as Live Exercised Knowledge (Competence Reading)
 *   domain: institutional/disaster_risk_management
 *
 * SUMMARY:
 *   Preparedness for rare, high-consequence events cannot be stored as
 *   documents: it has to be re-enacted by each generation of responders and
 *   re-verified by inspectors who can tell a live capability from a rehearsed
 *   script. This story is the competence reading of the
 *   preparedness_transmission kernel: the drill and inspection apparatus is
 *   treated as a working transmission mechanism whose exercise cycle
 *   genuinely re-validates capability, whose inspectors recognize novel
 *   failure signatures, and whose participants improvise effectively when
 *   scenarios vary. The referent is the standing arrangement, not an
 *   idealized alternative, and the reading's claim is about what that
 *   arrangement actually transmits. Its epsilon is assessed accordingly: real
 *   costs are imposed on participants and facilities, and the reading holds
 *   that those costs are converted into transmitted capability rather than
 *   into the maintenance of appearance.
 *
 * KEY AGENTS:
 *   - Frontline drill participants: primary target (moderate/constrained) - bear the drill burden and hold the tacit knowledge
 *   - Inspector corps: verification and enforcement seat (organized/constrained) - converts exercise evidence into certification findings
 *   - Civil defense agency: agenda setter and mandate collector (institutional/constrained) - funds the exercise cycle and answers for readiness
 *   - Regulated facility operators: regulated payer (powerful/constrained) - fund compliance and cannot refuse inspection
 *   - At-risk public: ultimate beneficiary and absent party (powerless/trapped) - receive safety they cannot verify
 *   - Mutual aid partner jurisdictions: beneficiary and co-contributor (organized/constrained) - depend on and help verify each other's competence
 *   - Under-resourced rural districts: excluded payer (moderate/constrained) - measured against standards they cannot staff
 *   - Disaster research community: analytical observer (analytical/analytical) - compares doctrine against observed behavior
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(preparedness_transmission__competence_reading, 0.34).
domain_priors:suppression_score(preparedness_transmission__competence_reading, 0.37).
domain_priors:theater_ratio(preparedness_transmission__competence_reading, 0.15).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(preparedness_transmission__competence_reading, extractiveness, 0.34).
narrative_ontology:constraint_metric(preparedness_transmission__competence_reading, suppression_requirement, 0.37).
narrative_ontology:constraint_metric(preparedness_transmission__competence_reading, theater_ratio, 0.15).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(preparedness_transmission__competence_reading, accessibility_collapse, 0.3).
narrative_ontology:constraint_metric(preparedness_transmission__competence_reading, resistance, 0.42).

% --- Constraint claim ---
narrative_ontology:constraint_claim(preparedness_transmission__competence_reading, tangled_rope).
narrative_ontology:human_readable(preparedness_transmission__competence_reading, "Drills and Inspections as Live Exercised Knowledge (Competence Reading)").
narrative_ontology:topic_domain(preparedness_transmission__competence_reading, "institutional/disaster_risk_management").

domain_priors:requires_active_enforcement(preparedness_transmission__competence_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(preparedness_transmission__competence_reading, 'b2406121-b1e3-47b5-ac18-c2b689f158b5').
narrative_ontology:cs_kernel_codification('b2406121-b1e3-47b5-ac18-c2b689f158b5', formalized).
narrative_ontology:cs_authority_grounding('b2406121-b1e3-47b5-ac18-c2b689f158b5', practice).
narrative_ontology:cs_interpretation_layer_present('b2406121-b1e3-47b5-ac18-c2b689f158b5').
narrative_ontology:cs_reading_relation('b2406121-b1e3-47b5-ac18-c2b689f158b5', preparedness_transmission__husk_reading, forecloses).
narrative_ontology:cs_reading_relation('b2406121-b1e3-47b5-ac18-c2b689f158b5', preparedness_transmission__hybrid_reading, influences).
narrative_ontology:cs_axiom('b2406121-b1e3-47b5-ac18-c2b689f158b5', foundational, readiness_knowledge_is_only_vindicated_in_exercise).
narrative_ontology:cs_axiom_status(readiness_knowledge_is_only_vindicated_in_exercise, holdable).
narrative_ontology:cs_axiom_grounding('b2406121-b1e3-47b5-ac18-c2b689f158b5', readiness_knowledge_is_only_vindicated_in_exercise, empirically_contingent).
narrative_ontology:cs_axiom('b2406121-b1e3-47b5-ac18-c2b689f158b5', secondary, adaptive_improvisation_is_evidence_of_transmission).
narrative_ontology:cs_axiom_status(adaptive_improvisation_is_evidence_of_transmission, holdable).
narrative_ontology:cs_axiom_grounding('b2406121-b1e3-47b5-ac18-c2b689f158b5', adaptive_improvisation_is_evidence_of_transmission, empirically_contingent).
narrative_ontology:cs_reference_frame('b2406121-b1e3-47b5-ac18-c2b689f158b5', exercised_capability_transmission).
narrative_ontology:cs_drift_state('b2406121-b1e3-47b5-ac18-c2b689f158b5', contemporary, gap(stable, minor, true)).
narrative_ontology:cs_created_at('b2406121-b1e3-47b5-ac18-c2b689f158b5', '').
narrative_ontology:cs_kernel_id(preparedness_transmission__competence_reading, preparedness_transmission).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(preparedness_transmission__competence_reading, at_risk_public).
narrative_ontology:constraint_beneficiary(preparedness_transmission__competence_reading, mutual_aid_partner_jurisdictions).
narrative_ontology:constraint_beneficiary(preparedness_transmission__competence_reading, civil_defense_agency).
narrative_ontology:constraint_victim(preparedness_transmission__competence_reading, frontline_drill_participants).
narrative_ontology:constraint_victim(preparedness_transmission__competence_reading, regulated_facility_operators).
narrative_ontology:constraint_victim(preparedness_transmission__competence_reading, under_resourced_rural_districts).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(preparedness_transmission__competence_reading, frontline_drill_participants).
narrative_ontology:constraint_vindicates(preparedness_transmission__competence_reading, readiness_is_perishable_without_exercise).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the preparedness system: writes doctrine, funds the exercise calendar, accredits inspectors, and answers to political leadership for readiness. It collects the mandate and budget that a credible exercise record sustains, and it depends on the exercises being more than a record. In this reading its planners deliberately vary scenarios and act on the anomalies inspectors report.
narrative_ontology:constraint_stakeholder(preparedness_transmission__competence_reading, civil_defense_agency, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(preparedness_transmission__competence_reading, civil_defense_agency, beneficiary).

% Credentialed inspectors who walk facilities, run tabletop and functional exercises, and write the findings that determine whether a jurisdiction or plant is certified. Their authority is delegated and their liability is personal; they recognize failure signatures no checklist contains and decide when a deviation is a harbinger rather than paperwork. Their knowledge comes from years of drills and real events.
narrative_ontology:constraint_stakeholder(preparedness_transmission__competence_reading, inspector_corps, agenda_setter,
    organized, biographical, constrained, regional).

% Responders and volunteers who spend shifts in exercises, often unpaid or under-compensated, and are evaluated on performance while bearing fatigue and injury risk. They are the ones in whom exercised knowledge actually lives: when the scenario departs from the script, they are the ones who improvise. They gain skills that protect them and advance their careers, and leaving the profession is the only exit, which takes their tacit knowledge with them.
narrative_ontology:constraint_stakeholder(preparedness_transmission__competence_reading, frontline_drill_participants, payer,
    moderate, biographical, constrained, local).
narrative_ontology:stakeholder_secondary_role(preparedness_transmission__competence_reading, frontline_drill_participants, beneficiary).

% Hospitals, utilities, and chemical facilities that must exercise, submit to inspections, and fund compliance staff and capital upgrades. They face citations and operational restrictions they cannot refuse, and large operators sit on advisory committees that shape the standards they are measured against. They are the regulated and the protected at once: the same inspections that cost them also catch hazards that threaten them.
narrative_ontology:constraint_stakeholder(preparedness_transmission__competence_reading, regulated_facility_operators, payer,
    powerful, generational, constrained, national).

% Residents of hazard zones who receive safety they cannot verify and did not commission. They are not in the room when exercise scenarios are designed, though their evacuation behavior is one of the things rehearsed. Their dependence on the quality of transmission is total: in a real event, exercised knowledge is the only thing standing between a plan document and coordinated response.
narrative_ontology:constraint_stakeholder(preparedness_transmission__competence_reading, at_risk_public, beneficiary,
    powerless, biographical, trapped, local).

% Neighboring districts and agencies that will depend on each other's competence in a real event. They receive the transmitted knowledge when it works and bear the consequences when it does not, and they contribute personnel and exercises that cost them local resources. Their incentive is to verify their partners' competence, which makes them one of the few external checks on transmission quality.
narrative_ontology:constraint_stakeholder(preparedness_transmission__competence_reading, mutual_aid_partner_jurisdictions, beneficiary,
    organized, generational, constrained, regional).

% Small jurisdictions that cannot staff the exercise cadence the standards assume. They bear the same mandates and are measured against scenarios designed in better-resourced places. They would argue that standards built on metropolitan capacity do not fit their hazard profile or their staffing, but they are not in the room where exercise scenarios and inspection criteria are set.
narrative_ontology:constraint_stakeholder(preparedness_transmission__competence_reading, under_resourced_rural_districts, payer,
    moderate, generational, constrained, regional).
narrative_ontology:stakeholder_secondary_role(preparedness_transmission__competence_reading, under_resourced_rural_districts, excluded).

% Researchers and after-action reviewers who study whether lessons learned actually propagate. They read exercise reports and incident reviews, interview participants, and compare stated doctrine with observed behavior. In this reading they find evidence of genuine adaptation: procedures revised after exercises and improvisations that later become doctrine.
narrative_ontology:constraint_stakeholder(preparedness_transmission__competence_reading, disaster_research_community, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(preparedness_transmission__competence_reading, civil_defense_agency).
narrative_ontology:fixing_cost_class(preparedness_transmission__competence_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains operational readiness for rare, high-consequence events across personnel generations: converts doctrine into practiced capability, verifies that facilities and jurisdictions can actually execute their plans, and surfaces failure signatures before a real event does. It addresses a genuine collective-action problem, because no single responder or facility bears enough of the catastrophic risk to invest in readiness alone.
% TRANSFER_FUNCTION: Moves time, attention, and compliance money from frontline responders, volunteers, and regulated facilities into validated operational knowledge held by agencies and shared through mutual aid; the return flow is reduced risk for the public and durable capability for the responders who do the work.
% ABSENT_VOICES: Residents of hazard zones are not in the room when scenarios are designed; under-resourced rural districts cannot staff the exercises that justify the standards applied to them; and labor representatives of drill participants are rarely present in exercise planning. Each would contest something different: scenario priorities, unfunded mandates, and uncompensated training hours.
% DISAPPEARANCE_RATIONALE: If the drill and inspection apparatus vanished overnight, exercised knowledge would decay within a generation: new responders would learn only in real events, facilities would drift from standards, and mutual aid would become a promise without practice. The written plans would survive; the capability they encode would not. The rearrangement would be slow and mostly invisible until the next large event, which is exactly why the arrangement exists.
% FOUNDING_PROBLEM: Civil defense was built after catastrophic events exposed that peacetime organizations cannot coordinate under extreme stress without rehearsal. Readiness is perishable across generations and invisible without verification, so a society needs a mechanism that both transmits capability and checks that it is real.
% FOUNDING_PROBLEM_CORROBORATION: Corroborated from outside the beneficiary set by frontline participants who report using exercise-acquired procedures in real events, by facility operators who report inspections catching hazards their own staff missed, and by the disaster research community's after-action comparisons. The agency's own readiness reporting sits inside the beneficiary set and is discounted as self-attestation.
narrative_ontology:disappearance_verdict(preparedness_transmission__competence_reading, world_rearranges).
narrative_ontology:founding_problem_status(preparedness_transmission__competence_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(preparedness_transmission__competence_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(preparedness_transmission__competence_reading, 'none', 1).
narrative_ontology:epsilon_provenance(preparedness_transmission__competence_reading, 0.34, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(preparedness_transmission__competence_reading_tests).
:- end_tests(preparedness_transmission__competence_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.34 at the end of the interval): drill hours, inspection preparation, and mandated capital work are real impositions, but they return as capability to many of the people who bear them, so the arrangement is not a net drain on those it governs. Suppression is moderate (0.37): participation is legally mandated and inspectors can restrict operations, yet the coercion is bounded by professional norms and by the fact that facilities share the safety interest. Theater is low (0.15): documentation and ceremony exist but do not dominate the activity, and performance under unannounced variation is the evidence. Accessibility collapse is lower still (0.30): professional education, simulation, and actual incident experience remain available alternatives to drills, though none substitutes well for rehearsing rare events. Resistance is moderate (0.42): participants contest the burden and facilities contest the findings, and some of that resistance is the healthy kind that keeps scenarios honest. The measurement series run on one shared time grid: extractiveness rises through a formalization era (t=16 to t=24) and eases as competence-based methods replace documentation compliance (t=32 to t=40); suppression tracks the same enforcement build-up and partial professionalization; theater declines slowly as the exercise system learns to value variation over script fidelity.
 *
 * PERSPECTIVAL GAP:
 *   The seats should compute differently. From the agency and inspector seats (institutional/organized, constrained, national and regional scope) the arrangement is coordination under resource constraint: they administer it, bear responsibility for it, and experience the coercion they apply as stewardship. From the frontline participant seat (moderate, constrained, local) the same arrangement is a demand on their time that also builds the competence they will need to survive. From the facility operator seat (powerful, constrained, national) it is enforceable inspection with a collaborative underside. From the public seat (powerless, trapped, local) it is a guarantee they cannot inspect and must trust. From the rural district seat it is a standard they are measured against without the capacity to meet it. The engine computes each seat's type from this structural data; the reading does not flatten them into one experience.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are declared where value actually lands: the public collects safety, mutual aid partners collect reliability, and the agency collects the mandate that a credible exercise record sustains. Payers are declared where cost actually lands: frontline participants give time and risk, facility operators fund compliance, and under-resourced districts absorb mandates they cannot staff. Exit is constrained almost everywhere, which is the honest description: responders can leave the profession but not the hazard, facilities can contest findings but not refuse inspection, and the public cannot exit a hazard zone. The derivation should place beneficiaries near the low-d end and payers near the high-d end; the one seat that is genuinely mixed is the frontline participant, who pays and learns at once, and this commentary keeps that mixed relation visible rather than resolving it by fiat.
 *
 * MANDATROPHY ANALYSIS:
 *   In this reading the founding problem is live: readiness is perishable, personnel turn over, and hazards change, so the mandate has not outlived its function. The classification still does work here, because the same formal structure (exercise calendar, inspection protocol, certification) would compute very differently if the theater ratio were high and adaptive performance absent: it would be an inert or extractive shell wearing the costume of preparedness. The competence reading resists that mislabeling not by asserting it but by pointing to the observable difference: novel failure signatures get recognized, improvisation generalizes under scenario variation, and the knowledge shows up when people rotate. Where that evidence is thin, the omegas say so.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where does the disagreement between the competence, husk, and hybrid readings actually sit?',
    'Blind scenario-variation trials scored by examiners outside the agency: if improvised performance generalizes to unannounced scenarios and survives personnel rotation, the competence reading is supported; if performance collapses when the script changes, the husk reading is; if technical systems hold while inter-agency coordination fails, the hybrid is.',
    'Determines whether the transmitted knowledge is live capability, staged performance, or stratified: the difference between a working transmission mechanism, a memorial ritual, and a half-working system.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, empirical, 'Location of the kernel contest between the three readings.').

omega_variable(
    improvisation_attribution,
    'When drill participants improvise effectively under scenario variation, is that evidence of transmitted institutional knowledge or of individual talent that would exist without the drill regime?',
    'Compare cohorts with different drill exposure while controlling for individual experience, and run transfer tests where personnel rotate between units with different exercise cultures.',
    'If improvisation is individual talent, this reading overstates transmission and the mechanism''s value is selection rather than training, which would lower the coordination function and raise the extraction share.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(improvisation_attribution, empirical, 'Attribution of adaptive drill behavior to transmission versus individual competence.').

omega_variable(
    stratification_of_competence,
    'Is transmitted competence uniform across the system, or stratified between engineering/infrastructure knowledge and civilian coordination knowledge?',
    'Score technical systems performance and inter-agency coordination performance separately within the same exercises and compare their trajectories over the interval.',
    'If stratified, this constraint''s single competence assessment should be decomposed into two linked constraints with different epsilon, one nearly pure coordination and one substantially extractive.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(stratification_of_competence, empirical, 'Whether competence is uniform or stratified across technical and coordination domains.').

omega_variable(
    ritual_residue,
    'How much of the drill and inspection activity is maintained for legitimacy display rather than capability, even if the overall reading is competent?',
    'Time accounting of exercise design versus documentation production, plus participant interviews about which activities they regard as informative.',
    'Residue raises the theater ratio and pulls seat-level classifications toward the inert end without overturning the competence reading; a large residue would move the constraint toward the husk reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(ritual_residue, empirical, 'The share of activity that is performance rather than practice.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(preparedness_transmission__competence_reading, 0, 40).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(prep_tr_t0, preparedness_transmission__competence_reading, theater_ratio, 0, 0.22).
narrative_ontology:measurement(prep_tr_t8, preparedness_transmission__competence_reading, theater_ratio, 8, 0.2).
narrative_ontology:measurement(prep_tr_t16, preparedness_transmission__competence_reading, theater_ratio, 16, 0.18).
narrative_ontology:measurement(prep_tr_t24, preparedness_transmission__competence_reading, theater_ratio, 24, 0.17).
narrative_ontology:measurement(prep_tr_t32, preparedness_transmission__competence_reading, theater_ratio, 32, 0.16).
narrative_ontology:measurement(prep_tr_t40, preparedness_transmission__competence_reading, theater_ratio, 40, 0.15).

% Extraction over time
narrative_ontology:measurement(prep_be_t0, preparedness_transmission__competence_reading, base_extractiveness, 0, 0.24).
narrative_ontology:measurement(prep_be_t8, preparedness_transmission__competence_reading, base_extractiveness, 8, 0.29).
narrative_ontology:measurement(prep_be_t16, preparedness_transmission__competence_reading, base_extractiveness, 16, 0.35).
narrative_ontology:measurement(prep_be_t24, preparedness_transmission__competence_reading, base_extractiveness, 24, 0.39).
narrative_ontology:measurement(prep_be_t32, preparedness_transmission__competence_reading, base_extractiveness, 32, 0.36).
narrative_ontology:measurement(prep_be_t40, preparedness_transmission__competence_reading, base_extractiveness, 40, 0.34).

% Suppression requirement over time
narrative_ontology:measurement(prep_su_t0, preparedness_transmission__competence_reading, suppression_requirement, 0, 0.28).
narrative_ontology:measurement(prep_su_t8, preparedness_transmission__competence_reading, suppression_requirement, 8, 0.33).
narrative_ontology:measurement(prep_su_t16, preparedness_transmission__competence_reading, suppression_requirement, 16, 0.4).
narrative_ontology:measurement(prep_su_t24, preparedness_transmission__competence_reading, suppression_requirement, 24, 0.45).
narrative_ontology:measurement(prep_su_t32, preparedness_transmission__competence_reading, suppression_requirement, 32, 0.41).
narrative_ontology:measurement(prep_su_t40, preparedness_transmission__competence_reading, suppression_requirement, 40, 0.37).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(preparedness_transmission__competence_reading, information_standard).
narrative_ontology:affects_constraint(preparedness_transmission__competence_reading, preparedness_transmission__husk_reading).
narrative_ontology:affects_constraint(preparedness_transmission__competence_reading, preparedness_transmission__hybrid_reading).

% DUAL FORMULATION NOTE:
% preparedness_transmission decomposes into three readings of one kernel: competence, husk, and hybrid. They share the referent (the standing drill and inspection arrangement) but differ in epsilon because they disagree about what it actually transmits: live capability, ritual maintenance of a hollowed function, or stratified competence. Each reading is a separate constraint with its own epsilon, its own stakeholders, and its own classification; evidence for one changes the legitimacy conditions of the others, so the family is linked rather than merged.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

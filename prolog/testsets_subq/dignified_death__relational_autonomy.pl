% ============================================================================
% CONSTRAINT STORY: dignified_death__relational_autonomy
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_dignified_death__relational_autonomy, []).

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
 *   constraint_id: dignified_death__relational_autonomy
 *   human_readable: Relational Autonomy Triad for End-of-Life Decisions
 *   domain: bioethics/medical_law/political_philosophy
 *
 * SUMMARY:
 *   A patient-family-clinician triad holds distributed authority over
 *   end-of-life decisions under procedural safeguards: capacity assessment,
 *   surrogate authority, ethics consultation, documentation, and legal
 *   review. The reading holds that dignity emerges from relational context,
 *   so a decision is legitimate when it comes out of a safeguarded process
 *   rather than out of any single will. Its claim is coordination: the
 *   process aligns values, technical knowledge, and legal authority when no
 *   party can decide well alone. The metrics are authored independently of
 *   that claim. They describe moderate extraction, moderate procedural
 *   suppression, and a theater ratio that has risen as documentation has
 *   thickened. Real deliberation and ritual justification coexist, and the
 *   patient's own voice is one input among several in a record that others
 *   write.
 *
 * KEY AGENTS:
 *   - - supported_patients: primary beneficiary (powerless/constrained) â receive supported deliberation; their voice is one input in the record
 *   - - family_surrogates: mixed seat, beneficiary and burden-bearer (moderate/constrained) â gain standing and carry substituted judgment
 *   - - palliative_clinicians: agenda setter (organized/constrained) â hold technical knowledge, convene the process, share responsibility
 *   - - patients_whose_wishes_are_subordinated: target (powerless/constrained) â prior statements overridden by documented consensus
 *   - - unbefriended_patients: excluded target (powerless/trapped) â no relation to deliberate with; default institutional decisions
 *   - - hospital_ethics_committee: agenda setter (organized/constrained) â interprets the procedural standard in disputes
 *   - - hospital_risk_management_office: agenda setter (institutional/constrained) â converts law into documentation and liability review
 *   - - disability_advocacy_coalition: excluded voice (organized/mobile) â contests quality-of-life framing from outside the bedside
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(dignified_death__relational_autonomy, 0.34).
domain_priors:suppression_score(dignified_death__relational_autonomy, 0.3).
domain_priors:theater_ratio(dignified_death__relational_autonomy, 0.38).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(dignified_death__relational_autonomy, extractiveness, 0.34).
narrative_ontology:constraint_metric(dignified_death__relational_autonomy, suppression_requirement, 0.3).
narrative_ontology:constraint_metric(dignified_death__relational_autonomy, theater_ratio, 0.38).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(dignified_death__relational_autonomy, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(dignified_death__relational_autonomy, resistance, 0.3).

% --- Constraint claim ---
narrative_ontology:constraint_claim(dignified_death__relational_autonomy, rope).
narrative_ontology:human_readable(dignified_death__relational_autonomy, "Relational Autonomy Triad for End-of-Life Decisions").
narrative_ontology:topic_domain(dignified_death__relational_autonomy, "bioethics/medical_law/political_philosophy").

domain_priors:requires_active_enforcement(dignified_death__relational_autonomy).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(dignified_death__relational_autonomy, '8b5d09c9-dd95-498b-a35c-fc27bda81a57').
narrative_ontology:cs_kernel_codification('8b5d09c9-dd95-498b-a35c-fc27bda81a57', formalized).
narrative_ontology:cs_authority_grounding('8b5d09c9-dd95-498b-a35c-fc27bda81a57', practice).
narrative_ontology:cs_interpretation_layer_present('8b5d09c9-dd95-498b-a35c-fc27bda81a57').
narrative_ontology:cs_reading_relation('8b5d09c9-dd95-498b-a35c-fc27bda81a57', dignified_death__autonomy_primary, coexists_with).
narrative_ontology:cs_reading_relation('8b5d09c9-dd95-498b-a35c-fc27bda81a57', dignified_death__sanctity_primary, influences).
narrative_ontology:cs_axiom('8b5d09c9-dd95-498b-a35c-fc27bda81a57', foundational, relational_dignity_constituted_through_care).
narrative_ontology:cs_axiom_status(relational_dignity_constituted_through_care, holdable).
narrative_ontology:cs_axiom_grounding('8b5d09c9-dd95-498b-a35c-fc27bda81a57', relational_dignity_constituted_through_care, deontological).
narrative_ontology:cs_axiom('8b5d09c9-dd95-498b-a35c-fc27bda81a57', secondary, procedural_safeguards_confer_decision_legitimacy).
narrative_ontology:cs_axiom_status(procedural_safeguards_confer_decision_legitimacy, holdable).
narrative_ontology:cs_axiom_grounding('8b5d09c9-dd95-498b-a35c-fc27bda81a57', procedural_safeguards_confer_decision_legitimacy, conventional).
narrative_ontology:cs_reference_frame('8b5d09c9-dd95-498b-a35c-fc27bda81a57', supported_relational_deliberation).
narrative_ontology:cs_drift_state('8b5d09c9-dd95-498b-a35c-fc27bda81a57', contemporary_documented_practice, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('8b5d09c9-dd95-498b-a35c-fc27bda81a57', '').
narrative_ontology:cs_kernel_id(dignified_death__relational_autonomy, dignified_death).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(dignified_death__relational_autonomy, supported_patients).
narrative_ontology:constraint_beneficiary(dignified_death__relational_autonomy, family_surrogates).
narrative_ontology:constraint_beneficiary(dignified_death__relational_autonomy, palliative_clinicians).
narrative_ontology:constraint_victim(dignified_death__relational_autonomy, patients_whose_wishes_are_subordinated).
narrative_ontology:constraint_victim(dignified_death__relational_autonomy, unbefriended_patients).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(dignified_death__relational_autonomy, family_surrogates).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% People at the end of life whose capacity fluctuates and who have someone willing to sit with them in the decision. They are the subject of the process: clinicians assess them, family speaks with and sometimes for them, and the plan is written down. They can refuse specific treatments, but the deliberation continues around them, and their own voice is one input in a record that others compose.
narrative_ontology:constraint_stakeholder(dignified_death__relational_autonomy, supported_patients, beneficiary,
    powerless, immediate, constrained, local).

% Intimate caregivers who hold legal authority when the patient cannot decide. The process gives them standing, support, and a documented role; it also loads them with substituted judgment, guilt, and family conflict, and asks them to defend the decision afterward. Declining the role is formally possible and practically closed, because it would mean withdrawing at the moment of maximum need.
narrative_ontology:constraint_stakeholder(dignified_death__relational_autonomy, family_surrogates, beneficiary,
    moderate, biographical, constrained, local).
narrative_ontology:stakeholder_secondary_role(dignified_death__relational_autonomy, family_surrogates, payer).

% The professional group that assesses capacity, frames the options, convenes the family meeting, and documents the deliberation. They hold the technical knowledge and the agenda, share moral responsibility with the family, and remain legally exposed if the process is judged inadequate. They can hand a case to a colleague or an ethics committee, but they cannot exit the regulatory framework they practice inside.
narrative_ontology:constraint_stakeholder(dignified_death__relational_autonomy, palliative_clinicians, agenda_setter,
    organized, biographical, constrained, regional).

% Patients who stated a preference, in an advance directive or in earlier conversation, that the family-clinician consensus sets aside as unrealistic, outdated, or not what the patient would want now. The override is recorded as careful deliberation, which makes it hard to contest. They can request an ethics consult or go to court, but the process itself is the authority they would be appealing to.
narrative_ontology:constraint_stakeholder(dignified_death__relational_autonomy, patients_whose_wishes_are_subordinated, payer,
    powerless, immediate, constrained, local).

% Patients with no available surrogate. There is no relation for the relational model to deliberate with, so decisions default to clinicians and committees, and the patient is discussed rather than included. They cannot participate in the process and cannot exit it; the safeguards run entirely on their behalf and without them.
narrative_ontology:constraint_stakeholder(dignified_death__relational_autonomy, unbefriended_patients, payer,
    powerless, immediate, trapped, local).
narrative_ontology:stakeholder_secondary_role(dignified_death__relational_autonomy, unbefriended_patients, excluded).

% A committee convened when the triad disagrees or the plan is contested. It interprets the procedural standard, hears the parties, and recommends a course; the recommendation shapes what the institution will permit. Members are appointed by the institution, and the committee's own record becomes part of the justification for whatever is decided.
narrative_ontology:constraint_stakeholder(dignified_death__relational_autonomy, hospital_ethics_committee, agenda_setter,
    organized, generational, constrained, local).

% The office that translates statutes and case law into documentation requirements and reviews difficult cases for liability exposure. It can slow, reshape, or block a plan that is clinically agreed. Its mandate is the institution's defensibility, and the paperwork it requires is the visible form the safeguards take at the bedside.
narrative_ontology:constraint_stakeholder(dignified_death__relational_autonomy, hospital_risk_management_office, agenda_setter,
    institutional, generational, constrained, national).

% Organizations that contest how quality-of-life judgments enter under the cover of family consensus and clinical recommendation. They are rarely at the bedside; they work through testimony, litigation, and public comment. They argue that the relational process can launder ableist assumptions, and they hold no formal seat in any individual deliberation.
narrative_ontology:constraint_stakeholder(dignified_death__relational_autonomy, disability_advocacy_coalition, excluded,
    organized, generational, mobile, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(dignified_death__relational_autonomy, diffuse).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Solves a real collective-action problem: when a patient cannot decide alone and no party holds both the values and the knowledge needed, the triad aligns information, values, and legal authority and produces a documented, reviewable decision that someone can act on.
% TRANSFER_FUNCTION: Moves decision authority, moral responsibility, and information among patient, family, and clinicians; moves the burden of the decision onto the surrogate; moves the burden of justification onto the clinical record; and moves legitimacy from the patient's will to the process.
% ABSENT_VOICES: Unbefriended patients have no one in the room; patients whose prior statements are overridden appear mostly as documents; disability advocates argue that quality-of-life judgments enter under the cover of consensus but are rarely seated at the table; dissenting family members are often outvoted by the family's chosen spokesperson.
% DISAPPEARANCE_RATIONALE: Without the triad and its safeguards, end-of-life decisions revert to unilateral clinician judgment or adversarial litigation. Families lose mediation and standing; clinicians lose shared responsibility and legal cover; patients with fluctuating capacity lose supported deliberation; some patients whose wishes are currently overridden would gain unilateral authority, and some who are currently protected would lose it.
% FOUNDING_PROBLEM: Bedside decision-making was paternalistic: clinicians decided behind closed doors, families were informed rather than consulted, and patients with diminished capacity had no voice. Autonomy reforms corrected the first problem and exposed a second: an isolated consent model leaves incapacitated patients with no decision-maker and leaves families and clinicians carrying an unshared, unaccountable burden.
% FOUNDING_PROBLEM_CORROBORATION: Empirical research on surrogate decision burden, ethics consultation records, and the persistence of family-clinician conflict attest the second problem from outside the benefiting parties. Disability advocacy organizations attest that the process can itself become the harm. The patients whose statements are overridden are the weakest corroborators, because their attestation is filtered through the record the process writes.
narrative_ontology:disappearance_verdict(dignified_death__relational_autonomy, world_rearranges).
narrative_ontology:founding_problem_status(dignified_death__relational_autonomy, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(dignified_death__relational_autonomy, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(dignified_death__relational_autonomy, 'none', 1).
narrative_ontology:epsilon_provenance(dignified_death__relational_autonomy, 0.34, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(dignified_death__relational_autonomy_tests).
:- end_tests(dignified_death__relational_autonomy_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.34): the process imposes real costs (authority dilution, emotional labor, delay, documentation) while delivering real support. Suppression is 0.30: the constraint is procedural rather than coercive, but capacity determinations and surrogate authority can override a patient's stated choice, and unbefriended patients face decisions made entirely without them. Theater ratio is 0.38 and rising: some safeguards function (mediation, convened deliberation, review of disputes), while some documentation exists to justify decisions already made and to protect the institution. Accessibility collapse is 0.45: a capable patient can refuse treatment or leave against advice, and families can go to court, but once inside the process the exits are narrow and costly. Resistance is 0.30: patients, dissenting families, disability advocates, and burdened clinicians push back without threatening the framework. The measurement series run on one shared grid (T=0,10,20,30,40,50) so each metric is authored at every observed time point; the final points reproduce the base-property values. The suppression series tracks the growth of the procedural apparatus rather than a change in coercive intent. The claim and the metrics are independent: the authored victim seats give the engine extraction signal even where the reading's structure is coordinative.
 *
 * PERSPECTIVAL GAP:
 *   The seats should compute differently. The supported patient and the family surrogate experience the process as care with costs; the patient whose wishes are subordinated and the unbefriended patient experience the same process as extraction with a justification layer. Clinicians and committees administer it and also bear its burdens, so they sit nearer the middle, and the institution is the seat that converts the process into legitimacy. The authored claim does not adjudicate among these: the engine computes per-seat classification from the structural data.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are declared where the process genuinely subsidizes the agent: supported patients, family surrogates (authority plus burden, so a mixed rather than full-beneficiary seat), and palliative clinicians (shared responsibility at real cost). Victims are declared where the process imposes costs the agent does not control: patients whose prior statements are overridden, and unbefriended patients, who also have the least exit, which should push them toward the target end. The procedural seats (ethics committee, risk management) are declared as agenda setters rather than beneficiaries: they administer the constraint and convert it into institutional legitimacy. The gain flow is authored as diffuse because no single seat converts the extraction into a concentrated surplus; it is consumed as procedural overhead and distributed legitimacy while each participant receives a partial offset.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem of the relational reading, supported decisions for patients who cannot decide alone, is still live, which is what separates it from an atrophied procedure. The mandatrophy risk is that the safeguards outlive their function and become a documentation ritual. The test is whether ethics consultation changes plans or ratifies them, and whether the record serves the patient or the institution. The classification apparatus matters here because a relational process whose deliberation has atrophied while its paperwork persists would settle into inertial maintenance rather than coordination; the theater ratio and the safeguard_function_vs_theater omega are the instruments for detecting that, while the victim declarations keep the process from being scored as pure coordination on the strength of its stated purpose.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_provenance,
    'This constraint is one reading of the dignified_death kernel; where does its structural commitment diverge from the sibling readings?',
    'Compare axiom sets and reading relations across the kernel family: the readings differ on the location of decision authority (individual will, distributed process, or transcendent limit) and on the permissibility of hastening death.',
    'If the kernel''s contested element is primarily the permissibility of hastening death, this reading coexists with both siblings; if it is the location of authority, relational autonomy structurally displaces the individual-final-authority premise.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_provenance, conceptual, 'Committer-axis location of the relational_autonomy reading within the dignified_death kernel.').

omega_variable(
    relational_deliberation_vs_family_capture,
    'Does the triad operate as genuine shared deliberation, or does the family-clinician coalition override the patient''s stated wishes while citing relational context?',
    'Compare the patient''s own recorded statements against the decision that emerges; post-decision interviews with patients and surrogates; audit how often stated preferences are reversed in the name of consensus.',
    'If capture dominates, the constraint is extractive rather than coordinative and the effective victim set expands to most patients with families.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(relational_deliberation_vs_family_capture, empirical, 'Whether the relational process is deliberation or family capture.').

omega_variable(
    safeguard_function_vs_theater,
    'Do the procedural safeguards protect the patient, or do they mainly produce institutional legitimacy?',
    'Compare ethics-consulted and non-consulted cases matched for severity; measure how often consultation changes the plan rather than ratifying it; examine whether the documentation predates or follows the decision.',
    'High theater would mean the coordination function is partly performance and the safeguard layer is closer to inertial maintenance than to protection.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(safeguard_function_vs_theater, empirical, 'Whether the safeguards function or perform.').

omega_variable(
    suppression_mechanism_ambiguity,
    'Is the pressure on the patient structural (surrogate statutes, capacity determinations) or internalized (the patient adopts the family''s preferences to preserve the relationship)?',
    'Private elicitation of the patient''s own view before and after family meetings; comparison of advance directives with bedside statements.',
    'If internalized, the measured suppression understates what the patient carries, and effective extraction is higher than the structural read.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_ambiguity, empirical, 'Structural vs internalized suppression in relational deliberation.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(dignified_death__relational_autonomy, 0, 50).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(dign_tr_t0, dignified_death__relational_autonomy, theater_ratio, 0, 0.18).
narrative_ontology:measurement(dign_tr_t10, dignified_death__relational_autonomy, theater_ratio, 10, 0.22).
narrative_ontology:measurement(dign_tr_t20, dignified_death__relational_autonomy, theater_ratio, 20, 0.26).
narrative_ontology:measurement(dign_tr_t30, dignified_death__relational_autonomy, theater_ratio, 30, 0.31).
narrative_ontology:measurement(dign_tr_t40, dignified_death__relational_autonomy, theater_ratio, 40, 0.35).
narrative_ontology:measurement(dign_tr_t50, dignified_death__relational_autonomy, theater_ratio, 50, 0.38).

% Extraction over time
narrative_ontology:measurement(dign_be_t0, dignified_death__relational_autonomy, base_extractiveness, 0, 0.2).
narrative_ontology:measurement(dign_be_t10, dignified_death__relational_autonomy, base_extractiveness, 10, 0.23).
narrative_ontology:measurement(dign_be_t20, dignified_death__relational_autonomy, base_extractiveness, 20, 0.26).
narrative_ontology:measurement(dign_be_t30, dignified_death__relational_autonomy, base_extractiveness, 30, 0.29).
narrative_ontology:measurement(dign_be_t40, dignified_death__relational_autonomy, base_extractiveness, 40, 0.32).
narrative_ontology:measurement(dign_be_t50, dignified_death__relational_autonomy, base_extractiveness, 50, 0.34).

% Suppression requirement over time
narrative_ontology:measurement(dign_su_t0, dignified_death__relational_autonomy, suppression_requirement, 0, 0.15).
narrative_ontology:measurement(dign_su_t10, dignified_death__relational_autonomy, suppression_requirement, 10, 0.18).
narrative_ontology:measurement(dign_su_t20, dignified_death__relational_autonomy, suppression_requirement, 20, 0.21).
narrative_ontology:measurement(dign_su_t30, dignified_death__relational_autonomy, suppression_requirement, 30, 0.24).
narrative_ontology:measurement(dign_su_t40, dignified_death__relational_autonomy, suppression_requirement, 40, 0.27).
narrative_ontology:measurement(dign_su_t50, dignified_death__relational_autonomy, suppression_requirement, 50, 0.3).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(dignified_death__relational_autonomy, enforcement_mechanism).
narrative_ontology:affects_constraint(dignified_death__relational_autonomy, dignified_death__autonomy_primary).
narrative_ontology:affects_constraint(dignified_death__relational_autonomy, dignified_death__sanctity_primary).

% DUAL FORMULATION NOTE:
% The dignified_death kernel is decomposed into three readings: autonomy_primary (self-determination), relational_autonomy (this story: distributed authority with procedural safeguards), and sanctity_primary (intrinsic value of life). Each reading has its own extractiveness, victim set, and stakeholders; they are linked as a family rather than averaged into one constraint.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

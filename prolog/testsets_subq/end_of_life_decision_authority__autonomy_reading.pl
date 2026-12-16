% ============================================================================
% CONSTRAINT STORY: end_of_life_decision_authority__autonomy_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-15
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_end_of_life_decision_authority__autonomy_reading, []).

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
 *   constraint_id: end_of_life_decision_authority__autonomy_reading
 *   human_readable: Sovereign Authority Over One's Own Death (Autonomy Reading)
 *   domain: medical ethics / bioethics / end-of-life policy
 *
 * SUMMARY:
 *   This constraint is the autonomy reading of end-of-life decision
 *   authority: the competent person is the sovereign over the timing and
 *   manner of death, and the legal-medical apparatus is judged by whether it
 *   serves or obstructs that sovereignty. The apparatus is real and
 *   consequential: statutes set eligibility, clinicians certify prognosis and
 *   capacity, institutions decide whether to participate, and objecting
 *   providers may refuse. From this seat the costs of protection fall on the
 *   dying, whose remaining life is consumed by waiting periods and
 *   assessments while authority, liability protection, and standing accrue to
 *   those who administer the process. The victim set is therefore populated
 *   by people whose suffering is prolonged when access is denied or delayed,
 *   and healthcare professionals appear as facilitators whose gatekeeping is
 *   a structural inheritance rather than a moral office. The risk of abuse is
 *   treated as a regulatory problem borne outside the patient rather than as
 *   a reason to withhold the patient's authority.
 *
 * KEY AGENTS:
 *   - suffering_patients_denied_access: primary target (powerless/trapped) - bears prolonged suffering while awaiting, searching, or being denied access
 *   - family_caregivers: secondary target (moderate/constrained) - carries care work and witness; no authority, exposure if they assist
 *   - attending_clinicians: gatekeeper and beneficiary (organized/constrained) - certifies eligibility; holds legal protection and professional standing
 *   - healthcare_institutions: institutional agenda setter and beneficiary (institutional/mobile) - sets participation policy, can veto access, captures authority
 *   - conscience_objecting_providers: beneficiary (organized/mobile) - may refuse at no cost while the patient absorbs the delay
 *   - state_regulatory_authorities: agenda setter (institutional/constrained) - writes eligibility, capacity, and reporting rules
 *   - patients_lacking_decisional_capacity: excluded (powerless/trapped) - cannot speak; surrogates and clinicians decide
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(end_of_life_decision_authority__autonomy_reading, 0.66).
domain_priors:suppression_score(end_of_life_decision_authority__autonomy_reading, 0.58).
domain_priors:theater_ratio(end_of_life_decision_authority__autonomy_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(end_of_life_decision_authority__autonomy_reading, extractiveness, 0.66).
narrative_ontology:constraint_metric(end_of_life_decision_authority__autonomy_reading, suppression_requirement, 0.58).
narrative_ontology:constraint_metric(end_of_life_decision_authority__autonomy_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(end_of_life_decision_authority__autonomy_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(end_of_life_decision_authority__autonomy_reading, resistance, 0.48).

% --- Constraint claim ---
narrative_ontology:constraint_claim(end_of_life_decision_authority__autonomy_reading, tangled_rope).
narrative_ontology:human_readable(end_of_life_decision_authority__autonomy_reading, "Sovereign Authority Over One's Own Death (Autonomy Reading)").
narrative_ontology:topic_domain(end_of_life_decision_authority__autonomy_reading, "medical ethics / bioethics / end-of-life policy").

domain_priors:requires_active_enforcement(end_of_life_decision_authority__autonomy_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(end_of_life_decision_authority__autonomy_reading, 'ff235a1f-7993-4c87-a7ca-050ac9864e1f').
narrative_ontology:cs_kernel_codification('ff235a1f-7993-4c87-a7ca-050ac9864e1f', formalized).
narrative_ontology:cs_authority_grounding('ff235a1f-7993-4c87-a7ca-050ac9864e1f', extraction).
narrative_ontology:cs_interpretation_layer_present('ff235a1f-7993-4c87-a7ca-050ac9864e1f').
narrative_ontology:cs_reading_relation('ff235a1f-7993-4c87-a7ca-050ac9864e1f', end_of_life_decision_authority__sanctity_reading, forecloses).
narrative_ontology:cs_reading_relation('ff235a1f-7993-4c87-a7ca-050ac9864e1f', end_of_life_decision_authority__vulnerability_protection_reading, influences).
narrative_ontology:cs_axiom('ff235a1f-7993-4c87-a7ca-050ac9864e1f', foundational, competent_person_sovereign_over_timing_of_death).
narrative_ontology:cs_axiom_status(competent_person_sovereign_over_timing_of_death, holdable).
narrative_ontology:cs_axiom_grounding('ff235a1f-7993-4c87-a7ca-050ac9864e1f', competent_person_sovereign_over_timing_of_death, deontological).
narrative_ontology:cs_axiom('ff235a1f-7993-4c87-a7ca-050ac9864e1f', secondary, protective_gates_must_justify_the_suffering_they_impose).
narrative_ontology:cs_axiom_status(protective_gates_must_justify_the_suffering_they_impose, holdable).
narrative_ontology:cs_axiom_grounding('ff235a1f-7993-4c87-a7ca-050ac9864e1f', protective_gates_must_justify_the_suffering_they_impose, instrumental).
narrative_ontology:cs_reference_frame('ff235a1f-7993-4c87-a7ca-050ac9864e1f', sovereign_self_determination_over_death).
narrative_ontology:cs_drift_state('ff235a1f-7993-4c87-a7ca-050ac9864e1f', contemporary_medicalized_dying, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('ff235a1f-7993-4c87-a7ca-050ac9864e1f', '').
narrative_ontology:cs_kernel_id(end_of_life_decision_authority__autonomy_reading, end_of_life_decision_authority).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(end_of_life_decision_authority__autonomy_reading, attending_clinicians).
narrative_ontology:constraint_beneficiary(end_of_life_decision_authority__autonomy_reading, healthcare_institutions).
narrative_ontology:constraint_beneficiary(end_of_life_decision_authority__autonomy_reading, conscience_objecting_providers).
narrative_ontology:constraint_victim(end_of_life_decision_authority__autonomy_reading, suffering_patients_denied_access).
narrative_ontology:constraint_victim(end_of_life_decision_authority__autonomy_reading, family_caregivers).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Competent adults with a terminal diagnosis or irremediable suffering who ask for help hastening death and cannot obtain it: outside a permissive jurisdiction, without a participating provider, judged to lack capacity, or dead before a waiting period ends. They bear the suffering of the interval plus the costs of travel, secrecy, or an unaided attempt. Their exits are to endure, stop eating and drinking, travel, or act outside the law.
narrative_ontology:constraint_stakeholder(end_of_life_decision_authority__autonomy_reading, suffering_patients_denied_access, payer,
    powerless, immediate, trapped, national).

% Partners and adult children who provide care through the final illness, watch the suffering the request was meant to end, and absorb the practical work of finding providers and institutions. The arrangement gives them no authority and exposes them to investigation if they assist. Their exit is limited by the relationship itself.
narrative_ontology:constraint_stakeholder(end_of_life_decision_authority__autonomy_reading, family_caregivers, payer,
    moderate, biographical, constrained, local).

% Physicians and advanced practice clinicians who certify prognosis, judge capacity, counsel patients, and decide whether to write the prescription. Their judgment opens or closes access; participation brings legal protection and professional standing, and objection lets them decline while the patient must find someone else. They carry liability exposure, documentation burden, and moral risk.
narrative_ontology:constraint_stakeholder(end_of_life_decision_authority__autonomy_reading, attending_clinicians, agenda_setter,
    organized, biographical, constrained, local).
narrative_ontology:stakeholder_secondary_role(end_of_life_decision_authority__autonomy_reading, attending_clinicians, beneficiary).

% Hospitals, hospices, and health systems whose policies decide whether aid in dying is offered on their premises. They can prohibit participation outright and define the administrative process; the arrangement spares them the patient's suffering while entrenching their control over access. Opting out costs them nothing.
narrative_ontology:constraint_stakeholder(end_of_life_decision_authority__autonomy_reading, healthcare_institutions, agenda_setter,
    institutional, generational, mobile, national).
narrative_ontology:stakeholder_secondary_role(end_of_life_decision_authority__autonomy_reading, healthcare_institutions, beneficiary).

% Clinicians, pharmacists, and religiously affiliated facilities that refuse to participate on moral grounds. They keep their standing and their moral satisfaction while the patient absorbs the delay and the search for another provider; where no duty to refer exists, refusal costs them nothing.
narrative_ontology:constraint_stakeholder(end_of_life_decision_authority__autonomy_reading, conscience_objecting_providers, beneficiary,
    organized, biographical, mobile, national).

% Legislatures, medical boards, and courts that write eligibility criteria, capacity standards, waiting periods, and reporting rules. They set the terms patients and clinicians act under and can tighten or loosen them, while facing organized pressure from both directions.
narrative_ontology:constraint_stakeholder(end_of_life_decision_authority__autonomy_reading, state_regulatory_authorities, agenda_setter,
    institutional, generational, constrained, national).

% People who cannot speak in the process because of dementia, delirium, or injury, and whose end-of-life wishes are carried by advance directives, surrogates, and clinicians. Their own account of their suffering has no seat at the table, and they cannot exit the process that decides for them.
narrative_ontology:constraint_stakeholder(end_of_life_decision_authority__autonomy_reading, patients_lacking_decisional_capacity, excluded,
    powerless, immediate, trapped, local).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(end_of_life_decision_authority__autonomy_reading, healthcare_institutions).
narrative_ontology:fixing_cost_class(end_of_life_decision_authority__autonomy_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Adjudicates irreversible, high-stakes decisions at the end of life: establishing who is competent, whether a request is voluntary and informed, what the prognosis is, and providing a lawful process and legal protection for patients and the clinicians who act with them.
% TRANSFER_FUNCTION: Moves decisional authority over the timing of death between patients, clinicians, institutions, and the state, and with it the suffering of the interval, the liability exposure, and the professional and institutional standing that comes from controlling access.
% ABSENT_VOICES: The excluded seat is held by patients lacking decisional capacity: they would object to decisions made in their name but cannot enter the conversation. Also unrepresented in the clinical encounter are dying people in jurisdictions where the practice remains criminal and patients without a participating provider; they bear the same suffering without any legal channel.
% DISAPPEARANCE_RATIONALE: If the authority structure vanished overnight, decisions would not stop; they would migrate to informal channels such as family discretion, terminal sedation, stopping food and fluids, or undisclosed hastening. Legal protections for patients and clinicians would disappear and the risk of both unauthorized killing and untreated suffering would rise, so the world would rearrange rather than stay the same.
% FOUNDING_PROBLEM: Dying patients had no recognized authority to shape the timing and manner of their deaths, and clinicians had no lawful path to honor a competent request to hasten death; decisions were made informally by families and doctors while patients bore the consequences.
% FOUNDING_PROBLEM_CORROBORATION: Patient and family testimony, litigation records, and hospice clinicians outside the gatekeeping institutions attest that the founding problem persists as denial and delay. Administering institutions and medical boards attest that it has been addressed by palliative care and by the safeguards they operate. No beneficiary party corroborates the persistence claim.
narrative_ontology:disappearance_verdict(end_of_life_decision_authority__autonomy_reading, world_rearranges).
narrative_ontology:founding_problem_status(end_of_life_decision_authority__autonomy_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(end_of_life_decision_authority__autonomy_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(end_of_life_decision_authority__autonomy_reading, 'none', 1).
narrative_ontology:epsilon_provenance(end_of_life_decision_authority__autonomy_reading, 0.66, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(end_of_life_decision_authority__autonomy_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(end_of_life_decision_authority__autonomy_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(end_of_life_decision_authority__autonomy_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The metrics are authored independently of the tangled_rope claim. Extractiveness is high (0.66) because the costs of protection are transferred to the dying: waiting periods consume the patient's remaining life, capacity judgments can override stated wishes, prognosis limits exclude whole classes of suffering, and institutional vetoes can close access entirely. It is not near 1.0 because lawful access is real and expanding. Suppression (0.58) reflects criminal prohibition in many jurisdictions, the absence of any duty to provide or refer, and the practical scarcity of participating providers; it sits below a total ban because treatment refusal and stopping food and fluids remain available exits. Theater (0.42) is the share of safeguard activity with weak evidence of detecting coercion while still consuming the patient's time. Accessibility collapse (0.45) and resistance (0.48) reflect that alternatives persist at a cost and that patients, families, and litigants actively push back. The temporal series runs on one shared grid: every metric is authored at every point, and the final values match the base properties. The cs_structure records this reading's diagnosis that the authority adjudicating the kernel is extraction-grounded: the apparatus preserves its interpretive role by absorbing autonomy claims into procedural safeguards, with clinicians, ethics committees, and courts forming the interpretation layer that keeps the kernel from appearing to be revised.
 *
 * PERSPECTIVAL GAP:
 *   From the patient seat the same statute reads as enforced denial: a rule that consumes the remaining life and closes exits. From the institution seat it reads as ordinary governance: a policy that limits liability and protects vulnerable people. From the clinician seat it is a liability and moral dilemma managed by protocol. The seats stand in opposite relationships to the same transfer, so the engine should compute divergent types from the same structural data; the authored claim does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   The patient seat is the full target: it pays the suffering of the interval, has trapped exits, and receives no authority from the process. Family caregivers are secondary targets: they pay care work and witness with constrained exit. Attending clinicians are mixed: gatekeeping authority and legal protection on the beneficiary side, liability and moral burden on the payer side, which the constrained exit encodes. Healthcare institutions and conscience-objecting providers sit near the beneficiary end: they collect authority, standing, or moral satisfaction without bearing the patient's cost. State regulators are agenda setters who neither pay the suffering nor capture its gains; their d is near symmetric.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem is no lawful authority for the dying. In permissive jurisdictions it is partly solved while the apparatus persists and thickens; elsewhere it is untouched. Declaring the status contested is the honest position: the parties dispute whether the remaining restrictions are the solution or the continuation of the problem. If the founding problem were ever declared dead while the world still rearranges around the constraint, that combination is the signature of an apparatus surviving its mandate, and the R5 mismatch check exists to catch it. The tangled_rope claim keeps the genuine coordination in view and prevents the analysis from collapsing into pure-extraction labeling; the extraction and suppression metrics prevent it from collapsing into pure-coordination labeling.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_locus_autonomy,
    'This constraint is the autonomy reading of kernel end_of_life_decision_authority: where is the disagreement with the sibling readings located, and what would they change structurally? The sanctity reading relocates the protected interest from the patient''s will to life itself, which would remove suffering-prolonged patients from the victim set and cast professionals as moral gatekeepers rather than facilitators. The vulnerability-protection reading distributes authority across institutional checkpoints, which would make those checkpoints protections rather than extractors and keep the patient''s will as one input among several.',
    'Compare the three readings'' stories on the same kernel: their beneficiary and victim sets, their authority_grounding, and the roles assigned to clinicians and institutions.',
    'If the kernel is best read as a locus of will, the standing arrangement''s gatekeeping is extraction; if best read as a locus of life''s intrinsic value, the same gates are duties; if best read as distributed protection, the gates are coordination. The classification of the same legal apparatus flips across readings.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_locus_autonomy, conceptual, 'Where the autonomy reading locates the kernel disagreement and what sibling readings would change structurally.').

omega_variable(
    capacity_assessment_neutrality,
    'Do capacity and prognosis assessments function as neutral safeguards, or do they override competent patients'' stated wishes?',
    'Prospective concordance studies between standardized capacity instruments and treating-clinician judgments, disaggregated by depression, demoralization, and disability status.',
    'If assessments systematically override competence, the arrangement''s extraction is higher than its defenders claim, the theater ratio rises, and the victim set expands to patients judged incapacitated.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(capacity_assessment_neutrality, empirical, 'Whether capacity gates protect or override the patient''s will.').

omega_variable(
    coercion_prevalence,
    'How common is coercion or family pressure behind requests for hastened death?',
    'Post-hoc confidential case review in permissive jurisdictions, with family interviews and financial-abuse screening.',
    'If coercion is rare, the justification for the gates weakens and the extraction reading strengthens; if it is common, the gates are load-bearing coordination and externalizing the risk to regulatory monitoring is unsafe.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(coercion_prevalence, empirical, 'The empirical base of the protection-versus-extraction dispute.').

omega_variable(
    slippery_slope_risk_bearing,
    'Who bears the risk that eligibility expands beyond competent, terminally ill adults?',
    'Longitudinal review of statutory eligibility changes and of non-terminal cases across jurisdictions, compared against the autonomy reading''s externalized monitoring model.',
    'If expansion is documented, the claim that the risk is externalized to regulatory processes fails and the arrangement shifts toward a snare for vulnerable classes; if expansion is not documented, the protection gates look more like theater.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(slippery_slope_risk_bearing, preference, 'Whether slippery-slope risk is borne by the patient, the regulatory process, or vulnerable classes.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(end_of_life_decision_authority__autonomy_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(end__tr_t0, end_of_life_decision_authority__autonomy_reading, theater_ratio, 0, 0.3).
narrative_ontology:measurement(end__tr_t5, end_of_life_decision_authority__autonomy_reading, theater_ratio, 5, 0.32).
narrative_ontology:measurement(end__tr_t10, end_of_life_decision_authority__autonomy_reading, theater_ratio, 10, 0.35).
narrative_ontology:measurement(end__tr_t15, end_of_life_decision_authority__autonomy_reading, theater_ratio, 15, 0.37).
narrative_ontology:measurement(end__tr_t20, end_of_life_decision_authority__autonomy_reading, theater_ratio, 20, 0.4).
narrative_ontology:measurement(end__tr_t25, end_of_life_decision_authority__autonomy_reading, theater_ratio, 25, 0.41).
narrative_ontology:measurement(end__tr_t30, end_of_life_decision_authority__autonomy_reading, theater_ratio, 30, 0.42).

% Extraction over time
narrative_ontology:measurement(end__be_t0, end_of_life_decision_authority__autonomy_reading, base_extractiveness, 0, 0.82).
narrative_ontology:measurement(end__be_t5, end_of_life_decision_authority__autonomy_reading, base_extractiveness, 5, 0.78).
narrative_ontology:measurement(end__be_t10, end_of_life_decision_authority__autonomy_reading, base_extractiveness, 10, 0.74).
narrative_ontology:measurement(end__be_t15, end_of_life_decision_authority__autonomy_reading, base_extractiveness, 15, 0.72).
narrative_ontology:measurement(end__be_t20, end_of_life_decision_authority__autonomy_reading, base_extractiveness, 20, 0.7).
narrative_ontology:measurement(end__be_t25, end_of_life_decision_authority__autonomy_reading, base_extractiveness, 25, 0.68).
narrative_ontology:measurement(end__be_t30, end_of_life_decision_authority__autonomy_reading, base_extractiveness, 30, 0.66).

% Suppression requirement over time
narrative_ontology:measurement(end__su_t0, end_of_life_decision_authority__autonomy_reading, suppression_requirement, 0, 0.88).
narrative_ontology:measurement(end__su_t5, end_of_life_decision_authority__autonomy_reading, suppression_requirement, 5, 0.82).
narrative_ontology:measurement(end__su_t10, end_of_life_decision_authority__autonomy_reading, suppression_requirement, 10, 0.75).
narrative_ontology:measurement(end__su_t15, end_of_life_decision_authority__autonomy_reading, suppression_requirement, 15, 0.7).
narrative_ontology:measurement(end__su_t20, end_of_life_decision_authority__autonomy_reading, suppression_requirement, 20, 0.65).
narrative_ontology:measurement(end__su_t25, end_of_life_decision_authority__autonomy_reading, suppression_requirement, 25, 0.62).
narrative_ontology:measurement(end__su_t30, end_of_life_decision_authority__autonomy_reading, suppression_requirement, 30, 0.58).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(end_of_life_decision_authority__autonomy_reading, enforcement_mechanism).

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

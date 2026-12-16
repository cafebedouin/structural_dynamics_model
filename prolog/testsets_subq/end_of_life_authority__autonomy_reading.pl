% ============================================================================
% CONSTRAINT STORY: end_of_life_authority__autonomy_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-28
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_end_of_life_authority__autonomy_reading, []).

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
 *   constraint_id: end_of_life_authority__autonomy_reading
 *   human_readable: End-of-Life Authority (Autonomy Reading): Control of the Circumstances and Timing of Death
 *   domain: medical ethics/bioethics/end-of-life policy
 *
 * SUMMARY:
 *   This story is the autonomy reading of end-of-life authority, authored
 *   over the standing arrangement under contest: the medical-legal regime
 *   that decides who may control the circumstances and timing of death. From
 *   this reading's seat, competent adults facing unbearable suffering are
 *   denied authority over their own dying by a structure that presents its
 *   restrictions as protection. The regime is not pure extraction: it
 *   verifies voluntariness, screens for coercion by heirs or exhausted
 *   caregivers, and gives clinicians a shared rule to act under. But the same
 *   structure concentrates decision authority in clinicians, hospitals,
 *   doctrinal institutions, and regulators, and it moves the cost of that
 *   authority onto patients as prolonged suffering. The interval 0-30 maps to
 *   1994-2024 at one unit per year, spanning the first US assisted-dying law,
 *   the Dutch legalization, and the wave of legalization in Canada,
 *   Australia, and Europe; that is why extractiveness and suppression decline
 *   over the series while the procedural apparatus grows more performative.
 *
 * KEY AGENTS:
 *   - patients_with_unbearable_suffering: primary target (powerless/trapped) - bears prolonged suffering under the authority regime
 *   - progressive_degenerative_disease_patients: target (powerless/trapped) - loses capacity before any authorization can be used
 *   - family_caregivers: target (moderate/constrained) - bears unpaid care and moral distress without authority
 *   - attending_clinicians: gate administrator (moderate/constrained) - decides at the point of care under liability
 *   - institutional_health_systems: authority holder and beneficiary (institutional/arbitrage) - sets facility policy, holds continued-care revenue, avoids liability
 *   - religious_doctrinal_authorities: beneficiary (institutional/constrained) - enforces doctrine through medical facilities
 *   - state_medical_regulators: boundary setter (institutional/constrained) - defines legitimate prescribing
 *   - terminally_ill_incarcerated_people: excluded (powerless/trapped) - no access, no representation
 *   - bioethics_commissions_and_courts: analytical observer (analytical/analytical) - adjudicates the legal boundary
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(end_of_life_authority__autonomy_reading, 0.72).
domain_priors:suppression_score(end_of_life_authority__autonomy_reading, 0.75).
domain_priors:theater_ratio(end_of_life_authority__autonomy_reading, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(end_of_life_authority__autonomy_reading, extractiveness, 0.72).
narrative_ontology:constraint_metric(end_of_life_authority__autonomy_reading, suppression_requirement, 0.75).
narrative_ontology:constraint_metric(end_of_life_authority__autonomy_reading, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(end_of_life_authority__autonomy_reading, accessibility_collapse, 0.62).
narrative_ontology:constraint_metric(end_of_life_authority__autonomy_reading, resistance, 0.58).

% --- Constraint claim ---
narrative_ontology:constraint_claim(end_of_life_authority__autonomy_reading, tangled_rope).
narrative_ontology:human_readable(end_of_life_authority__autonomy_reading, "End-of-Life Authority (Autonomy Reading): Control of the Circumstances and Timing of Death").
narrative_ontology:topic_domain(end_of_life_authority__autonomy_reading, "medical ethics/bioethics/end-of-life policy").

domain_priors:requires_active_enforcement(end_of_life_authority__autonomy_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(end_of_life_authority__autonomy_reading, 'ca6c27e8-ad34-48b7-8bc2-cd9b6cd231d7').
narrative_ontology:cs_kernel_codification('ca6c27e8-ad34-48b7-8bc2-cd9b6cd231d7', formalized).
narrative_ontology:cs_authority_grounding('ca6c27e8-ad34-48b7-8bc2-cd9b6cd231d7', lineage).
narrative_ontology:cs_interpretation_layer_present('ca6c27e8-ad34-48b7-8bc2-cd9b6cd231d7').
narrative_ontology:cs_reading_relation('ca6c27e8-ad34-48b7-8bc2-cd9b6cd231d7', end_of_life_authority__sanctity_reading, forecloses).
narrative_ontology:cs_reading_relation('ca6c27e8-ad34-48b7-8bc2-cd9b6cd231d7', end_of_life_authority__slippery_slope_mechanism, influences).
narrative_ontology:cs_axiom('ca6c27e8-ad34-48b7-8bc2-cd9b6cd231d7', foundational, competent_patient_will_is_decisive_at_end_of_life).
narrative_ontology:cs_axiom_status(competent_patient_will_is_decisive_at_end_of_life, holdable).
narrative_ontology:cs_axiom_grounding('ca6c27e8-ad34-48b7-8bc2-cd9b6cd231d7', competent_patient_will_is_decisive_at_end_of_life, deontological).
narrative_ontology:cs_axiom('ca6c27e8-ad34-48b7-8bc2-cd9b6cd231d7', secondary, safeguards_preserve_voluntariness_under_expansion).
narrative_ontology:cs_axiom_status(safeguards_preserve_voluntariness_under_expansion, holdable).
narrative_ontology:cs_axiom_grounding('ca6c27e8-ad34-48b7-8bc2-cd9b6cd231d7', safeguards_preserve_voluntariness_under_expansion, empirically_contingent).
narrative_ontology:cs_reference_frame('ca6c27e8-ad34-48b7-8bc2-cd9b6cd231d7', capacitated_patient_self_determination).
narrative_ontology:cs_drift_state('ca6c27e8-ad34-48b7-8bc2-cd9b6cd231d7', contemporary_rights_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('ca6c27e8-ad34-48b7-8bc2-cd9b6cd231d7', '').
narrative_ontology:cs_kernel_id(end_of_life_authority__autonomy_reading, end_of_life_authority).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(end_of_life_authority__autonomy_reading, institutional_health_systems).
narrative_ontology:constraint_beneficiary(end_of_life_authority__autonomy_reading, religious_doctrinal_authorities).
narrative_ontology:constraint_victim(end_of_life_authority__autonomy_reading, patients_with_unbearable_suffering).
narrative_ontology:constraint_victim(end_of_life_authority__autonomy_reading, progressive_degenerative_disease_patients).
narrative_ontology:constraint_victim(end_of_life_authority__autonomy_reading, family_caregivers).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Adults with terminal illness or an intractable condition who want to control the timing of their death. In most jurisdictions they cannot obtain a hastened death at all; where they can, they must pass capacity assessments, waiting periods, repeated oral and written requests, witness requirements, and the willingness of clinicians and of the facility that treats them. Travel to a permissive jurisdiction costs money and support many do not have. What remains is to endure, to stop eating and drinking, to accept terminal sedation, or to act without help.
narrative_ontology:constraint_stakeholder(end_of_life_authority__autonomy_reading, patients_with_unbearable_suffering, payer,
    powerless, immediate, trapped, national).

% People whose conditions will strip them of decision capacity. Because most legal schedules require capacity at each step of a request, the ability to use any authorization disappears exactly as the suffering grows; families watch the decline continue. A few travel abroad while still able. Their loss is invisible to the gatekeeping structure, because by the time they would qualify to ask, they can no longer ask.
narrative_ontology:constraint_stakeholder(end_of_life_authority__autonomy_reading, progressive_degenerative_disease_patients, payer,
    powerless, biographical, trapped, national).

% Spouses and adult children who carry the final phase: months or years of unpaid care, nights awake, and the moral distress of watching suffering they cannot relieve. They are consulted by clinicians but rarely decide, and their voice is treated as suspect when an inheritance or their own exhaustion could be a motive. They bear the cost of the policy without holding any of its authority.
narrative_ontology:constraint_stakeholder(end_of_life_authority__autonomy_reading, family_caregivers, payer,
    moderate, biographical, constrained, local).

% Physicians and nurses who assess requests, certify prognosis and capacity, and prescribe or decline. They are the point where the rule becomes a decision, and they may refuse on conscience grounds, as many do. They carry legal exposure, professional discipline risk, and the moral weight of the outcome, while the protocols they follow are written by their institutions and boards.
narrative_ontology:constraint_stakeholder(end_of_life_authority__autonomy_reading, attending_clinicians, agenda_setter,
    moderate, biographical, constrained, national).

% Hospitals, hospice chains, and religiously affiliated systems that own the buildings where dying happens and write the policies governing whether a request can be completed on site. Some decline to participate, which relocates or blocks the request in practice. They hold authority over the process; a dying patient's continued care is a revenue stream; and their exposure to liability shapes what they permit. Where a jurisdiction is restrictive they simply operate there; where it is permissive they choose whether to participate.
narrative_ontology:constraint_stakeholder(end_of_life_authority__autonomy_reading, institutional_health_systems, agenda_setter,
    institutional, generational, arbitrage, national).
narrative_ontology:stakeholder_secondary_role(end_of_life_authority__autonomy_reading, institutional_health_systems, beneficiary).

% Churches and doctrinal bodies holding that intentionally hastening death is wrong. Their institutions run a large share of hospitals and hospices, so their teaching is enforced inside clinical facilities by people who do not share it. They collect the benefits of the arrangement as doctrinal authority over the boundary of life without paying its costs, and their own doctrine is not easily revised, which limits how they can respond when the law changes.
narrative_ontology:constraint_stakeholder(end_of_life_authority__autonomy_reading, religious_doctrinal_authorities, beneficiary,
    institutional, civilizational, constrained, global).

% Professional boards, licensing authorities, and prosecutors who define what counts as legitimate end-of-life prescribing and who can discipline or charge clinicians. They draw the line between treatment and killing, and their decisions determine whether a hastened death is recorded as a medical service or a crime.
narrative_ontology:constraint_stakeholder(end_of_life_authority__autonomy_reading, state_medical_regulators, agenda_setter,
    institutional, generational, constrained, national).

% Prisoners with terminal diagnoses, poor palliative care, and no legal access to hastened death in most places. Their requests reach clinicians through custody arrangements they do not control, and no advocacy organization carries their case. They would object if anyone brought them into the conversation.
narrative_ontology:constraint_stakeholder(end_of_life_authority__autonomy_reading, terminally_ill_incarcerated_people, excluded,
    powerless, immediate, trapped, national).

% Commissions, hospital ethics committees, and constitutional courts that hear testimony, weigh the competing claims, and set or decline to set the legal boundary. They neither pay nor collect, but their rulings determine whether a permissive or restrictive framework stands.
narrative_ontology:constraint_stakeholder(end_of_life_authority__autonomy_reading, bioethics_commissions_and_courts, observer,
    analytical, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(end_of_life_authority__autonomy_reading, institutional_health_systems).
narrative_ontology:fixing_cost_class(end_of_life_authority__autonomy_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: The arrangement solves a real collective-action problem: dying patients, families, clinicians, and institutions need one trustworthy answer to who may decide the timing of death. It verifies capacity and voluntariness, guards against coercion by heirs or exhausted caregivers, coordinates hospitals, doctors, and courts around a single rule, and lets clinicians act without each carrying the whole moral and legal risk alone.
% TRANSFER_FUNCTION: It moves authority over the timing and circumstances of death from patients to clinicians, institutions, and legal authorities, and it moves the cost of that authority onto patients as prolonged suffering and onto caregivers as unpaid care. What flows the other way is legitimacy and revenue to the institutions that administer the process.
% ABSENT_VOICES: Patients who have lost capacity, prisoners, uninsured and rural patients without palliative access, and the dying themselves cannot speak in the proceeding; disability advocates who fear pressure are present in the policy debate but not in the room where an individual request is decided. Their objection would be that a system which treats a request as evidence of pathology, or as a budget decision, is not a neutral safeguard.
% DISAPPEARANCE_RATIONALE: If the authority regime vanished overnight, hastening death would become a routine medical option available on request. Hospice and palliative economics would shift, clinicians would move from gatekeeper to provider, the coercion risks the process now manages would seek new safeguards, and patients, families, institutions, and professional bodies would all have to renegotiate their positions. Nothing about end-of-life care would stay the same.
% FOUNDING_PROBLEM: Terminal suffering had no legitimate outlet: physicians hastened death covertly and inconsistently with high-dose opioids, patients had no standing to control the manner of their dying, and vulnerable patients could be killed with no accountability. The regime was built to replace covert discretion with an accountable and safe rule.
% FOUNDING_PROBLEM_CORROBORATION: Patients' and families' testimony, court records (Cruzan, Glucksberg, Carter), the statutory reports from Oregon and the Netherlands, and palliative-care outcome data all attest parts of the founding problem. The religious doctrinal authorities who benefit from the arrangement attest that the coercion problem is unsolved; patients' groups and aid-in-dying advocates, outside the beneficiary set, attest that the suffering problem is unsolved. No source outside the beneficiary set attests that the arrangement as it stands solves both.
narrative_ontology:disappearance_verdict(end_of_life_authority__autonomy_reading, world_rearranges).
narrative_ontology:founding_problem_status(end_of_life_authority__autonomy_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(end_of_life_authority__autonomy_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(end_of_life_authority__autonomy_reading, 'none', 1).
narrative_ontology:epsilon_provenance(end_of_life_authority__autonomy_reading, 0.72, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(end_of_life_authority__autonomy_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(end_of_life_authority__autonomy_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(end_of_life_authority__autonomy_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored as descriptively true, independent of the claim. Extractiveness is 0.72 at the end of the interval: even after the legalization wave, most of the world's population has no access, and inside permissive jurisdictions the gates (capacity at each step, prognosis windows, waiting periods, facility refusal, clinician willingness) determine who succeeds. Uptake data from Oregon and the Netherlands show a small fraction of deaths, which this reading attributes to friction and residual cultural reluctance rather than to an absence of demand. Suppression is 0.75: legal prohibition, criminal liability, professional discipline, institutional refusal, and conscience objection are active forms of coercion, and they fall most heavily on people without money or advocates. Theater is 0.40: the procedural apparatus performs protection while functioning as an obstacle, and palliative-care rhetoric performs the resolution of suffering; the performance grows as the moral case for restriction weakens. Accessibility collapse is 0.62: alternatives (stopping treatment, voluntary stopping of eating and drinking, terminal sedation, travel) exist but require support or money. Resistance is 0.58: litigation, advocacy, some clinicians, and some disability organizations push back from different directions. The claim tangled_rope is a structural judgment that the protective coordination is real and the asymmetric extraction is real; it is not tuned to the metrics. All three tracked metrics share the single grid 0/6/12/18/24/30 so no metric is sampled at another's missing time point, and the values at 30 are the base_properties scalars.
 *
 * PERSPECTIVAL GAP:
 *   From the institutional seat the arrangement reads as guardianship it administers well: safeguards, ethics review, clinical standards. From the attending clinician's seat it reads as a burden of judgment carried under threat of discipline. From the patient's seat the same machinery reads as a wall: each safeguard is someone else's power to say no, and the time it takes is time spent suffering. From the caregiver's seat it reads as abandonment by the system and suspicion by the same clinicians. The engine computes these divergences from the power/exit data; this story only declares the structural positions.
 *
 * DIRECTIONALITY LOGIC:
 *   Patients with unbearable suffering and patients losing capacity are the targets: they bear the cost, cannot exit the regime (trapped), and hold no agenda power, so their directionality sits near the target end. Family caregivers are targets as well, though with more room to maneuver, so they sit nearer the middle. Institutional health systems and religious doctrinal authorities are beneficiaries: the arrangement subsidizes their authority and spares them its costs, so their directionality is low. Attending clinicians and state regulators are agenda setters who neither cleanly collect nor cleanly pay: they are constrained by the same structure they administer, so their directionality is intermediate rather than at either pole. Incarcerated patients have no seat at all.
 *
 * MANDATROPHY ANALYSIS:
 *   The protective mandate (prevent coercion, guarantee competence, keep the profession accountable) is only partly dead: coercion cases exist and safeguards have caught some. The control mandate (that authority over dying belongs to the profession and the state) has outlived its justification for the patients who bear its costs. Classifying the arrangement as tangled rope rather than pure snare keeps the real protective function in view; classifying it as tangled rope rather than rope keeps the asymmetric extraction in view, since a rope would have the patients as net beneficiaries, which they are not. The founding problem's status is left contested rather than forced to either pole.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_contest,
    'Which reading of the end_of_life_authority kernel correctly characterizes the standing arrangement: this autonomy reading, the sanctity reading, or the slippery-slope mechanism reading?',
    'Cross-reading comparison rather than a single measurable fact: each reading authors its own epsilon over the same standing arrangement, and the structural deltas (victim sets, suppression trajectories, beneficiary lists) can be compared file by file. Evidence that would move weight between them: coercion rates under permissive regimes, palliative access outcomes, and the observed pattern of eligibility expansion.',
    'If the sanctity reading is adopted, patients denied choice cease to be victims and the beneficiary set changes; if the slope reading is adopted, the eligibility-expansion series is evidence of mechanism failure rather than of autonomy being realized for previously excluded patients. This constraint is one reading of the kernel, named in the id.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_contest, conceptual, 'Which reading of the shared kernel correctly describes end-of-life authority.').

omega_variable(
    eligibility_expansion_mechanism,
    'Does the observed expansion of eligibility criteria (terminal illness to chronic non-terminal conditions, and proposals for mature minors and mental illness) reflect a slippery-slope failure or the internal logic of autonomy applied to previously excluded suffering?',
    'Compare expansion patterns across jurisdictions with differing safeguard designs against the precautionary predictions made when each law was passed; track whether new categories are driven by patient demand, court rulings, or administrative discretion, and whether safeguards can be shown to distinguish voluntary from pressured requests.',
    'If expansion is demand-driven and safeguard-bounded, this reading''s extractiveness estimate stands and the slope reading''s mechanism claim weakens; if expansion outruns deliberative design and correlates with abuse or coercion cases, the slope reading strengthens and this reading''s suppression estimate understates the constraint''s protective function.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(eligibility_expansion_mechanism, empirical, 'Whether expanding eligibility is autonomy realized or a slope mechanism operating.').

omega_variable(
    capacity_identity_binding,
    'Can a competent patient''s advance authorization bind the later, non-competent self (dementia, delirium) that the disease has produced?',
    'Philosophical analysis of identity across time plus empirical data on how people with dementia later evaluate their own lives, as opposed to the projections of their earlier selves.',
    'If the earlier self cannot bind the later one, progressive-disease patients are structurally excluded from the autonomy framework no matter how permissive the statute; if it can, the capacity-at-each-step schedules are the extraction mechanism, not the disease.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(capacity_identity_binding, conceptual, 'Whether prior competent authorization can govern a later non-competent self.').

omega_variable(
    coercion_vs_protection,
    'Are the restrictions protecting vulnerable people from coercive requests, or are they maintaining institutional authority over death?',
    'Data on who requests aid in dying (statutory reports from Oregon and the Netherlands show requests concentrated among well-educated, insured cancer patients with strong family support, which cuts against the vulnerability story), plus data on requests that are refused or withdrawn, and on elder-abuse cases involving inheritance.',
    'If coercion is rare and requests are not concentrated among the vulnerable, the protective coordination function shrinks and the arrangement''s extractive share rises; if coercion is documented, the mixed coordination/extraction structure is confirmed and the suppression metric is justified as protective.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(coercion_vs_protection, empirical, 'Whether restriction protects the vulnerable or defends institutional authority.').

omega_variable(
    suffering_measurability,
    'Is ''unbearable suffering'' a condition a clinician can examine and certify, or is it entirely the patient''s report?',
    'Compare jurisdictions that require a psychiatric assessment with those that rely on the attending physician''s judgment; examine how often requests are denied for insufficient suffering versus for other reasons.',
    'If suffering is only self-reported, then every gate is a gate on the patient''s credibility, which is where the suppression falls; if it can be examined, the gatekeeping is a genuine coordination function.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(suffering_measurability, conceptual, 'Whether unbearable suffering is examinable or inherently self-reported.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(end_of_life_authority__autonomy_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(end__tr_t0, end_of_life_authority__autonomy_reading, theater_ratio, 0, 0.22).
narrative_ontology:measurement(end__tr_t6, end_of_life_authority__autonomy_reading, theater_ratio, 6, 0.25).
narrative_ontology:measurement(end__tr_t12, end_of_life_authority__autonomy_reading, theater_ratio, 12, 0.28).
narrative_ontology:measurement(end__tr_t18, end_of_life_authority__autonomy_reading, theater_ratio, 18, 0.31).
narrative_ontology:measurement(end__tr_t24, end_of_life_authority__autonomy_reading, theater_ratio, 24, 0.36).
narrative_ontology:measurement(end__tr_t30, end_of_life_authority__autonomy_reading, theater_ratio, 30, 0.4).

% Extraction over time
narrative_ontology:measurement(end__be_t0, end_of_life_authority__autonomy_reading, base_extractiveness, 0, 0.88).
narrative_ontology:measurement(end__be_t6, end_of_life_authority__autonomy_reading, base_extractiveness, 6, 0.85).
narrative_ontology:measurement(end__be_t12, end_of_life_authority__autonomy_reading, base_extractiveness, 12, 0.82).
narrative_ontology:measurement(end__be_t18, end_of_life_authority__autonomy_reading, base_extractiveness, 18, 0.79).
narrative_ontology:measurement(end__be_t24, end_of_life_authority__autonomy_reading, base_extractiveness, 24, 0.75).
narrative_ontology:measurement(end__be_t30, end_of_life_authority__autonomy_reading, base_extractiveness, 30, 0.72).

% Suppression requirement over time
narrative_ontology:measurement(end__su_t0, end_of_life_authority__autonomy_reading, suppression_requirement, 0, 0.9).
narrative_ontology:measurement(end__su_t6, end_of_life_authority__autonomy_reading, suppression_requirement, 6, 0.87).
narrative_ontology:measurement(end__su_t12, end_of_life_authority__autonomy_reading, suppression_requirement, 12, 0.83).
narrative_ontology:measurement(end__su_t18, end_of_life_authority__autonomy_reading, suppression_requirement, 18, 0.8).
narrative_ontology:measurement(end__su_t24, end_of_life_authority__autonomy_reading, suppression_requirement, 24, 0.77).
narrative_ontology:measurement(end__su_t30, end_of_life_authority__autonomy_reading, suppression_requirement, 30, 0.75).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(end_of_life_authority__autonomy_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(end_of_life_authority__autonomy_reading, end_of_life_authority__sanctity_reading).
narrative_ontology:affects_constraint(end_of_life_authority__autonomy_reading, end_of_life_authority__slippery_slope_mechanism).

% DUAL FORMULATION NOTE:
% This constraint is one member of the end_of_life_authority family: the autonomy reading. Each reading of the kernel is authored as its own epsilon-invariant constraint with its own beneficiary and victim declarations; the family is linked here so that contamination analysis can propagate between readings that cite the same institutional apparatus. The readings differ in where they locate the disagreement (the moral status of the patient's will, the empirical behavior of permissive frameworks), not in the arrangement they describe.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

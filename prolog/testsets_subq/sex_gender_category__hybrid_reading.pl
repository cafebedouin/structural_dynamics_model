% ============================================================================
% CONSTRAINT STORY: sex_gender_category__hybrid_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_sex_gender_category__hybrid_reading, []).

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
    constraint_indexing:directionality_override/3,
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
 *   constraint_id: sex_gender_category__hybrid_reading
 *   human_readable: Medical Gatekeeping Model of Sex/Gender Category Membership (Hybrid Reading)
 *   domain: social_ontology/identity_politics/legal_classification
 *
 * SUMMARY:
 *   A person's sex/gender category can change only through clinical
 *   authorization: a diagnosis, a lived-experience period, provider letters,
 *   and often hormonal or surgical treatment, after which registries update
 *   the record. This is the hybrid_reading of the sex_gender_category kernel,
 *   which decides membership by a combination of biology and demonstrated
 *   transition rather than by birth biology alone (biology_reading) or by
 *   self-identification (identity_reading). Trans women are conditionally
 *   included after transition; those who do not or cannot transition remain
 *   outside the category; intersex people are normalized into the binary; and
 *   clinicians occupy the authoritative seat. The arrangement has a genuine
 *   coordination function (administrable records, care access, sex-segregated
 *   facilities, competitive categories) and a genuine extraction profile
 *   (cost, delay, pathologization, exclusion of those who fail the criteria),
 *   and both are measured here.
 *
 * KEY AGENTS:
 *   - medical_gatekeeping_institutions: primary agenda setter (institutional/constrained) â writes the criteria, collects fees and jurisdiction
 *   - legal_administrative_registries: secondary agenda setter (institutional/constrained) â converts clinical authorization into legal record
 *   - competitive_sport_governance: agenda setter (institutional/constrained) â applies hybrid logic to eligibility, globally binding
 *   - transitioning_trans_women: conditional entrant and primary cost-bearer (moderate/constrained) â admitted after paying the full pathway
 *   - non_transitioning_trans_people: excluded cost-bearer (powerless/identity_locked) â no route in that does not require transition
 *   - low_income_and_racialized_applicants: cost-bearer (powerless/trapped) â same requirements, fewer resources, more scrutiny
 *   - intersex_individuals: cost-bearer (powerless/trapped) â normalized into the binary the criteria assume
 *   - cisgender_population: beneficiary (organized/mobile) â holds the category's meaning without proving it
 *   - insurers_and_employers: beneficiary (institutional/mobile) â consumes the medical gate as a ready-made classification
 *   - self_id_advocacy_organizations: excluded (organized/constrained) â consulted, never authoritative
 *   - human_rights_bodies: analytical observer (institutional/analytical) â attests the rights cost from outside every seat
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(sex_gender_category__hybrid_reading, 0.62).
domain_priors:suppression_score(sex_gender_category__hybrid_reading, 0.74).
domain_priors:theater_ratio(sex_gender_category__hybrid_reading, 0.48).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(sex_gender_category__hybrid_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(sex_gender_category__hybrid_reading, suppression_requirement, 0.74).
narrative_ontology:constraint_metric(sex_gender_category__hybrid_reading, theater_ratio, 0.48).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(sex_gender_category__hybrid_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(sex_gender_category__hybrid_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(sex_gender_category__hybrid_reading, tangled_rope).
narrative_ontology:human_readable(sex_gender_category__hybrid_reading, "Medical Gatekeeping Model of Sex/Gender Category Membership (Hybrid Reading)").
narrative_ontology:topic_domain(sex_gender_category__hybrid_reading, "social_ontology/identity_politics/legal_classification").

domain_priors:requires_active_enforcement(sex_gender_category__hybrid_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(sex_gender_category__hybrid_reading, '827e9004-0f0a-4d23-8042-97cb461ddb2a').
narrative_ontology:cs_kernel_codification('827e9004-0f0a-4d23-8042-97cb461ddb2a', formalized).
narrative_ontology:cs_authority_grounding('827e9004-0f0a-4d23-8042-97cb461ddb2a', expertise).
narrative_ontology:cs_interpretation_layer_present('827e9004-0f0a-4d23-8042-97cb461ddb2a').
narrative_ontology:cs_reading_relation('827e9004-0f0a-4d23-8042-97cb461ddb2a', sex_gender_category__biology_reading, forecloses).
narrative_ontology:cs_reading_relation('827e9004-0f0a-4d23-8042-97cb461ddb2a', sex_gender_category__identity_reading, coexists_with).
narrative_ontology:cs_axiom('827e9004-0f0a-4d23-8042-97cb461ddb2a', foundational, clinical_authorization_required_for_category_change).
narrative_ontology:cs_axiom_status(clinical_authorization_required_for_category_change, holdable).
narrative_ontology:cs_axiom_grounding('827e9004-0f0a-4d23-8042-97cb461ddb2a', clinical_authorization_required_for_category_change, instrumental).
narrative_ontology:cs_axiom('827e9004-0f0a-4d23-8042-97cb461ddb2a', foundational, social_transition_alone_insufficient).
narrative_ontology:cs_axiom_status(social_transition_alone_insufficient, holdable).
narrative_ontology:cs_axiom_grounding('827e9004-0f0a-4d23-8042-97cb461ddb2a', social_transition_alone_insufficient, empirically_contingent).
narrative_ontology:cs_reference_frame('827e9004-0f0a-4d23-8042-97cb461ddb2a', clinical_authorization_model).
narrative_ontology:cs_drift_state('827e9004-0f0a-4d23-8042-97cb461ddb2a', contemporary_self_identification_era, gap(authority_erosion, substantial, true)).
narrative_ontology:cs_created_at('827e9004-0f0a-4d23-8042-97cb461ddb2a', '').
narrative_ontology:cs_kernel_id(sex_gender_category__hybrid_reading, sex_gender_category).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(sex_gender_category__hybrid_reading, medical_gatekeeping_institutions).
narrative_ontology:constraint_beneficiary(sex_gender_category__hybrid_reading, cisgender_population).
narrative_ontology:constraint_beneficiary(sex_gender_category__hybrid_reading, insurers_and_employers).
narrative_ontology:constraint_victim(sex_gender_category__hybrid_reading, transitioning_trans_women).
narrative_ontology:constraint_victim(sex_gender_category__hybrid_reading, non_transitioning_trans_people).
narrative_ontology:constraint_victim(sex_gender_category__hybrid_reading, low_income_and_racialized_applicants).
narrative_ontology:constraint_victim(sex_gender_category__hybrid_reading, intersex_individuals).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(sex_gender_category__hybrid_reading, transitioning_trans_women).
narrative_ontology:constraint_vindicates(sex_gender_category__hybrid_reading, medical_authorization_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Psychiatrists, endocrinologists, surgeons, and the standards bodies that write assessment criteria decide who is diagnosed, who receives hormones or surgery, and who is authorized for a changed legal record. They hold the authority to say yes or no, collect fees for assessments and procedures, and carry liability and political pressure from both directions. Their written criteria are the operative definition of membership under this reading.
narrative_ontology:constraint_stakeholder(sex_gender_category__hybrid_reading, medical_gatekeeping_institutions, agenda_setter,
    institutional, generational, constrained, national).

% Courts, vital-records offices, and identity-document agencies convert clinical authorization into a changed legal record. They do not decide the medical question, but they decide which documents require which letters and can refuse a change a clinician has approved. Their interest is an administrable binary record, and they are bound by statute that can move faster than clinical guidance.
narrative_ontology:constraint_stakeholder(sex_gender_category__hybrid_reading, legal_administrative_registries, agenda_setter,
    institutional, generational, constrained, national).

% Set separate eligibility rules for women's competition, often requiring suppressed testosterone or case-by-case panel review. They apply the same hybrid logic (a combination of biology and transition) while weighing fairness to other competitors against inclusion, and their rulings bind athletes globally regardless of the athlete's legal category.
narrative_ontology:constraint_stakeholder(sex_gender_category__hybrid_reading, competitive_sport_governance, agenda_setter,
    institutional, generational, constrained, global).

% Can enter the category after completing the required steps: a diagnosis, a lived-experience period, provider letters, often hormones and sometimes surgery. They gain legal and social recognition and pay for it in money, time, and the surrender of intimate decisions to assessors. Inclusion is conditional and can be withdrawn if they stop complying with the criteria, and the assessment of their appearance and credibility falls on them more heavily than on other applicants.
narrative_ontology:constraint_stakeholder(sex_gender_category__hybrid_reading, transitioning_trans_women, payer,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(sex_gender_category__hybrid_reading, transitioning_trans_women, beneficiary).

% Remain outside the category unless they complete a medical transition they may not want, cannot afford, or cannot safely undertake. They carry the costs of exclusion (misclassification in records, denial of documents, vulnerability in sex-segregated facilities) without any route in that does not run through clinical authorization. Their own account of who they are is not accepted as evidence.
narrative_ontology:constraint_stakeholder(sex_gender_category__hybrid_reading, non_transitioning_trans_people, payer,
    powerless, biographical, identity_locked, national).

% Face the same requirements with fewer resources: thinner insurance coverage, longer waits, fewer clinicians, heavier documentation burdens, and more scrutiny of their credibility in assessment. The pathway's cost is a much larger share of their life chances, so the criteria filter on class and race as well as on gender history.
narrative_ontology:constraint_stakeholder(sex_gender_category__hybrid_reading, low_income_and_racialized_applicants, payer,
    powerless, biographical, trapped, national).

% Are assigned to a binary category at birth, often after normalization procedures performed without their consent, and then live inside a classification whose criteria assume bodies sort cleanly into two. Their existence is handled as an anomaly to be corrected rather than as a case the criteria must accommodate.
narrative_ontology:constraint_stakeholder(sex_gender_category__hybrid_reading, intersex_individuals, payer,
    powerless, biographical, trapped, national).

% Hold the category's meaning without having to prove it: no diagnosis, no letters, no assessment. Their everyday reliance on sex-segregated spaces, records, and language is served by the arrangement, and they pay none of its costs.
narrative_ontology:constraint_stakeholder(sex_gender_category__hybrid_reading, cisgender_population, beneficiary,
    organized, generational, mobile, national).

% Use clinical authorization as a ready-made classification for coverage, pre-existing conditions, and medically necessary absence. They benefit from a medical gate producing administrable categories and bear none of the cost of producing them.
narrative_ontology:constraint_stakeholder(sex_gender_category__hybrid_reading, insurers_and_employers, beneficiary,
    institutional, biographical, mobile, national).

% Argue that a person's own account should be the criterion and that the clinical layer manufactures the dependency it claims to treat. They are consulted during guideline revisions but do not vote on criteria, and their evidence about cost and delay is not the evidence the criteria are built from.
narrative_ontology:constraint_stakeholder(sex_gender_category__hybrid_reading, self_id_advocacy_organizations, excluded,
    organized, generational, constrained, national).

% UN mandate holders, treaty bodies, and the Yogyakarta Principles attest that compulsory medical requirements for legal recognition violate rights and call for self-determination. They take testimony, issue findings, and have no authority over any of the criteria; their position enters the contest as evidence and legitimacy pressure.
narrative_ontology:constraint_stakeholder(sex_gender_category__hybrid_reading, human_rights_bodies, observer,
    institutional, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(sex_gender_category__hybrid_reading, medical_gatekeeping_institutions).
narrative_ontology:fixing_cost_class(sex_gender_category__hybrid_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides an administrable definition of a category that registries, health systems, insurers, shelters, prisons, and sport need in order to operate, and routes scarce endocrine and surgical care through clinical assessment.
% TRANSFER_FUNCTION: Moves authority over a person's category from the person's own account to clinical institutions, which convert it into diagnoses, letters, and surgical authorization; in exchange for recognition, applicants transfer money, time, bodily access, and compliance, while clinicians and administrators receive fees, jurisdiction, and a stable binary record.
% ABSENT_VOICES: Non-transitioning trans people, intersex people normalized without consent, and applicants priced out of the pathway are not in the room where criteria are written. Advocacy organizations are consulted but hold no vote; the people most excluded by the criteria speak only as commenters or not at all.
% DISAPPEARANCE_RATIONALE: Registries, insurers, sport governance, and clinical services all depend on some membership rule; if this one vanished overnight another reading would be installed immediately (self-identification in some jurisdictions, birth biology in others), care pathways would open or close depending on which, and the clinicians who now authorize would be renegotiating their jurisdiction. The category is load-bearing; only its administration would reorganize.
% FOUNDING_PROBLEM: In the mid-twentieth century, people seeking transition needed access to scarce surgical and hormonal care, and the legal system needed defensible documentation to change a record; a clinical authorization pathway was built to triage scarce care, screen for regret, and supply the letters that courts required.
% FOUNDING_PROBLEM_CORROBORATION: Clinical bodies (WPATH and endocrine societies) attest that assessment remains appropriate for complex care. Trans advocacy organizations, UN human-rights mechanisms, and outcome research attest that the gatekeeping layer exceeds clinical need and mainly manages institutional risk. No party outside the medical institutions attests that the current assessment burden is justified as configured.
narrative_ontology:disappearance_verdict(sex_gender_category__hybrid_reading, world_rearranges).
narrative_ontology:founding_problem_status(sex_gender_category__hybrid_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(sex_gender_category__hybrid_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(sex_gender_category__hybrid_reading, 'none', 1).
narrative_ontology:epsilon_provenance(sex_gender_category__hybrid_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(sex_gender_category__hybrid_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(sex_gender_category__hybrid_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(sex_gender_category__hybrid_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is substantial (0.62) because the pathway's cost is decoupled from what the applicant receives: assessments, letters, waiting periods, and surgical prerequisites are justified by clinical benefit that has not been shown to be commensurate (omega gatekeeping_cost_vs_clinical_benefit). Suppression is higher (0.74) because persistence depends on actively excluding non-transitioning applicants and on credibility assessment, not on participant preference. Theater is moderate (0.48) because the assessment ritual serves institutional risk management and liability alongside care. The measurement series runs on one shared six-point grid from the triadic era to the present: extraction falls through the depathologization period and rises again as sport eligibility rules and minors' care restrictions re-assert the gate, while the theater ratio drifts upward as assessment becomes more procedural. Accessibility collapse is moderate-low (0.45) because the sibling readings remain live alternatives in different jurisdictions rather than suppressed possibilities.
 *
 * PERSPECTIVAL GAP:
 *   From the medical seat the arrangement looks like a mechanism it maintains: criteria protect vulnerable applicants, scarce surgical capacity is triaged, and legal records stay coherent. From the non-transitioning seat the same structure has no coordination face at all: their identity is not evidence, and the only accepted route runs through procedures they may not want or afford. From the transitioning seat it is a conditional admission whose terms are renegotiated at every assessment. The engine should compute a rope-like or mountain-like reading for the institutional seats and a snare-like reading for the excluded seats; that divergence is the structure, not an error in the metrics, and the shape of the divergence is what the kernel contest is about.
 *
 * DIRECTIONALITY LOGIC:
 *   Medical institutions, registries, insurers, and the cisgender majority sit toward the beneficiary end: they collect jurisdiction, administrative simplicity, or category meaning without bearing the pathway's cost. Non-transitioning trans people, low-income and racialized applicants, and intersex people sit at the target end: trapped or identity-locked, with no exit from the requirements that does not cost them their own account of themselves. Transitioning trans women are the hardest seat to place: a beneficiary derivation would put them near the beneficiary end because they are admitted, but they are admitted only after paying the full cost, so an explicit override raises the moderate atom to 0.6 to reflect a genuinely dual position. Self-identification advocates are excluded rather than coordinated: consulted, but holding no authority.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem (scarce surgical capacity plus legal documentation) has partly died and partly transformed: surgical triage is still real, but the documentation function is increasingly served by statutes that bypass clinicians. That mismatch (founding_problem_status contested, disappearance world_rearranges) is exactly where the arrangement can be misread in both directions. Read as pure rope, the assessment layer looks like care and its exclusion of non-transitioning people disappears from view. Read as pure snare, the genuine coordination it performs (a working record system and access to care that exists nowhere else for many applicants) disappears too. Declaring tangled_rope keeps both faces visible and leaves the per-seat computation to the engine. fixing_cost is prohibitive for the institutional seats that would have to give up jurisdiction, even though individual jurisdictions have shown that pieces can be changed cheaply.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This constraint is the hybrid_reading of the sex_gender_category kernel; where does its disagreement with the biology_reading and identity_reading siblings sit structurally?',
    'Compare the three readings'' membership criteria and agent sets: the biology_reading fixes membership at birth by reproductive biology (medical institutions lose the gate; both transitioning and non-transitioning trans people bear exclusion); the identity_reading makes self-identification sufficient (medical institutions lose the gate entirely; gatekeeping cost drops out of the extraction profile).',
    'The disagreement is located in two structural elements: (a) whether transition can change membership at all (hybrid and identity say yes, biology says no), and (b) whether an external clinical authority must certify it (hybrid says yes, identity says no). If (b) were resolved the other way, this story''s extractiveness would fall by roughly the gatekeeping share and medical_gatekeeping_institutions would move from agenda setter to service provider.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Where this reading sits relative to its sibling readings of the same kernel.').

omega_variable(
    suppression_mechanism_ambiguity,
    'Is the suppression measured here structural (statutory and clinical barriers) or internalized (applicants policing themselves against the criteria)?',
    'Post-barrier-removal trajectory in jurisdictions that adopted self-identification or informed consent: if delay, distress, and self-doubt persist after formal barriers drop, the residual is internalized suppression.',
    'If substantially internalized, effective suppression is higher than the structural measure suggests and easing formal criteria alone under-delivers; the constraint would remain extractive through the applicant''s own compliance even where the gate is legally opened.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_ambiguity, empirical, 'Structural vs. internalized suppression mechanism in medical gatekeeping.').

omega_variable(
    gatekeeping_cost_vs_clinical_benefit,
    'Do assessment requirements (diagnosis, lived-experience periods, letters, hormonal or surgical prerequisites) produce clinical benefit commensurate with their cost, or do they primarily manage institutional risk?',
    'Outcome comparison between informed-consent and assessment-based pathways on regret, satisfaction, delay-related harm (suicidality, family and economic loss during waiting), and adverse selection into care.',
    'If cost exceeds benefit, the assessment layer is extraction riding on a real coordination function and the extraction component is large; if the benefit is real and irreducible, part of the measured extractiveness is the price of the coordination itself.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(gatekeeping_cost_vs_clinical_benefit, empirical, 'Whether clinical assessment earns its cost.').

omega_variable(
    victim_set_overlap_across_readings,
    'How much do the victim sets of the three readings actually overlap?',
    'Cross-map the named seats in the sibling stories and compare who bears cost under each membership criterion.',
    'Partial overlap means the readings redistribute inclusion more than they redistribute cost: transitioning trans women bear cost under all three (biology excludes them outright; hybrid admits them conditionally; identity includes them but leaves facility and record contests intact), while non-transitioning trans people are excluded under biology and hybrid and included under identity. Full overlap would mean the kernel contest is about who is admitted rather than who pays.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(victim_set_overlap_across_readings, conceptual, 'Whether the readings differ on who is included or on who pays.').

omega_variable(
    authority_location_medical_vs_legal,
    'Is the effective authority in this reading the medical institutions or the legal-administrative bodies that consume their authorization?',
    'Compare jurisdictions where legal change requires clinical letters, where it requires a court order, and where it requires only a registry procedure: measure who can be overridden by whom.',
    'If the legal-administrative layer is the true agenda setter, medical institutions are delegated service providers whose authority could be revoked by statute, and the extraction profile is better attributed to the state''s interest in administrable binary records than to clinical jurisdiction.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(authority_location_medical_vs_legal, conceptual, 'Where the gatekeeping authority actually sits.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(sex_gender_category__hybrid_reading, 0, 40).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(sex__tr_t0, sex_gender_category__hybrid_reading, theater_ratio, 0, 0.35).
narrative_ontology:measurement(sex__tr_t8, sex_gender_category__hybrid_reading, theater_ratio, 8, 0.4).
narrative_ontology:measurement(sex__tr_t16, sex_gender_category__hybrid_reading, theater_ratio, 16, 0.44).
narrative_ontology:measurement(sex__tr_t24, sex_gender_category__hybrid_reading, theater_ratio, 24, 0.46).
narrative_ontology:measurement(sex__tr_t32, sex_gender_category__hybrid_reading, theater_ratio, 32, 0.44).
narrative_ontology:measurement(sex__tr_t40, sex_gender_category__hybrid_reading, theater_ratio, 40, 0.48).

% Extraction over time
narrative_ontology:measurement(sex__be_t0, sex_gender_category__hybrid_reading, base_extractiveness, 0, 0.74).
narrative_ontology:measurement(sex__be_t8, sex_gender_category__hybrid_reading, base_extractiveness, 8, 0.72).
narrative_ontology:measurement(sex__be_t16, sex_gender_category__hybrid_reading, base_extractiveness, 16, 0.68).
narrative_ontology:measurement(sex__be_t24, sex_gender_category__hybrid_reading, base_extractiveness, 24, 0.62).
narrative_ontology:measurement(sex__be_t32, sex_gender_category__hybrid_reading, base_extractiveness, 32, 0.55).
narrative_ontology:measurement(sex__be_t40, sex_gender_category__hybrid_reading, base_extractiveness, 40, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(sex__su_t0, sex_gender_category__hybrid_reading, suppression_requirement, 0, 0.86).
narrative_ontology:measurement(sex__su_t8, sex_gender_category__hybrid_reading, suppression_requirement, 8, 0.84).
narrative_ontology:measurement(sex__su_t16, sex_gender_category__hybrid_reading, suppression_requirement, 16, 0.8).
narrative_ontology:measurement(sex__su_t24, sex_gender_category__hybrid_reading, suppression_requirement, 24, 0.72).
narrative_ontology:measurement(sex__su_t32, sex_gender_category__hybrid_reading, suppression_requirement, 32, 0.64).
narrative_ontology:measurement(sex__su_t40, sex_gender_category__hybrid_reading, suppression_requirement, 40, 0.74).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(sex_gender_category__hybrid_reading, identity_coordination).
narrative_ontology:affects_constraint(sex_gender_category__hybrid_reading, sex_gender_category__biology_reading).
narrative_ontology:affects_constraint(sex_gender_category__hybrid_reading, sex_gender_category__identity_reading).

% DUAL FORMULATION NOTE:
% The sex_gender_category kernel decomposes into three readings that share a referent (the legal and social category) and differ on the membership criterion and the authority seat. Each reading is a separate constraint with its own extractiveness and its own beneficiary/victim sets; this hybrid reading sits between the other two on both axes, keeping biology as a component and the clinician as gate.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(sex_gender_category__hybrid_reading, moderate, 0.6).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

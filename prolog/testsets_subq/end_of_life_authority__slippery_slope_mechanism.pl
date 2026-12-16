% ============================================================================
% CONSTRAINT STORY: end_of_life_authority__slippery_slope_mechanism
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_end_of_life_authority__slippery_slope_mechanism, []).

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
 *   constraint_id: end_of_life_authority__slippery_slope_mechanism
 *   human_readable: End-of-Life Authority: Autonomy-Based Eligibility Expansion (Slippery-Slope Reading)
 *   domain: medical_ethics/bioethics/end_of_life_policy
 *
 * SUMMARY:
 *   This story is one reading of the end_of_life_authority kernel. It models
 *   the standing arrangement in permissive jurisdictions -- assisted-dying
 *   statutes plus the clinical assessment apparatus that applies them -- as
 *   this reading sees it: an autonomy-based eligibility framework that began
 *   with competent, terminally ill adults making contemporaneous voluntary
 *   requests and has empirically expanded to non-terminal chronic suffering,
 *   psychiatric conditions, minors in some jurisdictions, and patients whose
 *   consent is reconstructed from advance directives or substituted judgment.
 *   The reading's structural claim is that the expansion follows from the
 *   criteria themselves: autonomy criteria contain no internal stopping
 *   point, and the interpretive layer that applies them case by case becomes
 *   the de facto standard as its judgments accumulate. The expected
 *   structural delta is what the file records: incompetent patients enter the
 *   victim set, eligibility drifts from terminal-only to chronic suffering,
 *   and the autonomy framework ends up carrying purposes it was not built
 *   for. The arrangement does real work -- it relieves suffering and replaces
 *   violent suicide with assessable decisions -- which is why the story is
 *   claimed as a hybrid rather than as pure extraction.
 *
 * KEY AGENTS:
 *   - assisted_dying_practitioners: administers eligibility and procedure (organized/constrained) -- the seat where the working standard is set
 *   - competent_terminal_patients: the original beneficiary (powerless/constrained) -- genuine relief
 *   - healthcare_institutions: institutional beneficiary (institutional/mobile) -- capacity and cost relief
 *   - incompetent_patients: target with no voice (powerless/trapped) -- consent reconstructed by others
 *   - non_terminal_chronic_suffering_patients: target of the expanded criteria (powerless/constrained)
 *   - socially_isolated_terminally_ill: target under scarcity (powerless/trapped)
 *   - disability_rights_organizations: excluded critic (organized/constrained)
 *   - bioethics_review_commissions: analytical observer (analytical/analytical)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(end_of_life_authority__slippery_slope_mechanism, 0.66).
domain_priors:suppression_score(end_of_life_authority__slippery_slope_mechanism, 0.52).
domain_priors:theater_ratio(end_of_life_authority__slippery_slope_mechanism, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(end_of_life_authority__slippery_slope_mechanism, extractiveness, 0.66).
narrative_ontology:constraint_metric(end_of_life_authority__slippery_slope_mechanism, suppression_requirement, 0.52).
narrative_ontology:constraint_metric(end_of_life_authority__slippery_slope_mechanism, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(end_of_life_authority__slippery_slope_mechanism, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(end_of_life_authority__slippery_slope_mechanism, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(end_of_life_authority__slippery_slope_mechanism, tangled_rope).
narrative_ontology:human_readable(end_of_life_authority__slippery_slope_mechanism, "End-of-Life Authority: Autonomy-Based Eligibility Expansion (Slippery-Slope Reading)").
narrative_ontology:topic_domain(end_of_life_authority__slippery_slope_mechanism, "medical_ethics/bioethics/end_of_life_policy").

domain_priors:requires_active_enforcement(end_of_life_authority__slippery_slope_mechanism).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(end_of_life_authority__slippery_slope_mechanism, 'd1107507-6098-4b99-8828-02d3c2535d45').
narrative_ontology:cs_kernel_codification('d1107507-6098-4b99-8828-02d3c2535d45', fixed_text).
narrative_ontology:cs_authority_grounding('d1107507-6098-4b99-8828-02d3c2535d45', practice).
narrative_ontology:cs_interpretation_layer_present('d1107507-6098-4b99-8828-02d3c2535d45').
narrative_ontology:cs_reading_relation('d1107507-6098-4b99-8828-02d3c2535d45', end_of_life_authority__autonomy_reading, influences).
narrative_ontology:cs_reading_relation('d1107507-6098-4b99-8828-02d3c2535d45', end_of_life_authority__sanctity_reading, coexists_with).
narrative_ontology:cs_axiom('d1107507-6098-4b99-8828-02d3c2535d45', foundational, autonomy_criteria_have_no_internal_stopping_point).
narrative_ontology:cs_axiom_status(autonomy_criteria_have_no_internal_stopping_point, holdable).
narrative_ontology:cs_axiom_grounding('d1107507-6098-4b99-8828-02d3c2535d45', autonomy_criteria_have_no_internal_stopping_point, empirically_contingent).
narrative_ontology:cs_axiom('d1107507-6098-4b99-8828-02d3c2535d45', secondary, no_life_ending_authority_without_contemporaneous_consent).
narrative_ontology:cs_axiom_status(no_life_ending_authority_without_contemporaneous_consent, holdable).
narrative_ontology:cs_axiom_grounding('d1107507-6098-4b99-8828-02d3c2535d45', no_life_ending_authority_without_contemporaneous_consent, deontological).
narrative_ontology:cs_reference_frame('d1107507-6098-4b99-8828-02d3c2535d45', terminal_competent_voluntary_request).
narrative_ontology:cs_drift_state('d1107507-6098-4b99-8828-02d3c2535d45', contemporary_expanded_eligibility_regime, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('d1107507-6098-4b99-8828-02d3c2535d45', '').
narrative_ontology:cs_kernel_id(end_of_life_authority__slippery_slope_mechanism, end_of_life_authority).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(end_of_life_authority__slippery_slope_mechanism, competent_terminal_patients).
narrative_ontology:constraint_beneficiary(end_of_life_authority__slippery_slope_mechanism, healthcare_institutions).
narrative_ontology:constraint_victim(end_of_life_authority__slippery_slope_mechanism, incompetent_patients).
narrative_ontology:constraint_victim(end_of_life_authority__slippery_slope_mechanism, non_terminal_chronic_suffering_patients).
narrative_ontology:constraint_victim(end_of_life_authority__slippery_slope_mechanism, socially_isolated_terminally_ill).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Physicians and nurse practitioners who assess requests, certify eligibility, and administer or supervise the procedure. They hold delegated legal authority over who qualifies, and their accumulated case judgments become the working standard while the statutory text stays constant. Each extension of the criteria widens the professional domain and the statutory protection around it. Leaving the practice means abandoning a career investment; refusing to assess does not stop the case, it only moves it to another assessor.
narrative_ontology:constraint_stakeholder(end_of_life_authority__slippery_slope_mechanism, assisted_dying_practitioners, agenda_setter,
    organized, biographical, constrained, national).

% Adults with decision capacity and a terminal diagnosis who ask for a hastened death. They receive genuine relief from intractable suffering and a lawful pathway where none existed. Their alternatives are bounded by illness and by what care is funded; they can decline or withdraw, but the suffering does not.
narrative_ontology:constraint_stakeholder(end_of_life_authority__slippery_slope_mechanism, competent_terminal_patients, beneficiary,
    powerless, immediate, constrained, local).

% Hospitals, hospices, and regional health authorities that host the programs and absorb the capacity and cost consequences of prolonged terminal and chronic care. They write protocols, staff assessment services, and shape referral norms. They can expand or contract programs within the statutory frame, and an eligible request that proceeds carries no institutional liability.
narrative_ontology:constraint_stakeholder(end_of_life_authority__slippery_slope_mechanism, healthcare_institutions, beneficiary,
    institutional, generational, mobile, national).

% Patients with dementia, psychiatric conditions, intellectual disability, or other conditions that defeat contemporaneous consent, plus minors where the law permits them. Assessments work from written advance directives, earlier statements, or substituted judgment. The patient has no voice in the room and no exit from the decision; what their consent would have been is reconstructed by others.
narrative_ontology:constraint_stakeholder(end_of_life_authority__slippery_slope_mechanism, incompetent_patients, payer,
    powerless, immediate, trapped, local).

% People with chronic, non-terminal conditions, including psychiatric and disability-related suffering, who become eligible as the terminal requirement erodes. They may genuinely suffer and genuinely want relief, but the availability of a lethal pathway reorganizes how their suffering is answered: treatment and support investment thins, and declining the offer becomes a costlier social position.
narrative_ontology:constraint_stakeholder(end_of_life_authority__slippery_slope_mechanism, non_terminal_chronic_suffering_patients, payer,
    powerless, biographical, constrained, local).

% Terminally ill people with thin support networks and limited finances. They receive the same offer under different conditions: the choice set presented to them includes a death that relieves others of care obligations. Their consent is real and shaped by scarcity, by isolation, and by the expectation that they should not become a burden.
narrative_ontology:constraint_stakeholder(end_of_life_authority__slippery_slope_mechanism, socially_isolated_terminally_ill, payer,
    powerless, biographical, trapped, local).

% Organizations representing disabled people that testify in legislative hearings and file comments but do not sit in the assessment room where individual eligibility is decided. They argue that the same suffering is treated as a reason to die when disabled people experience it and as a reason to live when others do. They can contest the framework publicly, but they cannot review a case.
narrative_ontology:constraint_stakeholder(end_of_life_authority__slippery_slope_mechanism, disability_rights_organizations, excluded,
    organized, generational, constrained, national).

% Statutory review bodies and academic commissions that examine reported cases, publish annual data, and issue opinions on safeguards. They see the aggregate record and can recommend changes, but they read cases after the fact and their findings do not bind individual assessments.
narrative_ontology:constraint_stakeholder(end_of_life_authority__slippery_slope_mechanism, bioethics_review_commissions, observer,
    analytical, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(end_of_life_authority__slippery_slope_mechanism, assisted_dying_practitioners).
narrative_ontology:fixing_cost_class(end_of_life_authority__slippery_slope_mechanism, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a legally regulated, medically supervised pathway for hastening death under intractable suffering, replacing violent or unassisted suicide with assessable and documented decisions, and allocates decision authority among patient, clinician, and review bodies.
% TRANSFER_FUNCTION: Moves decision authority over life-ending from the patient alone into a clinical assessment apparatus, shifts the costs of terminal and chronic care away from families and health systems, and moves the burden of proof -- and often the sense of being a burden -- onto patients.
% ABSENT_VOICES: Patients who cannot speak in their own assessment (dementia, psychiatric conditions, minors) are the most directly affected and the least represented; disability rights organizations are heard in legislative testimony but not in the assessment room; palliative-care clinicians are consulted as experts but do not decide eligibility; and those who would object after the fact are dead.
% DISAPPEARANCE_RATIONALE: If the assisted-dying authority structure vanished overnight, patients in the pipeline would lose the lawful option, clinicians would face criminal exposure for ongoing cases, review committees and statutory reporting would disappear, and health systems would return to unmanaged end-of-life care. The relief of suffering would not vanish, but it would revert to palliative and informal channels.
% FOUNDING_PROBLEM: Terminally ill patients in intractable suffering had no lawful, medically supervised route to a hastened death, and physicians who provided sedation at the end of life faced criminal uncertainty.
% FOUNDING_PROBLEM_CORROBORATION: Practitioners and review commissions attest continuity: each extension is presented as serving the same problem of unbearable suffering. Disability rights organizations, palliative-care clinicians, and independent bioethicists attest substitution: the population served has shifted toward chronic, psychiatric, and non-terminal cases, and no member of the benefiting set attests that the original terminal cohort required the expanded criteria.
narrative_ontology:disappearance_verdict(end_of_life_authority__slippery_slope_mechanism, world_rearranges).
narrative_ontology:founding_problem_status(end_of_life_authority__slippery_slope_mechanism, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(end_of_life_authority__slippery_slope_mechanism, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(end_of_life_authority__slippery_slope_mechanism, 'none', 1).
narrative_ontology:epsilon_provenance(end_of_life_authority__slippery_slope_mechanism, 0.66, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(end_of_life_authority__slippery_slope_mechanism_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(end_of_life_authority__slippery_slope_mechanism, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(end_of_life_authority__slippery_slope_mechanism_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored independently of the claim. Extractiveness (0.66 at interval end, rising from 0.30) rises because the expanded criteria convert chronic suffering and social burden into authorized death while delivering genuine relief to the original population. Suppression (0.52) is moderate rather than high because coercion operates through scarcity and reconstructed consent, not force: patients are not compelled, but their alternatives -- treatment, support, palliative investment -- thin as the lethal pathway becomes the recognized response. Theater (0.42, rising from 0.12) rises because the review apparatus documents far more than it prevents: approval rates approach unanimity and review is retrospective. Accessibility collapse (0.55) reflects partial closure of alternatives; resistance (0.60) is substantial and organized. The measurement series share one time grid (0, 5, 10, 15, 20, 25, 30) so every metric is authored at every sampled point: base_extractiveness climbs monotonically as eligibility widens; theater_ratio climbs as the safeguard machinery becomes procedural; suppression_requirement climbs as the assessment apparatus matures and normalizes.
 *
 * PERSPECTIVAL GAP:
 *   The seats should compute differently. From the practitioner's seat the arrangement is a hard clinical service administered under statutory protection, with liability risk attached to refusing to assess. From the competent terminal patient's seat it is relief of unbearable suffering with real alternatives still present. From the incompetent patient's seat it is a decision made about their life by people they cannot address, with no exit. From the healthcare institution's seat it is capacity and cost management inside a legal frame that assigns no liability. From the disability organization's seat it is a public framework they can contest but cannot enter. The engine computes those divergences from the structural data; this file does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: competent terminal patients (genuine relief; low d), healthcare institutions (capacity and cost relief; low d). Targets: incompetent patients (no voice, no exit; d near 1), non-terminal chronic suffering patients (expanded eligibility; high d), socially isolated terminally ill (scarcity-shaped consent; d near 1). The practitioner seat is mixed: statutory authority and professional gain pull d toward the beneficiary end while administrative burden pulls it back toward the middle. Disability organizations are outside the assessment relation: they bear class-level costs without a seat. Receipt: authority over the decision is the extraction's yield, and it lands in the practitioner corps that assesses and administers; institutions capture secondary cost relief but do not hold the decision. No overrides are declared because the beneficiary/victim declarations plus exit options already produce these directions.
 *
 * MANDATROPHY ANALYSIS:
 *   Classification prevents two errors. Erasing the coordination function would produce a pure-extraction reading and lose the genuine relief the terminal patient receives; erasing the victim set would produce a pure-coordination reading and lose the patient who is killed without a voice. The hybrid claim keeps both, and the theater metric keeps the safeguard apparatus from being read as functional evidence. Whether the mandate has outlived its founding problem is left contested rather than asserted, because the parties dispute it and the corroboration field records who attests each side.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    slippery_slope_drift_attribution,
    'Is the eligibility expansion documented as interpretation drift under unchanged statutory criteria, or as explicit legislative amendment?',
    'Compare statutory histories against accepted-case characteristics over time (Dutch and Belgian annual reports, Canadian MAID monitoring data, Oregon and Washington public reports): which criteria changed in law, and which changed only in how assessors applied the same text?',
    'If drift occurs under unchanged text, this reading''s mechanism claim is supported and extractiveness rises; if expansion is fully legislated and reversible, the autonomy reading''s account gains support and this reading''s extractiveness falls toward the bounded-framework value.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(slippery_slope_drift_attribution, empirical, 'Whether expansion is interpretation drift or legislated extension.').

omega_variable(
    sibling_reading_structural_delta,
    'What would the sibling readings of the end_of_life_authority kernel change structurally?',
    'Author autonomy_reading and sanctity_reading as separate constraint stories with their own extractiveness, beneficiary/victim sets, and stakeholders, then compare the per-seat classifications.',
    'The autonomy reading treats the same arrangement as bounded voluntary self-determination, shrinking the victim set to near-empty and lowering extractiveness; the sanctity reading treats every patient as a victim regardless of consent and raises suppression. This reading sits between them: it accepts the autonomy premise for the original population but denies that its criteria bound themselves.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(sibling_reading_structural_delta, conceptual, 'Structural differences among the kernel''s readings.').

omega_variable(
    suppression_mechanism_structural_or_internalized,
    'Is the pressure on patients who request hastened death structural (care costs, family burden, scarcity of support) or internalized (the patient''s own sense of being a burden)?',
    'Post-decision interviews, family financial data, and palliative-care access data compared between patients who requested hastened death and those who did not.',
    'If internalized, effective suppression is higher than the structural measure suggests: consent is constructed under scarcity rather than secured, and the victim set extends to patients who appear to choose.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_structural_or_internalized, empirical, 'Structural versus internalized pressure behind requests.').

omega_variable(
    reported_case_undercount,
    'How many hastened deaths occur outside the reporting system?',
    'Death-certificate studies and confidential surveys of physicians (the Dutch non-notification estimates and their Belgian replications).',
    'Under-notification means the observed expansion understates the actual one and the measured theater ratio overstates the safeguard''s function.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(reported_case_undercount, empirical, 'Reporting completeness for hastened deaths.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(end_of_life_authority__slippery_slope_mechanism, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(end__tr_t0, end_of_life_authority__slippery_slope_mechanism, theater_ratio, 0, 0.12).
narrative_ontology:measurement(end__tr_t5, end_of_life_authority__slippery_slope_mechanism, theater_ratio, 5, 0.17).
narrative_ontology:measurement(end__tr_t10, end_of_life_authority__slippery_slope_mechanism, theater_ratio, 10, 0.23).
narrative_ontology:measurement(end__tr_t15, end_of_life_authority__slippery_slope_mechanism, theater_ratio, 15, 0.29).
narrative_ontology:measurement(end__tr_t20, end_of_life_authority__slippery_slope_mechanism, theater_ratio, 20, 0.34).
narrative_ontology:measurement(end__tr_t25, end_of_life_authority__slippery_slope_mechanism, theater_ratio, 25, 0.38).
narrative_ontology:measurement(end__tr_t30, end_of_life_authority__slippery_slope_mechanism, theater_ratio, 30, 0.42).

% Extraction over time
narrative_ontology:measurement(end__be_t0, end_of_life_authority__slippery_slope_mechanism, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(end__be_t5, end_of_life_authority__slippery_slope_mechanism, base_extractiveness, 5, 0.38).
narrative_ontology:measurement(end__be_t10, end_of_life_authority__slippery_slope_mechanism, base_extractiveness, 10, 0.47).
narrative_ontology:measurement(end__be_t15, end_of_life_authority__slippery_slope_mechanism, base_extractiveness, 15, 0.54).
narrative_ontology:measurement(end__be_t20, end_of_life_authority__slippery_slope_mechanism, base_extractiveness, 20, 0.59).
narrative_ontology:measurement(end__be_t25, end_of_life_authority__slippery_slope_mechanism, base_extractiveness, 25, 0.63).
narrative_ontology:measurement(end__be_t30, end_of_life_authority__slippery_slope_mechanism, base_extractiveness, 30, 0.66).

% Suppression requirement over time
narrative_ontology:measurement(end__su_t0, end_of_life_authority__slippery_slope_mechanism, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(end__su_t5, end_of_life_authority__slippery_slope_mechanism, suppression_requirement, 5, 0.35).
narrative_ontology:measurement(end__su_t10, end_of_life_authority__slippery_slope_mechanism, suppression_requirement, 10, 0.4).
narrative_ontology:measurement(end__su_t15, end_of_life_authority__slippery_slope_mechanism, suppression_requirement, 15, 0.44).
narrative_ontology:measurement(end__su_t20, end_of_life_authority__slippery_slope_mechanism, suppression_requirement, 20, 0.47).
narrative_ontology:measurement(end__su_t25, end_of_life_authority__slippery_slope_mechanism, suppression_requirement, 25, 0.5).
narrative_ontology:measurement(end__su_t30, end_of_life_authority__slippery_slope_mechanism, suppression_requirement, 30, 0.52).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(end_of_life_authority__slippery_slope_mechanism, enforcement_mechanism).
narrative_ontology:affects_constraint(end_of_life_authority__slippery_slope_mechanism, end_of_life_authority__autonomy_reading).
narrative_ontology:affects_constraint(end_of_life_authority__slippery_slope_mechanism, end_of_life_authority__sanctity_reading).

% DUAL FORMULATION NOTE:
% The end_of_life_authority kernel decomposes into three readings of one commitment: autonomy_reading, sanctity_reading, and this slippery_slope_mechanism reading. Each is a structurally distinct constraint with its own extractiveness, beneficiary/victim structure, and stakeholders, because measuring the same arrangement by autonomy, by intrinsic value, and by empirical expansion yields different extraction values. This reading links to the autonomy reading as an empirical critique of its boundedness assumption and to the sanctity reading as an empirical neighbor without logical dependence in either direction.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

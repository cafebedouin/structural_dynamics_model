% ============================================================================
% CONSTRAINT STORY: woman_female_category__gender_identity_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_woman_female_category__gender_identity_reading, []).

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
 *   constraint_id: woman_female_category__gender_identity_reading
 *   human_readable: Institutional Sex Determination of Woman/Female Category Membership (as read through the gender-identity reading)
 *   domain: political_philosophy/bioethics/gender_studies/law
 *
 * SUMMARY:
 *   The kernel is the category woman/female. This story is the
 *   gender-identity reading of it: membership follows a person's internal
 *   gender identity rather than assigned sex, chromosomes, or reproductive
 *   anatomy. The standing arrangement the story assesses is the existing
 *   institutional regime that assigns and enforces the sex marker, through
 *   vital records, statutory documentation rules, medical certification, and
 *   admission to sex-segregated services, and that treats biological sex as
 *   dispositive. Read from the identity reading's seat, that regime is a
 *   hybrid: it performs real coordination work (identity records,
 *   sex-specific medicine, protective single-sex provision, statistics) while
 *   transferring recognition and access away from people whose identity does
 *   not match their assignment. The referent is the standing arrangement, not
 *   the arrangement this reading would put in its place; Îµ is authored for
 *   the former, as this reading sees it.
 *
 * KEY AGENTS:
 *   - statutory_sex_recording_agencies: administrator and collector (institutional/constrained) â assigns and defends the marker
 *   - medical_sex_determination_clinicians: gatekeeper (organized/constrained) â certifies sex and diagnoses incongruence
 *   - single_sex_service_operators: beneficiary (institutional/constrained) â receives a simple admission rule and liability shield
 *   - gender_critical_feminist_advocacy: beneficiary (organized/mobile) â has its central claim vindicated by the regime
 *   - trans_women: primary target (moderate/constrained) â bears documentation, exclusion, and scrutiny costs
 *   - intersex_people: primary target (powerless/trapped) â classified before consent, often surgically
 *   - trans_men_and_nonbinary_people: target (moderate/constrained) â misclassified and erased by marker-based systems
 *   - constitutional_and_human_rights_courts: analytical observer (institutional/analytical) â adjudicates between seats
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(woman_female_category__gender_identity_reading, 0.66).
domain_priors:suppression_score(woman_female_category__gender_identity_reading, 0.74).
domain_priors:theater_ratio(woman_female_category__gender_identity_reading, 0.32).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(woman_female_category__gender_identity_reading, extractiveness, 0.66).
narrative_ontology:constraint_metric(woman_female_category__gender_identity_reading, suppression_requirement, 0.74).
narrative_ontology:constraint_metric(woman_female_category__gender_identity_reading, theater_ratio, 0.32).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(woman_female_category__gender_identity_reading, accessibility_collapse, 0.42).
narrative_ontology:constraint_metric(woman_female_category__gender_identity_reading, resistance, 0.71).

% --- Constraint claim ---
narrative_ontology:constraint_claim(woman_female_category__gender_identity_reading, tangled_rope).
narrative_ontology:human_readable(woman_female_category__gender_identity_reading, "Institutional Sex Determination of Woman/Female Category Membership (as read through the gender-identity reading)").
narrative_ontology:topic_domain(woman_female_category__gender_identity_reading, "political_philosophy/bioethics/gender_studies/law").

domain_priors:requires_active_enforcement(woman_female_category__gender_identity_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(woman_female_category__gender_identity_reading, '6d697b96-b879-4241-a7c6-f827f121e9e0').
narrative_ontology:cs_kernel_codification('6d697b96-b879-4241-a7c6-f827f121e9e0', formalized).
narrative_ontology:cs_authority_grounding('6d697b96-b879-4241-a7c6-f827f121e9e0', distributed).
narrative_ontology:cs_reading_relation('6d697b96-b879-4241-a7c6-f827f121e9e0', woman_female_category__sex_biology_reading, coexists_with).
narrative_ontology:cs_reading_relation('6d697b96-b879-4241-a7c6-f827f121e9e0', woman_female_category__hybrid_contextual_reading, influences).
narrative_ontology:cs_axiom('6d697b96-b879-4241-a7c6-f827f121e9e0', foundational, self_attested_identity_dispositive).
narrative_ontology:cs_axiom_status(self_attested_identity_dispositive, holdable).
narrative_ontology:cs_axiom_grounding('6d697b96-b879-4241-a7c6-f827f121e9e0', self_attested_identity_dispositive, deontological).
narrative_ontology:cs_axiom('6d697b96-b879-4241-a7c6-f827f121e9e0', secondary, sex_classification_inflicts_recognition_harms).
narrative_ontology:cs_axiom_status(sex_classification_inflicts_recognition_harms, holdable).
narrative_ontology:cs_axiom_grounding('6d697b96-b879-4241-a7c6-f827f121e9e0', sex_classification_inflicts_recognition_harms, empirically_contingent).
narrative_ontology:cs_reference_frame('6d697b96-b879-4241-a7c6-f827f121e9e0', self_declared_identity_framework).
narrative_ontology:cs_drift_state('6d697b96-b879-4241-a7c6-f827f121e9e0', contemporary_contested_backlash_era, gap(repudiation_pressure, substantial, true)).
narrative_ontology:cs_created_at('6d697b96-b879-4241-a7c6-f827f121e9e0', '').
narrative_ontology:cs_kernel_id(woman_female_category__gender_identity_reading, woman_female_category).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(woman_female_category__gender_identity_reading, statutory_sex_recording_agencies).
narrative_ontology:constraint_beneficiary(woman_female_category__gender_identity_reading, single_sex_service_operators).
narrative_ontology:constraint_beneficiary(woman_female_category__gender_identity_reading, gender_critical_feminist_advocacy).
narrative_ontology:constraint_victim(woman_female_category__gender_identity_reading, trans_women).
narrative_ontology:constraint_victim(woman_female_category__gender_identity_reading, intersex_people).
narrative_ontology:constraint_victim(woman_female_category__gender_identity_reading, trans_men_and_nonbinary_people).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Vital-records offices, registrars, and the courts that assign and amend the legal sex marker on birth certificates and identity documents. They apply statutory criteria (often a diagnosis, sometimes a surgical requirement) and decide whether an amended marker is recognized. Their authority rests on the marker remaining a definitive administrative record; they are simultaneously bound by the statutes and rulings that define it, so they administer a rule they cannot unilaterally abandon.
narrative_ontology:constraint_stakeholder(woman_female_category__gender_identity_reading, statutory_sex_recording_agencies, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(woman_female_category__gender_identity_reading, statutory_sex_recording_agencies, beneficiary).

% Clinicians, psychiatric gatekeepers, and specialist boards who certify sex or diagnose gender incongruence. Under verification regimes they hold the power to grant or withhold documentation; professional guidelines now compete with statutory requirements, and their authority is at once a service and a toll gate.
narrative_ontology:constraint_stakeholder(woman_female_category__gender_identity_reading, medical_sex_determination_clinicians, agenda_setter,
    organized, biographical, constrained, national).

% Shelters, prisons, sports federations, changing rooms, and sex-specific wards that organize provision by sex. A binary legal marker gives them a simple, defensible admission rule and shields them from liability; they also absorb the cost of disputes, litigation, and political conflict over who is admitted. Their interest in the marker is administrative and protective at once.
narrative_ontology:constraint_stakeholder(woman_female_category__gender_identity_reading, single_sex_service_operators, beneficiary,
    institutional, biographical, constrained, national).

% Organizations and coalitions arguing that woman is a sex class and that female-only provision must be defined by biology. The sex-based regime vindicates their central claim and supplies their institutional purpose and donor base. They can abandon particular campaigns but not the argument without dissolving the position.
narrative_ontology:constraint_stakeholder(woman_female_category__gender_identity_reading, gender_critical_feminist_advocacy, beneficiary,
    organized, generational, mobile, national).

% Identify as women without having been assigned female at birth. They carry documentation burdens, exclusion from women-only services, heightened scrutiny in public facilities, and elevated violence risk. Exit is not available: their identity is the thing under dispute, and concealment only trades one cost for another.
narrative_ontology:constraint_stakeholder(woman_female_category__gender_identity_reading, trans_women, payer,
    moderate, biographical, constrained, national).

% Born with sex characteristics that do not fit the binary. They are classified at birth, often subjected to medically unnecessary surgery and lifelong record correction, and have no voice in the assignment. The regime's need for an unambiguous marker is administered on their bodies before they can consent.
narrative_ontology:constraint_stakeholder(woman_female_category__gender_identity_reading, intersex_people, payer,
    powerless, biographical, trapped, national).

% Identify outside their assigned category, or as men while retaining reproductive anatomy. The same regime misclassifies them, they are often caught in the enforcement of female-only provision, and marker-based systems erase their reproductive and medical needs. Nonbinary people have no available marker at all.
narrative_ontology:constraint_stakeholder(woman_female_category__gender_identity_reading, trans_men_and_nonbinary_people, payer,
    moderate, biographical, constrained, national).

% Adjudicate challenges to marker regimes, taking testimony from the other seats and weighing dignity claims against asserted state interests in administrability and sex-segregated provision. Their rulings can redefine the constraint's scope. They are neither its payer nor its beneficiary, though their legitimacy depends on the settlement they produce.
narrative_ontology:constraint_stakeholder(woman_female_category__gender_identity_reading, constitutional_and_human_rights_courts, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(woman_female_category__gender_identity_reading, diffuse).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Supplies a stable, verifiable sex class for administrative records, sex-specific and reproductive medicine, sex-segregated services (shelters, prisons, wards, changing rooms), competitive sport, and public-health statistics. Each of these systems must be able to answer who counts as female in its domain.
% TRANSFER_FUNCTION: Moves legal recognition, access to female-designated spaces and services, and the authority to define the category from people whose internal identity does not match their assigned sex toward people whose assigned sex does, and confirms administrative and professional authority on the classifying institutions.
% ABSENT_VOICES: Intersex infants and children, classified and often surgically altered before they can speak; incarcerated and institutionalized people, whose marker is administered by custodial authorities; people in jurisdictions with no recognition pathway or no legal standing to challenge; and trans people who pass and therefore stay silent about the costs they continue to bear.
% DISAPPEARANCE_RATIONALE: If the legal sex marker ceased to be dispositive overnight, vital records, prisons, shelters, sports categories, and sex-specific medicine would all have to be re-specified and re-litigated, and the political coalition organized around the sex class would lose its object. The rearrangement would be uneven: reproductive medicine would reorganize around clinical criteria rather than collapse, while custodial and sporting provision would enter open conflict.
% FOUNDING_PROBLEM: Administrative states needed an unambiguous, cheaply verifiable sex class for inheritance, marriage, conscription, custodial segregation, and reproductive medicine, in a world where the marker was rarely contested and expensive to challenge.
% FOUNDING_PROBLEM_CORROBORATION: Bodies outside the beneficiary set attest the problem has shifted: endocrine and human-rights professional societies, the ICD-11 revision, intersex advocacy, and several human-rights courts hold that administrative need can be met by self-declaration plus a separate confidential medical record, and that the binary record itself causes harm. Sports federations and gender-critical organizations attest the problem remains live for sex-segregated competition and provision. Courts have split jurisdiction by jurisdiction, and no seat in the dispute is disinterested.
narrative_ontology:disappearance_verdict(woman_female_category__gender_identity_reading, world_rearranges).
narrative_ontology:founding_problem_status(woman_female_category__gender_identity_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(woman_female_category__gender_identity_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(woman_female_category__gender_identity_reading, 'none', 1).
narrative_ontology:epsilon_provenance(woman_female_category__gender_identity_reading, 0.66, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(woman_female_category__gender_identity_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(woman_female_category__gender_identity_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(woman_female_category__gender_identity_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.66) is authored from the identity reading's seat: the marker regime imposes documentation requirements, forced medicalization, exclusion from services, and public scrutiny on people whose identity does not match their assignment, and those burdens are not proportional to any service the regime renders them. Suppression (0.74) is higher because persistence depends on active enforcement rather than consent: statutory criteria, clinical gatekeeping, custodial administration, and admission rules that cannot be opted out of. Accessibility collapse (0.42) is moderate: recognition pathways, courts, and parallel provision exist in many jurisdictions, so alternatives are constrained rather than eliminated. Resistance (0.71) reflects sustained, organized opposition from those classified against their say-so. Theater ratio (0.32) is moderate and rising across the interval: verification rituals accumulate while their protective function is increasingly unestablished. The temporal series run on one shared grid so each metric is authored at every examined time point; the suppression series is tracked because enforcement capacity genuinely rose, fell after recognition reform, and rose again with recent restrictive legislation. The claimed type and the metrics are authored independently: tangled_rope is claimed because a genuine coordination function and genuine asymmetric extraction coexist in one structure, and the metric values are what they are regardless of that claim.
 *
 * PERSPECTIVAL GAP:
 *   The seats diverge structurally. From the recording agencies' seat the regime is a rule-of-law function they administer under statute and cannot simply abandon. From the service operators' seat it is a liability shield and an admission rule that works. From the gender-critical advocacy seat it is the vindication of a political claim about what women are. From the trans-women and intersex seats the same structure is an administered judgment about their bodies, made by others, from which they cannot exit. The engine computes each seat's classification from power, exit options, and directionality; this text does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries (recording agencies, single-sex service operators, gender-critical advocacy) derive low d: the regime confirms their authority, simplifies their admissions, or vindicates their claim. Victims (trans women, intersex people, trans men and nonbinary people) derive high d: they carry documentation burdens, exclusion, and medicalized scrutiny, with constrained or absent exit. Intersex people sit closest to the full-target end because they are classified before they can contest it (trapped). Trans women sit near the target end but not at it: organized advocacy and recognition pathways give them some leverage, hence constrained rather than trapped. Courts sit near the analytical midpoint; they neither collect nor pay, though their rulings redistribute both.
 *
 * MANDATROPHY ANALYSIS:
 *   The sex marker was built for an administrative world of cheap verification and low contestation; that mandate is now contested rather than plainly dead. This reading's case is that the mandate is obsolete for most social and legal purposes and survives because concentrated beneficiaries defend it, while the coordination it still performs (reproductive medicine, some protective provision) could be preserved on narrower clinical grounds. The opposing seats hold that the mandate remains live wherever sex segregation carries real stakes. Because the two accounts differ on whether the founding problem is dead or live, founding_problem_status is authored contested rather than dead: a dead status paired with a world_rearranges verdict would trip the mismatch consumer's capture flag, and the evidence here does not support asserting that over either seat's testimony. A note on the identity-coordination Boltzmann floor: it is deliberately conservative, and a category system that coordinates membership is exactly the kind of constraint that could use identity framing as a cover story, so excess extraction above the floor should be flagged for review rather than excused by the coordination type.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This constraint is one reading of the kernel woman_female_category. Where is the disagreement located structurally: in the classifying criterion (identity vs. sex), in whether context may select among criteria, or in the normative weight assigned to recognition harms versus sex-segregated protective interests?',
    'Compare this reading''s structural data (beneficiary and victim sets, exit options, epsilon) with that authored by the sibling readings over the same referent. Full resolution is not expected, since the disagreement includes normative premises, but the comparison locates which element actually differs.',
    'If the disagreement is primarily normative (weighting harms), the readings coexist and each classification is stable. If it is primarily empirical (what identity is, what sex segregation protects), evidence could move one reading''s epsilon.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Committer-axis omega recording the kernel, this reading, and where the sibling readings diverge.').

omega_variable(
    recognition_harm_measurement,
    'How should dignity and recognition harms be measured against the regime''s protective and administrative benefits?',
    'Pre-registered outcome studies on mental health, violence, and service access comparing self-declaration regimes with verification regimes across jurisdictions, plus cost accounting of the administrative burden imposed on the classified.',
    'If recognition harms dominate, extractiveness rises toward the snare end and the coordination story becomes cover. If protective benefits dominate in some domains, the hybrid reading gains support and this reading''s universal applicability narrows.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(recognition_harm_measurement, empirical, 'Whether recognition harm or protective benefit is the larger measured term.').

omega_variable(
    sex_segregated_domain_carveouts,
    'Should any domains (competitive sport, prisons, shelters, obstetric care) remain organized by sex regardless of how the social and legal category is defined?',
    'Domain-specific empirical review plus normative deliberation; different answers may hold in different domains, so the omega may resolve unevenly rather than globally.',
    'If carve-outs are justified, this reading governs social and legal recognition while the sex-biology reading governs those domains, which is the hybrid reading''s position. If not, this reading governs throughout.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(sex_segregated_domain_carveouts, preference, 'Whether context-specific sex-based classes survive the identity criterion.').

omega_variable(
    suppression_mechanism_structural_or_internalized,
    'Is the suppression this regime exercises structural (documentation, law, admission rules) or internalized (people forgo disclosure, conceal, or accept misclassification)?',
    'Post-reform trajectory: if suppression-driven outcomes persist after legal barriers fall, the residual is internalized. Survey and clinical data on concealment rates before and after recognition reform.',
    'If largely internalized, effective suppression is higher than the structural measure and persists after formal exit, raising the target-side directionality for the affected seats.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_structural_or_internalized, empirical, 'Structural vs. internalized component of the regime''s suppression.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(woman_female_category__gender_identity_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(woma_tr_t0, woman_female_category__gender_identity_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(woma_tr_t6, woman_female_category__gender_identity_reading, theater_ratio, 6, 0.22).
narrative_ontology:measurement(woma_tr_t12, woman_female_category__gender_identity_reading, theater_ratio, 12, 0.25).
narrative_ontology:measurement(woma_tr_t18, woman_female_category__gender_identity_reading, theater_ratio, 18, 0.28).
narrative_ontology:measurement(woma_tr_t24, woman_female_category__gender_identity_reading, theater_ratio, 24, 0.3).
narrative_ontology:measurement(woma_tr_t30, woman_female_category__gender_identity_reading, theater_ratio, 30, 0.32).

% Extraction over time
narrative_ontology:measurement(woma_be_t0, woman_female_category__gender_identity_reading, base_extractiveness, 0, 0.74).
narrative_ontology:measurement(woma_be_t6, woman_female_category__gender_identity_reading, base_extractiveness, 6, 0.7).
narrative_ontology:measurement(woma_be_t12, woman_female_category__gender_identity_reading, base_extractiveness, 12, 0.62).
narrative_ontology:measurement(woma_be_t18, woman_female_category__gender_identity_reading, base_extractiveness, 18, 0.55).
narrative_ontology:measurement(woma_be_t24, woman_female_category__gender_identity_reading, base_extractiveness, 24, 0.58).
narrative_ontology:measurement(woma_be_t30, woman_female_category__gender_identity_reading, base_extractiveness, 30, 0.66).

% Suppression requirement over time
narrative_ontology:measurement(woma_su_t0, woman_female_category__gender_identity_reading, suppression_requirement, 0, 0.84).
narrative_ontology:measurement(woma_su_t6, woman_female_category__gender_identity_reading, suppression_requirement, 6, 0.8).
narrative_ontology:measurement(woma_su_t12, woman_female_category__gender_identity_reading, suppression_requirement, 12, 0.72).
narrative_ontology:measurement(woma_su_t18, woman_female_category__gender_identity_reading, suppression_requirement, 18, 0.61).
narrative_ontology:measurement(woma_su_t24, woman_female_category__gender_identity_reading, suppression_requirement, 24, 0.66).
narrative_ontology:measurement(woma_su_t30, woman_female_category__gender_identity_reading, suppression_requirement, 30, 0.74).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(woman_female_category__gender_identity_reading, identity_coordination).
narrative_ontology:affects_constraint(woman_female_category__gender_identity_reading, woman_female_category__sex_biology_reading).
narrative_ontology:affects_constraint(woman_female_category__gender_identity_reading, woman_female_category__hybrid_contextual_reading).

% DUAL FORMULATION NOTE:
% Decomposition of the woman_female_category kernel into three linked constraints, one per declared reading. Each shares the same referent (the standing sex-classification arrangement) but authors its own epsilon by its own lights, per epsilon-invariance: a sex-biology reading sees the arrangement as largely benign or natural, a gender-identity reading sees substantial asymmetric extraction, a hybrid reading sees the extraction concentrated in the domains where context does not select the criterion. The readings are not variants of one another and their metrics are not averaged.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

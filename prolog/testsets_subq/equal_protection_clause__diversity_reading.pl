% ============================================================================
% CONSTRAINT STORY: equal_protection_clause__diversity_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [CONTESTED]
% ============================================================================

:- module(constraint_equal_protection_clause__diversity_reading, []).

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
    narrative_ontology:measurement_basis/2,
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
 *   constraint_id: equal_protection_clause__diversity_reading
 *   human_readable: Race-Conscious Admissions Justified by Educational Diversity
 *   domain: constitutional_law/education_policy
 *
 * SUMMARY:
 *   This story is one reading of the equal protection kernel: the reading
 *   under which race-conscious admissions are constitutionally permitted when
 *   they serve a compelling interest in the educational benefits of a diverse
 *   student body, provided the means are narrowly tailored (no quotas,
 *   individualized review, periodic reconsideration). The arrangement it
 *   describes is concrete: selective institutions weigh race as one factor
 *   among many when composing each entering class; every applicant is
 *   classified by race inside the process; and the claimed benefit runs to
 *   the whole enrolled cohort while the classification cost runs only to the
 *   identified students. KEY AGENTS (by structural relationship):
 *   selective_university_administrations - primary agenda setter and
 *   institutional beneficiary (institutional/constrained), administers the
 *   classification and defends it; enrolled_classroom_cohorts - claimed
 *   beneficiary (moderate/constrained), receives the promised learning
 *   environment at no classification cost; race_conscious_admittees - payer
 *   and secondary beneficiary (powerless/identity_locked), admitted through
 *   the classification and carrying its identity cost; displaced_applicants -
 *   payer (moderate/constrained), denied seats in the same process;
 *   civil_rights_advocacy_organizations - beneficiary and secondary agenda
 *   setter (organized/mobile), litigate the doctrine's shape;
 *   under_resourced_public_school_students - excluded (powerless/trapped),
 *   never reach the pipeline where the interest operates;
 *   federal_reviewing_courts - analytical observer
 *   (institutional/analytical), adjudicate the compelling-interest and
 *   narrow-tailoring tests.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(equal_protection_clause__diversity_reading, 0.45).
domain_priors:suppression_score(equal_protection_clause__diversity_reading, 0.58).
domain_priors:theater_ratio(equal_protection_clause__diversity_reading, 0.52).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(equal_protection_clause__diversity_reading, extractiveness, 0.45).
narrative_ontology:constraint_metric(equal_protection_clause__diversity_reading, suppression_requirement, 0.58).
narrative_ontology:constraint_metric(equal_protection_clause__diversity_reading, theater_ratio, 0.52).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(equal_protection_clause__diversity_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(equal_protection_clause__diversity_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(equal_protection_clause__diversity_reading, tangled_rope).
narrative_ontology:human_readable(equal_protection_clause__diversity_reading, "Race-Conscious Admissions Justified by Educational Diversity").
narrative_ontology:topic_domain(equal_protection_clause__diversity_reading, "constitutional_law/education_policy").

domain_priors:requires_active_enforcement(equal_protection_clause__diversity_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(equal_protection_clause__diversity_reading, '211d1c53-c958-447f-993c-6cd04d6403ba').
narrative_ontology:cs_kernel_codification('211d1c53-c958-447f-993c-6cd04d6403ba', fixed_text).
narrative_ontology:cs_authority_grounding('211d1c53-c958-447f-993c-6cd04d6403ba', lineage).
narrative_ontology:cs_interpretation_layer_present('211d1c53-c958-447f-993c-6cd04d6403ba').
narrative_ontology:cs_reading_relation('211d1c53-c958-447f-993c-6cd04d6403ba', equal_protection_clause__colorblind_reading, forecloses).
narrative_ontology:cs_reading_relation('211d1c53-c958-447f-993c-6cd04d6403ba', equal_protection_clause__remedial_reading, influences).
narrative_ontology:cs_axiom('211d1c53-c958-447f-993c-6cd04d6403ba', foundational, diverse_learning_environment_is_compelling_interest).
narrative_ontology:cs_axiom_status(diverse_learning_environment_is_compelling_interest, holdable).
narrative_ontology:cs_axiom_grounding('211d1c53-c958-447f-993c-6cd04d6403ba', diverse_learning_environment_is_compelling_interest, instrumental).
narrative_ontology:cs_axiom('211d1c53-c958-447f-993c-6cd04d6403ba', secondary, holistic_review_mitigates_group_classification_harm).
narrative_ontology:cs_axiom_status(holistic_review_mitigates_group_classification_harm, holdable).
narrative_ontology:cs_axiom_grounding('211d1c53-c958-447f-993c-6cd04d6403ba', holistic_review_mitigates_group_classification_harm, empirically_contingent).
narrative_ontology:cs_reference_frame('211d1c53-c958-447f-993c-6cd04d6403ba', pluralistic_deliberative_democracy).
narrative_ontology:cs_drift_state('211d1c53-c958-447f-993c-6cd04d6403ba', post_sffa_2023, gap(repudiation_pressure, severe, true)).
narrative_ontology:cs_created_at('211d1c53-c958-447f-993c-6cd04d6403ba', '').
narrative_ontology:cs_kernel_id(equal_protection_clause__diversity_reading, equal_protection_clause).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(equal_protection_clause__diversity_reading, enrolled_classroom_cohorts).
narrative_ontology:constraint_beneficiary(equal_protection_clause__diversity_reading, selective_university_administrations).
narrative_ontology:constraint_victim(equal_protection_clause__diversity_reading, race_conscious_admittees).
narrative_ontology:constraint_victim(equal_protection_clause__diversity_reading, displaced_applicants).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(equal_protection_clause__diversity_reading, race_conscious_admittees).
narrative_ontology:constraint_beneficiary(equal_protection_clause__diversity_reading, civil_rights_advocacy_organizations).
narrative_ontology:constraint_vindicates(equal_protection_clause__diversity_reading, holistic_individualized_review).
narrative_ontology:constraint_vindicates(equal_protection_clause__diversity_reading, critical_mass_is_not_a_quota).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Own the admissions process and set the criteria that classify each applicant by race. They gain a class composed toward their institutional goals, the ability to claim a public educational mission, and wide discretion over who is admitted. Their exposure is litigation: every cycle is discoverable and must be defended in court. Abandoning the practice means giving up compositional goals and competing for students without the tool.
narrative_ontology:constraint_stakeholder(equal_protection_clause__diversity_reading, selective_university_administrations, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(equal_protection_clause__diversity_reading, selective_university_administrations, beneficiary).

% Attend the institution and receive the heterogeneous learning environment the policy is meant to produce. Their own race did not decide their admission, so they bear no classification cost, and the benefit they receive is diffuse and difficult to attribute to any single admission decision. They have no formal voice in the process that composes their class.
narrative_ontology:constraint_stakeholder(equal_protection_clause__diversity_reading, enrolled_classroom_cohorts, beneficiary,
    moderate, biographical, constrained, national).

% Are admitted through a process in which their racial category was weighed. They receive a seat, but their individual record is read as an instance of a group, and the credential carries the standing suspicion that it was conferred on group grounds. They cannot exit the category: the classification attaches to who they are and follows them through the institution. The structure gives them no way to decline the reading, and no institution asks whether they would.
narrative_ontology:constraint_stakeholder(equal_protection_clause__diversity_reading, race_conscious_admittees, payer,
    powerless, biographical, identity_locked, national).
narrative_ontology:stakeholder_secondary_role(equal_protection_clause__diversity_reading, race_conscious_admittees, beneficiary).

% Lose seats in a competition where composition goals offset individual indices; many hold stronger academic records than admitted students from preferred categories. They can apply elsewhere, but the same practice governs most selective institutions. Their only real recourse is organized litigation, which takes years, requires standing, and requires resources most applicants do not have.
narrative_ontology:constraint_stakeholder(equal_protection_clause__diversity_reading, displaced_applicants, payer,
    moderate, biographical, constrained, national).

% Litigate in defense of the policy, mobilize coalition support, and supply the legal theory courts evaluate. They gain institutional mission and funder alignment from the doctrine's survival. They are mobile: when one doctrinal avenue closes they can shift strategy, jurisdiction, or emphasis.
narrative_ontology:constraint_stakeholder(equal_protection_clause__diversity_reading, civil_rights_advocacy_organizations, beneficiary,
    organized, biographical, mobile, national).
narrative_ontology:stakeholder_secondary_role(equal_protection_clause__diversity_reading, civil_rights_advocacy_organizations, agenda_setter).

% Attend schools that do not prepare students for selective admissions at all. The diversity interest governs a small number of seats at elite institutions while the educational inequality that determines who reaches those institutions is untouched. They have no standing in the debate and no realistic path into the pipeline it governs.
narrative_ontology:constraint_stakeholder(equal_protection_clause__diversity_reading, under_resourced_public_school_students, excluded,
    powerless, generational, trapped, local).

% Adjudicate the compelling-interest and narrow-tailoring questions, weigh the parties' evidence, and can alter or end the practice. They neither collect from nor pay for the arrangement. Their horizon is generational because the doctrinal rules they set outlast the individual cases that produce them.
narrative_ontology:constraint_stakeholder(equal_protection_clause__diversity_reading, federal_reviewing_courts, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(equal_protection_clause__diversity_reading, selective_university_administrations).
narrative_ontology:fixing_cost_class(equal_protection_clause__diversity_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides one administrable framework under which pluralistic educational institutions can compose student bodies for pedagogical aims: a shared classification procedure for applicants, a reviewable standard for courts, and a stated public good (a diverse learning environment) that justifies differential treatment.
% TRANSFER_FUNCTION: Moves scarce admission slots and institutional discretion toward the composing institution and the enrolled cohort; moves the burden of group classification onto the students whose race is read; and moves denied opportunity away from applicants who fall outside the preferred composition.
% ABSENT_VOICES: Students at under-resourced schools who never reach the selective pipeline, and individual applicants who object to being classified by race but lack the standing, resources, or organization to be heard. Both are named as excluded seats. The first would raise questions about educational inequality the doctrine does not address; the second about the terms on which they are considered.
% DISAPPEARANCE_RATIONALE: Admissions criteria, litigation strategy, institutional composition goals, and the identity burden carried by admitted students would all change. Institutions would fall back on race-neutral proxies or accept different classes, and the claimed pedagogical benefit would become untestable rather than false.
% FOUNDING_PROBLEM: Selective institutions were homogeneous and had excluded minority students by explicit policy. The doctrine was articulated to let institutions build diverse learning environments while answering the objection that racial classification is inherently invidious: it required a compelling interest, individualized review, and no quotas.
% FOUNDING_PROBLEM_CORROBORATION: The institutions and their advocacy organizations attest the problem is still live, citing compositional gaps and research on diversity's benefits. Outside the beneficiary set, dissenting and majority opinions in the 2023 holding, independent empirical critics, and state electorates that banned the practice attest either that race-neutral means suffice or that the classification was never the problem's solution. No party disputes the exclusionary origin; the dispute is whether it remains the operative problem.
narrative_ontology:disappearance_verdict(equal_protection_clause__diversity_reading, world_rearranges).
narrative_ontology:founding_problem_status(equal_protection_clause__diversity_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(equal_protection_clause__diversity_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(equal_protection_clause__diversity_reading, 'none', 1).
narrative_ontology:epsilon_provenance(equal_protection_clause__diversity_reading, 0.45, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(equal_protection_clause__diversity_reading_tests).
:- end_tests(equal_protection_clause__diversity_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored for the arrangement as it operates, assessed by this reading's own lights. Extractiveness is moderate (0.45): the transferred good is real (seats, institutional capacity, classroom environment) but bounded by narrow tailoring, and the number of losers is small relative to the population governed. Suppression runs higher (0.58) because the classification is not opt-out: every applicant is race-identified inside the process, and within an adopting institution race-neutral alternatives are foreclosed until the institution demonstrates they are unworkable. Theater is substantial and rising (0.22 to 0.52): the 'individualized holistic review' claim and the never-enforced twenty-five-year expectation are performative layers over what statistical discovery repeatedly showed to be mechanically operating tips. Accessibility collapse is moderate (0.45): race-neutral alternatives (percentage plans, socioeconomic proxies) demonstrably persisted, which is precisely why narrow tailoring kept biting. Resistance is high (0.60): ballot initiatives, state bans, and sustained litigation from outside the beneficiary set. The temporal record runs on one shared six-point grid (0 = the doctrine's authorizing era, 45 = its formal repudiation), so no metric is silently backfilled at earlier times.
 *
 * PERSPECTIVAL GAP:
 *   From the administration's seat the arrangement is coordination it built and maintains for a public good; from the classified admittee's seat the same structure delivers an identity burden alongside an opportunity; from the displaced applicant's seat it is a group-based transfer of a scarce good. The engine computes these per-seat divergences from the structural data; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Administrations sit nearest the beneficiary pole: they set the classification criteria, hold discretion over composition, and acquire legitimacy for the resulting class - which is why gain_flow names that seat. Enrolled cohorts sit symmetric-to-beneficiary: they receive the claimed pedagogical good at zero classification cost. Race-conscious admittees sit nearer the target pole than their admission suggests: they receive a seat, but their record is read as a group instance and the category attaches to identity, so exit is unavailable (identity_locked). Displaced applicants are targets: they bear the opportunity cost with no offsetting benefit, though their exit is constrained rather than trapped because litigation and alternative institutions exist. Advocacy organizations are beneficiaries with agenda-setting capacity. Under-resourced public school students are neither in nor out of the transfer - they are excluded from the pipeline. Courts are analytical: they neither collect nor pay.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification prevents mislabeling in both directions. Because a real coordination function exists - a common administrable process, genuine pedagogical goods, a reviewable legal standard - the arrangement is not pure extraction. Because the classification cost falls on the identified students while discretion accrues to the institution, it is not pure coordination either. The theater ratio is the diagnostic that keeps this from being read as a healthy cooperative arrangement: as the performative layer grew, the coordination claims became less load-bearing while the classification apparatus stayed fully staffed. Mandatrophy is not asserted at base_properties: the founding problem is contested, not dead, and the 2023 repudiation is an authority event, not a demonstration that the underlying educational question was settled.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This constraint is the diversity_reading of the equal_protection_clause kernel - which structural element is it that the sibling readings actually dispute?',
    'Compare the three readings'' constraints field by field: the disagreement localizes to (a) the justification structure for racial classification, (b) the beneficiary set, and (c) the temporal structure of the interest.',
    'If the kernel''s authoritative reading shifts, this story''s beneficiary set, baseline extractiveness, and claimed type all change - each reading is a separate constraint with its own stable value.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Locates this reading''s structural position within the equal_protection_clause kernel.').

omega_variable(
    minority_students_beneficiary_or_means,
    'Are the students admitted under the diversity rationale beneficiaries of the policy, or its instrumental means?',
    'Track post-admission outcomes for classified students: belonging, stigma, graduation, and the support actually provided. If the educational benefit accrues to the whole cohort while the admitted students bear identity costs without additional institutional support, the means reading is supported.',
    'If means, the extraction concentrates on the payer seat and the ''all students benefit'' framing functions as cover, pushing the profile toward a pure-extraction reading. If genuine beneficiaries, the hybrid coordination story is strengthened.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(minority_students_beneficiary_or_means, empirical, 'Whether classified admittees are beneficiaries or instruments of the diversity interest.').

omega_variable(
    diversity_benefit_magnitude,
    'Do diverse learning environments produce measurable educational benefits for all students, and are race-conscious admissions necessary to achieve them?',
    'Longitudinal comparison of students at institutions with and without race-conscious admissions (natural experiments from state bans), paired with evaluation of race-neutral alternatives such as percentage plans and socioeconomic preference.',
    'Small or race-neutrally achievable benefits weaken the compelling interest and leave the extraction unjustified by coordination. Large and non-substitutable benefits establish a substantial coordination component.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(diversity_benefit_magnitude, empirical, 'Whether the compelling interest''s empirical premise holds and whether the means are necessary.').

omega_variable(
    permanence_vs_transition,
    'Is the diversity interest a permanent structural feature of education or a transitional measure?',
    'Check whether any institution has voluntarily retired race-conscious admissions after meeting its compositional goals, against the declared twenty-five-year expectation and subsequent practice.',
    'If permanent, no sunset clause is honest and the scaffold reading of this constraint is excluded. If transitional, has_sunset_clause should be true and the profile shifts toward temporary support.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(permanence_vs_transition, conceptual, 'Whether the interest carries a sunset or is claimed as permanent.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(equal_protection_clause__diversity_reading, 0, 45).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(equa_tr_t0, equal_protection_clause__diversity_reading, theater_ratio, 0, 0.22).
narrative_ontology:measurement_basis(equa_tr_t0, observed).
narrative_ontology:measurement(equa_tr_t9, equal_protection_clause__diversity_reading, theater_ratio, 9, 0.28).
narrative_ontology:measurement_basis(equa_tr_t9, observed).
narrative_ontology:measurement(equa_tr_t18, equal_protection_clause__diversity_reading, theater_ratio, 18, 0.33).
narrative_ontology:measurement_basis(equa_tr_t18, observed).
narrative_ontology:measurement(equa_tr_t27, equal_protection_clause__diversity_reading, theater_ratio, 27, 0.4).
narrative_ontology:measurement_basis(equa_tr_t27, observed).
narrative_ontology:measurement(equa_tr_t36, equal_protection_clause__diversity_reading, theater_ratio, 36, 0.46).
narrative_ontology:measurement_basis(equa_tr_t36, observed).
narrative_ontology:measurement(equa_tr_t45, equal_protection_clause__diversity_reading, theater_ratio, 45, 0.52).
narrative_ontology:measurement_basis(equa_tr_t45, observed).

% Extraction over time
narrative_ontology:measurement(equa_be_t0, equal_protection_clause__diversity_reading, base_extractiveness, 0, 0.52).
narrative_ontology:measurement_basis(equa_be_t0, observed).
narrative_ontology:measurement(equa_be_t9, equal_protection_clause__diversity_reading, base_extractiveness, 9, 0.49).
narrative_ontology:measurement_basis(equa_be_t9, observed).
narrative_ontology:measurement(equa_be_t18, equal_protection_clause__diversity_reading, base_extractiveness, 18, 0.45).
narrative_ontology:measurement_basis(equa_be_t18, observed).
narrative_ontology:measurement(equa_be_t27, equal_protection_clause__diversity_reading, base_extractiveness, 27, 0.42).
narrative_ontology:measurement_basis(equa_be_t27, observed).
narrative_ontology:measurement(equa_be_t36, equal_protection_clause__diversity_reading, base_extractiveness, 36, 0.44).
narrative_ontology:measurement_basis(equa_be_t36, observed).
narrative_ontology:measurement(equa_be_t45, equal_protection_clause__diversity_reading, base_extractiveness, 45, 0.45).
narrative_ontology:measurement_basis(equa_be_t45, observed).

% Suppression requirement over time
narrative_ontology:measurement(equa_su_t0, equal_protection_clause__diversity_reading, suppression_requirement, 0, 0.34).
narrative_ontology:measurement_basis(equa_su_t0, observed).
narrative_ontology:measurement(equa_su_t9, equal_protection_clause__diversity_reading, suppression_requirement, 9, 0.42).
narrative_ontology:measurement_basis(equa_su_t9, observed).
narrative_ontology:measurement(equa_su_t18, equal_protection_clause__diversity_reading, suppression_requirement, 18, 0.5).
narrative_ontology:measurement_basis(equa_su_t18, observed).
narrative_ontology:measurement(equa_su_t27, equal_protection_clause__diversity_reading, suppression_requirement, 27, 0.56).
narrative_ontology:measurement_basis(equa_su_t27, observed).
narrative_ontology:measurement(equa_su_t36, equal_protection_clause__diversity_reading, suppression_requirement, 36, 0.62).
narrative_ontology:measurement_basis(equa_su_t36, observed).
narrative_ontology:measurement(equa_su_t45, equal_protection_clause__diversity_reading, suppression_requirement, 45, 0.58).
narrative_ontology:measurement_basis(equa_su_t45, observed).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(equal_protection_clause__diversity_reading, identity_coordination).
narrative_ontology:affects_constraint(equal_protection_clause__diversity_reading, equal_protection_clause__colorblind_reading).
narrative_ontology:affects_constraint(equal_protection_clause__diversity_reading, equal_protection_clause__remedial_reading).

% DUAL FORMULATION NOTE:
% Family decomposition: the equal_protection_clause kernel is authored as three separate readings, each an invariant constraint with its own beneficiary set and metrics. This reading's value describes the diversity-based admissions arrangement assessed by its own lights - not an average across readings.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

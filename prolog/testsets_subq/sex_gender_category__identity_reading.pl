% ============================================================================
% CONSTRAINT STORY: sex_gender_category__identity_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_sex_gender_category__identity_reading, []).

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
 *   constraint_id: sex_gender_category__identity_reading
 *   human_readable: Sex/Gender Category Membership by Self-Identification
 *   domain: social/legal classification
 *
 * SUMMARY:
 *   Kernel: sex_gender_category. This story is the identity_reading: category
 *   membership is determined by a person's own declaration of gender
 *   identity. The arrangement is already instantiated in registries,
 *   employment policies, service provision and clinical pathways in some
 *   jurisdictions, and is under extension or rollback in others. The
 *   reading's own claim is recognition: the rule replaces intrusive
 *   adjudication of bodies and medical histories with a declaration. The
 *   metrics are authored independently of that claim and describe how the
 *   arrangement operates across every seat it touches, including the seats
 *   that lose a boundary they depended on and the claimants whose visibility
 *   increases the violence they face. The sibling readings (biology_reading,
 *   hybrid_reading) are separate constraints in the same family, not
 *   alternative measurements of this one.
 *
 * KEY AGENTS:
 *   - trans_women_claimants: beneficiary and bearer of costs (moderate/identity_locked) - recognized by the rule and exposed by it
 *   - nonbinary_claimants: beneficiary, partially served (moderate/identity_locked) - recognized only where a binary field is not required
 *   - women_and_girls_in_single_sex_spaces: payer (moderate/constrained) - lose the sex-based boundary in services they depend on
 *   - administrative_institutions: agenda_setter and beneficiary (institutional/constrained) - process declarations, gain a cheaper rule, carry the litigation
 *   - sex_segregated_service_operators: payer (institutional/constrained) - decide admission under conflicting duties and absorb the conflict
 *   - gender_identity_advocacy_organizations: beneficiary (organized/mobile) - draft the policies and gain standing
 *   - intersex_people: excluded (powerless/identity_locked) - classified by both readings, represented by neither
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(sex_gender_category__identity_reading, 0.47).
domain_priors:suppression_score(sex_gender_category__identity_reading, 0.52).
domain_priors:theater_ratio(sex_gender_category__identity_reading, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(sex_gender_category__identity_reading, extractiveness, 0.47).
narrative_ontology:constraint_metric(sex_gender_category__identity_reading, suppression_requirement, 0.52).
narrative_ontology:constraint_metric(sex_gender_category__identity_reading, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(sex_gender_category__identity_reading, accessibility_collapse, 0.35).
narrative_ontology:constraint_metric(sex_gender_category__identity_reading, resistance, 0.65).

% --- Constraint claim ---
narrative_ontology:constraint_claim(sex_gender_category__identity_reading, tangled_rope).
narrative_ontology:human_readable(sex_gender_category__identity_reading, "Sex/Gender Category Membership by Self-Identification").
narrative_ontology:topic_domain(sex_gender_category__identity_reading, "social/legal classification").

domain_priors:requires_active_enforcement(sex_gender_category__identity_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(sex_gender_category__identity_reading, '0f09f1f2-3859-44da-8a68-11fcd5558281').
narrative_ontology:cs_kernel_codification('0f09f1f2-3859-44da-8a68-11fcd5558281', distributed).
narrative_ontology:cs_authority_grounding('0f09f1f2-3859-44da-8a68-11fcd5558281', practice).
narrative_ontology:cs_reading_relation('0f09f1f2-3859-44da-8a68-11fcd5558281', sex_gender_category__biology_reading, forecloses).
narrative_ontology:cs_reading_relation('0f09f1f2-3859-44da-8a68-11fcd5558281', sex_gender_category__hybrid_reading, influences).
narrative_ontology:cs_axiom('0f09f1f2-3859-44da-8a68-11fcd5558281', foundational, first_person_identity_dispositive).
narrative_ontology:cs_axiom_status(first_person_identity_dispositive, holdable).
narrative_ontology:cs_axiom_grounding('0f09f1f2-3859-44da-8a68-11fcd5558281', first_person_identity_dispositive, deontological).
narrative_ontology:cs_axiom('0f09f1f2-3859-44da-8a68-11fcd5558281', secondary, medical_verification_not_required).
narrative_ontology:cs_axiom_status(medical_verification_not_required, holdable).
narrative_ontology:cs_axiom_grounding('0f09f1f2-3859-44da-8a68-11fcd5558281', medical_verification_not_required, instrumental).
narrative_ontology:cs_reference_frame('0f09f1f2-3859-44da-8a68-11fcd5558281', self_declaration_authoritative).
narrative_ontology:cs_drift_state('0f09f1f2-3859-44da-8a68-11fcd5558281', contemporary_contested_implementation, gap(repudiation_pressure, substantial, true)).
narrative_ontology:cs_created_at('0f09f1f2-3859-44da-8a68-11fcd5558281', '').
narrative_ontology:cs_kernel_id(sex_gender_category__identity_reading, sex_gender_category).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(sex_gender_category__identity_reading, trans_women_claimants).
narrative_ontology:constraint_beneficiary(sex_gender_category__identity_reading, nonbinary_claimants).
narrative_ontology:constraint_beneficiary(sex_gender_category__identity_reading, administrative_institutions).
narrative_ontology:constraint_beneficiary(sex_gender_category__identity_reading, gender_identity_advocacy_organizations).
narrative_ontology:constraint_victim(sex_gender_category__identity_reading, women_and_girls_in_single_sex_spaces).
narrative_ontology:constraint_victim(sex_gender_category__identity_reading, trans_women_claimants).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(sex_gender_category__identity_reading, sex_segregated_service_operators).
narrative_ontology:constraint_vindicates(sex_gender_category__identity_reading, first_person_identity_authority).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Declare a gender identity that registries, employers and services are now required to record. They gain legal recognition, access to women's services and spaces, and release from having to disclose medical history to be classified. The same visibility exposes them to misogyny and violence that long predates the rule; they cannot exit the category because the identity is not a role they occupy but the position from which they live. Recognition and cost land on the same people.
narrative_ontology:constraint_stakeholder(sex_gender_category__identity_reading, trans_women_claimants, beneficiary,
    moderate, biographical, identity_locked, national).
narrative_ontology:stakeholder_secondary_role(sex_gender_category__identity_reading, trans_women_claimants, payer).

% Are recognized by the rule in principle, but most registries, forms and services still require a binary declaration, so the rule serves them only where an institution has added a nonbinary option. They gain legal legibility where it exists and are pushed back into a binary field where it does not; exit is unavailable because the mismatch is with the category system itself.
narrative_ontology:constraint_stakeholder(sex_gender_category__identity_reading, nonbinary_claimants, beneficiary,
    moderate, biographical, identity_locked, national).

% Depend on sex-segregated services: shelters, hospital wards, changing rooms, prisons and sports. When membership is set by declaration, the sex composition of those spaces is no longer something they can know or choose on the basis of sex. Some can buy private alternatives; most cannot. Their objection is voiced by campaigns but is not represented among the institutions that set the rule.
narrative_ontology:constraint_stakeholder(sex_gender_category__identity_reading, women_and_girls_in_single_sex_spaces, payer,
    moderate, biographical, constrained, national).

% Registries, employers, schools and agencies process the declaration. They get a uniform, low-cost rule that replaces case-by-case adjudication and reduces their exposure for intrusive inquiries. They also carry the litigation, the complaint handling and the political risk when the rule is contested. They administer the arrangement and could change it only under legal direction.
narrative_ontology:constraint_stakeholder(sex_gender_category__identity_reading, administrative_institutions, agenda_setter,
    institutional, generational, constrained, national).

% Shelters, prisons, hospitals and sports bodies must decide admission and eligibility. They bear the duty of care to all occupants, the liability if something goes wrong, and the public dispute over every decision. Their funding and legal obligations pull them toward inclusion by declaration; their users pull them the other way. They do not set the rule but they absorb most of the conflict.
narrative_ontology:constraint_stakeholder(sex_gender_category__identity_reading, sex_segregated_service_operators, payer,
    institutional, generational, constrained, national).

% Draft the model policies that institutions adopt and litigate the exceptions. They gain standing, funding and access to policy-making as the rule spreads, and they can operate across jurisdictions where their constituents cannot. Their mandate is recognition; they are among the few seats that can move.
narrative_ontology:constraint_stakeholder(sex_gender_category__identity_reading, gender_identity_advocacy_organizations, beneficiary,
    organized, generational, mobile, national).

% Are born with sex characteristics that fit neither binary criterion and are still assigned a sex at birth, sometimes after surgery. Both the biological and the identity rules treat them as exceptions: self-declaration is asked to fit a binary field, and the biological rule classifies them by anatomy that was chosen for them. They are not represented in the contest between the readings even though their situation is where the category's construction is most visible.
narrative_ontology:constraint_stakeholder(sex_gender_category__identity_reading, intersex_people, excluded,
    powerless, biographical, identity_locked, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(sex_gender_category__identity_reading, trans_women_claimants).
narrative_ontology:fixing_cost_class(sex_gender_category__identity_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides one uniform rule for recording and acting on a person's gender across registries, employers, services and care settings, without anatomical or chromosomal testing, medical diagnosis, or repeated disclosure. It lets people be treated consistently as who they present themselves to be, and lets institutions process a declaration rather than adjudicate a case.
% TRANSFER_FUNCTION: Moves definitional authority over the category 'woman' and the sex-based protections attached to it from reproductive biology to first-person declaration. Access to women's shelters, wards, changing rooms, prisons and sports transfers from a sex-defined class to an identity-defined class; administrative cost and liability transfer from claimants to service operators; and the cost of the resulting conflict concentrates on the small visible population the rule makes legible.
% ABSENT_VOICES: Intersex people, whose bodies fit neither criterion and whose assignment is still made at birth; detransitioners who withdrew a declaration; and the women in sex-segregated services whose objection is voiced by organized campaigns but is not represented among the institutions that set the rule. Their objections would concern the binary itself, the difficulty of reversing recognition, and the loss of a sex-based boundary.
% DISAPPEARANCE_RATIONALE: If self-identification vanished overnight, registries would fall back to birth-record sex, service operators would re-adopt sex-based admission policies, and everyone recognized by declaration alone would lose legal recognition and access at once. The category boundary would not disappear; it would be re-adjudicated by the other readings, and the people recognized under this rule would bear the transition cost.
% FOUNDING_PROBLEM: Legal and social classification formerly required intrusive adjudication: anatomical or chromosomal verification, psychiatric diagnosis, sterilization or divorce requirements in some jurisdictions, and repeated disclosure to access services. Self-identification was proposed as a simpler, less intrusive and more accurate rule for the ordinary case.
% FOUNDING_PROBLEM_CORROBORATION: Trans advocacy organizations, human rights bodies and several professional psychology and medical associations attest that the disclosure and diagnosis burden is live and harmful. Women's organizations, some clinicians and several governments attest that the founding problem is boundary maintenance and that declaration solves classification while creating it. No corroborating source outside the benefiting parties treats the founding problem as settled; the parties dispute whether the classification burden or the boundary was the real problem.
narrative_ontology:disappearance_verdict(sex_gender_category__identity_reading, world_rearranges).
narrative_ontology:founding_problem_status(sex_gender_category__identity_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(sex_gender_category__identity_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(sex_gender_category__identity_reading, 'none', 1).
narrative_ontology:epsilon_provenance(sex_gender_category__identity_reading, 0.47, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(sex_gender_category__identity_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(sex_gender_category__identity_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(sex_gender_category__identity_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.47): the rule redistributes a scarce protective good - the sex composition of shelters, wards, prisons, changing rooms and sports - and concentrates conflict on a small visible population. It is not a rent stream: no seat captures a surplus, and the claimants bear part of the cost themselves. Suppression (0.52): adopting institutions foreclose sex-based admission alternatives, professional dissent carries sanction, and access depends on a recorded declaration; but other jurisdictions and private provision remain, so suppression is moderate rather than total. Theater (0.40): form changes, policy statements and symbolic inclusions substantially outrun material change in the lives of the people classified. Accessibility collapse (0.35) and resistance (0.65) reflect that the competing readings remain visible, available and actively pressed. The temporal series run on one shared grid (0, 6, 12, 18, 24, 30): extractiveness rises as stakes and conflict accumulate, theater rises as the policy machinery becomes more symbolic, and suppression rises as enforcement capacity is built from voluntary accommodation into compliance machinery. Claim and metrics are independent: tangled_rope is the structural claim, not a reading of the numbers. Fixing cost is entered as prohibitive: full removal would require coordinated reversal across registries, courts, service providers, employers and international human-rights commitments, and would impose concentrated harm on a small group, although partial reversal is cheap for a single executive.
 *
 * PERSPECTIVAL GAP:
 *   The seats compute differently because they stand in different relations to the same boundary. From the claimant's seat the rule corrects a misclassification at almost no cost to anyone; from the sex-segregated service user's seat the same rule removes a boundary she cannot replace privately; from the service operator's seat it is a liability shift it did not ask for; from the advocacy organization's seat it is a policy win and an organizational asset; from the intersex seat both rules are binaries that misdescribe the body. No single seat sees the whole, and the divergence is the constraint's structure rather than an error in any one report.
 *
 * DIRECTIONALITY LOGIC:
 *   Declared beneficiaries: trans_women_claimants, nonbinary_claimants, administrative_institutions, gender_identity_advocacy_organizations. Declared victims: women_and_girls_in_single_sex_spaces, trans_women_claimants. The derivation puts the claimant groups near the beneficiary end on recognition and pulls them back toward the middle because they are also named as bearing costs - the same people are made legible and made targets by the same rule. Women and girls in single-sex spaces sit near the target end: they lose a boundary, cannot buy their way out of most of it, and do not administer the rule. Administrative institutions and advocacy organizations sit near the beneficiary end: one gains a cheaper rule, the other gains standing. Service operators are structurally intermediate: they administer admission under conflicting duties and absorb the conflict, so they are neither beneficiaries nor the main targets. Intersex people sit outside the contest: excluded from the conversation, they are classified by a criterion they did not choose.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification prevents two mislabels. Reading the arrangement as pure coordination would treat the boundary loss and the concentrated conflict as noise, and would ignore that enforcement requires institutions to override objections rather than resolve them. Reading it as pure extraction would treat the coordination service - one uniform rule, no forced disclosure, no adjudication of bodies - as cover, and would erase the claimants' own exposure to violence. Tangled rope keeps both facts in one structure: a real coordination function distributed asymmetrically. The R5 interview is entered as contested rather than dead: the disclosure burden the rule was built to remove is still live for claimants, while the boundary problem it creates is still live for the excluded and paying seats. Neither is asserted as resolved.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where exactly does the disagreement among the identity, biology and hybrid readings lie - in the criterion for membership, or in which institutions should use which criterion?',
    'Compare what each reading says about the same cases (a trans woman in a shelter, an intersex infant''s birth record, a detransitioner, a woman athlete) and see whether the readings disagree about the verdict or only about which institution the verdict belongs to.',
    'If the disagreement is about scope, the readings could coexist as a division of labor across institutions and the kernel would not need a single winner; if it is about the criterion, they cannot coexist and every case forces one reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Locating the actual disagreement among the readings of this kernel.').

omega_variable(
    space_access_harm_evidence,
    'Does admission by declaration measurably increase harm to other occupants of sex-segregated spaces?',
    'Transparent incident data from shelters, prisons and hospitals across jurisdictions with and without self-identification, with privacy protection for occupants so that reporting is not biased by fear of sanction.',
    'If there is no measurable increase, much of the cost attributed to the rule is perceived rather than material and the extraction figure would fall; if there is a measurable increase, the cost is real and concentrated on a class that cannot exit.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(space_access_harm_evidence, empirical, 'Whether the space-access cost is material or perceived.').

omega_variable(
    misogyny_attribution,
    'Is the misogyny borne by trans women caused by the recognition rule, or by the broader gender order that recognition enters?',
    'Compare violence, employment and housing outcomes for trans women across recognition regimes, separating exposure caused by visibility from exposure caused by the underlying gender hierarchy.',
    'If the rule increases exposure, the victim set is genuinely expanded by this reading; if it reduces concealment-driven harm, the net direction for trans women could be positive even though raw incidence rises.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(misogyny_attribution, conceptual, 'Attribution of the costs borne by trans women.').

omega_variable(
    legibility_pressure,
    'Does self-identification reduce conformity pressure, or relocate it into the demand that a declaration be legible to institutions?',
    'Track nonbinary and gender-nonconforming declaration rates and outcomes where binary and nonbinary fields exist versus where only binary fields exist.',
    'If the rule reproduces pressure, the coordination benefit is smaller than the reading claims and part of the measured extraction falls on claimants who cannot fit the legible categories.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(legibility_pressure, empirical, 'Whether declaration removes gatekeeping or relocates it.').

omega_variable(
    binary_naturalness,
    'Is the two-category sex/gender classification a natural kind that any rule must track, or a social convenience that any rule constructs?',
    'Cross-cultural and historical comparison of category systems, together with the intersex case, where the binary''s construction is most visible.',
    'If it is a social convenience, none of the readings is a natural fact and all are institutional choices; if it is natural, each reading is an approximation of a real structure.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(binary_naturalness, conceptual, 'Whether the binary category is natural or conventional.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(sex_gender_category__identity_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(sex__tr_t0, sex_gender_category__identity_reading, theater_ratio, 0, 0.15).
narrative_ontology:measurement(sex__tr_t6, sex_gender_category__identity_reading, theater_ratio, 6, 0.19).
narrative_ontology:measurement(sex__tr_t12, sex_gender_category__identity_reading, theater_ratio, 12, 0.24).
narrative_ontology:measurement(sex__tr_t18, sex_gender_category__identity_reading, theater_ratio, 18, 0.29).
narrative_ontology:measurement(sex__tr_t24, sex_gender_category__identity_reading, theater_ratio, 24, 0.35).
narrative_ontology:measurement(sex__tr_t30, sex_gender_category__identity_reading, theater_ratio, 30, 0.4).

% Extraction over time
narrative_ontology:measurement(sex__be_t0, sex_gender_category__identity_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(sex__be_t6, sex_gender_category__identity_reading, base_extractiveness, 6, 0.33).
narrative_ontology:measurement(sex__be_t12, sex_gender_category__identity_reading, base_extractiveness, 12, 0.37).
narrative_ontology:measurement(sex__be_t18, sex_gender_category__identity_reading, base_extractiveness, 18, 0.41).
narrative_ontology:measurement(sex__be_t24, sex_gender_category__identity_reading, base_extractiveness, 24, 0.44).
narrative_ontology:measurement(sex__be_t30, sex_gender_category__identity_reading, base_extractiveness, 30, 0.47).

% Suppression requirement over time
narrative_ontology:measurement(sex__su_t0, sex_gender_category__identity_reading, suppression_requirement, 0, 0.26).
narrative_ontology:measurement(sex__su_t6, sex_gender_category__identity_reading, suppression_requirement, 6, 0.32).
narrative_ontology:measurement(sex__su_t12, sex_gender_category__identity_reading, suppression_requirement, 12, 0.39).
narrative_ontology:measurement(sex__su_t18, sex_gender_category__identity_reading, suppression_requirement, 18, 0.45).
narrative_ontology:measurement(sex__su_t24, sex_gender_category__identity_reading, suppression_requirement, 24, 0.49).
narrative_ontology:measurement(sex__su_t30, sex_gender_category__identity_reading, suppression_requirement, 30, 0.52).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(sex_gender_category__identity_reading, identity_coordination).
narrative_ontology:affects_constraint(sex_gender_category__identity_reading, sex_gender_category__biology_reading).
narrative_ontology:affects_constraint(sex_gender_category__identity_reading, sex_gender_category__hybrid_reading).

% DUAL FORMULATION NOTE:
% Constraint family sex_gender_category: one kernel (the membership criterion for the sex/gender category), three readings. identity_reading (this story): membership by self-declaration. biology_reading: membership by immutable reproductive biology. hybrid_reading: membership by medical gatekeeping over biology plus social transition. The readings share the kernel and the population but differ in extractiveness, victim set and enforcement structure; they are separate constraints, not one constraint measured differently.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

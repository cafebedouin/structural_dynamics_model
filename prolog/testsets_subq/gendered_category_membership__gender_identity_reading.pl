% ============================================================================
% CONSTRAINT STORY: gendered_category_membership__gender_identity_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_gendered_category_membership__gender_identity_reading, []).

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
 *   constraint_id: gendered_category_membership__gender_identity_reading
 *   human_readable: Self-Declaration as the Criterion for Gender Category Membership
 *   domain: social/political
 *
 * SUMMARY:
 *   The criterion under examination is self-declaration: a person's stated
 *   gender identity is authoritative for membership in the corresponding
 *   category across legal documents, services, and institutions. Its
 *   proponents present it as the removal of medical gatekeeping; its critics
 *   present it as an unconsented redefinition of boundaries that other people
 *   rely on. Structurally it does both jobs at once: it coordinates a
 *   genuinely hard problem (how to place people in categories without
 *   invasive verification) and it redistributes the costs of the resulting
 *   boundary change onto identifiable parties. The claimed type is
 *   tangled_rope and the metrics are authored independently of that claim:
 *   moderate extraction, moderate theater, high organized resistance. This
 *   file is ONE reading of the gendered_category_membership kernel; the
 *   sibling readings relocate membership in immutable biological markers or
 *   in sustained social recognition, and they are separate constraints with
 *   their own epsilons, not alternative measurements of this one.
 *
 * KEY AGENTS:
 *   - trans_people_seeking_recognition: Primary declarant (moderate/constrained) - receives recognition and bears residual gatekeeping
 *   - administrative_institutions: Rule-setter (institutional/constrained) - decides where a declaration governs and where it does not
 *   - gender_medicine_professional_bodies: Standard-setter (institutional/constrained) - authority narrows over documents and concentrates over clinical access
 *   - lgbtq_advocacy_organizations: Organized beneficiary (organized/mobile) - gains standing and staffing from the arrangement's existence
 *   - women_in_sex_segregated_services: Cost-bearer (organized/constrained) - boundary change without negotiation
 *   - detransitioners: Cost-bearer (powerless/constrained) - sticky records and medical consequences
 *   - conscientious_objectors: Cost-bearer (moderate/constrained) - sanctioned for contesting the criterion
 *   - nonbinary_and_agender_declarants: Excluded (moderate/constrained) - the criterion's own logic cannot register them
 *   - courts_and_tribunals: Analytical observer (institutional/analytical) - decides whether a declaration is a right, a presumption, or a rebuttable claim
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(gendered_category_membership__gender_identity_reading, 0.42).
domain_priors:suppression_score(gendered_category_membership__gender_identity_reading, 0.36).
domain_priors:theater_ratio(gendered_category_membership__gender_identity_reading, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(gendered_category_membership__gender_identity_reading, extractiveness, 0.42).
narrative_ontology:constraint_metric(gendered_category_membership__gender_identity_reading, suppression_requirement, 0.36).
narrative_ontology:constraint_metric(gendered_category_membership__gender_identity_reading, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(gendered_category_membership__gender_identity_reading, accessibility_collapse, 0.35).
narrative_ontology:constraint_metric(gendered_category_membership__gender_identity_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(gendered_category_membership__gender_identity_reading, tangled_rope).
narrative_ontology:human_readable(gendered_category_membership__gender_identity_reading, "Self-Declaration as the Criterion for Gender Category Membership").
narrative_ontology:topic_domain(gendered_category_membership__gender_identity_reading, "social/political").

domain_priors:requires_active_enforcement(gendered_category_membership__gender_identity_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(gendered_category_membership__gender_identity_reading, '6b844dee-08bb-479f-a1e9-ad8e04baa4bb').
narrative_ontology:cs_kernel_codification('6b844dee-08bb-479f-a1e9-ad8e04baa4bb', formalized).
narrative_ontology:cs_authority_grounding('6b844dee-08bb-479f-a1e9-ad8e04baa4bb', practice).
narrative_ontology:cs_interpretation_layer_present('6b844dee-08bb-479f-a1e9-ad8e04baa4bb').
narrative_ontology:cs_reading_relation('6b844dee-08bb-479f-a1e9-ad8e04baa4bb', gendered_category_membership__biological_sex_reading, forecloses).
narrative_ontology:cs_reading_relation('6b844dee-08bb-479f-a1e9-ad8e04baa4bb', gendered_category_membership__social_role_reading, influences).
narrative_ontology:cs_axiom('6b844dee-08bb-479f-a1e9-ad8e04baa4bb', foundational, self_identification_is_authoritative).
narrative_ontology:cs_axiom_status(self_identification_is_authoritative, holdable).
narrative_ontology:cs_axiom_grounding('6b844dee-08bb-479f-a1e9-ad8e04baa4bb', self_identification_is_authoritative, deontological).
narrative_ontology:cs_axiom('6b844dee-08bb-479f-a1e9-ad8e04baa4bb', secondary, sex_segregated_spaces_are_properly_gender_segregated).
narrative_ontology:cs_axiom_status(sex_segregated_spaces_are_properly_gender_segregated, holdable).
narrative_ontology:cs_axiom_grounding('6b844dee-08bb-479f-a1e9-ad8e04baa4bb', sex_segregated_spaces_are_properly_gender_segregated, instrumental).
narrative_ontology:cs_reference_frame('6b844dee-08bb-479f-a1e9-ad8e04baa4bb', subjective_identity_as_membership_standard).
narrative_ontology:cs_drift_state('6b844dee-08bb-479f-a1e9-ad8e04baa4bb', contemporary_carveout_contestation, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('6b844dee-08bb-479f-a1e9-ad8e04baa4bb', '').
narrative_ontology:cs_kernel_id(gendered_category_membership__gender_identity_reading, gendered_category_membership).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(gendered_category_membership__gender_identity_reading, trans_people_seeking_recognition).
narrative_ontology:constraint_beneficiary(gendered_category_membership__gender_identity_reading, lgbtq_advocacy_organizations).
narrative_ontology:constraint_victim(gendered_category_membership__gender_identity_reading, women_in_sex_segregated_services).
narrative_ontology:constraint_victim(gendered_category_membership__gender_identity_reading, detransitioners).
narrative_ontology:constraint_victim(gendered_category_membership__gender_identity_reading, conscientious_objectors).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(gendered_category_membership__gender_identity_reading, trans_people_seeking_recognition).
narrative_ontology:constraint_vindicates(gendered_category_membership__gender_identity_reading, self_identification_principle).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Declare their gender to registries, employers, prisons, and services and receive documents and everyday treatment consistent with the declaration. The declaration is cheap where it is accepted at face value and expensive where a panel, clinician, or court still assesses sincerity; carve-outs mean the same declaration is authoritative at one door and disregarded at the next. Exit from the arrangement means living under a legal record that contradicts how one is read, which most of these people experience as worse than the administrative costs.
narrative_ontology:constraint_stakeholder(gendered_category_membership__gender_identity_reading, trans_people_seeking_recognition, beneficiary,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(gendered_category_membership__gender_identity_reading, trans_people_seeking_recognition, payer).

% Registries, prison services, sports federations, employers, and health systems write the rules that decide where a declaration governs and where an evidence standard still applies. They gain a uniform and publicly defensible criterion that shifts adjudication away from their own expert judgment, and they acquire responsibility for every carve-out they keep. Their exposure is legal and political: a wrong line invites litigation from both directions, and no single rule satisfies all the parties who appear before them.
narrative_ontology:constraint_stakeholder(gendered_category_membership__gender_identity_reading, administrative_institutions, agenda_setter,
    institutional, generational, constrained, national).

% Publish the standards of care that clinicians, insurers, and in practice courts follow. Legal self-identification removes them from document gatekeeping while leaving them as gatekeepers for hormones and surgery, so their authority narrows in one domain and concentrates in another. Their guidance becomes the reference that administrative and judicial bodies cite when they must decide what a declaration is evidence of.
narrative_ontology:constraint_stakeholder(gendered_category_membership__gender_identity_reading, gender_medicine_professional_bodies, agenda_setter,
    institutional, generational, constrained, global).

% Campaign for self-declaration statutes, draft model policy, train institutions, and litigate carve-outs. They collect membership, funding, and moral standing from the arrangement's existence, and they lose a mobilizing cause if the last legal obstacle disappears. They can move to another jurisdiction when one turns hostile, which is what a mobile exit looks like from the inside of an organization.
narrative_ontology:constraint_stakeholder(gendered_category_membership__gender_identity_reading, lgbtq_advocacy_organizations, beneficiary,
    organized, generational, mobile, global).

% Use refuges, hospital wards, changing rooms, and prisons that were bounded by sex and are now bounded by declared gender. They bear a boundary change they did not negotiate, and their objections are processed by the administering institutions as a compliance problem rather than as testimony about the conditions they depend on. Their practical exit is to stop using the service or to buy a private substitute, which is a real cost for exactly the people the service exists to protect.
narrative_ontology:constraint_stakeholder(gendered_category_membership__gender_identity_reading, women_in_sex_segregated_services, payer,
    organized, biographical, constrained, national).

% Declared a gender, received documents and often medical intervention, and then reverted. The record change is reversible in principle and socially sticky in practice; they carry the medical consequences, are counted by advocacy bodies as a small error rate rather than as a constituency, and their testimony is used as evidence by the other readings. Exit means re-entering the prior category with less trust and often less documentation than they began with.
narrative_ontology:constraint_stakeholder(gendered_category_membership__gender_identity_reading, detransitioners, payer,
    powerless, biographical, constrained, national).

% Refuge workers, clinicians, athletes, and employees who decline to treat a declaration as determinative in some particular setting. Institutional policy typically describes them as creating an unsafe environment, which converts a disagreement about a criterion into a judgment about their character; the practical sanctions are investigations, reassignment, and dismissal. The exit of leaving the role is expensive because the role is usually a vocation.
narrative_ontology:constraint_stakeholder(gendered_category_membership__gender_identity_reading, conscientious_objectors, payer,
    moderate, biographical, constrained, national).

% The stated criterion is subjective identity, but the categories on offer are two, so a declaration that names neither cannot be registered and must be recoded to proceed. They are the sharpest test of this reading's own premise and they are outside the negotiation, because both the statutes and the objections assume two categories. Their exit is to choose the nearer of two wrong entries or to forgo legal recognition altogether.
narrative_ontology:constraint_stakeholder(gendered_category_membership__gender_identity_reading, nonbinary_and_agender_declarants, excluded,
    moderate, biographical, constrained, national).

% Hear challenges to both self-declaration statutes and to carve-outs, and take testimony from the other seats. They do not run the arrangement and do not bear its daily costs, but their interpretation decides whether a declaration is a right, a presumption, or a rebuttable claim, so every other seat's position depends on which reading they adopt.
narrative_ontology:constraint_stakeholder(gendered_category_membership__gender_identity_reading, courts_and_tribunals, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(gendered_category_membership__gender_identity_reading, diffuse).
narrative_ontology:fixing_cost_class(gendered_category_membership__gender_identity_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides one non-invasive, uniform criterion for placing people in gender categories across registries, employers, services, and sport, so that each institution does not have to adjudicate identity from evidence, and so that a person's category stays consistent across the many doors that ask about it.
% TRANSFER_FUNCTION: Moves authority over membership from clinicians and panels to the declarant and the registering institution; moves the cost of proof off the declarant and onto whoever would contest a declaration; and moves the practical burden of the changed boundary onto users of sex-segregated services, detransitioners, and employees who object.
% ABSENT_VOICES: People whose identity is not binary: the criterion is self-declaration, but the categories on offer are two, so their declaration has nowhere to go. They would object that the reading's own premise is not implemented, and they are absent from both the statutes and the objections, which alike assume two categories. Future users of services, who cannot yet be heard, also have no seat.
% DISAPPEARANCE_RATIONALE: If the criterion vanished overnight, registries, prisons, sports federations, employers, and health systems would revert to evidence-based adjudication within a legal cycle; people who rely on documents would lose recognition at every door at once; sex-segregated services would revert to sex-based boundaries; and the advocacy and professional apparatus that administers the standard would lose its agenda. The rearrangement would be large and immediate, which is the mark of an arrangement carrying real weight rather than a natural fact.
% FOUNDING_PROBLEM: Legal recognition of trans people was mediated by medical gatekeeping: a psychiatric diagnosis, in many jurisdictions proof of surgery or sterilization, and a panel assessing whether a stranger's stated identity was sincere. Self-declaration was built to remove the requirement that a person prove their identity to an official.
% FOUNDING_PROBLEM_CORROBORATION: Human rights bodies and courts outside the benefiting parties attest that the gatekeeping problem was real and documented it in judgments and reports. Critics outside the benefiting parties, including detransitioner groups, some clinicians, and women's service providers, attest that the problem is now solved for legal recognition and that the arrangement has produced new costs which this reading's own account does not register. No single corroborating source is accepted by both sides, and the empirical work on regret and on the effects of boundary change is itself contested.
narrative_ontology:disappearance_verdict(gendered_category_membership__gender_identity_reading, world_rearranges).
narrative_ontology:founding_problem_status(gendered_category_membership__gender_identity_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(gendered_category_membership__gender_identity_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(gendered_category_membership__gender_identity_reading, 'none', 1).
narrative_ontology:epsilon_provenance(gendered_category_membership__gender_identity_reading, 0.42, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(gendered_category_membership__gender_identity_reading_tests).
:- end_tests(gendered_category_membership__gender_identity_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is moderate (0.42) rather than low because the arrangement distributes real costs onto parties who did not negotiate them, and rather than high because the people who enter it do so voluntarily and receive something they value. Suppression (0.36) is lower than the contestedness of the rule might suggest: the coercion is mostly institutional (policy compliance, sanctions against objectors) rather than physical, and the rival readings remain lawful in most jurisdictions. Theater (0.30) reflects the procedural residue - statutory declarations, waiting periods, and panels that almost never refuse - whose function is to mark seriousness rather than to test the claim. Accessibility collapse (0.35) is low because exit is real: jurisdictions differ, private provision exists, and the rival readings are live. Resistance (0.60) is high and organized. The three series share one six-point grid; extraction rises as the criterion extends from documents into services and sport, and suppression_requirement rises with the compliance apparatus that extension required. The series tracks the self-declaration arrangement's own load, not a comparison with the medicalized regime it displaced.
 *
 * PERSPECTIVAL GAP:
 *   The same rule reads as recognition from the declarant's seat, as a liability to be managed from the administrator's seat, as an unconsented boundary change from the service-user's seat, and as compelled affirmation from the objector's seat. The engine should compute these differently from the same structural facts: the declarant holds a beneficiary position with residual costs, the service user and the detransitioner are cost-bearers with constrained exit, and the objector is a cost-bearer whose power is real but bounded. This reading's own account recognizes only the first of these seats, which is exactly why the authored claim and the authored metrics diverge.
 *
 * DIRECTIONALITY LOGIC:
 *   The declarant sits in the beneficiary set because the criterion exists to give them something they cannot get otherwise, and their secondary payer role records that they still meet discretion at the carve-outs. Advocacy organizations are beneficiaries because their standing, funding, and staffing track the arrangement's existence. The three payer seats are the ones bearing costs without having set the rule: women using sex-segregated services, detransitioners, and objectors. The administrative and professional seats are agenda setters rather than declared beneficiaries even though they gain jurisdiction and legitimacy, because this story does not establish that they capture the arrangement's gains as rent; that question is carried as an omega rather than settled by declaration.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem was medical gatekeeping. For legal documents in many jurisdictions that problem is now dead, and the arrangement persists and has extended into services and sport. That is the shape this analysis exists for, and it is why the founding_problem_status is contested rather than live or dead: proponents attest the problem is live at the carve-outs, while critics attest it is dead for documents and that the extension is a new program riding an old mandate. The mismatch consumer should read contested status against a world_rearranges verdict as a dispute about the mandate, not as a zombie flag; the flag would be warranted only if the parties agreed the problem was dead while the arrangement kept extending. Separately, the receipt surface reads diffuse and prohibitive, which the prototype associates with the piton cell; that association does not hold here, because the arrangement is actively maintained by beneficiaries who would lose something concrete if it ended, rather than by inertia.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This file is one reading of the gendered_category_membership kernel. Where is the disagreement located structurally, and what would a sibling reading change?',
    'Generate the sibling readings as separate constraints and compare their beneficiary and victim sets, exit profiles, and epsilons. The comparison happens between files, never within one file.',
    'The biological_sex_reading relocates membership in immutable markers, which makes the boundary administrable without testimony and moves the burden of proof back onto the declarant. The social_role_reading relocates it in sustained recognition by others, which makes membership a matter of what others accept rather than what the person asserts. Either would change who bears the costs and who must be persuaded.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'One reading of the gendered category membership kernel; sibling readings relocate the criterion.').

omega_variable(
    material_risk_vs_symbolic_concern,
    'Is the cost borne by women in sex-segregated services material (safety, privacy, trauma re-exposure) or largely symbolic?',
    'Incident data from jurisdictions with and without self-declaration in refuges, prisons, and changing rooms, with comparable reporting incentives on both sides, and pre-registered comparisons rather than advocacy-compiled lists.',
    'If material, the victim declaration is well founded and the extraction estimate should rise; if symbolic, the cost is a status loss and the estimate should fall. The classification is sensitive to this.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(material_risk_vs_symbolic_concern, empirical, 'Whether the boundary-change cost to women in sex-segregated services is material or symbolic.').

omega_variable(
    detransition_prevalence,
    'How common is detransition, and how much of it is attributable to the membership rule rather than to clinical or social factors?',
    'Long-term cohort studies with complete follow-up and consistent definitions, plus registry linkage rather than clinic samples.',
    'Determines whether detransitioners are a small residual or a substantial payer class, and therefore shifts the measured extraction materially.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(detransition_prevalence, empirical, 'Base rate of detransition and its attribution.').

omega_variable(
    residual_gatekeeping_under_self_id,
    'Does self-declaration actually remove gatekeeping, or does it relocate it into carve-outs, documentation, waiting periods, and administrative judgments of sincerity?',
    'Audit of refusal rates, waiting times, and documentation demands across jurisdictions, disaggregated by domain (prisons, sport, refuges, minors).',
    'If gatekeeping persists, this reading''s own account is incomplete and the extraction borne by declarants is higher than the reading claims; if it is genuinely removed, the arrangement sits closer to pure coordination than the metrics suggest.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(residual_gatekeeping_under_self_id, empirical, 'Whether self-declaration removes gatekeeping or relocates it.').

omega_variable(
    capture_or_diffuse_receipt,
    'Do the administrative and professional bodies capture the arrangement''s gains as jurisdiction and legitimacy, or are the gains genuinely diffuse across declarants, institutions, and advocates?',
    'Budget, staffing, and jurisdiction data for the bodies that administer the criterion, compared with the resources available to the parties that bear its costs.',
    'If captured, the receipt is a named seat and the arrangement is closer to extraction under a coordination cover; if diffuse, the tangled characterization stands and no single seat is a capturer.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(capture_or_diffuse_receipt, conceptual, 'Whether the receipt of the arrangement''s gains is captured by a seat or diffuse.').

omega_variable(
    binary_taxonomy_persistence,
    'Can a self-declaration criterion be applied to a binary legal taxonomy without recreating an exclusion it was meant to remove?',
    'Comparison of jurisdictions that add a third category or remove the category from documents entirely against those that retain two.',
    'If it cannot, the excluded seat is structural rather than transitional, and this reading''s central premise is only partly implemented.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(binary_taxonomy_persistence, conceptual, 'Whether self-declaration is coherent within a binary taxonomy.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(gendered_category_membership__gender_identity_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(gend_tr_t0, gendered_category_membership__gender_identity_reading, theater_ratio, 0, 0.14).
narrative_ontology:measurement_basis(gend_tr_t0, observed).
narrative_ontology:measurement(gend_tr_t6, gendered_category_membership__gender_identity_reading, theater_ratio, 6, 0.17).
narrative_ontology:measurement_basis(gend_tr_t6, observed).
narrative_ontology:measurement(gend_tr_t12, gendered_category_membership__gender_identity_reading, theater_ratio, 12, 0.2).
narrative_ontology:measurement_basis(gend_tr_t12, observed).
narrative_ontology:measurement(gend_tr_t18, gendered_category_membership__gender_identity_reading, theater_ratio, 18, 0.24).
narrative_ontology:measurement_basis(gend_tr_t18, observed).
narrative_ontology:measurement(gend_tr_t24, gendered_category_membership__gender_identity_reading, theater_ratio, 24, 0.27).
narrative_ontology:measurement_basis(gend_tr_t24, observed).
narrative_ontology:measurement(gend_tr_t30, gendered_category_membership__gender_identity_reading, theater_ratio, 30, 0.3).
narrative_ontology:measurement_basis(gend_tr_t30, observed).

% Extraction over time
narrative_ontology:measurement(gend_be_t0, gendered_category_membership__gender_identity_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement_basis(gend_be_t0, observed).
narrative_ontology:measurement(gend_be_t6, gendered_category_membership__gender_identity_reading, base_extractiveness, 6, 0.33).
narrative_ontology:measurement_basis(gend_be_t6, observed).
narrative_ontology:measurement(gend_be_t12, gendered_category_membership__gender_identity_reading, base_extractiveness, 12, 0.35).
narrative_ontology:measurement_basis(gend_be_t12, observed).
narrative_ontology:measurement(gend_be_t18, gendered_category_membership__gender_identity_reading, base_extractiveness, 18, 0.38).
narrative_ontology:measurement_basis(gend_be_t18, observed).
narrative_ontology:measurement(gend_be_t24, gendered_category_membership__gender_identity_reading, base_extractiveness, 24, 0.4).
narrative_ontology:measurement_basis(gend_be_t24, observed).
narrative_ontology:measurement(gend_be_t30, gendered_category_membership__gender_identity_reading, base_extractiveness, 30, 0.42).
narrative_ontology:measurement_basis(gend_be_t30, observed).

% Suppression requirement over time
narrative_ontology:measurement(gend_su_t0, gendered_category_membership__gender_identity_reading, suppression_requirement, 0, 0.18).
narrative_ontology:measurement_basis(gend_su_t0, observed).
narrative_ontology:measurement(gend_su_t6, gendered_category_membership__gender_identity_reading, suppression_requirement, 6, 0.22).
narrative_ontology:measurement_basis(gend_su_t6, observed).
narrative_ontology:measurement(gend_su_t12, gendered_category_membership__gender_identity_reading, suppression_requirement, 12, 0.26).
narrative_ontology:measurement_basis(gend_su_t12, observed).
narrative_ontology:measurement(gend_su_t18, gendered_category_membership__gender_identity_reading, suppression_requirement, 18, 0.3).
narrative_ontology:measurement_basis(gend_su_t18, observed).
narrative_ontology:measurement(gend_su_t24, gendered_category_membership__gender_identity_reading, suppression_requirement, 24, 0.33).
narrative_ontology:measurement_basis(gend_su_t24, observed).
narrative_ontology:measurement(gend_su_t30, gendered_category_membership__gender_identity_reading, suppression_requirement, 30, 0.36).
narrative_ontology:measurement_basis(gend_su_t30, observed).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(gendered_category_membership__gender_identity_reading, identity_coordination).
narrative_ontology:affects_constraint(gendered_category_membership__gender_identity_reading, gendered_category_membership__biological_sex_reading).
narrative_ontology:affects_constraint(gendered_category_membership__gender_identity_reading, gendered_category_membership__social_role_reading).

% DUAL FORMULATION NOTE:
% The gendered_category_membership kernel decomposes into three criterion readings: biological markers, subjective identity (this file), and sustained social recognition. Each is a separate constraint with its own beneficiary and victim structure and its own epsilon; they are linked as a family because each is cited as evidence for or against the others in the same disputes. This file's epsilon is moderate for the self-declaration arrangement's own load and is not a comparison with the medicalized gatekeeping regime the arrangement displaced.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

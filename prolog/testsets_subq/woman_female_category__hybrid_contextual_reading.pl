% ============================================================================
% CONSTRAINT STORY: woman_female_category__hybrid_contextual_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_woman_female_category__hybrid_contextual_reading, []).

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
 *   constraint_id: woman_female_category__hybrid_contextual_reading
 *   human_readable: Contextual Category Membership: Sex for Medical, Sports and Safety Uses; Identity for Social and Legal Recognition
 *   domain: political/bioethical/legal
 *
 * SUMMARY:
 *   This constraint is the arrangement in which category membership is
 *   purpose-indexed: the sex recorded at birth governs medical, sports, and
 *   safety decisions, while gender identity governs social and legal
 *   recognition. It is not one statute but a family of statutes, charters,
 *   registry forms, clinical rules, and eligibility policies that together
 *   assign each use of the category woman/female to one criterion or the
 *   other. The agents are the institutions that administer the assignment
 *   (registries, health systems, sports federations, insurers), the people
 *   whose membership is assigned (trans women, trans men, women using
 *   single-sex services, intersex and DSD people, non-binary people), and the
 *   courts that settle boundary cases. The arrangement coordinates a real
 *   problem - which record governs which decision - and distributes real
 *   costs: documentation, disclosure, exclusion, and the risk of being
 *   reclassified in exactly the domain where one's own criterion is
 *   subordinated. The authored claim and the authored metrics are independent
 *   facts: the claim is tangled_rope; the metrics describe moderate
 *   extraction, fairly high suppression, high resistance, and a rising
 *   performative layer.
 *
 * KEY AGENTS:
 *   - civil_registry_authorities: agenda setter (institutional/constrained) - administers both record fields and decides which downstream system reads which
 *   - clinical_services_administrators: agenda setter (institutional/constrained) - uses sex for clinical rules and identity for patient-facing systems
 *   - sports_governing_bodies: agenda setter and beneficiary (organized/constrained) - enforces the sex branch for competitive eligibility
 *   - health_insurers: beneficiary (organized/mobile) - obtains a lawful basis for both fields and reduced complaint exposure
 *   - trans_women: primary target in sex-governed domains (moderate/constrained) - identity governs documents, sex governs wards, panels, and screening prompts
 *   - trans_men: primary target in clinical domains (moderate/constrained) - legal gender governs recognition while sex governs screening invitations and pregnancy records
 *   - women_in_single_sex_services: dual-positioned (organized/constrained) - intended beneficiary in sex-governed services, cost-bearer in identity-governed ones
 *   - intersex_and_dsd_populations: full target (powerless/trapped) - assigned a binary sex at birth and represented by neither branch
 *   - nonbinary_people: excluded (moderate/constrained) - outside both branches as administered
 *   - courts_adjudicating_category_disputes: analytical observer (institutional/analytical) - allocate boundary cases between branches
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(woman_female_category__hybrid_contextual_reading, 0.5).
domain_priors:suppression_score(woman_female_category__hybrid_contextual_reading, 0.58).
domain_priors:theater_ratio(woman_female_category__hybrid_contextual_reading, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(woman_female_category__hybrid_contextual_reading, extractiveness, 0.5).
narrative_ontology:constraint_metric(woman_female_category__hybrid_contextual_reading, suppression_requirement, 0.58).
narrative_ontology:constraint_metric(woman_female_category__hybrid_contextual_reading, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(woman_female_category__hybrid_contextual_reading, accessibility_collapse, 0.35).
narrative_ontology:constraint_metric(woman_female_category__hybrid_contextual_reading, resistance, 0.7).

% --- Constraint claim ---
narrative_ontology:constraint_claim(woman_female_category__hybrid_contextual_reading, tangled_rope).
narrative_ontology:human_readable(woman_female_category__hybrid_contextual_reading, "Contextual Category Membership: Sex for Medical, Sports and Safety Uses; Identity for Social and Legal Recognition").
narrative_ontology:topic_domain(woman_female_category__hybrid_contextual_reading, "political/bioethical/legal").

domain_priors:requires_active_enforcement(woman_female_category__hybrid_contextual_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(woman_female_category__hybrid_contextual_reading, '6233ff7e-020e-4655-a44f-c216874a1597').
narrative_ontology:cs_kernel_codification('6233ff7e-020e-4655-a44f-c216874a1597', distributed).
narrative_ontology:cs_authority_grounding('6233ff7e-020e-4655-a44f-c216874a1597', distributed).
narrative_ontology:cs_reading_relation('6233ff7e-020e-4655-a44f-c216874a1597', woman_female_category__sex_biology_reading, coexists_with).
narrative_ontology:cs_reading_relation('6233ff7e-020e-4655-a44f-c216874a1597', woman_female_category__gender_identity_reading, coexists_with).
narrative_ontology:cs_axiom('6233ff7e-020e-4655-a44f-c216874a1597', foundational, purpose_indexed_membership).
narrative_ontology:cs_axiom_status(purpose_indexed_membership, holdable).
narrative_ontology:cs_axiom_grounding('6233ff7e-020e-4655-a44f-c216874a1597', purpose_indexed_membership, conventional).
narrative_ontology:cs_axiom('6233ff7e-020e-4655-a44f-c216874a1597', foundational, domain_purpose_determinacy).
narrative_ontology:cs_axiom_status(domain_purpose_determinacy, holdable).
narrative_ontology:cs_axiom_grounding('6233ff7e-020e-4655-a44f-c216874a1597', domain_purpose_determinacy, empirically_contingent).
narrative_ontology:cs_axiom('6233ff7e-020e-4655-a44f-c216874a1597', secondary, single_binary_record_sufficient).
narrative_ontology:cs_axiom_status(single_binary_record_sufficient, overridden).
narrative_ontology:cs_axiom_grounding('6233ff7e-020e-4655-a44f-c216874a1597', single_binary_record_sufficient, conventional).
narrative_ontology:cs_reference_frame('6233ff7e-020e-4655-a44f-c216874a1597', purposive_domain_segmentation).
narrative_ontology:cs_drift_state('6233ff7e-020e-4655-a44f-c216874a1597', contemporary, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('6233ff7e-020e-4655-a44f-c216874a1597', '').
narrative_ontology:cs_kernel_id(woman_female_category__hybrid_contextual_reading, woman_female_category).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(woman_female_category__hybrid_contextual_reading, civil_registry_authorities).
narrative_ontology:constraint_beneficiary(woman_female_category__hybrid_contextual_reading, clinical_services_administrators).
narrative_ontology:constraint_beneficiary(woman_female_category__hybrid_contextual_reading, sports_governing_bodies).
narrative_ontology:constraint_beneficiary(woman_female_category__hybrid_contextual_reading, health_insurers).
narrative_ontology:constraint_victim(woman_female_category__hybrid_contextual_reading, trans_women).
narrative_ontology:constraint_victim(woman_female_category__hybrid_contextual_reading, trans_men).
narrative_ontology:constraint_victim(woman_female_category__hybrid_contextual_reading, women_in_single_sex_services).
narrative_ontology:constraint_victim(woman_female_category__hybrid_contextual_reading, intersex_and_dsd_populations).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(woman_female_category__hybrid_contextual_reading, women_in_single_sex_services).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Maintains the legal record of sex and of gender and decides which downstream user may read which field. Under this arrangement it becomes the pivot for both criteria: a clinic asks it for sex, an agency asks it for gender. It gains a determinate answer to every downstream request and the authority to declare which answer is authoritative, while being bound by statute, form design, and interfaces it did not build alone.
narrative_ontology:constraint_stakeholder(woman_female_category__hybrid_contextual_reading, civil_registry_authorities, agenda_setter,
    institutional, generational, constrained, national).

% Runs screening invitations, dosing rules, and anatomy alerts that depend on sex recorded at birth, and also runs intake, name, and ward-placement systems that depend on gender identity. Uses the sex field where a physiological rule needs it and the identity field where communication and trust need it. Benefits from having a written rule to cite when a patient disputes either use, and bears the error when the two fields disagree inside one record.
narrative_ontology:constraint_stakeholder(woman_female_category__hybrid_contextual_reading, clinical_services_administrators, agenda_setter,
    institutional, biographical, constrained, national).

% Sets competitive eligibility for women's categories, which this arrangement assigns to the sex criterion. Takes the political heat for the line it draws but also holds the authority to define it and the revenue that a defended category produces. It cannot abandon the category without abandoning the competition, so its exit is constrained regardless of which criterion it adopts.
narrative_ontology:constraint_stakeholder(woman_female_category__hybrid_contextual_reading, sports_governing_bodies, agenda_setter,
    organized, biographical, constrained, global).

% Prices and administers coverage using both fields: sex for actuarial and clinical rules, gender for member records and non-discrimination compliance. The arrangement gives it a lawful basis for each use and lowers its exposure to complaints whichever way a member's records diverge. It can relocate, reprice, or restructure products far more easily than the people it covers.
narrative_ontology:constraint_stakeholder(woman_female_category__hybrid_contextual_reading, health_insurers, beneficiary,
    organized, biographical, mobile, national).

% Live with a divided record: identity governs documents, employment, housing, and most social recognition, while sex recorded at birth governs sports eligibility, some screening prompts, carceral placement, and some safeguarding decisions. In the identity branch they are recognized without proving anything; in the sex branch the same body is reclassified against their stated identity. They cannot opt out of the sex branch without giving up the medical and legal services it gates.
narrative_ontology:constraint_stakeholder(woman_female_category__hybrid_contextual_reading, trans_women, payer,
    moderate, biographical, constrained, national).

% Are recorded as male for most legal and social purposes but often remain female in the clinical rules that decide whether they are invited to cervical or breast screening and whether a pregnancy is legible in their record. The sex branch serves them when it keeps those pathways open and costs them when it routes them to services built around a body they do not have or a ward they should not be in.
narrative_ontology:constraint_stakeholder(woman_female_category__hybrid_contextual_reading, trans_men, payer,
    moderate, biographical, constrained, national).

% Use refuges, hospital wards, changing rooms, and sex-specific programs whose access is keyed to a legal sex field in some institutions and to a gender-identity field in others. Where sex governs they are the intended beneficiaries; where identity governs, the sex-based rationale for the service no longer controls access, and they dispute that the resulting change is priced or consented to. They have advocacy organizations and litigation capacity and use both.
narrative_ontology:constraint_stakeholder(woman_female_category__hybrid_contextual_reading, women_in_single_sex_services, payer,
    organized, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(woman_female_category__hybrid_contextual_reading, women_in_single_sex_services, beneficiary).

% Are assigned to a binary sex at birth, sometimes after surgery, and so enter both branches of the rule as someone else's determination. Neither branch represents them: the sex branch records a binary sex that may match neither their anatomy, chromosomes, nor fertility, and the identity branch is open only if they adopt one of the two categories. They carry the medical and legal costs of the binary record and are rarely a party to the litigation that shapes it.
narrative_ontology:constraint_stakeholder(woman_female_category__hybrid_contextual_reading, intersex_and_dsd_populations, payer,
    powerless, biographical, trapped, national).
narrative_ontology:stakeholder_secondary_role(woman_female_category__hybrid_contextual_reading, intersex_and_dsd_populations, excluded).

% Sit outside both branches as administered: the sex branch requires a binary sex and the identity branch requires a binary marker in most jurisdictions. They object that the arrangement settles a dispute between two binary criteria without asking whether the binary record is the right instrument. Their objection is not represented at the seats that set eligibility rules.
narrative_ontology:constraint_stakeholder(woman_female_category__hybrid_contextual_reading, nonbinary_people, excluded,
    moderate, biographical, constrained, national).

% Decide which branch governs when a statute, charter, or contract did not say. They do not classify directly but allocate boundary cases one at a time, and each decision assigns a disputed domain to one branch. They see the structure across cases as no single party does, and they can alter it as no single party can.
narrative_ontology:constraint_stakeholder(woman_female_category__hybrid_contextual_reading, courts_adjudicating_category_disputes, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(woman_female_category__hybrid_contextual_reading, diffuse).
narrative_ontology:fixing_cost_class(woman_female_category__hybrid_contextual_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a determinate answer to which record governs which decision, so that a clinic, a sports federation, a registry, and a court can each act without re-litigating category membership in every case, and allocates each use to the criterion that fits its stated purpose.
% TRANSFER_FUNCTION: Moves the burden of proof and disclosure from institutions to the categorized person: institutions receive a determinate rule and liability cover, while individuals supply documentation, submit to eligibility assessment, and absorb the cost of records that disagree across domains.
% ABSENT_VOICES: Intersex and DSD people and non-binary people are outside both branches of the rule as administered, since each branch requires a binary determination; they would object that the arrangement resolves a dispute between two binary criteria without asking whether the binary record is the right instrument. Also absent from the decision seats are people in carceral or residential settings whose placement is decided as a safety question without a hearing.
% DISAPPEARANCE_RATIONALE: If the arrangement vanished overnight, registries would have to choose one criterion for all downstream uses, sports bodies and clinical systems would either revert to sex-only records or extend identity-based eligibility across the board, and courts would fill the boundary case by case. The institutions, the litigants, and the record architecture would all reorganize; almost nothing would stay as it is.
% FOUNDING_PROBLEM: Twentieth-century record systems needed one legal record of a person's sex to serve both safety purposes (which need anatomy) and social purposes (which need self-determined identity). The single record plus discretionary gatekeeping produced inconsistent outcomes and serious harm (sterilization requirements, sex testing, forced disclosure). The founding problem was how to make one category serve purposes that need different facts.
% FOUNDING_PROBLEM_CORROBORATION: Institutional administrators attest the problem is live, citing clinical error and litigation risk. Trans advocacy organizations attest it is live but that the arrangement reproduces the harm it was meant to fix. Sex-based advocacy organizations attest it is live but that the identity branch has abandoned the problem rather than solved it. Clinicians documenting sex-specific dosing and physiology attest the medical need independently of any of these. The parties disagree about the status, not about the existence of the problem.
narrative_ontology:disappearance_verdict(woman_female_category__hybrid_contextual_reading, world_rearranges).
narrative_ontology:founding_problem_status(woman_female_category__hybrid_contextual_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(woman_female_category__hybrid_contextual_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(woman_female_category__hybrid_contextual_reading, 'none', 1).
narrative_ontology:epsilon_provenance(woman_female_category__hybrid_contextual_reading, 0.5, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(woman_female_category__hybrid_contextual_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(woman_female_category__hybrid_contextual_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(woman_female_category__hybrid_contextual_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.50: moderate because each branch delivers something real - anatomical sex keeps clinical and competitive rules functioning, identity keeps recognition administrable and humane - while the person must supply the documentation that reconciles the branches and bears the error when they disagree. Suppression is 0.58, higher than extraction, because the domain assignment is set administratively rather than chosen by the person, and in each branch there is a domain where the person's own criterion is overridden without a hearing. Theater is 0.40: a substantial share of institutional activity is consultation, guidance revision, and policy announcement that re-describes the boundary without moving it. Accessibility collapse is 0.35: single-criterion rules, non-binary records, and abolition of the legal category are all live alternatives, so the arrangement does not close off the alternative space. Resistance is 0.70: litigation and legislation run from both directions. The temporal series share one grid (2010, 2013, 2015, 2018, 2020, 2022, 2025) so every metric is authored at every examined point; the drift is a slow rise in extraction, suppression, and theater as the arrangement becomes more formalized and more litigated.
 *
 * PERSPECTIVAL GAP:
 *   Seat divergence should be sharp. From the registry or clinical-administrator seat the same rule looks like successful coordination: one field answers each question and the residual errors are implementation details. From the trans woman's seat the sex branch looks like an enforced reclassification of her body in the institutions she cannot avoid - a ward, a screening prompt, an eligibility panel - while the identity branch looks like the recognition she was granted elsewhere. From the women-in-single-sex-services seat the polarity reverses: identity governs the services where she holds the sex-based rationale to matter. From the intersex seat both branches look like someone else's binary. The engine computes these per seat from power and exit; the authored claim does not adjudicate which perception is correct.
 *
 * DIRECTIONALITY LOGIC:
 *   The beneficiaries - civil registry authorities, clinical administrators, sports bodies, insurers - collect a determinate rule and liability cover without bearing the classification cost; their exit options are constrained or mobile and their d sits near the beneficiary end. The payers bear the costs. Trans women and trans men are near symmetric in aggregate, since each gains in one branch and pays in the other, but their exit is constrained and their identity is not optional, so their d sits on the target side of 0.5 rather than at it. Women in single-sex services gain in the sex branch and pay in the identity branch. Intersex and DSD people are nearest to full target: the binary record is imposed at birth, neither branch represents them, and they have no exit.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification must hold two facts at once. First, the arrangement solves a real coordination problem: mapping a record to a purpose is not a fiction, and the medical branch in particular prevents errors that a pure identity rule would not. That rules out snare. Second, the arrangement is actively enforced, asymmetrically costly, and maintained by institutions that collect a benefit from its stability, with a rising performative layer (theater 0.24 to 0.40). That rules out rope. The mandate question is whether the domain split still serves the problem it was built for or has become a procedure that reproduces itself: every boundary case - carceral placement, fertility, insurance, safeguarding - generates a new policy, a new consultation, and a new panel without resolving the boundary. On the current record the mandate is contested rather than dead: the medical branch remains functional, while the recognition branch's boundary work is increasingly procedural. If boundary cases proved resolvable by separate, access-controlled fields, much of the measured extraction would be implementation cost rather than structure, and the arrangement would read as maintenance of a record architecture past its function. That is what the omegas test.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    domain_boundary_indeterminacy,
    'Which purposes count as medical/safety rather than social/legal recognition when a single institution uses the category for both?',
    'Case-by-case audit of mixed-purpose institutions (carceral placement, fertility treatment, insurance underwriting, safeguarding) to determine whether the sex branch is doing anatomical work or social sorting.',
    'If most boundary cases resolve to social sorting, the arrangement collapses toward identity in practice; if they resolve to anatomical necessity, it collapses toward sex. The moderate extraction estimate rests on the boundary being real.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(domain_boundary_indeterminacy, conceptual, 'Whether the domain split is determinate in mixed-purpose institutions.').

omega_variable(
    record_separation_design,
    'Can the two facts be stored as separate, access-controlled fields rather than one legal record?',
    'Technical and legal audit of registry and health-record architectures: whether downstream systems can query sex for clinical rules and gender for service and recognition rules without a unified identity field.',
    'If separable cheaply, much of the measured extraction is implementation cost rather than structure; if not, the extraction is intrinsic to the arrangement.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(record_separation_design, empirical, 'Whether contextual membership requires a unified record or can be decomposed into separate fields.').

omega_variable(
    kernel_reading_location,
    'This constraint is one reading of kernel woman_female_category (reading: hybrid_contextual). What would a sibling reading change structurally, and where is the disagreement located?',
    'Comparison against sibling constraints woman_female_category__sex_biology_reading and woman_female_category__gender_identity_reading; the disagreement is located at whether category membership is a single global fact about a person or a purpose-indexed fact.',
    'If membership must be a single global fact, one branch of this reading is illegitimate and extraction for the losing group rises sharply; if purpose-indexed, this is the only reading that can be true of both institutions at once.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Committer structure: one reading of the woman_female_category kernel.').

omega_variable(
    binary_presupposition,
    'Does the arrangement preserve the binary category that both branches presuppose, and is that presupposition part of the kernel or an artifact of the readings?',
    'Whether jurisdictions adopt non-binary or multiple-marker records, and whether intersex and non-binary testimony is admitted in eligibility determinations.',
    'If the binary is an artifact, this arrangement is a transition mechanism rather than a stable allocation; if the binary is part of the kernel, it is the maximal compromise available.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(binary_presupposition, conceptual, 'Whether both branches'' binary record requirement is kernel or artifact.').

omega_variable(
    institutional_conflict_minimization_benefit,
    'Is the institutional benefit genuine coordination gain (fewer errors, better care) or liability shielding and agenda control?',
    'Measure medical-error rates and legal-challenge rates under contextual versus single-criterion regimes.',
    'If liability shielding dominates, the beneficiaries are extracting rather than coordinating and the tangled-rope classification tilts toward snare.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(institutional_conflict_minimization_benefit, empirical, 'Whether institutions collect a coordination benefit or only risk cover.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(woman_female_category__hybrid_contextual_reading, 2010, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(woma_tr_t2010, woman_female_category__hybrid_contextual_reading, theater_ratio, 2010, 0.24).
narrative_ontology:measurement(woma_tr_t2013, woman_female_category__hybrid_contextual_reading, theater_ratio, 2013, 0.27).
narrative_ontology:measurement(woma_tr_t2015, woman_female_category__hybrid_contextual_reading, theater_ratio, 2015, 0.29).
narrative_ontology:measurement(woma_tr_t2018, woman_female_category__hybrid_contextual_reading, theater_ratio, 2018, 0.33).
narrative_ontology:measurement(woma_tr_t2020, woman_female_category__hybrid_contextual_reading, theater_ratio, 2020, 0.35).
narrative_ontology:measurement(woma_tr_t2022, woman_female_category__hybrid_contextual_reading, theater_ratio, 2022, 0.38).
narrative_ontology:measurement(woma_tr_t2025, woman_female_category__hybrid_contextual_reading, theater_ratio, 2025, 0.4).

% Extraction over time
narrative_ontology:measurement(woma_be_t2010, woman_female_category__hybrid_contextual_reading, base_extractiveness, 2010, 0.42).
narrative_ontology:measurement(woma_be_t2013, woman_female_category__hybrid_contextual_reading, base_extractiveness, 2013, 0.44).
narrative_ontology:measurement(woma_be_t2015, woman_female_category__hybrid_contextual_reading, base_extractiveness, 2015, 0.45).
narrative_ontology:measurement(woma_be_t2018, woman_female_category__hybrid_contextual_reading, base_extractiveness, 2018, 0.47).
narrative_ontology:measurement(woma_be_t2020, woman_female_category__hybrid_contextual_reading, base_extractiveness, 2020, 0.48).
narrative_ontology:measurement(woma_be_t2022, woman_female_category__hybrid_contextual_reading, base_extractiveness, 2022, 0.49).
narrative_ontology:measurement(woma_be_t2025, woman_female_category__hybrid_contextual_reading, base_extractiveness, 2025, 0.5).

% Suppression requirement over time
narrative_ontology:measurement(woma_su_t2010, woman_female_category__hybrid_contextual_reading, suppression_requirement, 2010, 0.5).
narrative_ontology:measurement(woma_su_t2013, woman_female_category__hybrid_contextual_reading, suppression_requirement, 2013, 0.52).
narrative_ontology:measurement(woma_su_t2015, woman_female_category__hybrid_contextual_reading, suppression_requirement, 2015, 0.54).
narrative_ontology:measurement(woma_su_t2018, woman_female_category__hybrid_contextual_reading, suppression_requirement, 2018, 0.55).
narrative_ontology:measurement(woma_su_t2020, woman_female_category__hybrid_contextual_reading, suppression_requirement, 2020, 0.56).
narrative_ontology:measurement(woma_su_t2022, woman_female_category__hybrid_contextual_reading, suppression_requirement, 2022, 0.57).
narrative_ontology:measurement(woma_su_t2025, woman_female_category__hybrid_contextual_reading, suppression_requirement, 2025, 0.58).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(woman_female_category__hybrid_contextual_reading, identity_coordination).
narrative_ontology:affects_constraint(woman_female_category__hybrid_contextual_reading, woman_female_category__sex_biology_reading).
narrative_ontology:affects_constraint(woman_female_category__hybrid_contextual_reading, woman_female_category__gender_identity_reading).

% DUAL FORMULATION NOTE:
% Family decomposition of the woman_female_category kernel. This story is the hybrid_contextual_reading, with moderate extraction (0.50) because the rule delivers a real criterion in each domain while imposing the reconciliation cost on the person. The sex_biology_reading concentrates membership on one biological criterion: lower administrative cost, higher cost to those whose identity diverges. The gender_identity_reading concentrates on self-identification: lower cost to trans people, contested where the sex branch currently governs. The three are separate constraints with separate extraction estimates, not one constraint with a measurement parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

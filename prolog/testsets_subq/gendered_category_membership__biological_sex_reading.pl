% ============================================================================
% CONSTRAINT STORY: gendered_category_membership__biological_sex_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_gendered_category_membership__biological_sex_reading, []).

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
 *   constraint_id: gendered_category_membership__biological_sex_reading
 *   human_readable: Natal-Sex Category Membership (biological sex reading)
 *   domain: social_ontology/bioethics/legal
 *
 * SUMMARY:
 *   This constraint is the biological_sex_reading of the
 *   gendered_category_membership kernel: membership in the categories 'woman'
 *   and 'man', and the legal sex entries that follow, is fixed by natal
 *   biological markers (chromosomes, gonads, hormones, reproductive anatomy).
 *   It is one reading among three, and this story describes only this one,
 *   with its own extractiveness, its own beneficiaries and payers, and its
 *   own stakeholder surface. The arrangement it describes is the standing
 *   machinery of sex-based classification as administered by registration
 *   authorities, sex-segregated services, and medical bodies, assessed across
 *   a seventy-year interval in which legal recognition expanded and then
 *   partially contracted. Under this reading the machinery is not a mistake
 *   to be corrected but a boundary to be preserved: trans women are outside
 *   the women's category, sex-segregated spaces preserve the binary boundary,
 *   and cis women are the class the boundary protects. What the reading's
 *   critics call exclusion, the reading calls maintenance. The metrics are
 *   authored independently of the reading's self-description: they describe
 *   what the arrangement does to the people it governs.
 *
 * KEY AGENTS:
 *   - vital_registration_authorities: institutional agenda-setter (constrained) â records sex at birth and issues the documents every other institution reads
 *   - sex_segregated_service_administrators: institutional agenda-setter (constrained) â applies the boundary in custody, sport, refuges, and care
 *   - sex_based_feminist_advocacy: organized agenda-setter (mobile) â campaigns and litigates for the natal-sex criterion
 *   - cis_women_space_users: organized beneficiary with secondary payer position (constrained) â receives homogeneous space without administering it, and is sometimes sorted by the same test
 *   - trans_women: moderate payer (identity_locked) â outside women's categories, bears the documentation and refusal burden
 *   - trans_men: moderate payer (identity_locked) â held to a category they do not claim in custody and care
 *   - intersex_people: powerless payer (trapped) â assigned at birth, no slot in the binary
 *   - trans_rights_advocacy_organizations: organized excluded (constrained) â argues for self-declaration, is not admitted as definitional authority
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(gendered_category_membership__biological_sex_reading, 0.66).
domain_priors:suppression_score(gendered_category_membership__biological_sex_reading, 0.68).
domain_priors:theater_ratio(gendered_category_membership__biological_sex_reading, 0.44).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(gendered_category_membership__biological_sex_reading, extractiveness, 0.66).
narrative_ontology:constraint_metric(gendered_category_membership__biological_sex_reading, suppression_requirement, 0.68).
narrative_ontology:constraint_metric(gendered_category_membership__biological_sex_reading, theater_ratio, 0.44).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(gendered_category_membership__biological_sex_reading, accessibility_collapse, 0.62).
narrative_ontology:constraint_metric(gendered_category_membership__biological_sex_reading, resistance, 0.58).

% --- Constraint claim ---
narrative_ontology:constraint_claim(gendered_category_membership__biological_sex_reading, tangled_rope).
narrative_ontology:human_readable(gendered_category_membership__biological_sex_reading, "Natal-Sex Category Membership (biological sex reading)").
narrative_ontology:topic_domain(gendered_category_membership__biological_sex_reading, "social_ontology/bioethics/legal").

domain_priors:requires_active_enforcement(gendered_category_membership__biological_sex_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(gendered_category_membership__biological_sex_reading, '159613ed-fed4-4717-b863-b189c91befb1').
narrative_ontology:cs_kernel_codification('159613ed-fed4-4717-b863-b189c91befb1', formalized).
narrative_ontology:cs_authority_grounding('159613ed-fed4-4717-b863-b189c91befb1', expertise).
narrative_ontology:cs_interpretation_layer_present('159613ed-fed4-4717-b863-b189c91befb1').
narrative_ontology:cs_reading_relation('159613ed-fed4-4717-b863-b189c91befb1', gendered_category_membership__gender_identity_reading, forecloses).
narrative_ontology:cs_reading_relation('159613ed-fed4-4717-b863-b189c91befb1', gendered_category_membership__social_role_reading, influences).
narrative_ontology:cs_axiom('159613ed-fed4-4717-b863-b189c91befb1', foundational, natal_sex_constitutes_category_membership).
narrative_ontology:cs_axiom_status(natal_sex_constitutes_category_membership, holdable).
narrative_ontology:cs_axiom_grounding('159613ed-fed4-4717-b863-b189c91befb1', natal_sex_constitutes_category_membership, empirically_contingent).
narrative_ontology:cs_axiom('159613ed-fed4-4717-b863-b189c91befb1', secondary, sex_segregated_services_require_sex_based_sorting).
narrative_ontology:cs_axiom_status(sex_segregated_services_require_sex_based_sorting, holdable).
narrative_ontology:cs_axiom_grounding('159613ed-fed4-4717-b863-b189c91befb1', sex_segregated_services_require_sex_based_sorting, instrumental).
narrative_ontology:cs_reference_frame('159613ed-fed4-4717-b863-b189c91befb1', binary_natal_sex_records).
narrative_ontology:cs_drift_state('159613ed-fed4-4717-b863-b189c91befb1', contemporary_self_id_era, gap(repudiation_pressure, substantial, true)).
narrative_ontology:cs_created_at('159613ed-fed4-4717-b863-b189c91befb1', '').
narrative_ontology:cs_kernel_id(gendered_category_membership__biological_sex_reading, gendered_category_membership).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(gendered_category_membership__biological_sex_reading, cis_women_space_users).
narrative_ontology:constraint_victim(gendered_category_membership__biological_sex_reading, trans_women).
narrative_ontology:constraint_victim(gendered_category_membership__biological_sex_reading, trans_men).
narrative_ontology:constraint_victim(gendered_category_membership__biological_sex_reading, intersex_people).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(gendered_category_membership__biological_sex_reading, cis_women_space_users).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Record sex at birth from a clinician's observation of external anatomy and issue the documents (birth record, identity papers, passport) that every other institution reads. They do not decide biology; they apply a statutory threshold and a form. A single entry at birth flows into custody, sport, marriage, and medical records, which is what makes the category portable. Changing the entry is a legal procedure with evidentiary requirements, and the content of those requirements is what the contest is about.
narrative_ontology:constraint_stakeholder(gendered_category_membership__biological_sex_reading, vital_registration_authorities, agenda_setter,
    institutional, generational, constrained, national).

% Sports federations, prison systems, refuges and shelters, and hospital departments that must sort people into sexed facilities and categories every day. They carry legal duties (equal treatment, safety, medical relevance) and liability when sorting goes wrong, so they prefer a criterion verifiable by a document rather than by testimony. Eligibility panels in sport and housing decisions in custody are where their discretion is most visible and where the tests (documents, hormone levels, anatomy) are actually applied.
narrative_ontology:constraint_stakeholder(gendered_category_membership__biological_sex_reading, sex_segregated_service_administrators, agenda_setter,
    institutional, generational, constrained, national).

% Coalitions organized around the claim that women's rights are sex-based rights: they campaign on self-identification legislation, litigate service exemptions, and lobby sports bodies. They collect attention, funding, and political capital from the boundary's salience, and they are this criterion's main public voice. Their claim is that women's safety, privacy, and fairness depend on natal sex; their opponents say the same claim functions as a cover for excluding trans women.
narrative_ontology:constraint_stakeholder(gendered_category_membership__biological_sex_reading, sex_based_feminist_advocacy, agenda_setter,
    organized, generational, mobile, national).

% Women who use sex-segregated spaces: refuges, changing rooms, hospital wards, custodial housing, and sport. They receive the boundary's benefit without administering it: a space sorted by a document they already hold. Most never have their own sex status examined. Some do: women who look insufficiently feminine, infertile women, women with intersex conditions raised as girls, and athletes subjected to eligibility tests are sorted by the same machinery, which makes their position inside this arrangement double.
narrative_ontology:constraint_stakeholder(gendered_category_membership__biological_sex_reading, cis_women_space_users, beneficiary,
    organized, biographical, constrained, local).
narrative_ontology:stakeholder_secondary_role(gendered_category_membership__biological_sex_reading, cis_women_space_users, payer).

% Women recorded male at birth. Under this criterion they are outside women's spaces, women's sport categories, and some women's care pathways regardless of how they live, and they must present documents that in many jurisdictions cannot be changed at all or only with medical evidence. Leaving the boundary would mean ceasing to live as women, which is not an available option; what is available is passing, avoiding institutions, or litigating. They bear the documentation burden, the refusal risk, and the elevated risk of violence that comes with being legible as trans.
narrative_ontology:constraint_stakeholder(gendered_category_membership__biological_sex_reading, trans_women, payer,
    moderate, biographical, identity_locked, national).

% Men recorded female at birth. The same criterion can place them in women's custodial housing and women's medical pathways, holding them to a category they do not claim. Their costs are less discussed than trans women's in the public contest, but the custody and care outcomes are concrete, and their documentation burden mirrors trans women's.
narrative_ontology:constraint_stakeholder(gendered_category_membership__biological_sex_reading, trans_men, payer,
    moderate, biographical, identity_locked, national).

% People born with sex characteristics that do not fit typical definitions of male or female anatomy (atypical chromosomes, gonads, hormones, or genitalia). The binary criterion has no slot for them, so the arrangement handles them by assignment: a clinician or parent picks a category at birth, sometimes with surgical or hormonal modification before the person can consent. As adults many find that the documents and medical records from that assignment do not match their bodies or their sense of themselves, and that both kinds of record are hard to change.
narrative_ontology:constraint_stakeholder(gendered_category_membership__biological_sex_reading, intersex_people, payer,
    powerless, biographical, trapped, national).

% Organizations arguing that category membership should follow self-declaration and that sex-segregated services should admit by identity or individualized assessment. They are visible in the public argument but are not admitted as definitional authorities under this criterion: their testimony enters the process as contestation, evidence, or litigation, never as the criterion itself. Where self-identification legislation passes they are the ones who drafted it; where natal sex governs, their position is structurally outside the definition.
narrative_ontology:constraint_stakeholder(gendered_category_membership__biological_sex_reading, trans_rights_advocacy_organizations, excluded,
    organized, biographical, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(gendered_category_membership__biological_sex_reading, diffuse).
narrative_ontology:fixing_cost_class(gendered_category_membership__biological_sex_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Supplies one publicly legible, document-verifiable criterion for allocating sex-segregated services (refuge beds, custodial housing, sporting categories, obstetric and gynecological care) and for recording a stable legal identity from birth, so that institutions do not have to adjudicate membership case by case.
% TRANSFER_FUNCTION: Moves recognition, legal standing, and access to sexed spaces and care away from people whose sex characteristics or identity do not match their assigned category and toward the institutions that administer the binary and the users whose access is thereby kept homogeneous; it also moves the administrative cost of proof onto the people who must document themselves.
% ABSENT_VOICES: Trans people, especially trans women, and intersex people are governed by the criterion but appear in the definition process only as its objects: their self-accounts are admitted as contestation, not as definitional authority. Intersex people are the most absent, since assignment often happens surgically before the person can speak at all.
% DISAPPEARANCE_RATIONALE: If the natal-sex criterion vanished overnight, vital registration, custodial housing, sporting categories, refuge admissions, and gynecological care pathways would all have to be redesigned at once; whatever replaced it would still have to solve the same allocation and record-keeping problems under a different criterion.
% FOUNDING_PROBLEM: Administrative and physical reality: human reproduction is sexed, some services need a sex-based sort, and states needed a stable identity record at birth that does not depend on the person's later testimony.
% FOUNDING_PROBLEM_CORROBORATION: Sex-segregated service providers and registration authorities attest that the allocation problem is live. Trans and intersex advocacy organizations, several medical bodies, and a number of courts attest that it is solved well enough by narrower, context-specific criteria and that the arrangement now serves boundary maintenance more than allocation. No single party outside the beneficiary set attests the founding problem as this reading states it.
narrative_ontology:disappearance_verdict(gendered_category_membership__biological_sex_reading, world_rearranges).
narrative_ontology:founding_problem_status(gendered_category_membership__biological_sex_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(gendered_category_membership__biological_sex_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(gendered_category_membership__biological_sex_reading, 'none', 1).
narrative_ontology:epsilon_provenance(gendered_category_membership__biological_sex_reading, 0.66, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(gendered_category_membership__biological_sex_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(gendered_category_membership__biological_sex_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(gendered_category_membership__biological_sex_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.66) is substantial but not total: the arrangement delivers real allocation services while imposing documentation burdens, exclusion, and non-consensual assignment on those who do not fit. Suppression (0.68) is higher because the boundary is maintained by law and institutional procedure rather than by participants' preference: documents, eligibility tests, custody decisions. Theater (0.44) is moderate: the protective function is real in some domains (refuges, obstetrics) and largely ceremonial in others; chromosome testing in sport was abandoned in 1999 as beside the point, and 'sex verification' has repeatedly proxied for appearance. The series runs on one shared time grid so every metric is authored at every examined year; the post-2018 upturn reflects the recent wave of document rollbacks and sport eligibility bans after a period of legal expansion. Claimed type is tangled rope: there is a genuine coordination problem and asymmetric extraction through the same structure, and both survive. On the receipt surface, gain_flow is diffuse because the benefit is a broad coordination good spread across space users, administrators, and the state's legibility interest, with no seat capturing a rent proportional to what is extracted; fixing_cost is prohibitive for the arrangement as a whole, since the document layer alone is comparatively cheap to change and has changed in many jurisdictions, while the service layer would require simultaneous redesign of custody, sport, refuges, and obstetric care.
 *
 * PERSPECTIVAL GAP:
 *   From the registration and service-administration seats the arrangement is a liability-managed allocation problem with a verifiable criterion. From cis women space users it is a protective boundary received without administering it. From trans women and trans men the same boundary is a document-by-document obstacle course that cannot be exited without abandoning how they live. From intersex people it is an assignment made before consent. From trans rights advocacy it is a definition they are not permitted to supply. The engine computes these differences from power, exit options, and beneficiary/payer declarations; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: cis women space users, who collect homogeneous space without running it, plus the administrators who convert the boundary into institutional authority. Payers: trans women and trans men (exclusion, documentation burden, custody and care mismatch) and intersex people (non-consensual assignment, no slot in the binary); these are declared victims structurally and carry role payer in the stakeholder list. Exit modulation: trans people are identity_locked, since leaving the constraint would mean abandoning how they live; intersex people are trapped, since the assignment precedes their agency; administrators are constrained by statute; advocacy is constrained by exclusion from the definition process.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem is an allocation and record-keeping problem, and it is not dead: refuges, obstetrics, and custody genuinely need a sort. The open question is whether the natal-sex criterion remains the needed instrument or has outlived its function and persists for boundary maintenance. The reading says the problem is live and the criterion necessary; its critics say the problem is better solved by narrower, context-specific criteria and that the binary persists by inertia and political investment. Classifying as tangled rope rather than mountain keeps the real coordination from being dismissed; classifying as tangled rope rather than snare keeps the extraction from hiding behind the coordination. The theater ratio is where the mandatrophy question is measured: the more the enforcement is ceremonial (tests that track neither the actual harm nor the actual performance advantage), the more the arrangement runs on mandate rather than function.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_identity,
    'Which reading of the gendered_category_membership kernel does this constraint instantiate, and what would either sibling reading change structurally?',
    'Compare with the sibling constraints gendered_category_membership__gender_identity_reading and gendered_category_membership__social_role_reading. The identity reading relocates the criterion to self-declaration, which turns trans women from payers into beneficiaries of the gatekeeping and empties the documentation machinery of its object. The social-role reading relocates it to sustained recognition, which re-sorts trans people by passing status and also re-sorts gender-nonconforming cis people.',
    'If a sibling reading were adopted, this constraint''s beneficiary and victim sets would invert or re-sort, and its extractiveness would be assessed against a different criterion for the same persons.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_identity, conceptual, 'Committer-axis: which reading this is, and what the siblings would change.').

omega_variable(
    membership_criterion_disagreement_locus,
    'Where exactly do the readings disagree: the empirical facts of sex development, the definition of category membership, or the normative weighting of costs?',
    'Separate the empirical layer (sex characteristics are bimodal rather than strictly binary; estimates of intersex conditions run from roughly 1 in 100 births for some atypical condition to roughly 1 in 2000 for clearly atypical genitalia, depending on the definition) from the definitional layer (what makes a person a member) and the normative layer (whose costs count). Stated reasons and institutional decisions show the readings converge on much of the biology and diverge on the criterion.',
    'If the dispute is definitional rather than empirical, no evidence about chromosomes can settle it, and the constraint''s classification must rest on its normative and institutional structure rather than on naturalness.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(membership_criterion_disagreement_locus, conceptual, 'Locates the kernel disagreement between empirical, definitional, and normative layers.').

omega_variable(
    binary_naturalness,
    'Is the binary sex category a natural fact of biology or a constructed administrative threshold?',
    'Compare the marker distribution (bimodal with a populated middle) against the administrative threshold choices (which marker counts, at what age, tested how). Identical biology is classified differently across jurisdictions and sports bodies, which shows the threshold is a choice.',
    'If natural, the extraction is the price of an inescapable fact; if constructed, the enforcement cost and the payer set are the arrangement''s responsibility rather than nature''s, and the claimed naturalness would be a false summit.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(binary_naturalness, conceptual, 'The natural-fact versus constructed-threshold question behind the reading''s claimed naturalness.').

omega_variable(
    cis_women_beneficiary_or_subject,
    'Are cis women net beneficiaries of the natal-sex criterion or also its subjects?',
    'Track women who fail the test without being trans: athletes with differences in sex development, women with androgen insensitivity, infertile women, and women whose appearance is policed in sexed spaces.',
    'If cis women are substantially governed by the same test, the beneficiary set shrinks and their directionality moves toward the target end; if they are net beneficiaries, the mixed coordination-plus-extraction structure is confirmed.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(cis_women_beneficiary_or_subject, empirical, 'Whether the class the reading protects is also governed by the test.').

omega_variable(
    intersex_threshold_coherence,
    'Can the binary membership test be applied to intersex bodies without arbitrary thresholds?',
    'Medical registry data on differences in sex development plus the record of involuntary assignment and surgery; compare how the same body is classified by different institutions.',
    'If the test requires arbitrary thresholds at the margin, the criterion is administrative at the margin, and intersex people''s trapped status drives high directionality.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(intersex_threshold_coherence, empirical, 'Threshold arbitrariness at the biological margin.').

omega_variable(
    suppression_structural_or_internalized,
    'Is the suppression borne by trans people structural (documents, eligibility, custody, care gatekeeping) or internalized (closeting, passing pressure, self-monitoring)?',
    'Compare distress and disclosure outcomes across jurisdictions with and without self-declaration, and follow post-reform trajectories: if suppression persists after the structural barriers fall, it is partly internalized.',
    'If internalized, effective suppression is higher than the structural measure suggests and travels with the person after reform.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_structural_or_internalized, empirical, 'Structural versus internalized suppression mechanism.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(gendered_category_membership__biological_sex_reading, 1955, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(gend_tr_t1955, gendered_category_membership__biological_sex_reading, theater_ratio, 1955, 0.25).
narrative_ontology:measurement(gend_tr_t1975, gendered_category_membership__biological_sex_reading, theater_ratio, 1975, 0.38).
narrative_ontology:measurement(gend_tr_t1990, gendered_category_membership__biological_sex_reading, theater_ratio, 1990, 0.5).
narrative_ontology:measurement(gend_tr_t2005, gendered_category_membership__biological_sex_reading, theater_ratio, 2005, 0.47).
narrative_ontology:measurement(gend_tr_t2018, gendered_category_membership__biological_sex_reading, theater_ratio, 2018, 0.43).
narrative_ontology:measurement(gend_tr_t2025, gendered_category_membership__biological_sex_reading, theater_ratio, 2025, 0.44).

% Extraction over time
narrative_ontology:measurement(gend_be_t1955, gendered_category_membership__biological_sex_reading, base_extractiveness, 1955, 0.82).
narrative_ontology:measurement(gend_be_t1975, gendered_category_membership__biological_sex_reading, base_extractiveness, 1975, 0.78).
narrative_ontology:measurement(gend_be_t1990, gendered_category_membership__biological_sex_reading, base_extractiveness, 1990, 0.74).
narrative_ontology:measurement(gend_be_t2005, gendered_category_membership__biological_sex_reading, base_extractiveness, 2005, 0.7).
narrative_ontology:measurement(gend_be_t2018, gendered_category_membership__biological_sex_reading, base_extractiveness, 2018, 0.63).
narrative_ontology:measurement(gend_be_t2025, gendered_category_membership__biological_sex_reading, base_extractiveness, 2025, 0.66).

% Suppression requirement over time
narrative_ontology:measurement(gend_su_t1955, gendered_category_membership__biological_sex_reading, suppression_requirement, 1955, 0.92).
narrative_ontology:measurement(gend_su_t1975, gendered_category_membership__biological_sex_reading, suppression_requirement, 1975, 0.84).
narrative_ontology:measurement(gend_su_t1990, gendered_category_membership__biological_sex_reading, suppression_requirement, 1990, 0.78).
narrative_ontology:measurement(gend_su_t2005, gendered_category_membership__biological_sex_reading, suppression_requirement, 2005, 0.72).
narrative_ontology:measurement(gend_su_t2018, gendered_category_membership__biological_sex_reading, suppression_requirement, 2018, 0.62).
narrative_ontology:measurement(gend_su_t2025, gendered_category_membership__biological_sex_reading, suppression_requirement, 2025, 0.68).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(gendered_category_membership__biological_sex_reading, identity_coordination).
narrative_ontology:affects_constraint(gendered_category_membership__biological_sex_reading, gendered_category_membership__gender_identity_reading).
narrative_ontology:affects_constraint(gendered_category_membership__biological_sex_reading, gendered_category_membership__social_role_reading).

% DUAL FORMULATION NOTE:
% Constraint family for the gendered_category_membership kernel: biological_sex_reading (membership by natal markers), gender_identity_reading (membership by self-declaration), social_role_reading (membership by sustained recognition). Same kernel, three structurally distinct constraints: the same persons sort differently under each, so each reading carries its own extractiveness, its own beneficiary and victim sets, and its own stakeholder surface. They are linked, not merged.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

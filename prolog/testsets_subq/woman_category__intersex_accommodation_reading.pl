% ============================================================================
% CONSTRAINT STORY: woman_category__intersex_accommodation_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_woman_category__intersex_accommodation_reading, []).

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
    narrative_ontology:cs_created_at/2,
    narrative_ontology:epsilon_provenance/5,
    narrative_ontology:human_readable/2,
    narrative_ontology:topic_domain/2.

/* ==========================================================================
   1. NARRATIVE CONTEXT
   ========================================================================== */

/**
 * CONSTRAINT IDENTIFICATION
 *   constraint_id: woman_category__intersex_accommodation_reading
 *   human_readable: Binary Sex-Category Gate in Law, Medicine and Sport (Intersex-Accommodation Reading)
 *   domain: political_philosophy/law/social_policy/bioethics
 *
 * SUMMARY:
 *   This is one reading of the woman_category kernel: the
 *   intersex-accommodation reading, which holds that 'woman' is grounded in
 *   female biology understood as a spectrum, so that people with intersex
 *   variations who do not fit the male category belong inside it. The
 *   constraint under contest is the binary sex-category gate as administered
 *   by civil registries, clinical protocols, and sports eligibility panels.
 *   Per the kernel-reading rule, epsilon is authored for the standing
 *   arrangement as this reading sees it, not for the inclusive rule the
 *   reading would put in place: the arrangement governs a small boundary
 *   population with severe per-capita costs (non-consensual surgery, hormonal
 *   eligibility testing, legal mismatch) and concentrates those costs in
 *   elite sport. The interval t=0..30 maps roughly to 1995-2025: clinical
 *   reform in a few jurisdictions (Malta 2015), evidentiary defeats and
 *   revisions in sport (Chand 2015, Semenya 2019, the 2023 testosterone
 *   limit), and third-marker recognition in some states (Germany and Austria
 *   2018).
 *
 * KEY AGENTS:
 *   - people_with_intersex_variations: primary cost-bearer (powerless/constrained)
 *   - elite_women_athletes_with_dsd: concentrated cost-bearer in sport (moderate/constrained)
 *   - typical_female_athletes: protected beneficiary (moderate/constrained)
 *   - sex_segregated_service_users: protected beneficiary (moderate/constrained)
 *   - sports_eligibility_authorities: boundary administrator (institutional/mobile)
 *   - clinical_guideline_bodies: standard-setter (institutional/mobile)
 *   - civil_registration_authorities: legal marker administrator (institutional/mobile)
 *   - intersex_advocacy_organizations: excluded voice (organized/constrained)
 *   - human_rights_courts_and_tribunals: analytical observer (institutional/analytical)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(woman_category__intersex_accommodation_reading, 0.55).
domain_priors:suppression_score(woman_category__intersex_accommodation_reading, 0.62).
domain_priors:theater_ratio(woman_category__intersex_accommodation_reading, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(woman_category__intersex_accommodation_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(woman_category__intersex_accommodation_reading, suppression_requirement, 0.62).
narrative_ontology:constraint_metric(woman_category__intersex_accommodation_reading, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(woman_category__intersex_accommodation_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(woman_category__intersex_accommodation_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(woman_category__intersex_accommodation_reading, tangled_rope).
narrative_ontology:human_readable(woman_category__intersex_accommodation_reading, "Binary Sex-Category Gate in Law, Medicine and Sport (Intersex-Accommodation Reading)").
narrative_ontology:topic_domain(woman_category__intersex_accommodation_reading, "political_philosophy/law/social_policy/bioethics").

domain_priors:requires_active_enforcement(woman_category__intersex_accommodation_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(woman_category__intersex_accommodation_reading, '08f1b7ae-91b6-4497-bb68-820fddb1c64d').
narrative_ontology:cs_kernel_codification('08f1b7ae-91b6-4497-bb68-820fddb1c64d', distributed).
narrative_ontology:cs_authority_grounding('08f1b7ae-91b6-4497-bb68-820fddb1c64d', extraction).
narrative_ontology:cs_interpretation_layer_present('08f1b7ae-91b6-4497-bb68-820fddb1c64d').
narrative_ontology:cs_reading_relation('08f1b7ae-91b6-4497-bb68-820fddb1c64d', woman_category__sex_biology_reading, influences).
narrative_ontology:cs_reading_relation('08f1b7ae-91b6-4497-bb68-820fddb1c64d', woman_category__gender_identity_reading, coexists_with).
narrative_ontology:cs_axiom('08f1b7ae-91b6-4497-bb68-820fddb1c64d', foundational, sex_spectrum_membership_criterion).
narrative_ontology:cs_axiom_status(sex_spectrum_membership_criterion, holdable).
narrative_ontology:cs_axiom_grounding('08f1b7ae-91b6-4497-bb68-820fddb1c64d', sex_spectrum_membership_criterion, empirically_contingent).
narrative_ontology:cs_axiom('08f1b7ae-91b6-4497-bb68-820fddb1c64d', foundational, bodily_integrity_precedes_category_assignment).
narrative_ontology:cs_axiom_status(bodily_integrity_precedes_category_assignment, holdable).
narrative_ontology:cs_axiom_grounding('08f1b7ae-91b6-4497-bb68-820fddb1c64d', bodily_integrity_precedes_category_assignment, deontological).
narrative_ontology:cs_created_at('08f1b7ae-91b6-4497-bb68-820fddb1c64d', '').
narrative_ontology:cs_kernel_id(woman_category__intersex_accommodation_reading, woman_category).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(woman_category__intersex_accommodation_reading, typical_female_athletes).
narrative_ontology:constraint_beneficiary(woman_category__intersex_accommodation_reading, sex_segregated_service_users).
narrative_ontology:constraint_victim(woman_category__intersex_accommodation_reading, people_with_intersex_variations).
narrative_ontology:constraint_victim(woman_category__intersex_accommodation_reading, elite_women_athletes_with_dsd).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Live with chromosomal, gonadal, or anatomical configurations that do not match the typical male or female template. Institutions classify them rather than the reverse: registries assign a legal marker (in some countries only after surgical assignment), clinical protocols have historically offered normalizing surgery and hormones from infancy, and eligibility rules subject some variations to hormonal testing. A few jurisdictions now ban surgery on minors and offer X markers; most do not. They cannot exit the classification, only move between jurisdictions with different rules. The intersex-accommodation reading holds that when their biology does not fit the male category they belong inside the woman category.
narrative_ontology:constraint_stakeholder(woman_category__intersex_accommodation_reading, people_with_intersex_variations, payer,
    powerless, biographical, constrained, global).

% Compete in the women's category while carrying DSD or hyperandrogenism conditions (Caster Semenya, Dutee Chand, Francine Niyonsaba). Eligibility regulations require them to lower testosterone by medication or surgery, or to leave the category and often the sport. Panels first suspended those regulations for insufficient evidence (2015) and later upheld revised versions (2019); further challenges continue in national and human-rights courts. Their careers are the site where the boundary between ambiguous biology and performance advantage is actually enforced, and the evidentiary burden keeps landing on them.
narrative_ontology:constraint_stakeholder(woman_category__intersex_accommodation_reading, elite_women_athletes_with_dsd, payer,
    moderate, biographical, constrained, global).

% Compete in the women's category and receive the shield of its boundary without administering it. They are the stated justification for eligibility rules and for keeping the category binary in sport. The competitive field they enter is protected by exclusions they did not design; they bear none of those exclusions' costs and have little formal voice in the rules.
narrative_ontology:constraint_stakeholder(woman_category__intersex_accommodation_reading, typical_female_athletes, beneficiary,
    moderate, biographical, constrained, global).

% Use women-only services (shelters, prisons, hospital wards, changing rooms) justified by safety and privacy. They depend on the category being legible and enforceable, and receive that legibility as a benefit without administering the boundary. The intersex-accommodation reading does not ask them to give up the service; it asks that the membership rule stop requiring bodily normalization.
narrative_ontology:constraint_stakeholder(woman_category__intersex_accommodation_reading, sex_segregated_service_users, beneficiary,
    moderate, biographical, constrained, national).

% Set and enforce eligibility criteria (World Athletics, the IOC, federations), run testing, and adjudicate cases. They justify the rules as protecting competitive fairness. Each legal defeat forces a revision rather than an abandonment, and their mandate depends on the category staying credible. They bear legal exposure and legitimacy costs from the boundary, and their authority is stabilized by maintaining it.
narrative_ontology:constraint_stakeholder(woman_category__intersex_accommodation_reading, sports_eligibility_authorities, agenda_setter,
    institutional, generational, mobile, global).

% Standard-setting medical bodies in pediatric endocrinology, surgery, urology, and psychiatry. They historically recommended early surgery and concealment, and are now revising toward deferral and disclosure under human-rights pressure (Malta's 2015 ban, professional statements since 2017, some national reforms). Practitioners still perform surgeries and families still receive the binary script, so the guidelines mediate between evidence, parental demand, and institutional habit.
narrative_ontology:constraint_stakeholder(woman_category__intersex_accommodation_reading, clinical_guideline_bodies, agenda_setter,
    institutional, generational, mobile, global).

% Record legal sex at birth and maintain registries used by identity documents, marriage, and prisons. Most require a single M or F marker; some allow X or self-declaration in other fields. They implement what legislatures specify, rarely initiate change, and absorb the administrative cost of any non-binary option.
narrative_ontology:constraint_stakeholder(woman_category__intersex_accommodation_reading, civil_registration_authorities, agenda_setter,
    institutional, generational, mobile, national).

% Speak for the boundary population in human-rights venues (UN treaty bodies, the Council of Europe, some parliaments) while remaining largely shut out of the clinical and sporting bodies that decide actual cases. They argue for bodily autonomy, self-determination, and demedicalization. Their exclusion from deciding rooms is itself an object of the constraint, and their access varies sharply by region.
narrative_ontology:constraint_stakeholder(woman_category__intersex_accommodation_reading, intersex_advocacy_organizations, excluded,
    organized, generational, constrained, global).

% Adjudicate the boundary: the European Court of Human Rights has handled Semenya's complaint against Switzerland; UN treaty bodies have called for prohibiting normalizing surgery; national constitutional courts have ruled on registries (Germany 2017, Austria 2018). They take testimony, weigh the sport-evidence and rights claims, and can impose remedies that alter enforcement. They neither collect from nor pay the constraint, though their legitimacy is staked on the outcome.
narrative_ontology:constraint_stakeholder(woman_category__intersex_accommodation_reading, human_rights_courts_and_tribunals, observer,
    institutional, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(woman_category__intersex_accommodation_reading, diffuse).
narrative_ontology:fixing_cost_class(woman_category__intersex_accommodation_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Supplies a workable membership rule for sex-segregated institutions (competitive sport, medical care, privacy and safety services, legal identity) so that each can run one category instead of renegotiating membership case by case.
% TRANSFER_FUNCTION: Moves eligibility, protection, and recognition from the boundary population to the conforming majority: people with intersex variations and DSD athletes yield bodily autonomy, competitive opportunity, and legal self-description; typical female athletes and sex-segregated service users receive a protected category and clear access; institutions receive stable administrative categories.
% ABSENT_VOICES: People with intersex variations, especially minors and those outside Europe and North America, are absent from the standard-setting rooms; their advocacy organizations are largely excluded from medical and sporting decision processes (role: excluded). Parents consenting under informational asymmetry, and people whose variation is never diagnosed, are also absent from the data.
% DISAPPEARANCE_RATIONALE: Sex-segregated sport, hospital wards, shelters, and registries would have to re-specify membership immediately; competitive categories would reorganize; surgical protocols and eligibility panels would lose their object. Daily life for most people would change little, because most membership is uncontested, but the institutions above would visibly rearrange.
% FOUNDING_PROBLEM: Administrative states, medicine, and sport needed one answer to who counts as a woman for registration, segregation, and eligibility; the answer chosen was binary assignment backed by surgery for atypical bodies, testing in sport, and registration in law.
% FOUNDING_PROBLEM_CORROBORATION: Attested outside the beneficiary set by intersex advocacy organizations, UN and Council of Europe human-rights bodies, courts (the ECtHR Semenya proceedings; the CAS Chand award), and independent endocrinologists and sport scientists who dispute the testosterone-advantage evidence. The governing bodies attest the administrative problem is still live; the reading attests that it is solved in a way that manufactures the boundary population's costs.
narrative_ontology:disappearance_verdict(woman_category__intersex_accommodation_reading, world_rearranges).
narrative_ontology:founding_problem_status(woman_category__intersex_accommodation_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(woman_category__intersex_accommodation_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(woman_category__intersex_accommodation_reading, 'none', 1).
narrative_ontology:epsilon_provenance(woman_category__intersex_accommodation_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(woman_category__intersex_accommodation_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(woman_category__intersex_accommodation_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(woman_category__intersex_accommodation_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness 0.55: per-capita costs are severe and involuntary, but aggregate extraction is bounded by the population size, so epsilon is moderate rather than high; it would be much higher if the referent were elite sport alone. Suppression 0.62: eligibility testing, consent structures for pediatric surgery, and registration rules are coercive, and alternative arrangements exist but unevenly across jurisdictions. Theater 0.40: the medical psychosocial-adjustment rationale has thinned (major bodies now recommend deferral) while sport's fairness rationale is actively defended and re-tightened. Accessibility collapse 0.45: the binary is enforced, but alternatives (X markers, deferral, self-determination laws) are visible and expanding in some regions. Resistance 0.55: CAS and ECtHR litigation, advocacy, and clinical dissent. The temporal series shows a cycle rather than monotone drift: extraction and theatricality fall as medicine reforms (t around 12-18) and rise as sport's eligibility regime hardens (t around 24-30), while suppression requirement rises throughout because testing capacity and legal gatekeeping grew. Claim and metrics are authored independently: tangled_rope is my structural claim; the metrics are what I believe is descriptively true.
 *
 * PERSPECTIVAL GAP:
 *   Seat divergence is structural. From the sports-eligibility seat the rule is a boundary protecting a coordination function against a demonstrated advantage; from the DSD athlete seat the same rule is an exclusion whose evidence has failed review more than once and whose costs fall entirely on a handful of people; from the clinical seat the protocols were care; from the intersex patient seat they were non-consensual normalization; from the typical female athlete seat the boundary is a shield received without administering it. Courts sit at the analytical edge: they see the whole structure but bear legitimacy costs either way. The engine computes each seat from power and exit options; nothing here is authored as a per-seat type.
 *
 * DIRECTIONALITY LOGIC:
 *   The cost-bearing seats are full targets: people with intersex variations and DSD athletes have costs flowing to them, no exit from the classification, and their bodies are the site of enforcement, so d sits near 1 (powerless or moderate, constrained exit). The beneficiary seats are damped: typical female athletes and sex-segregated service users receive the category's protection without enforcing it, so d sits near 0. Agenda setters administer the rule and collect stable authority from it; they bear legal and legitimacy costs but are not targets, so their d is low but not at the beneficiary end. Advocacy organizations are excluded from deciding rooms: they neither collect nor pay the extraction directly, though their members do, which keeps their derived position on the target side. Derivation from role and exit options is sufficient here; no power-atom override is needed, and none could distinguish the three institutional seats anyway.
 *
 * MANDATROPHY ANALYSIS:
 *   The kernel's mandate problem is the ambiguity between coordination and extraction. Read as pure coordination, the gate launders real costs (surgery, testing, exclusion) as administrative necessity. Read as pure extraction, it erases a live coordination function and real beneficiaries (competitive fairness, safety, privacy). The tangled-rope claim keeps both: genuine coordination, asymmetric extraction, active enforcement. The reading's distinctive move is that the coordination function does not require the binary form, so the extraction is separable in principle; whether it is separable in practice is the conceptual omega. mandatrophy_resolved is not declared because the mandate is contested, not outlived: sport's fairness problem is live even if the current solution is over-broad.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_dependence,
    'This constraint is one reading (intersex_accommodation_reading) of the woman_category kernel; how much of the classification depends on the reading adopted rather than on the standing arrangement?',
    'Hold the kernel and the arrangement fixed and generate the sibling readings (sex_biology_reading, gender_identity_reading) as separate constraints; compare their epsilon, beneficiary and cost-bearer structure, and seat classifications.',
    'The siblings relocate the disagreement: sex_biology_reading keeps membership binary and treats XY DSD women as non-members, while gender_identity_reading makes identification the decisive fact and so changes who bears the costs. Under this reading the boundary population (Semenya case) is the cost-bearing set; under the others it is different people, so seat classifications are reading-relative even though the arrangement is shared.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_dependence, conceptual, 'Kernel-reading dependence: one reading of woman_category among three.').

omega_variable(
    elite_sport_epsilon_decomposition,
    'Is the elite-sport eligibility case the same constraint as the general binary gate at much higher intensity, or a separate constraint that needs its own epsilon?',
    'Compare per-capita extraction and enforcement intensity across domains; if sport''s epsilon is an order of magnitude above the general policy domain, decompose into two linked stories per the epsilon-invariance principle.',
    'If separate, this story''s moderate epsilon averages a low-epsilon general domain with a high-epsilon sport domain, masking a snare-like eligibility mechanism inside a tangled-rope category gate.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(elite_sport_epsilon_decomposition, conceptual, 'Whether the elite-sport boundary is a distinct constraint from the general binary gate.').

omega_variable(
    testosterone_performance_evidence,
    'Do testosterone differences in DSD athletes confer a material performance advantage that justifies eligibility limits, or are the limits exclusion dressed as fairness?',
    'Independent, replicated performance data free of the governing bodies'' selection effects; the CAS found the evidence insufficient in 2015 and accepted revised evidence for some events in 2019.',
    'If the advantage is established, the eligibility rule protects a coordination function (tangled rope); if not, it is a snare extracting from a handful of athletes for the appearance of fairness.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(testosterone_performance_evidence, empirical, 'Evidentiary basis for the testosterone eligibility limits.').

omega_variable(
    suppression_mechanism_structural_or_internalized,
    'Is the suppression borne by people with intersex variations primarily structural (surgery, registries, eligibility rules) or internalized (binary self-concept, secrecy, absorbed stigma)?',
    'Post-reform trajectory in jurisdictions that banned surgery and offered non-binary markers (for example Malta): if distress and concealment persist after the structural mechanisms are removed, the internalized component is substantial.',
    'If internalized, effective suppression stays above the structural measure and the affected seats remain nearer the full-target end after formal accommodation.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_structural_or_internalized, empirical, 'Structural versus internalized suppression mechanism.').

omega_variable(
    population_estimate_ambiguity,
    'How large is the governed boundary population (estimates run from roughly 0.02 percent under narrow DSD definitions to roughly 1.7 percent for all intersex variations)?',
    'Standardized epidemiological definitions plus registry data from jurisdictions with non-binary markers or routine variation diagnoses.',
    'Aggregate extraction scales with the population; at the high estimate the cost is a broad public-health burden rather than a niche anomaly, and the small-population justification for a low epsilon fails.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(population_estimate_ambiguity, empirical, 'Population size underlying the epsilon weighting.').

omega_variable(
    fairness_priority_in_womens_sport,
    'Should women''s competition prioritize a protected performance class or maximal inclusion of people with atypical biology?',
    'Normative deliberation among governing bodies and affected athletes; no empirical data settles it.',
    'A fairness-priority answer supports the eligibility boundary; an inclusion-priority answer classifies the same rules as extraction. The two answers yield different types for the sport seats.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(fairness_priority_in_womens_sport, preference, 'Normative priority between competitive fairness and inclusion.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(woman_category__intersex_accommodation_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(woma_tr_t0, woman_category__intersex_accommodation_reading, theater_ratio, 0, 0.42).
narrative_ontology:measurement(woma_tr_t6, woman_category__intersex_accommodation_reading, theater_ratio, 6, 0.38).
narrative_ontology:measurement(woma_tr_t12, woman_category__intersex_accommodation_reading, theater_ratio, 12, 0.33).
narrative_ontology:measurement(woma_tr_t18, woman_category__intersex_accommodation_reading, theater_ratio, 18, 0.31).
narrative_ontology:measurement(woma_tr_t24, woman_category__intersex_accommodation_reading, theater_ratio, 24, 0.35).
narrative_ontology:measurement(woma_tr_t30, woman_category__intersex_accommodation_reading, theater_ratio, 30, 0.4).

% Extraction over time
narrative_ontology:measurement(woma_be_t0, woman_category__intersex_accommodation_reading, base_extractiveness, 0, 0.6).
narrative_ontology:measurement(woma_be_t6, woman_category__intersex_accommodation_reading, base_extractiveness, 6, 0.57).
narrative_ontology:measurement(woma_be_t12, woman_category__intersex_accommodation_reading, base_extractiveness, 12, 0.54).
narrative_ontology:measurement(woma_be_t18, woman_category__intersex_accommodation_reading, base_extractiveness, 18, 0.52).
narrative_ontology:measurement(woma_be_t24, woman_category__intersex_accommodation_reading, base_extractiveness, 24, 0.53).
narrative_ontology:measurement(woma_be_t30, woman_category__intersex_accommodation_reading, base_extractiveness, 30, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(woma_su_t0, woman_category__intersex_accommodation_reading, suppression_requirement, 0, 0.48).
narrative_ontology:measurement(woma_su_t6, woman_category__intersex_accommodation_reading, suppression_requirement, 6, 0.52).
narrative_ontology:measurement(woma_su_t12, woman_category__intersex_accommodation_reading, suppression_requirement, 12, 0.55).
narrative_ontology:measurement(woma_su_t18, woman_category__intersex_accommodation_reading, suppression_requirement, 18, 0.58).
narrative_ontology:measurement(woma_su_t24, woman_category__intersex_accommodation_reading, suppression_requirement, 24, 0.6).
narrative_ontology:measurement(woma_su_t30, woman_category__intersex_accommodation_reading, suppression_requirement, 30, 0.62).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(woman_category__intersex_accommodation_reading, identity_coordination).
narrative_ontology:affects_constraint(woman_category__intersex_accommodation_reading, sex_biology_reading).
narrative_ontology:affects_constraint(woman_category__intersex_accommodation_reading, gender_identity_reading).

% DUAL FORMULATION NOTE:
% Constraint family: the woman_category kernel decomposes into three linked readings. This reading (intersex accommodation) is the spectrum-biological middle: it keeps biology as the ground of membership but rejects the binary. It exerts legitimacy pressure on sex_biology_reading, whose criterion it contradicts for XY DSD women, and shares institutional terrain with gender_identity_reading in rights and medical domains while parting from it in sport and registration. Network edges here are family co-reading links, not causal derivative edges.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

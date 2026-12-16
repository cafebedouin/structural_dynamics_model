% ============================================================================
% CONSTRAINT STORY: woman_category__sex_biology_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_woman_category__sex_biology_reading, []).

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
    narrative_ontology:suppression_profile/2,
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
 *   constraint_id: woman_category__sex_biology_reading
 *   human_readable: Sex-Based Membership Criterion for the Category 'Woman'
 *   domain: political_philosophy/law/social_policy/bioethics
 *
 * SUMMARY:
 *   This story is the sex-biology reading of the woman_category kernel: the
 *   claim that 'woman' means adult human female, with membership fixed by
 *   chromosomes, anatomy and reproductive function, and XX with female
 *   reproductive anatomy treated as the typical case. The constraint is the
 *   classification arrangement itself, not the biological fact beneath it:
 *   registries, wards, shelters, prisons, sports categories and research
 *   datasets that use the sex marker to decide who is admitted. Assessed by
 *   this reading's own lights, the arrangement is mostly justified
 *   coordination with real but minority costs; the authored metrics record a
 *   moderate hybrid rather than a pure coordination mechanism, because the
 *   same boundary that protects women in intimate spaces is enforced against
 *   trans women, intersex people and athletes with DSD. The reading is one of
 *   three: gender_identity_reading and intersex_accommodation_reading share
 *   the same referent and author different Îµ. The claim/metric gap is
 *   deliberate and not reconciled: the reading presents the category as
 *   natural (mountain-like), while the authored claim is tangled_rope because
 *   the institutional arrangement has beneficiaries, cost-bearers and active
 *   enforcement, and the biological substrate it tracks is a separate,
 *   mountain-like constraint.
 *
 * KEY AGENTS:
 *   - sex_category_administrators: agenda setter (institutional/mobile) â writes and enforces the boundary
 *   - women_in_single_sex_services: beneficiary (moderate/constrained) â receives protection in intimate spaces
 *   - female_athletes: beneficiary with payer exposure (moderate/constrained) â protected category, scrutinised body
 *   - female_patients: beneficiary (moderate/constrained) â receives sex-specific care and research attention
 *   - transgender_women: target (powerless/constrained) â excluded by the rule unless excepted
 *   - intersex_people: target (powerless/trapped) â resolved administratively by the rule
 *   - athletes_with_dsd: target (powerless/trapped) â concentrated enforcement of the boundary
 *   - nonbinary_people: excluded (powerless/trapped) â no category at all
 *   - courts_and_human_rights_bodies: analytical observer (institutional/analytical) â adjudicates the boundary
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(woman_category__sex_biology_reading, 0.42).
domain_priors:suppression_score(woman_category__sex_biology_reading, 0.45).
domain_priors:theater_ratio(woman_category__sex_biology_reading, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(woman_category__sex_biology_reading, extractiveness, 0.42).
narrative_ontology:constraint_metric(woman_category__sex_biology_reading, suppression_requirement, 0.45).
narrative_ontology:constraint_metric(woman_category__sex_biology_reading, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(woman_category__sex_biology_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(woman_category__sex_biology_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(woman_category__sex_biology_reading, tangled_rope).
narrative_ontology:human_readable(woman_category__sex_biology_reading, "Sex-Based Membership Criterion for the Category 'Woman'").
narrative_ontology:topic_domain(woman_category__sex_biology_reading, "political_philosophy/law/social_policy/bioethics").

domain_priors:requires_active_enforcement(woman_category__sex_biology_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(woman_category__sex_biology_reading, '8528ba35-e3ef-4bae-a68d-56fae3411400').
narrative_ontology:cs_kernel_codification('8528ba35-e3ef-4bae-a68d-56fae3411400', formalized).
narrative_ontology:cs_authority_grounding('8528ba35-e3ef-4bae-a68d-56fae3411400', expertise).
narrative_ontology:cs_interpretation_layer_present('8528ba35-e3ef-4bae-a68d-56fae3411400').
narrative_ontology:cs_reading_relation('8528ba35-e3ef-4bae-a68d-56fae3411400', woman_category__gender_identity_reading, forecloses).
narrative_ontology:cs_reading_relation('8528ba35-e3ef-4bae-a68d-56fae3411400', woman_category__intersex_accommodation_reading, influences).
narrative_ontology:cs_axiom('8528ba35-e3ef-4bae-a68d-56fae3411400', foundational, sex_is_the_definiens_of_womanhood).
narrative_ontology:cs_axiom_status(sex_is_the_definiens_of_womanhood, holdable).
narrative_ontology:cs_axiom_grounding('8528ba35-e3ef-4bae-a68d-56fae3411400', sex_is_the_definiens_of_womanhood, empirically_contingent).
narrative_ontology:cs_axiom('8528ba35-e3ef-4bae-a68d-56fae3411400', secondary, sex_segregation_requires_sex_based_membership).
narrative_ontology:cs_axiom_status(sex_segregation_requires_sex_based_membership, holdable).
narrative_ontology:cs_axiom_grounding('8528ba35-e3ef-4bae-a68d-56fae3411400', sex_segregation_requires_sex_based_membership, instrumental).
narrative_ontology:cs_axiom('8528ba35-e3ef-4bae-a68d-56fae3411400', secondary, chromosomal_testing_establishes_eligibility).
narrative_ontology:cs_axiom_status(chromosomal_testing_establishes_eligibility, overridden).
narrative_ontology:cs_axiom_grounding('8528ba35-e3ef-4bae-a68d-56fae3411400', chromosomal_testing_establishes_eligibility, empirically_contingent).
narrative_ontology:cs_reference_frame('8528ba35-e3ef-4bae-a68d-56fae3411400', sex_as_legal_category_basis).
narrative_ontology:cs_drift_state('8528ba35-e3ef-4bae-a68d-56fae3411400', contemporary_self_identification_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('8528ba35-e3ef-4bae-a68d-56fae3411400', '').
narrative_ontology:cs_kernel_id(woman_category__sex_biology_reading, woman_category).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(woman_category__sex_biology_reading, women_in_single_sex_services).
narrative_ontology:constraint_beneficiary(woman_category__sex_biology_reading, female_athletes).
narrative_ontology:constraint_beneficiary(woman_category__sex_biology_reading, female_patients).
narrative_ontology:constraint_victim(woman_category__sex_biology_reading, transgender_women).
narrative_ontology:constraint_victim(woman_category__sex_biology_reading, intersex_people).
narrative_ontology:constraint_victim(woman_category__sex_biology_reading, athletes_with_dsd).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(woman_category__sex_biology_reading, female_athletes).
narrative_ontology:constraint_vindicates(woman_category__sex_biology_reading, sex_as_medically_relevant_variable).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Operate the boundary: birth registries that record sex, sports federations that write eligibility rules, prison and hospital systems that assign wards, statistical agencies that decide what gets counted. They do not bear the costs of the classification and do not receive its protective benefits directly; what flows to them is authority and administrative simplicity. Exit is real, they can rewrite the rules, but slow, because any change is litigated.
narrative_ontology:constraint_stakeholder(woman_category__sex_biology_reading, sex_category_administrators, agenda_setter,
    institutional, generational, mobile, national).

% Use women-only shelters, wards, changing rooms and prisons. For survivors of male violence the sex-based admission rule is often the condition of feeling safe at all, and the same arrangement that protects them also polices their own appearance and behaviour. They are net beneficiaries in these settings with no cheap exit: the alternative to a sex-segregated service is frequently no service.
narrative_ontology:constraint_stakeholder(woman_category__sex_biology_reading, women_in_single_sex_services, beneficiary,
    moderate, biographical, constrained, national).

% Compete in a female category that gives them a protected field and, in some sports, the economic base that comes with it. They also bear eligibility scrutiny whenever their appearance or physiology is atypical, so the same rule that protects the category can be turned on them. Exit is constrained: leaving the category means leaving the sport.
narrative_ontology:constraint_stakeholder(woman_category__sex_biology_reading, female_athletes, beneficiary,
    moderate, biographical, constrained, global).
narrative_ontology:stakeholder_secondary_role(woman_category__sex_biology_reading, female_athletes, payer).

% Receive care, dosing and research attention calibrated to female physiology: maternal care, cervical and breast screening, sex-specific presentation of cardiovascular disease. They benefit from the sex marker being recorded even when they never enter a sex-segregated social space. There is effectively no exit from the medical variable because it is not optional.
narrative_ontology:constraint_stakeholder(woman_category__sex_biology_reading, female_patients, beneficiary,
    moderate, biographical, constrained, national).

% Are excluded from the female category unless granted an exception. They lose access to women's shelters, wards and prisons, are barred from women's sport, and must document surgery, hormone history or legal recognition to be treated as women at all. Passing is the only informal exit and it is insecure. Their identity is exactly what the rule declines to admit, so the constraint defines them from the outside.
narrative_ontology:constraint_stakeholder(woman_category__sex_biology_reading, transgender_women, payer,
    powerless, biographical, constrained, national).

% Are the boundary cases the rule resolves administratively: assigned at birth, often surgically and hormonally normalised before they can consent, then counted as one sex or the other in registries. Some fit the female category comfortably and some do not. There is almost no exit from the assignment, and they are rarely present in the forums where the definition is debated.
narrative_ontology:constraint_stakeholder(woman_category__sex_biology_reading, intersex_people, payer,
    powerless, biographical, trapped, national).
narrative_ontology:stakeholder_secondary_role(woman_category__sex_biology_reading, intersex_people, excluded).

% Are women with differences in sex development who face eligibility scrutiny, testosterone limits or exclusion even though they have lived and trained as women. The enforcement machinery concentrates on them and has fallen disproportionately on athletes from the Global South. They bear the cost of a boundary they did not set.
narrative_ontology:constraint_stakeholder(woman_category__sex_biology_reading, athletes_with_dsd, payer,
    powerless, biographical, trapped, global).

% Have no category under the rule and are usually counted as one sex or the other in every registry, ward and dataset. They would argue for open registration, but they are not in the conversation where the category is defined.
narrative_ontology:constraint_stakeholder(woman_category__sex_biology_reading, nonbinary_people, excluded,
    powerless, biographical, trapped, national).

% Adjudicate complaints about the boundary, take testimony from the other seats, and can order changes to registries, prison placements or sports eligibility. They neither collect from the arrangement nor bear its costs directly; their rulings can move the boundary.
narrative_ontology:constraint_stakeholder(woman_category__sex_biology_reading, courts_and_human_rights_bodies, observer,
    institutional, generational, analytical, continental).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(woman_category__sex_biology_reading, diffuse).
narrative_ontology:fixing_cost_class(woman_category__sex_biology_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Coordinates access to intimate spaces, competitive sport and medical care on the basis of a biological category that is observable, near-universal and relevant to physical safety, performance and physiology: privacy and safety in changing rooms, wards, shelters and prisons; a competitive field in sport; and sex-specific diagnosis, dosing and research.
% TRANSFER_FUNCTION: Allocates protection, access and recognition by sex: those certified into the female category receive sex-segregated services, competitive eligibility and sex-specific medical attention; those who cannot be certified are routed to the male category, to no category, or to administrative exception, and bear the documentation, testing and medical assignment the boundary requires.
% ABSENT_VOICES: Nonbinary people have no category at all and no seat where it is defined. Intersex people are typically absent from the definitional debate even though their bodies are the boundary cases it resolves administratively, and intersex infants cannot speak at the moment the boundary is applied to them. Trans women are nominally present in the debate but not as women under the reading's own rule.
% DISAPPEARANCE_RATIONALE: If the sex-based criterion vanished overnight, medicine would lose the variable that structures diagnosis and dosing (only females gestate; cardiovascular, autoimmune and pharmacological sex differences are documented), shelters, wards, prisons and changing rooms would have to re-derive admission rules from scratch, and women's sport would have to invent an eligibility basis. The rearrangement would be enormous in medicine and intimate services and merely administrative in other domains.
% FOUNDING_PROBLEM: Sex-segregated institutions were built to address problems arising from human sexual dimorphism and from women's historical exclusion: physical vulnerability in intimate settings, unequal competitive conditions in sport, sex-specific physiology in medicine, and the need for women-only refuge from male violence.
% FOUNDING_PROBLEM_CORROBORATION: Medical bodies attest the sex-specific physiology (maternal mortality, differential presentation and drug response); violence-against-women epidemiology attests the demand for women-only refuge; sports-medicine bodies attest performance differences. Trans and intersex advocacy organisations, and several human-rights bodies, contest that the narrow sex criterion is the necessary solution and attest that its costs fall on minorities. Clinical consensus guidelines on intersex care, produced outside the beneficiary set, attest that early assignment surgery is not medically justified in most cases.
narrative_ontology:disappearance_verdict(woman_category__sex_biology_reading, world_rearranges).
narrative_ontology:founding_problem_status(woman_category__sex_biology_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(woman_category__sex_biology_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(woman_category__sex_biology_reading, 'none', 1).
narrative_ontology:epsilon_provenance(woman_category__sex_biology_reading, 0.42, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(woman_category__sex_biology_reading_tests).
:- end_tests(woman_category__sex_biology_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is set at 0.42: the coordination benefit is large and broadly distributed, but the extraction is concentrated and non-trivial (exclusion from services and sport, irreversible infant surgery, invasive eligibility testing). It is not a snare because the coordination story is not a cover: the services work and the medical variable is genuinely load-bearing. Suppression is 0.45: enforcement is mostly administrative (document rules, eligibility regulations, registries) with episodic coercive practice (genital examination, surgical assignment). Theater is 0.30: the core functions are real, but two components are performative, namely chromosome testing in sport (abandoned as scientifically incoherent) and the medical rationale for early intersex surgery (repudiated by the consensus bodies that once endorsed it). Accessibility collapse is 0.55: alternatives collapse almost completely in medicine (only females gestate) and only partly in social policy (self-identification regimes exist and function in several jurisdictions). Resistance is 0.60: active opposition from trans and intersex advocacy, some feminist and human-rights bodies, and sustained litigation. The measurement series run on a single shared six-point grid: extraction declines slowly over the interval as sex testing and surgical normalisation are curtailed, while theater declines faster as enforcement becomes more openly rule-based and less examination-based.
 *
 * PERSPECTIVAL GAP:
 *   The seats diverge sharply. From the administrators' seat the rule is a technical standard producing clean statistics and safe facilities. From the seat of women in shelters it is a safety condition. From the seat of a trans woman it is an exclusion that follows her everywhere and requires documentation to soften. From the seat of an athlete with DSD it is an invasive examination dressed as fairness. From the seat of an intersex person it is a surgical decision made before consent. The engine computes these per-seat classifications from power and exit; the story does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries (women in single-sex services, female athletes, female patients) receive protection, access and knowledge and sit near the beneficiary end, though female athletes are partly a target seat because eligibility scrutiny can turn on them. Targets (trans women, intersex people, athletes with DSD) bear exclusion, assignment and testing and sit near the target end; they are trapped or constrained rather than mobile, which amplifies effective extraction. Administrators and courts sit near symmetric: they gain authority but bear litigation and legitimacy costs.
 *
 * MANDATROPHY ANALYSIS:
 *   No mandatrophy is declared. The founding problem (intimate-space safety, competitive fairness, sex-specific medicine) remains live, which is why the arrangement is not a piton: the function has not atrophied. The components with a genuine theater problem are sports eligibility enforcement, where the test has repeatedly failed its own stated purpose and been abandoned and reinvented, and early intersex surgical normalisation, whose medical rationale has been substantially repudiated. If those components were removed the remaining arrangement would be closer to rope.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This constraint is one reading of the woman_category kernel; where exactly does the disagreement with the sibling readings lie, and what would change if a different reading were adopted?',
    'Compare the three readings'' structural fields: membership criterion (biology / identity / spectrum), victim set, and the domains in which the sex marker is load-bearing. The disagreement is located at the boundary rule for category admission, not at whether intimate spaces should be segregated at all.',
    'If the disagreement is purely definitional, the coordination function survives under any reading and only the allocation of protection changes; if the boundary rule is constitutive of the coordination function, the sibling readings would dissolve the function rather than reallocate it.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Committer structure: sex_biology_reading of the woman_category kernel, siblings gender_identity_reading and intersex_accommodation_reading.').

omega_variable(
    natural_kind_vs_administrative_construct,
    'Is the sex-based category a natural kind that is merely recorded, or an administrative construct layered on a natural fact?',
    'Cross-domain comparison: in medicine and reproduction the category tracks an irreducible biological variable; in sport, law and data collection the specific cutoffs are administrative and have changed repeatedly (chromosome testing, testosterone thresholds, legal markers).',
    'If constructed, the extraction measured here belongs to the administrative layer and could be reduced without touching the biological core; if a natural kind, the extraction is the unavoidable cost of a real boundary.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(natural_kind_vs_administrative_construct, conceptual, 'Whether the measured extraction belongs to the biological fact or to the administrative boundary.').

omega_variable(
    intersex_boundary_handling,
    'How does this reading treat bodies that do not fit the typical case, and who bears that decision?',
    'Track the administrative disposition of intersex births (assignment, surgery rates, registry entries) and the eligibility cases in sport.',
    'If atypical cases are resolved by irreversible assignment, the cost-bearing set includes intersex infants who cannot consent, raising measured extraction; if resolved by open registration, the extraction falls.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(intersex_boundary_handling, empirical, 'Whether the boundary rule''s treatment of atypical cases is consensual or imposed.').

omega_variable(
    sports_performance_advantage,
    'How large is the performance advantage conferred by male development, and does the current eligibility rule track it?',
    'Analysis of performance distributions across events, together with data on which athletes are actually subjected to eligibility scrutiny.',
    'If the advantage is large and concentrated in a few events, a narrow criterion serves the coordination function; if scrutiny concentrates on athletes who do not have the advantage, the enforcement is theatrical rather than functional.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(sports_performance_advantage, empirical, 'Whether the sport eligibility rule measures what it claims to measure.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(woman_category__sex_biology_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(woma_tr_t0, woman_category__sex_biology_reading, theater_ratio, 0, 0.42).
narrative_ontology:measurement(woma_tr_t6, woman_category__sex_biology_reading, theater_ratio, 6, 0.38).
narrative_ontology:measurement(woma_tr_t12, woman_category__sex_biology_reading, theater_ratio, 12, 0.34).
narrative_ontology:measurement(woma_tr_t18, woman_category__sex_biology_reading, theater_ratio, 18, 0.32).
narrative_ontology:measurement(woma_tr_t24, woman_category__sex_biology_reading, theater_ratio, 24, 0.31).
narrative_ontology:measurement(woma_tr_t30, woman_category__sex_biology_reading, theater_ratio, 30, 0.3).

% Extraction over time
narrative_ontology:measurement(woma_be_t0, woman_category__sex_biology_reading, base_extractiveness, 0, 0.55).
narrative_ontology:measurement(woma_be_t6, woman_category__sex_biology_reading, base_extractiveness, 6, 0.5).
narrative_ontology:measurement(woma_be_t12, woman_category__sex_biology_reading, base_extractiveness, 12, 0.46).
narrative_ontology:measurement(woma_be_t18, woman_category__sex_biology_reading, base_extractiveness, 18, 0.44).
narrative_ontology:measurement(woma_be_t24, woman_category__sex_biology_reading, base_extractiveness, 24, 0.43).
narrative_ontology:measurement(woma_be_t30, woman_category__sex_biology_reading, base_extractiveness, 30, 0.42).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(woman_category__sex_biology_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(woman_category__sex_biology_reading, identity_coordination).
narrative_ontology:affects_constraint(woman_category__sex_biology_reading, woman_category__gender_identity_reading).
narrative_ontology:affects_constraint(woman_category__sex_biology_reading, woman_category__intersex_accommodation_reading).

% DUAL FORMULATION NOTE:
% Constraint family from the woman_category kernel. This sex_biology_reading shares its referent (the standing sex-based classification arrangement) with gender_identity_reading and intersex_accommodation_reading but differs in Îµ and in victim set. Per the Îµ-invariance principle the readings are separate constraints, not one constraint with a measurement parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

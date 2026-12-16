% ============================================================================
% CONSTRAINT STORY: sex_gender_category__biology_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_sex_gender_category__biology_reading, []).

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
 *   constraint_id: sex_gender_category__biology_reading
 *   human_readable: Birth-Sex Category Membership Rule (Biology Reading of the sex/gender kernel)
 *   domain: social/legal/identity
 *
 * SUMMARY:
 *   This story is one reading of the sex_gender_category kernel: the biology
 *   reading, which holds that membership in the categories 'woman' and 'man'
 *   is fixed by immutable reproductive biology (chromosomes, gonads, anatomy
 *   at birth) rather than by self-identification or social role. The
 *   constraint it instantiates is the birth-sex membership rule as
 *   administered by registries, service providers, sports bodies and medical
 *   institutions. It is generated on its own terms as a single
 *   epsilon-invariant constraint: the identity and hybrid readings are
 *   separate constraints, linked through the network section, and the points
 *   where they diverge are recorded in omegas and in kernel_context. Claim
 *   and metrics are authored independently. claimed_type states the structure
 *   the authoring seat believes is true of the arrangement (a genuine
 *   coordination function entangled with asymmetric extraction); the metric
 *   values describe what is observable about its operation. Neither is tuned
 *   to the other, and neither is tuned to the political merits of the
 *   reading.
 *
 * KEY AGENTS:
 *   - KEY AGENTS (by structural relationship):
 *   - - statutory_sex_registries: Primary agenda-setter (institutional/constrained) â holds the legal definition every other seat relies on
 *   - - sex_segregated_service_operators: Agenda-setter and operational beneficiary (institutional/constrained) â applies the rule to shelters, prisons, wards and sport
 *   - - biology_aligned_womens_advocacy: Organised beneficiary (organized/mobile) â political capital from the boundary
 *   - - cis_women: Beneficiary with a payer margin (moderate/constrained) â protected class and also policed by boundary enforcement
 *   - - trans_women: Primary target (moderate/constrained) â excluded from the category, bears the documentation burden
 *   - - trans_men: Target (moderate/constrained) â assigned to women's categories and services, peripheral to the debate
 *   - - intersex_people: Target and absent voice (powerless/trapped) â binary assignment, often surgical, before consent
 *   - - human_rights_tribunals: Analytical observer (institutional/analytical) â adjudicates the rule's compatibility with rights guarantees
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(sex_gender_category__biology_reading, 0.62).
domain_priors:suppression_score(sex_gender_category__biology_reading, 0.65).
domain_priors:theater_ratio(sex_gender_category__biology_reading, 0.38).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(sex_gender_category__biology_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(sex_gender_category__biology_reading, suppression_requirement, 0.65).
narrative_ontology:constraint_metric(sex_gender_category__biology_reading, theater_ratio, 0.38).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(sex_gender_category__biology_reading, accessibility_collapse, 0.42).
narrative_ontology:constraint_metric(sex_gender_category__biology_reading, resistance, 0.72).

% --- Constraint claim ---
narrative_ontology:constraint_claim(sex_gender_category__biology_reading, tangled_rope).
narrative_ontology:human_readable(sex_gender_category__biology_reading, "Birth-Sex Category Membership Rule (Biology Reading of the sex/gender kernel)").
narrative_ontology:topic_domain(sex_gender_category__biology_reading, "social/legal/identity").

domain_priors:requires_active_enforcement(sex_gender_category__biology_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(sex_gender_category__biology_reading, '65942e3e-f209-47ca-91dd-98a9bcf7fcc4').
narrative_ontology:cs_kernel_codification('65942e3e-f209-47ca-91dd-98a9bcf7fcc4', formalized).
narrative_ontology:cs_authority_grounding('65942e3e-f209-47ca-91dd-98a9bcf7fcc4', expertise).
narrative_ontology:cs_interpretation_layer_present('65942e3e-f209-47ca-91dd-98a9bcf7fcc4').
narrative_ontology:cs_reading_relation('65942e3e-f209-47ca-91dd-98a9bcf7fcc4', sex_gender_category__identity_reading, forecloses).
narrative_ontology:cs_reading_relation('65942e3e-f209-47ca-91dd-98a9bcf7fcc4', sex_gender_category__hybrid_reading, influences).
narrative_ontology:cs_axiom('65942e3e-f209-47ca-91dd-98a9bcf7fcc4', foundational, immutable_reproductive_biology_defines_membership).
narrative_ontology:cs_axiom_status(immutable_reproductive_biology_defines_membership, holdable).
narrative_ontology:cs_axiom_grounding('65942e3e-f209-47ca-91dd-98a9bcf7fcc4', immutable_reproductive_biology_defines_membership, empirically_contingent).
narrative_ontology:cs_axiom('65942e3e-f209-47ca-91dd-98a9bcf7fcc4', secondary, sex_segregated_protection_requires_sex_based_category).
narrative_ontology:cs_axiom_status(sex_segregated_protection_requires_sex_based_category, holdable).
narrative_ontology:cs_axiom_grounding('65942e3e-f209-47ca-91dd-98a9bcf7fcc4', sex_segregated_protection_requires_sex_based_category, instrumental).
narrative_ontology:cs_reference_frame('65942e3e-f209-47ca-91dd-98a9bcf7fcc4', binary_reproductive_sex_order).
narrative_ontology:cs_drift_state('65942e3e-f209-47ca-91dd-98a9bcf7fcc4', contemporary_self_identification_reform, gap(authority_erosion, substantial, true)).
narrative_ontology:cs_created_at('65942e3e-f209-47ca-91dd-98a9bcf7fcc4', '').
narrative_ontology:cs_kernel_id(sex_gender_category__biology_reading, sex_gender_category).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(sex_gender_category__biology_reading, statutory_sex_registries).
narrative_ontology:constraint_beneficiary(sex_gender_category__biology_reading, sex_segregated_service_operators).
narrative_ontology:constraint_beneficiary(sex_gender_category__biology_reading, biology_aligned_womens_advocacy).
narrative_ontology:constraint_beneficiary(sex_gender_category__biology_reading, cis_women).
narrative_ontology:constraint_victim(sex_gender_category__biology_reading, trans_women).
narrative_ontology:constraint_victim(sex_gender_category__biology_reading, trans_men).
narrative_ontology:constraint_victim(sex_gender_category__biology_reading, intersex_people).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(sex_gender_category__biology_reading, cis_women).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Civil registries record a sex at birth and administer the procedure, where one exists, by which the record can be amended. They hold the legal definition every downstream institution relies on, and their workload is lowest when the category is a single unambiguous field. They are bound by statute: they cannot adopt a different membership rule than the legislature gives them, and they must defend the record against legal challenge.
narrative_ontology:constraint_stakeholder(sex_gender_category__biology_reading, statutory_sex_registries, agenda_setter,
    institutional, generational, constrained, national).

% Prisons, shelters, hospital wards, changing facilities and sports governing bodies must decide who is eligible for a single-sex service. A birth-sex rule gives them a bright line they can apply without individualised risk assessment, and it routes the hard cases to them anyway: they are litigated from both directions when they apply it. Sports bodies additionally run eligibility testing, which has repeatedly fallen on athletes whose appearance or biology is atypical.
narrative_ontology:constraint_stakeholder(sex_gender_category__biology_reading, sex_segregated_service_operators, agenda_setter,
    institutional, generational, constrained, national).

% Coalitions arguing that 'woman' is a sex-based class and that sex-based protections must remain sex-based. They gain members, donations and policy access from the boundary dispute, and they are the main organised voice attesting this reading's account of the founding problem. Exit is easy for them: they are voluntary organisations that could dissolve or change position without material loss.
narrative_ontology:constraint_stakeholder(sex_gender_category__biology_reading, biology_aligned_womens_advocacy, beneficiary,
    organized, generational, mobile, national).

% Women whose recorded sex and lived identity coincide. They collect the protection of single-sex services and the legal standing of being the class the rule protects; they are not a monolith and are split on the question. They also carry a share of boundary enforcement: sex-verification regimes in sport have fallen hardest on women with atypical appearance or biology, and gender-conformity policing reaches any woman judged insufficiently feminine. They cannot exit being classified female.
narrative_ontology:constraint_stakeholder(sex_gender_category__biology_reading, cis_women, beneficiary,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(sex_gender_category__biology_reading, cis_women, payer).

% Women whose recorded sex at birth was male. Under this rule they are excluded from the 'woman' category in law, sport and services regardless of how long they have lived as women, and in jurisdictions that permit any amendment they must produce documentation (diagnoses, court orders, surgical history). Passing is a partial and precarious exit that depends on other people's perception; there is no exit from the classification itself. They have advocacy organisations and some legal recognition, but far less institutional standing than the registries that classify them.
narrative_ontology:constraint_stakeholder(sex_gender_category__biology_reading, trans_women, payer,
    moderate, biographical, constrained, national).

% Men recorded female at birth. A birth-sex rule often places them in women's facilities and women's statistical categories, and they are largely peripheral to a public debate framed around women's spaces. Their documentation burdens mirror trans women's, and their interests are frequently unrepresented by either side's advocacy. Exit is again partial and perception-dependent.
narrative_ontology:constraint_stakeholder(sex_gender_category__biology_reading, trans_men, payer,
    moderate, biographical, constrained, national).

% People born with reproductive or sexual anatomy that does not fit the binary. The rule requires an assignment that may be made surgically in infancy, before consent, and later legal records may not match the body that results. They are rarely seated in the legislative or clinical processes that decide the rule, and the binary's requirement that they be one thing or the other is itself a source of their cost. There is no exit from an assignment made at birth.
narrative_ontology:constraint_stakeholder(sex_gender_category__biology_reading, intersex_people, payer,
    powerless, biographical, trapped, national).
narrative_ontology:stakeholder_secondary_role(sex_gender_category__biology_reading, intersex_people, excluded).

% Courts and treaty bodies reviewing whether the classification and its amendment procedures are compatible with privacy, equality and bodily-integrity guarantees. They neither collect from nor pay into the arrangement; they adjudicate it, and they can compel a jurisdiction to change its procedure, as several have.
narrative_ontology:constraint_stakeholder(sex_gender_category__biology_reading, human_rights_tribunals, observer,
    institutional, generational, analytical, regional).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(sex_gender_category__biology_reading, sex_segregated_service_operators).
narrative_ontology:fixing_cost_class(sex_gender_category__biology_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides one administrable rule for the many institutions that must sort people by sex: single-sex shelters, prisons, wards and changing rooms; sports competition categories; medical and reproductive services; demographic statistics; and sex-discrimination law. Without some membership rule each of those functions would have to resolve eligibility case by case.
% TRANSFER_FUNCTION: Moves legal status and access to sex-segregated services between two pools of people: those whose recorded sex matches their lived identity receive the category's protections, while those whose records do not must establish eligibility through documentation or be excluded. It also transfers discretion to registries and service operators, and the burden of proof onto the people who do not fit.
% ABSENT_VOICES: Intersex people are the clearest absence: their bodies are the edge case the binary must resolve, yet they are rarely seated in the legislative, clinical or sports processes that define the rule. Trans men are peripheral to a debate centred on women's spaces. Where trans advocacy is excluded from drafting, trans women are absent too; where it is present, they contest the rule from outside the beneficiary set.
% DISAPPEARANCE_RATIONALE: If the birth-sex membership rule vanished overnight, prisons, shelters, hospital wards, sports categories, registries and medical record systems would all have to adopt a substitute criterion (self-identification, a hybrid gatekeeping model, or case-by-case assessment) within weeks. Some functions would barely change; others, notably competitive sport and single-sex accommodation, would reorganise around contested new rules. The binary's administrative convenience would be replaced by plural and inconsistent local rules.
% FOUNDING_PROBLEM: Societies needed a stable, checkable way to assign people to the reproductive and social roles around which inheritance, marriage, medical care, single-sex accommodation and protection from male violence were organised; the birth-sex record was the cheap and, for most people, accurate way to do it.
% FOUNDING_PROBLEM_CORROBORATION: This reading's own advocacy coalitions and some feminist legal scholars attest that the founding problem is live, citing single-sex service provision and the materiality of sex-based harms. Outside the beneficiary set, human rights tribunals, medical and intersex advocacy bodies, and gender-identity coalitions attest that the administrative function is largely obsolete and that the arrangement now produces harms of the kind it claims to prevent. No seat corroborates the reading's account of the problem uncontested; registries attest only that the record exists, not why.
narrative_ontology:disappearance_verdict(sex_gender_category__biology_reading, world_rearranges).
narrative_ontology:founding_problem_status(sex_gender_category__biology_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(sex_gender_category__biology_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(sex_gender_category__biology_reading, 'none', 1).
narrative_ontology:epsilon_provenance(sex_gender_category__biology_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(sex_gender_category__biology_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(sex_gender_category__biology_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(sex_gender_category__biology_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is substantial (0.62) because the rule costs almost nothing for people whose records and bodies match the binary and a great deal for those who do not; the burden is concentrated, the benefit diffuse. Suppression (0.65) is higher than extractiveness because persistence depends on documentation, statutory definitions, eligibility testing and institutional gatekeeping rather than on the governed preferring the arrangement. Theater (0.38) is moderate: real functions (shelters, medical records, statistics) coexist with verification activity whose demonstrated benefit is thin, and the same edge cases are re-litigated repeatedly. Accessibility collapse (0.42) is middling because alternatives are live in several jurisdictions (self-identification, third markers, case-by-case rules) even though within a given jurisdiction the classification is hard to escape. Resistance (0.72) is high from both directions. All temporal series are authored on one shared grid (0, 5, 10, 15, 20, 25, 30) so that no metric is sampled on a different time base than another; the trajectory models a high-burden earlier period (pathologisation, surgical requirements, no legal recognition), a reform-era decline, and a post-2020 re-hardening of statutory definitions and sports eligibility rules. Values are judgements about the arrangement's operation, not counts.
 *
 * PERSPECTIVAL GAP:
 *   From the registry and service-operator seats the rule is a low-cost administrative standard that lets them act without individualised assessment. From the advocacy seat it is a protective boundary around a class that suffers real sex-based harm. From the trans and intersex seats it is an identity-enforcing apparatus that requires them to prove what they are, and that in the intersex case may have already altered their bodies before consent. The same structure computes differently across these seats; the engine derives the per-seat divergence from power and exit, and the authored claim does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries sit toward the beneficiary end: registries and service operators collect the administrability of a bright line, advocacy organisations collect political capital, and cis women collect the protection of single-sex services. Targets sit toward the target end: trans women, trans men and intersex people bear documentation burdens, exclusion and, for intersex people, irreversible assignment. Cis women are near symmetric with a beneficiary tilt, because they collect protection while also carrying verification and conformity policing. No directionality overrides are declared: the overrides are keyed by power atom, and this story would need to differentiate two moderate-power seats with opposite structural positions (cis women and trans women), which a power-atom-level override cannot do without hitting both. The beneficiary and victim declarations carry that distinction instead.
 *
 * MANDATROPHY ANALYSIS:
 *   The binary's administrative mandate has narrowed while its enforcement apparatus has grown: most record-keeping functions could accommodate a third marker or no marker, yet statutory definitions and eligibility testing have hardened. That is the signature of a constraint whose original function is partly obsolete but which persists because it serves institutional convenience and an organised constituency. The classification as tangled_rope rather than snare is deliberate: sex-segregated services do have a real coordination problem to solve, so pure extraction mislabels the arrangement; but the asymmetric burden on people who do not fit is real, so pure coordination mislabels it too. The rising theater series is the drift indicator, and the question of whether the coordination and enforcement components are separable is left open in the omegas rather than settled by the claim.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_commitment,
    'This constraint is the biology reading of the sex_gender_category kernel. Which structural elements would change under the sibling readings?',
    'Compare against sex_gender_category__identity_reading (membership by self-identification) and sex_gender_category__hybrid_reading (biology plus social transition under medical gatekeeping). The membership criterion is the element that differs; the surrounding registries, service operators, sports bodies and tribunals are shared.',
    'Under the identity reading the excluded seats become category holders and the enforcement burden moves to gatekeeping and boundary disputes of a different kind; under the hybrid reading a medical apparatus becomes the central agenda-setter. Per-seat classification of the shared institutions would shift accordingly.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_commitment, conceptual, 'One reading of the sex_gender_category kernel; sibling readings relocate the membership criterion.').

omega_variable(
    binary_natural_kind_or_administrative_simplification,
    'Is the male/female binary a natural kind with irreducible boundaries, or an administrative simplification of a continuous biological distribution that the rule then enforces?',
    'Assess how the rule handles the documented non-binary fraction of births and whether enforcement costs concentrate there; compare jurisdictions that record a third marker or no sex marker at all.',
    'If the binary is a natural kind, most of the measured extraction is the price of a real coordination need; if it is an administrative simplification, the extraction is a choice made for institutional convenience and is avoidable by record-keeping changes.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(binary_natural_kind_or_administrative_simplification, conceptual, 'Whether the binary tracks a natural boundary or an administrative one.').

omega_variable(
    verification_regime_cost_benefit,
    'What do eligibility-verification regimes (documentation requirements, chromosome and hormone testing) actually purchase in fairness or safety, relative to the costs they impose on the people tested?',
    'Compare outcomes in sports and service contexts that use a birth-sex rule with those that use case-by-case or self-identification rules: measured safety incidents, competitive results, and the distribution of testing burdens across the affected population.',
    'If the verified benefit is small, the enforcement component of extractiveness rises and the arrangement reads closer to pure extraction; if the benefit is large, more of the extraction is coordination cost.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(verification_regime_cost_benefit, empirical, 'Whether verification machinery earns its cost.').

omega_variable(
    sex_based_harm_victim_scope,
    'Are the harms the category exists to address distributed by sex or by gender identity?',
    'Disaggregate administrative, carceral, medical and violence data by recorded sex and by lived identity; this reading predicts the former captures the harm, the sibling readings predict the latter.',
    'Whichever set of victims the data supports determines whether the victim set declared here (trans and intersex people) is the true cost-bearing set or a side-effect of an otherwise protective rule.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(sex_based_harm_victim_scope, empirical, 'Which population the protected class should track.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(sex_gender_category__biology_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(sex__tr_t0, sex_gender_category__biology_reading, theater_ratio, 0, 0.22).
narrative_ontology:measurement(sex__tr_t5, sex_gender_category__biology_reading, theater_ratio, 5, 0.24).
narrative_ontology:measurement(sex__tr_t10, sex_gender_category__biology_reading, theater_ratio, 10, 0.26).
narrative_ontology:measurement(sex__tr_t15, sex_gender_category__biology_reading, theater_ratio, 15, 0.28).
narrative_ontology:measurement(sex__tr_t20, sex_gender_category__biology_reading, theater_ratio, 20, 0.32).
narrative_ontology:measurement(sex__tr_t25, sex_gender_category__biology_reading, theater_ratio, 25, 0.35).
narrative_ontology:measurement(sex__tr_t30, sex_gender_category__biology_reading, theater_ratio, 30, 0.38).

% Extraction over time
narrative_ontology:measurement(sex__be_t0, sex_gender_category__biology_reading, base_extractiveness, 0, 0.7).
narrative_ontology:measurement(sex__be_t5, sex_gender_category__biology_reading, base_extractiveness, 5, 0.67).
narrative_ontology:measurement(sex__be_t10, sex_gender_category__biology_reading, base_extractiveness, 10, 0.62).
narrative_ontology:measurement(sex__be_t15, sex_gender_category__biology_reading, base_extractiveness, 15, 0.57).
narrative_ontology:measurement(sex__be_t20, sex_gender_category__biology_reading, base_extractiveness, 20, 0.55).
narrative_ontology:measurement(sex__be_t25, sex_gender_category__biology_reading, base_extractiveness, 25, 0.58).
narrative_ontology:measurement(sex__be_t30, sex_gender_category__biology_reading, base_extractiveness, 30, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(sex__su_t0, sex_gender_category__biology_reading, suppression_requirement, 0, 0.78).
narrative_ontology:measurement(sex__su_t5, sex_gender_category__biology_reading, suppression_requirement, 5, 0.74).
narrative_ontology:measurement(sex__su_t10, sex_gender_category__biology_reading, suppression_requirement, 10, 0.66).
narrative_ontology:measurement(sex__su_t15, sex_gender_category__biology_reading, suppression_requirement, 15, 0.58).
narrative_ontology:measurement(sex__su_t20, sex_gender_category__biology_reading, suppression_requirement, 20, 0.56).
narrative_ontology:measurement(sex__su_t25, sex_gender_category__biology_reading, suppression_requirement, 25, 0.6).
narrative_ontology:measurement(sex__su_t30, sex_gender_category__biology_reading, suppression_requirement, 30, 0.65).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(sex_gender_category__biology_reading, identity_coordination).
narrative_ontology:affects_constraint(sex_gender_category__biology_reading, sex_gender_category__identity_reading).
narrative_ontology:affects_constraint(sex_gender_category__biology_reading, sex_gender_category__hybrid_reading).

% DUAL FORMULATION NOTE:
% Constraint family: sex_gender_category. The kernel is one commitment (a sex/gender membership boundary) read three ways. biology_reading fixes membership by immutable reproductive biology; hybrid_reading combines biology with social transition under medical gatekeeping; identity_reading fixes membership by self-identification. Each story carries its own epsilon, its own beneficiary and victim structure and its own classification; they are linked rather than merged because the same label covers structurally distinct claims with different extraction profiles.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

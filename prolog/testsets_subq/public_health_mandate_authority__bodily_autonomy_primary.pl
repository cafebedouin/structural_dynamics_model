% ============================================================================
% CONSTRAINT STORY: public_health_mandate_authority__bodily_autonomy_primary
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_public_health_mandate_authority__bodily_autonomy_primary, []).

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
 *   constraint_id: public_health_mandate_authority__bodily_autonomy_primary
 *   human_readable: Public Health Mandate Authority â Bodily Autonomy Primary Reading
 *   domain: public_health_law/constitutional_rights/bioethics
 *
 * SUMMARY:
 *   The constraint is the statutory and administrative authority to require
 *   medical interventions as a condition of schooling, employment, licensure,
 *   and accommodation, together with the emergency orders that extend it.
 *   Enforcement runs through exclusion rather than physical force: the person
 *   is not held down, they are removed from institutions. This file authors
 *   the arrangement as the bodily_autonomy_primary reading experiences it:
 *   the coercion itself is the harm, non-consensual medical intervention is
 *   categorically impermissible, and no aggregate benefit supplies the
 *   missing consent. The claimed type and the metrics are authored
 *   independently. The structure does contain a real coordination function
 *   (transmission reduction is a genuine externality problem) and real
 *   asymmetric extraction enforced by exclusion; the reading's own position
 *   is that the coordination story is pretextual, while the authored metrics
 *   record that a coordination component exists and is not the whole of the
 *   arrangement.
 *
 * KEY AGENTS:
 *   - public_health_authorities: agenda_setter (institutional/constrained) â issue, interpret, and enforce the requirement; the seat whose jurisdiction the arrangement expands
 *   - unvaccinated_people: primary target (powerless/trapped) â bear the coercion; excluded from schooling, employment, and accommodation
 *   - healthcare_workers: target (moderate/constrained) â compliance conditioned on employment; the career is the hostage
 *   - immunocompromised_people: beneficiary (moderate/constrained) â protected by others' immunity; the stated justification for the requirement
 *   - vaccinated_compliant_majority: beneficiary (organized/mobile) â receive protection without coercion
 *   - vaccine_manufacturers: beneficiary (powerful/mobile) â supply the compulsory product under liability protection
 *   - constitutional_courts: analytical observer (institutional/analytical) â adjudicate limits; the only formal forum for the objection
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(public_health_mandate_authority__bodily_autonomy_primary, 0.7).
domain_priors:suppression_score(public_health_mandate_authority__bodily_autonomy_primary, 0.72).
domain_priors:theater_ratio(public_health_mandate_authority__bodily_autonomy_primary, 0.35).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(public_health_mandate_authority__bodily_autonomy_primary, extractiveness, 0.7).
narrative_ontology:constraint_metric(public_health_mandate_authority__bodily_autonomy_primary, suppression_requirement, 0.72).
narrative_ontology:constraint_metric(public_health_mandate_authority__bodily_autonomy_primary, theater_ratio, 0.35).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(public_health_mandate_authority__bodily_autonomy_primary, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(public_health_mandate_authority__bodily_autonomy_primary, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(public_health_mandate_authority__bodily_autonomy_primary, tangled_rope).
narrative_ontology:human_readable(public_health_mandate_authority__bodily_autonomy_primary, "Public Health Mandate Authority â Bodily Autonomy Primary Reading").
narrative_ontology:topic_domain(public_health_mandate_authority__bodily_autonomy_primary, "public_health_law/constitutional_rights/bioethics").

domain_priors:requires_active_enforcement(public_health_mandate_authority__bodily_autonomy_primary).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(public_health_mandate_authority__bodily_autonomy_primary, '395d380e-a21b-4f11-bc9c-c4aaed4f6014').
narrative_ontology:cs_kernel_codification('395d380e-a21b-4f11-bc9c-c4aaed4f6014', formalized).
narrative_ontology:cs_authority_grounding('395d380e-a21b-4f11-bc9c-c4aaed4f6014', lineage).
narrative_ontology:cs_interpretation_layer_present('395d380e-a21b-4f11-bc9c-c4aaed4f6014').
narrative_ontology:cs_reading_relation('395d380e-a21b-4f11-bc9c-c4aaed4f6014', public_health_mandate_authority__public_health_primary, forecloses).
narrative_ontology:cs_reading_relation('395d380e-a21b-4f11-bc9c-c4aaed4f6014', public_health_mandate_authority__proportionality_reading, influences).
narrative_ontology:cs_axiom('395d380e-a21b-4f11-bc9c-c4aaed4f6014', foundational, non_consensual_medical_intervention_categorically_impermissible).
narrative_ontology:cs_axiom_status(non_consensual_medical_intervention_categorically_impermissible, holdable).
narrative_ontology:cs_axiom_grounding('395d380e-a21b-4f11-bc9c-c4aaed4f6014', non_consensual_medical_intervention_categorically_impermissible, deontological).
narrative_ontology:cs_axiom('395d380e-a21b-4f11-bc9c-c4aaed4f6014', foundational, collective_benefit_never_overrides_bodily_sovereignty).
narrative_ontology:cs_axiom_status(collective_benefit_never_overrides_bodily_sovereignty, holdable).
narrative_ontology:cs_axiom_grounding('395d380e-a21b-4f11-bc9c-c4aaed4f6014', collective_benefit_never_overrides_bodily_sovereignty, deontological).
narrative_ontology:cs_axiom('395d380e-a21b-4f11-bc9c-c4aaed4f6014', secondary, third_party_protection_claim_does_not_authorize_bodily_invasion).
narrative_ontology:cs_axiom_status(third_party_protection_claim_does_not_authorize_bodily_invasion, holdable).
narrative_ontology:cs_axiom_grounding('395d380e-a21b-4f11-bc9c-c4aaed4f6014', third_party_protection_claim_does_not_authorize_bodily_invasion, deontological).
narrative_ontology:cs_reference_frame('395d380e-a21b-4f11-bc9c-c4aaed4f6014', consent_required_bodily_integrity_baseline).
narrative_ontology:cs_drift_state('395d380e-a21b-4f11-bc9c-c4aaed4f6014', post_emergency_mandate_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('395d380e-a21b-4f11-bc9c-c4aaed4f6014', '').
narrative_ontology:cs_kernel_id(public_health_mandate_authority__bodily_autonomy_primary, public_health_mandate_authority).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(public_health_mandate_authority__bodily_autonomy_primary, public_health_authorities).
narrative_ontology:constraint_beneficiary(public_health_mandate_authority__bodily_autonomy_primary, vaccinated_compliant_majority).
narrative_ontology:constraint_beneficiary(public_health_mandate_authority__bodily_autonomy_primary, vaccine_manufacturers).
narrative_ontology:constraint_beneficiary(public_health_mandate_authority__bodily_autonomy_primary, immunocompromised_people).
narrative_ontology:constraint_victim(public_health_mandate_authority__bodily_autonomy_primary, unvaccinated_people).
narrative_ontology:constraint_victim(public_health_mandate_authority__bodily_autonomy_primary, healthcare_workers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(public_health_mandate_authority__bodily_autonomy_primary, healthcare_workers).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Issue, interpret, and enforce immunization requirements for school entry, healthcare employment, and emergency orders, and adjudicate the exemption requests that follow. Their jurisdictional reach grows with each requirement upheld and each challenge dismissed, and their budget, staffing, and professional standing are tied to the mandate regime continuing. They can change the rules but cannot exit the system they administer.
narrative_ontology:constraint_stakeholder(public_health_mandate_authority__bodily_autonomy_primary, public_health_authorities, agenda_setter,
    institutional, generational, constrained, national).

% Decline the medical intervention and thereby lose school enrollment for their children, employment in healthcare and often in other sectors, and access to a range of public accommodations; some jurisdictions add fines. They hold no authority over the requirement and no forum hears their objection on the merits. Relocating jurisdictions is the only exit, and it costs them their job, their proximity to family, or both.
narrative_ontology:constraint_stakeholder(public_health_mandate_authority__bodily_autonomy_primary, unvaccinated_people, payer,
    powerless, biographical, trapped, national).

% Work under employment mandates: accept the required interventions or lose both livelihood and professional license. They are simultaneously among those most exposed to infection and among those most directly coerced; many comply and still contest the scope. Their exit is a career exit, which for most of them is not a live option.
narrative_ontology:constraint_stakeholder(public_health_mandate_authority__bodily_autonomy_primary, healthcare_workers, payer,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(public_health_mandate_authority__bodily_autonomy_primary, healthcare_workers, beneficiary).

% Cannot mount a protective immune response and depend on others' immunity for safety. The requirement is justified in their name and they receive reduced transmission risk where uptake is high, but they exercise no control over whether that justification is used, and many of them object to being the stated reason for coercing others. Their own protection is not something they can secure by their own action.
narrative_ontology:constraint_stakeholder(public_health_mandate_authority__bodily_autonomy_primary, immunocompromised_people, beneficiary,
    moderate, biographical, constrained, national).

% Accept the intervention, mostly without coercion, and receive both direct protection and the public goods that come with high uptake. They are not penalized for complying, and their interests are represented in electoral and institutional channels that the refusers' interests are not.
narrative_ontology:constraint_stakeholder(public_health_mandate_authority__bodily_autonomy_primary, vaccinated_compliant_majority, beneficiary,
    organized, biographical, mobile, national).

% Supply the products that the requirement makes compulsory, under government purchasing contracts and statutory liability protections that cap their exposure for adverse events. They do not set the mandate, but they are a concentrated financial beneficiary of it, and they can relocate production and legal domicile far more easily than any person subject to the requirement.
narrative_ontology:constraint_stakeholder(public_health_mandate_authority__bodily_autonomy_primary, vaccine_manufacturers, beneficiary,
    powerful, generational, mobile, global).

% Adjudicate whether the requirements exceed constitutional limits. They hear the parties, apply doctrinal tests, and can strike or narrow the mandate, while neither bearing the coercion nor collecting its benefits. Their review is the main forum in which the objecting parties' arguments are formally heard, and it runs on a timescale far slower than the harms it reviews.
narrative_ontology:constraint_stakeholder(public_health_mandate_authority__bodily_autonomy_primary, constitutional_courts, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(public_health_mandate_authority__bodily_autonomy_primary, public_health_authorities).
narrative_ontology:fixing_cost_class(public_health_mandate_authority__bodily_autonomy_primary, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Reduces transmission of communicable disease and protects acute-care capacity: a genuine collective-action problem, because one person's participation lowers risk for others who cannot be protected by their own action.
% TRANSFER_FUNCTION: Moves compliance cost onto those who decline: they accept the medical intervention or lose schooling, employment, licensure, and accommodation. The collective receives reduced transmission, the issuing institutions receive expanded jurisdiction, and manufacturers receive guaranteed purchasing.
% ABSENT_VOICES: People who would object but are not in the room: those with prior immunity or contested risk profiles, whose exemption requests are adjudicated by the same agencies that issue the requirement; workers who lose a livelihood without an evidentiary hearing; and immunocompromised people who publicly decline to be the justification for coercing others. Advisory committee votes are typically non-binding and exemption review is internal to the agencies.
% DISAPPEARANCE_RATIONALE: If the mandate authority vanished overnight, school entry rules, hospital and long-term-care employment conditions, licensure requirements, and emergency orders would all have to be rebuilt, and employers, insurers, and courts would renegotiate the risk-sharing arrangements they currently rely on. Whether disease burden would rise materially is a separate empirical question; the institutional arrangement is load-bearing for how risk is presently distributed.
% FOUNDING_PROBLEM: Epidemic disease that spread faster than individual consent could contain it: smallpox, polio, diphtheria, measles, and tuberculosis in dense cities, with mortality concentrated among those who could not avoid exposure.
% FOUNDING_PROBLEM_CORROBORATION: Public health authorities and epidemiologists, who sit inside the benefiting set, attest that the problem is live for measles, pertussis, and hospital-acquired infection. Outside that set, medical historians document the pre-vaccine mortality record and bioethics commissions (for example the 2015 Presidential Commission report on informed consent) attest both the burden and the limits of coercion. Dissenting epidemiologists and people with vaccine injuries attest that the specific mandated interventions no longer address a proportional threat. No single attestation is accepted by all parties.
narrative_ontology:disappearance_verdict(public_health_mandate_authority__bodily_autonomy_primary, world_rearranges).
narrative_ontology:founding_problem_status(public_health_mandate_authority__bodily_autonomy_primary, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(public_health_mandate_authority__bodily_autonomy_primary, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(public_health_mandate_authority__bodily_autonomy_primary, 'none', 1).
narrative_ontology:epsilon_provenance(public_health_mandate_authority__bodily_autonomy_primary, 0.7, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(public_health_mandate_authority__bodily_autonomy_primary_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(public_health_mandate_authority__bodily_autonomy_primary, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(public_health_mandate_authority__bodily_autonomy_primary_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.70 because the cost borne by the target seats is not marginal service cost but the intervention itself plus the loss of institutional standing for refusing it. Suppression is 0.72: persistence depends on active exclusion, not on participant preference, and exemption channels are administered by the same body that issues the requirement. Theater is 0.35: the epidemiological function is real, but a growing share of the enforcement apparatus defends administrative uniformity and jurisdictional reach rather than measurable risk reduction. Accessibility collapse is 0.50, because alternatives persist (exemptions, other jurisdictions, litigation, non-compliance), and resistance is 0.55, because the arrangement meets organized legal and political opposition. The claimed type is tangled_rope: a genuine coordination function and asymmetric extraction share one structure. The temporal series runs on a single shared grid (0, 6, 12, 18, 24, 30) so that every tracked metric is authored at every point; all three series rise as exemptions narrow and enforcement moves from school entry into employment and accommodation.
 *
 * PERSPECTIVAL GAP:
 *   The seats compute differently because they stand in different relations to the same structure. From the authority seat this is a coordination problem it administers; from the refuser seat it is coercion without a hearing; from the compliant majority seat it is a public good at no personal cost; from the manufacturer seat it is a guaranteed market. None of these is a mistake about the others' facts; they are different positions in the same transfer.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are declared where value flows toward the agent without coercion falling on them: authorities, the compliant majority, manufacturers, and the immunocompromised. Targets are declared where the arrangement's cost lands: the unvaccinated and mandated workers. Exit modulates the derivation. The unvaccinated are trapped, so they sit nearest the full-target end. Healthcare workers are constrained by license and career, so they sit high but below the trapped seat, and their secondary beneficiary role pulls them slightly back. The compliant majority is mobile and so sits nearest the beneficiary end. No overrides are declared, because the beneficiary/target plus exit data already produces the intended directionality.
 *
 * MANDATROPHY ANALYSIS:
 *   The question is whether the founding problem has outlived the arrangement. The founding problem is recorded as contested rather than dead: measles and pertussis resurgence attest it is live, while critics attest that the currently mandated interventions no longer match the threat profile that justified them. The disappearance verdict is world_rearranges, because the arrangement is institutionally load-bearing regardless of the disease burden. The pairing (contested status, world_rearranges verdict) does not produce the dead-plus-rearranges capture signal, and it should not: the honest state is a dispute about whether the function is live, not a demonstrated zombie. Fixing cost is prohibitive because removal requires constitutional litigation, legislative reversal, and the dismantling of agency practice, against an entrenched beneficiary coalition.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement between this reading and its sibling readings located, and what structural element would change if a sibling reading were adopted?',
    'Read this constraint against public_health_mandate_authority__public_health_primary and public_health_mandate_authority__proportionality_reading: the three share the referent and differ in the justification element. This reading fixes it at never-justified, proportionality at sliding-scale, public health primary at collective-obligation. The victim set is the observable delta: the unvaccinated are victims here because coercion is the harm, and the immunocompromised are not, because there is no duty to protect by bodily invasion.',
    'If the disagreement were relocated from the justification element to the harm-attribution element, this reading would become a variant of proportionality rather than a distinct constraint.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Kernel-reading location: the justification element, not the harm element.').

omega_variable(
    coordination_extraction_boundary,
    'Is the transmission-reduction function separable from bodily coercion, or does protecting those who cannot be vaccinated require non-consensual intervention?',
    'Compare jurisdictions with different exemption regimes and different voluntary uptake levels; measure whether herd protection was reached where uptake was voluntary, and where the residual burden fell in low-mandate settings.',
    'If separable, the coercion is extraction layered on a coordination function achievable by other means. If inseparable, part of the measured extraction is the price of the coordination itself and the tangled_rope reading is understated.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(coordination_extraction_boundary, empirical, 'Whether the coordination function requires the coercion.').

omega_variable(
    coercion_harm_attribution,
    'Does the harm of coercive exclusion count as extraction when the intervention is medically safe and the exclusion is legally authorized?',
    'Compare post-mandate outcomes for excluded persons (employment, income, family) with the medical-injury rate from the intervention itself; consult tribunal findings on exclusion claims.',
    'Counting coercion harm yields extractiveness near 0.70. Counting only medical injury yields a much lower value and moves the arrangement toward rope for compliant participants. These are the same arrangement under different harm definitions, so the choice must be declared rather than averaged.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(coercion_harm_attribution, conceptual, 'What counts as extraction under coercion without injury.').

omega_variable(
    immunocompromised_protection_discharge,
    'Can the duty to protect those who cannot mount an immune response be discharged by means other than coercing others (treatment access, isolation support, voluntary uptake), and does their claim place them in the beneficiary set at all?',
    'Evaluate the effectiveness of non-coercive alternatives in protecting the immunocompromised, and survey the immunocompromised themselves about whether they claim protection through coercion.',
    'Determines whether immunocompromised_people belong in the beneficiary set as authored here or in neither set. If no one''s protection requires the coercion, the transfer function''s beneficiary justification loses its strongest support.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(immunocompromised_protection_discharge, preference, 'Whether the protection claim is discharged by the coercion.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(public_health_mandate_authority__bodily_autonomy_primary, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(publ_tr_t0, public_health_mandate_authority__bodily_autonomy_primary, theater_ratio, 0, 0.12).
narrative_ontology:measurement(publ_tr_t6, public_health_mandate_authority__bodily_autonomy_primary, theater_ratio, 6, 0.16).
narrative_ontology:measurement(publ_tr_t12, public_health_mandate_authority__bodily_autonomy_primary, theater_ratio, 12, 0.2).
narrative_ontology:measurement(publ_tr_t18, public_health_mandate_authority__bodily_autonomy_primary, theater_ratio, 18, 0.26).
narrative_ontology:measurement(publ_tr_t24, public_health_mandate_authority__bodily_autonomy_primary, theater_ratio, 24, 0.31).
narrative_ontology:measurement(publ_tr_t30, public_health_mandate_authority__bodily_autonomy_primary, theater_ratio, 30, 0.35).

% Extraction over time
narrative_ontology:measurement(publ_be_t0, public_health_mandate_authority__bodily_autonomy_primary, base_extractiveness, 0, 0.45).
narrative_ontology:measurement(publ_be_t6, public_health_mandate_authority__bodily_autonomy_primary, base_extractiveness, 6, 0.5).
narrative_ontology:measurement(publ_be_t12, public_health_mandate_authority__bodily_autonomy_primary, base_extractiveness, 12, 0.56).
narrative_ontology:measurement(publ_be_t18, public_health_mandate_authority__bodily_autonomy_primary, base_extractiveness, 18, 0.62).
narrative_ontology:measurement(publ_be_t24, public_health_mandate_authority__bodily_autonomy_primary, base_extractiveness, 24, 0.66).
narrative_ontology:measurement(publ_be_t30, public_health_mandate_authority__bodily_autonomy_primary, base_extractiveness, 30, 0.7).

% Suppression requirement over time
narrative_ontology:measurement(publ_su_t0, public_health_mandate_authority__bodily_autonomy_primary, suppression_requirement, 0, 0.4).
narrative_ontology:measurement(publ_su_t6, public_health_mandate_authority__bodily_autonomy_primary, suppression_requirement, 6, 0.48).
narrative_ontology:measurement(publ_su_t12, public_health_mandate_authority__bodily_autonomy_primary, suppression_requirement, 12, 0.55).
narrative_ontology:measurement(publ_su_t18, public_health_mandate_authority__bodily_autonomy_primary, suppression_requirement, 18, 0.63).
narrative_ontology:measurement(publ_su_t24, public_health_mandate_authority__bodily_autonomy_primary, suppression_requirement, 24, 0.66).
narrative_ontology:measurement(publ_su_t30, public_health_mandate_authority__bodily_autonomy_primary, suppression_requirement, 30, 0.72).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(public_health_mandate_authority__bodily_autonomy_primary, enforcement_mechanism).
narrative_ontology:affects_constraint(public_health_mandate_authority__bodily_autonomy_primary, public_health_mandate_authority__public_health_primary).
narrative_ontology:affects_constraint(public_health_mandate_authority__bodily_autonomy_primary, public_health_mandate_authority__proportionality_reading).

% DUAL FORMULATION NOTE:
% One kernel (public_health_mandate_authority), three readings. This file fixes the justification element at never-justified; the public_health_primary reading fixes it at collective obligation; the proportionality reading at sliding scale. They share the referent (the standing mandate arrangement) but not Îµ, because what counts as the extraction differs by reading: coercion itself here, disease burden prevented there. Decomposed per the Îµ-invariance principle, not averaged into one story.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

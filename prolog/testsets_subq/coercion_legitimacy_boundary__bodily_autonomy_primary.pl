% ============================================================================
% CONSTRAINT STORY: coercion_legitimacy_boundary__bodily_autonomy_primary
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_coercion_legitimacy_boundary__bodily_autonomy_primary, []).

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
 *   constraint_id: coercion_legitimacy_boundary__bodily_autonomy_primary
 *   human_readable: Categorical Consent Requirement for Medical Intervention (Bodily Autonomy Reading)
 *   domain: medical ethics / public health law / constitutional law
 *
 * SUMMARY:
 *   This story concerns the standing arrangement that permits medical
 *   intervention without the consent of the person receiving it: immunization
 *   as a condition of schooling, employment-conditioned requirements for
 *   health workers, emergency orders, and the advisory, procurement, and
 *   enforcement apparatus around them. It is one reading of the
 *   coercion_legitimacy_boundary kernel - the bodily_autonomy_primary
 *   reading, which holds the consent boundary categorical and refuses to
 *   weigh collective benefit against it. Siblings are public_health_primary
 *   (the state may compel when collective harm-prevention outweighs autonomy)
 *   and proportionality_reading (legitimacy scales with disease severity and
 *   transmission dynamics). Following the epsilon-invariance principle,
 *   extractiveness here is authored for the standing arrangement under
 *   contest as this reading sees it, not for the consent-respecting
 *   alternative this reading would put in place. The reading does not deny
 *   that disease control is a real coordination problem; it denies that a
 *   real coordination problem authorizes taking a body without consent.
 *
 * KEY AGENTS:
 *   - mandate_enforcers: agenda setter and concentrated beneficiary (institutional power / constrained exit) - set and defend the requirements
 *   - healthcare_workers: primary target (organized / constrained) - compliance conditioned on employment
 *   - school_children: target without standing (powerless / trapped) - receive the intervention, do not decide it
 *   - immunocompromised_individuals: target (powerless / constrained) - invoked as justification, still exposed
 *   - pharmaceutical_manufacturers: beneficiary (institutional / mobile) - demand created by the rule
 *   - general_population: beneficiary and payer (organized / constrained) - protected in aggregate, governed in person
 *   - vaccine_injured_people: excluded (powerless / trapped) - stake in the consent question, no seat in the proceeding
 *   - constitutional_courts: analytical observer (institutional / analytical) - interpret the boundary
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(coercion_legitimacy_boundary__bodily_autonomy_primary, 0.5).
domain_priors:suppression_score(coercion_legitimacy_boundary__bodily_autonomy_primary, 0.6).
domain_priors:theater_ratio(coercion_legitimacy_boundary__bodily_autonomy_primary, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(coercion_legitimacy_boundary__bodily_autonomy_primary, extractiveness, 0.5).
narrative_ontology:constraint_metric(coercion_legitimacy_boundary__bodily_autonomy_primary, suppression_requirement, 0.6).
narrative_ontology:constraint_metric(coercion_legitimacy_boundary__bodily_autonomy_primary, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(coercion_legitimacy_boundary__bodily_autonomy_primary, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(coercion_legitimacy_boundary__bodily_autonomy_primary, resistance, 0.65).

% --- Constraint claim ---
narrative_ontology:constraint_claim(coercion_legitimacy_boundary__bodily_autonomy_primary, tangled_rope).
narrative_ontology:human_readable(coercion_legitimacy_boundary__bodily_autonomy_primary, "Categorical Consent Requirement for Medical Intervention (Bodily Autonomy Reading)").
narrative_ontology:topic_domain(coercion_legitimacy_boundary__bodily_autonomy_primary, "medical ethics / public health law / constitutional law").

domain_priors:requires_active_enforcement(coercion_legitimacy_boundary__bodily_autonomy_primary).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(coercion_legitimacy_boundary__bodily_autonomy_primary, 'bb4e0145-7b3b-40bd-8f7a-afd3a9e6fde2').
narrative_ontology:cs_kernel_codification('bb4e0145-7b3b-40bd-8f7a-afd3a9e6fde2', fixed_text).
narrative_ontology:cs_authority_grounding('bb4e0145-7b3b-40bd-8f7a-afd3a9e6fde2', extraction).
narrative_ontology:cs_interpretation_layer_present('bb4e0145-7b3b-40bd-8f7a-afd3a9e6fde2').
narrative_ontology:cs_reading_relation('bb4e0145-7b3b-40bd-8f7a-afd3a9e6fde2', coercion_legitimacy_boundary__public_health_primary, forecloses).
narrative_ontology:cs_reading_relation('bb4e0145-7b3b-40bd-8f7a-afd3a9e6fde2', coercion_legitimacy_boundary__proportionality_reading, influences).
narrative_ontology:cs_axiom('bb4e0145-7b3b-40bd-8f7a-afd3a9e6fde2', foundational, nonconsensual_intervention_categorically_impermissible).
narrative_ontology:cs_axiom_status(nonconsensual_intervention_categorically_impermissible, holdable).
narrative_ontology:cs_axiom_grounding('bb4e0145-7b3b-40bd-8f7a-afd3a9e6fde2', nonconsensual_intervention_categorically_impermissible, deontological).
narrative_ontology:cs_axiom('bb4e0145-7b3b-40bd-8f7a-afd3a9e6fde2', secondary, collective_benefit_excluded_from_consent_weighing).
narrative_ontology:cs_axiom_status(collective_benefit_excluded_from_consent_weighing, holdable).
narrative_ontology:cs_axiom_grounding('bb4e0145-7b3b-40bd-8f7a-afd3a9e6fde2', collective_benefit_excluded_from_consent_weighing, deontological).
narrative_ontology:cs_reference_frame('bb4e0145-7b3b-40bd-8f7a-afd3a9e6fde2', informed_consent_as_precondition).
narrative_ontology:cs_drift_state('bb4e0145-7b3b-40bd-8f7a-afd3a9e6fde2', post_pandemic_emergency_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('bb4e0145-7b3b-40bd-8f7a-afd3a9e6fde2', '').
narrative_ontology:cs_kernel_id(coercion_legitimacy_boundary__bodily_autonomy_primary, coercion_legitimacy_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(coercion_legitimacy_boundary__bodily_autonomy_primary, mandate_enforcers).
narrative_ontology:constraint_beneficiary(coercion_legitimacy_boundary__bodily_autonomy_primary, pharmaceutical_manufacturers).
narrative_ontology:constraint_beneficiary(coercion_legitimacy_boundary__bodily_autonomy_primary, general_population).
narrative_ontology:constraint_victim(coercion_legitimacy_boundary__bodily_autonomy_primary, healthcare_workers).
narrative_ontology:constraint_victim(coercion_legitimacy_boundary__bodily_autonomy_primary, immunocompromised_individuals).
narrative_ontology:constraint_victim(coercion_legitimacy_boundary__bodily_autonomy_primary, school_children).
narrative_ontology:constraint_victim(coercion_legitimacy_boundary__bodily_autonomy_primary, vaccine_injured_people).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(coercion_legitimacy_boundary__bodily_autonomy_primary, general_population).
narrative_ontology:constraint_vindicates(coercion_legitimacy_boundary__bodily_autonomy_primary, voluntary_consent_principle).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Public health agencies, health ministries, and the legislators who authorize them decide which interventions are required, who is exempt, and how hard the requirement is enforced, and they defend those decisions in court. Institutional authority, budget lines, and public standing expand with the scope of the apparatus, and contracting it exposes them to blame for the next outbreak. They cannot easily walk away from the arrangement they administer.
narrative_ontology:constraint_stakeholder(coercion_legitimacy_boundary__bodily_autonomy_primary, mandate_enforcers, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(coercion_legitimacy_boundary__bodily_autonomy_primary, mandate_enforcers, beneficiary).

% Nurses, physicians, aides, and technicians must show proof of immunization or accept testing, masking, or reassignment. Declining can cost them a job in a field they trained years for, so the requirement reaches them as a condition on their livelihood rather than as a treatment decision. They also carry the occupational exposure the requirement is meant to reduce, and their associations have won accommodations but not the principle.
narrative_ontology:constraint_stakeholder(coercion_legitimacy_boundary__bodily_autonomy_primary, healthcare_workers, payer,
    organized, biographical, constrained, national).

% Transplant recipients, people on immunosuppressants, and others with weak responses to immunization are named as the reason coercion is necessary, yet they remain exposed to circulating infection because the products reduce but do not eliminate transmission. They carry the residual risk, and the same apparatus that claims to protect them also limits what they may do and what treatment they may seek. The protection is promised in the justification rather than delivered in the outcome.
narrative_ontology:constraint_stakeholder(coercion_legitimacy_boundary__bodily_autonomy_primary, immunocompromised_individuals, payer,
    powerless, biographical, constrained, national).

% Minors must be immunized to enroll, and they cannot consent, refuse, or leave: the decision is made by parents, guardians, or a court, and refusal costs them their schooling rather than costing the decision-maker. They are the clearest case of a body receiving an intervention that it has no standing to accept or decline.
narrative_ontology:constraint_stakeholder(coercion_legitimacy_boundary__bodily_autonomy_primary, school_children, payer,
    powerless, biographical, trapped, local).

% Produce the products the requirement names. The rule converts a voluntary health decision into a stable demand stream, and these firms sit inside advisory relationships, liability protections, and pricing negotiations with the same governments that set the requirement. They enforce nothing, but the market they sell into is defined by the mandate.
narrative_ontology:constraint_stakeholder(coercion_legitimacy_boundary__bodily_autonomy_primary, pharmaceutical_manufacturers, beneficiary,
    institutional, generational, mobile, global).

% Most people receive reduced transmission risk from high population immunity and are the intended beneficiaries in the requirement's own accounting. The same people are subject to it, and their compliance and trust are the resource the institutions draw on. Their position is the pivot of the dispute: protected party or governed party, depending on which relationship is read as primary.
narrative_ontology:constraint_stakeholder(coercion_legitimacy_boundary__bodily_autonomy_primary, general_population, beneficiary,
    organized, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(coercion_legitimacy_boundary__bodily_autonomy_primary, general_population, payer).

% People harmed by the interventions they were told to take. Causation is hard to establish against a background rate of illness, compensation runs through capped administrative programs, and liability shields keep most claims out of ordinary courts. They have a direct stake in the consent question, but they appear in proceedings as statistics rather than as parties.
narrative_ontology:constraint_stakeholder(coercion_legitimacy_boundary__bodily_autonomy_primary, vaccine_injured_people, excluded,
    powerless, biographical, trapped, national).

% Review whether a requirement exceeds the state's health powers or violates bodily integrity. They hear from all sides, apply tiers of scrutiny, and can narrow or strike requirements. From their seat the boundary is a text to interpret rather than a body to enter, and their doctrine both authorizes the requirement and sets its outer limit.
narrative_ontology:constraint_stakeholder(coercion_legitimacy_boundary__bodily_autonomy_primary, constitutional_courts, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(coercion_legitimacy_boundary__bodily_autonomy_primary, mandate_enforcers).
narrative_ontology:fixing_cost_class(coercion_legitimacy_boundary__bodily_autonomy_primary, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Raises population immunity against pathogens that impose real harm on people who cannot be protected individually, solving a genuine collective-action problem: one person's immunization decision does not internalize the protection it gives others, and the unimmunized impose risk on those who cannot respond to the products.
% TRANSFER_FUNCTION: Moves bodily risk and the decision over it from the individuals subject to the requirement to the enforcing institutions; in exchange it delivers protective benefit to the population unevenly, delivers authority, budget, and standing to the enforcers, and delivers guaranteed demand to manufacturers.
% ABSENT_VOICES: People injured by prior interventions, people whose exemption claims are denied without a hearing, and the children who are the actual recipients but not the decision-makers. Also absent from the record: the non-coercive alternatives (compensation for uptake, ventilation, paid sick leave, targeted protection of the vulnerable) that are never compared against the requirement before it is imposed.
% DISAPPEARANCE_RATIONALE: School entry, hospital employment, procurement, and the advisory apparatus are built on the requirement, so institutions would reorganize immediately. The epidemiological rearrangement is disputed and probably smaller: voluntary uptake is high in most populations, and the requirement's marginal contribution to coverage is precisely what the parties contest.
% FOUNDING_PROBLEM: Vaccine-preventable disease imposes real population harm, and individual decisions do not internalize herd protection; the pre-mandate record includes genuine outbreaks and children left disabled.
% FOUNDING_PROBLEM_CORROBORATION: No source outside the benefiting set attests the founding problem's current status the way the enforcers do, because the enforcers are themselves beneficiaries. Outside that set: surveillance data showing vaccine-preventable outbreaks still occur (supporting a live problem) alongside coverage data showing most high-income populations reach high uptake without mandates (supporting a narrowed or dead problem). Injury claimants and independent reviews of the requirement's marginal effect attest a different problem than the one the arrangement was built for.
narrative_ontology:disappearance_verdict(coercion_legitimacy_boundary__bodily_autonomy_primary, world_rearranges).
narrative_ontology:founding_problem_status(coercion_legitimacy_boundary__bodily_autonomy_primary, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(coercion_legitimacy_boundary__bodily_autonomy_primary, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(coercion_legitimacy_boundary__bodily_autonomy_primary, 'none', 1).
narrative_ontology:epsilon_provenance(coercion_legitimacy_boundary__bodily_autonomy_primary, 0.5, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(coercion_legitimacy_boundary__bodily_autonomy_primary_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(coercion_legitimacy_boundary__bodily_autonomy_primary, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(coercion_legitimacy_boundary__bodily_autonomy_primary_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The metrics describe the arrangement's operation, not the reading's preferred world. Extractiveness is moderate (0.50) rather than high because enforcement is patchy: exemptions are granted, the emergency requirements of the middle of the interval were largely withdrawn, and much of the apparatus runs on conditionality (employment, school entry) rather than physical compulsion. Suppression is higher (0.60) because the penalties are real to those who bear them: loss of work, exclusion from school, restricted movement. Theater is substantial (0.45) and rising after the emergency: requirements are announced, quietly suspended, and retained on the books; review processes produce findings that are not implemented. The series runs on one shared grid (t = 0, 2, 4, 6, 8, 10). Extractiveness and suppression both peak at t = 6, the emergency expansion, and decline afterward, while theater rises: the operational core contracted and the performative shell persisted. That is the signature the piton detector exists to catch, but theater does not rise high enough to erase the function, and concentrated beneficiaries still defend the apparatus, so the arrangement is not merely inertial. Tangled rope is claimed because the coordination is genuine (disease control is a real public good) and the extraction is genuine and asymmetric (bodies are taken without consent and the institutions doing it accrue authority) - the reading's claim is that the coordination cannot license the extraction, not that the coordination is fake.
 *
 * PERSPECTIVAL GAP:
 *   From the enforcer's seat the requirement is a protective standard closing a collective-action gap, administered with exemptions and clinical judgment. From the health worker's seat it is a condition on staying in a profession chosen years earlier. From the child's seat it is an intervention given to a body with no standing to refuse. From the immunocompromised person's seat it is a promise of protection that does not arrive while the same apparatus limits their own choices. From the manufacturer's seat it is a demand guarantee. From the court's seat it is doctrine. The engine computes these as different seat classifications from the same structural data; the divergence is the object of measurement, not an error.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: mandate_enforcers (authority, budget, standing), pharmaceutical_manufacturers (demand), general_population (aggregate protection). Victims: healthcare_workers, school_children, immunocompromised_individuals, vaccine_injured_people (consent taken, penalties borne, protection not delivered). Exit options differentiate the victim seats: children are trapped (no legal standing to refuse, no exit from school), health workers are constrained (exit means leaving a career), the immunocompromised are constrained by their medical situation, and injured claimants are trapped behind causation standards and liability shields. Enforcers are constrained too, but toward the beneficiary end: they cannot abandon the apparatus without bearing blame. No overrides are needed; the derivation from these declarations gives the right relational picture.
 *
 * MANDATROPHY ANALYSIS:
 *   The two failure modes are symmetrical. Labeling the arrangement pure extraction would erase the genuine coordination problem and treat real protection as a fig leaf - which is the public health reading's complaint against this one. Labeling it pure coordination would naturalize coercion as technical necessity. Tangled rope holds both: the coordination and the extraction are produced by the same structure, which converts a collective-action problem into authority over bodies. Whether the function has atrophied into theater is left open by the rising theater ratio; that question is not settled here because concentrated beneficiaries still defend the apparatus.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_position,
    'Where should the coercion legitimacy boundary be drawn, and is the consent requirement categorical or weighable?',
    'Cross-reading comparison: generate the sibling readings (public_health_primary, proportionality_reading) against the same referent and compare their beneficiary and victim structures with this one.',
    'If the boundary is weighable, the arrangement moves toward coordination with asymmetric extraction rather than impermissible extraction, and immunocompromised individuals move from the victim set to the beneficiary set.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(kernel_reading_position, conceptual, 'The kernel-level disagreement this reading instantiates; the disagreement is located at whether collective benefit enters the justification at all.').

omega_variable(
    immunocompromised_seat_ambiguity,
    'Are immunocompromised individuals victims of the mandate arrangement or its beneficiaries?',
    'Measure the protective effect of population immunity on outcomes for the immunocompromised, net of the residual risk they carry, and compare their outcomes across jurisdictions with and without requirements.',
    'If the protection is substantial, they belong in the beneficiary set and the extraction measured here drops; if it is not, their place in the victim set is confirmed and the arrangement''s central justification is undermined.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(immunocompromised_seat_ambiguity, empirical, 'Whether the mandate''s claimed protection reaches the people invoked to justify it.').

omega_variable(
    coercion_vs_condition,
    'Is an employment- or school-conditioned requirement coercion, or a condition attached to a benefit that can be declined?',
    'Assess how many affected people have realistic alternatives at the relevant cost level, and measure actual income and career loss among those who refuse.',
    'If realistic exit exists, suppression is lower than measured and the constraint shifts toward a coordination mechanism; if it does not, the coercion reading is confirmed and suppression rises.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(coercion_vs_condition, conceptual, 'Whether conditioned mandates are compulsion or an offer.').

omega_variable(
    non_enforcement_attribution,
    'Why is enforcement partial: because the consent norm has penetrated the institutions, or because of enforcement capacity and political cost?',
    'Trace enforcement decisions and exemption grants across jurisdictions, comparing those with strong and weak consent doctrine.',
    'If the consent norm is doing the work, extractiveness is moderate because the constraint is itself constrained; if capacity and politics are doing it, extractiveness is moderate because the arrangement is under-enforced and could tighten again.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(non_enforcement_attribution, empirical, 'What actually moderates the measured extraction.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(coercion_legitimacy_boundary__bodily_autonomy_primary, 0, 10).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(coer_tr_t0, coercion_legitimacy_boundary__bodily_autonomy_primary, theater_ratio, 0, 0.3).
narrative_ontology:measurement(coer_tr_t2, coercion_legitimacy_boundary__bodily_autonomy_primary, theater_ratio, 2, 0.32).
narrative_ontology:measurement(coer_tr_t4, coercion_legitimacy_boundary__bodily_autonomy_primary, theater_ratio, 4, 0.35).
narrative_ontology:measurement(coer_tr_t6, coercion_legitimacy_boundary__bodily_autonomy_primary, theater_ratio, 6, 0.3).
narrative_ontology:measurement(coer_tr_t8, coercion_legitimacy_boundary__bodily_autonomy_primary, theater_ratio, 8, 0.4).
narrative_ontology:measurement(coer_tr_t10, coercion_legitimacy_boundary__bodily_autonomy_primary, theater_ratio, 10, 0.45).

% Extraction over time
narrative_ontology:measurement(coer_be_t0, coercion_legitimacy_boundary__bodily_autonomy_primary, base_extractiveness, 0, 0.4).
narrative_ontology:measurement(coer_be_t2, coercion_legitimacy_boundary__bodily_autonomy_primary, base_extractiveness, 2, 0.42).
narrative_ontology:measurement(coer_be_t4, coercion_legitimacy_boundary__bodily_autonomy_primary, base_extractiveness, 4, 0.45).
narrative_ontology:measurement(coer_be_t6, coercion_legitimacy_boundary__bodily_autonomy_primary, base_extractiveness, 6, 0.58).
narrative_ontology:measurement(coer_be_t8, coercion_legitimacy_boundary__bodily_autonomy_primary, base_extractiveness, 8, 0.55).
narrative_ontology:measurement(coer_be_t10, coercion_legitimacy_boundary__bodily_autonomy_primary, base_extractiveness, 10, 0.5).

% Suppression requirement over time
narrative_ontology:measurement(coer_su_t0, coercion_legitimacy_boundary__bodily_autonomy_primary, suppression_requirement, 0, 0.35).
narrative_ontology:measurement(coer_su_t2, coercion_legitimacy_boundary__bodily_autonomy_primary, suppression_requirement, 2, 0.38).
narrative_ontology:measurement(coer_su_t4, coercion_legitimacy_boundary__bodily_autonomy_primary, suppression_requirement, 4, 0.42).
narrative_ontology:measurement(coer_su_t6, coercion_legitimacy_boundary__bodily_autonomy_primary, suppression_requirement, 6, 0.75).
narrative_ontology:measurement(coer_su_t8, coercion_legitimacy_boundary__bodily_autonomy_primary, suppression_requirement, 8, 0.68).
narrative_ontology:measurement(coer_su_t10, coercion_legitimacy_boundary__bodily_autonomy_primary, suppression_requirement, 10, 0.6).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(coercion_legitimacy_boundary__bodily_autonomy_primary, resource_allocation).
narrative_ontology:affects_constraint(coercion_legitimacy_boundary__bodily_autonomy_primary, coercion_legitimacy_boundary__public_health_primary).
narrative_ontology:affects_constraint(coercion_legitimacy_boundary__bodily_autonomy_primary, coercion_legitimacy_boundary__proportionality_reading).

% DUAL FORMULATION NOTE:
% The coercion_legitimacy_boundary kernel decomposes into three readings sharing one referent (the standing mandate arrangement) and differing on the boundary rule. Extractiveness differs across readings because each assesses the same arrangement by its own lights: this reading sees consent taken without justification, the public health reading sees protection delivered at acceptable cost, the proportionality reading sees severity-dependent justification. They are linked rather than merged because a single story would have to average incompatible values.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

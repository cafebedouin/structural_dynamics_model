% ============================================================================
% CONSTRAINT STORY: substance_control_kernel__harm_reduction_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_substance_control_kernel__harm_reduction_reading, []).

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
    constraint_indexing:directionality_override/3,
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
 *   constraint_id: substance_control_kernel__harm_reduction_reading
 *   human_readable: Cessation-Independent Substance Use Intervention Regime (Harm Reduction Reading)
 *   domain: public_health/criminal_justice/political_economy
 *
 * SUMMARY:
 *   This is the harm reduction reading of the substance control kernel:
 *   substance use is treated as a health condition, and intervention is
 *   justified by harm reduction independent of cessation. The reading
 *   relocates the user out of the criminal victim class and into clinical
 *   custody without touching the supply prohibition. Enforcement recedes from
 *   the user and concentrates on the seller, while overdose and disease
 *   transmission become the primary observables and the state becomes a
 *   service provider. The type is claimed as tangled rope because the
 *   arrangement genuinely coordinates life-saving services and simultaneously
 *   extracts through treatment financing, paternalistic eligibility rules,
 *   and the criminal supply market that generates its clients. The kernel's
 *   other readings are separate constraints with their own epsilon values and
 *   are not averaged into this one.
 *
 * KEY AGENTS:
 *   - people_who_use_drugs: primary target (powerless/constrained) - bears paternalistic intervention and an unregulated supply
 *   - court_referred_treatment_clients: coerced target (powerless/trapped) - treatment as the alternative to custody
 *   - unlicensed_supply_chain_workers: retained target (powerless/trapped) - carries the enforcement that receded from users
 *   - harm_reduction_providers: beneficiary (organized/constrained) - delivers services under grant dependence
 *   - medication_assisted_treatment_industry: beneficiary (institutional/arbitrage) - captures the treatment financing
 *   - public_health_authorities: agenda setter (institutional/constrained) - administers the clinical custody
 *   - criminal_justice_agencies: agenda setter (institutional/constrained) - runs diversion and supply enforcement
 *   - incarcerated_people_who_use_drugs: excluded (powerless/trapped) - outside the apparatus
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(substance_control_kernel__harm_reduction_reading, 0.52).
domain_priors:suppression_score(substance_control_kernel__harm_reduction_reading, 0.55).
domain_priors:theater_ratio(substance_control_kernel__harm_reduction_reading, 0.32).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(substance_control_kernel__harm_reduction_reading, extractiveness, 0.52).
narrative_ontology:constraint_metric(substance_control_kernel__harm_reduction_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(substance_control_kernel__harm_reduction_reading, theater_ratio, 0.32).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(substance_control_kernel__harm_reduction_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(substance_control_kernel__harm_reduction_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(substance_control_kernel__harm_reduction_reading, tangled_rope).
narrative_ontology:human_readable(substance_control_kernel__harm_reduction_reading, "Cessation-Independent Substance Use Intervention Regime (Harm Reduction Reading)").
narrative_ontology:topic_domain(substance_control_kernel__harm_reduction_reading, "public_health/criminal_justice/political_economy").

domain_priors:requires_active_enforcement(substance_control_kernel__harm_reduction_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(substance_control_kernel__harm_reduction_reading, '6dad08cd-99b7-4a00-90ba-cbb33fcd9cad').
narrative_ontology:cs_kernel_codification('6dad08cd-99b7-4a00-90ba-cbb33fcd9cad', formalized).
narrative_ontology:cs_authority_grounding('6dad08cd-99b7-4a00-90ba-cbb33fcd9cad', expertise).
narrative_ontology:cs_interpretation_layer_present('6dad08cd-99b7-4a00-90ba-cbb33fcd9cad').
narrative_ontology:cs_reading_relation('6dad08cd-99b7-4a00-90ba-cbb33fcd9cad', substance_control_kernel__prohibition_reading, influences).
narrative_ontology:cs_reading_relation('6dad08cd-99b7-4a00-90ba-cbb33fcd9cad', substance_control_kernel__legalization_reading, coexists_with).
narrative_ontology:cs_axiom('6dad08cd-99b7-4a00-90ba-cbb33fcd9cad', foundational, substance_use_is_a_health_condition).
narrative_ontology:cs_axiom_status(substance_use_is_a_health_condition, holdable).
narrative_ontology:cs_axiom_grounding('6dad08cd-99b7-4a00-90ba-cbb33fcd9cad', substance_use_is_a_health_condition, empirically_contingent).
narrative_ontology:cs_axiom('6dad08cd-99b7-4a00-90ba-cbb33fcd9cad', foundational, harm_reduction_justifies_intervention_without_cessation).
narrative_ontology:cs_axiom_status(harm_reduction_justifies_intervention_without_cessation, holdable).
narrative_ontology:cs_axiom_grounding('6dad08cd-99b7-4a00-90ba-cbb33fcd9cad', harm_reduction_justifies_intervention_without_cessation, instrumental).
narrative_ontology:cs_axiom('6dad08cd-99b7-4a00-90ba-cbb33fcd9cad', secondary, supply_prohibition_is_compatible_with_harm_reduction).
narrative_ontology:cs_axiom_status(supply_prohibition_is_compatible_with_harm_reduction, holdable).
narrative_ontology:cs_axiom_grounding('6dad08cd-99b7-4a00-90ba-cbb33fcd9cad', supply_prohibition_is_compatible_with_harm_reduction, conventional).
narrative_ontology:cs_reference_frame('6dad08cd-99b7-4a00-90ba-cbb33fcd9cad', public_health_service_provision_framework).
narrative_ontology:cs_drift_state('6dad08cd-99b7-4a00-90ba-cbb33fcd9cad', contemporary_synthetic_opioid_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('6dad08cd-99b7-4a00-90ba-cbb33fcd9cad', '').
narrative_ontology:cs_kernel_id(substance_control_kernel__harm_reduction_reading, substance_control_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(substance_control_kernel__harm_reduction_reading, harm_reduction_providers).
narrative_ontology:constraint_beneficiary(substance_control_kernel__harm_reduction_reading, medication_assisted_treatment_industry).
narrative_ontology:constraint_victim(substance_control_kernel__harm_reduction_reading, people_who_use_drugs).
narrative_ontology:constraint_victim(substance_control_kernel__harm_reduction_reading, court_referred_treatment_clients).
narrative_ontology:constraint_victim(substance_control_kernel__harm_reduction_reading, unlicensed_supply_chain_workers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(substance_control_kernel__harm_reduction_reading, people_who_use_drugs).
narrative_ontology:constraint_vindicates(substance_control_kernel__harm_reduction_reading, harm_reduction_efficacy).
narrative_ontology:constraint_vindicates(substance_control_kernel__harm_reduction_reading, addiction_as_chronic_health_condition).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% License and fund harm reduction programs, set treatment eligibility rules, and publish the overdose and disease surveillance that defines this reading's primary observables. Their authority expanded as the user was relocated from criminal to clinical custody, and their budget justification depends on the crisis continuing to be counted as a public health emergency.
narrative_ontology:constraint_stakeholder(substance_control_kernel__harm_reduction_reading, public_health_authorities, agenda_setter,
    institutional, generational, constrained, national).

% Deliver naloxone, sterile syringes, drug checking, and outreach. They receive public grants and legal tolerance in exchange for delivering services the state does not deliver directly. Grant cycles, zoning fights, and the threat of closure discipline them; many operate only where a local authority permits.
narrative_ontology:constraint_stakeholder(substance_control_kernel__harm_reduction_reading, harm_reduction_providers, beneficiary,
    organized, biographical, constrained, regional).

% Manufactures and dispenses methadone, buprenorphine, and naltrexone, and operates the opioid treatment programs that dispense them. Public insurance and treatment mandates are its revenue base. It has been found to use patent and distribution tactics to delay generic competition, and its clinic network has historically concentrated in low-income neighborhoods.
narrative_ontology:constraint_stakeholder(substance_control_kernel__harm_reduction_reading, medication_assisted_treatment_industry, beneficiary,
    institutional, generational, arbitrage, global).

% Are no longer arrested for simple possession in many jurisdictions, and can obtain naloxone, syringes, and treatment. They also face housing, custody, and benefit decisions conditioned on entering treatment, must buy from a criminal supply of unpredictable potency, and remain subject to police contact, involuntary holds, and child welfare scrutiny. Leaving the service system often means losing what the system provides.
narrative_ontology:constraint_stakeholder(substance_control_kernel__harm_reduction_reading, people_who_use_drugs, payer,
    powerless, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(substance_control_kernel__harm_reduction_reading, people_who_use_drugs, beneficiary).

% Enter treatment through drug courts, diversion, civil commitment, or child protective proceedings, where the alternative is incarceration or loss of custody. Their participation is counted as harm reduction engagement, but continued access usually depends on negative urine screens, so cessation becomes a condition of the benefit rather than a choice.
narrative_ontology:constraint_stakeholder(substance_control_kernel__harm_reduction_reading, court_referred_treatment_clients, payer,
    powerless, biographical, trapped, local).

% Sell, transport, and produce the substances users consume. Enforcement pressure that receded from users has not receded from them: they carry conspiracy charges, mandatory minimums, and homicide-equivalent prosecutions following overdose deaths. No licensed channel exists for them to enter, and the product they handle is the reason the harm reduction apparatus has clients.
narrative_ontology:constraint_stakeholder(substance_control_kernel__harm_reduction_reading, unlicensed_supply_chain_workers, payer,
    powerless, biographical, trapped, regional).

% Operate the courts, probation, and diversion programs that route users into treatment, and continue to enforce the supply prohibition. Their authority over the user was not abolished but delegated to a clinical alternative they administer, and their caseload and budget depend on the supply side remaining criminal.
narrative_ontology:constraint_stakeholder(substance_control_kernel__harm_reduction_reading, criminal_justice_agencies, agenda_setter,
    institutional, generational, constrained, national).

% Are largely outside the harm reduction apparatus: sterile supplies are prohibited in almost every prison and jail, medication treatment is limited or absent, and post-release overdose risk is highest in the weeks after discharge. They would be the strongest advocates for extending the reading's own logic into custody, but they are not in the policy conversation.
narrative_ontology:constraint_stakeholder(substance_control_kernel__harm_reduction_reading, incarcerated_people_who_use_drugs, excluded,
    powerless, biographical, trapped, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(substance_control_kernel__harm_reduction_reading, medication_assisted_treatment_industry).
narrative_ontology:fixing_cost_class(substance_control_kernel__harm_reduction_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Delivers overdose reversal, sterile equipment, drug checking, and medication treatment to people who use drugs without requiring abstinence, reducing death and blood-borne infection across a population the criminal system would otherwise hold in custody or drive underground.
% TRANSFER_FUNCTION: Moves public money and clinical authority to provider organizations and pharmaceutical manufacturers, and moves people who use drugs from carceral custody into clinical custody. The substance supply itself continues to move through a criminal market the same state enforces against.
% ABSENT_VOICES: Incarcerated people who use drugs receive almost none of the apparatus and bear the highest post-release overdose risk; unlicensed sellers are the object of the enforcement this reading retained but have no seat; users who decline services have their reasons recorded nowhere in the program data that defines the reading's success.
% DISAPPEARANCE_RATIONALE: If the apparatus vanished overnight, naloxone distribution, syringe exchange, and medication treatment would stop; overdose deaths and HIV/HCV incidence would rise; the treatment industry would lose its public revenue; courts would return users to carceral processing; and the supply market would continue unchanged, since this reading never abolished it.
% FOUNDING_PROBLEM: In the 1980s HIV spread rapidly among people who injected drugs, and the prohibition framework's response of incarceration neither stopped transmission nor reduced overdose deaths. Syringe exchange and later naloxone were built as an emergency public-health response that did not require users to stop.
% FOUNDING_PROBLEM_CORROBORATION: Surveillance data from outside the benefiting parties (HIV incidence, overdose death counts, viral hepatitis prevalence) corroborate that the founding problem was real and measurable. Whether it is being solved is disputed: harm reduction providers and public health authorities attest it is live and worsening under synthetic opioids, while recovery advocates and some epidemiologists attest the apparatus has not reduced overdose mortality and has become self-perpetuating. Manufacturer attestation is discounted because they profit from the arrangement.
narrative_ontology:disappearance_verdict(substance_control_kernel__harm_reduction_reading, world_rearranges).
narrative_ontology:founding_problem_status(substance_control_kernel__harm_reduction_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(substance_control_kernel__harm_reduction_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(substance_control_kernel__harm_reduction_reading, 'none', 1).
narrative_ontology:epsilon_provenance(substance_control_kernel__harm_reduction_reading, 0.52, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(substance_control_kernel__harm_reduction_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(substance_control_kernel__harm_reduction_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(substance_control_kernel__harm_reduction_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.52: the arrangement delivers real, life-saving services, but the extraction is structural rather than incidental. Public funds flow to treatment providers and manufacturers as a condition of the user's legal standing, and the user's supply remains criminal and unregulated, so the harm the apparatus treats is partly produced by the arrangement it sits inside. Suppression is 0.55 because coercion did not disappear, it changed address: users face housing, custody, and commitment consequences, and supply chain participants face full carceral enforcement. Theater is 0.32: naloxone and syringe exchange are functional, but evidence branding, stigma campaigns, and outcome reporting that counts service contacts as success inflate the performative share. Accessibility collapse 0.50 and resistance 0.55 reflect that users can refuse services, so alternatives are not fully collapsed, while the legal supply alternative remains closed and the arrangement is actively contested. All three series share one time grid so every metric is authored at every examined point.
 *
 * PERSPECTIVAL GAP:
 *   From the public health seat the arrangement is a service it built and administers, and the user is a patient. From the user's seat the same arrangement is a set of conditions attached to survival: take the treatment or lose the housing, the children, or the liberty. From the supply chain seat it is the state that stopped arresting users and kept arresting them. The engine computes these divergences from power, exit options, and role; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are the provider network and the treatment industry: they collect funding and authority without bearing the arrangement's costs, so they sit near the beneficiary end with low d. Victims are the users, court-referred clients, and supply chain workers: each bears costs and each faces constrained or trapped exit, pushing them toward the target end with high d. The single override raises the organized power atom from a derived near-zero to 0.30 for harm reduction providers, because grant dependence and permission-based operation mean they are partly captured by the apparatus that funds them. Public health and criminal justice agencies are agenda setters, neither declared beneficiaries nor victims, but they administer the treatment users must accept.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether this reading is coordination wearing an extractive costume or extraction wearing a coordination story. The structural data support the hybrid rather than either pure type: naloxone distribution and syringe exchange have demonstrable mortality and transmission effects that no extraction story explains, and treatment financing, eligibility paternalism, and the retained supply prohibition have demonstrable extraction that no coordination story explains. Calling it a snare would require showing the coordination function is cover; calling it a rope would require showing the extraction is incidental. Neither holds. The residual question is whether the apparatus has drifted into inertia: the founding problem is still live, but the institutional machinery has interests in its own continuation, so the persistence is not purely functional.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    reading_location_in_kernel,
    'Where exactly does the harm reduction reading diverge from the prohibition and legalization readings of the same kernel?',
    'Compare against the sibling constraint stories substance_control_kernel__prohibition_reading and substance_control_kernel__legalization_reading, which author the same kernel under different readings.',
    'If the divergence is located mainly at the criminalization-of-use premise, this reading is a moderate revision of prohibition; if it also reaches the supply-prohibition premise, it converges on legalization.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(reading_location_in_kernel, conceptual, 'Locates this reading''s structural delta within the contested substance control kernel.').

omega_variable(
    cessation_independence_in_practice,
    'Is the arrangement actually cessation-independent, or does the eligibility machinery reintroduce cessation as a condition?',
    'Audit program eligibility rules across housing, drug court, civil commitment, and child welfare streams; compare the reading''s stated premise against the conditions attached to the services it funds.',
    'If cessation contingencies dominate, the paternalistic dimension is larger than the claim suggests and effective suppression is higher than the structural measure.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(cessation_independence_in_practice, empirical, 'Whether the reading''s stated cessation-independence holds in the eligibility rules that distribute its benefits.').

omega_variable(
    supply_prohibition_dependency,
    'Does the harm reduction apparatus depend structurally on continued criminalization of supply?',
    'Compare outcomes across jurisdictions that legalized or regulated supply against those that retained prohibition while expanding harm reduction; observe whether the client base, funding justification, and overdose observables change.',
    'If the dependency is real, the reading is internally unstable: it treats the harms of a market it helps keep criminal, and its extraction from supply chain workers is load-bearing rather than a leftover.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(supply_prohibition_dependency, conceptual, 'Whether harm reduction is structurally coupled to the supply prohibition it does not abolish.').

omega_variable(
    paternalism_versus_support,
    'Is the health-directed intervention genuinely supportive, or a paternalistic control structure legitimized by health framing?',
    'Post-removal trajectory: whether users retain housing, custody, and liberty when they refuse services, and whether the intervention is measured by the user''s own goals or by program-defined compliance.',
    'If paternalistic, the directionality of users moves closer to the full-target end and the claimed coordination function is partly cover; if supportive, users sit nearer the symmetric point.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(paternalism_versus_support, preference, 'Whether the reading''s clinical custody is support or paternalism.').

omega_variable(
    attribution_of_mortality_reduction,
    'How much of the observed mortality and transmission reduction is attributable to harm reduction services rather than concurrent treatment expansion or demographic change?',
    'Quasi-experimental comparison of jurisdictions with differing harm reduction intensity, holding medication access and enforcement constant; overdose counts as the primary observable rather than service contacts.',
    'If attribution is weak, the coordination function supporting the tangled rope claim is smaller and the arrangement is closer to a snare; if strong, the rope component is confirmed.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(attribution_of_mortality_reduction, empirical, 'Whether the apparatus''s claimed coordination benefit is causally attributable to it.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(substance_control_kernel__harm_reduction_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(subs_tr_t0, substance_control_kernel__harm_reduction_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(subs_tr_t6, substance_control_kernel__harm_reduction_reading, theater_ratio, 6, 0.22).
narrative_ontology:measurement(subs_tr_t12, substance_control_kernel__harm_reduction_reading, theater_ratio, 12, 0.25).
narrative_ontology:measurement(subs_tr_t18, substance_control_kernel__harm_reduction_reading, theater_ratio, 18, 0.28).
narrative_ontology:measurement(subs_tr_t24, substance_control_kernel__harm_reduction_reading, theater_ratio, 24, 0.3).
narrative_ontology:measurement(subs_tr_t30, substance_control_kernel__harm_reduction_reading, theater_ratio, 30, 0.32).

% Extraction over time
narrative_ontology:measurement(subs_be_t0, substance_control_kernel__harm_reduction_reading, base_extractiveness, 0, 0.4).
narrative_ontology:measurement(subs_be_t6, substance_control_kernel__harm_reduction_reading, base_extractiveness, 6, 0.44).
narrative_ontology:measurement(subs_be_t12, substance_control_kernel__harm_reduction_reading, base_extractiveness, 12, 0.47).
narrative_ontology:measurement(subs_be_t18, substance_control_kernel__harm_reduction_reading, base_extractiveness, 18, 0.49).
narrative_ontology:measurement(subs_be_t24, substance_control_kernel__harm_reduction_reading, base_extractiveness, 24, 0.51).
narrative_ontology:measurement(subs_be_t30, substance_control_kernel__harm_reduction_reading, base_extractiveness, 30, 0.52).

% Suppression requirement over time
narrative_ontology:measurement(subs_su_t0, substance_control_kernel__harm_reduction_reading, suppression_requirement, 0, 0.62).
narrative_ontology:measurement(subs_su_t6, substance_control_kernel__harm_reduction_reading, suppression_requirement, 6, 0.57).
narrative_ontology:measurement(subs_su_t12, substance_control_kernel__harm_reduction_reading, suppression_requirement, 12, 0.53).
narrative_ontology:measurement(subs_su_t18, substance_control_kernel__harm_reduction_reading, suppression_requirement, 18, 0.51).
narrative_ontology:measurement(subs_su_t24, substance_control_kernel__harm_reduction_reading, suppression_requirement, 24, 0.53).
narrative_ontology:measurement(subs_su_t30, substance_control_kernel__harm_reduction_reading, suppression_requirement, 30, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(substance_control_kernel__harm_reduction_reading, resource_allocation).
narrative_ontology:affects_constraint(substance_control_kernel__harm_reduction_reading, substance_control_kernel__prohibition_reading).
narrative_ontology:affects_constraint(substance_control_kernel__harm_reduction_reading, substance_control_kernel__legalization_reading).

% DUAL FORMULATION NOTE:
% This constraint is one reading of substance_control_kernel; the sibling readings instantiate different constraints over the same kernel with different epsilon values, beneficiary sets, and primary observables. They are linked as a family, never merged into one story.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(substance_control_kernel__harm_reduction_reading, organized, 0.3).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

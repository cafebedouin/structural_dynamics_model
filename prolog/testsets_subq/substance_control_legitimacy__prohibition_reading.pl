% ============================================================================
% CONSTRAINT STORY: substance_control_legitimacy__prohibition_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_substance_control_legitimacy__prohibition_reading, []).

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
 *   constraint_id: substance_control_legitimacy__prohibition_reading
 *   human_readable: Criminal Prohibition of Psychoactive Substances as Moral Duty
 *   domain: public_health/criminal_justice/political_economy
 *
 * SUMMARY:
 *   A century-old statutory regime prohibits the production, sale, and
 *   possession of scheduled psychoactive substances and punishes them through
 *   the criminal law. Its justifying claim is that use is inherently harmful
 *   and that state authority over it derives from a moral duty to prevent
 *   that harm. In operation the regime draws the boundary of the legal
 *   substance market, licenses and quotas the pharmaceutical supply, and
 *   processes arrests, forfeitures, and incarceration for the rest. It
 *   coordinates a real function (a shared legal standard for marketable
 *   substances, quality control where it applies, a public account of
 *   legitimate commerce) while transferring liberty, money, and labor from
 *   the people it governs to the apparatus that administers it; the
 *   prohibited market it creates transfers price premiums to suppliers who
 *   settle disputes by violence. The claim and the metrics are authored
 *   independently: the arrangement is claimed as a tangled
 *   coordination-and-transfer structure, and the metrics describe how much of
 *   its operation is coercive transfer.
 *
 * KEY AGENTS:
 *   - - carceral_enforcement_apparatus: Primary administrator and beneficiary (institutional/constrained) â sets schedules, enforces, and receives budgets, forfeiture, and labor
 *   - - people_who_use_substances: Primary target (powerless/constrained) â bears arrest, incarceration, records, and an unregulated supply
 *   - - racialized_urban_communities: Target (powerless/trapped) â carries the concentrated enforcement footprint across generations
 *   - - families_of_incarcerated_people: Target (powerless/constrained) â inherits collateral consequences
 *   - - chronic_pain_patients: Target (moderate/constrained) â access to medicine mediated by enforcement risk
 *   - - black_market_supply_networks: Secondary beneficiary (organized/mobile) â collects the prohibition premium
 *   - - legal_substance_incumbents: Beneficiary (institutional/mobile) â holds the legal market
 *   - - treatment_and_monitoring_industry: Beneficiary (institutional/mobile) â receives court-mandated clients
 *   - - harm_reduction_providers: Excluded voice (moderate/constrained) â treated the injuries without a seat
 *   - - public_health_researchers: Analytical observer (analytical/analytical) â sees the structure, bears none of it
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(substance_control_legitimacy__prohibition_reading, 0.78).
domain_priors:suppression_score(substance_control_legitimacy__prohibition_reading, 0.8).
domain_priors:theater_ratio(substance_control_legitimacy__prohibition_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(substance_control_legitimacy__prohibition_reading, extractiveness, 0.78).
narrative_ontology:constraint_metric(substance_control_legitimacy__prohibition_reading, suppression_requirement, 0.8).
narrative_ontology:constraint_metric(substance_control_legitimacy__prohibition_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(substance_control_legitimacy__prohibition_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(substance_control_legitimacy__prohibition_reading, resistance, 0.58).

% --- Constraint claim ---
narrative_ontology:constraint_claim(substance_control_legitimacy__prohibition_reading, tangled_rope).
narrative_ontology:human_readable(substance_control_legitimacy__prohibition_reading, "Criminal Prohibition of Psychoactive Substances as Moral Duty").
narrative_ontology:topic_domain(substance_control_legitimacy__prohibition_reading, "public_health/criminal_justice/political_economy").

domain_priors:requires_active_enforcement(substance_control_legitimacy__prohibition_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(substance_control_legitimacy__prohibition_reading, 'cc074c38-ba93-414f-a7f5-41cc1083c747').
narrative_ontology:cs_kernel_codification('cc074c38-ba93-414f-a7f5-41cc1083c747', formalized).
narrative_ontology:cs_authority_grounding('cc074c38-ba93-414f-a7f5-41cc1083c747', extraction).
narrative_ontology:cs_interpretation_layer_present('cc074c38-ba93-414f-a7f5-41cc1083c747').
narrative_ontology:cs_reading_relation('cc074c38-ba93-414f-a7f5-41cc1083c747', substance_control_legitimacy__harm_reduction_reading, coexists_with).
narrative_ontology:cs_reading_relation('cc074c38-ba93-414f-a7f5-41cc1083c747', substance_control_legitimacy__legalization_reading, forecloses).
narrative_ontology:cs_axiom('cc074c38-ba93-414f-a7f5-41cc1083c747', foundational, criminalization_required_by_duty_of_care).
narrative_ontology:cs_axiom_status(criminalization_required_by_duty_of_care, holdable).
narrative_ontology:cs_axiom_grounding('cc074c38-ba93-414f-a7f5-41cc1083c747', criminalization_required_by_duty_of_care, deontological).
narrative_ontology:cs_axiom('cc074c38-ba93-414f-a7f5-41cc1083c747', foundational, intoxication_defeats_autonomy_claims).
narrative_ontology:cs_axiom_status(intoxication_defeats_autonomy_claims, holdable).
narrative_ontology:cs_axiom_grounding('cc074c38-ba93-414f-a7f5-41cc1083c747', intoxication_defeats_autonomy_claims, empirically_contingent).
narrative_ontology:cs_axiom('cc074c38-ba93-414f-a7f5-41cc1083c747', secondary, addiction_as_moral_failure).
narrative_ontology:cs_axiom_status(addiction_as_moral_failure, overridden).
narrative_ontology:cs_axiom_grounding('cc074c38-ba93-414f-a7f5-41cc1083c747', addiction_as_moral_failure, empirically_contingent).
narrative_ontology:cs_reference_frame('cc074c38-ba93-414f-a7f5-41cc1083c747', criminal_prohibition_as_moral_duty).
narrative_ontology:cs_drift_state('cc074c38-ba93-414f-a7f5-41cc1083c747', contemporary_overdose_crisis, gap(authority_erosion, substantial, false)).
narrative_ontology:cs_created_at('cc074c38-ba93-414f-a7f5-41cc1083c747', '').
narrative_ontology:cs_kernel_id(substance_control_legitimacy__prohibition_reading, substance_control_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(substance_control_legitimacy__prohibition_reading, carceral_enforcement_apparatus).
narrative_ontology:constraint_beneficiary(substance_control_legitimacy__prohibition_reading, black_market_supply_networks).
narrative_ontology:constraint_beneficiary(substance_control_legitimacy__prohibition_reading, legal_substance_incumbents).
narrative_ontology:constraint_beneficiary(substance_control_legitimacy__prohibition_reading, treatment_and_monitoring_industry).
narrative_ontology:constraint_victim(substance_control_legitimacy__prohibition_reading, people_who_use_substances).
narrative_ontology:constraint_victim(substance_control_legitimacy__prohibition_reading, racialized_urban_communities).
narrative_ontology:constraint_victim(substance_control_legitimacy__prohibition_reading, families_of_incarcerated_people).
narrative_ontology:constraint_victim(substance_control_legitimacy__prohibition_reading, chronic_pain_patients).
narrative_ontology:constraint_vindicates(substance_control_legitimacy__prohibition_reading, parens_patriae_authority).
narrative_ontology:constraint_vindicates(substance_control_legitimacy__prohibition_reading, police_power_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Police, prosecutors, courts, and corrections, together with the contractors and industries they buy from. It sets schedules and penalties, decides what is enforced, and receives the budgets, fines, forfeiture proceeds, and incarcerated labor the regime generates. Its caseload and institutional standing track the volume of people processed. It can shift emphasis between supply and possession, between treatment referral and imprisonment, but it cannot leave the arrangement without giving up the mandate that justifies it.
narrative_ontology:constraint_stakeholder(substance_control_legitimacy__prohibition_reading, carceral_enforcement_apparatus, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(substance_control_legitimacy__prohibition_reading, carceral_enforcement_apparatus, beneficiary).

% Produce and distribute what the legal market excludes, and collect the price premium prohibition sustains. They are also the primary target of enforcement, so their position depends on the regime continuing; they adapt by changing routes, product forms, and jurisdictions faster than enforcement does. Competition among networks is settled by violence, which falls on the neighborhoods where the markets sit rather than on the networks' principals.
narrative_ontology:constraint_stakeholder(substance_control_legitimacy__prohibition_reading, black_market_supply_networks, beneficiary,
    organized, biographical, mobile, global).

% Alcohol, tobacco, and regulated pharmaceutical producers and retailers. They hold the legal market and gain from the exclusion of prohibited competitors, while paying excise taxes and accepting marketing and age restrictions. As the legal boundary shifts (cannabis, nicotine alternatives, psychedelics) they move capital into the newly legal categories. Their interest is in where the boundary sits only insofar as they can occupy the legal side of it.
narrative_ontology:constraint_stakeholder(substance_control_legitimacy__prohibition_reading, legal_substance_incumbents, beneficiary,
    institutional, generational, mobile, national).

% Operates court-referred treatment, drug testing, monitoring, and recovery housing, much of it paid through criminal justice budgets and insurers. It receives a steady stream of mandated clients whose entry is decided by courts and probation officers rather than by the clients. Its revenue tracks the volume processed, and it can expand into new service lines as the regime's language shifts from punishment toward health.
narrative_ontology:constraint_stakeholder(substance_control_legitimacy__prohibition_reading, treatment_and_monitoring_industry, beneficiary,
    institutional, generational, mobile, national).

% Bear arrest, confiscation, criminal records, incarceration, and supervision for possession and use. The exit formally offered is abstinence, which dependent users cannot reliably take; they also face an unregulated supply whose potency changes without warning. Access to housing, employment, and medicine is conditioned on the record, and treatment is often reachable only through the court system that prosecutes them.
narrative_ontology:constraint_stakeholder(substance_control_legitimacy__prohibition_reading, people_who_use_substances, payer,
    powerless, biographical, constrained, local).

% Live where enforcement concentrates. Residents are stopped, searched, arrested, and removed at rates far above their share of use, and the resulting records and family disruptions persist across generations. Open-air markets and their violence sit in the same neighborhoods. Neither the enforcement footprint nor the market moves when an individual resident changes their conduct.
narrative_ontology:constraint_stakeholder(substance_control_legitimacy__prohibition_reading, racialized_urban_communities, payer,
    powerless, generational, trapped, regional).

% Carry lost income and caregiving, legal fees, and the cost of visitation. They inherit collateral consequences they did not earn: housing denials, custody challenges, employment screening. They are tied to the person prosecuted and cannot exit the arrangement without leaving the relationship.
narrative_ontology:constraint_stakeholder(substance_control_legitimacy__prohibition_reading, families_of_incarcerated_people, payer,
    powerless, biographical, constrained, regional).

% Depend on controlled medicines and must submit to quotas, pharmacy refusals, urine testing, and prescriber caution driven by enforcement risk. Access is conditional on demonstrating compliance rather than need, and some are pushed toward the illicit market when the legal one closes. They did not choose to be governed by the substance regime, but their medical care is.
narrative_ontology:constraint_stakeholder(substance_control_legitimacy__prohibition_reading, chronic_pain_patients, payer,
    moderate, biographical, constrained, national).

% Run syringe exchange, naloxone distribution, and overdose response. They treat the injuries the regime produces and are frequently barred from supplying equipment or operating consumption sites; their funding is discretionary and their operations can be raided or shut down. They would argue, if seated in the policy process, that much of the harm attributed to substances is manufactured by prohibition. They are not seated.
narrative_ontology:constraint_stakeholder(substance_control_legitimacy__prohibition_reading, harm_reduction_providers, excluded,
    moderate, biographical, constrained, regional).

% Measure prevalence, mortality, incarceration, and the effects of policy variation across jurisdictions. They hold no caseload and collect nothing from the arrangement, but they depend on data released by agencies and on grants. Their results are cited on both sides, and they are positioned to see the whole structure without bearing its costs or sharing its gains.
narrative_ontology:constraint_stakeholder(substance_control_legitimacy__prohibition_reading, public_health_researchers, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(substance_control_legitimacy__prohibition_reading, carceral_enforcement_apparatus).
narrative_ontology:fixing_cost_class(substance_control_legitimacy__prohibition_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Establishes one legal standard for which psychoactive substances may be manufactured, sold, and possessed, and an apparatus that enforces it. It supplies a public account of which commerce is legitimate, a mechanism for restricting sale by age and indication, and a channel for removing adulterated or mislabeled products from the licensed supply.
% TRANSFER_FUNCTION: Moves liberty, money, and labor. Fines, forfeiture, supervision fees, and incarcerated labor flow from the people prosecuted to enforcement, corrections, and their contractors. Price premiums flow from consumers to prohibited suppliers. Market share flows from prohibited sellers to legal incumbents. Mandated clients and their insurance payments flow to the treatment and monitoring industry.
% ABSENT_VOICES: People incarcerated for possession, harm reduction workers barred from supplying sterile equipment or overdose antidotes, pain patients, and residents of the most heavily policed neighborhoods. They would argue that the harm cited to justify the regime is substantially produced by it. They appear in this story only through records, advocacy organizations, and research, not as parties to the policy process.
% DISAPPEARANCE_RATIONALE: If criminal penalties vanished overnight, the enforcement and corrections apparatus would lose a large caseload and a justification for its budget, illicit prices would collapse and the violence organized around them would reorganize, harm reduction and treatment would expand into the space opened, and legal substance industries would face new competition. A regulated retail system would have to be built. The world would rearrange substantially, not stay the same.
% FOUNDING_PROBLEM: Uncontrolled sale of adulterated, addictive substances (opium, morphine, cocaine, alcohol) with no quality standard, no age restriction, and no consumer protection, in a period with almost no treatment capacity.
% FOUNDING_PROBLEM_CORROBORATION: No party inside the benefiting set attests that the founding problem is solved: enforcement agencies attest it remains live, citing rising overdose deaths and potency. Corroboration for the transformed-problem reading comes from outside that set: public health researchers, harm reduction organizations, addiction medicine clinicians, and comparative analysis of jurisdictions that have decriminalized. They attest that the uncontrolled, adulterated supply has worsened under prohibition, that potency rose as interdiction succeeded, and that overdose mortality has not tracked enforcement intensity.
narrative_ontology:disappearance_verdict(substance_control_legitimacy__prohibition_reading, world_rearranges).
narrative_ontology:founding_problem_status(substance_control_legitimacy__prohibition_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(substance_control_legitimacy__prohibition_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(substance_control_legitimacy__prohibition_reading, 'none', 1).
narrative_ontology:epsilon_provenance(substance_control_legitimacy__prohibition_reading, 0.78, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(substance_control_legitimacy__prohibition_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(substance_control_legitimacy__prohibition_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(substance_control_legitimacy__prohibition_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored high (0.78) because the cost to the governed is not marginal: arrest, record, incarceration, family separation, and exposure to an unregulated supply all fall on the same people. Suppression (0.80) is authored as a raw structural property, unscaled by scope: persistence rests on police power, mandatory penalties, and the unavailability of legal supply, not on the governed preferring the arrangement. Theater (0.42) rises across the interval because the protective rationale is increasingly carried by symbolic seizures, press releases, and treatment referrals administered through the courts, while the available substances became more potent and more adulterated. The series runs on one shared grid (1914, 1937, 1971, 1986, 2000, 2024) so every metric is authored at every examined point: 1914 is the tax-and-registration regime; 1937 is the first federal cannabis prohibition; 1971 is the Controlled Substances Act and the war-on-drugs declaration; 1986 is mandatory minimums and the crack-powder disparity; 2000 is the mass-incarceration peak; 2024 shows partial decarceration and state legalization alongside an overdose crisis that has not reduced enforcement. Suppression is authored as a trajectory rather than a constant because enforcement capacity is the dynamic this story traces: it was built up and then partly eroded. accessibility_collapse (0.50) is mid-range because working alternatives are visible in other jurisdictions while the legal barriers at home remain; resistance (0.58) is authored from the advocacy, civil-disobedience, and ballot-initiative record rather than from mass refusal.
 *
 * PERSPECTIVAL GAP:
 *   From the enforcement seat the arrangement is protective: it removes dangerous products and every arrest is a harm prevented. From the user seat the same structure removes the person, creates records that outlast the substance, and pushes the supply toward higher potency and worse adulteration. From the black-market seat it is a price-support system and a barrier to entry. From the legal incumbent seat it is a moat around the licit market. From the harm-reduction seat it is the source of the injuries they treat. These divergences follow from power and exit positions, and the engine computes them from the structural data; this story does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries sit near the beneficiary end: the carceral enforcement apparatus sets and enforces the rules and receives budgets, forfeiture, and labor; legal incumbents, the treatment and monitoring industry, and black-market networks collect without administering. Victims sit near the target end: people who use substances bear the coercive transfer with only the nominally available exit of abstinence; racialized urban communities bear the enforcement footprint with no exit at all; families and pain patients bear collateral costs without a chosen relation to the substance. The excluded harm-reduction providers sit mid-range: they work inside the regime's permission while arguing against it. Researchers are analytical and carry no directionality. The derivation would mislead if the enforcement apparatus were read as a neutral coordinator, since it both sets the rules and collects from them.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate was to suppress an uncontrolled, adulterated supply. A century later the supply is uncontrolled and more potent, and the harms of use are compounded by the harms of prohibition. That alone would suggest the mandate has outlived its function. But the classification should not be settled by the failure of the stated goal: the arrangement also delivers a durable function for its beneficiaries (caseloads, revenue, market protection), which is not the same as delivering the coordination it claims. The founding-problem status is therefore authored contested rather than dead: the problem is transformed, not solved, and the parties disagree about which problem the arrangement now serves. A settled dead-mandate finding would be the evidence of capture; this story does not assert it as settled.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_contest_substance_control,
    'Which reading of the substance_control_legitimacy kernel does the arrangement''s operation actually instantiate?',
    'Compare the structural data of the three readings (victim sets, beneficiary structure, extraction profile) against the observed operation; the reading whose authored structure matches the operation is the one instantiated.',
    'If the operation matches a sibling reading rather than prohibition, the state''s declared authority and its actual authority diverge, and the legitimacy claim is attached to a constraint the state is not running.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_contest_substance_control, conceptual, 'This story is the prohibition reading of a contested kernel; the contest is located in the harm locus and in whether criminal law is a legitimate health instrument.').

omega_variable(
    harm_locus_intrinsic_vs_constructed,
    'Is the harm of substance use intrinsic to the substance, or substantially produced by criminalization (adulteration, black-market violence, criminal records, incarceration)?',
    'Compare harm profiles across jurisdictions with different criminalization intensity, and compare the toxicity of the illicit supply with the licensed one over the same period.',
    'If most of the harm is regime-produced, the moral duty premise points at the regime rather than at the substance, and the victim set shifts from users-as-protected to users-as-governed.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(harm_locus_intrinsic_vs_constructed, empirical, 'Whether the harm that grounds the duty is intrinsic or manufactured.').

omega_variable(
    criminalization_causal_effect,
    'Does criminalization reduce use and harm relative to decriminalization or legal regulation?',
    'Natural experiments from decriminalizing and legalizing jurisdictions, with attention to the overdose-crisis confound and to changes in the illicit supply.',
    'If criminalization does not reduce harm, the coordination function claimed for the arrangement is unsupported and the measured extraction stands without a coordinating return.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(criminalization_causal_effect, empirical, 'Whether the criminalizing means achieves the harm-prevention end.').

omega_variable(
    paternalism_legitimacy,
    'Does a duty to prevent harm to the user authorize coercion when the user''s judgment is impaired by the substance?',
    'Normative analysis of the conditions under which compromised consent justifies paternalistic intervention, and of the least restrictive means available.',
    'If the duty of care does not license criminal coercion, the reading''s authority claim reduces to a preference held by the governing majority rather than a moral duty.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(paternalism_legitimacy, preference, 'Whether the moral-duty premise licenses coercion rather than care.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(substance_control_legitimacy__prohibition_reading, 1914, 2024).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(subs_tr_t1914, substance_control_legitimacy__prohibition_reading, theater_ratio, 1914, 0.12).
narrative_ontology:measurement(subs_tr_t1937, substance_control_legitimacy__prohibition_reading, theater_ratio, 1937, 0.18).
narrative_ontology:measurement(subs_tr_t1971, substance_control_legitimacy__prohibition_reading, theater_ratio, 1971, 0.24).
narrative_ontology:measurement(subs_tr_t1986, substance_control_legitimacy__prohibition_reading, theater_ratio, 1986, 0.32).
narrative_ontology:measurement(subs_tr_t2000, substance_control_legitimacy__prohibition_reading, theater_ratio, 2000, 0.38).
narrative_ontology:measurement(subs_tr_t2024, substance_control_legitimacy__prohibition_reading, theater_ratio, 2024, 0.42).

% Extraction over time
narrative_ontology:measurement(subs_be_t1914, substance_control_legitimacy__prohibition_reading, base_extractiveness, 1914, 0.38).
narrative_ontology:measurement(subs_be_t1937, substance_control_legitimacy__prohibition_reading, base_extractiveness, 1937, 0.46).
narrative_ontology:measurement(subs_be_t1971, substance_control_legitimacy__prohibition_reading, base_extractiveness, 1971, 0.58).
narrative_ontology:measurement(subs_be_t1986, substance_control_legitimacy__prohibition_reading, base_extractiveness, 1986, 0.7).
narrative_ontology:measurement(subs_be_t2000, substance_control_legitimacy__prohibition_reading, base_extractiveness, 2000, 0.76).
narrative_ontology:measurement(subs_be_t2024, substance_control_legitimacy__prohibition_reading, base_extractiveness, 2024, 0.78).

% Suppression requirement over time
narrative_ontology:measurement(subs_su_t1914, substance_control_legitimacy__prohibition_reading, suppression_requirement, 1914, 0.4).
narrative_ontology:measurement(subs_su_t1937, substance_control_legitimacy__prohibition_reading, suppression_requirement, 1937, 0.5).
narrative_ontology:measurement(subs_su_t1971, substance_control_legitimacy__prohibition_reading, suppression_requirement, 1971, 0.62).
narrative_ontology:measurement(subs_su_t1986, substance_control_legitimacy__prohibition_reading, suppression_requirement, 1986, 0.75).
narrative_ontology:measurement(subs_su_t2000, substance_control_legitimacy__prohibition_reading, suppression_requirement, 2000, 0.85).
narrative_ontology:measurement(subs_su_t2024, substance_control_legitimacy__prohibition_reading, suppression_requirement, 2024, 0.8).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(substance_control_legitimacy__prohibition_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(substance_control_legitimacy__prohibition_reading, substance_control_legitimacy__harm_reduction_reading).
narrative_ontology:affects_constraint(substance_control_legitimacy__prohibition_reading, substance_control_legitimacy__legalization_reading).

% DUAL FORMULATION NOTE:
% The substance_control_legitimacy kernel decomposes into three readings, each a separate constraint story with its own epsilon, victim set, and stakeholders. They share the kernel and the referent arrangement but not the classification. This story is the prohibition reading; the sibling readings are linked as separate constraints rather than folded into it.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

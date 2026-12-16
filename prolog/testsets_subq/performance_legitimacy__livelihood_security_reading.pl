% ============================================================================
% CONSTRAINT STORY: performance_legitimacy__livelihood_security_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_performance_legitimacy__livelihood_security_reading, []).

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
 *   constraint_id: performance_legitimacy__livelihood_security_reading
 *   human_readable: Livelihood-Security Performance Legitimacy
 *   domain: political_economy/development_planning/state_capitalism
 *
 * SUMMARY:
 *   This constraint is the livelihood-security reading of performance
 *   legitimacy: the governing authority's claim to rule is justified to the
 *   extent that citizens directly experience improvement in employment,
 *   healthcare, education, and elderly care. The arrangement under contest is
 *   the standing service-delivery and social-insurance system: a fiscal and
 *   administrative machinery that taxes, pools risk, builds hospitals and
 *   schools, staffs elder care, and reports on delivery. The reading directs
 *   priority toward household consumption and redistribution and away from
 *   capital-intensive expansion and local infrastructure spending. Its
 *   coordination is real (risk pooling, merit goods, consumption
 *   stabilization) and its cost displacement is also real (unfunded mandates
 *   on local governments, registration-stratified access for migrant
 *   households, legitimacy accruing at the center).
 *
 * KEY AGENTS:
 *   - central_party_state: agenda-setter and legitimacy collector (institutional/constrained) â sets the delivery standard and evaluates officials against it
 *   - local_governments: delivery administrator and fiscal payer (organized/constrained) â carries the mandate with a shrinking revenue base
 *   - urban_formal_households: beneficiary and secondary payer (moderate/constrained) â experiences the improvement and finances it
 *   - migrant_labor_households: payer and excluded (powerless/trapped) â contributes labor and taxes, receives partial non-portable services
 *   - service_sector_providers: beneficiary (organized/constrained) â receives the fiscal expansion, subject to price and procurement controls
 *   - capital_intensive_industry: payer (powerful/mobile) â loses policy priority and credit access
 *   - older_residents: beneficiary (powerless/trapped) â the sharpest test of the promise, with no exit
 *   - fiscal_policy_analysts: analytical observer (analytical/analytical) â studies solvency and incidence
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(performance_legitimacy__livelihood_security_reading, 0.55).
domain_priors:suppression_score(performance_legitimacy__livelihood_security_reading, 0.5).
domain_priors:theater_ratio(performance_legitimacy__livelihood_security_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(performance_legitimacy__livelihood_security_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(performance_legitimacy__livelihood_security_reading, suppression_requirement, 0.5).
narrative_ontology:constraint_metric(performance_legitimacy__livelihood_security_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(performance_legitimacy__livelihood_security_reading, accessibility_collapse, 0.4).
narrative_ontology:constraint_metric(performance_legitimacy__livelihood_security_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(performance_legitimacy__livelihood_security_reading, tangled_rope).
narrative_ontology:human_readable(performance_legitimacy__livelihood_security_reading, "Livelihood-Security Performance Legitimacy").
narrative_ontology:topic_domain(performance_legitimacy__livelihood_security_reading, "political_economy/development_planning/state_capitalism").

domain_priors:requires_active_enforcement(performance_legitimacy__livelihood_security_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(performance_legitimacy__livelihood_security_reading, '4695d0bb-111b-4d6f-a02f-466728460a73').
narrative_ontology:cs_kernel_codification('4695d0bb-111b-4d6f-a02f-466728460a73', formalized).
narrative_ontology:cs_authority_grounding('4695d0bb-111b-4d6f-a02f-466728460a73', practice).
narrative_ontology:cs_interpretation_layer_present('4695d0bb-111b-4d6f-a02f-466728460a73').
narrative_ontology:cs_reading_relation('4695d0bb-111b-4d6f-a02f-466728460a73', performance_legitimacy__quantitative_growth_reading, influences).
narrative_ontology:cs_reading_relation('4695d0bb-111b-4d6f-a02f-466728460a73', performance_legitimacy__qualitative_development_reading, coexists_with).
narrative_ontology:cs_reading_relation('4695d0bb-111b-4d6f-a02f-466728460a73', performance_legitimacy__techno_nationalist_reading, influences).
narrative_ontology:cs_axiom('4695d0bb-111b-4d6f-a02f-466728460a73', foundational, lived_service_delivery_is_the_legitimacy_standard).
narrative_ontology:cs_axiom_status(lived_service_delivery_is_the_legitimacy_standard, holdable).
narrative_ontology:cs_axiom_grounding('4695d0bb-111b-4d6f-a02f-466728460a73', lived_service_delivery_is_the_legitimacy_standard, empirically_contingent).
narrative_ontology:cs_axiom('4695d0bb-111b-4d6f-a02f-466728460a73', secondary, household_consumption_priority_over_capital_expansion).
narrative_ontology:cs_axiom_status(household_consumption_priority_over_capital_expansion, holdable).
narrative_ontology:cs_axiom_grounding('4695d0bb-111b-4d6f-a02f-466728460a73', household_consumption_priority_over_capital_expansion, instrumental).
narrative_ontology:cs_reference_frame('4695d0bb-111b-4d6f-a02f-466728460a73', household_livelihood_delivery_standard).
narrative_ontology:cs_drift_state('4695d0bb-111b-4d6f-a02f-466728460a73', post_land_finance_fiscal_stress, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('4695d0bb-111b-4d6f-a02f-466728460a73', '').
narrative_ontology:cs_kernel_id(performance_legitimacy__livelihood_security_reading, performance_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(performance_legitimacy__livelihood_security_reading, central_party_state).
narrative_ontology:constraint_beneficiary(performance_legitimacy__livelihood_security_reading, urban_formal_households).
narrative_ontology:constraint_beneficiary(performance_legitimacy__livelihood_security_reading, service_sector_providers).
narrative_ontology:constraint_beneficiary(performance_legitimacy__livelihood_security_reading, older_residents).
narrative_ontology:constraint_victim(performance_legitimacy__livelihood_security_reading, local_governments).
narrative_ontology:constraint_victim(performance_legitimacy__livelihood_security_reading, migrant_labor_households).
narrative_ontology:constraint_victim(performance_legitimacy__livelihood_security_reading, capital_intensive_industry).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(performance_legitimacy__livelihood_security_reading, urban_formal_households).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Proclaims the legitimacy standard, sets service mandates, allocates transfers between regions, and evaluates local officials against delivery targets. It collects legitimacy when households experience improvement and can reweight which performance metric counts as authoritative, but it cannot opt out of needing some legitimacy basis. It does not itself deliver the services.
narrative_ontology:constraint_stakeholder(performance_legitimacy__livelihood_security_reading, central_party_state, agenda_setter,
    institutional, generational, constrained, national).

% Carry the delivery mandate for schools, clinics, elder care, and unemployment support. Their revenue base has shifted away from land sales and infrastructure-linked financing while service obligations and matching requirements have grown. They administer and are also squeezed: unfunded mandates, debt service, and cadre evaluation leave them spending on services while defending their own fiscal position.
narrative_ontology:constraint_stakeholder(performance_legitimacy__livelihood_security_reading, local_governments, payer,
    organized, generational, constrained, regional).
narrative_ontology:stakeholder_secondary_role(performance_legitimacy__livelihood_security_reading, local_governments, agenda_setter).

% Receive urban social insurance, schooling, and hospital access, and experience the improvement the legitimacy claim rests on. They also finance it through taxes, social insurance contributions, and long working hours. They can voice complaints through petitions, consumer pressure, and labor disputes, but cannot opt out of the public systems.
narrative_ontology:constraint_stakeholder(performance_legitimacy__livelihood_security_reading, urban_formal_households, beneficiary,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(performance_legitimacy__livelihood_security_reading, urban_formal_households, payer).

% Build the cities and staff the factories and service jobs, and pay consumption taxes and social insurance contributions, but their access to local schools, hospitals, and pensions remains tied to registration status. Their labor and tax contributions finance services they receive partially and non-portably. They are not in the room when delivery targets are set.
narrative_ontology:constraint_stakeholder(performance_legitimacy__livelihood_security_reading, migrant_labor_households, payer,
    powerless, biographical, trapped, national).
narrative_ontology:stakeholder_secondary_role(performance_legitimacy__livelihood_security_reading, migrant_labor_households, excluded).

% Hospitals, schools, elder-care operators and their staff receive the fiscal expansion the reading directs toward them. Public institutions depend on administrative pricing and budget allocation; private providers depend on licenses and reimbursement rules. They benefit from the expansion and are subject to price controls, procurement, and performance review.
narrative_ontology:constraint_stakeholder(performance_legitimacy__livelihood_security_reading, service_sector_providers, beneficiary,
    organized, biographical, constrained, national).

% Heavy industry, infrastructure contractors, and property developers lose the policy priority and credit access they held when investment expansion was the legitimacy metric. They pay through redirected credit, higher costs, and reduced demand for their output. Their capital can relocate or redeploy, which gives them more exit than households have.
narrative_ontology:constraint_stakeholder(performance_legitimacy__livelihood_security_reading, capital_intensive_industry, payer,
    powerful, biographical, mobile, national).

% Need long-term care, pensions, and medical access, and are the segment on which the reading's promise is most sharply tested. Their pensions differ substantially by sector and registration. They cannot exit: care must come from somewhere, and family capacity is shrinking as the population ages.
narrative_ontology:constraint_stakeholder(performance_legitimacy__livelihood_security_reading, older_residents, beneficiary,
    powerless, biographical, trapped, local).

% Study the fiscal sustainability and distributional incidence of the service expansion using budget data, household surveys, and actuarial projections. They neither collect nor pay; their work is read by the other seats when the arrangement's solvency or effectiveness is contested.
narrative_ontology:constraint_stakeholder(performance_legitimacy__livelihood_security_reading, fiscal_policy_analysts, observer,
    analytical, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(performance_legitimacy__livelihood_security_reading, central_party_state).
narrative_ontology:fixing_cost_class(performance_legitimacy__livelihood_security_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Pools health, pension, unemployment, and long-term-care risk across a large population; supplies merit goods (basic education, primary care, elder care) that households cannot buy efficiently alone; and stabilizes household consumption, which smooths aggregate demand. It also coordinates expectations: citizens can plan around an expected floor of provision.
% TRANSFER_FUNCTION: Moves fiscal resources from taxpayers, industrial capital, and local government land and debt financing toward service-sector budgets and household consumption; and moves deference and legitimacy from citizens toward the governing authority in exchange for delivered welfare.
% ABSENT_VOICES: Migrant households without local registration, who pay in but receive partial and non-portable services; future contributors to the pension pool, who inherit the aging liability and are not present in the room; and independent media, labor organizations, or civil associations, which would contest how delivery is measured and would report failures the official apparatus does not.
% DISAPPEARANCE_RATIONALE: If the livelihood-legitimacy formula vanished overnight, the administrative and fiscal apparatus organized around it would reorganize: social insurance pools, hospital, school, and elder-care provision, cadre evaluation targets, and local budget mandates. Households would face uninsured risk and the governing authority would need a different legitimacy basis. The service institutions are not incidental to the arrangement; they are what it does.
% FOUNDING_PROBLEM: Market transition dismantled work-unit and collective welfare: urban employment security, enterprise-provided pensions, clinics, and schools, and family-based elder support were all reorganized. The arrangement was built to provide social insurance and basic services to a mobile, aging population while keeping the political order stable through delivery rather than through democratic accountability.
% FOUNDING_PROBLEM_CORROBORATION: The governing authority attests the problem remains live and points to expanded coverage and poverty reduction. Independent social-policy researchers, international health and labor organizations, and household survey data attest that coverage has expanded greatly while adequacy, portability, and catastrophic health expenditure gaps persist, and that the arrangement now also serves legitimacy maintenance. Migrant households themselves, when surveyed, report the partial-access experience. No party outside the state apparatus attests that the problem is fully solved.
narrative_ontology:disappearance_verdict(performance_legitimacy__livelihood_security_reading, world_rearranges).
narrative_ontology:founding_problem_status(performance_legitimacy__livelihood_security_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(performance_legitimacy__livelihood_security_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(performance_legitimacy__livelihood_security_reading, 'none', 1).
narrative_ontology:epsilon_provenance(performance_legitimacy__livelihood_security_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(performance_legitimacy__livelihood_security_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(performance_legitimacy__livelihood_security_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(performance_legitimacy__livelihood_security_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The interval runs from the early market-reform welfare build-out (T=0) to the contemporary fiscal-stress period (T=30). Îµ ends at 0.55: the arrangement genuinely delivers services, but a substantial share of what it moves is legitimacy and fiscal burden rather than welfare, and the burden is concentrated on seats with the least voice. Suppression is 0.50 and unscaled: it is administrative control over the delivery narrative (targets, statistics, petition management) plus political closure of alternative legitimacy claims, not coercion over service recipients. Theater is 0.45 because a large share of delivery activity is reporting, inspection, and campaign-style showcase relative to experienced improvement, and it rises over the interval as the measurement apparatus outgrows the fiscal capacity to deliver. accessibility_collapse is 0.40: households retain some exit (private provision, savings, migration, informal care) and other legitimacy grounds remain live alternatives. resistance is 0.55: local governments resist unfunded mandates, industrial capital resists redistribution, and households contest adequacy.
 *
 * PERSPECTIVAL GAP:
 *   From the central seat the same structure reads as successful coordination: services expanded, poverty reduced, stability maintained. From the local-government seat it reads as an unfunded mandate administered under debt pressure. From the migrant-household seat it reads as extraction: contributions paid into a system whose benefits are tied to registration. From the service-sector seat it reads as a demand expansion subject to administrative price control. The engine computes these per-seat divergences from power and exit; the authored claim does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries sit toward the low-d end: the central authority collects legitimacy, service providers collect fiscal expansion, older residents and urban households collect transfers and services. Targets sit toward the high-d end: local governments carry the fiscal cost while administering delivery, migrant households pay in without matched access and have trapped exit, and capital-intensive industry loses priority and credit access. Migrant households sit nearest the full-target end because their exit is registration-locked rather than merely constrained; capital-intensive industry sits lower because its capital is mobile and can redeploy.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether this is a rope with overhead or a snare with a service story. The structural data says neither pure form: the arrangement has a genuine coordination function (risk pooling, merit goods, demand stabilization) AND asymmetric extraction (fiscal displacement, stratified access, legitimacy accrual). That is tangled_rope. The mandatrophy risk is that the legitimacy function outlives the welfare function: if delivery becomes primarily metric management while the fiscal base erodes, the arrangement drifts toward a piton, administered by officials who cannot change it cheaply and paid for by households who cannot exit. The temporal series are the evidence to watch: theater_ratio rising faster than extractiveness would indicate that drift.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_committer_position,
    'This constraint is one reading of the performance_legitimacy kernel; which reading is it, and where does the disagreement with sibling readings sit structurally?',
    'Cross-reading comparison against the sibling constraints in the same kernel family (quantitative_growth_reading, qualitative_development_reading, techno_nationalist_reading): compare beneficiary and victim sets and the metric each reading treats as authoritative.',
    'If the readings are treated as one constraint, Îµ averages across incompatible referents. Read separately, each reading yields its own type: this reading is tangled_rope because it coordinates real service delivery while displacing fiscal cost onto local governments and registration-excluded households.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_committer_position, conceptual, 'Committer-axis record: the kernel, this reading, and where the disagreement is located (which performance metric grounds legitimacy).').

omega_variable(
    delivery_measurement_independence,
    'Can ''tangible improvement citizens directly experience'' be measured independently of the governing authority''s own reporting apparatus?',
    'Compare official service statistics against independent household surveys, non-state health and education outcome data, and out-of-system measures (mortality, catastrophic health expenditure, enrollment by registration status).',
    'If official metrics diverge from independently measured experience, theater_ratio rises and the arrangement''s coordination claim weakens; if they agree, the reading''s delivery is as represented and Îµ falls.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(delivery_measurement_independence, empirical, 'Whether the legitimacy metric is independently measurable or self-reported by the authority it legitimates.').

omega_variable(
    registration_stratification,
    'Does the service expansion coordinate households as a population or stratify access by registration and sector status?',
    'Portability and coverage data for pensions, health reimbursement, and schooling across registration status and employment sector; compare per-capita public service spending for resident versus non-resident households.',
    'If stratified, migrant households are net payers rather than beneficiaries, extractiveness rises, and the arrangement is closer to a snare for that seat; if coverage converges, the coordination reading strengthens.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(registration_stratification, empirical, 'Whether service access is universal or registration-stratified.').

omega_variable(
    fiscal_incidence_of_service_expansion,
    'Who ultimately bears the cost of the service expansion: local government balance sheets, industrial capital, or households?',
    'Local government balance-sheet and debt data, contribution incidence analysis, and household tax and fee burden estimates.',
    'If the cost is concentrated on local governments with limited revenue authority, the arrangement is fiscally unstable and the payer seat moves toward the trapped end; if it is broadly shared, the arrangement is sustainable at lower extractiveness.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(fiscal_incidence_of_service_expansion, empirical, 'Incidence of the fiscal burden financing service delivery.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(performance_legitimacy__livelihood_security_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(perf_tr_t0, performance_legitimacy__livelihood_security_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(perf_tr_t6, performance_legitimacy__livelihood_security_reading, theater_ratio, 6, 0.25).
narrative_ontology:measurement(perf_tr_t12, performance_legitimacy__livelihood_security_reading, theater_ratio, 12, 0.3).
narrative_ontology:measurement(perf_tr_t18, performance_legitimacy__livelihood_security_reading, theater_ratio, 18, 0.35).
narrative_ontology:measurement(perf_tr_t24, performance_legitimacy__livelihood_security_reading, theater_ratio, 24, 0.4).
narrative_ontology:measurement(perf_tr_t30, performance_legitimacy__livelihood_security_reading, theater_ratio, 30, 0.45).

% Extraction over time
narrative_ontology:measurement(perf_be_t0, performance_legitimacy__livelihood_security_reading, base_extractiveness, 0, 0.4).
narrative_ontology:measurement(perf_be_t6, performance_legitimacy__livelihood_security_reading, base_extractiveness, 6, 0.44).
narrative_ontology:measurement(perf_be_t12, performance_legitimacy__livelihood_security_reading, base_extractiveness, 12, 0.47).
narrative_ontology:measurement(perf_be_t18, performance_legitimacy__livelihood_security_reading, base_extractiveness, 18, 0.5).
narrative_ontology:measurement(perf_be_t24, performance_legitimacy__livelihood_security_reading, base_extractiveness, 24, 0.53).
narrative_ontology:measurement(perf_be_t30, performance_legitimacy__livelihood_security_reading, base_extractiveness, 30, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(perf_su_t0, performance_legitimacy__livelihood_security_reading, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(perf_su_t6, performance_legitimacy__livelihood_security_reading, suppression_requirement, 6, 0.36).
narrative_ontology:measurement(perf_su_t12, performance_legitimacy__livelihood_security_reading, suppression_requirement, 12, 0.41).
narrative_ontology:measurement(perf_su_t18, performance_legitimacy__livelihood_security_reading, suppression_requirement, 18, 0.45).
narrative_ontology:measurement(perf_su_t24, performance_legitimacy__livelihood_security_reading, suppression_requirement, 24, 0.48).
narrative_ontology:measurement(perf_su_t30, performance_legitimacy__livelihood_security_reading, suppression_requirement, 30, 0.5).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(performance_legitimacy__livelihood_security_reading, resource_allocation).
narrative_ontology:affects_constraint(performance_legitimacy__livelihood_security_reading, performance_legitimacy__quantitative_growth_reading).
narrative_ontology:affects_constraint(performance_legitimacy__livelihood_security_reading, performance_legitimacy__qualitative_development_reading).
narrative_ontology:affects_constraint(performance_legitimacy__livelihood_security_reading, performance_legitimacy__techno_nationalist_reading).

% DUAL FORMULATION NOTE:
% Performance legitimacy decomposes into four readings of one kernel. This story (livelihood_security_reading) authors Îµ against the standing service-delivery and social-insurance arrangement; the growth reading authors Îµ against the aggregate-growth arrangement, the qualitative-development reading against the transformation-and-efficiency arrangement, and the techno-nationalist reading against the strategic-industry arrangement. The Îµ values differ because each reading instantiates a different constraint with its own referent, beneficiary set, and victim set, not because one constraint is being observed from different angles.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

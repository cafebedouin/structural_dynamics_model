% ============================================================================
% CONSTRAINT STORY: performance_legitimacy__techno_nationalist_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_performance_legitimacy__techno_nationalist_reading, []).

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
 *   constraint_id: performance_legitimacy__techno_nationalist_reading
 *   human_readable: Techno-Nationalist Performance Legitimacy: Strategic Self-Sufficiency as Legitimacy Criterion
 *   domain: political_economy/development_planning/state_capitalism
 *
 * SUMMARY:
 *   Legitimacy in this arrangement is staked on technological
 *   self-sufficiency and great-power status: the state directs credit,
 *   subsidies, procurement, and protected demand into strategic industries,
 *   justifies the direction by national security, and enforces it through
 *   export controls, localization mandates, and supply-chain policy. The
 *   coordination story is real (long-horizon capital-intensive investment,
 *   security externalities, standards), and so is the transfer: designated
 *   sectors and national champions receive concentrated benefits while
 *   households, consumer-sector firms, and private entrepreneurs absorb costs
 *   and foregone alternatives. The constraint is claimed as tangled_rope
 *   because both components are structurally present; the engine may compute
 *   a different seat-level type from the same data.
 *
 * KEY AGENTS:
 *   - central_political_leadership: agenda setter (institutional/constrained) - articulates and adjudicates the legitimacy formula
 *   - strategic_industry_planners: agenda setter (institutional/constrained) - allocate subsidies, credit, and procurement
 *   - national_champions: primary beneficiary (powerful/mobile) - receive directed investment and protection
 *   - defense_adjacent_tech_sectors: primary beneficiary (organized/constrained) - receive procurement and security-driven demand
 *   - consumer_sector_firms: payer (organized/constrained) - bear credit diversion and cost pass-through
 *   - market_oriented_private_entrepreneurs: payer (moderate/constrained) - face credit discrimination and policy uncertainty
 *   - ordinary_households: primary target (powerless/trapped) - bear fiscal and price costs
 *   - foreign_technology_suppliers: excluded (powerful/trapped) - barred from the strategic market
 *   - economic_analysts: analytical observer (analytical/analytical) - assess capability versus rents
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(performance_legitimacy__techno_nationalist_reading, 0.62).
domain_priors:suppression_score(performance_legitimacy__techno_nationalist_reading, 0.58).
domain_priors:theater_ratio(performance_legitimacy__techno_nationalist_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(performance_legitimacy__techno_nationalist_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(performance_legitimacy__techno_nationalist_reading, suppression_requirement, 0.58).
narrative_ontology:constraint_metric(performance_legitimacy__techno_nationalist_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(performance_legitimacy__techno_nationalist_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(performance_legitimacy__techno_nationalist_reading, resistance, 0.5).

% --- Constraint claim ---
narrative_ontology:constraint_claim(performance_legitimacy__techno_nationalist_reading, tangled_rope).
narrative_ontology:human_readable(performance_legitimacy__techno_nationalist_reading, "Techno-Nationalist Performance Legitimacy: Strategic Self-Sufficiency as Legitimacy Criterion").
narrative_ontology:topic_domain(performance_legitimacy__techno_nationalist_reading, "political_economy/development_planning/state_capitalism").

domain_priors:requires_active_enforcement(performance_legitimacy__techno_nationalist_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(performance_legitimacy__techno_nationalist_reading, '3a5464b6-eebe-4148-851b-55be90e237d2').
narrative_ontology:cs_kernel_codification('3a5464b6-eebe-4148-851b-55be90e237d2', implicit).
narrative_ontology:cs_authority_grounding('3a5464b6-eebe-4148-851b-55be90e237d2', lineage).
narrative_ontology:cs_interpretation_layer_present('3a5464b6-eebe-4148-851b-55be90e237d2').
narrative_ontology:cs_reading_relation('3a5464b6-eebe-4148-851b-55be90e237d2', performance_legitimacy__quantitative_growth_reading, coexists_with).
narrative_ontology:cs_reading_relation('3a5464b6-eebe-4148-851b-55be90e237d2', performance_legitimacy__qualitative_development_reading, coexists_with).
narrative_ontology:cs_reading_relation('3a5464b6-eebe-4148-851b-55be90e237d2', performance_legitimacy__livelihood_security_reading, influences).
narrative_ontology:cs_axiom('3a5464b6-eebe-4148-851b-55be90e237d2', foundational, strategic_capability_is_the_legitimacy_metric).
narrative_ontology:cs_axiom_status(strategic_capability_is_the_legitimacy_metric, holdable).
narrative_ontology:cs_axiom_grounding('3a5464b6-eebe-4148-851b-55be90e237d2', strategic_capability_is_the_legitimacy_metric, instrumental).
narrative_ontology:cs_axiom('3a5464b6-eebe-4148-851b-55be90e237d2', foundational, technological_dependence_constitutes_subordination).
narrative_ontology:cs_axiom_status(technological_dependence_constitutes_subordination, holdable).
narrative_ontology:cs_axiom_grounding('3a5464b6-eebe-4148-851b-55be90e237d2', technological_dependence_constitutes_subordination, deontological).
narrative_ontology:cs_axiom('3a5464b6-eebe-4148-851b-55be90e237d2', secondary, global_value_chain_integration_delivers_security).
narrative_ontology:cs_axiom_status(global_value_chain_integration_delivers_security, overridden).
narrative_ontology:cs_axiom_grounding('3a5464b6-eebe-4148-851b-55be90e237d2', global_value_chain_integration_delivers_security, empirically_contingent).
narrative_ontology:cs_reference_frame('3a5464b6-eebe-4148-851b-55be90e237d2', strategic_self_reliance_framework).
narrative_ontology:cs_drift_state('3a5464b6-eebe-4148-851b-55be90e237d2', post_export_control_era, gap(revival_pressure, substantial, true)).
narrative_ontology:cs_created_at('3a5464b6-eebe-4148-851b-55be90e237d2', '').
narrative_ontology:cs_kernel_id(performance_legitimacy__techno_nationalist_reading, performance_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(performance_legitimacy__techno_nationalist_reading, defense_adjacent_tech_sectors).
narrative_ontology:constraint_beneficiary(performance_legitimacy__techno_nationalist_reading, national_champions).
narrative_ontology:constraint_victim(performance_legitimacy__techno_nationalist_reading, consumer_sector_firms).
narrative_ontology:constraint_victim(performance_legitimacy__techno_nationalist_reading, market_oriented_private_entrepreneurs).
narrative_ontology:constraint_victim(performance_legitimacy__techno_nationalist_reading, ordinary_households).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Sets the legitimacy formula that ties the regime's standing to technological self-sufficiency and great-power status. Approves megaprojects and security doctrines and can reallocate fiscal and credit resources across sectors. Abandoning the formula would mean publicly conceding that strategic dependence is acceptable, which is politically costly; staying inside it requires continuous demonstration of progress.
narrative_ontology:constraint_stakeholder(performance_legitimacy__techno_nationalist_reading, central_political_leadership, agenda_setter,
    institutional, generational, constrained, national).

% Translate the doctrine into five-year plans, subsidy catalogues, procurement lists, and local quotas. They adjudicate which sectors count as strategic and which firms qualify for directed credit, land, and tax treatment. Their institutional standing grows with the program's scope, and they are judged by target completion rather than by returns.
narrative_ontology:constraint_stakeholder(performance_legitimacy__techno_nationalist_reading, strategic_industry_planners, agenda_setter,
    institutional, generational, constrained, national).

% Firms and consortia supplying aerospace, semiconductors, AI, communications equipment, and military-adjacent systems. They receive procurement contracts, R&D grants, and protected domestic demand; their revenue depends on the security framing. State procurement is their main market, but that market is large and shielded from foreign competition.
narrative_ontology:constraint_stakeholder(performance_legitimacy__techno_nationalist_reading, defense_adjacent_tech_sectors, beneficiary,
    organized, generational, constrained, national).

% Large state-favored conglomerates in designated industries. They obtain below-market credit, land, and regulatory protection, and their executives sit on planning bodies. Most could operate commercially abroad, but losing strategic designation would remove a substantial subsidy stream. Their gains are concentrated; their losses are socialized through the state balance sheet.
narrative_ontology:constraint_stakeholder(performance_legitimacy__techno_nationalist_reading, national_champions, beneficiary,
    powerful, generational, mobile, global).
narrative_ontology:stakeholder_secondary_role(performance_legitimacy__techno_nationalist_reading, national_champions, agenda_setter).

% Firms outside the designated strategic sectors. They compete for capital that is steered toward champions, absorb higher input and financing costs, and face regulatory favoritism toward designated industries. They can move production but not the policy environment.
narrative_ontology:constraint_stakeholder(performance_legitimacy__techno_nationalist_reading, consumer_sector_firms, payer,
    organized, biographical, constrained, national).

% Owners and managers of private businesses in non-designated sectors. They face credit discrimination, licensing uncertainty, and periodic policy campaigns, and they embody the suppressed alternative of market-driven allocation. A minority can move capital abroad; most cannot.
narrative_ontology:constraint_stakeholder(performance_legitimacy__techno_nationalist_reading, market_oriented_private_entrepreneurs, payer,
    moderate, biographical, constrained, national).

% Workers, savers, and consumers. They bear lower social spending, higher consumer prices, and savings steered into industrial financing, with administratively low deposit rates and household risk concentrated in housing. Their welfare is treated as downstream of strategic strength rather than as the legitimacy metric itself. Exit is effectively unavailable.
narrative_ontology:constraint_stakeholder(performance_legitimacy__techno_nationalist_reading, ordinary_households, payer,
    powerless, biographical, trapped, national).

% Foreign firms in semiconductors, software, and advanced equipment. Domestic procurement rules and localization mandates shut them out of strategic markets, and their own governments' export controls further restrict what they can sell. They would compete if admitted; their exclusion is what self-sufficiency means in practice.
narrative_ontology:constraint_stakeholder(performance_legitimacy__techno_nationalist_reading, foreign_technology_suppliers, excluded,
    powerful, biographical, trapped, global).

% Economists, rating agencies, and academic researchers. They assess returns on capital, overcapacity, and whether the security externality justifies the cost. They have no allocative authority but shape the evidentiary record that the other seats cite.
narrative_ontology:constraint_stakeholder(performance_legitimacy__techno_nationalist_reading, economic_analysts, observer,
    analytical, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(performance_legitimacy__techno_nationalist_reading, national_champions).
narrative_ontology:fixing_cost_class(performance_legitimacy__techno_nationalist_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Coordinates capital-intensive, long-horizon investment that fragmented private actors undersupply: semiconductor fabrication, aerospace, industrial software, power equipment, and defense R&D. It also internalizes security externalities from supply-chain chokepoints and sets technical standards across a large industrial system.
% TRANSFER_FUNCTION: Moves fiscal revenue, cheap credit, land, skilled labor, and market access from households, consumer-sector firms, and private entrepreneurs to strategic industries, national champions, and defense-adjacent firms; transfers downside risk in the other direction, from those firms to the state balance sheet and to households.
% ABSENT_VOICES: Consumer-sector firms, private entrepreneurs, ordinary households, and foreign suppliers would contest the allocation if seated: they bear the costs and would argue for social spending, market allocation, or open trade. Foreign suppliers are excluded by design; domestic payers are excluded by the structure of the policy process, which consults designated industries and planners.
% DISAPPEARANCE_RATIONALE: If the doctrine and its enforcement vanished overnight, directed credit and procurement would reprice, champions would face market discipline, households would gain fiscal space and cheaper consumer goods, and the security rationale would have to be reconstituted on other grounds. The industrial structure, not just the rhetoric, is built around the constraint.
% FOUNDING_PROBLEM: Technology dependence and supply-chain vulnerability: after decades as an importer of capital goods, components, and industrial software, the state faced chokepoints that other powers could leverage, plus the classic underinvestment problem in long-horizon R&D.
% FOUNDING_PROBLEM_CORROBORATION: Independent economists and foreign export-control filings corroborate that dependence was real (the controls target the chokepoints the doctrine names). The claim that the problem is still live is attested by the leadership and by defense analysts outside the beneficiary firms; consumer-sector associations and macroeconomic analysts attest that the arrangement has shifted from closing the gap toward sustaining rents and overcapacity, which is why the status is contested.
narrative_ontology:disappearance_verdict(performance_legitimacy__techno_nationalist_reading, world_rearranges).
narrative_ontology:founding_problem_status(performance_legitimacy__techno_nationalist_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(performance_legitimacy__techno_nationalist_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(performance_legitimacy__techno_nationalist_reading, 'none', 1).
narrative_ontology:epsilon_provenance(performance_legitimacy__techno_nationalist_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(performance_legitimacy__techno_nationalist_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(performance_legitimacy__techno_nationalist_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(performance_legitimacy__techno_nationalist_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is high and rising (0.30 to 0.62) because the program converts fiscal and credit capacity into directed investment whose returns accrue to designated sectors while costs diffuse to households and non-designated firms. Suppression (0.58) is carried by export controls, licensing, procurement rules, and capital steering rather than by open coercion; it is real but not total, since a large private economy persists. Theater (0.45) is substantial: target announcements, localization metrics, and breakthrough declarations often outrun measured capability, and overcapacity in some designated sectors indicates that political output targets, not demand, drive production. The measurements run on a single shared grid (0, 5, 10, 15, 20, 25, 30) so each metric is authored at every examined point; the interval is the maturation of the program from an import-substitution posture to an explicit security doctrine.
 *
 * PERSPECTIVAL GAP:
 *   From the planners' and champions' seats the arrangement is a coordinated national project with real externalities: credit is cheap, demand is protected, and the security rationale is credible. From the household and consumer-firm seats the same arrangement is a transfer: savings are steered into industrial finance, consumer prices and social spending absorb the cost, and the security benefit is speculative. The engine should compute these seats differently from the same structural data; the claimed type does not adjudicate the gap.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries (defense-adjacent tech sectors, national champions) receive directed credit, procurement, and protection, so they sit near the beneficiary end (low d), with champions nearest it because their exit options are the best. Victims (consumer-sector firms, private entrepreneurs, households) pay through higher costs, credit discrimination, and foregone alternatives, with households trapped and therefore nearest the full-target end. Foreign suppliers are excluded rather than governed: export-control regimes abroad also constrain them, so their exit is trapped, but they are not payers of this constraint in the same sense. The planners sit with the agenda setters: they administer the allocation and their institutional standing depends on its expansion.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem (technology dependence) is contested rather than dead: dependence in some chokepoints is documented and was exploited by export controls, while capability in electric vehicles, batteries, and solar is now export-grade. The risk of mislabeling is symmetric: reading the program as pure coordination would ignore the rent and consumer-cost components, while reading it as pure extraction would ignore the genuine security and long-horizon investment problems it addresses. The R5 mismatch test is the relevant guard: if the founding problem were judged dead while the arrangement persisted and the world would rearrange on its disappearance, that would flag capture. Here status is contested, so the flag should not fire, but the omega on self-sufficiency measurement records why the verdict could flip under a different measure.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Which performance metric does the regime''s legitimacy actually rest on, and is the techno-nationalist reading a specification of the shared performance-legitimacy kernel or a competing kernel?',
    'Compare the structural deltas of the declared readings: if they differ only in the metric of delivery while sharing the delivery-to-legitimacy link, they are readings of one kernel; if one denies that delivery grounds legitimacy at all, it is a different kernel.',
    'If the readings are specifications of one kernel, legitimacy drift in one propagates to the others; if they are separate kernels, each can fail independently.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'This constraint instantiates the techno-nationalist reading of the performance-legitimacy kernel; the omega records where that reading sits relative to its siblings.').

omega_variable(
    coordination_extraction_boundary,
    'How much of the directed investment corrects a genuine coordination failure in long-horizon, security-relevant technology, and how much transfers rents to designated champions?',
    'Firm-level returns on invested capital, total factor productivity of designated sectors versus matched non-designated sectors, and the spread between directed credit rates and market rates.',
    'If mostly coordination, the constraint sits near rope; if mostly rents, it sits near snare. The tangled_rope claim depends on both components being substantial.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(coordination_extraction_boundary, empirical, 'Separating the genuine security and long-horizon coordination function from rent transfer to champions.').

omega_variable(
    security_externality_valuation,
    'How large is the security externality that would justify departing from market allocation, and who bears the cost of valuing it?',
    'Counterfactual vulnerability analysis (what coercion would dependence enable), compared with the fiscal and consumer cost of the program.',
    'A high externality would make much of the measured extraction a coordination cost; a low externality would leave it as extraction. The choice is partly a value judgment, not only an empirical one.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(security_externality_valuation, preference, 'The security premium is a normative valuation as much as an empirical magnitude.').

omega_variable(
    self_sufficiency_measurement,
    'Is self-sufficiency measured by import share, patent and publication counts, or demonstrated capability under embargo?',
    'Track the same designated sectors under each measure across the interval; divergence identifies which measure the legitimacy claim actually rides on.',
    'Different measures yield different verdicts on whether the founding problem is live or dead, and therefore on whether the arrangement is transitional support or an inertial institution.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(self_sufficiency_measurement, empirical, 'The self-sufficiency criterion is under-specified, so the same program can be scored as success or failure.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(performance_legitimacy__techno_nationalist_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(perf_tr_t0, performance_legitimacy__techno_nationalist_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(perf_tr_t5, performance_legitimacy__techno_nationalist_reading, theater_ratio, 5, 0.24).
narrative_ontology:measurement(perf_tr_t10, performance_legitimacy__techno_nationalist_reading, theater_ratio, 10, 0.28).
narrative_ontology:measurement(perf_tr_t15, performance_legitimacy__techno_nationalist_reading, theater_ratio, 15, 0.33).
narrative_ontology:measurement(perf_tr_t20, performance_legitimacy__techno_nationalist_reading, theater_ratio, 20, 0.37).
narrative_ontology:measurement(perf_tr_t25, performance_legitimacy__techno_nationalist_reading, theater_ratio, 25, 0.41).
narrative_ontology:measurement(perf_tr_t30, performance_legitimacy__techno_nationalist_reading, theater_ratio, 30, 0.45).

% Extraction over time
narrative_ontology:measurement(perf_be_t0, performance_legitimacy__techno_nationalist_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(perf_be_t5, performance_legitimacy__techno_nationalist_reading, base_extractiveness, 5, 0.36).
narrative_ontology:measurement(perf_be_t10, performance_legitimacy__techno_nationalist_reading, base_extractiveness, 10, 0.42).
narrative_ontology:measurement(perf_be_t15, performance_legitimacy__techno_nationalist_reading, base_extractiveness, 15, 0.48).
narrative_ontology:measurement(perf_be_t20, performance_legitimacy__techno_nationalist_reading, base_extractiveness, 20, 0.53).
narrative_ontology:measurement(perf_be_t25, performance_legitimacy__techno_nationalist_reading, base_extractiveness, 25, 0.58).
narrative_ontology:measurement(perf_be_t30, performance_legitimacy__techno_nationalist_reading, base_extractiveness, 30, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(perf_su_t0, performance_legitimacy__techno_nationalist_reading, suppression_requirement, 0, 0.25).
narrative_ontology:measurement(perf_su_t5, performance_legitimacy__techno_nationalist_reading, suppression_requirement, 5, 0.3).
narrative_ontology:measurement(perf_su_t10, performance_legitimacy__techno_nationalist_reading, suppression_requirement, 10, 0.34).
narrative_ontology:measurement(perf_su_t15, performance_legitimacy__techno_nationalist_reading, suppression_requirement, 15, 0.4).
narrative_ontology:measurement(perf_su_t20, performance_legitimacy__techno_nationalist_reading, suppression_requirement, 20, 0.46).
narrative_ontology:measurement(perf_su_t25, performance_legitimacy__techno_nationalist_reading, suppression_requirement, 25, 0.52).
narrative_ontology:measurement(perf_su_t30, performance_legitimacy__techno_nationalist_reading, suppression_requirement, 30, 0.58).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(performance_legitimacy__techno_nationalist_reading, resource_allocation).
narrative_ontology:affects_constraint(performance_legitimacy__techno_nationalist_reading, performance_legitimacy__quantitative_growth_reading).
narrative_ontology:affects_constraint(performance_legitimacy__techno_nationalist_reading, performance_legitimacy__qualitative_development_reading).
narrative_ontology:affects_constraint(performance_legitimacy__techno_nationalist_reading, performance_legitimacy__livelihood_security_reading).

% DUAL FORMULATION NOTE:
% Kernel decomposition: performance_legitimacy is one commitment read four ways. This story is the techno-nationalist reading; the sibling readings instantiate different delivery metrics over the same kernel. Edges record structural influence within the kernel family: this reading's resource claims pressure the livelihood reading, and its innovation agenda recasts the qualitative reading's criteria.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

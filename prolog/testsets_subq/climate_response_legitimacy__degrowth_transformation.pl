% ============================================================================
% CONSTRAINT STORY: climate_response_legitimacy__degrowth_transformation
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_climate_response_legitimacy__degrowth_transformation, []).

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
 *   constraint_id: climate_response_legitimacy__degrowth_transformation
 *   human_readable: Growth-Imperative Climate Response Regime
 *   domain: climate policy/political economy/intergenerational ethics
 *
 * SUMMARY:
 *   A story about the growth-imperative framing of climate response in
 *   wealthy nations. The constraint under assessment is the standing
 *   arrangement: growth-oriented fiscal and monetary policy, market
 *   provisioning, and incremental climate policy. A coalition argues that
 *   legitimate response requires dismantling the growth imperative through
 *   universal basic services, working-time reduction, and democratic firm
 *   ownership; that coalition is a seat in the story, not the arrangement
 *   being measured. Extractiveness is assessed for the standing arrangement
 *   as its critics see it, not for the alternative they would put in place.
 *   The arrangement genuinely coordinates provisioning while externalizing
 *   climate costs onto future generations and vulnerable regions and
 *   disciplining labor through growth dependence.
 *
 * KEY AGENTS:
 *   - - growth_oriented_treasuries_and_central_banks: agenda setter (institutional/constrained), administers growth targets and fiscal capacity.
 *   - - incumbent_fossil_and_finance_capital: beneficiary (powerful/mobile), collects returns from continued throughput.
 *   - - affluent_consumers_in_wealthy_nations: beneficiary and cost bearer (organized/constrained), the demand side.
 *   - - waged_workers_in_wealthy_nations: cost bearer (moderate/constrained), dependent on growth-sector employment.
 *   - - future_generations: cost bearer (powerless/trapped), no seat in decisions.
 *   - - climate_vulnerable_global_south_populations: cost bearer (powerless/trapped), facing impacts from emissions they did not produce.
 *   - - degrowth_and_democratic_ownership_coalition: excluded from fiscal decisions (moderate/constrained), advancing the transformation.
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(climate_response_legitimacy__degrowth_transformation, 0.72).
domain_priors:suppression_score(climate_response_legitimacy__degrowth_transformation, 0.66).
domain_priors:theater_ratio(climate_response_legitimacy__degrowth_transformation, 0.55).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(climate_response_legitimacy__degrowth_transformation, extractiveness, 0.72).
narrative_ontology:constraint_metric(climate_response_legitimacy__degrowth_transformation, suppression_requirement, 0.66).
narrative_ontology:constraint_metric(climate_response_legitimacy__degrowth_transformation, theater_ratio, 0.55).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(climate_response_legitimacy__degrowth_transformation, accessibility_collapse, 0.62).
narrative_ontology:constraint_metric(climate_response_legitimacy__degrowth_transformation, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(climate_response_legitimacy__degrowth_transformation, tangled_rope).
narrative_ontology:human_readable(climate_response_legitimacy__degrowth_transformation, "Growth-Imperative Climate Response Regime").
narrative_ontology:topic_domain(climate_response_legitimacy__degrowth_transformation, "climate policy/political economy/intergenerational ethics").

domain_priors:requires_active_enforcement(climate_response_legitimacy__degrowth_transformation).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(climate_response_legitimacy__degrowth_transformation, 'f56a4cec-7270-487a-a479-fd469f252410').
narrative_ontology:cs_kernel_codification('f56a4cec-7270-487a-a479-fd469f252410', distributed).
narrative_ontology:cs_authority_grounding('f56a4cec-7270-487a-a479-fd469f252410', distributed).
narrative_ontology:cs_reading_relation('f56a4cec-7270-487a-a479-fd469f252410', climate_response_legitimacy__mitigation_priority, forecloses).
narrative_ontology:cs_reading_relation('f56a4cec-7270-487a-a479-fd469f252410', climate_response_legitimacy__adaptation_priority, coexists_with).
narrative_ontology:cs_axiom('f56a4cec-7270-487a-a479-fd469f252410', foundational, growth_imperative_must_be_dismantled).
narrative_ontology:cs_axiom_status(growth_imperative_must_be_dismantled, holdable).
narrative_ontology:cs_axiom_grounding('f56a4cec-7270-487a-a479-fd469f252410', growth_imperative_must_be_dismantled, instrumental).
narrative_ontology:cs_axiom('f56a4cec-7270-487a-a479-fd469f252410', secondary, universal_basic_services_are_climate_infrastructure).
narrative_ontology:cs_axiom_status(universal_basic_services_are_climate_infrastructure, holdable).
narrative_ontology:cs_axiom_grounding('f56a4cec-7270-487a-a479-fd469f252410', universal_basic_services_are_climate_infrastructure, deontological).
narrative_ontology:cs_reference_frame('f56a4cec-7270-487a-a479-fd469f252410', sufficiency_within_biophysical_limits).
narrative_ontology:cs_drift_state('f56a4cec-7270-487a-a479-fd469f252410', contemporary_growth_consensus, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('f56a4cec-7270-487a-a479-fd469f252410', '').
narrative_ontology:cs_kernel_id(climate_response_legitimacy__degrowth_transformation, climate_response_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(climate_response_legitimacy__degrowth_transformation, incumbent_fossil_and_finance_capital).
narrative_ontology:constraint_beneficiary(climate_response_legitimacy__degrowth_transformation, affluent_consumers_in_wealthy_nations).
narrative_ontology:constraint_victim(climate_response_legitimacy__degrowth_transformation, future_generations).
narrative_ontology:constraint_victim(climate_response_legitimacy__degrowth_transformation, climate_vulnerable_global_south_populations).
narrative_ontology:constraint_victim(climate_response_legitimacy__degrowth_transformation, waged_workers_in_wealthy_nations).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(climate_response_legitimacy__degrowth_transformation, waged_workers_in_wealthy_nations).
narrative_ontology:constraint_victim(climate_response_legitimacy__degrowth_transformation, affluent_consumers_in_wealthy_nations).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Sets fiscal and monetary policy with GDP growth and employment as the central targets, and scores climate measures partly by their effect on growth and fiscal capacity. Administers the arrangement without collecting its returns. Its own room to maneuver is bounded by bond markets, pension liabilities, and electoral accountability; it could change the policy target, but the cost of doing so falls on the institutions it runs.
narrative_ontology:constraint_stakeholder(climate_response_legitimacy__degrowth_transformation, growth_oriented_treasuries_and_central_banks, agenda_setter,
    institutional, generational, constrained, national).

% Holds fossil assets and financial claims whose value depends on continued throughput growth. Receives returns from cheap energy, expanding asset values, and the political access that accompanies them. Capital can move across jurisdictions, so its exit is far easier than labor's or future generations'.
narrative_ontology:constraint_stakeholder(climate_response_legitimacy__degrowth_transformation, incumbent_fossil_and_finance_capital, beneficiary,
    powerful, biographical, mobile, global).

% Households with high per-capita consumption and asset holdings. They get employment, cheap energy, and portfolio gains from growth, and their demand is the demand side of the arrangement. A transformation would reduce their income and change consumption norms, though their options remain far wider than those of vulnerable regions or future generations.
narrative_ontology:constraint_stakeholder(climate_response_legitimacy__degrowth_transformation, affluent_consumers_in_wealthy_nations, beneficiary,
    organized, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(climate_response_legitimacy__degrowth_transformation, affluent_consumers_in_wealthy_nations, payer).

% Depend on wage employment in growth-dependent sectors for income, pensions, and social insurance. They carry the discipline of labor-market pressure and precariousness now, and the transition's income reduction and structural change would land on them first, while the climate benefits accrue mostly to people not yet born. Leaving the arrangement is possible only by leaving the labor market.
narrative_ontology:constraint_stakeholder(climate_response_legitimacy__degrowth_transformation, waged_workers_in_wealthy_nations, payer,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(climate_response_legitimacy__degrowth_transformation, waged_workers_in_wealthy_nations, beneficiary).

% Not present in any decision. They inherit the climate consequences of the throughput this arrangement generates, cannot exit or negotiate, and have no seat in the institutions that set policy. Their welfare is the stake of the legitimacy question, but they can neither consent nor object.
narrative_ontology:constraint_stakeholder(climate_response_legitimacy__degrowth_transformation, future_generations, payer,
    powerless, generational, trapped, universal).

% Bear climate impacts from emissions generated largely in wealthy nations, with fewer resources to adapt. They have little voice in the policy process and cannot leave the affected regions. Their own emissions are small relative to the harm they face.
narrative_ontology:constraint_stakeholder(climate_response_legitimacy__degrowth_transformation, climate_vulnerable_global_south_populations, payer,
    powerless, generational, trapped, global).

% Scholars, movements, cooperatives, and some unions arguing for universal basic services, shorter working time, and democratic firm ownership. They take part in public debate but are marginal in fiscal decision-making. They argue that legitimacy requires transforming the growth imperative rather than pricing around it, and their proposals are the transformation program this story advances.
narrative_ontology:constraint_stakeholder(climate_response_legitimacy__degrowth_transformation, degrowth_and_democratic_ownership_coalition, excluded,
    moderate, biographical, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(climate_response_legitimacy__degrowth_transformation, incumbent_fossil_and_finance_capital).
narrative_ontology:fixing_cost_class(climate_response_legitimacy__degrowth_transformation, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Coordinates large-scale provisioning: prices allocate capital and labor, monetary and fiscal policy stabilize demand and employment, firms organize production, and income is distributed through wages and transfers. The problem solved is real regardless of how gains are distributed: who produces what, how investment is financed, and how people are employed and provided for.
% TRANSFER_FUNCTION: Moves biophysical throughput and a stable climate into current consumption, wages, and asset returns; shifts the resulting climate costs onto future generations and vulnerable regions; and disciplines labor through dependence on continued growth.
% ABSENT_VOICES: Future generations and climate-vulnerable Global South populations are not present in the decisions; nonhuman species have no seat at all; the degrowth coalition is present but marginal. The absent voices would argue that the legitimacy criterion should be sufficiency and intergenerational justice rather than aggregate growth.
% DISAPPEARANCE_RATIONALE: Investment, pensions, employment, and asset values are organized around growth; if the imperative vanished overnight, fiscal policy, labor markets, and firm governance would reorganize substantially. Provisioning would continue through other institutions, but the current arrangements depend on it.
% FOUNDING_PROBLEM: Post-war reconstruction and depression avoidance: how to coordinate investment, maintain employment, and raise living standards without mass unemployment or political instability.
% FOUNDING_PROBLEM_CORROBORATION: Economic historians attest the founding problem and the postwar institutions built around it. Whether it remains live is attested mainly by the institutions that administer the arrangement and by incumbent capital. Outside that set, ecological economists and climate assessments document that material needs in wealthy nations are largely met while throughput keeps rising, and that the arrangement now generates a problem it claims to manage.
narrative_ontology:disappearance_verdict(climate_response_legitimacy__degrowth_transformation, world_rearranges).
narrative_ontology:founding_problem_status(climate_response_legitimacy__degrowth_transformation, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(climate_response_legitimacy__degrowth_transformation, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(climate_response_legitimacy__degrowth_transformation, 'none', 1).
narrative_ontology:epsilon_provenance(climate_response_legitimacy__degrowth_transformation, 0.72, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(climate_response_legitimacy__degrowth_transformation_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(climate_response_legitimacy__degrowth_transformation, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(climate_response_legitimacy__degrowth_transformation_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Base extractiveness is 0.72 rather than higher because the arrangement does provision material needs across wealthy nations; it is not pure extraction. It is not lower because climate costs are externalized onto parties with no exit and because labor is disciplined by dependence on growth. Suppression is 0.66: alternatives are not banned but are institutionally filtered through fiscal scoring, pension models, debt dynamics, and a policy consensus that treats growth as the baseline. Theater is 0.55: pledges and net-zero targets multiply while throughput keeps rising. Accessibility collapse is 0.62: once the growth imperative is understood as a policy choice, non-growth alternatives still appear infeasible inside existing institutional models. Resistance is 0.45: movements, litigation, and strikes resist, but with limited structural power. The three measurement series share one time grid (0, 6, 12, 18, 24, 30): extractiveness rises as externalities accumulate, theater rises as pledges proliferate without emissions falling, and suppression requirement rises modestly as fiscal rules and labor-market discipline tighten. Values are judgments about the arrangement's operation, not instrument readings.
 *
 * PERSPECTIVAL GAP:
 *   From the treasury seat the arrangement is coordination: it stabilizes demand, funds pensions and public goods, and prevents depression; contraction looks like a risk to the people it protects. From the future-generations seat the same arrangement is a transfer of climate risk with no compensating option. From the waged-worker seat it is both: the source of income and the discipline that makes exit costly. From the capital seat it is a favorable structure that is easy to leave. The engine computes these divergences from the structural data; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   The two beneficiary groups sit at the low-d end: capital collects returns and can move jurisdictions; affluent households collect consumption and cheap energy. Future generations and vulnerable Global South populations sit at the high-d end: they bear costs with trapped exit and no voice. Waged workers are near the target end but not at it: they receive wages and services while bearing transition risk, and their constrained exit keeps d high. The treasuries set the agenda but do not collect: their constrained exit and accountability put them nearer the middle. The degrowth coalition is outside decision-making rather than served by the arrangement, so its proposals do not flow to it as benefits.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem is contested rather than dead: the coordination function is real, but the arrangement now produces the climate problem it claims to manage. Classifying it as tangled rope keeps both facts: the coordination is not a cover story, and the extraction is not the whole. If the founding problem were established as dead while the arrangement persisted, the mismatch consumer would flag capture drift; contested is the honest status because incumbents and their critics attest differently.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    reading_contest_location,
    'This story is the degrowth_transformation reading of the climate_response_legitimacy kernel; is the disagreement with its sibling readings primarily empirical (decoupling rates, transition costs, adaptation needs) or normative (what legitimacy requires and whose welfare counts)?',
    'Compare the structural data each reading authors: if the readings differ mainly in extractiveness and in who bears costs, the contest is empirical and could converge under evidence; if they differ in the legitimacy criterion itself, they are distinct constraints with stable, different epsilon values.',
    'If empirical, evidence on decoupling and transition costs could move this reading toward its siblings; if normative, the readings remain separate constraints and this reading''s classification is stable regardless of the others.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(reading_contest_location, conceptual, 'Where the disagreement among climate-response readings is located.').

omega_variable(
    transition_cost_incidence,
    'Do the income reductions and structural changes of a degrowth transition fall on the same households that already bear the standing arrangement''s costs, or on a different set?',
    'Distributional modeling of universal basic services, working-time reduction, and democratic ownership: who pays, who receives, and over what horizon.',
    'If transition costs concentrate on waged workers while benefits are deferred to future generations, the transformation would itself carry an extractive profile and the reading''s beneficiary structure would invert for the current generation.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(transition_cost_incidence, empirical, 'Incidence of the degrowth transition''s costs.').

omega_variable(
    feasibility_barrier_interpretation,
    'Is the political feasibility barrier evidence that the transformation is illegitimate, or evidence that the standing arrangement''s suppression is effective?',
    'Compare stated policy preferences in surveys with implemented policy, and examine whether feasibility assessments assume the growth imperative''s continuation in their baselines.',
    'If the barrier reflects suppression rather than absence of support, the standing arrangement''s suppression metric should be read higher; if it reflects genuine opposition, this reading''s legitimacy claim is weakened.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(feasibility_barrier_interpretation, conceptual, 'How to interpret the political feasibility barrier.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(climate_response_legitimacy__degrowth_transformation, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(clim_tr_t0, climate_response_legitimacy__degrowth_transformation, theater_ratio, 0, 0.28).
narrative_ontology:measurement(clim_tr_t6, climate_response_legitimacy__degrowth_transformation, theater_ratio, 6, 0.34).
narrative_ontology:measurement(clim_tr_t12, climate_response_legitimacy__degrowth_transformation, theater_ratio, 12, 0.4).
narrative_ontology:measurement(clim_tr_t18, climate_response_legitimacy__degrowth_transformation, theater_ratio, 18, 0.46).
narrative_ontology:measurement(clim_tr_t24, climate_response_legitimacy__degrowth_transformation, theater_ratio, 24, 0.51).
narrative_ontology:measurement(clim_tr_t30, climate_response_legitimacy__degrowth_transformation, theater_ratio, 30, 0.55).

% Extraction over time
narrative_ontology:measurement(clim_be_t0, climate_response_legitimacy__degrowth_transformation, base_extractiveness, 0, 0.58).
narrative_ontology:measurement(clim_be_t6, climate_response_legitimacy__degrowth_transformation, base_extractiveness, 6, 0.62).
narrative_ontology:measurement(clim_be_t12, climate_response_legitimacy__degrowth_transformation, base_extractiveness, 12, 0.66).
narrative_ontology:measurement(clim_be_t18, climate_response_legitimacy__degrowth_transformation, base_extractiveness, 18, 0.69).
narrative_ontology:measurement(clim_be_t24, climate_response_legitimacy__degrowth_transformation, base_extractiveness, 24, 0.71).
narrative_ontology:measurement(clim_be_t30, climate_response_legitimacy__degrowth_transformation, base_extractiveness, 30, 0.72).

% Suppression requirement over time
narrative_ontology:measurement(clim_su_t0, climate_response_legitimacy__degrowth_transformation, suppression_requirement, 0, 0.54).
narrative_ontology:measurement(clim_su_t6, climate_response_legitimacy__degrowth_transformation, suppression_requirement, 6, 0.57).
narrative_ontology:measurement(clim_su_t12, climate_response_legitimacy__degrowth_transformation, suppression_requirement, 12, 0.6).
narrative_ontology:measurement(clim_su_t18, climate_response_legitimacy__degrowth_transformation, suppression_requirement, 18, 0.63).
narrative_ontology:measurement(clim_su_t24, climate_response_legitimacy__degrowth_transformation, suppression_requirement, 24, 0.65).
narrative_ontology:measurement(clim_su_t30, climate_response_legitimacy__degrowth_transformation, suppression_requirement, 30, 0.66).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(climate_response_legitimacy__degrowth_transformation, resource_allocation).

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

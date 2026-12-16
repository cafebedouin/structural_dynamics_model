% ============================================================================
% CONSTRAINT STORY: climate_harm_prevention__mitigation_priority
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_climate_harm_prevention__mitigation_priority, []).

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
 *   constraint_id: climate_harm_prevention__mitigation_priority
 *   human_readable: Mitigation-Priority Climate Harm Prevention (Growth-Compatible Decarbonization)
 *   domain: climate_policy/political_economy/intergenerational_ethics
 *
 * SUMMARY:
 *   This is one reading of the climate_harm_prevention kernel: the
 *   mitigation_priority reading, which holds that legitimate climate response
 *   means reducing emissions to prevent future harm, through technological
 *   transition, inside a continuing growth economy. The sibling readings are
 *   adaptation_priority (mitigation is politically and economically
 *   infeasible, so build near-term resilience and accept a higher warming
 *   path) and degrowth_reading (mitigation within growth is physically and
 *   politically impossible, so the Global North must contract in a planned
 *   way). All three readings share the same referent, the standing
 *   arrangement under contest, which is the mitigation-priority policy regime
 *   as it actually operates: carbon pricing, standards, deployment subsidies,
 *   pledges and stocktakes. Their epsilon values differ anyway, because each
 *   reading assesses that same arrangement by its own lights. From this
 *   reading's seat, the arrangement is a genuine coordination structure that
 *   delivers real abatement while distributing its costs onto present payers
 *   and its benefits onto absent ones; I author epsilon at 0.50. An
 *   adaptation-first reading of the same regime would likely author lower
 *   extraction, since it sees the mitigation apparatus diverting resources
 *   from the harm already occurring. A degrowth reading would likely author
 *   higher extraction, since it sees the same apparatus as protecting the
 *   growth coalition while delivering too little abatement. Same referent,
 *   different readings, different epsilon: that is decomposition by reading,
 *   not a measurement dispute.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(climate_harm_prevention__mitigation_priority, 0.5).
domain_priors:suppression_score(climate_harm_prevention__mitigation_priority, 0.4).
domain_priors:theater_ratio(climate_harm_prevention__mitigation_priority, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(climate_harm_prevention__mitigation_priority, extractiveness, 0.5).
narrative_ontology:constraint_metric(climate_harm_prevention__mitigation_priority, suppression_requirement, 0.4).
narrative_ontology:constraint_metric(climate_harm_prevention__mitigation_priority, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(climate_harm_prevention__mitigation_priority, accessibility_collapse, 0.35).
narrative_ontology:constraint_metric(climate_harm_prevention__mitigation_priority, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(climate_harm_prevention__mitigation_priority, tangled_rope).
narrative_ontology:human_readable(climate_harm_prevention__mitigation_priority, "Mitigation-Priority Climate Harm Prevention (Growth-Compatible Decarbonization)").
narrative_ontology:topic_domain(climate_harm_prevention__mitigation_priority, "climate_policy/political_economy/intergenerational_ethics").

domain_priors:requires_active_enforcement(climate_harm_prevention__mitigation_priority).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(climate_harm_prevention__mitigation_priority, '4ee5e4ea-a2ba-4268-8f11-af2c370d265b').
narrative_ontology:cs_kernel_codification('4ee5e4ea-a2ba-4268-8f11-af2c370d265b', distributed).
narrative_ontology:cs_authority_grounding('4ee5e4ea-a2ba-4268-8f11-af2c370d265b', distributed).
narrative_ontology:cs_reading_relation('4ee5e4ea-a2ba-4268-8f11-af2c370d265b', climate_harm_prevention__adaptation_priority, coexists_with).
narrative_ontology:cs_reading_relation('4ee5e4ea-a2ba-4268-8f11-af2c370d265b', climate_harm_prevention__degrowth_reading, influences).
narrative_ontology:cs_axiom('4ee5e4ea-a2ba-4268-8f11-af2c370d265b', foundational, growth_compatible_decarbonization).
narrative_ontology:cs_axiom_status(growth_compatible_decarbonization, holdable).
narrative_ontology:cs_axiom_grounding('4ee5e4ea-a2ba-4268-8f11-af2c370d265b', growth_compatible_decarbonization, empirically_contingent).
narrative_ontology:cs_axiom('4ee5e4ea-a2ba-4268-8f11-af2c370d265b', foundational, intergenerational_harm_prevention_priority).
narrative_ontology:cs_axiom_status(intergenerational_harm_prevention_priority, holdable).
narrative_ontology:cs_axiom_grounding('4ee5e4ea-a2ba-4268-8f11-af2c370d265b', intergenerational_harm_prevention_priority, deontological).
narrative_ontology:cs_axiom('4ee5e4ea-a2ba-4268-8f11-af2c370d265b', secondary, technological_substitution_over_demand_reduction).
narrative_ontology:cs_axiom_status(technological_substitution_over_demand_reduction, holdable).
narrative_ontology:cs_axiom_grounding('4ee5e4ea-a2ba-4268-8f11-af2c370d265b', technological_substitution_over_demand_reduction, instrumental).
narrative_ontology:cs_reference_frame('4ee5e4ea-a2ba-4268-8f11-af2c370d265b', growth_compatible_mitigation_framework).
narrative_ontology:cs_drift_state('4ee5e4ea-a2ba-4268-8f11-af2c370d265b', contemporary, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('4ee5e4ea-a2ba-4268-8f11-af2c370d265b', '').
narrative_ontology:cs_kernel_id(climate_harm_prevention__mitigation_priority, climate_harm_prevention).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(climate_harm_prevention__mitigation_priority, future_generations).
narrative_ontology:constraint_beneficiary(climate_harm_prevention__mitigation_priority, low_carbon_capital).
narrative_ontology:constraint_victim(climate_harm_prevention__mitigation_priority, carbon_intensive_sectors).
narrative_ontology:constraint_victim(climate_harm_prevention__mitigation_priority, present_generation_consumers).
narrative_ontology:constraint_victim(climate_harm_prevention__mitigation_priority, fossil_dependent_workers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(climate_harm_prevention__mitigation_priority, climate_vulnerable_states).
narrative_ontology:constraint_victim(climate_harm_prevention__mitigation_priority, climate_vulnerable_states).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the emissions-reduction apparatus: carbon prices and trading systems, efficiency and technology standards, deployment subsidies, permitting rules, and the diplomatic machinery of pledges and stocktakes. Its legitimacy rests on claiming both climate delivery and continued economic growth, so it selects instruments that are growth-compatible. It cannot exit the problem: withdrawal is politically costly and does not remove the underlying exposure it governs.
narrative_ontology:constraint_stakeholder(climate_harm_prevention__mitigation_priority, climate_policymaker_regime, agenda_setter,
    institutional, generational, constrained, global).

% Owns and finances renewables, batteries, grids, electric vehicles, and the associated supply chains. Receives deployment subsidies, guaranteed-offtake contracts, and the market share that carbon pricing shifts toward it. Its returns depend on policy durability rather than on any single jurisdiction, and it can redeploy capital wherever the regulatory signal is strongest. It does not capture the avoided climate harm itself; it captures the transition spending.
narrative_ontology:constraint_stakeholder(climate_harm_prevention__mitigation_priority, low_carbon_capital, beneficiary,
    powerful, generational, mobile, global).

% Cannot speak, negotiate, invest, or leave. They receive the avoided harm only if the arrangement actually delivers cumulative emissions reductions, and they absorb the uncompensated residual damage if it does not. Their position is declared beneficiary by the reading's own logic, but they have no mechanism to enforce the promise made on their behalf.
narrative_ontology:constraint_stakeholder(climate_harm_prevention__mitigation_priority, future_generations, beneficiary,
    powerless, generational, trapped, universal).

% Oil, gas, coal, steel, cement, chemicals, aviation and shipping operators that pay carbon prices, purchase allowances, retire or retrofit assets early, and carry stranded-asset risk on their balance sheets. They can relocate production, litigate, lobby, pass costs downstream, or diversify into adjacent businesses, but they cannot leave the regulated system while continuing to sell into it.
narrative_ontology:constraint_stakeholder(climate_harm_prevention__mitigation_priority, carbon_intensive_sectors, payer,
    powerful, biographical, constrained, global).

% Households that absorb pass-through carbon costs on energy, fuel, heating, and goods, plus the upfront cost of vehicle and building standards, while receiving cleaner air, new employment, and eventual technology-cost savings. They can vote, reduce consumption, or install their own equipment, but they cannot opt out of national energy pricing.
narrative_ontology:constraint_stakeholder(climate_harm_prevention__mitigation_priority, present_generation_consumers, payer,
    moderate, biographical, constrained, national).

% Miners, refinery staff, and employees of supplier firms in coal, oil, and heavy manufacturing regions whose jobs shrink as the arrangement tightens. Retraining and transition funds are slow, thin, and unevenly distributed. They bear the costs on a short horizon while the benefit is realized on a long one, and relocation is often the only practical response.
narrative_ontology:constraint_stakeholder(climate_harm_prevention__mitigation_priority, fossil_dependent_workers, payer,
    powerless, biographical, constrained, regional).

% Small island, low-lying, drought-exposed, and low-emitting states that bear climate impacts now, fund adaptation from constrained budgets, and receive mitigation benefits only decades later. They negotiate in the same forum that sets mitigation ambition, arguing that adaptation finance and loss-and-damage transfers are underfunded relative to the attention mitigation receives. They cannot leave the climate system, only the negotiating room.
narrative_ontology:constraint_stakeholder(climate_harm_prevention__mitigation_priority, climate_vulnerable_states, payer,
    organized, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(climate_harm_prevention__mitigation_priority, climate_vulnerable_states, beneficiary).

% Researchers, movements, and some civil-society delegates arguing that emissions decoupling from growth is too slow and shallow to meet the harm-prevention goal, and that planned contraction of high-income economies is required. They are present in academic and observer spaces but hold no instrument-setting seat, so their framing enters the process only as commentary on the margins of the agenda.
narrative_ontology:constraint_stakeholder(climate_harm_prevention__mitigation_priority, degrowth_advocates, excluded,
    moderate, biographical, mobile, national).

% Synthesizes the physical, economic, and policy literature through volunteer authorship and government review. It does not administer instruments or bear compliance costs, but its findings supply the evidentiary warrant that the other seats cite or dispute. Its statements on feasibility and on the growth-decoupling question are the main external check on the arrangement's central assumption.
narrative_ontology:constraint_stakeholder(climate_harm_prevention__mitigation_priority, ipcc_assessment_process, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(climate_harm_prevention__mitigation_priority, low_carbon_capital).
narrative_ontology:fixing_cost_class(climate_harm_prevention__mitigation_priority, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Internalizes a global stock externality that no single actor can price alone: it establishes a durable investment signal for long-lived, capital-intensive low-carbon assets, harmonizes measurement and disclosure across jurisdictions, and pools the technological learning that lowers abatement costs for everyone.
% TRANSFER_FUNCTION: Moves compliance costs, allowance revenue, and stranded-asset losses out of carbon-intensive production and household consumption, and into low-carbon capital formation, state treasuries, and a prospectively avoided harm that no present party can collect.
% ABSENT_VOICES: Future generations, who would object most loudly and hold no seat at all; degrowth advocates, who argue the growth constraint on the instrument mix is what makes the emission path inadequate; and, in the weakest form, vulnerable states, who hold negotiating seats but not instrument-setting power over the mitigation-adaptation balance.
% DISAPPEARANCE_RATIONALE: If the mitigation-priority apparatus vanished overnight, carbon prices would collapse, deployment subsidies and offtake guarantees would lapse, project pipelines for renewables, grids, batteries and efficiency retrofits would reprice abruptly, and a large segment of the low-carbon capital base would lose its returns. Carbon-intensive production would expand and household energy costs would fall in the near term. The whole investment landscape and the diplomatic architecture built around emissions accounting would reorganize within a few years.
% FOUNDING_PROBLEM: How to prevent diffuse, delayed, non-excludable future harm when the actors who would pay for abatement cannot capture its benefit, and the actors who would benefit are not present to bargain.
% FOUNDING_PROBLEM_CORROBORATION: The IPCC assessment process attests the problem is live from a seat outside the low-carbon beneficiary set, and carbon-intensive incumbents do not dispute the problem's existence, only its urgency and the cost allocation. Degrowth and adaptation-first scholars independently attest it is live while disputing that this arrangement solves it. No corroborating source inside or outside the beneficiary set claims the problem has been solved.
narrative_ontology:disappearance_verdict(climate_harm_prevention__mitigation_priority, world_rearranges).
narrative_ontology:founding_problem_status(climate_harm_prevention__mitigation_priority, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(climate_harm_prevention__mitigation_priority, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(climate_harm_prevention__mitigation_priority, 'none', 1).
narrative_ontology:epsilon_provenance(climate_harm_prevention__mitigation_priority, 0.5, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(climate_harm_prevention__mitigation_priority_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(climate_harm_prevention__mitigation_priority, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(climate_harm_prevention__mitigation_priority_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.50 because the arrangement imposes real compliance costs and forgone consumption on present payers while the product it delivers is a non-excludable public good, so the ratio of transfer to coordination benefit is substantial but not overwhelming. Suppression is 0.40: enforcement is administrative rather than violent (permits, prices, standards, disclosure), and it constrains the option set of carbon-intensive actors and marginalizes rival framings rather than physically preventing exit. Theater ratio is 0.45 because a large share of activity is accounting and announcement: pledges, offsets, target-setting, and stocktake communiques, against a functional share that is real but smaller. Accessibility collapse is 0.35 because alternatives (adaptation-first, degrowth, business as usual) remain available and are held by live constituencies. Resistance is 0.55, reflecting organized incumbent opposition plus critique from the two sibling framings. The measurement series share one seven-point grid across all three metrics, so no metric receives a substituted end-state value at an earlier time point. Base extractiveness climbs steadily as the instrument set matures from voluntary pledges toward priced compliance. Theater rises fastest through the middle decades as target-setting outpaces abatement, then flattens as compliance machinery begins to bind. Suppression requirement rises with enforcement capacity. Final grid values match the base_properties scalars.
 *
 * PERSPECTIVAL GAP:
 *   From the agenda-setter seat the arrangement is coordination it built and maintains: a shared price signal, common measurement, and pooled technological learning. From the carbon-intensive payer seat the same structure is an enforced transfer whose justification (a benefit realized by parties who are not in the room) cannot be reciprocated. From the household seat it is a cost today against a benefit that is real but invisible. From the vulnerable-state seat it is a delayed benefit paid for by immediate adaptation burdens. From the low-carbon capital seat it is a durable demand guarantee. The engine should compute these as divergent seat classifications from the structural data; the authored claim of tangled_rope does not adjudicate among them.
 *
 * DIRECTIONALITY LOGIC:
 *   Future generations and low-carbon capital are declared beneficiaries; carbon-intensive sectors, present consumers, and fossil-dependent workers are declared victims and carry the payer role. The derivation diverges from naive intuition in one place: future generations are beneficiaries with no exit at all, so their structural position is beneficiary-by-declaration with target-like exposure to the arrangement's failure. They collect nothing now and cannot enforce the promise, which is why their effective directionality sits far from the pure-beneficiary end despite the declaration. Low-carbon capital is a beneficiary with mobile exit, so it sits nearest the beneficiary end: it collects the transition spending and can relocate to whichever jurisdiction sustains the signal. The payer seats differ among themselves. Carbon-intensive sectors are powerful and constrained, able to pass costs and litigate; present consumers are moderate and constrained, absorbing pass-through; fossil-dependent workers are powerless and constrained, bearing costs on a short horizon with no offsetting benefit. No directionality override is authored, because the powerless power atom is shared by future generations and fossil-dependent workers in opposite positions, so a per-atom override would corrupt one to fix the other.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate has not outlived its function: the founding problem is live, corroborated from outside the beneficiary set, and no party claims it is solved. The classification question is therefore not mandatrophy but coordination-versus-extraction. If one read only the theater ratio (0.45) and the pledge architecture, one would be tempted to call the arrangement a piton, an atrophied function kept up performance. That reading fails because enforcement is active and abatement is real: the arrangement extracts, but it also delivers. Conversely, if one read only the low-carbon capital beneficiary and the pass-through costs, one would be tempted to call it a snare. That reading fails because the coordination problem is genuine and non-excludable: the atmospheric commons cannot be managed by any single actor, and the alternative to this arrangement is not an absence of extraction but an unmanaged externality. Tangled rope is the structurally honest type, and the divergence between the claimed type and the metrics of any particular seat is the measurement the corpus exists to take.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_contest,
    'Which reading of the climate_harm_prevention kernel correctly identifies the legitimate response: mitigation priority, adaptation priority, or degrowth?',
    'Structural comparison across the three sibling constraints rather than a single empirical test: each reading is assessed on whether its own premises hold (feasibility of growth-compatible decarbonization for this reading; near-term harm reduction for adaptation; decoupling rates for degrowth).',
    'If the mitigation reading''s feasibility premise fails, this constraint''s classification shifts from a coordination-bearing structure toward extraction under an impossible promise, and the sibling readings inherit legitimacy.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(kernel_reading_contest, conceptual, 'This constraint is one reading (mitigation_priority) of the climate_harm_prevention kernel, contested by adaptation_priority and degrowth_reading.').

omega_variable(
    growth_compatibility_premise,
    'Can emissions fall fast enough for harm prevention while gross output keeps growing, or does the growth constraint on the instrument mix cap achievable abatement?',
    'Continued comparison of absolute decoupling rates across high-income economies against the cumulative budget implied by the harm-prevention goal, together with the observed political feasibility of demand-side instruments.',
    'If growth compatibility is impossible, this reading is a genuine coordination structure wrapped around an extraction from present payers that cannot deliver its stated benefit: the tangled rope resolves toward snare. If it holds, the extraction is transitional and the coordination reading is sustained.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(growth_compatibility_premise, empirical, 'Whether growth-compatible decarbonization is a feasible premise or a legitimating assumption.').

omega_variable(
    receipt_of_gain,
    'Do the gains of the arrangement land on future generations as avoided harm, on low-carbon capital as transition rents, or on state treasuries as allowance revenue?',
    'Incidence analysis tracing allowance revenue, subsidy flows, and investor returns through the chain from payer to recipient, compared against modeled avoided damage.',
    'If low-carbon capital captures the near-term receipt, the beneficiary structure is more concentrated than the reading''s stated intergenerational justification, and the directionality of that seat moves further toward the beneficiary end. If avoidance is the dominant product, the receipt is genuinely diffuse.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(receipt_of_gain, empirical, 'Where the extraction actually accrues versus where the reading says the benefit goes.').

omega_variable(
    transition_cost_incidence,
    'Are transition costs borne mainly by capital owners in carbon-intensive sectors, by households through pass-through, or by workers in fossil-dependent regions?',
    'Distributional incidence studies of carbon pricing and standards, disaggregated by income decile and region, corroborated by employment data in exposed sectors.',
    'If the burden concentrates on powerless workers while the benefit concentrates on mobile capital, the victim set is more asymmetric than the authored balance suggests and the suppression reading rises.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(transition_cost_incidence, empirical, 'Which present-generation seat actually bears the transition cost.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(climate_harm_prevention__mitigation_priority, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(clim_tr_t0, climate_harm_prevention__mitigation_priority, theater_ratio, 0, 0.18).
narrative_ontology:measurement(clim_tr_t5, climate_harm_prevention__mitigation_priority, theater_ratio, 5, 0.25).
narrative_ontology:measurement(clim_tr_t10, climate_harm_prevention__mitigation_priority, theater_ratio, 10, 0.32).
narrative_ontology:measurement(clim_tr_t15, climate_harm_prevention__mitigation_priority, theater_ratio, 15, 0.4).
narrative_ontology:measurement(clim_tr_t20, climate_harm_prevention__mitigation_priority, theater_ratio, 20, 0.47).
narrative_ontology:measurement(clim_tr_t25, climate_harm_prevention__mitigation_priority, theater_ratio, 25, 0.46).
narrative_ontology:measurement(clim_tr_t30, climate_harm_prevention__mitigation_priority, theater_ratio, 30, 0.45).

% Extraction over time
narrative_ontology:measurement(clim_be_t0, climate_harm_prevention__mitigation_priority, base_extractiveness, 0, 0.2).
narrative_ontology:measurement(clim_be_t5, climate_harm_prevention__mitigation_priority, base_extractiveness, 5, 0.25).
narrative_ontology:measurement(clim_be_t10, climate_harm_prevention__mitigation_priority, base_extractiveness, 10, 0.31).
narrative_ontology:measurement(clim_be_t15, climate_harm_prevention__mitigation_priority, base_extractiveness, 15, 0.36).
narrative_ontology:measurement(clim_be_t20, climate_harm_prevention__mitigation_priority, base_extractiveness, 20, 0.41).
narrative_ontology:measurement(clim_be_t25, climate_harm_prevention__mitigation_priority, base_extractiveness, 25, 0.46).
narrative_ontology:measurement(clim_be_t30, climate_harm_prevention__mitigation_priority, base_extractiveness, 30, 0.5).

% Suppression requirement over time
narrative_ontology:measurement(clim_su_t0, climate_harm_prevention__mitigation_priority, suppression_requirement, 0, 0.1).
narrative_ontology:measurement(clim_su_t5, climate_harm_prevention__mitigation_priority, suppression_requirement, 5, 0.15).
narrative_ontology:measurement(clim_su_t10, climate_harm_prevention__mitigation_priority, suppression_requirement, 10, 0.21).
narrative_ontology:measurement(clim_su_t15, climate_harm_prevention__mitigation_priority, suppression_requirement, 15, 0.27).
narrative_ontology:measurement(clim_su_t20, climate_harm_prevention__mitigation_priority, suppression_requirement, 20, 0.32).
narrative_ontology:measurement(clim_su_t25, climate_harm_prevention__mitigation_priority, suppression_requirement, 25, 0.37).
narrative_ontology:measurement(clim_su_t30, climate_harm_prevention__mitigation_priority, suppression_requirement, 30, 0.4).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(climate_harm_prevention__mitigation_priority, resource_allocation).
narrative_ontology:affects_constraint(climate_harm_prevention__mitigation_priority, adaptation_priority).
narrative_ontology:affects_constraint(climate_harm_prevention__mitigation_priority, degrowth_reading).

% DUAL FORMULATION NOTE:
% Constraint family for the climate_harm_prevention kernel: mitigation_priority (this story), adaptation_priority, and degrowth_reading. All three share one referent, the standing climate-policy arrangement, and differ in their authored epsilon because each reading assesses that arrangement by its own lights. The mitigation reading is the upstream member in institutional terms, since the existing instrument set is organized around it, so its links to the siblings run as legitimacy pressure rather than as evidential support.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

% ============================================================================
% CONSTRAINT STORY: climate_response_legitimacy__mitigation_priority
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-05
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_climate_response_legitimacy__mitigation_priority, []).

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
 *   constraint_id: climate_response_legitimacy__mitigation_priority
 *   human_readable: Mitigation-First, Growth-Preserving Climate Response Paradigm
 *   domain: political/economic/environmental
 *
 * SUMMARY:
 *   This story is one reading of the climate_response_legitimacy kernel. The
 *   mitigation_priority reading holds that legitimate climate response means
 *   cutting emissions through technological innovation and carbon pricing
 *   while preserving economic growth and decoupling it from emissions. The
 *   constraint under contest is the standing mitigation-first arrangement:
 *   emissions pricing and carbon markets, clean-technology industrial policy,
 *   pledge-and-review architecture, and modeled reliance on future carbon
 *   dioxide removal. Assessed by this reading's own lights, the arrangement
 *   coordinates a genuine global commons problem and delivers decarbonization
 *   without sacrificing welfare. The authored metrics describe what the
 *   arrangement does in operation: real abatement coordination alongside
 *   asymmetric cost allocation (regressive energy prices, deferred
 *   adjustment, vulnerable nations bearing impacts while wealthy economies
 *   preserve their growth trajectory) and a substantial performative layer of
 *   pledges, offsets, and future-removal accounting. The claimed type and the
 *   metrics are authored independently; where the engine finds them
 *   divergent, that divergence is the measurement.
 *
 * KEY AGENTS:
 *   - developed_country_growth_coalitions: Agenda setter and beneficiary (institutional/arbitrage) â sets the rules and preserves the growth trajectory
 *   - renewable_technology_manufacturers: Beneficiary (organized/mobile) â receives subsidies and guaranteed demand
 *   - carbon_market_intermediaries: Beneficiary (powerful/mobile) â earns fees from regime complexity
 *   - low_income_households: Primary target (powerless/constrained) â bears regressive energy costs
 *   - climate_vulnerable_nations: Target (organized/constrained) â bears impacts with least responsibility
 *   - future_generations: Target (powerless/trapped) â inherits deferred abatement and assumed removal obligations
 *   - fossil_dependent_workers: Target (powerless/constrained) â bears transition employment losses
 *   - climate_justice_movements: Excluded voice (moderate/constrained) â presses redistribution and non-growth premises outside the design room
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(climate_response_legitimacy__mitigation_priority, 0.56).
domain_priors:suppression_score(climate_response_legitimacy__mitigation_priority, 0.45).
domain_priors:theater_ratio(climate_response_legitimacy__mitigation_priority, 0.52).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(climate_response_legitimacy__mitigation_priority, extractiveness, 0.56).
narrative_ontology:constraint_metric(climate_response_legitimacy__mitigation_priority, suppression_requirement, 0.45).
narrative_ontology:constraint_metric(climate_response_legitimacy__mitigation_priority, theater_ratio, 0.52).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(climate_response_legitimacy__mitigation_priority, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(climate_response_legitimacy__mitigation_priority, resistance, 0.58).

% --- Constraint claim ---
narrative_ontology:constraint_claim(climate_response_legitimacy__mitigation_priority, tangled_rope).
narrative_ontology:human_readable(climate_response_legitimacy__mitigation_priority, "Mitigation-First, Growth-Preserving Climate Response Paradigm").
narrative_ontology:topic_domain(climate_response_legitimacy__mitigation_priority, "political/economic/environmental").

domain_priors:requires_active_enforcement(climate_response_legitimacy__mitigation_priority).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(climate_response_legitimacy__mitigation_priority, '266fb561-c2af-4b9c-8d1d-3129a78072b1').
narrative_ontology:cs_kernel_codification('266fb561-c2af-4b9c-8d1d-3129a78072b1', formalized).
narrative_ontology:cs_authority_grounding('266fb561-c2af-4b9c-8d1d-3129a78072b1', expertise).
narrative_ontology:cs_interpretation_layer_present('266fb561-c2af-4b9c-8d1d-3129a78072b1').
narrative_ontology:cs_reading_relation('266fb561-c2af-4b9c-8d1d-3129a78072b1', climate_response_legitimacy__adaptation_priority, coexists_with).
narrative_ontology:cs_reading_relation('266fb561-c2af-4b9c-8d1d-3129a78072b1', climate_response_legitimacy__degrowth_transformation, influences).
narrative_ontology:cs_axiom('266fb561-c2af-4b9c-8d1d-3129a78072b1', foundational, growth_compatible_decoupling_suffices).
narrative_ontology:cs_axiom_status(growth_compatible_decoupling_suffices, holdable).
narrative_ontology:cs_axiom_grounding('266fb561-c2af-4b9c-8d1d-3129a78072b1', growth_compatible_decoupling_suffices, empirically_contingent).
narrative_ontology:cs_axiom('266fb561-c2af-4b9c-8d1d-3129a78072b1', secondary, carbon_price_aggregates_abatement_information).
narrative_ontology:cs_axiom_status(carbon_price_aggregates_abatement_information, holdable).
narrative_ontology:cs_axiom_grounding('266fb561-c2af-4b9c-8d1d-3129a78072b1', carbon_price_aggregates_abatement_information, instrumental).
narrative_ontology:cs_axiom('266fb561-c2af-4b9c-8d1d-3129a78072b1', secondary, uniform_carbon_price_sufficiency).
narrative_ontology:cs_axiom_status(uniform_carbon_price_sufficiency, overridden).
narrative_ontology:cs_axiom_grounding('266fb561-c2af-4b9c-8d1d-3129a78072b1', uniform_carbon_price_sufficiency, instrumental).
narrative_ontology:cs_reference_frame('266fb561-c2af-4b9c-8d1d-3129a78072b1', green_growth_decoupling).
narrative_ontology:cs_drift_state('266fb561-c2af-4b9c-8d1d-3129a78072b1', contemporary_post_paris, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('266fb561-c2af-4b9c-8d1d-3129a78072b1', '').
narrative_ontology:cs_kernel_id(climate_response_legitimacy__mitigation_priority, climate_response_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(climate_response_legitimacy__mitigation_priority, renewable_technology_manufacturers).
narrative_ontology:constraint_beneficiary(climate_response_legitimacy__mitigation_priority, carbon_market_intermediaries).
narrative_ontology:constraint_beneficiary(climate_response_legitimacy__mitigation_priority, developed_country_growth_coalitions).
narrative_ontology:constraint_victim(climate_response_legitimacy__mitigation_priority, low_income_households).
narrative_ontology:constraint_victim(climate_response_legitimacy__mitigation_priority, climate_vulnerable_nations).
narrative_ontology:constraint_victim(climate_response_legitimacy__mitigation_priority, future_generations).
narrative_ontology:constraint_victim(climate_response_legitimacy__mitigation_priority, fossil_dependent_workers).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Sets the mitigation-first rules: emissions trading design, pledge-and-review targets, clean-technology subsidies, and the accounting rules that count assumed future removals as present abatement. Its economies retain their growth trajectory while adjustment costs are spread across consumers, workers, and future budgets. It can shift instruments (tax to trading, subsidy to mandate) at little cost to itself, which is what makes it the rule-setter rather than a party that must absorb any single instrument's costs.
narrative_ontology:constraint_stakeholder(climate_response_legitimacy__mitigation_priority, developed_country_growth_coalitions, agenda_setter,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(climate_response_legitimacy__mitigation_priority, developed_country_growth_coalitions, beneficiary).

% Receive subsidies, mandates, and price guarantees from the mitigation-first architecture. Their cost curves are what make the decoupling story credible, and they are the constituency that lobbies to keep support flowing independently of whether the emissions price is doing the work. Their capital is mobile across jurisdictions, so they can follow whichever government offers the most favorable terms.
narrative_ontology:constraint_stakeholder(climate_response_legitimacy__mitigation_priority, renewable_technology_manufacturers, beneficiary,
    organized, biographical, mobile, global).

% Earn fees, spreads, and advisory revenue from every trade, offset certification, and compliance filing the pricing architecture generates. Their income scales with the complexity of the regime rather than with the tonnage actually abated, so they are a constituency for market instruments and against simple taxes or direct regulation. Their capital is fully mobile and exit is trivial if a jurisdiction stops pricing carbon.
narrative_ontology:constraint_stakeholder(climate_response_legitimacy__mitigation_priority, carbon_market_intermediaries, beneficiary,
    powerful, biographical, mobile, global).

% Pay higher energy and transport costs where carbon is priced, disproportionately relative to income, while revenue is often recycled to industry, general budgets, or dividends that do not fully offset the burden. They cannot leave the jurisdiction or the energy system, and their political voice is weak relative to organized producers. Their exposure is immediate and material; the climate benefit they are asked to finance is distant and shared.
narrative_ontology:constraint_stakeholder(climate_response_legitimacy__mitigation_priority, low_income_households, payer,
    powerless, biographical, constrained, national).

% Suffer the impacts of warming that the mitigation trajectory has not yet prevented while carrying the least historical responsibility for the accumulated emissions. They negotiate inside an architecture whose targets and finance terms are set by the large emitters, and they can exit neither the climate system nor the negotiations. They are formally organized as sovereign states and blocs but structurally subordinate in agenda-setting.
narrative_ontology:constraint_stakeholder(climate_response_legitimacy__mitigation_priority, climate_vulnerable_nations, payer,
    organized, generational, constrained, global).

% Inherit whatever the decoupling trajectory leaves: a stabilized climate if it succeeds, or the deferred warming plus any removal obligations that current accounting has assumed they will discharge. They have no seat, no voice, and no exit. The arrangement's models discount their welfare and count their assumed future capacities as present assets.
narrative_ontology:constraint_stakeholder(climate_response_legitimacy__mitigation_priority, future_generations, payer,
    powerless, civilizational, trapped, universal).

% Bear the employment and community costs of the transition while clean-technology growth accrues in different regions and to different skill sets. Their livelihoods are the concrete cost of the mitigation trajectory, and their political resistance is often cited as the reason transition finance arrives slowly and unevenly. They cannot relocate cheaply and their skills transfer poorly.
narrative_ontology:constraint_stakeholder(climate_response_legitimacy__mitigation_priority, fossil_dependent_workers, payer,
    powerless, biographical, constrained, regional).

% Argue that legitimate response must shift the burden from the people who did least to cause the problem and must not treat growth preservation as a premise. They are present at negotiations but not in the room where targets, offsets, and removal accounting are designed, and their proposals are treated as impractical rather than as competing interpretations of the same obligation.
narrative_ontology:constraint_stakeholder(climate_response_legitimacy__mitigation_priority, climate_justice_movements, excluded,
    moderate, generational, constrained, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(climate_response_legitimacy__mitigation_priority, developed_country_growth_coalitions).
narrative_ontology:fixing_cost_class(climate_response_legitimacy__mitigation_priority, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Internalizes a global commons externality: no state or firm has an incentive to abate alone because abatement costs are local while benefits are global and intergenerational. The arrangement coordinates emissions measurement, price signals, technology deployment, and credible commitment across states.
% TRANSFER_FUNCTION: Moves compliance costs and carbon rents from households, consumers, fossil-supply-chain workers, and climate-exposed states toward governments, carbon-market intermediaries, clean-technology producers, and the preserved growth trajectory of developed economies; it also moves risk forward in time to future generations through deferred abatement and assumed removals.
% ABSENT_VOICES: Future generations cannot speak in the arrangement that allocates their exposure; climate-vulnerable nations are formally represented but marginal in agenda-setting; degrowth and adaptation-first constituencies are outside the policy consensus. The climate_justice_movements stakeholder carries the excluded seat.
% DISAPPEARANCE_RATIONALE: If the mitigation-first arrangement vanished overnight, carbon markets and clean-technology support would collapse, price signals would disappear, and the burden would shift immediately toward adaptation or unmanaged warming; fiscal revenue and industrial policy would reorganize. The world rearranges, though whether for better or worse is exactly what the readings dispute.
% FOUNDING_PROBLEM: A global commons externality: greenhouse-gas emissions impose diffuse, delayed, intergenerational costs while abatement is locally costly and its benefits are shared, so uncoordinated actors free-ride.
% FOUNDING_PROBLEM_CORROBORATION: The IPCC assessment reports and the UNEP Emissions Gap Reports corroborate the externality and the failure to abate at the required pace from outside the benefiting parties. Climate-justice movements and degrowth scholars corroborate the externality while attesting that the arrangement has shifted from solving it to preserving the growth trajectory; renewable-technology producers attest the abatement problem is still live. No source outside the beneficiary set attests that the arrangement as constituted has solved it.
narrative_ontology:disappearance_verdict(climate_response_legitimacy__mitigation_priority, world_rearranges).
narrative_ontology:founding_problem_status(climate_response_legitimacy__mitigation_priority, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(climate_response_legitimacy__mitigation_priority, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(climate_response_legitimacy__mitigation_priority, 'none', 1).
narrative_ontology:epsilon_provenance(climate_response_legitimacy__mitigation_priority, 0.56, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(climate_response_legitimacy__mitigation_priority_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(climate_response_legitimacy__mitigation_priority, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(climate_response_legitimacy__mitigation_priority_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.56: the arrangement delivers real abatement coordination but allocates its costs regressively and defers a large share of adjustment into the future, so it is neither pure coordination nor pure extraction. Suppression is lower (0.45) than a coercive regime's because the arrangement governs through prices, incentives, and accounting rather than prohibition, though it still narrows the agenda by treating growth preservation as non-negotiable. Theater is 0.52: pledge credibility, offset integrity, and assumed future removals make a majority of the accounting flow performative relative to delivered reductions. Accessibility collapse (0.45) and resistance (0.58) reflect that degrowth and adaptation-first proposals remain articulable and are actively pressed. The claimed type is authored independently of these values: the coordination function is genuine and so is the asymmetric cost allocation. The temporal series share one grid (0,5,10,15,20,25,30) so every metric is authored at every examined point; they show extraction and performative accounting accumulating as the architecture matured from a treaty process into a market and subsidy system.
 *
 * PERSPECTIVAL GAP:
 *   From the agenda-setter's seat the arrangement looks like responsible coordination: it prices a real externality, funds deployment, and keeps the economy growing while emissions per unit of output fall. From the payer seats the same structure looks like a cost transfer: households pay at the pump and meter, vulnerable nations pay in impacts, workers pay in transition losses, and future generations pay for deferred abatement and assumed removals. The engine computes these seat classifications from power, exit options, and role declarations; the gap is structural, not a disagreement about facts.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are the three seats that collect from the arrangement: clean-technology producers receive subsidies and guaranteed demand, carbon-market intermediaries receive fees that scale with regime complexity, and developed-country growth coalitions retain the growth trajectory whose preservation is the reading's organizing commitment. Victims are the four seats that bear its costs: low-income households (regressive pricing), climate-vulnerable nations (impacts with least responsibility), fossil-dependent workers (transition losses), and future generations (deferred abatement plus assumed removal obligations). Exit options amplify the asymmetry: beneficiaries are mobile or hold arbitrage over instruments, while payers are constrained or trapped. No directionality overrides are declared because the beneficiary/victim declarations plus exit options already carry the structural relationship.
 *
 * MANDATROPHY ANALYSIS:
 *   The arrangement's mandate was a global commons problem: uncoordinated emitters free-ride on a shared atmosphere. Whether that mandate is live or exhausted is exactly what the two possible misclassifications would beg. Classifying as pure rope would accept the coordination story and ignore that costs land on seats with no voice and that the growth-preservation commitment shapes which abatement happens. Classifying as pure snare would deny the real coordination: price signals and technology policy have driven measurable cost declines and some decoupling, and participants do benefit from the abatement that occurs. The tangled_rope claim records both a genuine coordination function and an asymmetric, enforced cost allocation riding on it. If the decoupling premise fails, the future-generations seat becomes the primary target and the arrangement's classification should drift toward extraction; if it succeeds, the extraction stays distributional and bounded.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_divergence,
    'This story is the mitigation_priority reading of the climate_response_legitimacy kernel. Where do the sibling readings diverge structurally, and what would change if the kernel were read otherwise?',
    'Compare the three readings'' beneficiary and victim sets and their axioms: adaptation_priority relocates the center of gravity from abatement costs to impact exposure, and degrowth_transformation rejects the growth-preservation premise and targets the growth coalition as primary beneficiary.',
    'Under adaptation_priority the present-day victim set shifts toward climate-exposed populations and the extraction borne by present households falls; under degrowth_transformation the growth coalition moves from beneficiary to target and the arrangement''s extractiveness rises. This reading''s epsilon is indexed to the mitigation-first arrangement only, not to the kernel as a whole.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_divergence, conceptual, 'Committer-axis divergence between the kernel''s readings.').

omega_variable(
    decoupling_sufficiency,
    'Can emissions decouple from growth fast enough for the mitigation-first paradigm to deliver, or does the decoupling premise fail?',
    'Observed national and global emissions trajectories against assessed pathways, plus whether absolute reductions persist once easy efficiency and fuel-switching gains are exhausted.',
    'If decoupling fails, future generations move from conditional to primary victims and the arrangement''s computed type should shift toward extraction on the future; if it succeeds, the extraction stays distributional and transitional.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(decoupling_sufficiency, empirical, 'Whether growth-compatible decoupling is fast enough.').

omega_variable(
    cdr_dependency_transfer,
    'How much of the mitigation pathway relies on carbon dioxide removal that does not yet exist at scale, and does that reliance transfer cost to future generations?',
    'Compare modeled removal volumes in assessed 1.5C pathways against demonstrated deployment and cost, and track whether current targets count assumed future removals as present abatement.',
    'High reliance would make the arrangement a transfer from future generations to the current growth coalition, strengthening an extraction reading; low reliance would leave the coordination story intact.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(cdr_dependency_transfer, empirical, 'Scale-up risk from removal and renewable dependency.').

omega_variable(
    carbon_price_incidence,
    'Is carbon pricing net regressive or net progressive after revenue recycling and transfers?',
    'Distributional incidence analysis across income deciles in jurisdictions using different revenue treatments (dividends, cuts to other taxes, general fund, industry recycling).',
    'If net regressive, low-income households are confirmed as payers and the arrangement''s extractiveness rises; if net progressive, their directionality moves toward symmetric.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(carbon_price_incidence, empirical, 'Distributional incidence of carbon pricing.').

omega_variable(
    growth_as_benefit_or_baseline,
    'Is preserved economic growth a genuine coordination benefit of this arrangement, or a baseline that appears beneficial only against an imagined alternative?',
    'Comparative welfare analysis of growth-preserving versus growth-restructuring mitigation pathways, including employment, public services, and distributional outcomes.',
    'If growth is a baseline rather than a benefit, the developed-country coalition''s beneficiary status weakens and its seat moves toward symmetric; if it is a genuine benefit, the coordination half of the tangled rope is stronger.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(growth_as_benefit_or_baseline, conceptual, 'Whether growth preservation is a benefit or a baseline.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(climate_response_legitimacy__mitigation_priority, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(clim_tr_t0, climate_response_legitimacy__mitigation_priority, theater_ratio, 0, 0.16).
narrative_ontology:measurement(clim_tr_t5, climate_response_legitimacy__mitigation_priority, theater_ratio, 5, 0.22).
narrative_ontology:measurement(clim_tr_t10, climate_response_legitimacy__mitigation_priority, theater_ratio, 10, 0.28).
narrative_ontology:measurement(clim_tr_t15, climate_response_legitimacy__mitigation_priority, theater_ratio, 15, 0.34).
narrative_ontology:measurement(clim_tr_t20, climate_response_legitimacy__mitigation_priority, theater_ratio, 20, 0.4).
narrative_ontology:measurement(clim_tr_t25, climate_response_legitimacy__mitigation_priority, theater_ratio, 25, 0.46).
narrative_ontology:measurement(clim_tr_t30, climate_response_legitimacy__mitigation_priority, theater_ratio, 30, 0.52).

% Extraction over time
narrative_ontology:measurement(clim_be_t0, climate_response_legitimacy__mitigation_priority, base_extractiveness, 0, 0.34).
narrative_ontology:measurement(clim_be_t5, climate_response_legitimacy__mitigation_priority, base_extractiveness, 5, 0.38).
narrative_ontology:measurement(clim_be_t10, climate_response_legitimacy__mitigation_priority, base_extractiveness, 10, 0.42).
narrative_ontology:measurement(clim_be_t15, climate_response_legitimacy__mitigation_priority, base_extractiveness, 15, 0.46).
narrative_ontology:measurement(clim_be_t20, climate_response_legitimacy__mitigation_priority, base_extractiveness, 20, 0.49).
narrative_ontology:measurement(clim_be_t25, climate_response_legitimacy__mitigation_priority, base_extractiveness, 25, 0.53).
narrative_ontology:measurement(clim_be_t30, climate_response_legitimacy__mitigation_priority, base_extractiveness, 30, 0.56).

% Suppression requirement over time
narrative_ontology:measurement(clim_su_t0, climate_response_legitimacy__mitigation_priority, suppression_requirement, 0, 0.24).
narrative_ontology:measurement(clim_su_t5, climate_response_legitimacy__mitigation_priority, suppression_requirement, 5, 0.29).
narrative_ontology:measurement(clim_su_t10, climate_response_legitimacy__mitigation_priority, suppression_requirement, 10, 0.33).
narrative_ontology:measurement(clim_su_t15, climate_response_legitimacy__mitigation_priority, suppression_requirement, 15, 0.36).
narrative_ontology:measurement(clim_su_t20, climate_response_legitimacy__mitigation_priority, suppression_requirement, 20, 0.39).
narrative_ontology:measurement(clim_su_t25, climate_response_legitimacy__mitigation_priority, suppression_requirement, 25, 0.42).
narrative_ontology:measurement(clim_su_t30, climate_response_legitimacy__mitigation_priority, suppression_requirement, 30, 0.45).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(climate_response_legitimacy__mitigation_priority, global_infrastructure).
narrative_ontology:affects_constraint(climate_response_legitimacy__mitigation_priority, adaptation_priority).
narrative_ontology:affects_constraint(climate_response_legitimacy__mitigation_priority, degrowth_transformation).

% DUAL FORMULATION NOTE:
% climate_response_legitimacy decomposes into three readings: adaptation_priority, degrowth_transformation, and mitigation_priority. Each reading assesses the same standing arrangement under contest by different lights, so each has a distinct epsilon and victim set; they are linked as a family rather than averaged into one constraint.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

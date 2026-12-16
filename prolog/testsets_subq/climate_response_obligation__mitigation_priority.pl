% ============================================================================
% CONSTRAINT STORY: climate_response_obligation__mitigation_priority
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_climate_response_obligation__mitigation_priority, []).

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
 *   constraint_id: climate_response_obligation__mitigation_priority
 *   human_readable: Mitigation-Priority Reading of the Climate Response Obligation
 *   domain: climate policy / political economy / intergenerational ethics
 *
 * SUMMARY:
 *   This constraint is the mitigation-priority reading of the climate
 *   response obligation: the commitment that present generations owe future
 *   people rapid decarbonization and that warming should be minimized rather
 *   than managed. It is one of three live readings of the same kernel
 *   (adaptation_priority and degrowth_reading are the others) and is authored
 *   here as a clean, epsilon-invariant constraint. In this reading future
 *   generations and the climate-vulnerable South are the beneficiaries, with
 *   clean-energy capital collecting the transition's material rents; the
 *   payers are fossil capital facing stranded assets, fossil workers,
 *   energy-poor households, and Global North treasuries carrying the
 *   historical burden. The metrics describe the standing arrangement as this
 *   reading sees it: a real coordination function (a shared atmospheric
 *   budget, accounting standards, pooled risk) entangled with asymmetric
 *   extraction and held in place by treaty architecture, carbon pricing,
 *   permitting, and litigation. The claim and the metrics are authored
 *   independently: the reading is claimed as a tangled rope and the metrics
 *   describe how extractive and theatrical the arrangement actually is; the
 *   engine computes the divergence.
 *
 * KEY AGENTS:
 *   - future_generations: primary beneficiary (powerless/trapped) - inherits the climate, cannot negotiate, speaks only through advocates
 *   - climate_vulnerable_global_south: beneficiary (moderate/constrained) - earliest damages, least historical emissions, also bears transition costs
 *   - clean_energy_capital: beneficiary (powerful/mobile) - receives subsidies and protected markets, the present-day material recipient
 *   - fossil_capital: payer and residual agenda setter (powerful/constrained) - bears stranded assets, still buys delay
 *   - fossil_extraction_workforce: payer (powerless/constrained) - concentrated transition costs, diffuse benefits
 *   - energy_poor_households: payer (powerless/constrained) - carbon prices as a large share of income, small emissions
 *   - global_north_treasuries: payer and agenda setter (institutional/constrained) - finances the transition and the transfers it once wrote the rules for
 *   - mitigation_governments_and_treaty_bodies: agenda setter (institutional/constrained) - sets targets and accounting, cannot enforce against a great power
 *   - youth_climate_litigants: agenda setter (moderate/constrained) - voice without resources, courts without speed
 *   - climate_assessment_scientists: observer (analytical/analytical) - establishes the harm baseline, neither collects nor pays
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(climate_response_obligation__mitigation_priority, 0.58).
domain_priors:suppression_score(climate_response_obligation__mitigation_priority, 0.52).
domain_priors:theater_ratio(climate_response_obligation__mitigation_priority, 0.46).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(climate_response_obligation__mitigation_priority, extractiveness, 0.58).
narrative_ontology:constraint_metric(climate_response_obligation__mitigation_priority, suppression_requirement, 0.52).
narrative_ontology:constraint_metric(climate_response_obligation__mitigation_priority, theater_ratio, 0.46).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(climate_response_obligation__mitigation_priority, accessibility_collapse, 0.42).
narrative_ontology:constraint_metric(climate_response_obligation__mitigation_priority, resistance, 0.64).

% --- Constraint claim ---
narrative_ontology:constraint_claim(climate_response_obligation__mitigation_priority, tangled_rope).
narrative_ontology:human_readable(climate_response_obligation__mitigation_priority, "Mitigation-Priority Reading of the Climate Response Obligation").
narrative_ontology:topic_domain(climate_response_obligation__mitigation_priority, "climate policy / political economy / intergenerational ethics").

domain_priors:requires_active_enforcement(climate_response_obligation__mitigation_priority).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(climate_response_obligation__mitigation_priority, '03352aec-f5d0-4369-84d8-473dfc7cdf4d').
narrative_ontology:cs_kernel_codification('03352aec-f5d0-4369-84d8-473dfc7cdf4d', fixed_text).
narrative_ontology:cs_authority_grounding('03352aec-f5d0-4369-84d8-473dfc7cdf4d', distributed).
narrative_ontology:cs_reading_relation('03352aec-f5d0-4369-84d8-473dfc7cdf4d', climate_response_obligation__adaptation_priority, influences).
narrative_ontology:cs_reading_relation('03352aec-f5d0-4369-84d8-473dfc7cdf4d', climate_response_obligation__degrowth_reading, coexists_with).
narrative_ontology:cs_axiom('03352aec-f5d0-4369-84d8-473dfc7cdf4d', foundational, minimizing_cumulative_warming_is_a_binding_intergenerational_duty).
narrative_ontology:cs_axiom_status(minimizing_cumulative_warming_is_a_binding_intergenerational_duty, holdable).
narrative_ontology:cs_axiom_grounding('03352aec-f5d0-4369-84d8-473dfc7cdf4d', minimizing_cumulative_warming_is_a_binding_intergenerational_duty, deontological).
narrative_ontology:cs_axiom('03352aec-f5d0-4369-84d8-473dfc7cdf4d', secondary, historical_emissions_ground_differentiated_mitigation_burden).
narrative_ontology:cs_axiom_status(historical_emissions_ground_differentiated_mitigation_burden, holdable).
narrative_ontology:cs_axiom_grounding('03352aec-f5d0-4369-84d8-473dfc7cdf4d', historical_emissions_ground_differentiated_mitigation_burden, conventional).
narrative_ontology:cs_reference_frame('03352aec-f5d0-4369-84d8-473dfc7cdf4d', finite_carbon_budget_as_intergenerational_trust).
narrative_ontology:cs_drift_state('03352aec-f5d0-4369-84d8-473dfc7cdf4d', post_paris_ndc_era, gap(practice_drift, severe, true)).
narrative_ontology:cs_created_at('03352aec-f5d0-4369-84d8-473dfc7cdf4d', '').
narrative_ontology:cs_kernel_id(climate_response_obligation__mitigation_priority, climate_response_obligation).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(climate_response_obligation__mitigation_priority, future_generations).
narrative_ontology:constraint_beneficiary(climate_response_obligation__mitigation_priority, climate_vulnerable_global_south).
narrative_ontology:constraint_beneficiary(climate_response_obligation__mitigation_priority, clean_energy_capital).
narrative_ontology:constraint_victim(climate_response_obligation__mitigation_priority, fossil_capital).
narrative_ontology:constraint_victim(climate_response_obligation__mitigation_priority, fossil_extraction_workforce).
narrative_ontology:constraint_victim(climate_response_obligation__mitigation_priority, energy_poor_households).
narrative_ontology:constraint_victim(climate_response_obligation__mitigation_priority, global_north_treasuries).
narrative_ontology:constraint_vindicates(climate_response_obligation__mitigation_priority, common_but_differentiated_responsibilities).
narrative_ontology:constraint_vindicates(climate_response_obligation__mitigation_priority, intergenerational_justice_norm).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Inherit whatever atmosphere the present leaves them. They cannot negotiate, litigate in their own name, or exit the climate they receive; the mitigation obligation is the only channel through which their interests enter the room. Every avoided ton of warming accrues to them and every deferred ton is charged to them, which is why this reading treats them as the primary beneficiary while conceding they are absent from every actual decision.
narrative_ontology:constraint_stakeholder(climate_response_obligation__mitigation_priority, future_generations, beneficiary,
    powerless, civilizational, trapped, global).
narrative_ontology:stakeholder_secondary_role(climate_response_obligation__mitigation_priority, future_generations, excluded).

% Faces the earliest and sharpest climate damages while contributing least to cumulative emissions. Benefits from rapid mitigation, but also absorbs transition costs: critical-mineral extraction, land acquisition for renewables, and conditional climate finance. Can organize through negotiating blocs and has moral authority, but cannot exit the atmosphere or the bargaining table.
narrative_ontology:constraint_stakeholder(climate_response_obligation__mitigation_priority, climate_vulnerable_global_south, beneficiary,
    moderate, generational, constrained, global).

% Collects the subsidies, mandates, and protected markets that decarbonization creates. Its assets appreciate as carbon constraints tighten; it can relocate capital across jurisdictions and negotiates over the pace and design of the transition rather than its existence. It is the seat where the constraint's material gains are most visibly realized in the present.
narrative_ontology:constraint_stakeholder(climate_response_obligation__mitigation_priority, clean_energy_capital, beneficiary,
    powerful, biographical, mobile, global).

% Holds reserves and infrastructure whose value depends on continued combustion. Under the mitigation obligation these become stranded assets; it bears the write-downs and responds by delaying, reshaping, or litigating the rules. Its wealth still buys access to the agenda it is losing, which is why it sits as both a payer and a residual agenda setter.
narrative_ontology:constraint_stakeholder(climate_response_obligation__mitigation_priority, fossil_capital, payer,
    powerful, biographical, constrained, global).
narrative_ontology:stakeholder_secondary_role(climate_response_obligation__mitigation_priority, fossil_capital, agenda_setter).

% Depends on coal, oil, and gas employment for income and community survival. Bears the transition's concentrated costs while its benefits are distant and diffuse; retraining promises are underfunded and relocation is often not viable. It has voice only through unions and local politics, and little of either.
narrative_ontology:constraint_stakeholder(climate_response_obligation__mitigation_priority, fossil_extraction_workforce, payer,
    powerless, biographical, constrained, regional).

% Pay carbon prices and higher power bills as a larger share of income. They cannot invest in efficiency or electrification without capital, and their emissions are small relative to the burden they carry. Exit from the grid is unavailable; political backlash is their main lever, and it is often exercised on their behalf by others.
narrative_ontology:constraint_stakeholder(climate_response_obligation__mitigation_priority, energy_poor_households, payer,
    powerless, biographical, constrained, national).

% Finance the transition, climate finance commitments, and loss-and-damage transfers on the strength of historical emissions. Their publics resist the fiscal burden, their industries resist the regulation, and their governments cannot exit the treaty regime without losing legitimacy. They wrote much of the burden-allocation rule they now pay under.
narrative_ontology:constraint_stakeholder(climate_response_obligation__mitigation_priority, global_north_treasuries, payer,
    institutional, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(climate_response_obligation__mitigation_priority, global_north_treasuries, agenda_setter).

% Set targets, carbon budgets, accounting rules, and compliance mechanisms, and administer the obligation. Their authority depends on continued participation by the same states they bind: they can tighten or loosen the rules but cannot enforce them against a great power, and they depend on fossil incumbents for energy during the transition.
narrative_ontology:constraint_stakeholder(climate_response_obligation__mitigation_priority, mitigation_governments_and_treaty_bodies, agenda_setter,
    institutional, generational, constrained, global).

% Bring suits and campaigns asserting that governments owe present and future people a duty to mitigate. They have voice but little formal power; standing doctrine, slow dockets, and hostile legislatures constrain them. Their leverage is moral and legal framing, not resources.
narrative_ontology:constraint_stakeholder(climate_response_obligation__mitigation_priority, youth_climate_litigants, agenda_setter,
    moderate, generational, constrained, national).

% Produce the physical and economic assessments that establish the harm baseline and the carbon budget. They neither collect the transition rents nor bear the stranded assets; their authority rests on method and peer review, and their findings are accepted or disputed by the other seats.
narrative_ontology:constraint_stakeholder(climate_response_obligation__mitigation_priority, climate_assessment_scientists, observer,
    analytical, generational, analytical, global).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Internalizes a global, intergenerational externality: it aligns expectations about a shared atmospheric budget, standardizes emissions accounting, and pools the risk of catastrophic warming that no single state or firm can address alone.
% TRANSFER_FUNCTION: Moves transition costs (higher energy prices, stranded assets, fiscal outlays, and redirected capital) from current consumers, fossil capital, and Global North treasuries toward avoided future harm; it also moves finance from high-income states toward climate-vulnerable states, and subsidies toward clean-energy capital.
% ABSENT_VOICES: Future generations, non-human species, and unorganized climate-vulnerable populations would object to the pace and design of the transition but are not seated at the table. Future generations are the named primary beneficiary yet cannot speak; their interests enter only through advocates, litigants, and assessment bodies.
% DISAPPEARANCE_RATIONALE: If the obligation vanished overnight, carbon pricing, permitting regimes, disclosure rules, climate finance, stranded-asset expectations, and the treaty architecture would all reorganize within a few years: fossil capital would revalue upward, clean-energy capital would lose its protected markets, and vulnerable states would lose their only claims channel. Energy systems and capital allocation are already structured around it.
% FOUNDING_PROBLEM: Cumulative greenhouse-gas emissions impose harm on parties who did not consent and cannot exit the atmosphere; the founding problem is coordinating a bounded commons across generations, with burden allocated among those who emitted and those who will suffer.
% FOUNDING_PROBLEM_CORROBORATION: Physical measurement (atmospheric CO2 records, ocean heat content), the IPCC assessment process, and national academies attest the problem from outside the policy coalition. The primary beneficiary (future generations) cannot attest, and fossil capital contests both the urgency and the attribution of burden, which is precisely the contest the kernel records.
narrative_ontology:disappearance_verdict(climate_response_obligation__mitigation_priority, world_rearranges).
narrative_ontology:founding_problem_status(climate_response_obligation__mitigation_priority, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(climate_response_obligation__mitigation_priority, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(climate_response_obligation__mitigation_priority, 'none', 1).
narrative_ontology:epsilon_provenance(climate_response_obligation__mitigation_priority, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(climate_response_obligation__mitigation_priority_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(climate_response_obligation__mitigation_priority, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(climate_response_obligation__mitigation_priority_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The constraint is claimed as a tangled rope because it has both properties the type names: a genuine coordination function (a shared atmospheric budget, common accounting, pooled catastrophic risk) and asymmetric extraction through the same structure (concentrated transition costs on current payers, deferred benefits to the absent, material rents to clean-energy capital), and it cannot persist without active enforcement. Extractiveness at 0.58 reflects real, concentrated transition costs rather than a predatory rate; suppression at 0.52 reflects mandates, pricing, and permitting, which are substantial but far from the coercion of a snare; theater at 0.46 reflects the gap between pledged targets and delivered reductions, which has grown as the regime matured. Accessibility collapse is moderate (0.42) because technical alternatives exist and the constraint's hold is political, not physical; resistance is high (0.64) because fossil capital, energy consumers, and burden-bearing treasuries all push back. The measurement series share one time grid (0, 5, 10, 15, 20, 25, 30) so every tracked metric is authored at every examined point: extraction and enforcement both rise as the regime builds machinery while cumulative emissions keep transferring harm forward, and the theater ratio rises fastest, which is the signature of a maturing compliance apparatus outrunning its functional output.
 *
 * PERSPECTIVAL GAP:
 *   The seats should compute very differently. Future generations sit at the beneficiary extreme with trapped exit - the constraint subsidizes them in expectation while extracting nothing from them now. Fossil capital sits at a high target value with constrained exit, yet retains agenda access, so its experience is of expropriation by a regime it still partly shapes. Energy-poor households and fossil workers carry the highest effective extraction: powerless, trapped, with no compensation capacity. Clean-energy capital sits near the beneficiary end despite holding power, because the constraint opens markets to it. Global North treasuries and treaty bodies are the ambiguous middle: they set the rules and pay for them, so they are neither clean targets nor clean beneficiaries. The engine computes this spread from the declared structure; the prose does not adjudicate it.
 *
 * DIRECTIONALITY LOGIC:
 *   Future generations are declared beneficiaries with trapped exit, which drives d toward 0 (full subsidy in expectation). Climate-vulnerable Southern populations are beneficiaries but constrained, so their d sits nearer the middle: they collect avoided harm and also absorb transition costs. Clean-energy capital is a beneficiary with mobile exit, keeping d low even though it is powerful. Fossil capital, fossil workers, energy-poor households, and Global North treasuries are declared victims, which drives their d upward: the first because stranded assets are imposed on it, the second and third because they are trapped and powerless, the fourth because it is institutionally constrained to pay. No directionality override is authored: the beneficiary and victim sets plus exit options already differentiate the seats, and an override keyed to a power atom would smear together powerful beneficiaries (clean energy) and powerful payers (fossil capital).
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem is live, so this is not a piton: the atmospheric commons is still unmanaged and the harm is still accumulating. The classification question is rather whether the arrangement is a rope (genuine coordination, participants net beneficiaries) or a snare (coordination as cover for extraction). The tangled-rope reading is the honest middle: the coordination is real - accounting standards, risk pooling, and treaty expectations genuinely reduce collective-action cost - while the incidence is asymmetric, with costs concentrated on powerless present payers and gains deferred to absent beneficiaries or captured by clean-energy capital. Treating it as pure rope would ignore the concentration of costs; treating it as pure snare would ignore that the payers are not the intended beneficiaries and that the arrangement's stated purpose is harm prevention, not rent extraction. The high resistance score is what distinguishes this from a piton: people fight the constraint, which means it is doing something.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where exactly do the three readings of climate_response_obligation diverge structurally - in the beneficiary set, the burden incidence, or the object of the obligation?',
    'Cross-reading comparison once the sibling stories are compiled: compare beneficiary/victim sets, directionality spreads, and the stated coordination function across the family.',
    'If the readings converge on the same burden structure, the kernel decomposition adds little; if they diverge, the family captures a genuine contest over who owes what to whom.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Locates the disagreement among the mitigation, adaptation, and degrowth readings of the climate response obligation.').

omega_variable(
    discount_rate_weight_on_future_generations,
    'What weight should future welfare receive relative to present consumption?',
    'Normative deliberation rather than measurement; sensitivity analysis across discount rates shows how much of the mitigation claim depends on the choice.',
    'A high discount rate dissolves much of the mitigation obligation into ordinary investment; a low one makes rapid decarbonization overwhelming relative to any present cost.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(discount_rate_weight_on_future_generations, preference, 'The social discount rate determines how much present cost is justified by future avoided harm.').

omega_variable(
    transition_cost_incidence,
    'Do carbon prices and mandates fall regressively on energy-poor households, or are they offset by transfers, rebates, and health benefits?',
    'Household-level incidence studies plus evaluation of existing rebate and dividend designs across jurisdictions.',
    'If regressive and uncompensated, the payer set is larger and the extraction more asymmetric; if progressive, the tangled rope has a substantially stronger coordination component.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(transition_cost_incidence, empirical, 'Whether the transition''s costs are borne by those least able to pay.').

omega_variable(
    stranded_asset_compensation,
    'How much fossil capital is actually impaired versus made whole through subsidies, bailouts, and accounting allowances?',
    'Disclosure of reserves and impairment charges combined with public subsidy accounting.',
    'If compensation is large, fossil capital''s declared victim position is partly nominal and its directionality should move toward the beneficiary end, weakening the asymmetric-extraction reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(stranded_asset_compensation, empirical, 'Whether the stranded-asset burden on fossil capital is real or compensated.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(climate_response_obligation__mitigation_priority, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(clim_tr_t0, climate_response_obligation__mitigation_priority, theater_ratio, 0, 0.12).
narrative_ontology:measurement(clim_tr_t5, climate_response_obligation__mitigation_priority, theater_ratio, 5, 0.16).
narrative_ontology:measurement(clim_tr_t10, climate_response_obligation__mitigation_priority, theater_ratio, 10, 0.21).
narrative_ontology:measurement(clim_tr_t15, climate_response_obligation__mitigation_priority, theater_ratio, 15, 0.26).
narrative_ontology:measurement(clim_tr_t20, climate_response_obligation__mitigation_priority, theater_ratio, 20, 0.32).
narrative_ontology:measurement(clim_tr_t25, climate_response_obligation__mitigation_priority, theater_ratio, 25, 0.39).
narrative_ontology:measurement(clim_tr_t30, climate_response_obligation__mitigation_priority, theater_ratio, 30, 0.46).

% Extraction over time
narrative_ontology:measurement(clim_be_t0, climate_response_obligation__mitigation_priority, base_extractiveness, 0, 0.36).
narrative_ontology:measurement(clim_be_t5, climate_response_obligation__mitigation_priority, base_extractiveness, 5, 0.41).
narrative_ontology:measurement(clim_be_t10, climate_response_obligation__mitigation_priority, base_extractiveness, 10, 0.45).
narrative_ontology:measurement(clim_be_t15, climate_response_obligation__mitigation_priority, base_extractiveness, 15, 0.49).
narrative_ontology:measurement(clim_be_t20, climate_response_obligation__mitigation_priority, base_extractiveness, 20, 0.52).
narrative_ontology:measurement(clim_be_t25, climate_response_obligation__mitigation_priority, base_extractiveness, 25, 0.55).
narrative_ontology:measurement(clim_be_t30, climate_response_obligation__mitigation_priority, base_extractiveness, 30, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(clim_su_t0, climate_response_obligation__mitigation_priority, suppression_requirement, 0, 0.18).
narrative_ontology:measurement(clim_su_t5, climate_response_obligation__mitigation_priority, suppression_requirement, 5, 0.24).
narrative_ontology:measurement(clim_su_t10, climate_response_obligation__mitigation_priority, suppression_requirement, 10, 0.3).
narrative_ontology:measurement(clim_su_t15, climate_response_obligation__mitigation_priority, suppression_requirement, 15, 0.35).
narrative_ontology:measurement(clim_su_t20, climate_response_obligation__mitigation_priority, suppression_requirement, 20, 0.41).
narrative_ontology:measurement(clim_su_t25, climate_response_obligation__mitigation_priority, suppression_requirement, 25, 0.47).
narrative_ontology:measurement(clim_su_t30, climate_response_obligation__mitigation_priority, suppression_requirement, 30, 0.52).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(climate_response_obligation__mitigation_priority, resource_allocation).
narrative_ontology:affects_constraint(climate_response_obligation__mitigation_priority, climate_response_obligation__adaptation_priority).
narrative_ontology:affects_constraint(climate_response_obligation__mitigation_priority, climate_response_obligation__degrowth_reading).

% DUAL FORMULATION NOTE:
% The climate response obligation decomposes into three readings that share a kernel but not an epsilon. Mitigation priority influences adaptation priority (less warming means less residual adaptation burden) and coexists with degrowth (both seek rapid decarbonization by different means). Mitigation priority measures the standing arrangement's burden-shifting; adaptation priority would measure the cost of accepting warming; degrowth would measure material throughput.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

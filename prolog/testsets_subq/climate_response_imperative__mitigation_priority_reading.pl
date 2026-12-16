% ============================================================================
% CONSTRAINT STORY: climate_response_imperative__mitigation_priority_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_climate_response_imperative__mitigation_priority_reading, []).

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
 *   constraint_id: climate_response_imperative__mitigation_priority_reading
 *   human_readable: Mitigation-First Climate Response Architecture (market-and-innovation reading)
 *   domain: climate policy/political economy/intergenerational justice
 *
 * SUMMARY:
 *   The mitigation-priority reading holds that climate response is primarily
 *   emissions reduction, achieved through technological innovation and market
 *   mechanisms, with adaptation as a residual claim on whatever remains. This
 *   is one reading of the climate_response_imperative kernel, not the kernel
 *   itself. The constraint it instantiates is the mitigation-first
 *   architecture: carbon markets and offset registries, subsidy and
 *   tax-credit pipelines, pledge-and-review targets, and an adaptation
 *   finance channel sized as a remainder. Assessed by the reading's own
 *   lights, the arrangement does coordinate a real global-pool problem, and
 *   it also transfers: innovation sectors and market intermediaries capture
 *   the revenue streams, exposed regions absorb the deferred adaptation
 *   backlog, and future generations inherit both. The reading's structural
 *   signature is its dependence on carbon dioxide removal that is not yet
 *   demonstrated at scale to close the accounting gap.
 *
 * KEY AGENTS:
 *   - industrialized_state_governments: agenda setter (institutional/constrained) - administer the mitigation/adaptation split
 *   - global_north_innovation_sectors: primary beneficiary (powerful/mobile) - collect subsidies, IP and market rents
 *   - carbon_market_intermediaries: beneficiary (organized/mobile) - collect transaction and verification fees
 *   - climate_vulnerable_regions: primary target (powerless/trapped) - absorb deferred adaptation damages
 *   - future_generations: target (powerless/trapped) - inherit the adaptation backlog and the CDR ledger
 *   - low_income_energy_consumers: target (powerless/constrained) - bear regressive carbon-price incidence
 *   - climate_justice_movement: excluded (organized/constrained) - would reorder priorities but is outside the rule-setting
 *   - climate_policy_analysts: analytical observer (analytical/analytical) - model the split and the discount rates
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(climate_response_imperative__mitigation_priority_reading, 0.62).
domain_priors:suppression_score(climate_response_imperative__mitigation_priority_reading, 0.6).
domain_priors:theater_ratio(climate_response_imperative__mitigation_priority_reading, 0.55).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(climate_response_imperative__mitigation_priority_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(climate_response_imperative__mitigation_priority_reading, suppression_requirement, 0.6).
narrative_ontology:constraint_metric(climate_response_imperative__mitigation_priority_reading, theater_ratio, 0.55).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(climate_response_imperative__mitigation_priority_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(climate_response_imperative__mitigation_priority_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(climate_response_imperative__mitigation_priority_reading, tangled_rope).
narrative_ontology:human_readable(climate_response_imperative__mitigation_priority_reading, "Mitigation-First Climate Response Architecture (market-and-innovation reading)").
narrative_ontology:topic_domain(climate_response_imperative__mitigation_priority_reading, "climate policy/political economy/intergenerational justice").

domain_priors:requires_active_enforcement(climate_response_imperative__mitigation_priority_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(climate_response_imperative__mitigation_priority_reading, 'd0f00c4e-328a-480e-aa39-997c11b1fab4').
narrative_ontology:cs_kernel_codification('d0f00c4e-328a-480e-aa39-997c11b1fab4', formalized).
narrative_ontology:cs_authority_grounding('d0f00c4e-328a-480e-aa39-997c11b1fab4', expertise).
narrative_ontology:cs_interpretation_layer_present('d0f00c4e-328a-480e-aa39-997c11b1fab4').
narrative_ontology:cs_reading_relation('d0f00c4e-328a-480e-aa39-997c11b1fab4', climate_response_imperative__adaptation_priority_reading, coexists_with).
narrative_ontology:cs_reading_relation('d0f00c4e-328a-480e-aa39-997c11b1fab4', climate_response_imperative__degrowth_reading, coexists_with).
narrative_ontology:cs_axiom('d0f00c4e-328a-480e-aa39-997c11b1fab4', foundational, cumulative_emissions_drive_damages).
narrative_ontology:cs_axiom_status(cumulative_emissions_drive_damages, holdable).
narrative_ontology:cs_axiom_grounding('d0f00c4e-328a-480e-aa39-997c11b1fab4', cumulative_emissions_drive_damages, empirically_contingent).
narrative_ontology:cs_axiom('d0f00c4e-328a-480e-aa39-997c11b1fab4', foundational, market_innovation_scales_faster_than_lifestyle_change).
narrative_ontology:cs_axiom_status(market_innovation_scales_faster_than_lifestyle_change, holdable).
narrative_ontology:cs_axiom_grounding('d0f00c4e-328a-480e-aa39-997c11b1fab4', market_innovation_scales_faster_than_lifestyle_change, instrumental).
narrative_ontology:cs_axiom('d0f00c4e-328a-480e-aa39-997c11b1fab4', secondary, carbon_pricing_alone_suffices).
narrative_ontology:cs_axiom_status(carbon_pricing_alone_suffices, overridden).
narrative_ontology:cs_axiom_grounding('d0f00c4e-328a-480e-aa39-997c11b1fab4', carbon_pricing_alone_suffices, instrumental).
narrative_ontology:cs_reference_frame('d0f00c4e-328a-480e-aa39-997c11b1fab4', carbon_budget_first_framework).
narrative_ontology:cs_drift_state('d0f00c4e-328a-480e-aa39-997c11b1fab4', post_paris_implementation_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('d0f00c4e-328a-480e-aa39-997c11b1fab4', '').
narrative_ontology:cs_kernel_id(climate_response_imperative__mitigation_priority_reading, climate_response_imperative).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(climate_response_imperative__mitigation_priority_reading, global_north_innovation_sectors).
narrative_ontology:constraint_beneficiary(climate_response_imperative__mitigation_priority_reading, carbon_market_intermediaries).
narrative_ontology:constraint_victim(climate_response_imperative__mitigation_priority_reading, future_generations).
narrative_ontology:constraint_victim(climate_response_imperative__mitigation_priority_reading, climate_vulnerable_regions).
narrative_ontology:constraint_victim(climate_response_imperative__mitigation_priority_reading, low_income_energy_consumers).
narrative_ontology:constraint_vindicates(climate_response_imperative__mitigation_priority_reading, carbon_budget_primacy_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Set the carbon-market rules, pledge-and-review targets, subsidy programs and adaptation finance levels, and hold the pen on the mitigation/adaptation split. They host the innovation sectors that collect the mitigation revenue streams and they also pay for the adaptation their most exposed regions require. Leaving the regime means losing market access, diplomatic standing and the accounting language their domestic policy is written in.
narrative_ontology:constraint_stakeholder(climate_response_imperative__mitigation_priority_reading, industrialized_state_governments, agenda_setter,
    institutional, generational, constrained, national).

% Clean-technology manufacturers, intellectual-property holders, renewable asset owners and project developers concentrated in Global North economies. Subsidies, tax credits, carbon-market revenue and licensing income flow to them, and the stream scales with how much of the response is booked as mitigation. They can relocate production, shift capital and litigate; their position does not depend on adaptation being funded.
narrative_ontology:constraint_stakeholder(climate_response_imperative__mitigation_priority_reading, global_north_innovation_sectors, beneficiary,
    powerful, biographical, mobile, global).

% Verifiers, brokers, registry operators and offset developers who earn fees on every credit issued and transferred. Their product is the accounting bridge that lets governments claim mitigation while the physical abatement is often uncertain, located elsewhere, or would have happened anyway. They follow the next market to whichever jurisdiction hosts it.
narrative_ontology:constraint_stakeholder(climate_response_imperative__mitigation_priority_reading, carbon_market_intermediaries, beneficiary,
    organized, biographical, mobile, global).

% Exposed coastal, arid and small-island populations who absorb the realized damages of every year adaptation is deferred. They receive a residual share of climate finance, compete for it through project applications, and are asked to build resilience with a fraction of what is spent on mitigation. Emigration is costly and often closed; the damages arrive whether or not mitigation succeeds.
narrative_ontology:constraint_stakeholder(climate_response_imperative__mitigation_priority_reading, climate_vulnerable_regions, payer,
    powerless, generational, trapped, regional).

% Have no seat at any table. They inherit the unfunded adaptation backlog, the pledged-but-undelivered mitigation, and the carbon-dioxide-removal ledger that mitigation-first accounting has booked against their future. They cannot pay, refuse or negotiate, and their damages are weighted by discount rates they had no part in choosing.
narrative_ontology:constraint_stakeholder(climate_response_imperative__mitigation_priority_reading, future_generations, payer,
    powerless, generational, trapped, universal).

% Bear fuel, heating and electricity cost increases as a share of income several times the average, while rebate and compensation design tends to serve industrial and middle-income claimants more reliably. They do not set the electricity mix or the retrofit schedule; they can absorb the cost, fall into arrears, or protest.
narrative_ontology:constraint_stakeholder(climate_response_imperative__mitigation_priority_reading, low_income_energy_consumers, payer,
    powerless, biographical, constrained, national).

% Advocates for adaptation parity, loss-and-damage reparations and degrowth. They are admitted to negotiations as observers and consultative stakeholders, but they sit outside the bodies that fix the mitigation/adaptation split and the accounting rules. Their proposals would reorder the architecture's priorities, and they are not in the room where the priorities are set.
narrative_ontology:constraint_stakeholder(climate_response_imperative__mitigation_priority_reading, climate_justice_movement, excluded,
    organized, biographical, constrained, global).

% Integrated-assessment modelers, IPCC assessors and policy economists who quantify the split, the social cost of carbon and the CDR assumptions. They neither collect the rents nor bear the damages; their models are the shared ledger the other seats argue over, and their assumptions move the numbers the others cite.
narrative_ontology:constraint_stakeholder(climate_response_imperative__mitigation_priority_reading, climate_policy_analysts, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(climate_response_imperative__mitigation_priority_reading, global_north_innovation_sectors).
narrative_ontology:fixing_cost_class(climate_response_imperative__mitigation_priority_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: The atmosphere is a shared sink with no owner: without a common measuring standard, a price or limit, and a way to finance transition, every country and firm has an incentive to free-ride on everyone else's restraint. The architecture coordinates measurement and reporting, allocates a carbon budget across states, pools finance, and diffuses low-carbon technology across borders.
% TRANSFER_FUNCTION: It moves money, work, attention and risk: subsidies, tax credits and carbon-market revenue flow to Global North innovation sectors and intermediaries; residual adaptation finance flows to exposed regions; the unfunded adaptation backlog and the speculative CDR liability transfer to future generations; and carbon-price costs fall regressively on low-income consumers.
% ABSENT_VOICES: Future generations have no seat at any table; climate-vulnerable regions are present but structurally outvoted in the bodies that set the mitigation/adaptation split; the degrowth and climate-justice movements hold observer status only. Non-human species are not represented at all.
% DISAPPEARANCE_RATIONALE: If the mitigation-first architecture vanished overnight, carbon markets and offset registries would clear, subsidy streams to clean technology would stop, national reporting obligations would lapse, and the adaptation finance channel would lose its donor drumbeat. Emissions would not simply return to baseline, but the capital allocation, the accounting language and the diplomatic venue through which climate response happens would all reorganize. The physical problem would remain and some other coordination would have to emerge in its place.
% FOUNDING_PROBLEM: Greenhouse-gas emissions are a global commons externality: the atmosphere has no owner, the harms are cumulative and unevenly distributed, and no single state or firm can be excluded from emitting or from benefiting from emissions.
% FOUNDING_PROBLEM_CORROBORATION: Atmospheric measurement agencies and IPCC Working Group I attest the physical problem from outside the benefiting parties; vulnerable-region governments and adaptation researchers attest that its adaptation dimension remains unattended. The innovation sectors also attest it, but their testimony is self-interested, so the physical observation record is the load-bearing corroboration.
narrative_ontology:disappearance_verdict(climate_response_imperative__mitigation_priority_reading, world_rearranges).
narrative_ontology:founding_problem_status(climate_response_imperative__mitigation_priority_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(climate_response_imperative__mitigation_priority_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(climate_response_imperative__mitigation_priority_reading, 'none', 1).
narrative_ontology:epsilon_provenance(climate_response_imperative__mitigation_priority_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(climate_response_imperative__mitigation_priority_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(climate_response_imperative__mitigation_priority_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(climate_response_imperative__mitigation_priority_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored as descriptively true of the standing arrangement, independently of the claimed type. Extractiveness (0.62) reflects the policy-design transfer rather than the existence of the coordination: the mitigation/adaptation split is set by the parties who capture the mitigation revenue, and the residual status of adaptation means its costs are deferred rather than priced. Suppression (0.60) is structural rather than violent: financing conditionality, intellectual-property regimes, market architecture and the marginalization of degrowth and adaptation-parity proposals in the negotiating agenda keep alternatives from being funded. Theater (0.55) rises across the interval as net-zero pledges and CDR promises take over the accounting while gross emissions decline slowly. Accessibility collapse (0.45) is moderate because adaptation, degrowth and climate-justice alternatives remain articulated and technically available; resistance (0.55) is substantial because exposed regions and justice movements actively contest the split. The time series run on one shared grid (0, 6, 12, 18, 24, 30) so no metric is sampled on a different clock.
 *
 * PERSPECTIVAL GAP:
 *   From the agenda setter's seat and the innovation sector's seat the arrangement reads as coordination: a shared carbon budget, a price signal and a technology pipeline that would be impossible to organize otherwise. From the exposed-region, low-income-consumer and future-generation seats the same structure reads as an enforced allocation in which the party that benefits sets the discount rate applied to the party that pays. The engine computes this divergence from the power and exit declarations; the authored claim does not adjudicate it.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are declared where revenue streams land: global_north_innovation_sectors (subsidies, IP, asset ownership) and carbon_market_intermediaries (transaction and verification fees), both with mobile exit, so derivation places them near the beneficiary end. Victims are declared where costs land: future_generations (trapped, powerless, universal scope), climate_vulnerable_regions (trapped, powerless, regional scope, realized damages) and low_income_energy_consumers (constrained, national scope, regressive incidence). Trapped powerless targets sit nearest the full-target end; the consumers' constrained position softens their d relative to the other two. Governments are declared as agenda setters rather than beneficiaries: they administer the split and bear some of both sides, and their exit is constrained by the regime they maintain.
 *
 * MANDATROPHY ANALYSIS:
 *   The arrangement's mandate has not died: the founding problem is live and independently attested. What is at issue is function drift rather than obsolescence - as CDR promises and market accounting grow, a larger share of activity maintains the split rather than reducing concentrations. The classification does not resolve that: tangled_rope records that coordination and extraction are carried by the same structure, and the forensic questions (offset additionality, CDR dependence, the valuation of residual adaptation) are routed to omegas rather than settled by the metrics. If CDR at scale proves infeasible and offsets prove non-additional, the coordination component shrinks toward the extraction component and the metrics would move toward snare; if the technology delivers and adaptation is adequately funded, they would move toward rope.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement between this reading and its siblings actually located, and would a sibling reading change the constraint''s structure rather than only its emphasis?',
    'Structural comparison across the three readings of climate_response_imperative: check whether the adaptation_priority_reading moves vulnerable regions from the victim set to the beneficiary set of priority, and whether the degrowth_reading moves market mechanisms from the coordination term to the extraction term.',
    'If the sibling readings relocate agents between beneficiary and victim sets, the kernel''s contested element is the allocation boundary rather than the imperative itself; if they only change emphasis, the kernel is closer to a single constraint with framing variance.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'This constraint is one reading (mitigation_priority_reading) of the climate_response_imperative kernel; siblings are adaptation_priority_reading and degrowth_reading.').

omega_variable(
    cdr_dependence,
    'How much of the mitigation pathway is booked against carbon dioxide removal that is not yet demonstrated at scale?',
    'Deployment and cost data for DACCS, BECCS and enhanced weathering against the residual emissions embedded in net-zero pledges and 1.5C-aligned pathways.',
    'If CDR underdelivers, the mitigation-first split converts deferred adaptation into realized damages inherited by future generations, raising extractiveness and shifting the constraint toward snare; if it delivers, the coordination component strengthens.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(cdr_dependence, empirical, 'Reliance on unproven CDR technologies to close the mitigation accounting gap.').

omega_variable(
    offset_additionality,
    'Do carbon-market credits retire emissions that would otherwise have occurred, or do they transfer accounting claims and rents?',
    'Independent counterfactual evaluation of offset projects (baselines, leakage, permanence) across the major registries.',
    'Non-additional credits would mean the market transfers rents without reducing concentrations, raising extractiveness; demonstrated additionality would support the coordination reading of the same mechanism.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(offset_additionality, empirical, 'Whether carbon-market transfers represent physical abatement or accounting.').

omega_variable(
    adaptation_residual_valuation,
    'Is adaptation as residual an efficiency judgment, or a distributional choice concealed by a social discount rate?',
    'Comparison of marginal returns on adaptation in exposed regions against marginal mitigation cost at the discount rates embedded in integrated assessment models, repeated under alternative intergenerational weightings.',
    'If adaptation returns dominate at the margin for exposed regions under equal intergenerational weighting, the split is extraction rather than allocation and the victim set expands; if mitigation dominates, the residual framing is defensible.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(adaptation_residual_valuation, preference, 'Whether the mitigation/adaptation split is efficient allocation or a discounting choice.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(climate_response_imperative__mitigation_priority_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(clim_tr_t0, climate_response_imperative__mitigation_priority_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(clim_tr_t6, climate_response_imperative__mitigation_priority_reading, theater_ratio, 6, 0.27).
narrative_ontology:measurement(clim_tr_t12, climate_response_imperative__mitigation_priority_reading, theater_ratio, 12, 0.35).
narrative_ontology:measurement(clim_tr_t18, climate_response_imperative__mitigation_priority_reading, theater_ratio, 18, 0.42).
narrative_ontology:measurement(clim_tr_t24, climate_response_imperative__mitigation_priority_reading, theater_ratio, 24, 0.49).
narrative_ontology:measurement(clim_tr_t30, climate_response_imperative__mitigation_priority_reading, theater_ratio, 30, 0.55).

% Extraction over time
narrative_ontology:measurement(clim_be_t0, climate_response_imperative__mitigation_priority_reading, base_extractiveness, 0, 0.42).
narrative_ontology:measurement(clim_be_t6, climate_response_imperative__mitigation_priority_reading, base_extractiveness, 6, 0.47).
narrative_ontology:measurement(clim_be_t12, climate_response_imperative__mitigation_priority_reading, base_extractiveness, 12, 0.52).
narrative_ontology:measurement(clim_be_t18, climate_response_imperative__mitigation_priority_reading, base_extractiveness, 18, 0.56).
narrative_ontology:measurement(clim_be_t24, climate_response_imperative__mitigation_priority_reading, base_extractiveness, 24, 0.59).
narrative_ontology:measurement(clim_be_t30, climate_response_imperative__mitigation_priority_reading, base_extractiveness, 30, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(clim_su_t0, climate_response_imperative__mitigation_priority_reading, suppression_requirement, 0, 0.35).
narrative_ontology:measurement(clim_su_t6, climate_response_imperative__mitigation_priority_reading, suppression_requirement, 6, 0.41).
narrative_ontology:measurement(clim_su_t12, climate_response_imperative__mitigation_priority_reading, suppression_requirement, 12, 0.46).
narrative_ontology:measurement(clim_su_t18, climate_response_imperative__mitigation_priority_reading, suppression_requirement, 18, 0.51).
narrative_ontology:measurement(clim_su_t24, climate_response_imperative__mitigation_priority_reading, suppression_requirement, 24, 0.56).
narrative_ontology:measurement(clim_su_t30, climate_response_imperative__mitigation_priority_reading, suppression_requirement, 30, 0.6).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(climate_response_imperative__mitigation_priority_reading, resource_allocation).
narrative_ontology:affects_constraint(climate_response_imperative__mitigation_priority_reading, climate_response_imperative__adaptation_priority_reading).
narrative_ontology:affects_constraint(climate_response_imperative__mitigation_priority_reading, climate_response_imperative__degrowth_reading).

% DUAL FORMULATION NOTE:
% Constraint family decomposition of the climate_response_imperative kernel into three readings. This file is the mitigation_priority_reading; the adaptation_priority_reading and degrowth_reading are separate constraints with their own epsilon, beneficiary/victim structure and stakeholder surface. They are linked rather than merged because the readings differ structurally - who is prioritized, who is a beneficiary, and whether market mechanisms are the solution or the mechanism of extraction - and a single story averaged across them would have no stable epsilon.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

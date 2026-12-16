% ============================================================================
% CONSTRAINT STORY: climate_response_imperative__degrowth_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_climate_response_imperative__degrowth_reading, []).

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
 *   constraint_id: climate_response_imperative__degrowth_reading
 *   human_readable: Global-North Structural Transformation Requirement (Degrowth Reading of the Climate Response Imperative)
 *   domain: climate_policy/political_economy/intergenerational_justice
 *
 * SUMMARY:
 *   The degrowth reading of the climate response imperative holds that
 *   meeting the imperative requires structural economic transformation in the
 *   Global North: reduced material consumption, redistribution, and
 *   post-growth institutions, which together enable both mitigation and
 *   adaptation. This story authors that requirement as the constraint. The
 *   requirement coordinates the atmosphere as a shared carbon budget and is
 *   paid for by present-day Global North households (consumption and working
 *   time) and by carbon-sector workers and capital, while its gains accrue to
 *   future generations and to Global South populations. The reference point
 *   for extractiveness is the standing arrangement under contest as this
 *   reading assesses it: the growth-dependent provisioning system that the
 *   requirement binds, and the burden the requirement places on those it
 *   governs. The reading's endorsed steady state (a post-growth economy with
 *   universal provision) is not the reference point.
 *
 * KEY AGENTS:
 *   - global_north_consumers: primary payer (organized/biographical/constrained) - bears reduced consumption and restructured working time
 *   - future_generations: primary beneficiary (powerless/generational/trapped) - inherits the carbon budget and climate damages
 *   - global_south_populations: beneficiary (moderate/generational/constrained) - gains from demand reduction and finance, exposed to damages
 *   - post_growth_policy_coalition: agenda setter (moderate/biographical/constrained) - formulates and presses the program
 *   - global_north_governments: agenda setter and payer (institutional/generational/constrained) - administers policy under growth discipline
 *   - incumbent_carbon_capital: displaced payer (powerful/generational/mobile) - resists through lobbying and capital mobility
 *   - carbon_sector_workers: payer (moderate/biographical/constrained) - jobs under managed decline, pivotal unions
 *   - carbon_removal_developers: excluded (moderate/biographical/mobile) - contest the elimination of CDR
 *   - ipcc_assessment_process: analytical observer (institutional/generational/analytical) - supplies the shared evidence base
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(climate_response_imperative__degrowth_reading, 0.62).
domain_priors:suppression_score(climate_response_imperative__degrowth_reading, 0.58).
domain_priors:theater_ratio(climate_response_imperative__degrowth_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(climate_response_imperative__degrowth_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(climate_response_imperative__degrowth_reading, suppression_requirement, 0.58).
narrative_ontology:constraint_metric(climate_response_imperative__degrowth_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(climate_response_imperative__degrowth_reading, accessibility_collapse, 0.52).
narrative_ontology:constraint_metric(climate_response_imperative__degrowth_reading, resistance, 0.78).

% --- Constraint claim ---
narrative_ontology:constraint_claim(climate_response_imperative__degrowth_reading, tangled_rope).
narrative_ontology:human_readable(climate_response_imperative__degrowth_reading, "Global-North Structural Transformation Requirement (Degrowth Reading of the Climate Response Imperative)").
narrative_ontology:topic_domain(climate_response_imperative__degrowth_reading, "climate_policy/political_economy/intergenerational_justice").

domain_priors:requires_active_enforcement(climate_response_imperative__degrowth_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(climate_response_imperative__degrowth_reading, 'a7ef86e4-44ce-4fd9-a6a7-91de028a4612').
narrative_ontology:cs_kernel_codification('a7ef86e4-44ce-4fd9-a6a7-91de028a4612', formalized).
narrative_ontology:cs_authority_grounding('a7ef86e4-44ce-4fd9-a6a7-91de028a4612', expertise).
narrative_ontology:cs_interpretation_layer_present('a7ef86e4-44ce-4fd9-a6a7-91de028a4612').
narrative_ontology:cs_reading_relation('a7ef86e4-44ce-4fd9-a6a7-91de028a4612', climate_response_imperative__mitigation_priority_reading, influences).
narrative_ontology:cs_reading_relation('a7ef86e4-44ce-4fd9-a6a7-91de028a4612', climate_response_imperative__adaptation_priority_reading, coexists_with).
narrative_ontology:cs_axiom('a7ef86e4-44ce-4fd9-a6a7-91de028a4612', foundational, growth_based_mitigation_cannot_meet_the_carbon_budget).
narrative_ontology:cs_axiom_status(growth_based_mitigation_cannot_meet_the_carbon_budget, holdable).
narrative_ontology:cs_axiom_grounding('a7ef86e4-44ce-4fd9-a6a7-91de028a4612', growth_based_mitigation_cannot_meet_the_carbon_budget, empirically_contingent).
narrative_ontology:cs_axiom('a7ef86e4-44ce-4fd9-a6a7-91de028a4612', foundational, northern_consumption_reduction_is_justice_required).
narrative_ontology:cs_axiom_status(northern_consumption_reduction_is_justice_required, holdable).
narrative_ontology:cs_axiom_grounding('a7ef86e4-44ce-4fd9-a6a7-91de028a4612', northern_consumption_reduction_is_justice_required, deontological).
narrative_ontology:cs_axiom('a7ef86e4-44ce-4fd9-a6a7-91de028a4612', secondary, sufficiency_without_redistribution_is_adequate).
narrative_ontology:cs_axiom_status(sufficiency_without_redistribution_is_adequate, overridden).
narrative_ontology:cs_axiom_grounding('a7ef86e4-44ce-4fd9-a6a7-91de028a4612', sufficiency_without_redistribution_is_adequate, instrumental).
narrative_ontology:cs_reference_frame('a7ef86e4-44ce-4fd9-a6a7-91de028a4612', sufficiency_within_biophysical_limits).
narrative_ontology:cs_drift_state('a7ef86e4-44ce-4fd9-a6a7-91de028a4612', contemporary_growth_lock_in, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('a7ef86e4-44ce-4fd9-a6a7-91de028a4612', '').
narrative_ontology:cs_kernel_id(climate_response_imperative__degrowth_reading, climate_response_imperative).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(climate_response_imperative__degrowth_reading, future_generations).
narrative_ontology:constraint_beneficiary(climate_response_imperative__degrowth_reading, global_south_populations).
narrative_ontology:constraint_victim(climate_response_imperative__degrowth_reading, global_north_consumers).
narrative_ontology:constraint_victim(climate_response_imperative__degrowth_reading, carbon_sector_workers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(climate_response_imperative__degrowth_reading, global_north_consumers).
narrative_ontology:constraint_victim(climate_response_imperative__degrowth_reading, global_north_governments).
narrative_ontology:constraint_victim(climate_response_imperative__degrowth_reading, incumbent_carbon_capital).
narrative_ontology:constraint_vindicates(climate_response_imperative__degrowth_reading, biophysical_limits_primacy).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Households in high-income economies whose consumption basket, housing, diet, and working time would be restructured under the transformation requirement. They give up material throughput and disposable income and receive expanded public provision and shorter hours in return; the incidence is uneven, with high-consumption strata giving up more and low-income households potentially gaining through services and transfers. They cannot opt out of a shared carbon budget, and exit would mean emigration or buying into a private high-consumption enclave.
narrative_ontology:constraint_stakeholder(climate_response_imperative__degrowth_reading, global_north_consumers, payer,
    organized, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(climate_response_imperative__degrowth_reading, global_north_consumers, beneficiary).

% People not yet born who inherit whatever carbon budget and climate damages remain. They cannot negotiate, consent, or exit; the benefit they receive from present consumption reduction is deferred and uncertain in magnitude, but it is the benefit the requirement exists to deliver. Their interests are represented only by advocates who do not bear their costs or gains.
narrative_ontology:constraint_stakeholder(climate_response_imperative__degrowth_reading, future_generations, beneficiary,
    powerless, generational, trapped, global).

% Communities in lower-income countries that gain from Northern demand reduction and from redistributed finance, while also absorbing climate damages that adaptation must address. They have moral standing and negotiating blocs but limited agenda-setting power inside Northern domestic politics; their exposure to harm is immediate even where the benefit of mitigation is slow.
narrative_ontology:constraint_stakeholder(climate_response_imperative__degrowth_reading, global_south_populations, beneficiary,
    moderate, generational, constrained, global).

% Ecological economists, movement organizations, and sympathetic municipal governments that formulate the transformation program and press it into policy. They administer little of it directly; their authority rests on the biophysical case, and their professional standing and identities are bound up with the program's advance. Leaving the program costs them a community and a career frame, but they control no budget that could implement it alone.
narrative_ontology:constraint_stakeholder(climate_response_imperative__degrowth_reading, post_growth_policy_coalition, agenda_setter,
    moderate, biographical, constrained, national).

% States that administer the actual policy instruments (carbon pricing, standards, transfers, public services) and would administer the transformation. They are disciplined by growth dependence: tax revenue, debt service, and electoral legitimacy track output and capital confidence, so they cannot fully implement the program even when rhetorically committed. Their exit from the arrangement would mean abandoning the climate regime they helped codify.
narrative_ontology:constraint_stakeholder(climate_response_imperative__degrowth_reading, global_north_governments, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(climate_response_imperative__degrowth_reading, global_north_governments, payer).

% Fossil-fuel and carbon-intensive firms whose assets lose value under the program. They resist through lobbying, litigation, and relocation of capital, and they can shift operations across jurisdictions faster than policy can follow. They are a concentrated loser with the highest organizational capacity to block, which is why the requirement's enforcement is aimed at them.
narrative_ontology:constraint_stakeholder(climate_response_imperative__degrowth_reading, incumbent_carbon_capital, payer,
    powerful, generational, mobile, global).

% Workers in extraction, refining, and heavy industry whose jobs are the direct object of managed decline. Their livelihoods depend on the transition provisions of the program (retraining, public employment, pension bridges), and their unions are pivotal: they can ally with the transformation coalition or with incumbents defending the status quo. Exit from a company town is costly and slow.
narrative_ontology:constraint_stakeholder(climate_response_imperative__degrowth_reading, carbon_sector_workers, payer,
    moderate, biographical, constrained, regional).

% Firms and researchers building engineered carbon removal who would contest the elimination of CDR from the response pathway. They argue their methods are measurable and needed for residual emissions; the requirement treats them as unproven and as a moral hazard that delays demand reduction. They are kept outside the program's design conversation while remaining eligible for other policy support.
narrative_ontology:constraint_stakeholder(climate_response_imperative__degrowth_reading, carbon_removal_developers, excluded,
    moderate, biographical, mobile, global).

% The scientific assessment bodies that synthesize evidence on mitigation and adaptation and publish demand-side potential estimates. They do not set the requirement but supply the numbers all seats cite; their reports give partial support to the sufficiency case while declining to endorse any single economic paradigm.
narrative_ontology:constraint_stakeholder(climate_response_imperative__degrowth_reading, ipcc_assessment_process, observer,
    institutional, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(climate_response_imperative__degrowth_reading, diffuse).
narrative_ontology:fixing_cost_class(climate_response_imperative__degrowth_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Manage the atmosphere as a shared finite carbon budget: decide who may emit, how much, and for what purpose, so that provisioning (food, housing, energy, care, mobility) is coordinated within biophysical limits instead of each household and firm free-riding on a common resource.
% TRANSFER_FUNCTION: Moves consumption capacity, working time, and asset value from present-day Global North households and carbon-intensive capital toward public services, redistribution, and lower material throughput; the deferred gains accrue to future generations and to Global South populations.
% ABSENT_VOICES: Future generations and non-human others cannot testify at all; Global South populations are represented in international negotiations but not in Northern domestic budget politics; carbon-sector workers speak mainly through unions that are split between transition and defence of the status quo. The carbon removal industry is excluded by design.
% DISAPPEARANCE_RATIONALE: If the transformation requirement vanished overnight, carbon-budget management machinery, working-time and public-service institutions, and the distributional transfers justified by intergenerational and North-South equity would reorganize around unimpeded growth: consumption would rise, the climate claim of Global South and future generations on Northern surplus would lose its vehicle, and the post-growth policy apparatus would dissolve into advocacy. Whether the resulting world is materially better or worse is disputed, but it would not be the same world.
% FOUNDING_PROBLEM: Growth-dependent provisioning in the Global North exhausts the carbon budget faster than human needs can be met, so that climate response built on continued growth either misses the budget or externalizes the cost onto Global South populations and future generations.
% FOUNDING_PROBLEM_CORROBORATION: IPCC AR6 WG3 corroborates the demand-side half (substantial mitigation potential in high-income countries through consumption change), and Global South negotiating blocs corroborate the equity half by contesting Northern carbon space. The causal claim that growth dependence itself is the binding constraint is attested mainly by ecological economists; mainstream growth economics and most Northern governments contest it, and the post-growth steady-state claim has no corroboration from outside the coalition.
narrative_ontology:disappearance_verdict(climate_response_imperative__degrowth_reading, world_rearranges).
narrative_ontology:founding_problem_status(climate_response_imperative__degrowth_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(climate_response_imperative__degrowth_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(climate_response_imperative__degrowth_reading, 'none', 1).
narrative_ontology:epsilon_provenance(climate_response_imperative__degrowth_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(climate_response_imperative__degrowth_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(climate_response_imperative__degrowth_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(climate_response_imperative__degrowth_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderately high (0.62) because the requirement asks for real material sacrifice from Northern households and displaces carbon capital; suppression (0.58) is high because the program depends on caps, rationing, and planning that foreclose market-routed pathways, including carbon removal. Accessibility collapse is moderate (0.52): alternatives persist politically even where the reading argues they collapse biophysically. Resistance is the highest metric (0.78): incumbents, growth-dependent states, and affected workers all push back. Theater is 0.42: a substantial share of current degrowth activity is advocacy, modelling, and municipal symbolism relative to implemented policy. The claimed type and the metrics are authored independently; the engine decides what each seat computes. All three tracked metrics share one time grid (0, 6, 12, 18, 24, 30, mapping to three decades of climate-regime development), so no metric is sampled on a grid another does not use. The rising suppression series tracks the enforcement capacity the requirement implies as carbon budgets tighten, not a claim that such capacity has already been built. On the commitment-system side: this reading's reference frame is sufficiency within biophysical limits; at the contemporary moment the drift is practice drift of substantial magnitude, unacknowledged by the authority structure, which recognizes ambition gaps but not growth dependence as their cause.
 *
 * PERSPECTIVAL GAP:
 *   From the payer seats the requirement is experienced as imposed sacrifice with deferred, uncertain returns: Northern households face higher effective prices, restructured work, and diminished consumption options, and carbon-sector workers face job loss. From the beneficiary seats it looks like an overdue claim on surplus: future generations and Global South populations receive mitigation and adaptation capacity they cannot purchase or negotiate. From the agenda-setter seats the same structure is a coordination project: the coalition sees the burden as justice-required, while governments see a policy they must administer under a growth discipline they cannot escape. The engine computes these divergences from power, exit, and role; the story does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Declared beneficiaries (future_generations, global_south_populations) sit near the beneficiary end; declared victims (global_north_consumers, carbon_sector_workers) sit near the target end. Incumbent carbon capital is a payer without victim standing: it bears asset losses but has mobile exit and concentrated power, so its derived value should sit below the trapped payers rather than at the target end. Governments are agenda setters constrained by growth dependence, so they sit near the middle. One override is authored: powerless seats here are beneficiaries (future generations), and their trapped exit would otherwise push the derivation toward the target end, misreading the absence of voice as extraction; the override sets d=0.1 for powerless.
 *
 * MANDATROPHY ANALYSIS:
 *   Classifying this requirement as pure coordination would hide the burden: Northern households and carbon workers give up real material goods, and the program requires coercive instruments, so the hybrid reading is the honest one. Classifying it as pure extraction would hide the genuine coordination: the carbon budget is a common-pool resource whose management no single actor can perform, and the beneficiaries are real. The receipt surface is deliberately piton-like: gain flow is diffuse (no seat captures the extraction; gains are deferred and public) and fixing cost is prohibitive (whoever could implement it bears costs vastly exceeding what they receive). That combination explains why the program persists as normative advocacy rather than implementation without making it a degraded shell: its coordination function is live and its enforcement is directed, not theatrical. The genealogy check is clean: the founding problem is contested rather than dead, so a world-rearranges verdict does not trigger the capture flag.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_relocation,
    'Which structural element does this reading fix that sibling readings of the same kernel relocate?',
    'Compare seat structures across the readings of climate_response_imperative: where each places the burden (Northern demand here; exposed regions under an adaptation-first reading; consumers and ratepayers under a market-mitigation reading) and whether technological substitution is treated as available.',
    'If a sibling reading''s pathway is feasible, the burden this reading places on Northern consumers is unnecessary rather than required, and the authored asymmetry disappears.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(kernel_reading_relocation, conceptual, 'Committer structure: one reading of a contested kernel, with the disagreement located in where the burden falls and whether substitution is available.').

omega_variable(
    cdr_and_decoupling_substitution,
    'Can engineered carbon removal at scale plus rapid decoupling deliver the carbon budget without Global North demand reduction?',
    'Observed decoupling rates against required rates, and demonstrated carbon removal cost, energy use, and storage at scale.',
    'If substitution works, the requirement''s extractiveness on Northern households is avoidable and the constraint is closer to an ideological commitment; if not, the burden is structurally necessary.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(cdr_and_decoupling_substitution, empirical, 'Whether substitution displaces the need for demand reduction.').

omega_variable(
    burden_incidence_within_global_north,
    'Does the transformation burden fall on Global North populations broadly or on high-consumption strata?',
    'Distributional incidence analysis of the instruments (carbon caps, luxury and wealth taxation, public service expansion, working-time reduction).',
    'If concentrated on the highest consumers, the victim set narrows to those strata and low-income households become beneficiaries; the authored whole-population victim group would then be wrong.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(burden_incidence_within_global_north, preference, 'Whether the burden is population-wide or concentrated on the highest consumers, which is a design choice.').

omega_variable(
    consent_versus_coercion,
    'Can the transformation requirement be held by democratic consent, or does it depend on coercive planning?',
    'Evidence from implemented rationing, pricing, and sufficiency policies and from durable public support for them.',
    'If it depends on coercion, the constraint sits nearer the extraction end and its suppression is understated; if consent is achievable, the coordination reading strengthens and the burden is volunteered.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(consent_versus_coercion, conceptual, 'Whether the program''s enforcement is consensual or coercive.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(climate_response_imperative__degrowth_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(clim_tr_t0, climate_response_imperative__degrowth_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(clim_tr_t6, climate_response_imperative__degrowth_reading, theater_ratio, 6, 0.23).
narrative_ontology:measurement(clim_tr_t12, climate_response_imperative__degrowth_reading, theater_ratio, 12, 0.28).
narrative_ontology:measurement(clim_tr_t18, climate_response_imperative__degrowth_reading, theater_ratio, 18, 0.34).
narrative_ontology:measurement(clim_tr_t24, climate_response_imperative__degrowth_reading, theater_ratio, 24, 0.38).
narrative_ontology:measurement(clim_tr_t30, climate_response_imperative__degrowth_reading, theater_ratio, 30, 0.42).

% Extraction over time
narrative_ontology:measurement(clim_be_t0, climate_response_imperative__degrowth_reading, base_extractiveness, 0, 0.44).
narrative_ontology:measurement(clim_be_t6, climate_response_imperative__degrowth_reading, base_extractiveness, 6, 0.48).
narrative_ontology:measurement(clim_be_t12, climate_response_imperative__degrowth_reading, base_extractiveness, 12, 0.52).
narrative_ontology:measurement(clim_be_t18, climate_response_imperative__degrowth_reading, base_extractiveness, 18, 0.56).
narrative_ontology:measurement(clim_be_t24, climate_response_imperative__degrowth_reading, base_extractiveness, 24, 0.59).
narrative_ontology:measurement(clim_be_t30, climate_response_imperative__degrowth_reading, base_extractiveness, 30, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(clim_su_t0, climate_response_imperative__degrowth_reading, suppression_requirement, 0, 0.38).
narrative_ontology:measurement(clim_su_t6, climate_response_imperative__degrowth_reading, suppression_requirement, 6, 0.42).
narrative_ontology:measurement(clim_su_t12, climate_response_imperative__degrowth_reading, suppression_requirement, 12, 0.46).
narrative_ontology:measurement(clim_su_t18, climate_response_imperative__degrowth_reading, suppression_requirement, 18, 0.5).
narrative_ontology:measurement(clim_su_t24, climate_response_imperative__degrowth_reading, suppression_requirement, 24, 0.54).
narrative_ontology:measurement(clim_su_t30, climate_response_imperative__degrowth_reading, suppression_requirement, 30, 0.58).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(climate_response_imperative__degrowth_reading, resource_allocation).
narrative_ontology:affects_constraint(climate_response_imperative__degrowth_reading, climate_response_imperative__mitigation_priority_reading).
narrative_ontology:affects_constraint(climate_response_imperative__degrowth_reading, climate_response_imperative__adaptation_priority_reading).

% DUAL FORMULATION NOTE:
% Kernel family climate_response_imperative: the readings share the imperative commitment but instantiate different constraints, with different extractiveness, different seat structures, and different placement of the burden. This file authors the degrowth reading only; links are declared for contamination propagation, not to merge the readings.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(climate_response_imperative__degrowth_reading, powerless, 0.1).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

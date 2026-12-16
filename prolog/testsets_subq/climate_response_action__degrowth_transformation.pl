% ============================================================================
% CONSTRAINT STORY: climate_response_action__degrowth_transformation
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_climate_response_action__degrowth_transformation, []).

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
 *   constraint_id: climate_response_action__degrowth_transformation
 *   human_readable: Growth-Organized Climate Response Regime (read through the degrowth lens)
 *   domain: climate policy / political economy / intergenerational ethics
 *
 * SUMMARY:
 *   This is one reading of the climate_response_action kernel. The standing
 *   arrangement under contest is the growth-organized climate regime: GDP
 *   growth as the organizing principle of economic policy, with
 *   decarbonization pursued through technological substitution, carbon
 *   markets and offset finance. The degrowth reading does not contest the
 *   atmospheric physics; it contests the claim that an arrangement requiring
 *   throughput expansion can deliver the required abatement, and reads the
 *   regime's coordination language as the cover under which throughput
 *   continues, gains concentrate in extractive capital and offset
 *   intermediaries, and costs are deferred onto the Global South and onto
 *   future generations. Following the referent rule, extractiveness is
 *   authored for the standing arrangement as this reading sees it, never for
 *   the sufficiency economy the reading would establish in its place.
 *
 * KEY AGENTS:
 *   - incumbent_extractive_capital: primary beneficiary (powerful/mobile) - captures the throughput rents
 *   - carbon_offset_intermediaries: beneficiary (powerful/arbitrage) - earns fees on deferred abatement
 *   - high_income_households_global_north: beneficiary and partial payer (organized/constrained) - consumes the majority of throughput
 *   - integrated_assessment_modelers: agenda setter (institutional/analytical) - defines the feasible scenario space
 *   - unfccc_cop_process: agenda setter (institutional/constrained) - administers the treaty and finance machinery
 *   - frontline_agrarian_communities: primary target (powerless/trapped) - bears the earliest damages
 *   - future_generations: target (powerless/trapped) - inherits the deferred burden
 *   - global_south_governments: target and participant (organized/constrained) - negotiates from the payer seat
 *   - wage_earners_growth_economies: target and constituency (moderate/constrained) - bears the treadmill, fears the transition
 *   - degrowth_and_sufficiency_movements: excluded claimant (organized/constrained) - would dispute the organizing principle
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(climate_response_action__degrowth_transformation, 0.78).
domain_priors:suppression_score(climate_response_action__degrowth_transformation, 0.8).
domain_priors:theater_ratio(climate_response_action__degrowth_transformation, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(climate_response_action__degrowth_transformation, extractiveness, 0.78).
narrative_ontology:constraint_metric(climate_response_action__degrowth_transformation, suppression_requirement, 0.8).
narrative_ontology:constraint_metric(climate_response_action__degrowth_transformation, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(climate_response_action__degrowth_transformation, accessibility_collapse, 0.52).
narrative_ontology:constraint_metric(climate_response_action__degrowth_transformation, resistance, 0.62).

% --- Constraint claim ---
narrative_ontology:constraint_claim(climate_response_action__degrowth_transformation, tangled_rope).
narrative_ontology:human_readable(climate_response_action__degrowth_transformation, "Growth-Organized Climate Response Regime (read through the degrowth lens)").
narrative_ontology:topic_domain(climate_response_action__degrowth_transformation, "climate policy / political economy / intergenerational ethics").

domain_priors:requires_active_enforcement(climate_response_action__degrowth_transformation).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(climate_response_action__degrowth_transformation, 'dec85ae8-f120-40c1-9b3b-116908b375c0').
narrative_ontology:cs_kernel_codification('dec85ae8-f120-40c1-9b3b-116908b375c0', fixed_text).
narrative_ontology:cs_authority_grounding('dec85ae8-f120-40c1-9b3b-116908b375c0', distributed).
narrative_ontology:cs_reading_relation('dec85ae8-f120-40c1-9b3b-116908b375c0', climate_response_action__mitigation_priority, forecloses).
narrative_ontology:cs_reading_relation('dec85ae8-f120-40c1-9b3b-116908b375c0', climate_response_action__adaptation_priority, influences).
narrative_ontology:cs_axiom('dec85ae8-f120-40c1-9b3b-116908b375c0', foundational, throughput_reduction_over_technological_substitution).
narrative_ontology:cs_axiom_status(throughput_reduction_over_technological_substitution, holdable).
narrative_ontology:cs_axiom_grounding('dec85ae8-f120-40c1-9b3b-116908b375c0', throughput_reduction_over_technological_substitution, empirically_contingent).
narrative_ontology:cs_axiom('dec85ae8-f120-40c1-9b3b-116908b375c0', foundational, equitable_wellbeing_floor_prior_to_aggregate_growth).
narrative_ontology:cs_axiom_status(equitable_wellbeing_floor_prior_to_aggregate_growth, holdable).
narrative_ontology:cs_axiom_grounding('dec85ae8-f120-40c1-9b3b-116908b375c0', equitable_wellbeing_floor_prior_to_aggregate_growth, deontological).
narrative_ontology:cs_reference_frame('dec85ae8-f120-40c1-9b3b-116908b375c0', sufficiency_first_throughput_reduction).
narrative_ontology:cs_drift_state('dec85ae8-f120-40c1-9b3b-116908b375c0', contemporary_post_paris, gap(practice_drift, severe, false)).
narrative_ontology:cs_created_at('dec85ae8-f120-40c1-9b3b-116908b375c0', '').
narrative_ontology:cs_kernel_id(climate_response_action__degrowth_transformation, climate_response_action).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(climate_response_action__degrowth_transformation, incumbent_extractive_capital).
narrative_ontology:constraint_beneficiary(climate_response_action__degrowth_transformation, carbon_offset_intermediaries).
narrative_ontology:constraint_beneficiary(climate_response_action__degrowth_transformation, high_income_households_global_north).
narrative_ontology:constraint_victim(climate_response_action__degrowth_transformation, frontline_agrarian_communities).
narrative_ontology:constraint_victim(climate_response_action__degrowth_transformation, future_generations).
narrative_ontology:constraint_victim(climate_response_action__degrowth_transformation, global_south_governments).
narrative_ontology:constraint_victim(climate_response_action__degrowth_transformation, wage_earners_growth_economies).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(climate_response_action__degrowth_transformation, high_income_households_global_north).
narrative_ontology:constraint_vindicates(climate_response_action__degrowth_transformation, growth_compatibility_thesis).
narrative_ontology:constraint_vindicates(climate_response_action__degrowth_transformation, technological_substitution_sufficiency).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Owns the fossil, industrial-agriculture, aviation and heavy-industry assets whose throughput the growth frame protects, and finances the political resistance to sufficiency mandates. Collects the rents that continued throughput generates and can relocate capital across jurisdictions faster than any policy can follow. Lobbies for market-based instruments it can shape and against throughput caps it cannot.
narrative_ontology:constraint_stakeholder(climate_response_action__degrowth_transformation, incumbent_extractive_capital, beneficiary,
    powerful, generational, mobile, global).

% Develops, verifies, brokers and securitizes offset projects and green-finance products. Earns fees from the gap between claimed and delivered abatement and from the deferral of actual reductions. Moves between jurisdictions to wherever verification is cheapest, and depends on the growth frame continuing to treat substitution and compensation as sufficient.
narrative_ontology:constraint_stakeholder(climate_response_action__degrowth_transformation, carbon_offset_intermediaries, beneficiary,
    powerful, biographical, arbitrage, global).

% Consume the majority of global material and energy throughput and are the intended beneficiaries of growth-maintaining policy. They also pay for it: long working hours, debt, car-dependent infrastructure, and the political anxiety of a system that requires expansion. Their consumption is locked in by the built environment rather than by preference alone; consuming differently would require being offered different infrastructure.
narrative_ontology:constraint_stakeholder(climate_response_action__degrowth_transformation, high_income_households_global_north, beneficiary,
    organized, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(climate_response_action__degrowth_transformation, high_income_households_global_north, payer).

% Produce the scenario space that governments, assessments and finance ministries treat as the menu of feasible climate futures. Their models are calibrated on growth baselines, so throughput-reduction pathways are represented weakly or not at all, which makes sufficiency appear infeasible before it is ever assessed. They do not profit directly from the arrangement, but they define what counts as a serious option.
narrative_ontology:constraint_stakeholder(climate_response_action__degrowth_transformation, integrated_assessment_modelers, agenda_setter,
    institutional, biographical, analytical, global).

% Administers the treaty machinery: negotiating mandates, transparency frameworks, carbon-market rules and finance pledges. Its consensus rule gives every party a veto in form while the agenda is shaped by the parties with the largest delegations and the modeling capacity behind them. It produces binding-looking outputs whose abatement content depends on the voluntary pledges of the highest-consuming states.
narrative_ontology:constraint_stakeholder(climate_response_action__degrowth_transformation, unfccc_cop_process, agenda_setter,
    institutional, generational, constrained, global).

% Smallholder and pastoral communities who bear the earliest and heaviest climate damages while contributing least to cumulative emissions. They have no negotiating seat, no capital to relocate, and no alternative to the land that offsets, biofuels and extractive projects claim. Their adaptation burden rises with every year mitigation is deferred.
narrative_ontology:constraint_stakeholder(climate_response_action__degrowth_transformation, frontline_agrarian_communities, payer,
    powerless, generational, trapped, regional).

% Have no seat, no voice and no exit. They inherit the cumulative carbon stock, the stranded infrastructure, the financialized liabilities and the reduced adaptive capacity that present throughput creates. Every deferral is a transfer to them, and no present party is accountable to them for it.
narrative_ontology:constraint_stakeholder(climate_response_action__degrowth_transformation, future_generations, payer,
    powerless, civilizational, trapped, universal).

% Negotiate inside a process whose agenda and modeling assumptions are set elsewhere, and are offered adaptation finance and carbon-market revenues in place of measured mitigation by high-consuming states. Many also pursue growth-based extraction domestically, which makes their position double-edged. Leaving the process is unattractive because the finance flows depend on staying in it.
narrative_ontology:constraint_stakeholder(climate_response_action__degrowth_transformation, global_south_governments, payer,
    organized, generational, constrained, global).

% Depend on employment in economies organized around throughput expansion, and are told that growth is the precondition for their jobs and pensions. Productivity gains accrue disproportionately to owners while hours and insecurity rise. They are payers of the arrangement, but also the constituency any transformation would need, and their fear of transition costs is the arrangement's strongest electoral defense.
narrative_ontology:constraint_stakeholder(climate_response_action__degrowth_transformation, wage_earners_growth_economies, payer,
    moderate, biographical, constrained, national).

% Researchers, activists, unions and Global South coalitions arguing for sufficiency, throughput caps and redistribution. They have a substantive claim to make about the organizing principle of climate policy, but are treated as outside the feasible spectrum in the modeling, funding and negotiating fora where the agenda is set. Their exclusion is maintained by plausibility judgments rather than by formal rule.
narrative_ontology:constraint_stakeholder(climate_response_action__degrowth_transformation, degrowth_and_sufficiency_movements, excluded,
    organized, generational, constrained, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(climate_response_action__degrowth_transformation, incumbent_extractive_capital).
narrative_ontology:fixing_cost_class(climate_response_action__degrowth_transformation, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Climate change is a global commons problem: cumulative emissions anywhere impose damages everywhere, and no single party can measure the stock, set standards, or bear abatement alone. The arrangement provides shared emissions accounting, a treaty forum for burden-sharing, technology diffusion, and a financial channel between high-consuming and high-vulnerability states.
% TRANSFER_FUNCTION: Moves claims on the atmosphere's absorptive capacity from the Global South and from future generations to present-day high-consuming households and extractive capital, while channeling public funds, consumer prices and offset payments toward incumbents and financial intermediaries. Abatement obligations are converted into market instruments and pledges rather than into reduced throughput.
% ABSENT_VOICES: Future generations have no seat and no representative. Frontline agrarian communities are present only as recipients of adaptation finance. Degrowth and sufficiency movements are excluded from the scenario space that defines feasible policy, so the objection that throughput rather than technology is the operative variable is never argued on the merits in the fora where the agenda is set.
% DISAPPEARANCE_RATIONALE: If the growth-organized climate regime and its financial machinery vanished overnight, emissions accounting, carbon markets, offset contracts, Article 6 rules, adaptation finance and the diplomatic process would all have to be renegotiated. Energy prices, industrial policy and North-South relations would reorganize immediately, which is precisely why the arrangement's beneficiaries defend it as indispensable.
% FOUNDING_PROBLEM: How to coordinate a global response to a shared atmospheric commons when the costs of abatement and the harms of warming fall on different parties at different times, and when no party can be excluded from the atmosphere but every party prefers others to abate first.
% FOUNDING_PROBLEM_CORROBORATION: The incumbent states, capital and the treaty institutions attest that the founding problem is still being solved, citing declining unit costs of renewables and rising pledges. Historians and political economists of climate governance, Global South negotiating blocs, and degrowth scholarship outside the benefiting set attest that the coordination function has been subordinated to throughput maintenance, citing continued aggregate emissions growth alongside expanding offset and compensation instruments. No party outside the beneficiary set attests that growth-compatible decarbonization has delivered at the required rate.
narrative_ontology:disappearance_verdict(climate_response_action__degrowth_transformation, world_rearranges).
narrative_ontology:founding_problem_status(climate_response_action__degrowth_transformation, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(climate_response_action__degrowth_transformation, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(climate_response_action__degrowth_transformation, 'none', 1).
narrative_ontology:epsilon_provenance(climate_response_action__degrowth_transformation, 0.78, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(climate_response_action__degrowth_transformation_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(climate_response_action__degrowth_transformation, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(climate_response_action__degrowth_transformation_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.78) is high because the arrangement's transfers are large and asymmetric: atmospheric capacity is consumed by a minority, abatement is deferred through compensation instruments, and the costs of delay land on parties with no exit. Suppression (0.80) is higher still because persistence depends less on consent than on the exclusion of alternatives from the scenario space that defines feasible policy: models calibrated on growth baselines make sufficiency appear infeasible before it is assessed, and no formal rule ever has to be written. Theater (0.45) is moderate: measurement and diplomacy are real functions, but a growing share of activity is net-zero accounting, offset verification and pledge machinery whose delivered abatement is small relative to its claims. Accessibility collapse (0.52) is middling: physical and institutional lock-in is deep, yet the intellectual alternative is widely available, which is why resistance (0.62) is substantial rather than residual. The temporal series run on one shared grid (1990, 1997, 2005, 2012, 2019, 2024): extractiveness rises as market instruments layer onto the arrangement without reducing throughput, theater rises as accounting displaces abatement, and suppression requirement rises because the alternatives have become better articulated and must be excluded more actively.
 *
 * PERSPECTIVAL GAP:
 *   From the beneficiary and agenda-setting seats this is coordination that works: a shared measurement system, a functioning treaty process, capital flowing to decarbonization, and a modeled future that looks tractable. From the payer seats the same structure reads as enforced extraction: damages arrive before mitigation, finance arrives as loans and offsets rather than transfers, and the alternatives that would change the outcome are not on the table. The modeling seat sits between them, seeing a menu it believes exhaustive because the excluded options were never parameterized. The engine computes this divergence from the structural data; the authored claim does not adjudicate it.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are declared where value demonstrably flows toward an agent: extractive capital (throughput rents, mobile exit), offset intermediaries (fees on deferred abatement, arbitrage exit), and high-income Global North households (the majority of consumed throughput, constrained exit because infrastructure rather than preference locks their consumption). Victims are declared where costs demonstrably land: frontline agrarian communities (trapped, powerless), future generations (trapped, no seat), Global South governments (organized but constrained inside a process they do not set), and wage earners in growth economies (moderate, constrained, bearing the treadmill while being offered the transition's risk). Trapped targets sit nearer the full-target end; mobile and arbitrage beneficiaries sit nearest the beneficiary end; the constrained seats fall in between, which is exactly where the arrangement's stability comes from.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether this arrangement is a tangled rope (real coordination plus asymmetric extraction) or a snare whose coordination story is pure cover. The authored claim is tangled rope because the measurement, treaty and technology functions are genuine and deliver something no single party could deliver alone. But the metrics are authored from what the arrangement actually does, not from that claim: if extraction and suppression dominate the coordination residue, the engine will compute a snare nearer the payer seats, and that divergence is the measurement this corpus exists to take. The mandatrophy question is specifically whether the founding problem (coordinating a commons response) is still served or has been displaced by growth maintenance; the R5 fields record it as contested rather than resolved, because no party outside the beneficiary set attests that the founding problem is being solved.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_locus,
    'This constraint is one reading of the climate_response_action kernel: is the disagreement with the sibling readings located in the organizing principle, in the instruments, or in the burden allocation?',
    'Structural comparison of the three readings'' axiom sets and of the parties who hold each: if the parties disagree only about instruments while sharing the growth premise, the readings coexist; if the organizing principle is the fault line, this reading forecloses the growth-compatible ones.',
    'If the fault line is instrumental, this reading is a policy variant and its high extractiveness reflects the arrangement rather than the reading; if it is the organizing principle, the readings are structurally incompatible and the family is a genuine kernel contest.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_locus, conceptual, 'Where the degrowth reading''s disagreement with its siblings is structurally located.').

omega_variable(
    decoupling_empirical_status,
    'Can absolute decoupling of GDP from material throughput and emissions occur fast enough and deep enough to meet the climate target while growth continues?',
    'Synthesis of national and global material-flow and emissions accounts against GDP over multi-decade windows, distinguishing relative from absolute decoupling and checking whether observed reductions are driven by offshoring rather than domestic throughput reduction.',
    'If deep absolute decoupling is demonstrated, this reading''s foundational axiom weakens and the arrangement''s coordination function dominates the extraction story; if it is not, the arrangement''s persistence is harder to justify as coordination.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(decoupling_empirical_status, empirical, 'The empirical premise on which the degrowth reading''s critique of growth-organized climate policy rests.').

omega_variable(
    political_feasibility_status,
    'Is the degrowth program''s political infeasibility a structural fact about institutions, or a product of the agenda power held by the arrangement''s beneficiaries?',
    'Comparative study of rapid structural transitions that were declared infeasible until they occurred, contrasted with transitions that failed despite favorable modeling.',
    'If infeasibility is agenda-constituted, the high suppression score is doing real work and the arrangement is less consensual than it appears; if it is structural, the arrangement is closer to a natural limit and the resistance score is overstated.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(political_feasibility_status, conceptual, 'Whether degrowth''s political barrier is structural or manufactured by agenda power.').

omega_variable(
    suppression_mechanism_ambiguity,
    'Is the exclusion of sufficiency and degrowth from the policy menu structural (modeling conventions, funding, formal mandates) or internalized (the excluded parties themselves assume growth is required)?',
    'Track whether sufficiency proposals survive when formal barriers are removed: compare fora where throughput caps were admitted to the agenda and observe whether their advocates continued to hedge toward growth-compatible instruments.',
    'If internalized, effective suppression is higher than the structural measure suggests and persistence owes more to manufactured consent at the excluded seats than to coercion; if structural, suppression is better attributed to the agenda-setting seats.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_ambiguity, empirical, 'Structural versus internalized exclusion of sufficiency from the policy menu.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(climate_response_action__degrowth_transformation, 1990, 2024).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(clim_tr_t1990, climate_response_action__degrowth_transformation, theater_ratio, 1990, 0.2).
narrative_ontology:measurement(clim_tr_t1997, climate_response_action__degrowth_transformation, theater_ratio, 1997, 0.26).
narrative_ontology:measurement(clim_tr_t2005, climate_response_action__degrowth_transformation, theater_ratio, 2005, 0.31).
narrative_ontology:measurement(clim_tr_t2012, climate_response_action__degrowth_transformation, theater_ratio, 2012, 0.36).
narrative_ontology:measurement(clim_tr_t2019, climate_response_action__degrowth_transformation, theater_ratio, 2019, 0.4).
narrative_ontology:measurement(clim_tr_t2024, climate_response_action__degrowth_transformation, theater_ratio, 2024, 0.45).

% Extraction over time
narrative_ontology:measurement(clim_be_t1990, climate_response_action__degrowth_transformation, base_extractiveness, 1990, 0.58).
narrative_ontology:measurement(clim_be_t1997, climate_response_action__degrowth_transformation, base_extractiveness, 1997, 0.62).
narrative_ontology:measurement(clim_be_t2005, climate_response_action__degrowth_transformation, base_extractiveness, 2005, 0.66).
narrative_ontology:measurement(clim_be_t2012, climate_response_action__degrowth_transformation, base_extractiveness, 2012, 0.7).
narrative_ontology:measurement(clim_be_t2019, climate_response_action__degrowth_transformation, base_extractiveness, 2019, 0.74).
narrative_ontology:measurement(clim_be_t2024, climate_response_action__degrowth_transformation, base_extractiveness, 2024, 0.78).

% Suppression requirement over time
narrative_ontology:measurement(clim_su_t1990, climate_response_action__degrowth_transformation, suppression_requirement, 1990, 0.55).
narrative_ontology:measurement(clim_su_t1997, climate_response_action__degrowth_transformation, suppression_requirement, 1997, 0.62).
narrative_ontology:measurement(clim_su_t2005, climate_response_action__degrowth_transformation, suppression_requirement, 2005, 0.68).
narrative_ontology:measurement(clim_su_t2012, climate_response_action__degrowth_transformation, suppression_requirement, 2012, 0.73).
narrative_ontology:measurement(clim_su_t2019, climate_response_action__degrowth_transformation, suppression_requirement, 2019, 0.77).
narrative_ontology:measurement(clim_su_t2024, climate_response_action__degrowth_transformation, suppression_requirement, 2024, 0.8).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(climate_response_action__degrowth_transformation, resource_allocation).
narrative_ontology:affects_constraint(climate_response_action__degrowth_transformation, climate_response_action__mitigation_priority).
narrative_ontology:affects_constraint(climate_response_action__degrowth_transformation, climate_response_action__adaptation_priority).

% DUAL FORMULATION NOTE:
% The climate_response_action kernel decomposes into three readings of one commitment: mitigation_priority (growth-compatible decarbonization), adaptation_priority (resilience under accepted warming), and degrowth_transformation (throughput reduction as organizing principle). They share the referent - the standing climate response arrangement - but author different extractiveness because each reading weights the arrangement's costs differently: the degrowth reading is the most extractive-seeing of the three because it counts deferred intergenerational and Global South costs that the mitigation reading treats as future policy problems. Linked as a family; the readings are constraints, not angles on one constraint.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

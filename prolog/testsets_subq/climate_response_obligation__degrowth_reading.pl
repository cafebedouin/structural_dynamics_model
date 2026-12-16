% ============================================================================
% CONSTRAINT STORY: climate_response_obligation__degrowth_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-15
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_climate_response_obligation__degrowth_reading, []).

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
    narrative_ontology:stakeholder_non_agent/2,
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
 *   constraint_id: climate_response_obligation__degrowth_reading
 *   human_readable: Climate Response Obligation (Degrowth Reading): Sufficiency Within Planetary Boundaries
 *   domain: climate_policy/political_economy/intergenerational_ethics
 *
 * SUMMARY:
 *   The climate response obligation is one persisting commitment read
 *   differently by different parties. This story instantiates the degrowth
 *   reading: the obligation is fundamentally a sufficiency obligation to hold
 *   material throughput within planetary boundaries, not an efficiency
 *   obligation to decarbonize while growing. Following the epsilon-invariance
 *   rule for kernel readings, the metrics describe the standing arrangement
 *   under contest - growth-compatible climate governance with its pledge,
 *   offset, and market machinery - as this reading assesses it, not the
 *   arrangement the reading would put in place. Under that arrangement the
 *   measured extraction runs from planetary systems, Global South frontline
 *   communities, and future generations toward incumbent industrial capital
 *   and high-consumption Northern households. The reading's endorsed
 *   alternative inverts the seats (planetary systems would benefit, Northern
 *   consumption would pay); that inversion is recorded as the reading's
 *   counterfactual in the seat_inversion_counterfactual omega, not as this
 *   story's beneficiary/victim structure.
 *
 * KEY AGENTS:
 *   - incumbent_fossil_and_industrial_capital: beneficiary (institutional/arbitrage) - collects returns from continued throughput and relocates faster than obligations do
 *   - high_consumption_northern_households: beneficiary and prospective payer of sufficiency (organized/constrained) - receives the throughput, locked into the infrastructure that requires it
 *   - global_south_frontline_communities: primary target (powerless/trapped) - bears the extraction with the least exit
 *   - planetary_boundary_systems: non-agent cost bearer (powerless/trapped) - capacity drawn down, no voice, no collection
 *   - future_generations: excluded target (powerless/trapped) - no seat, no consent, weighted only by a discount rate
 *   - unfccc_party_governments: agenda setter (institutional/constrained) - negotiates the target and rules, veto-bound and growth-accountable
 *   - integrated_assessment_modelers: agenda setter of the feasible pathway space (organized/constrained) - throughput enters as output, not as a variable
 *   - degrowth_and_climate_justice_movements: excluded claimant (organized/constrained) - would object, cannot set the agenda
 *   - earth_system_science_community: analytical observer (organized/analytical) - measures the boundaries, does not collect or pay
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(climate_response_obligation__degrowth_reading, 0.72).
domain_priors:suppression_score(climate_response_obligation__degrowth_reading, 0.66).
domain_priors:theater_ratio(climate_response_obligation__degrowth_reading, 0.55).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(climate_response_obligation__degrowth_reading, extractiveness, 0.72).
narrative_ontology:constraint_metric(climate_response_obligation__degrowth_reading, suppression_requirement, 0.66).
narrative_ontology:constraint_metric(climate_response_obligation__degrowth_reading, theater_ratio, 0.55).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(climate_response_obligation__degrowth_reading, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(climate_response_obligation__degrowth_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(climate_response_obligation__degrowth_reading, tangled_rope).
narrative_ontology:human_readable(climate_response_obligation__degrowth_reading, "Climate Response Obligation (Degrowth Reading): Sufficiency Within Planetary Boundaries").
narrative_ontology:topic_domain(climate_response_obligation__degrowth_reading, "climate_policy/political_economy/intergenerational_ethics").

domain_priors:requires_active_enforcement(climate_response_obligation__degrowth_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(climate_response_obligation__degrowth_reading, '01720753-17f6-4090-8eae-7435048e590e').
narrative_ontology:cs_kernel_codification('01720753-17f6-4090-8eae-7435048e590e', formalized).
narrative_ontology:cs_authority_grounding('01720753-17f6-4090-8eae-7435048e590e', distributed).
narrative_ontology:cs_reading_relation('01720753-17f6-4090-8eae-7435048e590e', climate_response_obligation__mitigation_priority, influences).
narrative_ontology:cs_reading_relation('01720753-17f6-4090-8eae-7435048e590e', climate_response_obligation__adaptation_priority, coexists_with).
narrative_ontology:cs_axiom('01720753-17f6-4090-8eae-7435048e590e', foundational, throughput_is_the_binding_constraint).
narrative_ontology:cs_axiom_status(throughput_is_the_binding_constraint, holdable).
narrative_ontology:cs_axiom_grounding('01720753-17f6-4090-8eae-7435048e590e', throughput_is_the_binding_constraint, empirically_contingent).
narrative_ontology:cs_axiom('01720753-17f6-4090-8eae-7435048e590e', foundational, sufficiency_prior_to_efficiency).
narrative_ontology:cs_axiom_status(sufficiency_prior_to_efficiency, holdable).
narrative_ontology:cs_axiom_grounding('01720753-17f6-4090-8eae-7435048e590e', sufficiency_prior_to_efficiency, instrumental).
narrative_ontology:cs_axiom('01720753-17f6-4090-8eae-7435048e590e', secondary, northern_reduction_precedes_southern_allowance).
narrative_ontology:cs_axiom_status(northern_reduction_precedes_southern_allowance, holdable).
narrative_ontology:cs_axiom_grounding('01720753-17f6-4090-8eae-7435048e590e', northern_reduction_precedes_southern_allowance, deontological).
narrative_ontology:cs_reference_frame('01720753-17f6-4090-8eae-7435048e590e', sufficiency_within_planetary_boundaries).
narrative_ontology:cs_drift_state('01720753-17f6-4090-8eae-7435048e590e', contemporary_overshoot, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('01720753-17f6-4090-8eae-7435048e590e', '').
narrative_ontology:cs_kernel_id(climate_response_obligation__degrowth_reading, climate_response_obligation).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(climate_response_obligation__degrowth_reading, incumbent_fossil_and_industrial_capital).
narrative_ontology:constraint_beneficiary(climate_response_obligation__degrowth_reading, high_consumption_northern_households).
narrative_ontology:constraint_victim(climate_response_obligation__degrowth_reading, planetary_boundary_systems).
narrative_ontology:constraint_victim(climate_response_obligation__degrowth_reading, global_south_frontline_communities).
narrative_ontology:constraint_victim(climate_response_obligation__degrowth_reading, future_generations).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(climate_response_obligation__degrowth_reading, high_consumption_northern_households).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Owns and operates the productive assets whose material and energy turnover the arrangement prices at the margin. Returns from continued throughput flow to it; it hedges across jurisdictions and asset classes and can move capital faster than obligations move. From its seat the arrangement is a planning framework it finances and sits inside.
narrative_ontology:constraint_stakeholder(climate_response_obligation__degrowth_reading, incumbent_fossil_and_industrial_capital, beneficiary,
    institutional, generational, arbitrage, global).

% Consume the throughput the arrangement stabilizes: cheap energy, built infrastructure, and goods whose production is emitted elsewhere. They receive the benefit and are locked into the infrastructure that requires it â housing, transport, credit, employment â so a reduction in throughput would land on them as a cost they have not consented to and cannot absorb individually.
narrative_ontology:constraint_stakeholder(climate_response_obligation__degrowth_reading, high_consumption_northern_households, beneficiary,
    organized, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(climate_response_obligation__degrowth_reading, high_consumption_northern_households, payer).

% Bear the costs with the least exit: land loss, flooding, heat, and the debt that follows each disaster. Their emissions are a small share of the total; any global cap on throughput constrains their development first unless Northern consumption falls first. They are represented in negotiations only by states whose interests are not identical to theirs.
narrative_ontology:constraint_stakeholder(climate_response_obligation__degrowth_reading, global_south_frontline_communities, payer,
    powerless, generational, trapped, regional).

% The atmospheric and biospheric systems whose capacity is drawn down. They are not an agent and collect nothing; they neither consent nor exit, and their state is reported only through scientific measurement. Reduced throughput lowers the pressure on them; continued throughput raises it.
narrative_ontology:constraint_stakeholder(climate_response_obligation__degrowth_reading, planetary_boundary_systems, payer,
    powerless, civilizational, trapped, universal).
narrative_ontology:stakeholder_non_agent(climate_response_obligation__degrowth_reading, planetary_boundary_systems).

% Not in the room and unable to consent to the allocation they inherit. What is left of the atmospheric budget when they arrive is what the present arrangement does not use; they have no bargaining power and no exit, and their weight in the arrangement is whatever discount rate its models apply to them.
narrative_ontology:constraint_stakeholder(climate_response_obligation__degrowth_reading, future_generations, excluded,
    powerless, civilizational, trapped, universal).

% Negotiate the target, the pledge cycle, the accounting rules, and the market mechanisms. Each is accountable to a domestic electorate that expects growth, and unanimous-consent procedure gives any major emitter a veto, so they are constrained rather than free. They enforce little directly; the arrangement's force runs through domestic law and market design.
narrative_ontology:constraint_stakeholder(climate_response_obligation__degrowth_reading, unfccc_party_governments, agenda_setter,
    institutional, generational, constrained, global).

% Define the pathway space that governments and capital treat as the menu of feasible futures. Their scenarios take GDP-driven demand as input and adjust technology, so material throughput appears as an output rather than a variable that can be constrained; sufficiency pathways show up as outliers. Their authority is epistemic and their funding is mixed.
narrative_ontology:constraint_stakeholder(climate_response_obligation__degrowth_reading, integrated_assessment_modelers, agenda_setter,
    organized, biographical, constrained, global).

% Argue that the obligation is a sufficiency obligation and that efficiency-based response reproduces the extraction it claims to reduce. They sit outside the negotiating table and largely outside the scenario space; they can protest, litigate, and publish, but they cannot set the target or the accounting rule.
narrative_ontology:constraint_stakeholder(climate_response_obligation__degrowth_reading, degrowth_and_climate_justice_movements, excluded,
    organized, generational, constrained, global).

% Measures how far the boundaries are exceeded and reports it. Its findings enter the arrangement as information that can be accepted, discounted, or modeled away; it neither collects from the arrangement nor bears its costs directly, though its funding and access depend on the arrangement's willingness to hear it.
narrative_ontology:constraint_stakeholder(climate_response_obligation__degrowth_reading, earth_system_science_community, observer,
    organized, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(climate_response_obligation__degrowth_reading, incumbent_fossil_and_industrial_capital).
narrative_ontology:fixing_cost_class(climate_response_obligation__degrowth_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a shared atmospheric budget across sovereign emitters: common accounting and reporting, a negotiated temperature target, a pledge-and-review cycle, and market mechanisms that price a ton of carbon consistently across borders. The underlying problem is genuine: no state can secure a stable climate alone, and every state gains by free-riding on others' restraint.
% TRANSFER_FUNCTION: Moves three things: entitlements to the remaining atmospheric capacity, money (a contested and comparatively small finance stream running South), and risk (concentrated in the South and pushed forward in time). Net direction under the standing arrangement: from frontier communities and future generations toward high-consumption Northern households and capital holders, which keep cheap energy and continued accumulation while the accounting converts a shared sink into an allocable asset.
% ABSENT_VOICES: Future generations and biospheric systems have no seat and cannot consent; degrowth and climate-justice movements are outside both the negotiating table and the scenario space; low-consumption populations in the South appear only through state representatives whose interests are not identical to theirs. The absent voices would argue that the obligation is a sufficiency obligation already converted into a growth instrument.
% DISAPPEARANCE_RATIONALE: The accounting standards, the negotiated target, the pledge cycle, and the cross-border carbon price would all have to be rebuilt; unilateral policy and abrupt repricing would replace them. The material extraction would not vanish with the arrangement â it would be reorganized around whoever holds power in the absence of a forum. What depends on the arrangement is the coordination surface, not the extraction, which is why the verdict is rearranges rather than unchanged.
% FOUNDING_PROBLEM: The atmosphere is a shared finite sink: uncoordinated emissions impose a diffuse harm no single state can prevent alone, and the harm falls hardest on those who emitted least and on those not yet born.
% FOUNDING_PROBLEM_CORROBORATION: Independent physical measurement attests the founding problem is live: concentrations keep rising and several planetary boundaries are transgressed, documented by scientific assessment that does not benefit from the arrangement. What is contested is the response, not the problem: degrowth and climate-justice scholarship attest that the response function has degraded into growth-compatible pledge accounting, while party governments and capital attest the arrangement is the only functioning forum. No beneficiary's own account is treated as sufficient for either claim.
narrative_ontology:disappearance_verdict(climate_response_obligation__degrowth_reading, world_rearranges).
narrative_ontology:founding_problem_status(climate_response_obligation__degrowth_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(climate_response_obligation__degrowth_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(climate_response_obligation__degrowth_reading, 'none', 1).
narrative_ontology:epsilon_provenance(climate_response_obligation__degrowth_reading, 0.72, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(climate_response_obligation__degrowth_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(climate_response_obligation__degrowth_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(climate_response_obligation__degrowth_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The claim (tangled_rope) and the metrics are authored independently. Extractiveness is high (0.72) because the arrangement's material draw keeps rising while its stated purpose is to reduce it: the degrowth reading measures extraction against throughput, not against carbon intensity, so falling emissions intensity does not lower epsilon. Suppression (0.66) rises across the interval toward the extraction level because sufficiency pathways are excluded from the integrated-assessment scenario space, from the financeable project set, and from the negotiating agenda, and because protest against throughput projects is policed. Theater (0.55) is the share of arrangement activity that maintains the appearance of response - net-zero pledges, offset markets, green-growth communication - against activity that actually reduces material throughput. Accessibility collapse (0.6) is moderate: growth-dependent institutions (debt, employment, pensions) make non-growth alternatives hard to occupy even where they are discursively alive. Resistance (0.55) reflects the movements, litigation, and municipalities that contest the arrangement. All three tracked metrics share one time grid, so every metric is authored at every examined point.
 *
 * PERSPECTIVAL GAP:
 *   From the capital seat and the state seat the arrangement is coordination: a shared target, common accounting, and a price signal that lets heterogeneous actors plan. From the frontline community seat the same machinery is the mechanism by which the cost of Northern consumption is transferred to those who did not cause it, and the pledge cycle is a delay structure. From the household seat it is a service that is also a lock-in. From the modeler's seat it is a technical feasibility frontier that happens to exclude the one pathway that would change the input assumptions. The engine computes these seat-level divergences from the structural data; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Incumbent capital sits nearest the beneficiary pole (low d): it collects the returns and has arbitrage-grade exit across jurisdictions and asset classes. High-consumption Northern households are beneficiaries with constrained exit, so their derived d should be intermediate rather than near zero - they receive the throughput and are locked into the infrastructure that requires it, and they are the seat a sufficiency mandate would charge. Global South frontline communities and future generations sit at the target pole (d near 1): they bear the costs with trapped exit and no representation. Party governments and modelers are agenda setters who are also constrained by growth expectations and by each other, so their d should be intermediate. Planetary boundary systems are a non-agent stakeholder and are deliberately excluded from directionality derivation: they collect nothing, so they must not feed d into chi as though they did.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification resists two mislabelings. Treating the arrangement as pure coordination is wrong because the coordination and the extraction run through the same machinery: the accounting rules that make the target legible also make residual atmospheric capacity an allocable asset that capital can price and hold. Treating it as pure extraction is also wrong: the commons problem is real, the accounting is a genuine public good, and no single beneficiary could supply it. Tangled rope names both, and it requires active enforcement because the arrangement would not hold on voluntary restraint. The mandate-atrophy question is separate: the declared mandate (prevent dangerous warming) is still live, so this story does not declare mandatrophy resolved; what has atrophied is the instrument - efficiency-first response - whose pledge machinery would read as a piton at the seat level if the extraction were absent. Because founding_problem_status is live while the world would rearrange if the arrangement vanished, the R5 mismatch consumer should not fire a capture flag here; the capture reading is carried instead by the extraction metrics and the gain flow.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_contest,
    'This is the degrowth reading of kernel climate_response_obligation. Sibling readings locate the obligation in emissions prevention (mitigation_priority) or in exposure resilience (adaptation_priority). Which reading''s structural claims hold?',
    'Cross-reading comparison of beneficiary/victim structures and of the referent each reading assigns to the obligation: emissions trajectory, exposure, or material throughput. Physical throughput and warming data adjudicate the empirical parts; the allocation question remains a preference.',
    'If the degrowth reading''s structure holds, boundary compliance is the binding constraint and efficiency-based mitigation is a subordinate instrument. If the mitigation reading holds, throughput reduction is optional and the victim set is confined to exposed populations.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(kernel_reading_contest, conceptual, 'Which reading of the climate response obligation captures the obligation''s referent.').

omega_variable(
    seat_inversion_counterfactual,
    'The reading''s endorsed alternative inverts the seats: planetary systems become beneficiaries and Global North consumption becomes the payer. Is the constraint the arrangement or the program?',
    'Fix the referent at the standing arrangement under contest, per the kernel-reading epsilon referent rule, and record the program''s seat structure separately as this reading''s counterfactual.',
    'Measuring the program instead would drive epsilon toward zero and turn the reading into an advocacy document; measuring the arrangement keeps epsilon reading-indexed and comparable across sibling readings.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(seat_inversion_counterfactual, conceptual, 'Referent choice: the standing arrangement versus the reading''s endorsed alternative.').

omega_variable(
    rebound_and_decoupling,
    'Does efficiency improvement reduce absolute material throughput, or does it expand it through rebound effects?',
    'Material-footprint and raw-material-consumption accounting compared against GDP and carbon intensity over multi-decade panels, using consumption-based rather than territorial emissions accounting.',
    'If rebound dominates, sufficiency is prior to efficiency and the reading''s core axiom is empirically supported. If absolute decoupling is robust, the arrangement''s efficiency-first strategy is vindicated and the extraction measured here is transitional rather than structural.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(rebound_and_decoupling, empirical, 'Whether efficiency decoupling reduces absolute throughput or expands it.').

omega_variable(
    incidence_of_sufficiency,
    'If throughput must fall, who reduces first: Global North consumption, or all countries proportionally, which would constrain Global South development?',
    'Historical cumulative-emissions accounting combined with an explicit allocation rule (per-capita convergence, historical responsibility, or capability), negotiated in burden-sharing talks rather than inferred from physical data.',
    'Under proportional caps, Global South communities move from victim to payer of the sufficiency program and the reading''s structure turns extractive. Under North-first reduction they remain beneficiaries of it.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(incidence_of_sufficiency, preference, 'The allocation rule deciding whether the Global South is beneficiary or payer of sufficiency.').

omega_variable(
    suppression_mechanism,
    'Is the exclusion of sufficiency pathways from policy structural (scenario space, finance, treaty agenda) or internalized (consumption-based identity, growth-dependent employment)?',
    'Compare the count of degrowth pathways in assessment reports against institutional funding and model architecture, and trace the post-exclusion trajectory of researchers and advocates who leave the field.',
    'If internalized, effective suppression is higher than the structural measure and persists after modeling reform. If structural, reform of the modeling and finance apparatus would open the alternative.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism, empirical, 'Whether suppression of sufficiency pathways is structural or internalized.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(climate_response_obligation__degrowth_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(clim_tr_t0, climate_response_obligation__degrowth_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(clim_tr_t5, climate_response_obligation__degrowth_reading, theater_ratio, 5, 0.24).
narrative_ontology:measurement(clim_tr_t10, climate_response_obligation__degrowth_reading, theater_ratio, 10, 0.3).
narrative_ontology:measurement(clim_tr_t15, climate_response_obligation__degrowth_reading, theater_ratio, 15, 0.38).
narrative_ontology:measurement(clim_tr_t20, climate_response_obligation__degrowth_reading, theater_ratio, 20, 0.45).
narrative_ontology:measurement(clim_tr_t25, climate_response_obligation__degrowth_reading, theater_ratio, 25, 0.5).
narrative_ontology:measurement(clim_tr_t30, climate_response_obligation__degrowth_reading, theater_ratio, 30, 0.55).

% Extraction over time
narrative_ontology:measurement(clim_be_t0, climate_response_obligation__degrowth_reading, base_extractiveness, 0, 0.55).
narrative_ontology:measurement(clim_be_t5, climate_response_obligation__degrowth_reading, base_extractiveness, 5, 0.58).
narrative_ontology:measurement(clim_be_t10, climate_response_obligation__degrowth_reading, base_extractiveness, 10, 0.62).
narrative_ontology:measurement(clim_be_t15, climate_response_obligation__degrowth_reading, base_extractiveness, 15, 0.65).
narrative_ontology:measurement(clim_be_t20, climate_response_obligation__degrowth_reading, base_extractiveness, 20, 0.68).
narrative_ontology:measurement(clim_be_t25, climate_response_obligation__degrowth_reading, base_extractiveness, 25, 0.7).
narrative_ontology:measurement(clim_be_t30, climate_response_obligation__degrowth_reading, base_extractiveness, 30, 0.72).

% Suppression requirement over time
narrative_ontology:measurement(clim_su_t0, climate_response_obligation__degrowth_reading, suppression_requirement, 0, 0.45).
narrative_ontology:measurement(clim_su_t5, climate_response_obligation__degrowth_reading, suppression_requirement, 5, 0.48).
narrative_ontology:measurement(clim_su_t10, climate_response_obligation__degrowth_reading, suppression_requirement, 10, 0.52).
narrative_ontology:measurement(clim_su_t15, climate_response_obligation__degrowth_reading, suppression_requirement, 15, 0.56).
narrative_ontology:measurement(clim_su_t20, climate_response_obligation__degrowth_reading, suppression_requirement, 20, 0.6).
narrative_ontology:measurement(clim_su_t25, climate_response_obligation__degrowth_reading, suppression_requirement, 25, 0.63).
narrative_ontology:measurement(clim_su_t30, climate_response_obligation__degrowth_reading, suppression_requirement, 30, 0.66).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(climate_response_obligation__degrowth_reading, resource_allocation).
narrative_ontology:affects_constraint(climate_response_obligation__degrowth_reading, climate_response_obligation__mitigation_priority).
narrative_ontology:affects_constraint(climate_response_obligation__degrowth_reading, climate_response_obligation__adaptation_priority).

% DUAL FORMULATION NOTE:
% The climate response obligation decomposes into three readings of one kernel: mitigation_priority, adaptation_priority, and this degrowth_reading. Each is authored separately under epsilon-invariance (one reading, one epsilon) and linked here as a constraint family. The degrowth reading influences mitigation_priority - sufficiency lowers the energy demand mitigation must decarbonize and changes its legitimacy conditions - and coexists with adaptation_priority, which addresses a different object (exposure rather than emissions).

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

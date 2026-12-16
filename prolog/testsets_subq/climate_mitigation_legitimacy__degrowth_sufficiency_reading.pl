% ============================================================================
% CONSTRAINT STORY: climate_mitigation_legitimacy__degrowth_sufficiency_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_climate_mitigation_legitimacy__degrowth_sufficiency_reading, []).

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
    narrative_ontology:cs_kernel_id/2,
    narrative_ontology:cs_reading_relation/3,
    narrative_ontology:cs_axiom/3,
    narrative_ontology:cs_axiom_status/2,
    narrative_ontology:cs_axiom_grounding/3,
    narrative_ontology:cs_created_at/2,
    narrative_ontology:epsilon_provenance/5,
    narrative_ontology:human_readable/2,
    narrative_ontology:topic_domain/2.

/* ==========================================================================
   1. NARRATIVE CONTEXT
   ========================================================================== */

/**
 * CONSTRAINT IDENTIFICATION
 *   constraint_id: climate_mitigation_legitimacy__degrowth_sufficiency_reading
 *   human_readable: Climate Mitigation Legitimacy under the Degrowth/Sufficiency Reading
 *   domain: energy_policy/climate_mitigation/technology_governance
 *
 * SUMMARY:
 *   This story is one reading of the climate_mitigation_legitimacy kernel.
 *   The referent for epsilon is the standing arrangement under contest - the
 *   growth-compatible mitigation regime that legitimates itself by expanding
 *   clean generation - assessed by this reading's own lights, not the
 *   sufficiency arrangement the reading would put in its place. The
 *   degrowth/sufficiency reading does not say the regime fails to build; it
 *   says the regime builds in order to grow, that demand reduction would make
 *   the buildout largely unnecessary, and that both nuclear and renewables
 *   are growth-dependent sectors conscripted into that treadmill rather than
 *   independent beneficiaries of it. The constraint is therefore claimed as a
 *   tangled rope: a real commons problem genuinely coordinated, and an
 *   asymmetric transfer running through the same structure.
 *
 * KEY AGENTS:
 *   - climate_policy_authorities: agenda setter (institutional/constrained) - administers the legitimacy frame, itself constrained by it
 *   - finance_capital_and_utility_shareholders: primary beneficiary (powerful/mobile) - earns regulated returns on deployed capital
 *   - high_consumption_classes: secondary beneficiary (powerful/arbitrage) - the seat mandates never reach
 *   - renewable_developers: growth-dependent payer with beneficiary residue (organized/constrained) - collects subsidies, carries the treadmill
 *   - nuclear_industry: growth-dependent payer with beneficiary residue (organized/constrained) - long-lived capital that cannot be scaled down
 *   - energy_poor_households: primary target (powerless/trapped) - pays levies first, receives efficiency last
 *   - transition_mineral_mining_communities: target (powerless/constrained) - bears material extraction under either path
 *   - degrowth_and_sufficiency_coalition: excluded voice (moderate/constrained) - present at the moral margins, absent from the investment agenda
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(climate_mitigation_legitimacy__degrowth_sufficiency_reading, 0.68).
domain_priors:suppression_score(climate_mitigation_legitimacy__degrowth_sufficiency_reading, 0.66).
domain_priors:theater_ratio(climate_mitigation_legitimacy__degrowth_sufficiency_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(climate_mitigation_legitimacy__degrowth_sufficiency_reading, extractiveness, 0.68).
narrative_ontology:constraint_metric(climate_mitigation_legitimacy__degrowth_sufficiency_reading, suppression_requirement, 0.66).
narrative_ontology:constraint_metric(climate_mitigation_legitimacy__degrowth_sufficiency_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(climate_mitigation_legitimacy__degrowth_sufficiency_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(climate_mitigation_legitimacy__degrowth_sufficiency_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(climate_mitigation_legitimacy__degrowth_sufficiency_reading, tangled_rope).
narrative_ontology:human_readable(climate_mitigation_legitimacy__degrowth_sufficiency_reading, "Climate Mitigation Legitimacy under the Degrowth/Sufficiency Reading").
narrative_ontology:topic_domain(climate_mitigation_legitimacy__degrowth_sufficiency_reading, "energy_policy/climate_mitigation/technology_governance").

domain_priors:requires_active_enforcement(climate_mitigation_legitimacy__degrowth_sufficiency_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(climate_mitigation_legitimacy__degrowth_sufficiency_reading, 'aa752a0a-79c2-4ad4-a9a6-9875e26225a9').
narrative_ontology:cs_kernel_codification('aa752a0a-79c2-4ad4-a9a6-9875e26225a9', distributed).
narrative_ontology:cs_authority_grounding('aa752a0a-79c2-4ad4-a9a6-9875e26225a9', distributed).
narrative_ontology:cs_reading_relation('aa752a0a-79c2-4ad4-a9a6-9875e26225a9', climate_mitigation_legitimacy__baseload_necessity_reading, influences).
narrative_ontology:cs_reading_relation('aa752a0a-79c2-4ad4-a9a6-9875e26225a9', climate_mitigation_legitimacy__renewable_primacy_reading, influences).
narrative_ontology:cs_reading_relation('aa752a0a-79c2-4ad4-a9a6-9875e26225a9', climate_mitigation_legitimacy__portfolio_pragmatism_reading, coexists_with).
narrative_ontology:cs_axiom('aa752a0a-79c2-4ad4-a9a6-9875e26225a9', foundational, sufficiency_prior_to_supply_expansion).
narrative_ontology:cs_axiom_status(sufficiency_prior_to_supply_expansion, holdable).
narrative_ontology:cs_axiom_grounding('aa752a0a-79c2-4ad4-a9a6-9875e26225a9', sufficiency_prior_to_supply_expansion, empirically_contingent).
narrative_ontology:cs_axiom('aa752a0a-79c2-4ad4-a9a6-9875e26225a9', foundational, growth_dependence_is_extractive).
narrative_ontology:cs_axiom_status(growth_dependence_is_extractive, holdable).
narrative_ontology:cs_axiom_grounding('aa752a0a-79c2-4ad4-a9a6-9875e26225a9', growth_dependence_is_extractive, instrumental).
narrative_ontology:cs_created_at('aa752a0a-79c2-4ad4-a9a6-9875e26225a9', '').
narrative_ontology:cs_kernel_id(climate_mitigation_legitimacy__degrowth_sufficiency_reading, climate_mitigation_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(climate_mitigation_legitimacy__degrowth_sufficiency_reading, finance_capital_and_utility_shareholders).
narrative_ontology:constraint_beneficiary(climate_mitigation_legitimacy__degrowth_sufficiency_reading, high_consumption_classes).
narrative_ontology:constraint_victim(climate_mitigation_legitimacy__degrowth_sufficiency_reading, renewable_developers).
narrative_ontology:constraint_victim(climate_mitigation_legitimacy__degrowth_sufficiency_reading, nuclear_industry).
narrative_ontology:constraint_victim(climate_mitigation_legitimacy__degrowth_sufficiency_reading, energy_poor_households).
narrative_ontology:constraint_victim(climate_mitigation_legitimacy__degrowth_sufficiency_reading, transition_mineral_mining_communities).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(climate_mitigation_legitimacy__degrowth_sufficiency_reading, renewable_developers).
narrative_ontology:constraint_beneficiary(climate_mitigation_legitimacy__degrowth_sufficiency_reading, nuclear_industry).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Legislatures, energy ministries and climate agencies in the major emitting jurisdictions. They write the subsidy, mandate and permitting rules that decide what gets built, and they answer to electorates for both reliability and emissions. Their legitimacy rests on a frame in which mitigation means more clean capacity; a frame in which it means less consumption would ask them to administer contraction, which their machinery is not built to do. Exit looks like losing office in a single cycle, not like moving to another market.
narrative_ontology:constraint_stakeholder(climate_mitigation_legitimacy__degrowth_sufficiency_reading, climate_policy_authorities, agenda_setter,
    institutional, generational, constrained, national).

% Hold equity in regulated utilities and project developers. Utility returns are set on a rate base, so capital deployed earns a regulated margin whether or not the energy is needed; developers earn on capacity built and sold. They do not administer the rules, but they staff, finance and lobby the bodies that do. Their exit is genuine: capital moves to another jurisdiction or asset class within a quarter.
narrative_ontology:constraint_stakeholder(climate_mitigation_legitimacy__degrowth_sufficiency_reading, finance_capital_and_utility_shareholders, beneficiary,
    powerful, biographical, mobile, global).

% Build and operate solar, wind and storage. They collect subsidies and power contracts, and they also carry the treadmill: the business model is capacity growth, margins compress as manufacturing scales, and they are exposed to interest rates, interconnection queues and materials prices. Under a sufficiency path their expansion franchise would shrink sharply, even though their balance sheets would be relieved of the growth race. Exit means consolidation or sale to a larger owner.
narrative_ontology:constraint_stakeholder(climate_mitigation_legitimacy__degrowth_sufficiency_reading, renewable_developers, payer,
    organized, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(climate_mitigation_legitimacy__degrowth_sufficiency_reading, renewable_developers, beneficiary).

% Operate and build baseload plants. Lifetime extensions and new builds are both argued from continuous demand growth; the capital is long-lived, heavily state-backed and financed on decades-long horizons. The growth dependence is harder here than for renewables: a large plant needs sustained or rising demand to amortize, and a demand-reduction path strands it sooner, because it cannot be scaled down in small units. Exit from a built plant is essentially closed - the asset is immovable.
narrative_ontology:constraint_stakeholder(climate_mitigation_legitimacy__degrowth_sufficiency_reading, nuclear_industry, payer,
    organized, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(climate_mitigation_legitimacy__degrowth_sufficiency_reading, nuclear_industry, beneficiary).

% Buy energy in small quantities and pay a large share of household income for it. Levies and carbon prices reach them first; efficiency programmes reach them last; demand caps under any sufficiency regime would bind a consumption that is already near subsistence. They are not in the room when the caps are designed. Exit is effectively closed: they cannot move, cannot store, and cannot self-generate without capital.
narrative_ontology:constraint_stakeholder(climate_mitigation_legitimacy__degrowth_sufficiency_reading, energy_poor_households, payer,
    powerless, immediate, trapped, local).

% Live near lithium, nickel, cobalt, graphite and copper extraction and processing. The expansion path raises demand for their labour and raises the price of their land, water and health; a demand-reduction path would lower that demand. They bear the extraction either way and hold no seat in the choice between the two. Exit is constrained: relocation means abandoning land and kin, and mine closure removes the wage.
narrative_ontology:constraint_stakeholder(climate_mitigation_legitimacy__degrowth_sufficiency_reading, transition_mineral_mining_communities, payer,
    powerless, biographical, constrained, regional).

% Hold most of the world's air travel, second homes, vehicle stock and discretionary electricity use. Mandates aimed at the grid do not reach their consumption, and where offset markets exist they buy the paper that lets them keep flying. They are the seat the arrangement serves and the one hardest to name in the policy debate. Exit is arbitrage: they can shift jurisdiction, purchase offsets, or hold assets abroad.
narrative_ontology:constraint_stakeholder(climate_mitigation_legitimacy__degrowth_sufficiency_reading, high_consumption_classes, beneficiary,
    powerful, biographical, arbitrage, global).

% Academics, NGOs and civil-society groups arguing that mitigation must reduce throughput. They are admitted to the moral margins of the summits - observers, occasional quotation - but excluded from investment agendas, rate cases and permitting decisions, and their proposals are not funded or tested at scale. Individual exit is open (consultancies and governments hire them) but costly to their standing with the constituency they speak for.
narrative_ontology:constraint_stakeholder(climate_mitigation_legitimacy__degrowth_sufficiency_reading, degrowth_and_sufficiency_coalition, excluded,
    moderate, generational, constrained, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(climate_mitigation_legitimacy__degrowth_sufficiency_reading, finance_capital_and_utility_shareholders).
narrative_ontology:fixing_cost_class(climate_mitigation_legitimacy__degrowth_sufficiency_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Prices and deploys low-carbon supply against a genuine collective-action problem: the atmosphere is a commons with a finite carbon budget, and no individual energy user can internalize the cost of their emissions. It coordinates investment, standards and price signals across jurisdictions and does deliver measurable emissions reductions per unit of generation.
% TRANSFER_FUNCTION: Moves public subsidy, consumer levies and permitting access from taxpayers and ratepayers to capital owners, utilities and equipment suppliers; moves the adjustment burden downward to energy-poor households through levies and prices, and to mining regions through material demand; concentrates the returns from guaranteed cost recovery upward.
% ABSENT_VOICES: The sufficiency coalition sits at the moral margins of the summits but outside the investment agenda, and would argue that demand reduction is the cheaper lever. Future generations and non-human species have no seat at all, though they bear the carbon budget's residual. Energy-poor households appear only as price-takers, never as agenda members, which is why the unanimity of the expansion frame is not evidence that it is uncontested.
% DISAPPEARANCE_RATIONALE: If the arrangement vanished overnight, the subsidy and mandate machinery, the capital committed to generation and the permitting regimes would all lose their basis; operators, developers and ratepayers would re-price within weeks and the pipeline would reorganize around whoever could pay. Whether that would raise or lower emissions is precisely what the sibling readings dispute - the rearrangement itself is not in doubt.
% FOUNDING_PROBLEM: Fossil energy's externalities are unpriced and the atmosphere is a finite commons, while industrial economies need abundant energy and cannot simply be told to stop.
% FOUNDING_PROBLEM_CORROBORATION: Climate science in the IPCC assessment reports corroborates the emissions constraint from outside the benefiting parties, and the IEA's own demand-side analyses corroborate that a large share of near-term mitigation potential is demand-side - which is this reading's point. Utilities and developers attest that expansion is the only reliable path, but that attestation comes from inside the benefiting set. No party outside that set attests that unfettered expansion is necessary; outside parties dispute the necessity claim rather than corroborating it.
narrative_ontology:disappearance_verdict(climate_mitigation_legitimacy__degrowth_sufficiency_reading, world_rearranges).
narrative_ontology:founding_problem_status(climate_mitigation_legitimacy__degrowth_sufficiency_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(climate_mitigation_legitimacy__degrowth_sufficiency_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(climate_mitigation_legitimacy__degrowth_sufficiency_reading, 'none', 1).
narrative_ontology:epsilon_provenance(climate_mitigation_legitimacy__degrowth_sufficiency_reading, 0.68, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(climate_mitigation_legitimacy__degrowth_sufficiency_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(climate_mitigation_legitimacy__degrowth_sufficiency_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(climate_mitigation_legitimacy__degrowth_sufficiency_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.68: high, but not maximal, because the arrangement does deliver real emissions reductions - the coordination component is genuine and a pure-snare reading would be dishonest. Suppression is 0.66 because the persistence of the expansion frame depends on actively keeping sufficiency out of investment, rate-case and permitting decisions rather than on participants preferring expansion. Theater is 0.42 and rising: pledges, offset markets and summitry increasingly substitute for throughput reduction. Accessibility collapse (0.45) is moderate - sufficiency alternatives are visible and argued - and resistance (0.55) reflects the degrowth movement, ratepayer revolt and stranded-asset litigation. The measurement series share one time grid (0, 6, 12, 18, 24, 30) so no metric is backfilled; suppression_requirement is tracked because the interval is specifically one in which the enforcement apparatus (carbon markets, subsidy regimes, permitting) hardened as the sufficiency critique gained salience.
 *
 * PERSPECTIVAL GAP:
 *   From the agenda-setter and capital seats the arrangement reads as coordination that works: the lights stay on and the grid gets cleaner. From the energy-poor seat the same arrangement reads as a levy with a moral cover. From the growth-dependent supply seats it reads as a treadmill they cannot step off - they are simultaneously the instruments of the extraction and its casualties, which is exactly why the reading puts them in the victim set while their secondary role remains beneficiary. The engine computes these divergences per seat; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   The beneficiary/victim declarations drive the engine's derivation. Finance capital and high-consumption classes collect: one through regulated returns on deployed capital, the other through the fact that no mandate reaches its consumption - both sit near the beneficiary end (d near 0), and the mobile/arbitrage exits push them further there. Energy-poor households and mining communities bear costs with trapped or constrained exits, so they sit near the full-target end (d near 1). Nuclear and renewables are declared as victims because the reading assigns them growth dependence: they collect subsidies but their margins depend on capacity growth, and a sufficiency path would strand them. A single override is authored for the institutional power atom (d = 0.35): climate policy authorities are nominally the agenda setters, but they are captured by the frame they administer and bear legitimacy costs when they deviate from it, so the structural derivation would place them too close to the beneficiary end.
 *
 * MANDATROPHY ANALYSIS:
 *   There is a real mandatrophy question here and the classification should not prejudge it. The expansion mandate was built for a grid with no cheap clean alternatives and for demand that was climbing; with cheap renewables, saturated demand in high-income jurisdictions and a live sufficiency literature, the founding problem may have shifted from 'deploy clean supply' to 'allocate a shrinking energy budget'. If so, the apparatus persists partly on inertia and theater, which would push it toward piton rather than tangled rope. The counter-case is that reliability, industrial policy and the Global South's legitimate development demand keep the founding problem live. That is why founding_problem_status is authored as contested rather than dead - a dead status with world_rearranges would be a capture claim I cannot substantiate from the structural record.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_identity,
    'This constraint is one reading of the climate_mitigation_legitimacy kernel: which structural element do the sibling readings actually disagree about?',
    'Compare the beneficiary/victim split across readings. In the baseload_necessity and renewable_primacy readings, nuclear or renewables appear as beneficiaries of a coordination structure; here both appear as payers because growth-dependence is treated as the cost. The disagreement is located on the status of the supply-side sectors, not on the emissions constraint itself.',
    'If the supply-side readings are right that these sectors are beneficiaries of genuine coordination, this reading''s victim set is misallocated and the constraint moves toward rope. If the growth-dependence claim holds, the tangled-rope classification stands.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_identity, conceptual, 'Where the readings diverge: whether growth-dependent supply sectors are beneficiaries or casualties.').

omega_variable(
    sufficiency_incidence,
    'Would a sufficiency-governed regime redistribute burden progressively, or would it cap the consumption of the energy-poor while leaving high consumers untouched?',
    'Per-capita and luxury-consumption data from jurisdictions that have imposed demand caps (wartime rationing, quota systems, airline levies): does aggregate demand fall where consumption is highest?',
    'If sufficiency caps fall on the least powerful, the reading''s own arrangement would be snare-like regardless of how the standing regime classifies, and the reading''s claim to lower extraction would fail. If caps are progressive, the reading''s lower-epsilon claim is supported.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(sufficiency_incidence, empirical, 'Whether sufficiency''s burden falls upward or downward.').

omega_variable(
    growth_dependent_victim_status,
    'Are nuclear and renewable developers victims of growth-dependence or beneficiaries of the expansion regime?',
    'Compare returns under expansion mandates versus a demand-reduction scenario: if margins track capacity built rather than energy delivered, growth-dependence is structural rather than rhetorical.',
    'If they are straightforward beneficiaries, the victim set shrinks to households and mining regions and the constraint''s directionality shifts toward a snare reading of the standing regime.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(growth_dependent_victim_status, empirical, 'Whether growth-dependent sectors are casualties or beneficiaries.').

omega_variable(
    capital_avoidance_receipt,
    'Do the gains of avoided buildout accrue to capital (higher returns on a smaller asset base) or to ratepayers (lower bills)?',
    'Rate-case analysis of allowed returns under low-growth versus high-growth scenarios, and whether demand-reduction measures are funded by the same levy base as supply subsidies.',
    'Determines whether gain_flow stays with finance capital or shifts to a ratepayer or diffuse seat, and whether the piton cell (diffuse gains plus prohibitive fixing cost) is the more accurate receipt picture.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(capital_avoidance_receipt, empirical, 'Who receives the gains when buildout is avoided.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(climate_mitigation_legitimacy__degrowth_sufficiency_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(clim_tr_t0, climate_mitigation_legitimacy__degrowth_sufficiency_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(clim_tr_t6, climate_mitigation_legitimacy__degrowth_sufficiency_reading, theater_ratio, 6, 0.24).
narrative_ontology:measurement(clim_tr_t12, climate_mitigation_legitimacy__degrowth_sufficiency_reading, theater_ratio, 12, 0.3).
narrative_ontology:measurement(clim_tr_t18, climate_mitigation_legitimacy__degrowth_sufficiency_reading, theater_ratio, 18, 0.35).
narrative_ontology:measurement(clim_tr_t24, climate_mitigation_legitimacy__degrowth_sufficiency_reading, theater_ratio, 24, 0.39).
narrative_ontology:measurement(clim_tr_t30, climate_mitigation_legitimacy__degrowth_sufficiency_reading, theater_ratio, 30, 0.42).

% Extraction over time
narrative_ontology:measurement(clim_be_t0, climate_mitigation_legitimacy__degrowth_sufficiency_reading, base_extractiveness, 0, 0.52).
narrative_ontology:measurement(clim_be_t6, climate_mitigation_legitimacy__degrowth_sufficiency_reading, base_extractiveness, 6, 0.57).
narrative_ontology:measurement(clim_be_t12, climate_mitigation_legitimacy__degrowth_sufficiency_reading, base_extractiveness, 12, 0.61).
narrative_ontology:measurement(clim_be_t18, climate_mitigation_legitimacy__degrowth_sufficiency_reading, base_extractiveness, 18, 0.64).
narrative_ontology:measurement(clim_be_t24, climate_mitigation_legitimacy__degrowth_sufficiency_reading, base_extractiveness, 24, 0.66).
narrative_ontology:measurement(clim_be_t30, climate_mitigation_legitimacy__degrowth_sufficiency_reading, base_extractiveness, 30, 0.68).

% Suppression requirement over time
narrative_ontology:measurement(clim_su_t0, climate_mitigation_legitimacy__degrowth_sufficiency_reading, suppression_requirement, 0, 0.44).
narrative_ontology:measurement(clim_su_t6, climate_mitigation_legitimacy__degrowth_sufficiency_reading, suppression_requirement, 6, 0.5).
narrative_ontology:measurement(clim_su_t12, climate_mitigation_legitimacy__degrowth_sufficiency_reading, suppression_requirement, 12, 0.55).
narrative_ontology:measurement(clim_su_t18, climate_mitigation_legitimacy__degrowth_sufficiency_reading, suppression_requirement, 18, 0.59).
narrative_ontology:measurement(clim_su_t24, climate_mitigation_legitimacy__degrowth_sufficiency_reading, suppression_requirement, 24, 0.63).
narrative_ontology:measurement(clim_su_t30, climate_mitigation_legitimacy__degrowth_sufficiency_reading, suppression_requirement, 30, 0.66).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(climate_mitigation_legitimacy__degrowth_sufficiency_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(climate_mitigation_legitimacy__degrowth_sufficiency_reading, climate_mitigation_legitimacy__baseload_necessity_reading).
narrative_ontology:affects_constraint(climate_mitigation_legitimacy__degrowth_sufficiency_reading, climate_mitigation_legitimacy__renewable_primacy_reading).
narrative_ontology:affects_constraint(climate_mitigation_legitimacy__degrowth_sufficiency_reading, climate_mitigation_legitimacy__portfolio_pragmatism_reading).

% DUAL FORMULATION NOTE:
% The four stories are readings of one kernel (climate_mitigation_legitimacy), not four constraints viewed from different angles. Each has its own epsilon over the same referent - the standing mitigation regime - assessed by its own lights, and its own beneficiary/victim allocation. The sufficiency reading influences the two supply-side readings by changing the adequacy conditions they argue over, and coexists with portfolio pragmatism, which can absorb sufficiency as one instrument among others.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(climate_mitigation_legitimacy__degrowth_sufficiency_reading, institutional, 0.35).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

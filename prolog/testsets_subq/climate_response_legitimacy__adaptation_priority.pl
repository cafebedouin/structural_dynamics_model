% ============================================================================
% CONSTRAINT STORY: climate_response_legitimacy__adaptation_priority
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-05
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_climate_response_legitimacy__adaptation_priority, []).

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
 *   constraint_id: climate_response_legitimacy__adaptation_priority
 *   human_readable: Adaptation-Priority Climate Response Regime
 *   domain: climate_policy/political_economy/intergenerational_ethics
 *
 * SUMMARY:
 *   The standing arrangement this story is about is the post-1992 climate
 *   response architecture as it actually operates: a warming trajectory is
 *   accepted as the working condition of policy, and the response is
 *   organized around protecting populations from impacts through adaptation
 *   finance, resilience infrastructure, and adaptive-capacity programs. This
 *   file is the adaptation_priority reading of the
 *   climate_response_legitimacy kernel. Because a kernel-reading story
 *   measures extraction against the standing arrangement as the reading sees
 *   it, the yardstick here is the protection actually delivered to the most
 *   exposed. By that yardstick the arrangement leaves the large majority of
 *   assessed adaptation need unfunded (the widely cited gap for developing
 *   countries is on the order of $350B annually against adaptation finance in
 *   the low tens of billions), delivers much of what it does fund as loans
 *   rather than grants, routes a substantial share of procurement back to
 *   donor-country firms and expertise, and defers the compounding residual to
 *   future generations. The coordination function is not fiction: early
 *   warning, coastal defense, drought-resistant agriculture, and heat-health
 *   response save lives where they are funded. The claim is tangled rope,
 *   real coordination and asymmetric extraction in one structure held in
 *   place by active enforcement of finance terms, and the metrics are
 *   authored independently of that claim.
 *
 * KEY AGENTS:
 *   - donor_country_governments: Primary beneficiary and agenda setter (powerful/mobile) â sets the finance terms and preserves its development model
 *   - multilateral_adaptation_funds: Administrator (institutional/constrained) â converts pledges into project cycles
 *   - resilience_infrastructure_contractors: Beneficiary (organized/mobile) â captures procurement and expertise flows
 *   - low_income_adaptation_deficit_regions: Primary target (moderate/trapped) â bears the deficit and the loan terms
 *   - coastal_low_lying_populations: Target (powerless/identity_locked) â bears the residual loss on land it cannot leave
 *   - future_generations: Target (powerless/trapped) â inherits the trajectory and the debt
 *   - mitigation_priority_advocates: Excluded voice (organized/constrained) â argues that trajectory acceptance concedes the bound on adaptation need
 *   - ipcc_assessment_process: Analytical observer (institutional/analytical) â defines what counts as adaptation need
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(climate_response_legitimacy__adaptation_priority, 0.72).
domain_priors:suppression_score(climate_response_legitimacy__adaptation_priority, 0.55).
domain_priors:theater_ratio(climate_response_legitimacy__adaptation_priority, 0.55).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(climate_response_legitimacy__adaptation_priority, extractiveness, 0.72).
narrative_ontology:constraint_metric(climate_response_legitimacy__adaptation_priority, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(climate_response_legitimacy__adaptation_priority, theater_ratio, 0.55).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(climate_response_legitimacy__adaptation_priority, accessibility_collapse, 0.48).
narrative_ontology:constraint_metric(climate_response_legitimacy__adaptation_priority, resistance, 0.58).

% --- Constraint claim ---
narrative_ontology:constraint_claim(climate_response_legitimacy__adaptation_priority, tangled_rope).
narrative_ontology:human_readable(climate_response_legitimacy__adaptation_priority, "Adaptation-Priority Climate Response Regime").
narrative_ontology:topic_domain(climate_response_legitimacy__adaptation_priority, "climate_policy/political_economy/intergenerational_ethics").

domain_priors:requires_active_enforcement(climate_response_legitimacy__adaptation_priority).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(climate_response_legitimacy__adaptation_priority, '46a59568-82ed-4126-ba7c-a545eda0eed4').
narrative_ontology:cs_kernel_codification('46a59568-82ed-4126-ba7c-a545eda0eed4', fixed_text).
narrative_ontology:cs_authority_grounding('46a59568-82ed-4126-ba7c-a545eda0eed4', distributed).
narrative_ontology:cs_reading_relation('46a59568-82ed-4126-ba7c-a545eda0eed4', climate_response_legitimacy__mitigation_priority, influences).
narrative_ontology:cs_reading_relation('46a59568-82ed-4126-ba7c-a545eda0eed4', climate_response_legitimacy__degrowth_transformation, coexists_with).
narrative_ontology:cs_axiom('46a59568-82ed-4126-ba7c-a545eda0eed4', foundational, vulnerable_population_protection_is_the_primary_obligation).
narrative_ontology:cs_axiom_status(vulnerable_population_protection_is_the_primary_obligation, holdable).
narrative_ontology:cs_axiom_grounding('46a59568-82ed-4126-ba7c-a545eda0eed4', vulnerable_population_protection_is_the_primary_obligation, deontological).
narrative_ontology:cs_axiom('46a59568-82ed-4126-ba7c-a545eda0eed4', foundational, locked_in_warming_is_a_condition_to_manage_not_a_gate_on_legitimacy).
narrative_ontology:cs_axiom_status(locked_in_warming_is_a_condition_to_manage_not_a_gate_on_legitimacy, holdable).
narrative_ontology:cs_axiom_grounding('46a59568-82ed-4126-ba7c-a545eda0eed4', locked_in_warming_is_a_condition_to_manage_not_a_gate_on_legitimacy, empirically_contingent).
narrative_ontology:cs_reference_frame('46a59568-82ed-4126-ba7c-a545eda0eed4', resilience_provision_as_core_obligation).
narrative_ontology:cs_drift_state('46a59568-82ed-4126-ba7c-a545eda0eed4', contemporary_adaptation_gap_era, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('46a59568-82ed-4126-ba7c-a545eda0eed4', '').
narrative_ontology:cs_kernel_id(climate_response_legitimacy__adaptation_priority, climate_response_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(climate_response_legitimacy__adaptation_priority, donor_country_governments).
narrative_ontology:constraint_beneficiary(climate_response_legitimacy__adaptation_priority, resilience_infrastructure_contractors).
narrative_ontology:constraint_victim(climate_response_legitimacy__adaptation_priority, low_income_adaptation_deficit_regions).
narrative_ontology:constraint_victim(climate_response_legitimacy__adaptation_priority, coastal_low_lying_populations).
narrative_ontology:constraint_victim(climate_response_legitimacy__adaptation_priority, future_generations).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Set the terms on which protection abroad is funded: how much, as loans or grants, through which funds, with which reporting and procurement rules. Their own territories face impacts too, but wealth, insurance, and fiscal capacity absorb them. The arrangement lets them show a response to the most exposed populations at a fraction of the cost of either deep abatement or compensation for loss, while their own development model continues unchanged, and they can scale the commitment up or down without consequence to themselves.
narrative_ontology:constraint_stakeholder(climate_response_legitimacy__adaptation_priority, donor_country_governments, agenda_setter,
    powerful, generational, mobile, global).
narrative_ontology:stakeholder_secondary_role(climate_response_legitimacy__adaptation_priority, donor_country_governments, beneficiary).

% Administer the money: accredit implementing entities, review proposals, disburse in tranches, and report adaptive-capacity indicators. Their mandate depends on donors continuing to capitalize them and on recipient governments continuing to apply, so they are squeezed from both sides. They convert political pledges into project cycles, and the project cycle is where the terms become concrete.
narrative_ontology:constraint_stakeholder(climate_response_legitimacy__adaptation_priority, multilateral_adaptation_funds, agenda_setter,
    institutional, generational, constrained, global).

% Win procurement for sea walls, irrigation, early-warning networks, and consulting studies paid out of adaptation finance. They are paid on delivery of works and reports, not on whether the protected population ends up safer, and a large share of the money is spent in donor-country firms and expertise. They move to whatever the next funding cycle favors.
narrative_ontology:constraint_stakeholder(climate_response_legitimacy__adaptation_priority, resilience_infrastructure_contractors, beneficiary,
    organized, biographical, mobile, global).

% Bear the distance between what protection would cost and what arrives: a fraction of assessed need, much of it as loans that add to debt service, through fragmented projects they must co-finance, staff, and report on. Their governments negotiate as blocs and implement the projects, but they cannot set the terms and cannot refuse the climate. The alternative to accepting the terms is absorbing the impacts unprotected.
narrative_ontology:constraint_stakeholder(climate_response_legitimacy__adaptation_priority, low_income_adaptation_deficit_regions, payer,
    moderate, biographical, trapped, regional).

% Face sea-level rise, salinization, and storm surge in places that are homes, lineages, and land titles. Relocation is the only adaptation usually on offer and it severs the thing being protected; they accept whatever project is sited near them because refusing the project does not refuse the water.
narrative_ontology:constraint_stakeholder(climate_response_legitimacy__adaptation_priority, coastal_low_lying_populations, payer,
    powerless, generational, identity_locked, local).

% Inherit the warming trajectory that this reading accepts as a working condition, together with the debt contracted to adapt to it. They receive compounded impacts and hold no seat in any forum that allocates the response; their only representation is through proxies who do not bear the cost.
narrative_ontology:constraint_stakeholder(climate_response_legitimacy__adaptation_priority, future_generations, payer,
    powerless, civilizational, trapped, universal).

% Argue that accepting the trajectory concedes the only thing that bounds future adaptation need, and that adaptation finance is being used as a substitute for abatement. They are present in the negotiations but not in the allocation decision; their objection is recorded and not acted on.
narrative_ontology:constraint_stakeholder(climate_response_legitimacy__adaptation_priority, mitigation_priority_advocates, excluded,
    organized, generational, constrained, global).

% Synthesizes the evidence on impacts, vulnerability, and adaptation options. It allocates no money and sets no policy, but its assessments define what counts as adaptation need, and every other seat cites it to support its position.
narrative_ontology:constraint_stakeholder(climate_response_legitimacy__adaptation_priority, ipcc_assessment_process, observer,
    institutional, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(climate_response_legitimacy__adaptation_priority, donor_country_governments).
narrative_ontology:fixing_cost_class(climate_response_legitimacy__adaptation_priority, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Delivers protection from impacts that are already locked in: early warning, flood and coastal defense, drought-tolerant agriculture, heat-health response, and the vulnerability information needed to site them. Impacts are local while capital and expertise are global, so some mechanism must match them; the coordination problem is real and would remain if this arrangement disappeared.
% TRANSFER_FUNCTION: Moves finance, mostly as loans, from donor governments and capital markets into adaptation projects in vulnerable regions; within those projects it moves procurement and expertise to donor-country firms and funds; and it moves the residual loss of warming onto the regions and generations least able to refuse it.
% ABSENT_VOICES: Future generations, who bear the compounded trajectory and the debt but hold no seat; populations displaced or bypassed by sited projects; and the mitigation-priority reading, which is present in the negotiations but absent from the allocation decision. Non-human species have no representation at all.
% DISAPPEARANCE_RATIONALE: If this finance architecture vanished overnight, the project cycle, the disbursement records, the accredited entities, and the consulting industry would vanish with it; vulnerable regions would face the impacts with whatever local capacity survives, donor governments would face renewed liability claims, and the early-warning and flood-defense functions that are genuine would have to be rebuilt on some other basis. The protection would not persist unattended.
% FOUNDING_PROBLEM: Climate impacts arrive unevenly: populations least responsible for warming have the least capacity to protect themselves, and the goods that protect them (early warning, coastal defense, drought resilience, public-health response) are public goods that no market supplies to people who cannot pay.
% FOUNDING_PROBLEM_CORROBORATION: UNEP's Adaptation Gap Report, IPCC Working Group II, the Vulnerable Twenty finance ministers, and humanitarian and municipal agencies all attest from seats outside the donor-beneficiary set that the protection gap is real and widening. Donor governments attest it too, while being the seat that benefits from an arrangement that leaves it unfunded.
narrative_ontology:disappearance_verdict(climate_response_legitimacy__adaptation_priority, world_rearranges).
narrative_ontology:founding_problem_status(climate_response_legitimacy__adaptation_priority, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(climate_response_legitimacy__adaptation_priority, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(climate_response_legitimacy__adaptation_priority, 'none', 1).
narrative_ontology:epsilon_provenance(climate_response_legitimacy__adaptation_priority, 0.72, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(climate_response_legitimacy__adaptation_priority_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(climate_response_legitimacy__adaptation_priority, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(climate_response_legitimacy__adaptation_priority_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is measured against the standing arrangement assessed by this reading's own lights, and it rises from 0.40 to 0.72 across the interval because the adaptation gap widened while finance grew slowly and shifted toward loans: the reading does not dispute that protection is happening, only that the cost of the shortfall lands on the seats least able to refuse it. Suppression (0.55) is moderate and non-physical: loans that must be serviced, projects that must be co-financed and staffed, and the absence of any liability route for the residual. Theater (0.55) is high and rising because a growing share of activity is pledge announcement, project formulation, consultancy, and indicator reporting rather than completed protective works; the early-warning and flood-defense functions that do exist are real, which is why the ratio is not higher. Accessibility collapse (0.48) is middling: for an exposed household the alternative to adaptation is simply to absorb the impact, but the alternative to this finance modality (grants, direct loss-and-damage transfers, or abatement that reduces future need) is live and contested. Resistance (0.58) is organized and real: recipient blocs, loss-and-damage advocates, and the mitigation-priority reading all contest the terms. The temporal series share one grid (0, 5, 10, 15, 20, 25, 30) so every tracked metric is authored at every examined point; suppression_requirement is included because this interval is precisely the story of the finance architecture hardening through accreditation, tranching, conditionality, and reporting rather than a static enforcement picture.
 *
 * PERSPECTIVAL GAP:
 *   From the donor seat the arrangement is a voluntary transfer that protects the most exposed at real cost to the giver. From the recipient seat the same flow is a fraction of need, delivered as debt, spent partly in the giver's own firms, and offered as a substitute for the abatement and compensation that would have reduced the harm in the first place. Contractors see a procurement stream; the funds see a mandate; future generations see a bill with no seat to contest it. The engine computes these divergences from role, power, exit, and scope; the authored claim does not adjudicate among them.
 *
 * DIRECTIONALITY LOGIC:
 *   donor_country_governments is a declared beneficiary with mobile exit and global scope, so it sits near the beneficiary end: the arrangement converts open-ended liability into a bounded voluntary budget and leaves its development model intact. resilience_infrastructure_contractors is a declared beneficiary, organized and mobile, also near that end since the finance passes through it. low_income_adaptation_deficit_regions is a declared victim with trapped exit, so it sits near the target end: it bears the gap and the loan service. coastal_low_lying_populations is a declared victim with identity-locked exit and local scope, the furthest toward the target end, because relocation is the only adaptation on offer and it severs the thing being protected. future_generations is a declared victim, trapped, at civilizational horizon: it inherits both the trajectory and the debt. multilateral_adaptation_funds is a constrained institutional administrator that neither collects the benefit nor bears the cost, so it sits near symmetric. mitigation_priority_advocates are excluded rather than targeted: they neither collect nor pay under this constraint. ipcc_assessment_process is analytical.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem, that impacts arrive on those least able to protect themselves, is live and worsening, so this is not a strict mandatrophy case. But the arrangement's operative function has drifted from delivering protection toward administering liability, and the classification has to keep both facts visible. Reading it as a snare would keep the extraction and discard the coordination: early-warning and flood-defense capacity genuinely protects people, and calling that cover would be false. Reading it as a rope would commit the opposite error, treating loan terms, tied procurement, and the deferred residual as the price of coordination rather than a transfer layered on top of it. The adaptation gap is the discriminator: a coordination structure that leaves most of the coordination need unfunded while routing the funded fraction through the beneficiary's own firms is not merely paying its own costs.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_committer_axis,
    'This constraint is the adaptation_priority reading of kernel climate_response_legitimacy; where is the disagreement with the mitigation_priority and degrowth_transformation readings located, and what would the sibling readings change structurally?',
    'Hold the physical warming record fixed and vary only the axiom layer: the mitigation_priority reading relocates the primary obligation to abatement, which shrinks the near-term victim set toward future generations and shifts beneficiaries toward carbon-market participants and low-carbon technology firms; the degrowth_transformation reading adds the growth structure of wealthy economies to the beneficiary/victim axis and pushes the time horizon from biographical toward generational.',
    'If the disagreement is located in the axioms, the three readings are three constraints with three different victim sets over the same trajectory. If it is located in the metrics, the readings differ only in measured extraction and should be collapsed into one constraint with an observer axis.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_committer_axis, conceptual, 'Committer-axis record: one reading of a contested kernel; the siblings relocate the victim set rather than dispute the warming record.').

omega_variable(
    adaptation_finance_net_flow,
    'What share of adaptation finance is grants versus loans, and what share returns to donor-country contractors and expertise?',
    'Independent analysis of OECD DAC and fund-level disbursement data tracking tied procurement, technical assistance, and repayment schedules rather than headline pledges.',
    'If most of the finance is loan-based and tied, the arrangement sits closer to a snare at the recipient seat and the beneficiary directionality of donor governments strengthens. If most is genuinely additional grants, the extraction measure drops sharply and the constraint sits nearer a rope.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(adaptation_finance_net_flow, empirical, 'Whether adaptation finance is a net transfer to vulnerable regions or a partially recycled obligation.').

omega_variable(
    trajectory_acceptance_status,
    'Is accepting the warming trajectory an empirical acknowledgment of locked-in warming or a normative concession that relaxes mitigation effort?',
    'Observe whether adaptation-priority framing is accompanied by maintained or reduced mitigation ambition in the same jurisdictions across the interval; the mitigation-priority reading predicts crowding out, the adaptation-priority reading predicts complementarity.',
    'If acceptance is a concession, the intergenerational victim weight is far larger than the biographical one and the extraction compounds over time. If it is an acknowledgment, the same extraction is unavoidable and the measured extractiveness is a floor rather than an excess.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(trajectory_acceptance_status, preference, 'Whether trajectory acceptance is descriptive or normative.').

omega_variable(
    adaptation_need_measurement,
    'Is the $350B annual adaptation finance gap a measure of need or a measure of what donors could plausibly be asked for?',
    'Compare bottom-up costing of adaptation options against top-down needs assessments under the same warming scenario, and check whether the figure moves with the trajectory accepted.',
    'A larger true need increases the extraction borne by the victim seats and strengthens the intergenerational term. A smaller need weakens the extraction claim and supports the coordination reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(adaptation_need_measurement, empirical, 'Whether the adaptation gap figure tracks need or negotiating position.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(climate_response_legitimacy__adaptation_priority, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(clim_tr_t0, climate_response_legitimacy__adaptation_priority, theater_ratio, 0, 0.22).
narrative_ontology:measurement(clim_tr_t5, climate_response_legitimacy__adaptation_priority, theater_ratio, 5, 0.28).
narrative_ontology:measurement(clim_tr_t10, climate_response_legitimacy__adaptation_priority, theater_ratio, 10, 0.34).
narrative_ontology:measurement(clim_tr_t15, climate_response_legitimacy__adaptation_priority, theater_ratio, 15, 0.4).
narrative_ontology:measurement(clim_tr_t20, climate_response_legitimacy__adaptation_priority, theater_ratio, 20, 0.46).
narrative_ontology:measurement(clim_tr_t25, climate_response_legitimacy__adaptation_priority, theater_ratio, 25, 0.51).
narrative_ontology:measurement(clim_tr_t30, climate_response_legitimacy__adaptation_priority, theater_ratio, 30, 0.55).

% Extraction over time
narrative_ontology:measurement(clim_be_t0, climate_response_legitimacy__adaptation_priority, base_extractiveness, 0, 0.4).
narrative_ontology:measurement(clim_be_t5, climate_response_legitimacy__adaptation_priority, base_extractiveness, 5, 0.45).
narrative_ontology:measurement(clim_be_t10, climate_response_legitimacy__adaptation_priority, base_extractiveness, 10, 0.51).
narrative_ontology:measurement(clim_be_t15, climate_response_legitimacy__adaptation_priority, base_extractiveness, 15, 0.57).
narrative_ontology:measurement(clim_be_t20, climate_response_legitimacy__adaptation_priority, base_extractiveness, 20, 0.62).
narrative_ontology:measurement(clim_be_t25, climate_response_legitimacy__adaptation_priority, base_extractiveness, 25, 0.67).
narrative_ontology:measurement(clim_be_t30, climate_response_legitimacy__adaptation_priority, base_extractiveness, 30, 0.72).

% Suppression requirement over time
narrative_ontology:measurement(clim_su_t0, climate_response_legitimacy__adaptation_priority, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(clim_su_t5, climate_response_legitimacy__adaptation_priority, suppression_requirement, 5, 0.34).
narrative_ontology:measurement(clim_su_t10, climate_response_legitimacy__adaptation_priority, suppression_requirement, 10, 0.38).
narrative_ontology:measurement(clim_su_t15, climate_response_legitimacy__adaptation_priority, suppression_requirement, 15, 0.42).
narrative_ontology:measurement(clim_su_t20, climate_response_legitimacy__adaptation_priority, suppression_requirement, 20, 0.46).
narrative_ontology:measurement(clim_su_t25, climate_response_legitimacy__adaptation_priority, suppression_requirement, 25, 0.51).
narrative_ontology:measurement(clim_su_t30, climate_response_legitimacy__adaptation_priority, suppression_requirement, 30, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(climate_response_legitimacy__adaptation_priority, resource_allocation).
narrative_ontology:affects_constraint(climate_response_legitimacy__adaptation_priority, climate_response_legitimacy__mitigation_priority).
narrative_ontology:affects_constraint(climate_response_legitimacy__adaptation_priority, climate_response_legitimacy__degrowth_transformation).

% DUAL FORMULATION NOTE:
% The climate_response_legitimacy kernel decomposes into three readings emitted as separate constraints: adaptation_priority (this file), mitigation_priority, and degrowth_transformation. They share the warming record and the UNFCCC/Paris text and differ in the axiom layer, what the primary obligation of a legitimate response is. Each reading relocates the victim set and the time profile of cost, and their extractiveness values differ by construction: a reading that locates legitimacy in protection measures the arrangement against the adaptation deficit, one that locates it in abatement measures it against mitigation delay, one that locates it in transformation measures it against the growth structure. They are linked rather than averaged into a single constraint because averaging would make each reading's epsilon depend on the others, which the invariance principle forbids.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

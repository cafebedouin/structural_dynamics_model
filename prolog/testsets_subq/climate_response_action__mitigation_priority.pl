% ============================================================================
% CONSTRAINT STORY: climate_response_action__mitigation_priority
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_climate_response_action__mitigation_priority, []).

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
 *   constraint_id: climate_response_action__mitigation_priority
 *   human_readable: Growth-Compatible Mitigation Priority: 2C Target, Carbon Markets, Technological Substitution
 *   domain: climate/political-economy/intergenerational-ethics
 *
 * SUMMARY:
 *   The mitigation-priority reading treats climate response as an
 *   emissions-reduction problem inside a growth economy: a shared temperature
 *   target, carbon pricing and offset markets, and technological substitution
 *   are the instruments, and GDP growth is a constraint the instruments must
 *   respect rather than a variable they may change. This story is one reading
 *   of the climate_response_action kernel. The arrangement has a real
 *   coordination function, since it makes a global externality measurable and
 *   tradable across sovereigns, and it also shifts costs systematically:
 *   abatement is borne now by high-emitting sectors and workers, adaptation
 *   is deferred for vulnerable regions, residual warming is passed to future
 *   generations, and innovation-capable economies plus market intermediaries
 *   capture the gains. The interval is a normalized 35-year window over the
 *   regime's development, and every tracked metric is authored on one shared
 *   time grid.
 *
 * KEY AGENTS:
 *   - - mitigation_policy_coalition: Agenda setter (institutional/constrained) - writes targets and market rules; bears enforcement cost, not abatement cost
 *   - - innovation_capacity_nations: Primary beneficiary (powerful/mobile) - captures technology rents, capital flows, and outsourced abatement flexibility
 *   - - carbon_market_intermediaries: Beneficiary and secondary agenda setter (organized/mobile) - earns on turnover, lobbies on accounting rules
 *   - - future_generations: Primary target (powerless/trapped) - inherits residual warming and deferred adaptation costs, no seat
 *   - - global_south_vulnerable_regions: Target (moderate/constrained) - bears impacts first, receives adaptation finance as a residual
 *   - - high_emitting_sector_workers: Target (moderate/constrained) - concentrated near-term transition costs
 *   - - offset_project_host_communities: Target (powerless/trapped) - bears land-use restrictions, receives a fraction of credit value
 *   - - climate_assessment_panel: Analytical observer (analytical/analytical) - produces the shared evidentiary reference, enforces nothing
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(climate_response_action__mitigation_priority, 0.58).
domain_priors:suppression_score(climate_response_action__mitigation_priority, 0.48).
domain_priors:theater_ratio(climate_response_action__mitigation_priority, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(climate_response_action__mitigation_priority, extractiveness, 0.58).
narrative_ontology:constraint_metric(climate_response_action__mitigation_priority, suppression_requirement, 0.48).
narrative_ontology:constraint_metric(climate_response_action__mitigation_priority, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(climate_response_action__mitigation_priority, accessibility_collapse, 0.35).
narrative_ontology:constraint_metric(climate_response_action__mitigation_priority, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(climate_response_action__mitigation_priority, tangled_rope).
narrative_ontology:human_readable(climate_response_action__mitigation_priority, "Growth-Compatible Mitigation Priority: 2C Target, Carbon Markets, Technological Substitution").
narrative_ontology:topic_domain(climate_response_action__mitigation_priority, "climate/political-economy/intergenerational-ethics").

domain_priors:requires_active_enforcement(climate_response_action__mitigation_priority).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(climate_response_action__mitigation_priority, 'ec24853a-ec2b-40cb-9ef8-ee3f76809a59').
narrative_ontology:cs_kernel_codification('ec24853a-ec2b-40cb-9ef8-ee3f76809a59', fixed_text).
narrative_ontology:cs_authority_grounding('ec24853a-ec2b-40cb-9ef8-ee3f76809a59', distributed).
narrative_ontology:cs_reading_relation('ec24853a-ec2b-40cb-9ef8-ee3f76809a59', climate_response_action__adaptation_priority, influences).
narrative_ontology:cs_reading_relation('ec24853a-ec2b-40cb-9ef8-ee3f76809a59', climate_response_action__degrowth_transformation, coexists_with).
narrative_ontology:cs_axiom('ec24853a-ec2b-40cb-9ef8-ee3f76809a59', foundational, growth_compatible_decarbonization_suffices).
narrative_ontology:cs_axiom_status(growth_compatible_decarbonization_suffices, holdable).
narrative_ontology:cs_axiom_grounding('ec24853a-ec2b-40cb-9ef8-ee3f76809a59', growth_compatible_decarbonization_suffices, instrumental).
narrative_ontology:cs_axiom('ec24853a-ec2b-40cb-9ef8-ee3f76809a59', secondary, technological_substitution_outpaces_demand_reduction).
narrative_ontology:cs_axiom_status(technological_substitution_outpaces_demand_reduction, holdable).
narrative_ontology:cs_axiom_grounding('ec24853a-ec2b-40cb-9ef8-ee3f76809a59', technological_substitution_outpaces_demand_reduction, empirically_contingent).
narrative_ontology:cs_axiom('ec24853a-ec2b-40cb-9ef8-ee3f76809a59', secondary, negotiated_binding_multilateral_targets).
narrative_ontology:cs_axiom_status(negotiated_binding_multilateral_targets, overridden).
narrative_ontology:cs_axiom_grounding('ec24853a-ec2b-40cb-9ef8-ee3f76809a59', negotiated_binding_multilateral_targets, conventional).
narrative_ontology:cs_reference_frame('ec24853a-ec2b-40cb-9ef8-ee3f76809a59', growth_compatible_market_mitigation).
narrative_ontology:cs_drift_state('ec24853a-ec2b-40cb-9ef8-ee3f76809a59', post_paris_implementation_era, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('ec24853a-ec2b-40cb-9ef8-ee3f76809a59', '').
narrative_ontology:cs_kernel_id(climate_response_action__mitigation_priority, climate_response_action).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(climate_response_action__mitigation_priority, innovation_capacity_nations).
narrative_ontology:constraint_beneficiary(climate_response_action__mitigation_priority, carbon_market_intermediaries).
narrative_ontology:constraint_victim(climate_response_action__mitigation_priority, future_generations).
narrative_ontology:constraint_victim(climate_response_action__mitigation_priority, global_south_vulnerable_regions).
narrative_ontology:constraint_victim(climate_response_action__mitigation_priority, high_emitting_sector_workers).
narrative_ontology:constraint_victim(climate_response_action__mitigation_priority, offset_project_host_communities).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The bloc of states, treaty secretariats, and finance ministries that write the emissions targets, negotiate the market rules, and administer the accounting. It sets the agenda: which instruments count as climate finance, how credits are verified, whether adaptation is funded at scale or only pledged. It bears the diplomatic and domestic cost of enforcement but not the abatement cost itself, and its members can lower ambition in the next cycle without leaving the arrangement.
narrative_ontology:constraint_stakeholder(climate_response_action__mitigation_priority, mitigation_policy_coalition, agenda_setter,
    institutional, generational, constrained, global).

% Hold the patents, manufacturing capacity, financial centers, and credit standing the mitigation pathway depends on. Emissions reduction is a growth market for them: they export clean technology, host the trading and verification industry, and attract capital leaving carbon-intensive jurisdictions. Their own abatement burden is partly outsourced through market mechanisms, so they experience the constraint as an opportunity structure rather than a cost.
narrative_ontology:constraint_stakeholder(climate_response_action__mitigation_priority, innovation_capacity_nations, beneficiary,
    powerful, generational, mobile, global).

% Developers, verifiers, traders, brokers, and registry operators who earn on transaction volume, verification contracts, and spread. Their revenue depends on turnover rather than on the atmospheric outcome, so their interest lies in expanding the mechanism and in flexible accounting rules. Capital and personnel move to whichever jurisdiction or standard is most permissive, and they lobby directly on market design.
narrative_ontology:constraint_stakeholder(climate_response_action__mitigation_priority, carbon_market_intermediaries, beneficiary,
    organized, biographical, mobile, global).
narrative_ontology:stakeholder_secondary_role(climate_response_action__mitigation_priority, carbon_market_intermediaries, agenda_setter).

% Hold no seat, no vote, and no bargaining chip. They inherit the residual warming the 2C pathway leaves after the pledged reductions, and they inherit the adaptation costs that were deferred. Their interests can only be represented by proxies whose mandate is contestable, and every deferral decision is made by people who will not bear its consequences on the same time scale.
narrative_ontology:constraint_stakeholder(climate_response_action__mitigation_priority, future_generations, payer,
    powerless, civilizational, trapped, global).
narrative_ontology:stakeholder_secondary_role(climate_response_action__mitigation_priority, future_generations, excluded).

% Face the residual impacts first and with the least capital: heat, drought, flooding, crop failure. Adaptation finance reaches them slowly, mostly as loans or mitigation-linked project money, while the mitigation-first agenda treats their resilience needs as downstream of the temperature target being met. They bargain as blocs but their priority, adaptation and loss and damage, is structurally subordinated in the market design.
narrative_ontology:constraint_stakeholder(climate_response_action__mitigation_priority, global_south_vulnerable_regions, payer,
    moderate, generational, constrained, regional).

% Bear the near-term costs in mines, refineries, and heavy industry: closures, carbon-cost pass-through, retraining, and community decline. The abatement burden is concentrated in time and place for them while the benefit is diffuse and future. Housing, skills, and pensions limit their mobility, and their organized voice is usually defensive rather than agenda-setting.
narrative_ontology:constraint_stakeholder(climate_response_action__mitigation_priority, high_emitting_sector_workers, payer,
    moderate, biographical, constrained, national).

% Live where credits are generated: forest, farmland, and sequestration projects. Their tenure and customary use are often unregistered, so carbon rights are negotiated above them; they receive a fraction of credit value while bearing the land-use restrictions the project imposes. They are rarely party to verification and have the weakest exit of any seat.
narrative_ontology:constraint_stakeholder(climate_response_action__mitigation_priority, offset_project_host_communities, payer,
    powerless, generational, trapped, local).

% Assembles the evidence base and reports the gap between pledged pathways and observed outcomes. It neither collects nor pays; it produces the shared factual reference every other seat cites. Its reports can legitimize or destabilize the arrangement's narrative, but it has no mechanism to enforce conclusions.
narrative_ontology:constraint_stakeholder(climate_response_action__mitigation_priority, climate_assessment_panel, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(climate_response_action__mitigation_priority, innovation_capacity_nations).
narrative_ontology:fixing_cost_class(climate_response_action__mitigation_priority, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Solves a genuine global-commons problem: emissions are a shared externality with no enforcer, and the arrangement supplies what no single state can supply alone, namely a shared measurable target, a common accounting language for national inventories and transfers, and a price signal that lets abatement happen where it is cheapest. Without it each sovereign faces a free-rider incentive to abate less than the collective optimum.
% TRANSFER_FUNCTION: Moves abatement obligations and money: costs land on emitters, workers, host communities, and deferred adaptation, while compliance value flows to project developers, verifiers, traders, technology holders, and financial centers. It also moves risk forward in time to future generations and outward in space to low-capacity regions.
% ABSENT_VOICES: Future generations, who bear the residual warming; offset host communities, who bear land-use restrictions without a negotiating seat; and sufficiency or degrowth positions, structurally excluded from a market-design process whose premise is growth maintenance. Adaptation-priority claimants are present but subordinated: they would argue resilience finance is a parallel obligation, not a residual.
% DISAPPEARANCE_RATIONALE: If the market architecture and the coordinated target regime vanished overnight, compliance buyers and project finance would unwind within a settlement cycle, verification bodies would lose their function, offset contracts would become unenforceable, and states would fall back to unilateral regulation and border measures. Innovation-capable economies would reallocate quickly; host communities and vulnerable regions would lose the only channel through which climate finance currently reaches them. The coordination problem would not disappear, only be handled worse, which is why the coordination function and the cost-shifting have to be judged separately.
% FOUNDING_PROBLEM: The atmosphere is a global commons with no price and no enforcer. Sovereign states face a collective-action trap in which unilateral abatement is costly at home and free-riding is rewarded, so the founding problem was to make emissions reductions measurable, comparable, and tradable across parties without a world government.
% FOUNDING_PROBLEM_CORROBORATION: Atmospheric measurements and the scientific assessment panel attest from outside the benefiting parties that the collective-action problem is still live: concentrations keep rising while pledges accumulate. Performance on that problem is more contested. Degrowth and adaptation advocates argue the market design serves the growth premise rather than the atmospheric goal, and the intermediaries' own business model, earning on volume rather than on outcome, is corroboration from inside the market that turnover is what the mechanism rewards.
narrative_ontology:disappearance_verdict(climate_response_action__mitigation_priority, world_rearranges).
narrative_ontology:founding_problem_status(climate_response_action__mitigation_priority, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(climate_response_action__mitigation_priority, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(climate_response_action__mitigation_priority, 'none', 1).
narrative_ontology:epsilon_provenance(climate_response_action__mitigation_priority, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(climate_response_action__mitigation_priority_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(climate_response_action__mitigation_priority, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(climate_response_action__mitigation_priority_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   claimed_type is tangled_rope because the arrangement satisfies both gates: a genuine coordination function (shared target, accounting language, least-cost allocation of abatement) and asymmetric extraction (costs concentrated on current emitters, workers, host communities, vulnerable regions, and future generations, held in place by accounting rules and market access). The metrics are authored independently of the claim. Extractiveness 0.58 at interval end reflects substantial cost-shifting without the coercion of a pure extraction regime. Suppression 0.48 is regulatory and discursive rather than violent: exclusion of non-growth framings, land-use restrictions on host communities, and the absence of any forum for future interests. Theater 0.42 tracks the documented gap between credit issuance and additional reductions plus the volume-driven incentive of the intermediary class. Accessibility collapse 0.35 is low because adaptation-first and degrowth alternatives remain live and articulable. Resistance 0.55 comes from workers, host communities, vulnerable regions, and sufficiency movements. The three temporal series run on the shared grid 0/7/14/21/28/35 so no end-state value is substituted into an earlier row.
 *
 * PERSPECTIVAL GAP:
 *   From the agenda-setter's seat the arrangement is coordination: a target, a market, and a technology pathway that produced measurable cost declines. From the payer seats the same structure reads as enforced cost-shifting: workers experience closure, host communities expropriation, vulnerable regions a promise of adaptation conditional on mitigation success, and future generations a ledger entry. The engine computes per-seat types from power, exit, and directionality rather than from the authored claim, so this divergence is the measurement rather than a defect.
 *
 * DIRECTIONALITY LOGIC:
 *   Innovation-capable nations and market intermediaries are the declared beneficiaries: they collect technology rents, capital flows, and transaction fees, and their mobile exit pushes directionality toward the beneficiary end. Future generations and host communities are trapped, while workers and vulnerable regions are constrained, so all four victims sit toward the full-target end. The mitigation coalition sits near the middle: it administers the constraint and also bears the diplomatic and domestic cost of enforcement. No directionality overrides are authored, because an override is keyed to a power atom and would apply to every institutional seat at once, mis-differentiating the coalition from the innovation economies when the beneficiary/victim declarations plus exit options already separate them.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification problem is that the coordination story here is true rather than merely cover: emissions accounting and trading do solve a real collective-action problem. A pure rope reading treats the cost-shifting as incidental; a pure snare reading treats the coordination as fiction. Tangled rope holds both, because the same accounting machinery that enables least-cost abatement also enables deferral of adaptation and transfer of residual risk. The genealogy question keeps it honest: the founding problem is live and attested from outside the beneficiaries, so this is not a zombie institution, but the intermediaries' volume-based revenue is a cover-story generator for why the mechanism persists beyond its stated function. Theater ratio crossing 0.4 at the end of the interval is the Goodhart drift this story is written to expose.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_mitigation_priority,
    'This constraint is one reading of kernel climate_response_action; what would the sibling readings change structurally?',
    'Cross-reading comparison: re-classify with adaptation as organizing priority, then with growth-abandonment as organizing premise, holding the referent (the standing climate-response arrangement) fixed.',
    'Under adaptation_priority the victim set shifts toward those who bear mitigation costs and the beneficiaries toward resilience providers; under degrowth_transformation the intermediary beneficiary class shrinks and throughput limits become the coordination device. The disagreement is located at the premise of maintaining GDP growth, which the three readings treat as a constraint, an accepted cost, or the thing to be abandoned.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_mitigation_priority, conceptual, 'Committer structure for the climate_response_action kernel: this story is the mitigation_priority reading against adaptation_priority and degrowth_transformation.').

omega_variable(
    carbon_removal_feasibility,
    'Is technological carbon removal feasible at the scale and cost the 2C pathway assumes?',
    'Deployed cost curves and verified removal volumes against the modeled requirement; comparison with realized deployment rates for the same technologies.',
    'If removal is infeasible at scale, the pathway''s arithmetic depends on deeper near-term reductions than the arrangement currently delivers, and the deferred costs to future generations rise accordingly.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(carbon_removal_feasibility, empirical, 'Whether assumed technological substitution is real or an accounting placeholder.').

omega_variable(
    mitigation_adaptation_finance_substitution,
    'Does mitigation-first framing crowd out adaptation finance, or is adaptation underfunded for independent reasons?',
    'Track adaptation and mitigation finance shares across jurisdictions that adopt different priority orderings, controlling for total climate finance.',
    'If substitution is established, the deferral to vulnerable regions is a structural product of this reading rather than a general regime failure, strengthening the tangled-rope reading over the pure-rope reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(mitigation_adaptation_finance_substitution, empirical, 'Whether the mitigation priority causally displaces adaptation spending.').

omega_variable(
    growth_emissions_decoupling_rate,
    'Can GDP growth be decoupled from emissions fast enough to meet the target at the assumed growth rate?',
    'Observed decoupling rates across high-income and middle-income economies compared with the rate the pathway requires.',
    'If the required decoupling exceeds any observed rate, the growth-maintenance premise is doing the work of an assumption, and the degrowth sibling gains structural support.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(growth_emissions_decoupling_rate, empirical, 'Whether growth-compatible decarbonization is observed or assumed.').

omega_variable(
    offset_additionality_integrity,
    'What share of issued credits corresponds to reductions that would not have occurred otherwise?',
    'Independent counterfactual baselines and project-level verification against alternate control regions.',
    'Low additionality converts market turnover into theater, raises the effective extraction of the arrangement, and weakens the coordination defense of the mechanism.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(offset_additionality_integrity, empirical, 'Whether carbon market volume tracks real reductions or accounting artifacts.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(climate_response_action__mitigation_priority, 0, 35).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(mitigation_priority_tr_t0, climate_response_action__mitigation_priority, theater_ratio, 0, 0.12).
narrative_ontology:measurement(mitigation_priority_tr_t7, climate_response_action__mitigation_priority, theater_ratio, 7, 0.18).
narrative_ontology:measurement(mitigation_priority_tr_t14, climate_response_action__mitigation_priority, theater_ratio, 14, 0.26).
narrative_ontology:measurement(mitigation_priority_tr_t21, climate_response_action__mitigation_priority, theater_ratio, 21, 0.33).
narrative_ontology:measurement(mitigation_priority_tr_t28, climate_response_action__mitigation_priority, theater_ratio, 28, 0.39).
narrative_ontology:measurement(mitigation_priority_tr_t35, climate_response_action__mitigation_priority, theater_ratio, 35, 0.42).

% Extraction over time
narrative_ontology:measurement(mitigation_priority_be_t0, climate_response_action__mitigation_priority, base_extractiveness, 0, 0.32).
narrative_ontology:measurement(mitigation_priority_be_t7, climate_response_action__mitigation_priority, base_extractiveness, 7, 0.38).
narrative_ontology:measurement(mitigation_priority_be_t14, climate_response_action__mitigation_priority, base_extractiveness, 14, 0.45).
narrative_ontology:measurement(mitigation_priority_be_t21, climate_response_action__mitigation_priority, base_extractiveness, 21, 0.5).
narrative_ontology:measurement(mitigation_priority_be_t28, climate_response_action__mitigation_priority, base_extractiveness, 28, 0.55).
narrative_ontology:measurement(mitigation_priority_be_t35, climate_response_action__mitigation_priority, base_extractiveness, 35, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(mitigation_priority_su_t0, climate_response_action__mitigation_priority, suppression_requirement, 0, 0.2).
narrative_ontology:measurement(mitigation_priority_su_t7, climate_response_action__mitigation_priority, suppression_requirement, 7, 0.26).
narrative_ontology:measurement(mitigation_priority_su_t14, climate_response_action__mitigation_priority, suppression_requirement, 14, 0.32).
narrative_ontology:measurement(mitigation_priority_su_t21, climate_response_action__mitigation_priority, suppression_requirement, 21, 0.38).
narrative_ontology:measurement(mitigation_priority_su_t28, climate_response_action__mitigation_priority, suppression_requirement, 28, 0.44).
narrative_ontology:measurement(mitigation_priority_su_t35, climate_response_action__mitigation_priority, suppression_requirement, 35, 0.48).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(climate_response_action__mitigation_priority, resource_allocation).
narrative_ontology:affects_constraint(climate_response_action__mitigation_priority, climate_response_action__adaptation_priority).
narrative_ontology:affects_constraint(climate_response_action__mitigation_priority, climate_response_action__degrowth_transformation).

% DUAL FORMULATION NOTE:
% Constraint family climate_response_action: three readings of one kernel, each a separate epsilon-invariant constraint. mitigation_priority (this story) fixes growth and defers adaptation; adaptation_priority fixes warming and front-loads resilience; degrowth_transformation fixes throughput. Their epsilon values differ because their victim sets and cost timings differ, not because the arrangement differs.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

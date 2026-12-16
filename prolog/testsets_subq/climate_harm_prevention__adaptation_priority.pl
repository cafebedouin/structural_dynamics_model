% ============================================================================
% CONSTRAINT STORY: climate_harm_prevention__adaptation_priority
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_climate_harm_prevention__adaptation_priority, []).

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
 *   constraint_id: climate_harm_prevention__adaptation_priority
 *   human_readable: Adaptation-Priority Climate Response Frame (resilience first, higher warming trajectory accepted)
 *   domain: climate_policy/political_economy/intergenerational_ethics
 *
 * SUMMARY:
 *   The adaptation-priority reading holds that because deep mitigation is
 *   politically and economically infeasible in the near term, legitimate
 *   climate response must prioritize resilience building and accept a higher
 *   warming trajectory. It is one reading of the climate_harm_prevention
 *   kernel, generated as a clean epsilon-invariant constraint: the sibling
 *   readings (mitigation_priority, degrowth_reading) appear only in the omega
 *   record and in cs_structure.reading_relations, never as hedges on this
 *   constraint's epsilon. The arrangement has a real coordination function
 *   (protective works, early warning, risk pooling where harms arrive faster
 *   than abatement could remove them) and a real asymmetric transfer
 *   (residual risk onto future generations, low-capacity regions, and
 *   displaced communities, with concentrated gains to carbon incumbents and
 *   dispersed avoided costs to fiscal authorities). That combination is why
 *   it is claimed as tangled_rope rather than as pure extraction.
 *
 * KEY AGENTS:
 *   - incumbent_fiscal_authorities: agenda setter and avoided-cost collector (institutional/mobile)
 *   - multilateral_adaptation_finance_bodies: finance administrator, donor-constrained (institutional/constrained)
 *   - adaptation_contracting_industry: expenditure recipient (organized/mobile)
 *   - incumbent_carbon_capital: asset-value holder defended by the accepted trajectory (powerful/mobile)
 *   - present_vulnerable_populations: mixed seat, receives protection and bears residual loss (powerless/constrained)
 *   - low_adaptation_capacity_regions: primary residual-cost bearer (powerless/trapped)
 *   - future_generations: voiceless residual-cost bearer (powerless/trapped)
 *   - climate_displaced_communities: residual-cost bearer with no formal standing (powerless/trapped)
 *   - mitigation_and_degrowth_coalitions: excluded objectors (moderate/constrained)
 *   - climate_assessment_scientists: analytical observer (analytical/analytical)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(climate_harm_prevention__adaptation_priority, 0.62).
domain_priors:suppression_score(climate_harm_prevention__adaptation_priority, 0.55).
domain_priors:theater_ratio(climate_harm_prevention__adaptation_priority, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(climate_harm_prevention__adaptation_priority, extractiveness, 0.62).
narrative_ontology:constraint_metric(climate_harm_prevention__adaptation_priority, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(climate_harm_prevention__adaptation_priority, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(climate_harm_prevention__adaptation_priority, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(climate_harm_prevention__adaptation_priority, resistance, 0.48).

% --- Constraint claim ---
narrative_ontology:constraint_claim(climate_harm_prevention__adaptation_priority, tangled_rope).
narrative_ontology:human_readable(climate_harm_prevention__adaptation_priority, "Adaptation-Priority Climate Response Frame (resilience first, higher warming trajectory accepted)").
narrative_ontology:topic_domain(climate_harm_prevention__adaptation_priority, "climate_policy/political_economy/intergenerational_ethics").

domain_priors:requires_active_enforcement(climate_harm_prevention__adaptation_priority).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(climate_harm_prevention__adaptation_priority, 'eae21da3-1856-409c-896f-1cc5b42fcf8b').
narrative_ontology:cs_kernel_codification('eae21da3-1856-409c-896f-1cc5b42fcf8b', formalized).
narrative_ontology:cs_authority_grounding('eae21da3-1856-409c-896f-1cc5b42fcf8b', expertise).
narrative_ontology:cs_interpretation_layer_present('eae21da3-1856-409c-896f-1cc5b42fcf8b').
narrative_ontology:cs_reading_relation('eae21da3-1856-409c-896f-1cc5b42fcf8b', climate_harm_prevention__mitigation_priority, coexists_with).
narrative_ontology:cs_reading_relation('eae21da3-1856-409c-896f-1cc5b42fcf8b', climate_harm_prevention__degrowth_reading, influences).
narrative_ontology:cs_axiom('eae21da3-1856-409c-896f-1cc5b42fcf8b', foundational, present_harm_prevention_priority).
narrative_ontology:cs_axiom_status(present_harm_prevention_priority, holdable).
narrative_ontology:cs_axiom_grounding('eae21da3-1856-409c-896f-1cc5b42fcf8b', present_harm_prevention_priority, deontological).
narrative_ontology:cs_axiom('eae21da3-1856-409c-896f-1cc5b42fcf8b', foundational, feasibility_bounds_legitimate_climate_policy).
narrative_ontology:cs_axiom_status(feasibility_bounds_legitimate_climate_policy, holdable).
narrative_ontology:cs_axiom_grounding('eae21da3-1856-409c-896f-1cc5b42fcf8b', feasibility_bounds_legitimate_climate_policy, empirically_contingent).
narrative_ontology:cs_reference_frame('eae21da3-1856-409c-896f-1cc5b42fcf8b', resilience_primacy_framework).
narrative_ontology:cs_drift_state('eae21da3-1856-409c-896f-1cc5b42fcf8b', post_paris_implementation_era, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('eae21da3-1856-409c-896f-1cc5b42fcf8b', '').
narrative_ontology:cs_kernel_id(climate_harm_prevention__adaptation_priority, climate_harm_prevention).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(climate_harm_prevention__adaptation_priority, adaptation_contracting_industry).
narrative_ontology:constraint_beneficiary(climate_harm_prevention__adaptation_priority, incumbent_carbon_capital).
narrative_ontology:constraint_beneficiary(climate_harm_prevention__adaptation_priority, incumbent_fiscal_authorities).
narrative_ontology:constraint_victim(climate_harm_prevention__adaptation_priority, present_vulnerable_populations).
narrative_ontology:constraint_victim(climate_harm_prevention__adaptation_priority, low_adaptation_capacity_regions).
narrative_ontology:constraint_victim(climate_harm_prevention__adaptation_priority, future_generations).
narrative_ontology:constraint_victim(climate_harm_prevention__adaptation_priority, climate_displaced_communities).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(climate_harm_prevention__adaptation_priority, present_vulnerable_populations).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Sets the budget envelope and the official framing that resilience spending is the realistic response while deep abatement is not politically available. Collects the avoided near-term abatement cost and avoids the electoral price of carbon pricing, and could reallocate toward mitigation if the political cost calculus changed. Its discretion is the hinge on which the whole arrangement turns.
narrative_ontology:constraint_stakeholder(climate_harm_prevention__adaptation_priority, incumbent_fiscal_authorities, agenda_setter,
    institutional, biographical, mobile, national).
narrative_ontology:stakeholder_secondary_role(climate_harm_prevention__adaptation_priority, incumbent_fiscal_authorities, beneficiary).

% Administers adaptation funds and defines eligibility, resilience metrics, and reporting rules that determine which projects count as legitimate response. Depends on donor pledges it does not control, so it must keep the resilience-first frame credible to the same governments that fund it. Sits inside the arrangement rather than above it.
narrative_ontology:constraint_stakeholder(climate_harm_prevention__adaptation_priority, multilateral_adaptation_finance_bodies, agenda_setter,
    institutional, generational, constrained, global).

% Builds, insures, and operates protective works, early warning systems, and climate services paid for by the front-loaded expenditure. Its order book grows with the adaptation share of budgets and does not depend on the warming trajectory being lowered; it can move to other jurisdictions and other risk markets.
narrative_ontology:constraint_stakeholder(climate_harm_prevention__adaptation_priority, adaptation_contracting_industry, beneficiary,
    organized, biographical, mobile, global).

% Holds long-lived fossil and heavy-industrial assets whose value is defended when the official response accepts a higher trajectory. It supplies political and analytical support for the infeasibility claim and defers the moment when its asset base is written down.
narrative_ontology:constraint_stakeholder(climate_harm_prevention__adaptation_priority, incumbent_carbon_capital, beneficiary,
    powerful, generational, mobile, global).

% Receives some early warning, protective works, and post-disaster transfers. Also absorbs heat, flood, crop loss, and recovery debt in the same years, and the accepted trajectory raises those losses over its lifetime. Leaving means abandoning land, kin, and livelihood, so most stay and adapt as best they can.
narrative_ontology:constraint_stakeholder(climate_harm_prevention__adaptation_priority, present_vulnerable_populations, payer,
    powerless, biographical, constrained, local).
narrative_ontology:stakeholder_secondary_role(climate_harm_prevention__adaptation_priority, present_vulnerable_populations, beneficiary).

% Small island states, delta, and dryland regions facing physical limits on what protective works can do at the accepted trajectory. They receive a small share of adaptation finance relative to need and cannot relocate a population or a coastline. Their delegations argue in the same forums where budget shares are set.
narrative_ontology:constraint_stakeholder(climate_harm_prevention__adaptation_priority, low_adaptation_capacity_regions, payer,
    powerless, generational, trapped, regional).

% Inherit the warming trajectory and the residual costs that front-loaded spending does not remove. They are not present to negotiate, consent, or litigate, and no mechanism returns the deferred cost to those who deferred it.
narrative_ontology:constraint_stakeholder(climate_harm_prevention__adaptation_priority, future_generations, payer,
    powerless, civilizational, trapped, global).

% Leave home after losses that protective works did not prevent. They carry relocation costs with little formal standing, and their displacement is the visible residue of the trajectory the frame accepts.
narrative_ontology:constraint_stakeholder(climate_harm_prevention__adaptation_priority, climate_displaced_communities, payer,
    powerless, biographical, trapped, local).

% Youth movements, degrowth networks, and mitigation-focused researchers argue that the infeasibility claim is a political choice rather than a constraint of nature or economics. They have voice in the street and in the literature but no seat at the table where the adaptation share is set.
narrative_ontology:constraint_stakeholder(climate_harm_prevention__adaptation_priority, mitigation_and_degrowth_coalitions, excluded,
    moderate, biographical, constrained, global).

% Produce the impact, adaptation-limit, and feasibility assessments that every party cites. They do not allocate funds or set the trajectory; their reports enter the contest as evidence that each side selects from.
narrative_ontology:constraint_stakeholder(climate_harm_prevention__adaptation_priority, climate_assessment_scientists, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(climate_harm_prevention__adaptation_priority, incumbent_carbon_capital).
narrative_ontology:fixing_cost_class(climate_harm_prevention__adaptation_priority, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Manages shared, local, urgent climate risk: early warning, coastal and water infrastructure, disaster response, crop and health resilience, and risk pooling are delivered where harms arrive faster than any mitigation path could remove them. It coordinates protective investment across jurisdictions that cannot each solve the problem alone.
% TRANSFER_FUNCTION: Moves fiscal resources (public budgets, insurance premiums, concessional finance) from general taxpayers and future claimants to protective works, adaptation contractors, insurers, and exposed regions, while transferring residual climate risk onto future generations, low-capacity regions, and displaced communities whose losses the works do not cover.
% ABSENT_VOICES: Future generations and low-adaptation-capacity regions cannot negotiate the trajectory; they appear only through delegations and litigation. Mitigation and degrowth coalitions are excluded from the budget table even though they contest the premise that sets the adaptation share.
% DISAPPEARANCE_RATIONALE: If the adaptation-priority frame vanished overnight, budget shares would shift toward abatement and loss-and-damage liability, the resilience metrics that justify project pipelines would lose their authority, insurance and engineering markets would reprice, and the political cover for accepting a higher trajectory would collapse. The protective works would remain useful, but the arrangement that allocates cost and risk around them would reorganize.
% FOUNDING_PROBLEM: Climate impacts arrive before emissions reduction can prevent them: communities facing heat, flood, drought, and coastal loss need protective response in the near term, and no mitigation pathway removes that harm within their lifetimes.
% FOUNDING_PROBLEM_CORROBORATION: Adaptation practitioners, municipal governments, and vulnerable-region delegations outside the beneficiary set attest that the near-term harm problem is live. The further claim that mitigation is infeasible is attested mainly by the parties that benefit from accepting it (fiscal authorities and fossil incumbents) and is contested by cost-curve analysts, mitigation researchers, and youth litigants who sit outside that set.
narrative_ontology:disappearance_verdict(climate_harm_prevention__adaptation_priority, world_rearranges).
narrative_ontology:founding_problem_status(climate_harm_prevention__adaptation_priority, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(climate_harm_prevention__adaptation_priority, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(climate_harm_prevention__adaptation_priority, 'none', 1).
narrative_ontology:epsilon_provenance(climate_harm_prevention__adaptation_priority, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(climate_harm_prevention__adaptation_priority_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(climate_harm_prevention__adaptation_priority, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(climate_harm_prevention__adaptation_priority_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness 0.62: the arrangement does not merely coordinate protection; it fixes a trajectory that assigns residual loss to seats that cannot refuse, and the assignment grows as warming accumulates. Suppression 0.55: the infeasibility claim narrows what counts as a legitimate proposal before any coercion is needed, and the narrowing has hardened over the interval as adaptation reporting and finance metrics became mandatory architecture. Theater ratio 0.45: resilience metrics, adaptation communications, and project pipelines perform a substantial share of the activity while protective delivery lags the declared targets. Accessibility collapse 0.55: physical mitigation options remain open while the political path is treated as closed, so alternatives are collapsed rhetorically rather than technically. Resistance 0.48: youth litigation, small-island delegations, and degrowth and mitigation coalitions contest the premise, though none can alter the budget share from inside. All three tracked metrics are authored on one shared grid (0, 6, 12, 18, 24, 30) so no metric inherits an end-state scalar at an earlier time point.
 *
 * PERSPECTIVAL GAP:
 *   The payer seats and the agenda-setter seat should compute differently. From the fiscal authority's position the frame is pragmatic risk management that spends real money on real protection and avoids costs that would be paid for little near-term benefit. From future generations or low-capacity regions the same frame is a decision made without them that assigns them losses they cannot escape and cannot renegotiate. From the contracting industry's position it is a stable demand stream. The engine computes this divergence from power, exit, and role; the authored claim does not adjudicate it.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiary side: adaptation_contracting_industry receives the expenditure with mobile exit (low d); incumbent_carbon_capital has its asset value defended with mobile exit (low d); incumbent_fiscal_authorities collect avoided near-term abatement cost with discretionary policy movement (low d). Target side: future_generations are trapped and powerless (high d); low_adaptation_capacity_regions are trapped by geography and capacity (high d); climate_displaced_communities are trapped after loss (high d); present_vulnerable_populations have constrained exit and receive some protective transfer, so their d is high but partially offset by that transfer. The reading's own presentation names present vulnerable populations as primary beneficiaries; the authored structure treats them as a mixed seat, and the net-incidence question is carried as an omega rather than settled here. The gain receipt is named to carbon capital because the deferred asset write-down is the most concentrated material gain; the avoided-cost gain to fiscal authorities is broader and harder to attribute to one seat.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem, near-term harm arriving before abatement can remove it, is live, so this is not an obsolete mandate; what is contested is the feasibility premise fused to it. The classification question is whether the resilience function is the arrangement's purpose or its cover. Reading it as tangled_rope keeps both facts visible: the protective function is real (the coordination half), and trajectory acceptance is not required by it (the transfer half). The R5 mismatch check is deliberately not triggered: founding_problem_status is contested rather than dead while disappearance_verdict is world_rearranges, so the arrangement is not flagged as a zombie; the open question is carried in the omega record instead of being resolved by assertion.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This constraint is one reading (adaptation_priority) of the climate_harm_prevention kernel; where exactly do the sibling readings diverge, and would a sibling framing classify the same arrangement differently?',
    'Cross-reading comparison: generate mitigation_priority and degrowth_reading as separate constraints and compare their structural data (beneficiary sets, feasibility axioms, intergenerational priority) rather than averaging them into one epsilon.',
    'Under mitigation_priority''s framing the same arrangement reads as transfer dressed as realism (higher epsilon, extraction-leaning); under adaptation_priority''s framing it retains a genuine coordination function. The disagreement is located at the feasibility premise and at the priority between present and future harm.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Committer structure: one reading of the climate_harm_prevention kernel; disagreement located at the feasibility premise and intergenerational priority.').

omega_variable(
    mitigation_infeasibility_status,
    'Is deep mitigation politically and economically infeasible, or is it a distributional choice that the arrangement''s beneficiaries prefer not to pay for?',
    'Comparative evidence: observed clean-technology cost declines, jurisdictional decarbonization records, and political-economy analysis of who blocks abatement and who bears the cost of the alternative.',
    'If mitigation is feasible at acceptable cost, the infeasibility premise is cover and the arrangement''s extraction rises toward a pure-extraction profile; if genuinely infeasible, part of the measured extraction is the price of the only available coordination.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(mitigation_infeasibility_status, empirical, 'Whether the infeasibility premise is a constraint of the world or a choice of its beneficiaries.').

omega_variable(
    present_vulnerable_incidence,
    'Do present vulnerable populations net benefit from front-loaded adaptation spending, or do they bear more residual cost than they receive in protection?',
    'Benefit-incidence studies netting adaptation transfers against residual damages for exposed populations over the same period.',
    'If net positive, they are a beneficiary seat and directionality toward them shifts toward subsidy; if net negative, they are a target seat and the arrangement''s extraction concentrates on the powerless.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(present_vulnerable_incidence, empirical, 'Net incidence of adaptation spending on present vulnerable populations.').

omega_variable(
    adaptation_limits_breach,
    'At what warming level do hard adaptation limits bind in low-capacity regions, and is the accepted trajectory beyond them?',
    'Assessment literature on adaptation limits plus observed loss-and-damage records in the most exposed regions.',
    'If limits bind within the accepted trajectory, the resilience coordination function fails for the most exposed seats and the arrangement moves toward pure extraction for them; if adaptation remains effective, the coordination half stays substantial.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(adaptation_limits_breach, empirical, 'Whether the accepted trajectory exceeds hard adaptation limits.').

omega_variable(
    intergenerational_discount_ethics,
    'What weight should future harm receive relative to present expenditure, and is the residual-risk transfer a legitimate discount or a taking from the voiceless?',
    'Normative deliberation; no empirical test resolves it. Revealed practice (budget shares, discount rates in policy appraisal) can be compared against stated principles.',
    'A high discount rate makes the residual transfer to future generations disappear from the accounting; a low one makes it the dominant cost of the arrangement.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(intergenerational_discount_ethics, preference, 'The discount weight between present expenditure and future residual harm.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(climate_harm_prevention__adaptation_priority, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(clim_tr_t0, climate_harm_prevention__adaptation_priority, theater_ratio, 0, 0.25).
narrative_ontology:measurement(clim_tr_t6, climate_harm_prevention__adaptation_priority, theater_ratio, 6, 0.3).
narrative_ontology:measurement(clim_tr_t12, climate_harm_prevention__adaptation_priority, theater_ratio, 12, 0.34).
narrative_ontology:measurement(clim_tr_t18, climate_harm_prevention__adaptation_priority, theater_ratio, 18, 0.38).
narrative_ontology:measurement(clim_tr_t24, climate_harm_prevention__adaptation_priority, theater_ratio, 24, 0.42).
narrative_ontology:measurement(clim_tr_t30, climate_harm_prevention__adaptation_priority, theater_ratio, 30, 0.45).

% Extraction over time
narrative_ontology:measurement(clim_be_t0, climate_harm_prevention__adaptation_priority, base_extractiveness, 0, 0.45).
narrative_ontology:measurement(clim_be_t6, climate_harm_prevention__adaptation_priority, base_extractiveness, 6, 0.5).
narrative_ontology:measurement(clim_be_t12, climate_harm_prevention__adaptation_priority, base_extractiveness, 12, 0.55).
narrative_ontology:measurement(clim_be_t18, climate_harm_prevention__adaptation_priority, base_extractiveness, 18, 0.58).
narrative_ontology:measurement(clim_be_t24, climate_harm_prevention__adaptation_priority, base_extractiveness, 24, 0.6).
narrative_ontology:measurement(clim_be_t30, climate_harm_prevention__adaptation_priority, base_extractiveness, 30, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(clim_su_t0, climate_harm_prevention__adaptation_priority, suppression_requirement, 0, 0.38).
narrative_ontology:measurement(clim_su_t6, climate_harm_prevention__adaptation_priority, suppression_requirement, 6, 0.42).
narrative_ontology:measurement(clim_su_t12, climate_harm_prevention__adaptation_priority, suppression_requirement, 12, 0.46).
narrative_ontology:measurement(clim_su_t18, climate_harm_prevention__adaptation_priority, suppression_requirement, 18, 0.49).
narrative_ontology:measurement(clim_su_t24, climate_harm_prevention__adaptation_priority, suppression_requirement, 24, 0.52).
narrative_ontology:measurement(clim_su_t30, climate_harm_prevention__adaptation_priority, suppression_requirement, 30, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(climate_harm_prevention__adaptation_priority, resource_allocation).
narrative_ontology:affects_constraint(climate_harm_prevention__adaptation_priority, climate_harm_prevention__mitigation_priority).
narrative_ontology:affects_constraint(climate_harm_prevention__adaptation_priority, climate_harm_prevention__degrowth_reading).

% DUAL FORMULATION NOTE:
% Constraint family for the climate_harm_prevention kernel: adaptation_priority (this story), mitigation_priority, degrowth_reading. The readings share a kernel and a referent (the standing arrangement of climate response) but differ in where they locate legitimate response, which changes their beneficiary and victim sets and therefore their epsilon. They are linked rather than merged: this reading pressures the degrowth reading (it offers a no-contraction response to the failure of mitigation-as-usual) and coexists with the mitigation reading as a simultaneously held policy position.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

% ============================================================================
% CONSTRAINT STORY: technology_legitimacy_kernel__velocity_primacy_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_technology_legitimacy_kernel__velocity_primacy_reading, []).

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
 *   constraint_id: technology_legitimacy_kernel__velocity_primacy_reading
 *   human_readable: Carbon-Budget Velocity Legitimacy Gate for Climate Technologies
 *   domain: energy_policy/climate_mitigation/technology_governance
 *
 * SUMMARY:
 *   The remaining carbon budget is a finite cumulative quantity of CO2 that
 *   can be emitted before a warming target is exceeded. This constraint makes
 *   deployment velocity the test of whether a mitigation technology is
 *   legitimate: a technology counts if and only if it can be scaled within
 *   the 2030/2050 timeline. The criterion began as a technical accounting
 *   device and became the operative gate for subsidies, green taxonomies,
 *   offtake priority, and portfolio mandates. It is one reading of
 *   technology_legitimacy_kernel; the reliability_primacy_reading would test
 *   dispatchability, and the precautionary_reading would test boundedness and
 *   reversibility of worst-case failure. The story is about the arrangement,
 *   not about whether climate mitigation is desirable.
 *
 * KEY AGENTS:
 *   - renewables_developers: collects the legitimacy transfer (organized/mobile) - short build times are the qualification
 *   - storage_and_flexibility_developers: collects the balancing transfer (organized/mobile) - paid to firm intermittent output
 *   - nuclear_developers: bears exclusion (organized/constrained) - low-carbon but slow, fails the timeline test by construction
 *   - grid_operators: bears integration cost without setting the criterion (institutional/constrained)
 *   - electricity_ratepayers: bears the tariff incidence (powerless/trapped) - disorganized, cannot exit the grid
 *   - host_communities: absent from the legitimacy conversation (powerless/trapped) - bear land-use and extraction impacts
 *   - climate_policy_regulators: administers and can revise the criterion (institutional/arbitrage)
 *   - climate_science_assessors: analytical seat (analytical/analytical) - produce the budget arithmetic all readings cite
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(technology_legitimacy_kernel__velocity_primacy_reading, 0.62).
domain_priors:suppression_score(technology_legitimacy_kernel__velocity_primacy_reading, 0.52).
domain_priors:theater_ratio(technology_legitimacy_kernel__velocity_primacy_reading, 0.34).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(technology_legitimacy_kernel__velocity_primacy_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(technology_legitimacy_kernel__velocity_primacy_reading, suppression_requirement, 0.52).
narrative_ontology:constraint_metric(technology_legitimacy_kernel__velocity_primacy_reading, theater_ratio, 0.34).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(technology_legitimacy_kernel__velocity_primacy_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(technology_legitimacy_kernel__velocity_primacy_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(technology_legitimacy_kernel__velocity_primacy_reading, tangled_rope).
narrative_ontology:human_readable(technology_legitimacy_kernel__velocity_primacy_reading, "Carbon-Budget Velocity Legitimacy Gate for Climate Technologies").
narrative_ontology:topic_domain(technology_legitimacy_kernel__velocity_primacy_reading, "energy_policy/climate_mitigation/technology_governance").

domain_priors:requires_active_enforcement(technology_legitimacy_kernel__velocity_primacy_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(technology_legitimacy_kernel__velocity_primacy_reading, '94bc750c-31be-43aa-909f-bb4ee90198f4').
narrative_ontology:cs_kernel_codification('94bc750c-31be-43aa-909f-bb4ee90198f4', formalized).
narrative_ontology:cs_authority_grounding('94bc750c-31be-43aa-909f-bb4ee90198f4', expertise).
narrative_ontology:cs_interpretation_layer_present('94bc750c-31be-43aa-909f-bb4ee90198f4').
narrative_ontology:cs_reading_relation('94bc750c-31be-43aa-909f-bb4ee90198f4', technology_legitimacy_kernel__reliability_primacy_reading, influences).
narrative_ontology:cs_reading_relation('94bc750c-31be-43aa-909f-bb4ee90198f4', technology_legitimacy_kernel__precautionary_reading, coexists_with).
narrative_ontology:cs_axiom('94bc750c-31be-43aa-909f-bb4ee90198f4', foundational, deployment_velocity_is_the_binding_legitimacy_test).
narrative_ontology:cs_axiom_status(deployment_velocity_is_the_binding_legitimacy_test, holdable).
narrative_ontology:cs_axiom_grounding('94bc750c-31be-43aa-909f-bb4ee90198f4', deployment_velocity_is_the_binding_legitimacy_test, instrumental).
narrative_ontology:cs_axiom('94bc750c-31be-43aa-909f-bb4ee90198f4', foundational, carbon_budget_exhaustion_is_irreversible).
narrative_ontology:cs_axiom_status(carbon_budget_exhaustion_is_irreversible, holdable).
narrative_ontology:cs_axiom_grounding('94bc750c-31be-43aa-909f-bb4ee90198f4', carbon_budget_exhaustion_is_irreversible, empirically_contingent).
narrative_ontology:cs_reference_frame('94bc750c-31be-43aa-909f-bb4ee90198f4', carbon_budget_deadline_standard).
narrative_ontology:cs_drift_state('94bc750c-31be-43aa-909f-bb4ee90198f4', post_paris_implementation_era, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('94bc750c-31be-43aa-909f-bb4ee90198f4', '').
narrative_ontology:cs_kernel_id(technology_legitimacy_kernel__velocity_primacy_reading, technology_legitimacy_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(technology_legitimacy_kernel__velocity_primacy_reading, renewables_developers).
narrative_ontology:constraint_beneficiary(technology_legitimacy_kernel__velocity_primacy_reading, storage_and_flexibility_developers).
narrative_ontology:constraint_victim(technology_legitimacy_kernel__velocity_primacy_reading, grid_operators).
narrative_ontology:constraint_victim(technology_legitimacy_kernel__velocity_primacy_reading, nuclear_developers).
narrative_ontology:constraint_victim(technology_legitimacy_kernel__velocity_primacy_reading, electricity_ratepayers).
narrative_ontology:constraint_vindicates(technology_legitimacy_kernel__velocity_primacy_reading, near_term_deployment_rates_determine_cumulative_emissions).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Translate carbon-budget arithmetic into binding targets, green taxonomies, subsidy eligibility rules, and permitting priority. They decide which technologies clear the deployment-timeline test and can revise how it is applied, but they are held in place by treaty commitments, statutory targets, and the investment expectations their own rules have already created.
narrative_ontology:constraint_stakeholder(technology_legitimacy_kernel__velocity_primacy_reading, climate_policy_regulators, agenda_setter,
    institutional, generational, arbitrage, national).

% Qualify for support by the nature of their product: modular construction, two-to-four-year build times, and falling unit costs. They receive subsidy, offtake priority, cheap capital, and social license from the velocity test, and they can shift capital between jurisdictions that apply it.
narrative_ontology:constraint_stakeholder(technology_legitimacy_kernel__velocity_primacy_reading, renewables_developers, beneficiary,
    organized, biographical, mobile, global).

% Supply the short-duration firming that makes fast variable generation keepable. Their market exists because the velocity test admits intermittent capacity at scale; they are paid by grid operators and ultimately by ratepayers for balancing.
narrative_ontology:constraint_stakeholder(technology_legitimacy_kernel__velocity_primacy_reading, storage_and_flexibility_developers, beneficiary,
    organized, biographical, mobile, global).

% Must keep the network stable while absorbing variable output, procuring firming capacity, and building transmission faster than their planning cycles allow. They do not set the legitimacy criterion, but they carry the integration cost it generates and are held accountable when supply fails.
narrative_ontology:constraint_stakeholder(technology_legitimacy_kernel__velocity_primacy_reading, grid_operators, payer,
    institutional, generational, constrained, continental).

% Produce low-carbon baseload but need a decade or more from final investment decision to first power, so they fail the deployment-timeline test by construction. They lose taxonomy eligibility, subsidy access, and investor legitimacy to faster technologies; their capital is long-lived and cannot easily move elsewhere.
narrative_ontology:constraint_stakeholder(technology_legitimacy_kernel__velocity_primacy_reading, nuclear_developers, payer,
    organized, generational, constrained, national).

% Pay network upgrades, balancing services, capacity payments, and the retail share of subsidy through their bills. They cannot choose the grid they are attached to, and the costs of intermittency arrive as line items years before any reliability consequence becomes visible to them.
narrative_ontology:constraint_stakeholder(technology_legitimacy_kernel__velocity_primacy_reading, electricity_ratepayers, payer,
    powerless, biographical, trapped, regional).

% Host the land, mining, and manufacturing that fast deployment requires. Their objections arrive through permitting and land-use proceedings rather than the legitimacy debate, and they bear irreversible local change in exchange for a global benefit they cannot price.
narrative_ontology:constraint_stakeholder(technology_legitimacy_kernel__velocity_primacy_reading, host_communities, excluded,
    powerless, generational, trapped, local).

% Produce the carbon-budget arithmetic and pathway comparisons that all readings of the kernel cite. They administer nothing, and their own assessments note that deep-decarbonization pathways include slow-to-build options, which is why their authority is invoked on both sides of the contest.
narrative_ontology:constraint_stakeholder(technology_legitimacy_kernel__velocity_primacy_reading, climate_science_assessors, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(technology_legitimacy_kernel__velocity_primacy_reading, renewables_developers).
narrative_ontology:fixing_cost_class(technology_legitimacy_kernel__velocity_primacy_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a single time-bounded yardstick so that governments, investors, utilities, and lenders can compare heterogeneous technologies against the same remaining carbon budget, coordinating subsidy, permitting, and portfolio decisions without relitigating each technology pairwise.
% TRANSFER_FUNCTION: Moves legitimacy, subsidy, offtake priority, and cheap capital toward technologies with short construction times (solar, wind, storage) and away from slow-to-build low-carbon options (nuclear, large hydro, CCS); moves grid-integration and firming costs onto system operators and, through tariffs, onto electricity ratepayers.
% ABSENT_VOICES: Grid dispatchers and reliability engineers whose firm-capacity concerns enter as an engineering afterthought rather than a legitimacy claim; host communities and mining regions bearing land-use and mineral costs; future ratepayers who inherit the firming obligation; nuclear operators who contest that their timelines are partly produced by the regime that excludes them.
% DISAPPEARANCE_RATIONALE: If the velocity criterion vanished overnight, green taxonomies, subsidy eligibility, portfolio mandates, and offtake priority would all need a new foundation: nuclear and other slow-build low-carbon options would re-enter capital markets, firming obligations would be reallocated, and the renewables and storage industries would lose their principal legitimacy license. The physical carbon budget would remain, but the allocation machinery built on it would reorganize within months.
% FOUNDING_PROBLEM: A finite and shrinking remaining carbon budget makes cumulative emissions the binding physical constraint, so decision-makers needed a fast, defensible way to rank heterogeneous technologies and deploy capital before the budget was exhausted rather than waiting for perfect comparative information.
% FOUNDING_PROBLEM_CORROBORATION: IPCC AR6 WGIII, outside the beneficiary set, corroborates the urgency premise but not the sufficiency of the velocity test: nearly all deep-decarbonization pathways include slow-to-build options such as nuclear, hydro, and CCS. Continental system operators corroborate that variable deployment shifts integration costs onto grid operators and ratepayers. The nuclear industry corroborates the exclusion while contesting its cause. The renewables industry attests continuing necessity. No beneficiary-independent source attests that velocity alone is a sufficient legitimacy criterion.
narrative_ontology:disappearance_verdict(technology_legitimacy_kernel__velocity_primacy_reading, world_rearranges).
narrative_ontology:founding_problem_status(technology_legitimacy_kernel__velocity_primacy_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(technology_legitimacy_kernel__velocity_primacy_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(technology_legitimacy_kernel__velocity_primacy_reading, 'none', 1).
narrative_ontology:epsilon_provenance(technology_legitimacy_kernel__velocity_primacy_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(technology_legitimacy_kernel__velocity_primacy_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(technology_legitimacy_kernel__velocity_primacy_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(technology_legitimacy_kernel__velocity_primacy_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.62 by the end of the interval because the criterion allocates real resources: capital that would otherwise flow to slow-build low-carbon projects, subsidy paid through bills, and firming capacity procured on behalf of variable output. Suppression is 0.52 rather than higher because the criterion governs through market access and eligibility rather than direct coercion, and because jurisdictions can and do defect (states that build nuclear anyway). Theater is 0.34: the timeline test genuinely ranks technologies, but a growing share of its activity is net-zero accounting that certifies portfolios rather than reducing cumulative emissions. Accessibility collapse is 0.55 - alternative legitimacy criteria (reliability, precaution) remain thinkable and are held by serious parties, but organizing around them is hard once capital and institutions are committed. Resistance is 0.60 - nuclear advocates, reliability engineers, host communities, and parts of the climate-science community contest it while it remains dominant. The measurement series run on one shared grid (0, 6, 12, 18, 24, 30) so every metric is authored at every examined time point; suppression rises fastest in the middle of the interval as taxonomies and mandates codify the test.
 *
 * PERSPECTIVAL GAP:
 *   From the regulator's seat the criterion is a coordination device that makes heterogeneous comparison tractable and is revisable. From the nuclear developer's seat the same rule is exclusion by a property (construction time) that the exclusion itself helps produce. From the grid operator's seat it is an unconsulted cost shift: someone else decides what is legitimate, and the operator is accountable for the consequences. From the ratepayer's seat it is an invisible line item. From the host community's seat it is absent entirely. The engine computes these divergences from the seats' power and exit positions; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Renewables and storage developers sit near the beneficiary end: they collect subsidy, priority, and legitimacy, and they are mobile enough to move capital to friendly jurisdictions. Nuclear developers sit near the target end despite organized power, because their capital is long-lived and their exit is constrained by the asset itself. Grid operators are institutional but exit-constrained and cost-bearing, so their directionality stays target-side despite high nominal power. Ratepayers are powerless and trapped, which puts them nearest full target with the least capacity to object. Regulators sit low-to-moderate: they administer the criterion and can shift its application. Host communities are excluded and trapped - they bear costs without a seat.
 *
 * MANDATROPHY ANALYSIS:
 *   The question is whether the velocity test has outlived its founding problem or has drifted into a self-maintaining gate. The founding problem - a finite carbon budget - is live, so this is not classic mandatrophy, and the criterion is not mostly performance. But the proxy (deployment speed) has partly decoupled from the goal (cumulative reductions): fast deployment can coexist with rising firming emissions and with cost shifts onto operators and ratepayers. That is why the structural claim is a hybrid rather than pure coordination - there is a genuine coordination function and a genuine asymmetric transfer running through the same rule. If integration costs keep being off-loaded while net-zero accounting expands, the theater ratio should rise and the arrangement would drift toward a maintained performance while still extracting. The authored metrics, not the claim, are what the engine reads.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_identity_velocity_primacy,
    'Which reading of technology_legitimacy_kernel does this constraint instantiate, and what would the sibling readings change structurally?',
    'Compare against the reliability_primacy_reading and precautionary_reading constraints on the same technology set: if the legitimacy verdicts diverge, the kernel is genuinely contested and the readings are separate constraints.',
    'If the readings differ only rhetorically they collapse into one constraint; if they diverge structurally, each remains its own epsilon-invariant story with its own beneficiary and victim sets.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_identity_velocity_primacy, conceptual, 'Committer structure: this is the velocity_primacy_reading of technology_legitimacy_kernel. The disagreement is located at the legitimacy criterion itself (velocity vs. dispatchability vs. reversibility), not at the underlying climate science. A sibling reading would move nuclear between the beneficiary and victim sets and would change whether grid operators count as cost bearers or as a criterion-setting party.').

omega_variable(
    carbon_budget_timeline_calibration,
    'What is the remaining carbon budget, and what deployment rate does it actually require by 2030 and 2050?',
    'Updated remaining-budget estimates, sectoral deployment modeling, and observed deployment rates compared against the implied pathway.',
    'A tighter budget strengthens the velocity criterion and disqualifies more technologies; a looser or overshoot-tolerant estimate weakens it and admits slower options into legitimacy.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(carbon_budget_timeline_calibration, empirical, 'The criterion''s stringency depends on contested budget arithmetic and on whether the 2030/2050 targets are binding or aspirational.').

omega_variable(
    intermittency_cost_incidence,
    'Who ultimately bears the firming and integration costs created by velocity-first deployment, and are those costs counted against the criterion?',
    'System-cost studies at increasing variable share, combined with tariff-level incidence analysis of who pays.',
    'If integration costs are large, the extractiveness borne by grid operators and ratepayers is structurally higher than the criterion''s own accounting shows, and ''fast equals legitimate'' is partly a cost shift rather than a cost reduction.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(intermittency_cost_incidence, empirical, 'Whether velocity-first deployment shifts costs onto system operators and ratepayers instead of eliminating them.').

omega_variable(
    nuclear_timeline_endogeneity,
    'Are long nuclear construction times intrinsic, or produced by the regulatory and financing environment that velocity primacy itself reinforces?',
    'Comparison of construction durations in regimes with sustained state sponsorship against regimes where the technology has been excluded from legitimacy.',
    'If the timelines are endogenous, the exclusion is circular: the technology is excluded for a property the exclusion helps create.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(nuclear_timeline_endogeneity, empirical, 'Whether exclusion by construction time is intrinsic or policy-produced.').

omega_variable(
    legacy_reversibility_tradeoff,
    'Does fast deployment trade away reversibility (land use, mineral extraction, storage hazards), making the precautionary reading''s objection structural rather than merely rhetorical?',
    'Lifecycle and legacy-cost accounting for fast-deployed technologies, compared with the worst-case failure modes of the slow-build alternatives they displace.',
    'If legacy costs are substantial, velocity primacy and precaution measure different things and the kernel may not be resolvable by evidence alone.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(legacy_reversibility_tradeoff, conceptual, 'Whether velocity-prime legitimacy systematically underweights irreversible legacy costs.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(technology_legitimacy_kernel__velocity_primacy_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(tech_tr_t0, technology_legitimacy_kernel__velocity_primacy_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement(tech_tr_t6, technology_legitimacy_kernel__velocity_primacy_reading, theater_ratio, 6, 0.14).
narrative_ontology:measurement(tech_tr_t12, technology_legitimacy_kernel__velocity_primacy_reading, theater_ratio, 12, 0.2).
narrative_ontology:measurement(tech_tr_t18, technology_legitimacy_kernel__velocity_primacy_reading, theater_ratio, 18, 0.25).
narrative_ontology:measurement(tech_tr_t24, technology_legitimacy_kernel__velocity_primacy_reading, theater_ratio, 24, 0.3).
narrative_ontology:measurement(tech_tr_t30, technology_legitimacy_kernel__velocity_primacy_reading, theater_ratio, 30, 0.34).

% Extraction over time
narrative_ontology:measurement(tech_be_t0, technology_legitimacy_kernel__velocity_primacy_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(tech_be_t6, technology_legitimacy_kernel__velocity_primacy_reading, base_extractiveness, 6, 0.38).
narrative_ontology:measurement(tech_be_t12, technology_legitimacy_kernel__velocity_primacy_reading, base_extractiveness, 12, 0.45).
narrative_ontology:measurement(tech_be_t18, technology_legitimacy_kernel__velocity_primacy_reading, base_extractiveness, 18, 0.52).
narrative_ontology:measurement(tech_be_t24, technology_legitimacy_kernel__velocity_primacy_reading, base_extractiveness, 24, 0.58).
narrative_ontology:measurement(tech_be_t30, technology_legitimacy_kernel__velocity_primacy_reading, base_extractiveness, 30, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(tech_su_t0, technology_legitimacy_kernel__velocity_primacy_reading, suppression_requirement, 0, 0.18).
narrative_ontology:measurement(tech_su_t6, technology_legitimacy_kernel__velocity_primacy_reading, suppression_requirement, 6, 0.26).
narrative_ontology:measurement(tech_su_t12, technology_legitimacy_kernel__velocity_primacy_reading, suppression_requirement, 12, 0.36).
narrative_ontology:measurement(tech_su_t18, technology_legitimacy_kernel__velocity_primacy_reading, suppression_requirement, 18, 0.43).
narrative_ontology:measurement(tech_su_t24, technology_legitimacy_kernel__velocity_primacy_reading, suppression_requirement, 24, 0.48).
narrative_ontology:measurement(tech_su_t30, technology_legitimacy_kernel__velocity_primacy_reading, suppression_requirement, 30, 0.52).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(technology_legitimacy_kernel__velocity_primacy_reading, resource_allocation).
narrative_ontology:affects_constraint(technology_legitimacy_kernel__velocity_primacy_reading, technology_legitimacy_kernel__reliability_primacy_reading).
narrative_ontology:affects_constraint(technology_legitimacy_kernel__velocity_primacy_reading, technology_legitimacy_kernel__precautionary_reading).

% DUAL FORMULATION NOTE:
% Constraint family technology_legitimacy_kernel: one kernel (what makes a mitigation technology legitimate), three readings. This file is the velocity reading (legitimacy iff scale deployment within the carbon-budget timeline). The reliability reading tests dispatchable baseload; the precautionary reading tests bounded, reversible worst-case failure and legacy cost. The readings share the same referent - the standing legitimacy gate over climate technologies - and differ in epsilon because they admit different technology sets and distribute costs to different seats. Velocity deployment creates the intermittency that raises the reliability reading's salience, which is why the edge to that sibling is an influence rather than a coexistence.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

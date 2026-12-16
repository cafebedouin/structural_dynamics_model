% ============================================================================
% CONSTRAINT STORY: climate_mitigation_imperative__systems_transition_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_climate_mitigation_imperative__systems_transition_reading, []).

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
 *   constraint_id: climate_mitigation_imperative__systems_transition_reading
 *   human_readable: Climate Mitigation Imperative as Centralized Transition Governance (Systems-Transition Reading)
 *   domain: energy_policy/climate_mitigation/technology_governance
 *
 * SUMMARY:
 *   The climate mitigation imperative is not a single constraint but a
 *   kernel: a persisting commitment that different parties read differently.
 *   This story instantiates the systems-transition reading, which holds that
 *   mitigation is not merely a carbon quantity to be minimized but a
 *   transformation of who owns and decides the energy system. On this reading
 *   the standing arrangement under contest is the centralized
 *   transition-governance regime: the regulatory compact, the interconnection
 *   architecture, the capital pipeline, and the expert authority through
 *   which decarbonization is executed as a like-for-like replacement of large
 *   plants and large institutions. The regime coordinates real physical work
 *   and simultaneously concentrates the returns on that work. Nuclear power
 *   is the reading's central exhibit: a technology whose capital intensity,
 *   security requirements, waste custodianship, and institutional longevity
 *   reproduce the concentrated authority the transition is supposed to
 *   dissolve. The reading places nuclear-dependent communities on the
 *   cost-bearing side of the ledger while operators sit on the collecting
 *   side; the industry claims the opposite. The claim/metric gap is
 *   deliberate: this story is CLAIMED as tangled_rope (real coordination
 *   entangled with extraction) while the metrics describe a substantially
 *   extractive, actively enforced arrangement. The engine measures the
 *   divergence; the claim is not tuned to it.
 *
 * KEY AGENTS:
 *   - centralized_generation_incumbents: Primary beneficiary and agenda-setter (institutional/constrained) â owns the dispatchable fleet and administers the transition's rules
 *   - nuclear_incumbent_operators: Beneficiary (institutional/constrained) â collects cost-of-service, credits, guarantees, and liability caps
 *   - grid_and_interconnection_operators: Agenda-setter (institutional/arbitrage) â allocates access through the queue
 *   - institutional_climate_financiers: Beneficiary (organized/mobile) â underwrites the utility-scale pipeline
 *   - distributed_renewable_operators: Mixed seat (moderate/constrained) â gains legitimacy, pays for access
 *   - energy_poor_households: Primary target (powerless/trapped) â carries charges and combustion burden
 *   - nuclear_host_and_waste_communities: Target (powerless/trapped) â carries nuclear risk and custodianship
 *   - fossil_frontline_communities: Target (powerless/identity-locked) â carries extraction and combustion burden while tied to its employment
 *   - energy_democracy_movements: Excluded (organized/constrained) â would object, is not seated
 *   - national_energy_ministries: Agenda-setter (institutional/constrained) â legislates targets within commitments already made
 *   - integrated_assessment_modelers: Analytical observer (analytical/analytical) â adjudicates what counts as mitigation
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(climate_mitigation_imperative__systems_transition_reading, 0.66).
domain_priors:suppression_score(climate_mitigation_imperative__systems_transition_reading, 0.72).
domain_priors:theater_ratio(climate_mitigation_imperative__systems_transition_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(climate_mitigation_imperative__systems_transition_reading, extractiveness, 0.66).
narrative_ontology:constraint_metric(climate_mitigation_imperative__systems_transition_reading, suppression_requirement, 0.72).
narrative_ontology:constraint_metric(climate_mitigation_imperative__systems_transition_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(climate_mitigation_imperative__systems_transition_reading, accessibility_collapse, 0.52).
narrative_ontology:constraint_metric(climate_mitigation_imperative__systems_transition_reading, resistance, 0.58).

% --- Constraint claim ---
narrative_ontology:constraint_claim(climate_mitigation_imperative__systems_transition_reading, tangled_rope).
narrative_ontology:human_readable(climate_mitigation_imperative__systems_transition_reading, "Climate Mitigation Imperative as Centralized Transition Governance (Systems-Transition Reading)").
narrative_ontology:topic_domain(climate_mitigation_imperative__systems_transition_reading, "energy_policy/climate_mitigation/technology_governance").

domain_priors:requires_active_enforcement(climate_mitigation_imperative__systems_transition_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(climate_mitigation_imperative__systems_transition_reading, '347ab502-9c52-4b55-8741-965420b788f3').
narrative_ontology:cs_kernel_codification('347ab502-9c52-4b55-8741-965420b788f3', distributed).
narrative_ontology:cs_authority_grounding('347ab502-9c52-4b55-8741-965420b788f3', expertise).
narrative_ontology:cs_interpretation_layer_present('347ab502-9c52-4b55-8741-965420b788f3').
narrative_ontology:cs_reading_relation('347ab502-9c52-4b55-8741-965420b788f3', climate_mitigation_imperative__portfolio_optimization_reading, influences).
narrative_ontology:cs_reading_relation('347ab502-9c52-4b55-8741-965420b788f3', climate_mitigation_imperative__opportunity_cost_reading, coexists_with).
narrative_ontology:cs_axiom('347ab502-9c52-4b55-8741-965420b788f3', foundational, democratic_control_is_constitutive_of_mitigation).
narrative_ontology:cs_axiom_status(democratic_control_is_constitutive_of_mitigation, holdable).
narrative_ontology:cs_axiom_grounding('347ab502-9c52-4b55-8741-965420b788f3', democratic_control_is_constitutive_of_mitigation, deontological).
narrative_ontology:cs_axiom('347ab502-9c52-4b55-8741-965420b788f3', foundational, nuclear_centralization_is_incompatible_with_energy_democracy).
narrative_ontology:cs_axiom_status(nuclear_centralization_is_incompatible_with_energy_democracy, holdable).
narrative_ontology:cs_axiom_grounding('347ab502-9c52-4b55-8741-965420b788f3', nuclear_centralization_is_incompatible_with_energy_democracy, empirically_contingent).
narrative_ontology:cs_reference_frame('347ab502-9c52-4b55-8741-965420b788f3', democratic_energy_sovereignty).
narrative_ontology:cs_drift_state('347ab502-9c52-4b55-8741-965420b788f3', contemporary_utility_scale_transition, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('347ab502-9c52-4b55-8741-965420b788f3', '').
narrative_ontology:cs_kernel_id(climate_mitigation_imperative__systems_transition_reading, climate_mitigation_imperative).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(climate_mitigation_imperative__systems_transition_reading, centralized_generation_incumbents).
narrative_ontology:constraint_beneficiary(climate_mitigation_imperative__systems_transition_reading, nuclear_incumbent_operators).
narrative_ontology:constraint_beneficiary(climate_mitigation_imperative__systems_transition_reading, institutional_climate_financiers).
narrative_ontology:constraint_beneficiary(climate_mitigation_imperative__systems_transition_reading, distributed_renewable_operators).
narrative_ontology:constraint_victim(climate_mitigation_imperative__systems_transition_reading, energy_poor_households).
narrative_ontology:constraint_victim(climate_mitigation_imperative__systems_transition_reading, nuclear_host_and_waste_communities).
narrative_ontology:constraint_victim(climate_mitigation_imperative__systems_transition_reading, fossil_frontline_communities).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(climate_mitigation_imperative__systems_transition_reading, distributed_renewable_operators).
narrative_ontology:constraint_vindicates(climate_mitigation_imperative__systems_transition_reading, least_cost_technocratic_planning).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Own and operate the large dispatchable fleet (fossil, hydro, and nuclear) and sit on the technical and standard-setting bodies that define 'least cost' and 'reliable.' They keep their balance sheets relevant by making decarbonization look like the replacement of big plants with other big plants, and their returns depend on the regulatory compact they help administer. Exit is constrained: they are regulated monopolies whose asset base is the arrangement.
narrative_ontology:constraint_stakeholder(climate_mitigation_imperative__systems_transition_reading, centralized_generation_incumbents, agenda_setter,
    institutional, generational, constrained, national).

% Collect cost-of-service recovery, zero-emission credits, loan guarantees, and a statutory cap on accident liability. The centralized architecture is their habitat: reactors require long-lived institutions, security perimeters, and credentialed authority to operate. They argue they are the only firm low-carbon capacity available at scale, and they also carry construction-cost risk that has repeatedly punished their balance sheets. The reading treats them as a net collector, not a casualty.
narrative_ontology:constraint_stakeholder(climate_mitigation_imperative__systems_transition_reading, nuclear_incumbent_operators, beneficiary,
    institutional, generational, constrained, national).

% Administer interconnection queues, study processes, and rate design: they decide which projects connect, in what order, and who pays for network upgrades. Their own returns are largely insulated from which generator wins, which lets them present themselves as neutral arbiters while the queue itself allocates the transition.
narrative_ontology:constraint_stakeholder(climate_mitigation_imperative__systems_transition_reading, grid_and_interconnection_operators, agenda_setter,
    institutional, generational, arbitrage, national).

% Underwrite utility-scale projects with concessional capital and de-risking guarantees. They prefer large, bankable, single-counterparty deals to thousands of small ones, and their exit is genuinely mobile: capital can move to another asset class. That mobility is why they need the arrangement's rules more than they need any particular project.
narrative_ontology:constraint_stakeholder(climate_mitigation_imperative__systems_transition_reading, institutional_climate_financiers, beneficiary,
    organized, generational, mobile, global).

% Run rooftop solar, community wind, and small storage. The imperative gives them legitimacy and demand, while the implementation gives them queue positions behind utility-scale projects, standby charges, and export limits. They collect from the arrangement in principle and pay for it in practice; their exit is constrained by interconnection physics and by rules written by the seats above them.
narrative_ontology:constraint_stakeholder(climate_mitigation_imperative__systems_transition_reading, distributed_renewable_operators, beneficiary,
    moderate, biographical, constrained, regional).
narrative_ontology:stakeholder_secondary_role(climate_mitigation_imperative__systems_transition_reading, distributed_renewable_operators, payer).

% Carry fixed charges, capital-project rate increases, and the combustion burden that centralized siting concentrates near them. They have almost no standing in the proceedings that set their rates, and exit is unavailable because energy is a necessity of life. Their horizon is the next bill, the next outage, the next heat wave.
narrative_ontology:constraint_stakeholder(climate_mitigation_imperative__systems_transition_reading, energy_poor_households, payer,
    powerless, immediate, trapped, local).

% Host reactors, uranium mines, and waste facilities. They carry accident risk, decommissioning uncertainty, and a custodial burden that outlives every institution that has promised to manage it, while the revenues flow to operators and shareholders. Their consent is managed through employment and compensation packages, and they negotiate with a company and a regulator far above their scale. The reading places them on the nuclear cost-bearing side.
narrative_ontology:constraint_stakeholder(climate_mitigation_imperative__systems_transition_reading, nuclear_host_and_waste_communities, payer,
    powerless, civilizational, trapped, local).

% Bear the extraction, refining, and combustion burden while transition capital flows elsewhere. Their employment is tied to the system that harms them, which makes them simultaneously its casualties and its defenders. Exit is constrained by geography, housing, and skills that do not transfer, and the identity of the town is fused with the industry.
narrative_ontology:constraint_stakeholder(climate_mitigation_imperative__systems_transition_reading, fossil_frontline_communities, payer,
    powerless, generational, identity_locked, regional).

% Cooperatives, municipalization campaigns, and climate-justice organizations that argue the transition's governance should be democratized. They get comment periods, not seats. Their proposals are admitted as testimony and disposed of as technical objections, and their participation is what the arrangement's legitimacy paperwork requires.
narrative_ontology:constraint_stakeholder(climate_mitigation_imperative__systems_transition_reading, energy_democracy_movements, excluded,
    organized, biographical, constrained, national).

% Set targets, subsidies, and permitting, and mediate between the incumbents and the imperative. Their authority is real but bounded by capital commitments already made and by the technical bodies that supply the numbers they legislate against.
narrative_ontology:constraint_stakeholder(climate_mitigation_imperative__systems_transition_reading, national_energy_ministries, agenda_setter,
    institutional, generational, constrained, national).

% Produce the scenario space in which a 'mitigation pathway' is defined. Their model structures decide which technologies appear as options and at what cost, so the authority to adjudicate what counts as mitigation is partly theirs, even though they neither collect the returns nor bear the risks.
narrative_ontology:constraint_stakeholder(climate_mitigation_imperative__systems_transition_reading, integrated_assessment_modelers, observer,
    analytical, generational, analytical, global).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Coordinates the physical decarbonization of electricity: dispatch and frequency control, reserve sharing, standards that let intermittent and firm resources interoperate, and capital formation for projects whose lead times exceed any single firm's planning horizon.
% TRANSFER_FUNCTION: Moves ratepayer revenue, public subsidy, and concessional capital toward the owners of centralized generation and transmission assets, and moves authority over the pace, shape, and ownership of the transition toward incumbents and the expert bodies they staff. Risk moves the other way, from asset owners to host communities, ratepayers, and future custodians of waste.
% ABSENT_VOICES: Energy democracy movements, community energy cooperatives, and the host communities of nuclear and fossil infrastructure are not seated at the proceeding. They would object that the transition's architecture is decided before they are consulted, that 'mitigation' is defined by models that price carbon but not consent, and that the people who carry the risk are never the people who sign for it. They appear as commenters and intervenors, not as deciders.
% DISAPPEARANCE_RATIONALE: If the centralized transition-governance regime vanished overnight, something would have to coordinate frequency, reserves, and interconnection immediately, because the physical system cannot run ungoverned. What would rearrange is less the electrons than the authority: municipal utilities, cooperatives, regional grid organizations, and the financiers who currently underwrite utility-scale projects would all have to renegotiate who decides. The reliability function would be re-established by some successor arrangement; the distribution of who pays and who decides is what would actually change.
% FOUNDING_PROBLEM: Industrial energy systems concentrate both emissions and the decision power needed to abate them. Mitigation requires coordinated, system-level change that no household or single firm can accomplish alone: someone must plan the grid, finance long-lived assets, and allocate the transition's costs.
% FOUNDING_PROBLEM_CORROBORATION: The emissions premise is corroborated by everyone. Whether the centralized governance structure still serves it is attested mainly by its beneficiaries (utilities, reactor vendors, project financiers) and by the modeling community they fund. Independent grid studies, energy-democracy scholarship, municipalization campaigns, and host-community testimony attest that the structure's persistence is better explained by capital and authority concentration than by a coordination requirement. No seat outside the benefiting set attests that centralized, nuclear-inclusive governance is the only way to coordinate decarbonization.
narrative_ontology:disappearance_verdict(climate_mitigation_imperative__systems_transition_reading, world_rearranges).
narrative_ontology:founding_problem_status(climate_mitigation_imperative__systems_transition_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(climate_mitigation_imperative__systems_transition_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(climate_mitigation_imperative__systems_transition_reading, 'none', 1).
narrative_ontology:epsilon_provenance(climate_mitigation_imperative__systems_transition_reading, 0.66, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(climate_mitigation_imperative__systems_transition_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(climate_mitigation_imperative__systems_transition_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(climate_mitigation_imperative__systems_transition_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is set at 0.66 because the arrangement's returns are decoupled from the marginal cost of the services it renders: rate-base recovery, zero-emission credits, loan guarantees, and liability caps flow to asset owners while the reliability service is produced by a workforce and paid for by ratepayers. Suppression is higher, at 0.72, because persistence depends less on participant preference than on controlling the terms of access: interconnection queues, standing rules, preemption, and rate design decide who may even propose an alternative. Theater is 0.42: the technical work is real, but a growing share of activity is participation paperwork and clean-energy branding that legitimates an unchanged authority distribution. Accessibility collapse (0.52) is middling because distributed alternatives are technically feasible and legally possible in many jurisdictions; resistance (0.58) is substantial because municipalization, cooperatives, and host-community interventions keep contesting the arrangement. The claim of tangled_rope is authored from the structure, not from the metrics: the coordination function is genuine and the extraction rides it. The measurement series share a single six-point grid so every metric is honestly asserted at every examined time point; suppression_requirement is tracked because the interval's defining dynamic is the hardening of enforcement machinery (queue management, cybersecurity and siting authority, preemption doctrine), not a shift in extraction alone.
 *
 * PERSPECTIVAL GAP:
 *   Seats with mobility and analytical distance (financiers, grid operators, modelers) experience the arrangement as a functioning system with technical problems. Seats trapped by place or necessity (households, host communities) experience the same structure as decisions made elsewhere with their names attached to the consequences. The gap is produced by exit options and time horizons, not by disagreement about facts: the household and the operator can agree on every number and still compute opposite directionalities. The engine derives this from the declared roles, power levels, and exit options; the reading's nuclear claim does not adjudicate it.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are the seats that collect from the arrangement without bearing its principal risks: centralized generation incumbents (rate-base returns and agenda power), nuclear operators (credits, guarantees, liability caps), institutional financiers (bankable deal flow with de-risking), and distributed renewable operators, who receive legitimacy and demand even while paying for access. Targets are the seats that carry the costs: energy-poor households (fixed charges, rate increases, combustion burden, no exit), nuclear host and waste communities (risk and custodial burden with revenues flowing elsewhere), and fossil frontline communities (whose livelihood is fused to the system that harms them, hence identity_locked rather than merely trapped). The excluded seat (energy democracy movements) is kept out rather than loaded, which is why it is not authored as a payer even though it bears suppression. No explicit directionality override is used: the beneficiary/victim declarations plus exit options already distinguish the seats, so the derivation chain should produce the right values on its own.
 *
 * MANDATROPHY ANALYSIS:
 *   The arrangement's mandate was coordination of a system-level transition. The classification question is whether what persists is that mandate or the authority distribution built around it. Two errors are available. Treating the arrangement as a pure extraction mechanism would misread a real coordination function: the grid does keep the lights on, and someone must plan reserves and interconnection. Treating it as pure coordination would accept the cover story: the technical function does not require that the returns, the agenda, and the risk be distributed as they are. Authoring it as tangled_rope with high suppression and a contested genealogy keeps both facts on the record, and the genealogy consumer can then check whether the founding problem is declared dead while the world would plainly rearrange without the arrangement, or declared live while every seat outside the benefiting set says otherwise.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where does the disagreement among readings of the climate mitigation imperative actually sit: at the nuclear placement, at the unit of optimization, or at the authority to define what counts as mitigation?',
    'Compare this reading with the portfolio-optimization and opportunity-cost readings element by element: the nuclear placement (beneficiary vs. cost-bearer), the optimization target (democratic control vs. dollars per tonne vs. total abatement), and who holds authority to define mitigation.',
    'If the readings differ only on the nuclear placement, they are variations on one constraint. If they differ on who defines mitigation, they are structurally different constraints and the family should be read as three separate objects linked by network edges rather than as one object with a measurement parameter.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Kernel-level location of disagreement among sibling readings.').

omega_variable(
    centralized_architecture_necessity,
    'Is a centralized, utility-scale electricity architecture a physical requirement of reliable decarbonized power, or a governance choice that could be otherwise?',
    'Natural experiments in high-renewable grids with distributed and community-owned resources, plus the record of islanded and cooperative grids that maintain reliability at smaller scale.',
    'If centralized architecture is necessary for reliability, a large share of the measured extraction is the price of the coordination itself. If it is a choice, the extraction is overhead captured by the parties who administer it.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(centralized_architecture_necessity, empirical, 'Whether centralization is a physical necessity or a governance choice.').

omega_variable(
    nuclear_risk_return_distribution,
    'Who collects nuclear power''s returns and who bears its costs?',
    'Financial disclosure of cost-of-service recovery and subsidies, statutory liability caps and their actuarial value, waste-fund accounting, and host-community agreements compared against local risk estimates.',
    'If returns concentrate upward while risk concentrates downward, host communities belong on the cost-bearing side while operators sit on the collecting side. If host communities are compensated above their risk, the reading''s nuclear claim loses force.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(nuclear_risk_return_distribution, empirical, 'Distribution of nuclear costs and returns across seats.').

omega_variable(
    suppression_mechanism,
    'Is the exclusion of democratic control from transition governance structural or internalized?',
    'Compare participation in proceedings where standing rules are relaxed against those where they are not. If participation stays low after formal barriers are removed, the suppression is substantially internalized.',
    'If internalized, the arrangement''s effective suppression is higher than the structural measures alone suggest: communities carry the exclusion with them. If purely structural, removing interconnection and standing rules should be sufficient.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(suppression_mechanism, empirical, 'Structural vs. internalized suppression of democratic participation.').

omega_variable(
    mitigation_constraint_identity,
    'Is the constraint under analysis the physical carbon budget or the governance structure that defines what counts as mitigation?',
    'Apply the epsilon-invariance test: measure the same arrangement by carbon abated and by decision authority concentrated. If extractiveness changes markedly across observables, they are two constraints.',
    'If they are two constraints, this story should be read as the governance component only; the carbon-budget component would carry a different extractiveness and probably a different type, and the two should be linked through network edges rather than averaged.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(mitigation_constraint_identity, conceptual, 'Whether the mitigation constraint is a carbon target or a governance structure.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(climate_mitigation_imperative__systems_transition_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(clim_tr_t0, climate_mitigation_imperative__systems_transition_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(clim_tr_t6, climate_mitigation_imperative__systems_transition_reading, theater_ratio, 6, 0.26).
narrative_ontology:measurement(clim_tr_t12, climate_mitigation_imperative__systems_transition_reading, theater_ratio, 12, 0.31).
narrative_ontology:measurement(clim_tr_t18, climate_mitigation_imperative__systems_transition_reading, theater_ratio, 18, 0.35).
narrative_ontology:measurement(clim_tr_t24, climate_mitigation_imperative__systems_transition_reading, theater_ratio, 24, 0.39).
narrative_ontology:measurement(clim_tr_t30, climate_mitigation_imperative__systems_transition_reading, theater_ratio, 30, 0.42).

% Extraction over time
narrative_ontology:measurement(clim_be_t0, climate_mitigation_imperative__systems_transition_reading, base_extractiveness, 0, 0.45).
narrative_ontology:measurement(clim_be_t6, climate_mitigation_imperative__systems_transition_reading, base_extractiveness, 6, 0.51).
narrative_ontology:measurement(clim_be_t12, climate_mitigation_imperative__systems_transition_reading, base_extractiveness, 12, 0.56).
narrative_ontology:measurement(clim_be_t18, climate_mitigation_imperative__systems_transition_reading, base_extractiveness, 18, 0.6).
narrative_ontology:measurement(clim_be_t24, climate_mitigation_imperative__systems_transition_reading, base_extractiveness, 24, 0.63).
narrative_ontology:measurement(clim_be_t30, climate_mitigation_imperative__systems_transition_reading, base_extractiveness, 30, 0.66).

% Suppression requirement over time
narrative_ontology:measurement(clim_su_t0, climate_mitigation_imperative__systems_transition_reading, suppression_requirement, 0, 0.55).
narrative_ontology:measurement(clim_su_t6, climate_mitigation_imperative__systems_transition_reading, suppression_requirement, 6, 0.61).
narrative_ontology:measurement(clim_su_t12, climate_mitigation_imperative__systems_transition_reading, suppression_requirement, 12, 0.66).
narrative_ontology:measurement(clim_su_t18, climate_mitigation_imperative__systems_transition_reading, suppression_requirement, 18, 0.69).
narrative_ontology:measurement(clim_su_t24, climate_mitigation_imperative__systems_transition_reading, suppression_requirement, 24, 0.71).
narrative_ontology:measurement(clim_su_t30, climate_mitigation_imperative__systems_transition_reading, suppression_requirement, 30, 0.72).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(climate_mitigation_imperative__systems_transition_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(climate_mitigation_imperative__systems_transition_reading, climate_mitigation_imperative__portfolio_optimization_reading).
narrative_ontology:affects_constraint(climate_mitigation_imperative__systems_transition_reading, climate_mitigation_imperative__opportunity_cost_reading).

% DUAL FORMULATION NOTE:
% Constraint family: the climate mitigation imperative decomposes into three readings of what mitigation requires, per the epsilon-invariance principle. The systems-transition reading takes the imperative to constrain governance (who owns and decides), the portfolio-optimization reading takes it to constrain technology choice (which sources to build), and the opportunity-cost reading takes it to constrain spending (what to build per dollar and year). They share a referent (the standing energy-transition arrangement) but not a referent description, so each carries its own extractiveness, its own beneficiary/victim structure, and its own type. The systems-transition reading influences the portfolio reading by changing the legitimacy conditions under which portfolio maximization is justified (democratic authorization becomes a constraint on the feasible set), while coexisting with the opportunity-cost reading, whose economic case for or against nuclear neither depends on nor rules out the democratic argument.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

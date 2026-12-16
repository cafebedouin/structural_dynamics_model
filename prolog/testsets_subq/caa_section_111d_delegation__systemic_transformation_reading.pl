% ============================================================================
% CONSTRAINT STORY: caa_section_111d_delegation__systemic_transformation_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-05
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_caa_section_111d_delegation__systemic_transformation_reading, []).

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
 *   constraint_id: caa_section_111d_delegation__systemic_transformation_reading
 *   human_readable: Section 111(d) 'Best System' as Grid-Wide Generation Shifting
 *   domain: administrative_law/environmental_regulation/constitutional_interpretation
 *
 * SUMMARY:
 *   Section 111(d) requires states to submit plans setting standards of
 *   performance for existing sources, with the federal agency prescribing the
 *   'best system of emission reduction' that has been adequately demonstrated
 *   and that considers cost. This constraint is the
 *   systemic_transformation_reading of that delegation: the 'system' is the
 *   interconnected generation fleet, so the agency may set a target whose
 *   cheapest achievement runs through renewable substitution, redispatch
 *   across state lines, and early retirement of coal capacity, with states as
 *   plan authors and the agency as approver and backstop. The arrangement's
 *   agents are the agency that sets the rates, the coal owners and mining
 *   communities whose assets form the baseline, the fossil-locked states that
 *   must write plans against their own tax base, the ratepayers who carry
 *   compliance cost in their bills, the clean-grid states and renewable
 *   developers who sell the resulting credits, the regional operators who
 *   keep the lights on during the transition, the communities downwind who
 *   are not seated at the table, and the courts that decide how much of it
 *   may run. Metrics are authored for the arrangement as this reading would
 *   operate it and are not tuned to the claim.
 *
 * KEY AGENTS:
 *   - epa_office_of_air_and_radiation: agenda setter (institutional/constrained) â sets performance rates, approves or replaces state plans
 *   - coal_generation_owners: primary target (powerful/trapped) â sunk capital, retirement exposure
 *   - coal_mining_communities: primary target (powerless/trapped) â closures arriving from grid-level decisions
 *   - fossil_locked_state_governments: target and implementer (organized/constrained) â must plan against their own tax base
 *   - electricity_ratepayers: cost bearer (moderate/constrained) â compliance cost in bills, benefits diffuse
 *   - clean_grid_states: beneficiary (organized/arbitrage) â cheap compliance, credit sales
 *   - renewable_generation_developers: beneficiary (powerful/mobile) â procurement obligations and credit revenue
 *   - regional_grid_operators: agenda setter (institutional/constrained) â reliability translation of the target
 *   - downwind_air_quality_communities: excluded (powerless/trapped) â air-quality gains without a seat
 *   - federal_courts: analytical observer (institutional/analytical) â decides whether the machinery may run
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(caa_section_111d_delegation__systemic_transformation_reading, 0.62).
domain_priors:suppression_score(caa_section_111d_delegation__systemic_transformation_reading, 0.58).
domain_priors:theater_ratio(caa_section_111d_delegation__systemic_transformation_reading, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(caa_section_111d_delegation__systemic_transformation_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(caa_section_111d_delegation__systemic_transformation_reading, suppression_requirement, 0.58).
narrative_ontology:constraint_metric(caa_section_111d_delegation__systemic_transformation_reading, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(caa_section_111d_delegation__systemic_transformation_reading, accessibility_collapse, 0.48).
narrative_ontology:constraint_metric(caa_section_111d_delegation__systemic_transformation_reading, resistance, 0.7).

% --- Constraint claim ---
narrative_ontology:constraint_claim(caa_section_111d_delegation__systemic_transformation_reading, tangled_rope).
narrative_ontology:human_readable(caa_section_111d_delegation__systemic_transformation_reading, "Section 111(d) 'Best System' as Grid-Wide Generation Shifting").
narrative_ontology:topic_domain(caa_section_111d_delegation__systemic_transformation_reading, "administrative_law/environmental_regulation/constitutional_interpretation").

domain_priors:requires_active_enforcement(caa_section_111d_delegation__systemic_transformation_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(caa_section_111d_delegation__systemic_transformation_reading, '9ff46fc9-a7b6-4964-ad4d-80ac25708d72').
narrative_ontology:cs_kernel_codification('9ff46fc9-a7b6-4964-ad4d-80ac25708d72', fixed_text).
narrative_ontology:cs_authority_grounding('9ff46fc9-a7b6-4964-ad4d-80ac25708d72', expertise).
narrative_ontology:cs_interpretation_layer_present('9ff46fc9-a7b6-4964-ad4d-80ac25708d72').
narrative_ontology:cs_reading_relation('9ff46fc9-a7b6-4964-ad4d-80ac25708d72', caa_section_111d_delegation__facility_constraint_reading, influences).
narrative_ontology:cs_axiom('9ff46fc9-a7b6-4964-ad4d-80ac25708d72', foundational, best_system_denotes_the_most_effective_available_emission_reduction).
narrative_ontology:cs_axiom_status(best_system_denotes_the_most_effective_available_emission_reduction, holdable).
narrative_ontology:cs_axiom_grounding('9ff46fc9-a7b6-4964-ad4d-80ac25708d72', best_system_denotes_the_most_effective_available_emission_reduction, instrumental).
narrative_ontology:cs_axiom('9ff46fc9-a7b6-4964-ad4d-80ac25708d72', foundational, agency_interpretation_fixes_the_scope_of_the_best_system).
narrative_ontology:cs_axiom_status(agency_interpretation_fixes_the_scope_of_the_best_system, overridden).
narrative_ontology:cs_axiom_grounding('9ff46fc9-a7b6-4964-ad4d-80ac25708d72', agency_interpretation_fixes_the_scope_of_the_best_system, conventional).
narrative_ontology:cs_reference_frame('9ff46fc9-a7b6-4964-ad4d-80ac25708d72', capacious_public_welfare_delegation).
narrative_ontology:cs_drift_state('9ff46fc9-a7b6-4964-ad4d-80ac25708d72', contemporary_major_questions_canon, gap(repudiation_pressure, substantial, true)).
narrative_ontology:cs_created_at('9ff46fc9-a7b6-4964-ad4d-80ac25708d72', '').
narrative_ontology:cs_kernel_id(caa_section_111d_delegation__systemic_transformation_reading, caa_section_111d_delegation).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(caa_section_111d_delegation__systemic_transformation_reading, renewable_generation_developers).
narrative_ontology:constraint_beneficiary(caa_section_111d_delegation__systemic_transformation_reading, clean_grid_states).
narrative_ontology:constraint_victim(caa_section_111d_delegation__systemic_transformation_reading, coal_generation_owners).
narrative_ontology:constraint_victim(caa_section_111d_delegation__systemic_transformation_reading, coal_mining_communities).
narrative_ontology:constraint_victim(caa_section_111d_delegation__systemic_transformation_reading, fossil_locked_state_governments).
narrative_ontology:constraint_victim(caa_section_111d_delegation__systemic_transformation_reading, electricity_ratepayers).
narrative_ontology:constraint_vindicates(caa_section_111d_delegation__systemic_transformation_reading, cooperative_federalism_state_implementation).
narrative_ontology:constraint_vindicates(caa_section_111d_delegation__systemic_transformation_reading, expert_agency_authority_over_technical_standards).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Sets the emission performance rates for existing power plants, reviews state plans, and may replace a disapproved plan with a federal one. Reads 'best system of emission reduction' as a directive to find the most effective measures available across the generation system, which puts renewable substitution, redispatch, and early retirement on the same footing as heat-rate improvements. Its targets are litigated, its funding comes from appropriations it does not control, and its staff author the modeling that defines what compliance costs.
narrative_ontology:constraint_stakeholder(caa_section_111d_delegation__systemic_transformation_reading, epa_office_of_air_and_radiation, agenda_setter,
    institutional, generational, constrained, national).

% Operate coal units whose obligations under this reading can be met only by running less, co-firing, or retiring early. Their capital is sunk in units with decades of book life remaining, and their compliance position depends on a system-wide baseline they do not set. They litigate, lobby, and recover part of the cost through regulated rates, but they cannot move the plants.
narrative_ontology:constraint_stakeholder(caa_section_111d_delegation__systemic_transformation_reading, coal_generation_owners, payer,
    powerful, biographical, trapped, national).

% Depend on coal production for wages, tax base, and public services. Retirement schedules set at the grid level reach them as plant and mine closures, while the credit revenue and the new construction they hear about go to other regions. Their state governments negotiate the plan, but the negotiating position is shaped by the employment they stand to lose.
narrative_ontology:constraint_stakeholder(caa_section_111d_delegation__systemic_transformation_reading, coal_mining_communities, payer,
    powerless, generational, trapped, local).

% Must submit a plan meeting a federally set target while their generation mix, tax base, and utility regulation are built around coal. Compliance means importing credits or renewables, restructuring cost recovery, or accepting a federal plan. They can refuse and litigate, which leaves the federal plan running in their state, or comply and absorb the rate and closure politics.
narrative_ontology:constraint_stakeholder(caa_section_111d_delegation__systemic_transformation_reading, fossil_locked_state_governments, payer,
    organized, generational, constrained, regional).

% Pay for the compliance investments, credit purchases, and early retirements through their bills, across service territories whose residents cannot choose their grid. They receive the cleaner-air and reliability benefits, and the transition costs fall unequally: households in coal-dependent territories carry more of the stranded-asset share relative to income.
narrative_ontology:constraint_stakeholder(caa_section_111d_delegation__systemic_transformation_reading, electricity_ratepayers, payer,
    moderate, biographical, constrained, regional).

% Already hold large low-carbon generation, so the target is met with little new spending; they sell credits to lagging states and shape plan design in their favor. Their environmental agencies' modeling and legal staff set the template that other states copy.
narrative_ontology:constraint_stakeholder(caa_section_111d_delegation__systemic_transformation_reading, clean_grid_states, beneficiary,
    organized, generational, arbitrage, regional).

% Build and own wind, solar, and storage. Compliance pathways create demand for their output and for the credits it generates, and state plans create procurement obligations they bid into. They do not set the targets, but their trade associations are the loudest outside voice in plan design, and they can move capital to whichever jurisdiction offers the best terms.
narrative_ontology:constraint_stakeholder(caa_section_111d_delegation__systemic_transformation_reading, renewable_generation_developers, beneficiary,
    powerful, biographical, mobile, national).

% Run dispatch and reliability rules for the interconnection. A system-wide target changes the resource mix they plan for, and they must keep the lights on while coal retires; their planning models and capacity markets are where the target is translated into retirements and additions, and where reliability objections become procedural leverage.
narrative_ontology:constraint_stakeholder(caa_section_111d_delegation__systemic_transformation_reading, regional_grid_operators, agenda_setter,
    institutional, biographical, constrained, regional).

% Live with the particulate and ozone burden of the coal fleet. Retirement improves their air, but they are not parties to plan negotiations and the compliance instruments are priced in markets they do not sit in; when early retirement is delayed for reliability, they keep waiting.
narrative_ontology:constraint_stakeholder(caa_section_111d_delegation__systemic_transformation_reading, downwind_air_quality_communities, excluded,
    powerless, generational, trapped, local).

% Review whether the agency's construction fits the statute and whether the delegation is clear enough to support a reading of this breadth. They issue stays, remands, and vacatur that decide whether the machinery runs while the question is litigated, and their canons become the operating rules the agency plans around.
narrative_ontology:constraint_stakeholder(caa_section_111d_delegation__systemic_transformation_reading, federal_courts, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(caa_section_111d_delegation__systemic_transformation_reading, renewable_generation_developers).
narrative_ontology:fixing_cost_class(caa_section_111d_delegation__systemic_transformation_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Sets one emissions-accounting frame for an interconnected grid: reductions achieved by dispatching cleaner generation are counted once rather than per stack, states cannot free-ride on neighbors' reductions, holdout states get a federal plan instead of stalling the whole program, and utilities get a multi-year signal for capital planning.
% TRANSFER_FUNCTION: Moves compliance cost from coal generators and the ratepayers who serve their debt toward clean generation (through emission-rate credits and procurement obligations), toward states whose grids are already clean (through credit sales), and toward the non-excludable benefit of lower regional emissions; it also moves regulatory authority from states to the federal agency.
% ABSENT_VOICES: Coal-mining communities, represented only indirectly through companies and state governments; households in coal-dependent service territories, whose utility commissions negotiate rates they do not set; Congress, which has declined to specify the breadth of the delegation it wrote; and environmental-justice communities who bear residual local pollution but are not seated at plan negotiations.
% DISAPPEARANCE_RATIONALE: Without the reading the performance rates, the credit markets, the state plan submissions, and the federal backstop lose their legal basis and the agency's authority over the generation mix contracts sharply. Utilities would re-plan retirements, states that spent years on plans would re-file or abandon them, and the developers and clean-grid states that built procurement and trading around the grid-wide frame would relocate capital.
% FOUNDING_PROBLEM: How to regulate emissions from an existing, long-lived capital stock that the new-source and ambient-air programs do not reach, through state implementation with a federal backstop. Section 111(d) was written in 1970 and amended in 1990, when the regulated systems in view were stacks and incinerators, and the phrase 'best system of emission reduction' was left open-ended.
% FOUNDING_PROBLEM_CORROBORATION: The agency and environmental organizations attest the problem is live, pointing to the 1990 air toxics provisions that left 111(d) as the residual vehicle for uncapped pollutants. Coal owners and several states attest that Congress never contemplated power-sector greenhouse gases under this provision and that its problem was incineration and acid-rain precursors. Legal historians corroborate the open-ended drafting from outside both camps, and no court has settled whether the original problem extends to carbon from existing plants.
narrative_ontology:disappearance_verdict(caa_section_111d_delegation__systemic_transformation_reading, world_rearranges).
narrative_ontology:founding_problem_status(caa_section_111d_delegation__systemic_transformation_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(caa_section_111d_delegation__systemic_transformation_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(caa_section_111d_delegation__systemic_transformation_reading, 'none', 1).
narrative_ontology:epsilon_provenance(caa_section_111d_delegation__systemic_transformation_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(caa_section_111d_delegation__systemic_transformation_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(caa_section_111d_delegation__systemic_transformation_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(caa_section_111d_delegation__systemic_transformation_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.62: obligations fall on a capital stock that cannot relocate and the credit revenue is real, so the transfer is not negligible; but the public good produced (lower regional emissions) is non-excludable and large, which keeps it below the pure-transfer range. Suppression is 0.58 because the federal backstop, plan disapproval, and the absence of any meaningful exit for coal units make compliance involuntary, while states retain refusal and litigation as alternatives. Theater is 0.30: the technical analysis is real, but a growing share of agency activity is procedural (plan templates, hearings, trading infrastructure) whose function is to legitimize targets already chosen. Accessibility collapse is 0.48: for coal units alternatives are nearly closed, while for states and developers several compliance designs remain open. Resistance is 0.70: coal owners, coal states, congressional coalitions, and courts have actively contested the reading, which is why active enforcement is declared. The measurement series share a single time grid (0,2,4,6,8,10) and describe the program's machinery hardening over the interval rather than any abrupt step.
 *
 * PERSPECTIVAL GAP:
 *   From the agency seat this is ordinary delegated technical judgment: a target set on a system basis, states given maximum flexibility, cost considered. From the coal-owner seat the same target arrives as a retirement schedule with no technology option. From the mining community it arrives as a closure notice. From the clean-grid state it is an opportunity to sell credits. From the ratepayer it is a line item that funds someone else's procurement. The engine computes each seat's directionality from power, exit, and the beneficiary/victim declarations; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Declared beneficiaries: renewable_generation_developers (compliance demand and credit revenue, mobile exit) and clean_grid_states (cheap compliance, credit sales, arbitrage exit). Declared victims: coal_generation_owners (sunk capital, trapped), coal_mining_communities (trapped, powerless, generational exposure), fossil_locked_state_governments (constrained by the federal backstop), electricity_ratepayers (constrained, carrying compliance cost in bills). The agency is agenda setter rather than declared beneficiary: it gains authority, not rents, and its directionality falls to the institutional default. Grid operators and courts are institutional seats with analytical or procedural rather than collecting positions, and the excluded communities are not in the beneficiaries array because they negotiate nothing.
 *
 * MANDATROPHY ANALYSIS:
 *   The question is whether this is coordination with asymmetric costs or a coordination story wrapped around authority expansion. Structural evidence for coordination: emissions are a genuine public good with a real cross-state collective-action problem, and states do write plans with real design freedom. Structural evidence for asymmetry: compliance costs concentrate on a small set of coal owners, mining communities, and regional ratepayers, while credit revenue and health benefits disperse and the agency gains discretion. Tangled rope is declared because both are present and enforcement is active. If the coordination function proved purely rhetorical the same structural data would read as snare; the omegas record what would settle it. The provision's original mandate (residual pollutants from existing sources) is repurposed here for greenhouse gases, which is a genealogy question rather than a resolution: the R5 fields record its status as contested. Fixing cost is authored as prohibitive because durable removal requires displacing both the agency's reading and the statutory delegation, a burden no single payer has borne durably despite repeated litigation.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Is ''best system of emission reduction'' properly read at the level of the generation system or of the individual facility?',
    'Authoritative statutory construction on the merits, or congressional amendment specifying the reach of Section 111(d).',
    'If the sibling facility_constraint_reading prevails, the grid-shifting machinery loses its statutory basis and the compliance credits, state decarbonization pathways, and federal backstop targets modeled here are void; if this reading prevails, the authored beneficiary/victim structure stands.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'The kernel question: one reading of caa_section_111d_delegation among siblings, answered here at the system level.').

omega_variable(
    cost_incidence_between_ratepayers_and_shareholders,
    'Do compliance costs fall on coal-plant shareholders or are they recovered from ratepayers through regulated rates?',
    'State public utility commission rate-case records, cost-recovery rulings, and securitization filings for retired units.',
    'If costs are largely recovered in rates, the ratepayer victim set is larger and the coal-owner set smaller than declared, shifting directionality; if stranded costs sit with shareholders, loss concentration on coal owners rises.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(cost_incidence_between_ratepayers_and_shareholders, empirical, 'Incidence of compliance cost between the declared victim groups.').

omega_variable(
    emissions_leakage_across_interconnections,
    'Does generation shifting reduce net emissions or relocate generation to unregulated jurisdictions?',
    'Plant-level dispatch and emissions data compared across neighboring balancing authorities before and after a plan takes effect.',
    'If leakage is large, the coordination function is partly illusory and the extractiveness overstates the public benefit, weakening the tangled-rope claim toward snare; if leakage is small, the coordination function is corroborated.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(emissions_leakage_across_interconnections, empirical, 'Whether the grid-wide frame moves emissions down rather than around.').

omega_variable(
    authority_grounding_ambiguity,
    'Is the reading''s authority grounded in the agency''s technical expertise over emission-reduction methods, or in the institutional benefit the agency and its allies draw from a broad construction?',
    'Comparison of the agency''s technical record (cost curves, demonstration of measures) against the distribution of benefits across the agency, clean states, and developers.',
    'Under the expertise framing the reading is a normal delegation; under the extraction framing the same structure reads as authority seeking breadth for its own sake. The cs_structure values are authored from the expertise framing and would change under the alternative.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(authority_grounding_ambiguity, conceptual, 'Framing under-determination for cs_structure.authority_grounding.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(caa_section_111d_delegation__systemic_transformation_reading, 0, 10).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(caa__tr_t0, caa_section_111d_delegation__systemic_transformation_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(caa__tr_t2, caa_section_111d_delegation__systemic_transformation_reading, theater_ratio, 2, 0.2).
narrative_ontology:measurement(caa__tr_t4, caa_section_111d_delegation__systemic_transformation_reading, theater_ratio, 4, 0.23).
narrative_ontology:measurement(caa__tr_t6, caa_section_111d_delegation__systemic_transformation_reading, theater_ratio, 6, 0.25).
narrative_ontology:measurement(caa__tr_t8, caa_section_111d_delegation__systemic_transformation_reading, theater_ratio, 8, 0.28).
narrative_ontology:measurement(caa__tr_t10, caa_section_111d_delegation__systemic_transformation_reading, theater_ratio, 10, 0.3).

% Extraction over time
narrative_ontology:measurement(caa__be_t0, caa_section_111d_delegation__systemic_transformation_reading, base_extractiveness, 0, 0.5).
narrative_ontology:measurement(caa__be_t2, caa_section_111d_delegation__systemic_transformation_reading, base_extractiveness, 2, 0.53).
narrative_ontology:measurement(caa__be_t4, caa_section_111d_delegation__systemic_transformation_reading, base_extractiveness, 4, 0.56).
narrative_ontology:measurement(caa__be_t6, caa_section_111d_delegation__systemic_transformation_reading, base_extractiveness, 6, 0.58).
narrative_ontology:measurement(caa__be_t8, caa_section_111d_delegation__systemic_transformation_reading, base_extractiveness, 8, 0.6).
narrative_ontology:measurement(caa__be_t10, caa_section_111d_delegation__systemic_transformation_reading, base_extractiveness, 10, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(caa__su_t0, caa_section_111d_delegation__systemic_transformation_reading, suppression_requirement, 0, 0.4).
narrative_ontology:measurement(caa__su_t2, caa_section_111d_delegation__systemic_transformation_reading, suppression_requirement, 2, 0.45).
narrative_ontology:measurement(caa__su_t4, caa_section_111d_delegation__systemic_transformation_reading, suppression_requirement, 4, 0.49).
narrative_ontology:measurement(caa__su_t6, caa_section_111d_delegation__systemic_transformation_reading, suppression_requirement, 6, 0.52).
narrative_ontology:measurement(caa__su_t8, caa_section_111d_delegation__systemic_transformation_reading, suppression_requirement, 8, 0.55).
narrative_ontology:measurement(caa__su_t10, caa_section_111d_delegation__systemic_transformation_reading, suppression_requirement, 10, 0.58).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(caa_section_111d_delegation__systemic_transformation_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(caa_section_111d_delegation__systemic_transformation_reading, caa_section_111d_delegation__facility_constraint_reading).

% DUAL FORMULATION NOTE:
% Constraint family for the Section 111(d) delegation kernel. This story is the systemic_transformation_reading (best system denotes generation-system measures); its sibling is the facility_constraint_reading (measures implementable at individual facilities). They share the kernel text and the state-plan structure but differ in extractiveness because cost incidence, the victim set, and exit costs differ: under this reading coal owners face retirement schedules and fossil-locked states face import obligations, while under the sibling the compliance surface is per-unit technology. Neither is fixed as upstream: each is cited as authority by the other's opponents.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

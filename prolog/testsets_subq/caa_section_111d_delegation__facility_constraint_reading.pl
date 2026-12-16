% ============================================================================
% CONSTRAINT STORY: caa_section_111d_delegation__facility_constraint_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_caa_section_111d_delegation__facility_constraint_reading, []).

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
 *   constraint_id: caa_section_111d_delegation__facility_constraint_reading
 *   human_readable: Section 111(d) Best System Limited to Facility-Level Measures
 *   domain: legal/administrative/environmental
 *
 * SUMMARY:
 *   Section 111(d) of the Clean Air Act requires EPA to set standards for
 *   existing sources of pollutants the new-source program does not reach,
 *   with states submitting implementing plans. The contested question is what
 *   counts as the 'best system of emission reduction' EPA may require:
 *   measures a plant owner can install at the unit, or grid-wide measures
 *   such as renewable substitution and early coal retirement. This story is
 *   the facility_constraint_reading of that kernel. On this reading the
 *   system is the source, EPA cannot mandate generation shifting, coal units
 *   are protected from forced retirement, and state commissions keep
 *   authority over the mix. Climate advocacy organizations become victims of
 *   a regulatory ceiling rather than beneficiaries of reduction, and
 *   ratepayers carry the compliance cost. Interval units are years, roughly
 *   1995 to 2025.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(caa_section_111d_delegation__facility_constraint_reading, 0.6).
domain_priors:suppression_score(caa_section_111d_delegation__facility_constraint_reading, 0.66).
domain_priors:theater_ratio(caa_section_111d_delegation__facility_constraint_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(caa_section_111d_delegation__facility_constraint_reading, extractiveness, 0.6).
narrative_ontology:constraint_metric(caa_section_111d_delegation__facility_constraint_reading, suppression_requirement, 0.66).
narrative_ontology:constraint_metric(caa_section_111d_delegation__facility_constraint_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(caa_section_111d_delegation__facility_constraint_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(caa_section_111d_delegation__facility_constraint_reading, resistance, 0.58).

% --- Constraint claim ---
narrative_ontology:constraint_claim(caa_section_111d_delegation__facility_constraint_reading, tangled_rope).
narrative_ontology:human_readable(caa_section_111d_delegation__facility_constraint_reading, "Section 111(d) Best System Limited to Facility-Level Measures").
narrative_ontology:topic_domain(caa_section_111d_delegation__facility_constraint_reading, "legal/administrative/environmental").

domain_priors:requires_active_enforcement(caa_section_111d_delegation__facility_constraint_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(caa_section_111d_delegation__facility_constraint_reading, 'a8426320-aed0-497a-9f29-ee62028e63c5').
narrative_ontology:cs_kernel_codification('a8426320-aed0-497a-9f29-ee62028e63c5', fixed_text).
narrative_ontology:cs_authority_grounding('a8426320-aed0-497a-9f29-ee62028e63c5', lineage).
narrative_ontology:cs_interpretation_layer_present('a8426320-aed0-497a-9f29-ee62028e63c5').
narrative_ontology:cs_reading_relation('a8426320-aed0-497a-9f29-ee62028e63c5', caa_section_111d_delegation__systemic_transformation_reading, forecloses).
narrative_ontology:cs_axiom('a8426320-aed0-497a-9f29-ee62028e63c5', foundational, generation_shifting_requires_clear_congressional_authorization).
narrative_ontology:cs_axiom_status(generation_shifting_requires_clear_congressional_authorization, holdable).
narrative_ontology:cs_axiom_grounding('a8426320-aed0-497a-9f29-ee62028e63c5', generation_shifting_requires_clear_congressional_authorization, deontological).
narrative_ontology:cs_axiom('a8426320-aed0-497a-9f29-ee62028e63c5', secondary, bser_feasibility_is_assessed_at_the_source).
narrative_ontology:cs_axiom_status(bser_feasibility_is_assessed_at_the_source, holdable).
narrative_ontology:cs_axiom_grounding('a8426320-aed0-497a-9f29-ee62028e63c5', bser_feasibility_is_assessed_at_the_source, empirically_contingent).
narrative_ontology:cs_reference_frame('a8426320-aed0-497a-9f29-ee62028e63c5', source_level_technology_standard).
narrative_ontology:cs_drift_state('a8426320-aed0-497a-9f29-ee62028e63c5', contemporary_market_driven_decarbonization, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('a8426320-aed0-497a-9f29-ee62028e63c5', '').
narrative_ontology:cs_kernel_id(caa_section_111d_delegation__facility_constraint_reading, caa_section_111d_delegation).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(caa_section_111d_delegation__facility_constraint_reading, coal_fired_generators).
narrative_ontology:constraint_beneficiary(caa_section_111d_delegation__facility_constraint_reading, coal_workers_and_host_communities).
narrative_ontology:constraint_beneficiary(caa_section_111d_delegation__facility_constraint_reading, state_regulatory_commissions).
narrative_ontology:constraint_victim(caa_section_111d_delegation__facility_constraint_reading, climate_advocacy_organizations).
narrative_ontology:constraint_victim(caa_section_111d_delegation__facility_constraint_reading, ratepayers_electricity_consumers).
narrative_ontology:constraint_vindicates(caa_section_111d_delegation__facility_constraint_reading, major_questions_doctrine).
narrative_ontology:constraint_vindicates(caa_section_111d_delegation__facility_constraint_reading, state_primacy_over_resource_mix).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Proposes and defends the federal floor for existing power plants and reviews state plans. Under this reading the measures it may require are confined to what a plant owner can install at the unit: combustion efficiency, heat-rate work, carbon capture. Its legal exposure runs the other way as well: a broader reading invites challenge under the major-questions doctrine, so the narrow reading is also the durable one for the agency itself.
narrative_ontology:constraint_stakeholder(caa_section_111d_delegation__facility_constraint_reading, epa_air_office, agenda_setter,
    institutional, generational, constrained, national).

% Own and operate the units the standard reaches. They are shielded from the two measures that would end their business model, mandatory generation shifting and forced early retirement. They still pay for heat-rate work and, in the later period, capture retrofits, and those costs are recovered through rates. Their departure from the fleet is set by market economics and other programs, not by this standard.
narrative_ontology:constraint_stakeholder(caa_section_111d_delegation__facility_constraint_reading, coal_fired_generators, beneficiary,
    powerful, generational, constrained, national).

% Their jobs, tax base, and schools ride on the units continuing to run. A slower retirement schedule reads to them as protection, and it also postpones the transition planning they would need if retirement came sooner. They have no decisive seat in the rulemaking; they appear through unions and local officials.
narrative_ontology:constraint_stakeholder(caa_section_111d_delegation__facility_constraint_reading, coal_workers_and_host_communities, beneficiary,
    powerless, biographical, constrained, local).

% Keep authority over the resource mix, the plan they submit, and the rate treatment of compliance costs. They choose which units run and what gets built, subject to a federal floor they did not set. Their authority is real but bounded: they administer a standard whose stringency is decided elsewhere.
narrative_ontology:constraint_stakeholder(caa_section_111d_delegation__facility_constraint_reading, state_regulatory_commissions, beneficiary,
    organized, generational, constrained, regional).
narrative_ontology:stakeholder_secondary_role(caa_section_111d_delegation__facility_constraint_reading, state_regulatory_commissions, agenda_setter).

% Petition, comment, and litigate to have the system boundary drawn at the grid so that renewable substitution and coal retirement count. Under this reading the mechanism they are trying to use is capped: they can push for stricter facility standards but cannot reach the reductions they seek. They bear the cost of the ceiling rather than the cost of compliance.
narrative_ontology:constraint_stakeholder(caa_section_111d_delegation__facility_constraint_reading, climate_advocacy_organizations, payer,
    organized, generational, constrained, national).

% Pay through rates for heat-rate capital, capture equipment, and the operating costs of the units that keep running. They get reliable service and cleaner local air from the retrofits. They do not choose the standard, and the bill is the channel through which the compliance cost reaches them.
narrative_ontology:constraint_stakeholder(caa_section_111d_delegation__facility_constraint_reading, ratepayers_electricity_consumers, payer,
    moderate, biographical, constrained, regional).

% Would be a compliance pathway under the sibling reading, since their output substitutes for fossil generation and counts toward the standard. Under this reading they have no role in the mechanism at all and compete with fossil generation in the wholesale market instead. Their view of the system boundary does not bind the outcome.
narrative_ontology:constraint_stakeholder(caa_section_111d_delegation__facility_constraint_reading, renewable_energy_developers, excluded,
    powerful, biographical, mobile, national).

% Review the guidelines and decide what 'best system' means as a matter of law. Their major-questions jurisprudence is what makes the facility reading the safe one and the grid reading the risky one. They neither pay compliance costs nor collect them; their product is the interpretive boundary itself.
narrative_ontology:constraint_stakeholder(caa_section_111d_delegation__facility_constraint_reading, federal_reviewing_courts, agenda_setter,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(caa_section_111d_delegation__facility_constraint_reading, coal_fired_generators).
narrative_ontology:fixing_cost_class(caa_section_111d_delegation__facility_constraint_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a uniform, source-specific framework for measuring and limiting greenhouse-gas emissions from existing power plants: it settles the unit of regulation (the facility), the metric (emissions per unit of output), the feasibility test ('adequately demonstrated'), and the division of labor between a federal floor and state implementation. Without a common unit-level metric and a federalism-respecting allocation of authority, neither owners nor states could plan compliance.
% TRANSFER_FUNCTION: Moves compliance cost from plant owners to electricity ratepayers as heat-rate capital and capture costs recovered in rates; moves avoided abatement and continued asset life to fossil generators; moves final authority over the generation mix to state commissions. What does not move is the emission reduction a grid-level standard would have produced.
% ABSENT_VOICES: Renewable generators, transmission developers, and efficiency providers are kept off the compliance menu by the facility boundary and would argue for a wider system. Frontline communities near the plants and future climate-affected populations have no direct seat, appearing only through environmental-justice comment and through advocacy organizations that do not carry their exposure. Coal workers appear as beneficiaries of continued operation, never as parties choosing a transition.
% DISAPPEARANCE_RATIONALE: If the facility constraint vanished, EPA could set a grid-wide standard: coal units would face retirement pressure, state commissions would lose authority over the mix, and transmission build-out would accelerate. Compliance obligations would shift from plant owners to load-serving entities, and rate design, capacity markets, and retirement schedules would reorganize within a few planning cycles.
% FOUNDING_PROBLEM: Congress wanted existing sources regulated for pollutants the new-source program could not reach, while leaving states to run their own air programs and without asking EPA to commandeer the electric grid. The facility-level reading is the answer to that problem: a federal floor measured at the unit, with the mix left to the states.
% FOUNDING_PROBLEM_CORROBORATION: EPA and state air directors attest that the facility frame is administrable and preserves state primacy. Climate advocacy organizations and a number of energy economists attest that the founding problem, reducing existing-source emissions, is not solved by facility measures and that the arrangement now functions as a ceiling. Judicial opinions from the D.C. Circuit and the Supreme Court corroborate that the boundary is a legal construction rather than a physical necessity. No party outside the benefiting set attests that the facility frame is sufficient for the problem it was built for.
narrative_ontology:disappearance_verdict(caa_section_111d_delegation__facility_constraint_reading, world_rearranges).
narrative_ontology:founding_problem_status(caa_section_111d_delegation__facility_constraint_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(caa_section_111d_delegation__facility_constraint_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(caa_section_111d_delegation__facility_constraint_reading, 'none', 1).
narrative_ontology:epsilon_provenance(caa_section_111d_delegation__facility_constraint_reading, 0.6, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(caa_section_111d_delegation__facility_constraint_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(caa_section_111d_delegation__facility_constraint_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(caa_section_111d_delegation__facility_constraint_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is high (0.60 at interval end) because the reading converts a reduction mechanism into a ceiling: the authorized measures are real but bounded well below the reductions the statute could otherwise deliver, while the protected asset value is concentrated. Suppression is higher still (0.66) because the mechanism's persistence rests on the legal foreclosure of the wider reading, not on participants preferring the narrow one. Theater is moderate and rising (0.42): the standards do abate, but a growing share of the rulemaking record is devoted to demonstrating source-level feasibility in order to defend the boundary rather than to finding reductions. Accessibility collapse is middling (0.50) because state and other federal instruments remain available, and resistance (0.58) is real from advocacy organizations and several states. All three tracked metrics share a single time grid so no series is sampled at points where another is absent.
 *
 * PERSPECTIVAL GAP:
 *   From the coal generator's seat this is a reasonable technology standard that permits planning and cost recovery. From the advocacy organization's seat the same structure is an enforced cap maintained by interpretive authority. From the state commission's seat it is autonomy with a bill attached. From the ratepayer's seat it is simply a line item. The engine computes these per-seat divergences from the declared power, exit, and role data; the authored claim does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   Coal fired generators sit near the beneficiary end: the constraint's main product is their continued operation, and their constrained exit means they cannot easily decline the protection. Coal workers and host communities collect the same protection with even less mobility, though what they collect is deferred transition rather than rent. State commissions collect authority over the mix. Ratepayers and climate advocacy organizations are the targets: the first pays the compliance cost through rates with no exit from the tariff, the second is foreclosed from the mechanism and carries the cost of the ceiling. Renewable developers are excluded rather than coordinated; their exclusion is what the boundary enforces.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate to regulate existing sources is live, but its reduction function is attenuated: the mechanism now chiefly maintains a legal form and an asset base while the sector's actual trajectory is set by markets and other programs. The tangled-rope claim is exactly what keeps this from being mislabeled in either direction. It is not pure coordination, because the boundary protects a concentrated beneficiary and forecloses the outcome the mechanism was built to produce. It is not pure extraction either, because the unit-level metric, the feasibility test, and the federal-state division do real administrative work that no party could get without a common framework. Declaring the drift as practice displacement, rather than as authority erosion, records that the reading's legal standing is intact while its practical function has shifted.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_scope_of_best_system,
    'This constraint is one reading of the caa_section_111d_delegation kernel: where exactly do the readings disagree, and what would the sibling reading change structurally?',
    'Compare the two readings'' structural declarations. The facility reading locates the regulated system at the source, with coal generators, coal communities, and states as beneficiaries and advocacy organizations plus ratepayers as victims. The systemic reading locates it at the grid, which converts coal generators into payers, adds renewable developers as beneficiaries, and imposes early-retirement obligations.',
    'If the disagreement were only about the stringency of facility standards, the two would be one constraint with a parameter. If it is about the boundary of the regulated system, they are two constraints with different extractiveness and different victim sets, as authored here.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_scope_of_best_system, conceptual, 'Location of the kernel disagreement: the scope of ''best system''.').

omega_variable(
    ccs_adequately_demonstrated,
    'Is carbon capture at high rates adequately demonstrated at the scale of a single existing coal unit, so that the facility reading is a functioning standard rather than a paper one?',
    'Operating data from commercial-scale capture retrofits on power plants, with cost and capacity-factor records, assessed against the statutory ''adequately demonstrated'' test.',
    'If capture is not adequately demonstrated, the facility reading reduces in practice to heat-rate work and the ceiling on climate advocates is tighter than the rule''s text suggests. If it is, the reading is a genuinely stringent source-level standard and the victim claim weakens.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(ccs_adequately_demonstrated, empirical, 'Whether facility-level capture is real or nominal.').

omega_variable(
    coal_reliability_versus_asset_protection,
    'Does preserving coal units from forced retirement serve reliability and resource adequacy, or does it protect incumbent asset value?',
    'Capacity-adequacy modeling and outage data for the periods in which retirements were deferred, compared with the reserve margins actually required, alongside the market value of the units kept open.',
    'If reliability is binding, coal generators'' beneficiary seat is closer to genuine coordination and their directionality moves toward symmetric. If asset protection dominates, their position stays near the beneficiary end and the tangled-rope reading tilts toward snare.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(coal_reliability_versus_asset_protection, empirical, 'Reliability coordination versus rent protection in coal preservation.').

omega_variable(
    state_autonomy_substance,
    'Does the facility frame actually preserve state authority over the energy mix, or do the federal floor and rate recovery leave states administering a decision made elsewhere?',
    'Compare state plan contents and resource decisions across states facing the same federal floor, and trace which mix decisions were constrained by the floor rather than chosen.',
    'If the autonomy is substantive, state commissions are properly beneficiaries. If it is formal only, their seat moves toward payer and the federalism coordination story weakens.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(state_autonomy_substance, empirical, 'Whether preserved state authority is substantive or formal.').

omega_variable(
    regulatory_ceiling_as_extraction,
    'Does foreclosure from a regulatory mechanism constitute extraction from the parties who wanted it used, or is it simply a lawful allocation of authority they never held?',
    'Estimate the reductions forgone under the facility reading relative to the systemic reading, holding state-level and other federal instruments constant.',
    'If the forgone reductions are large, climate advocacy organizations are properly victims and extractiveness is as authored. If other instruments deliver the same reductions, their victim status is nominal and extractiveness is lower.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(regulatory_ceiling_as_extraction, conceptual, 'Whether a capped mechanism extracts or merely allocates.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(caa_section_111d_delegation__facility_constraint_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(caa__tr_t0, caa_section_111d_delegation__facility_constraint_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(caa__tr_t6, caa_section_111d_delegation__facility_constraint_reading, theater_ratio, 6, 0.22).
narrative_ontology:measurement(caa__tr_t12, caa_section_111d_delegation__facility_constraint_reading, theater_ratio, 12, 0.28).
narrative_ontology:measurement(caa__tr_t18, caa_section_111d_delegation__facility_constraint_reading, theater_ratio, 18, 0.33).
narrative_ontology:measurement(caa__tr_t24, caa_section_111d_delegation__facility_constraint_reading, theater_ratio, 24, 0.38).
narrative_ontology:measurement(caa__tr_t30, caa_section_111d_delegation__facility_constraint_reading, theater_ratio, 30, 0.42).

% Extraction over time
narrative_ontology:measurement(caa__be_t0, caa_section_111d_delegation__facility_constraint_reading, base_extractiveness, 0, 0.38).
narrative_ontology:measurement(caa__be_t6, caa_section_111d_delegation__facility_constraint_reading, base_extractiveness, 6, 0.44).
narrative_ontology:measurement(caa__be_t12, caa_section_111d_delegation__facility_constraint_reading, base_extractiveness, 12, 0.5).
narrative_ontology:measurement(caa__be_t18, caa_section_111d_delegation__facility_constraint_reading, base_extractiveness, 18, 0.54).
narrative_ontology:measurement(caa__be_t24, caa_section_111d_delegation__facility_constraint_reading, base_extractiveness, 24, 0.57).
narrative_ontology:measurement(caa__be_t30, caa_section_111d_delegation__facility_constraint_reading, base_extractiveness, 30, 0.6).

% Suppression requirement over time
narrative_ontology:measurement(caa__su_t0, caa_section_111d_delegation__facility_constraint_reading, suppression_requirement, 0, 0.32).
narrative_ontology:measurement(caa__su_t6, caa_section_111d_delegation__facility_constraint_reading, suppression_requirement, 6, 0.4).
narrative_ontology:measurement(caa__su_t12, caa_section_111d_delegation__facility_constraint_reading, suppression_requirement, 12, 0.5).
narrative_ontology:measurement(caa__su_t18, caa_section_111d_delegation__facility_constraint_reading, suppression_requirement, 18, 0.57).
narrative_ontology:measurement(caa__su_t24, caa_section_111d_delegation__facility_constraint_reading, suppression_requirement, 24, 0.62).
narrative_ontology:measurement(caa__su_t30, caa_section_111d_delegation__facility_constraint_reading, suppression_requirement, 30, 0.66).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(caa_section_111d_delegation__facility_constraint_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(caa_section_111d_delegation__facility_constraint_reading, caa_section_111d_delegation__systemic_transformation_reading).

% DUAL FORMULATION NOTE:
% The Section 111(d) delegation kernel is decomposed into two readings sharing one statutory text but differing in the scope of the regulated system. This story locates the system at the individual source; the sibling locates it at the interconnected grid. They are not two perspectives on one constraint: their extractiveness, victim sets, and enforcement requirements differ, so each is authored separately and linked here.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

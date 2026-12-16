% ============================================================================
% CONSTRAINT STORY: stone_land_use_rule__behavioral_competence
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-25
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_stone_land_use_rule__behavioral_competence, []).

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
 *   constraint_id: stone_land_use_rule__behavioral_competence
 *   human_readable: Upper-Slope Prohibition Stone
 *   domain: land-use governance / disaster anthropology / institutional memory
 *
 * SUMMARY:
 *   A standing stone at the top of a steep path marks the upper limit of
 *   permitted land use for a hill settlement. For seventy-eight years no
 *   house, terrace, or grazing has crossed it: the path above is overgrown
 *   and the boundary is legible in vegetation. The rule is not carried by a
 *   text or a police force but by daily route-making - people walk to the
 *   stone and turn - and by a council that adjudicates edge cases. The upper
 *   slope is steep, marginal land; the costs of forgoing it are real and
 *   accepted because the slope's instability is also real, and because the
 *   boundary settles inheritance and use disputes without courts.
 *
 * KEY AGENTS:
 *   - terrace_households: daily compliers (moderate/constrained) - carry the small cost of the rule and receive hazard protection and tenure clarity
 *   - stone_council_elders: rule administrators (organized/constrained) - interpret the boundary and preside at the rite
 *   - upper_slope_grazers: cost-bearers (moderate/constrained) - forgo pasture and fuelwood above the stone and negotiate compensation below
 *   - migrant_descendant_households: preservation beneficiaries (moderate/mobile) - hold inheritance in the standing timber and ritual office without bearing daily cost
 *   - district_heritage_office: external administrator (institutional/mobile) - registers and funds the stone but does not govern land use
 *   - young_households: excluded petitioners (powerless/constrained) - want building land and are not seated on the council
 *   - slope_stability_assessor: analytical observer (analytical/analytical) - maps the hazard independently of the rule
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(stone_land_use_rule__behavioral_competence, 0.14).
domain_priors:suppression_score(stone_land_use_rule__behavioral_competence, 0.18).
domain_priors:theater_ratio(stone_land_use_rule__behavioral_competence, 0.12).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(stone_land_use_rule__behavioral_competence, extractiveness, 0.14).
narrative_ontology:constraint_metric(stone_land_use_rule__behavioral_competence, suppression_requirement, 0.18).
narrative_ontology:constraint_metric(stone_land_use_rule__behavioral_competence, theater_ratio, 0.12).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(stone_land_use_rule__behavioral_competence, accessibility_collapse, 0.28).
narrative_ontology:constraint_metric(stone_land_use_rule__behavioral_competence, resistance, 0.2).

% --- Constraint claim ---
narrative_ontology:constraint_claim(stone_land_use_rule__behavioral_competence, rope).
narrative_ontology:human_readable(stone_land_use_rule__behavioral_competence, "Upper-Slope Prohibition Stone").
narrative_ontology:topic_domain(stone_land_use_rule__behavioral_competence, "land-use governance / disaster anthropology / institutional memory").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(stone_land_use_rule__behavioral_competence, 'd2eb03d2-059d-4fcd-ae25-1924d03a3f18').
narrative_ontology:cs_kernel_codification('d2eb03d2-059d-4fcd-ae25-1924d03a3f18', implicit).
narrative_ontology:cs_authority_grounding('d2eb03d2-059d-4fcd-ae25-1924d03a3f18', practice).
narrative_ontology:cs_interpretation_layer_present('d2eb03d2-059d-4fcd-ae25-1924d03a3f18').
narrative_ontology:cs_reading_relation('d2eb03d2-059d-4fcd-ae25-1924d03a3f18', stone_land_use_rule__commemorative_husk, coexists_with).
narrative_ontology:cs_axiom('d2eb03d2-059d-4fcd-ae25-1924d03a3f18', foundational, prohibition_is_constituted_by_daily_spatial_practice).
narrative_ontology:cs_axiom_status(prohibition_is_constituted_by_daily_spatial_practice, holdable).
narrative_ontology:cs_axiom_grounding('d2eb03d2-059d-4fcd-ae25-1924d03a3f18', prohibition_is_constituted_by_daily_spatial_practice, empirically_contingent).
narrative_ontology:cs_axiom('d2eb03d2-059d-4fcd-ae25-1924d03a3f18', secondary, boundary_authority_resides_with_practitioners).
narrative_ontology:cs_axiom_status(boundary_authority_resides_with_practitioners, holdable).
narrative_ontology:cs_axiom_grounding('d2eb03d2-059d-4fcd-ae25-1924d03a3f18', boundary_authority_resides_with_practitioners, conventional).
narrative_ontology:cs_reference_frame('d2eb03d2-059d-4fcd-ae25-1924d03a3f18', practice_constituted_prohibition).
narrative_ontology:cs_drift_state('d2eb03d2-059d-4fcd-ae25-1924d03a3f18', seventy_eight_years_on, gap(practice_drift, minor, false)).
narrative_ontology:cs_created_at('d2eb03d2-059d-4fcd-ae25-1924d03a3f18', '').
narrative_ontology:cs_kernel_id(stone_land_use_rule__behavioral_competence, stone_land_use_rule).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(stone_land_use_rule__behavioral_competence, terrace_households).
narrative_ontology:constraint_beneficiary(stone_land_use_rule__behavioral_competence, migrant_descendant_households).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(stone_land_use_rule__behavioral_competence, upper_slope_grazers).
narrative_ontology:constraint_victim(stone_land_use_rule__behavioral_competence, upper_slope_grazers).
narrative_ontology:constraint_vindicates(stone_land_use_rule__behavioral_competence, customary_boundary_authority).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Live on the terraces below the stone and walk the path daily, turning back at the stone without deliberating about it. Their houses sit in the run-out zone of the upper slope, so the prohibition is the cheapest hazard policy they have. Leaving the hill is possible but costly in kin, tenure, and labor, which keeps their exit constrained rather than free.
narrative_ontology:constraint_stakeholder(stone_land_use_rule__behavioral_competence, terrace_households, beneficiary,
    moderate, biographical, constrained, local).

% Adjudicate boundary questions when a household asks to cut fuelwood or extend a terrace, and preside over the annual rite at the stone. They hold no police power; a breach is handled by communal response, and their standing depends on the rule continuing to work. They cannot leave the hill without losing the office that gives their authority meaning.
narrative_ontology:constraint_stakeholder(stone_land_use_rule__behavioral_competence, stone_council_elders, agenda_setter,
    organized, generational, constrained, local).

% Historically grazed goats and gathered fuelwood on the upper slope. They now walk further and pay more for fodder, receiving priority allotments from the lower common forest in compensation. Their houses are also below the stone, so they accept the boundary, but the cost falls on them more than on any other household.
narrative_ontology:constraint_stakeholder(stone_land_use_rule__behavioral_competence, upper_slope_grazers, payer,
    moderate, biographical, constrained, local).
narrative_ontology:stakeholder_secondary_role(stone_land_use_rule__behavioral_competence, upper_slope_grazers, beneficiary).

% Live in district towns and return for the annual rite. They hold inheritance claims in the standing timber above the stone and in the ritual office, and they bear none of the daily cost of compliance. They can sell or stay away at little personal cost, which keeps their exit mobile and their stake in the boundary mostly preservative.
narrative_ontology:constraint_stakeholder(stone_land_use_rule__behavioral_competence, migrant_descendant_households, beneficiary,
    moderate, generational, mobile, regional).

% Maintains the stone's registry listing and funds path maintenance. It has legal authority over the stone as a heritage object but none over land use on the upper slope, so it defers to the council on the rule itself. Its budget follows the site's public visibility and its staff rotate away; the site remains.
narrative_ontology:constraint_stakeholder(stone_land_use_rule__behavioral_competence, district_heritage_office, agenda_setter,
    institutional, generational, mobile, national).

% Need building land and have petitioned for a small extension above the stone. They are not seated on the council, and their petitions are heard as requests rather than as claims. Some leave for the city; those who stay build below the stone or crowd existing compounds.
narrative_ontology:constraint_stakeholder(stone_land_use_rule__behavioral_competence, young_households, excluded,
    powerless, biographical, constrained, local).

% Maps the upper slope's stability for the district and takes the stone's boundary as a datum rather than a rule. Has no authority to change the boundary and no stake in its continuation, but their mapping is the only external test of whether the hazard justifying it is still live.
narrative_ontology:constraint_stakeholder(stone_land_use_rule__behavioral_competence, slope_stability_assessor, observer,
    analytical, generational, analytical, regional).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(stone_land_use_rule__behavioral_competence, diffuse).
narrative_ontology:fixing_cost_class(stone_land_use_rule__behavioral_competence, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a shared boundary for a common slope: it keeps settlement and grazing off unstable ground and gives neighbors a single visible line that settles use and inheritance disputes without courts.
% TRANSFER_FUNCTION: Moves restraint uphill and security downhill. Households forgo timber, pasture, and building land above the stone; they receive hazard protection, tenure clarity, and a shared identity marker. The council receives deference and adjudicative authority, and migrant descendants receive a preserved inheritance.
% ABSENT_VOICES: Young households seeking building land and the grazers' successors are not seated on the council; they would argue for a boundary review or compensation. The landslide dead, who would speak to the risk, are absent by definition. The upper slope itself has no advocate for its use.
% DISAPPEARANCE_RATIONALE: If the stone and its rule vanished, the upper slope would reopen within a season: fuelwood cutting, grazing, and eventually building would climb the hill. The council would lose the object of its adjudication, inheritance claims in the standing timber would be revalued, and households below would live with renewed landslide exposure and with disputes that currently settle without courts.
% FOUNDING_PROBLEM: A landslide on the upper slope buried houses below. Survivors needed a durable way to keep people off unstable ground that was also common land, without a standing police force.
% FOUNDING_PROBLEM_CORROBORATION: The council attests the hazard, but it is inside the beneficiary set. Outside it, the district's slope-stability mapping and the historical disaster records independently find the upper slope still unstable, and the descendants' inheritance records attest that the boundary still carries legal effect.
narrative_ontology:disappearance_verdict(stone_land_use_rule__behavioral_competence, world_rearranges).
narrative_ontology:founding_problem_status(stone_land_use_rule__behavioral_competence, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(stone_land_use_rule__behavioral_competence, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(stone_land_use_rule__behavioral_competence, 'none', 1).
narrative_ontology:epsilon_provenance(stone_land_use_rule__behavioral_competence, 0.14, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(stone_land_use_rule__behavioral_competence_tests).
:- end_tests(stone_land_use_rule__behavioral_competence_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is low (0.14) because the per-household cost of compliance is small and is offset inside the same arrangement: the boundary protects the run-out zone and settles disputes. Suppression is low (0.18): there is no standing enforcement apparatus, and the path above the stone is physically open, so what holds people is practice plus communal response rather than coercion. Theater is modest (0.12) and rises slowly as the annual rite becomes more visitor-facing while the functional core remains daily movement. Accessibility collapse is low (0.28) - alternatives are physically available and socially bounded, not eliminated. Resistance is low (0.20) and concentrated among young households seeking building land. The measurement series share one thirteen-year grid: extractiveness declines as the boundary becomes routine, suppression requirement declines as formal sanctions give way to practice, and theater rises slightly as the rite grows more public. Final points match the authored base properties.
 *
 * PERSPECTIVAL GAP:
 *   The stone is one object and several situations. For terrace households it is a daily turn in the path and a cheap insurance policy; for the council it is an office and an obligation to decide; for grazers it is a cost with a compensation they must negotiate; for migrant descendants it is an inheritance to be preserved; for the heritage office it is a registry entry; for young households it is a locked door. The divergence is not a disagreement about the stone's meaning but a difference in what each seat receives from the same boundary.
 *
 * DIRECTIONALITY LOGIC:
 *   Terrace households and migrant descendants are beneficiaries: the former receive hazard protection and tenure clarity, the latter receive preserved inheritance, and both sit nearer the beneficiary end. Grazers bear a real cost and sit close to symmetric. The council sets the agenda but holds no extractive surplus - its authority is consumed by adjudication - so it sits near the middle. Young households are excluded and constrained, the seat most target-like. The heritage office is a mobile institutional actor with little structural stake in the rule itself.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem is live: the slope is still mapped as unstable, and the boundary still settles disputes that would otherwise go to court, so the arrangement has not outlived its mandate. The classification also guards the other error: because the gain is diffuse and the measured extraction sits below the resource-allocation coordination floor, no seat has an interest in manufacturing the rule's persistence, which distinguishes it from extraction dressed as custom. The receipt surface reads diffuse/prohibitive, but the prohibitive fixing cost is geotechnical rather than inertial - nobody captures the extraction, yet the arrangement is actively maintained by use, not by theater.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    compliance_mechanism_ambiguity,
    'Is compliance above the stone produced by the prohibition, or by the fact that the slope is overgrown, steep, and unprofitable?',
    'Compare movement on a terrain-matched unmarked slope nearby, or observe behavior after path clearing; interview households about counterfactual use if the stone were absent.',
    'If compliance is indifference rather than prohibition, the measured low extraction reflects the land''s marginality rather than the rule''s competence, and the constraint''s behavioral force would be lower than authored.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(compliance_mechanism_ambiguity, empirical, 'Whether daily practice enforces the rule or merely coincides with it.').

omega_variable(
    suppression_mechanism_ambiguity,
    'Is the suppression measured here internalized prohibition, communal sanction, or path dependence?',
    'Post-breach observation: whether a cleared patch above the stone is replanted, fined, or ignored, and whether households who leave the hill continue to observe the boundary.',
    'If internalized, the effective suppression is higher than the structural measure and persists after exit; if path dependence, it is lower than measured.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_ambiguity, empirical, 'Structural vs. internalized vs. habitual suppression mechanism.').

omega_variable(
    kernel_reading_behavioral_force,
    'Where is the stone''s behavioral force located - in daily spatial practice or in curated commemoration?',
    'Seat-resolved observation: measure compliance among those whose routes are shaped daily versus those who encounter the stone as visitors. This constraint records the behavioral_competence reading of the stone_land_use_rule kernel; the commemorative_husk reading would locate the force in curatorial performance instead.',
    'If force is seat-dependent, both readings are locally correct and the kernel is better modeled as two coexisting constraints with different stakeholder sets than as one.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_behavioral_force, conceptual, 'Kernel reading location: behavioral competence versus commemorative husk.').

omega_variable(
    hazard_currency,
    'Is the upper slope still unstable enough to justify a binding prohibition?',
    'Geotechnical survey with sustained monitoring, compared against district records from the founding period.',
    'If the slope has stabilized, the founding problem is dead and the prohibition becomes a candidate for renegotiation; if not, the low-extraction reading is reinforced.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(hazard_currency, empirical, 'Whether the hazard that founded the rule is still live.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(stone_land_use_rule__behavioral_competence, 0, 78).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(ston_tr_t0, stone_land_use_rule__behavioral_competence, theater_ratio, 0, 0.03).
narrative_ontology:measurement(ston_tr_t13, stone_land_use_rule__behavioral_competence, theater_ratio, 13, 0.04).
narrative_ontology:measurement(ston_tr_t26, stone_land_use_rule__behavioral_competence, theater_ratio, 26, 0.05).
narrative_ontology:measurement(ston_tr_t39, stone_land_use_rule__behavioral_competence, theater_ratio, 39, 0.07).
narrative_ontology:measurement(ston_tr_t52, stone_land_use_rule__behavioral_competence, theater_ratio, 52, 0.08).
narrative_ontology:measurement(ston_tr_t65, stone_land_use_rule__behavioral_competence, theater_ratio, 65, 0.1).
narrative_ontology:measurement(ston_tr_t78, stone_land_use_rule__behavioral_competence, theater_ratio, 78, 0.12).

% Extraction over time
narrative_ontology:measurement(ston_be_t0, stone_land_use_rule__behavioral_competence, base_extractiveness, 0, 0.24).
narrative_ontology:measurement(ston_be_t13, stone_land_use_rule__behavioral_competence, base_extractiveness, 13, 0.21).
narrative_ontology:measurement(ston_be_t26, stone_land_use_rule__behavioral_competence, base_extractiveness, 26, 0.19).
narrative_ontology:measurement(ston_be_t39, stone_land_use_rule__behavioral_competence, base_extractiveness, 39, 0.17).
narrative_ontology:measurement(ston_be_t52, stone_land_use_rule__behavioral_competence, base_extractiveness, 52, 0.16).
narrative_ontology:measurement(ston_be_t65, stone_land_use_rule__behavioral_competence, base_extractiveness, 65, 0.15).
narrative_ontology:measurement(ston_be_t78, stone_land_use_rule__behavioral_competence, base_extractiveness, 78, 0.14).

% Suppression requirement over time
narrative_ontology:measurement(ston_su_t0, stone_land_use_rule__behavioral_competence, suppression_requirement, 0, 0.42).
narrative_ontology:measurement(ston_su_t13, stone_land_use_rule__behavioral_competence, suppression_requirement, 13, 0.35).
narrative_ontology:measurement(ston_su_t26, stone_land_use_rule__behavioral_competence, suppression_requirement, 26, 0.29).
narrative_ontology:measurement(ston_su_t39, stone_land_use_rule__behavioral_competence, suppression_requirement, 39, 0.24).
narrative_ontology:measurement(ston_su_t52, stone_land_use_rule__behavioral_competence, suppression_requirement, 52, 0.21).
narrative_ontology:measurement(ston_su_t65, stone_land_use_rule__behavioral_competence, suppression_requirement, 65, 0.19).
narrative_ontology:measurement(ston_su_t78, stone_land_use_rule__behavioral_competence, suppression_requirement, 78, 0.18).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(stone_land_use_rule__behavioral_competence, resource_allocation).
narrative_ontology:affects_constraint(stone_land_use_rule__behavioral_competence, stone_land_use_rule__commemorative_husk).

% DUAL FORMULATION NOTE:
% The stone_land_use_rule family decomposes into two readings of one kernel: behavioral_competence (compliance sustained by daily spatial practice; live prohibition, low epsilon) and commemorative_husk (the warning decayed into symbolic gesture; persistence by curation and inertia). They share the stone and the site but locate behavioral force differently, so they carry different epsilon values, different stakeholder structures, and different seat-level classifications.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

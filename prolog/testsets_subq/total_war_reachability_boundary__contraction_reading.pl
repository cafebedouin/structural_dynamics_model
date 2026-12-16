% ============================================================================
% CONSTRAINT STORY: total_war_reachability_boundary__contraction_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_total_war_reachability_boundary__contraction_reading, []).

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
    narrative_ontology:suppression_profile/2,
    narrative_ontology:measurement_basis/2,
    narrative_ontology:coordination_type/2,
    constraint_indexing:constraint_classification/3,
    constraint_indexing:directionality_override/3,
    narrative_ontology:constraint_stakeholder/7,
    narrative_ontology:disappearance_verdict/2,
    narrative_ontology:founding_problem_status/2,
    narrative_ontology:stakeholder_gain_flow/2,
    narrative_ontology:fixing_cost_class/2,
    domain_priors:emerges_naturally/1,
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
 *   constraint_id: total_war_reachability_boundary__contraction_reading
 *   human_readable: Total-War Reachability Boundary (Contraction Reading)
 *   domain: international_relations/strategic_studies/nuclear_deterrence
 *
 * SUMMARY:
 *   This is the contraction reading of the total-war reachability kernel. The
 *   standing arrangement under contest is the nuclear-backed strategic order
 *   that has governed great-power relations since 1945. On this reading, the
 *   destructive capacity of the arsenals and the irreversibility of the
 *   knowledge behind them removed winnable total war from the feasible set:
 *   the boundary is not a policy that could be abandoned but a structural
 *   feature of the strategic landscape. Extractiveness is assessed for that
 *   standing arrangement by this reading's own lights, not for the disarmed
 *   world the reading might prefer. Sibling readings are separate
 *   constraints: dropping_reading holds reachability merely improbable and
 *   deterrence a coordination equilibrium; contingent_reachability_reading
 *   holds the contraction to be a technology-contingent capability gap that
 *   could reverse. They are linked in network.affects_constraints and
 *   differentiated in cs_structure.reading_relations.
 *
 * KEY AGENTS:
 *   - nuclear_armed_states: agenda setter (institutional/constrained) - administer the boundary and set its terms
 *   - nuclear_command_operators: agenda setter on a minutes-long horizon (organized/constrained) - custody, readiness, procedure
 *   - civilian_populations: primary bearer (powerless/trapped) - protected and exposed at once, with no seat
 *   - future_generations: bearer without consent (powerless/trapped) - inherit the risk
 *   - non_nuclear_states: excluded (moderate/constrained) - shielded but not consulted
 *   - arms_control_analysts: analytical observer (analytical/analytical) - the public account of arsenal size and incident history
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(total_war_reachability_boundary__contraction_reading, 0.22).
domain_priors:suppression_score(total_war_reachability_boundary__contraction_reading, 0.18).
domain_priors:theater_ratio(total_war_reachability_boundary__contraction_reading, 0.35).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(total_war_reachability_boundary__contraction_reading, extractiveness, 0.22).
narrative_ontology:constraint_metric(total_war_reachability_boundary__contraction_reading, suppression_requirement, 0.18).
narrative_ontology:constraint_metric(total_war_reachability_boundary__contraction_reading, theater_ratio, 0.35).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(total_war_reachability_boundary__contraction_reading, accessibility_collapse, 0.9).
narrative_ontology:constraint_metric(total_war_reachability_boundary__contraction_reading, resistance, 0.22).

% --- Constraint claim ---
narrative_ontology:constraint_claim(total_war_reachability_boundary__contraction_reading, mountain).
narrative_ontology:human_readable(total_war_reachability_boundary__contraction_reading, "Total-War Reachability Boundary (Contraction Reading)").
narrative_ontology:topic_domain(total_war_reachability_boundary__contraction_reading, "international_relations/strategic_studies/nuclear_deterrence").

domain_priors:emerges_naturally(total_war_reachability_boundary__contraction_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(total_war_reachability_boundary__contraction_reading, 'b9f56abc-8895-4fca-99d5-001361949e76').
narrative_ontology:cs_kernel_codification('b9f56abc-8895-4fca-99d5-001361949e76', distributed).
narrative_ontology:cs_authority_grounding('b9f56abc-8895-4fca-99d5-001361949e76', distributed).
narrative_ontology:cs_reading_relation('b9f56abc-8895-4fca-99d5-001361949e76', total_war_reachability_boundary__dropping_reading, influences).
narrative_ontology:cs_reading_relation('b9f56abc-8895-4fca-99d5-001361949e76', total_war_reachability_boundary__contingent_reachability_reading, forecloses).
narrative_ontology:cs_axiom('b9f56abc-8895-4fca-99d5-001361949e76', foundational, unwinnability_collapses_reachability).
narrative_ontology:cs_axiom_status(unwinnability_collapses_reachability, holdable).
narrative_ontology:cs_axiom_grounding('b9f56abc-8895-4fca-99d5-001361949e76', unwinnability_collapses_reachability, empirically_contingent).
narrative_ontology:cs_axiom('b9f56abc-8895-4fca-99d5-001361949e76', secondary, nuclear_knowledge_is_irreversible).
narrative_ontology:cs_axiom_status(nuclear_knowledge_is_irreversible, holdable).
narrative_ontology:cs_axiom_grounding('b9f56abc-8895-4fca-99d5-001361949e76', nuclear_knowledge_is_irreversible, empirically_contingent).
narrative_ontology:cs_reference_frame('b9f56abc-8895-4fca-99d5-001361949e76', closed_strategic_space_under_mutual_vulnerability).
narrative_ontology:cs_drift_state('b9f56abc-8895-4fca-99d5-001361949e76', contemporary_multipolar_rearmament, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('b9f56abc-8895-4fca-99d5-001361949e76', '').
narrative_ontology:cs_kernel_id(total_war_reachability_boundary__contraction_reading, total_war_reachability_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_victim(total_war_reachability_boundary__contraction_reading, civilian_populations).
narrative_ontology:constraint_victim(total_war_reachability_boundary__contraction_reading, future_generations).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hold and administer the arsenals that stand behind the boundary: they write doctrine, keep command systems in readiness, and decide whether arms-control limits exist at all. Their own cities are hostage to the same weapons, so unilateral disarmament would leave them exposed to whoever kept an arsenal. They set the terms of a situation every other party must live inside, and they are inside it too.
narrative_ontology:constraint_stakeholder(total_war_reachability_boundary__contraction_reading, nuclear_armed_states, agenda_setter,
    institutional, generational, constrained, global).

% Keep watch, run the procedures, and exercise custody over warheads. Their working horizon is minutes, and the procedures they follow are the difference between a boundary that holds and one that fails by accident. They administer but do not decide, and they cannot opt out of the consequences: they live in the same blast radius as everyone else.
narrative_ontology:constraint_stakeholder(total_war_reachability_boundary__contraction_reading, nuclear_command_operators, agenda_setter,
    organized, immediate, constrained, national).

% Live inside the boundary without any seat in the decisions that maintain it. They are shielded from great-power war and exposed to annihilation by the same arrangement; there is nowhere to move and no way to withdraw consent. Their exposure is the same whether or not their own state holds weapons.
narrative_ontology:constraint_stakeholder(total_war_reachability_boundary__contraction_reading, civilian_populations, payer,
    powerless, biographical, trapped, global).

% Inherit the arsenals, the doctrine, and the accumulated risk without having consented to any of it. They cannot negotiate, exit, or be compensated; whatever residue of risk remains when they arrive is theirs to carry.
narrative_ontology:constraint_stakeholder(total_war_reachability_boundary__contraction_reading, future_generations, payer,
    powerless, generational, trapped, global).

% Are shielded by a boundary they do not maintain and cannot renegotiate, and are the designated setting for any war between the states that do. They petition, join treaties, host bases or refuse to, but the decision about the arrangement is not theirs. Some pursue their own weapons and are sanctioned for it.
narrative_ontology:constraint_stakeholder(total_war_reachability_boundary__contraction_reading, non_nuclear_states, excluded,
    moderate, generational, constrained, global).

% Model reachability, verify treaty compliance, and argue about whether the boundary is structural or contingent. They have no operational role and no seat at the table, but they keep the public account of arsenal size, incident history, and counterfactual risk. Their assessments feed governments that may or may not read them.
narrative_ontology:constraint_stakeholder(total_war_reachability_boundary__contraction_reading, arms_control_analysts, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(total_war_reachability_boundary__contraction_reading, diffuse).
narrative_ontology:fixing_cost_class(total_war_reachability_boundary__contraction_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Prevents great-power war: it removes the expectation of gain from a first strike, so that no party can improve its position by opening a general war. Whatever else the arrangement does, the problem it addresses is the war-prone equilibrium that existed before 1945.
% TRANSFER_FUNCTION: Moves risk and cost. The fiscal and institutional cost of the arsenals is borne by the states that hold them; the consequence of their use is distributed across all populations, present and future, who receive nothing and decide nothing. No transfer of value in the opposite direction is established here: the boundary's product is a public good.
% ABSENT_VOICES: Populations of states without weapons, future generations, and abolitionist constituencies inside the armed states would all object, and none has a seat. The exclusion is not accidental: the decision structure is part of what the arrangement is.
% DISAPPEARANCE_RATIONALE: If winnable war returned to the feasible set overnight, the alliance system, deterrence posture, defense budgets, arms-control architecture, and the political order built on the presumption of the boundary would reorganize within a generation. The arrangement is not a fact nobody leans on: everyone leans on it.
% FOUNDING_PROBLEM: Industrialized total war killed tens of millions twice within thirty years. Once offense had decisively outrun defense and industry could arm millions, the problem was how to keep a great-power war from being fought at all.
% FOUNDING_PROBLEM_CORROBORATION: Military historians attest the problem from outside the nuclear establishment, citing the casualty records of 1914-45 and the war plans drawn for a third round. Non-nuclear states and abolitionist analysts attest that it is still live, citing near-misses (1962, 1983, Able Archer) and continued proliferation. The armed states' own doctrine documents attest a shifted framing: they describe the problem as deterrence maintenance rather than as prevention. That divergence among outside and inside accounts is why the status is contested rather than settled.
narrative_ontology:disappearance_verdict(total_war_reachability_boundary__contraction_reading, world_rearranges).
narrative_ontology:founding_problem_status(total_war_reachability_boundary__contraction_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(total_war_reachability_boundary__contraction_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(total_war_reachability_boundary__contraction_reading, 'none', 1).
narrative_ontology:epsilon_provenance(total_war_reachability_boundary__contraction_reading, 0.22, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(total_war_reachability_boundary__contraction_reading_tests).

% OQ-194: diagnostic probe, NOT a gate. Failure here means the authored
% mountain claim diverges from the story's computed metrics (claim != actual
% is the DR core) -- contested/extractive territory, not a regression. Bars
% (E=<0.25, S=<0.05, AC>=0.85, R=<0.15) are hardcoded; recalibration -> OQ-48.
test(mountain_threshold_validation) :-
    config:param(extractiveness_metric_name, ExtMetricName),
    narrative_ontology:constraint_metric(total_war_reachability_boundary__contraction_reading, ExtMetricName, E),
    domain_priors:suppression_score(total_war_reachability_boundary__contraction_reading, S),
    E =< 0.25,
    S =< 0.05.

test(nl_profile_validation) :-
    domain_priors:emerges_naturally(total_war_reachability_boundary__contraction_reading),
    narrative_ontology:constraint_metric(total_war_reachability_boundary__contraction_reading, accessibility_collapse, AC),
    narrative_ontology:constraint_metric(total_war_reachability_boundary__contraction_reading, resistance, R),
    AC >= 0.85,
    R =< 0.15.

:- end_tests(total_war_reachability_boundary__contraction_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is low (0.22) because the boundary's product is non-excludable: there is no rent to collect from the impossibility of winning, and what extraction exists comes from the institutional apparatus that maintains the boundary and from the residual risk it imposes. Suppression is low (0.18) because the closure does not require coercion against the governed: no one is compelled to believe the boundary, and a state that tests it does so at its own peril. Theater is moderate (0.35): the boundary requires far less arsenal than exists, and a substantial share of declaratory policy, modernization, and civil-defense activity is performative relative to the maintenance function. Accessibility collapse is high (0.90): once mutual vulnerability is understood, war-fighting alternatives stop looking like alternatives. Resistance is low (0.22): the boundary itself attracts little opposition, though the arrangement around it attracts a great deal. Both tracked metrics run on one shared time grid (1945, 1962, 1977, 1986, 2000, 2025): extractiveness rises with the build-up and declines slowly from the Cold War peak, while theater rises steadily as the marginal arsenal buys less.
 *
 * PERSPECTIVAL GAP:
 *   The seats should compute differently. From the civilian seat, the same structure that prevents great-power war holds a gun to the species: the experience is of a protection and a threat that cannot be separated. From the armed-state seat, it is an administered order in which they carry custody and exposure together. From the operator seat, it is a procedural system whose failure modes are immediate. From the analyst seat, it is an object of measurement. The engine computes each seat from power and exit; nothing in this story's claim settles that.
 *
 * DIRECTIONALITY LOGIC:
 *   No beneficiary group is declared. The boundary's product is non-excludable: everyone protected is also exposed, and no actor can win the war it prevents. Civilian populations and future generations are declared victims because they bear the risk and have no exit, which would ordinarily place them near the full-target end of the scale. The powerless override pulls them to symmetric (d = 0.55) because the same arrangement that exposes them also shields them: a pure target value would capture only the risk side. Nuclear-armed states are not declared beneficiaries: they administer the arrangement and are exposed by it, which is why no override is authored for the institutional atom.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification this reading must resist is the conflation of the boundary with the apparatus around it. The apparatus has the profile of an extractive institution: budgets, secrecy, modernization, and a permanent bureaucracy that would be very hard to dislodge. The boundary has the profile of a natural fact. Mandatrophy analysis separates them: the question is not whether the nuclear enterprise's mandate has outlived its usefulness (a serious question, answered elsewhere) but whether the impossibility of winnable war would survive the enterprise's disappearance. This reading says it would, because the knowledge is irreversible, which is why the claimed type is the structural one and the extractive metrics are attributed to the apparatus rather than to the boundary. If the apparatus's mandate is genuinely dead while everyone acts as if it is live, that is a finding about a different constraint, and it should be authored as one.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_contest,
    'Is the reachability boundary a structural impossibility, an improbable-but-reachable hazard, or a technology-contingent capability gap?',
    'Comparative evaluation of the sibling readings (dropping_reading, contingent_reachability_reading) against the historical record of near-misses and against the technical literature on offense-defense balance.',
    'If reachability is restored under some technological path, this reading''s boundary claim is downgraded from structural impossibility to a temporary capability gap, and the claimed type moves away from the natural-fact end of the scale.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_contest, conceptual, 'Which reading of the total-war reachability kernel is correct.').

omega_variable(
    physical_impossibility_versus_political_prohibition,
    'Is the boundary a physical fact about nuclear weapons, or a political prohibition sustained by institutions, doctrine, and habit that could erode?',
    'Compare great-power behavior across the nuclear era against counterfactual estimates of war probability in a non-nuclear world; examine whether limited wars (India-Pakistan, Russia-Ukraine) show the boundary operating as a threshold or as a negotiated ceiling.',
    'If the boundary is political rather than physical, the constraint is a construct requiring maintenance, and the natural-law claim fails while the extractive metrics rise in relative importance.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(physical_impossibility_versus_political_prohibition, empirical, 'Whether the unreachability is physics or policy.').

omega_variable(
    arsenal_scale_functionality,
    'Is the scale of the arsenals functionally required to maintain the boundary, or is most of the enterprise performative relative to that function?',
    'Compare the maintenance requirement (a small survivable retaliatory force) against actual delivery-system counts, warhead inventories, and modernization budgets.',
    'If the boundary requires only a minimal force, most of the measured extraction belongs to institutional residue rather than to the price of the coordination, which changes where the extraction is attributed and supports a separate story about the enterprise.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(arsenal_scale_functionality, empirical, 'Whether arsenal size tracks boundary maintenance or institutional rent.').

omega_variable(
    extinction_risk_attribution,
    'Does the arrangement that holds the boundary also create the extinction risk it is credited with preventing?',
    'Probabilistic risk analysis of accidental launch and command-system failure (incident records, human-factors studies) compared with the counterfactual risk of great-power war in a non-nuclear world.',
    'If the risk created is comparable to the risk prevented, the arrangement''s net coordination value is near zero, and the victim declaration is not compensated by the protection the same arrangement provides.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(extinction_risk_attribution, empirical, 'Whether the arrangement''s risk and its protection are of comparable magnitude.').

omega_variable(
    nuclear_state_status_capture,
    'Do the nuclear-armed states capture status and coercive leverage from the arrangement, even though no actor can win the war it prevents?',
    'Examine whether possession changes diplomatic outcomes, alliance leadership, and Security Council privilege beyond what maintaining the boundary requires; compare with non-nuclear states of comparable size.',
    'If capture is established, a beneficiary structure exists that this reading''s no-beneficiary claim would miss, and the gain_flow would name a seat rather than being diffuse.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(nuclear_state_status_capture, empirical, 'Whether nuclear possession confers capturable positional benefits.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(total_war_reachability_boundary__contraction_reading, 1945, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(tota_tr_t1945, total_war_reachability_boundary__contraction_reading, theater_ratio, 1945, 0.04).
narrative_ontology:measurement_basis(tota_tr_t1945, observed).
narrative_ontology:measurement(tota_tr_t1962, total_war_reachability_boundary__contraction_reading, theater_ratio, 1962, 0.18).
narrative_ontology:measurement_basis(tota_tr_t1962, observed).
narrative_ontology:measurement(tota_tr_t1977, total_war_reachability_boundary__contraction_reading, theater_ratio, 1977, 0.26).
narrative_ontology:measurement_basis(tota_tr_t1977, observed).
narrative_ontology:measurement(tota_tr_t1986, total_war_reachability_boundary__contraction_reading, theater_ratio, 1986, 0.3).
narrative_ontology:measurement_basis(tota_tr_t1986, observed).
narrative_ontology:measurement(tota_tr_t2000, total_war_reachability_boundary__contraction_reading, theater_ratio, 2000, 0.32).
narrative_ontology:measurement_basis(tota_tr_t2000, observed).
narrative_ontology:measurement(tota_tr_t2025, total_war_reachability_boundary__contraction_reading, theater_ratio, 2025, 0.35).
narrative_ontology:measurement_basis(tota_tr_t2025, projected).

% Extraction over time
narrative_ontology:measurement(tota_be_t1945, total_war_reachability_boundary__contraction_reading, base_extractiveness, 1945, 0.06).
narrative_ontology:measurement_basis(tota_be_t1945, observed).
narrative_ontology:measurement(tota_be_t1962, total_war_reachability_boundary__contraction_reading, base_extractiveness, 1962, 0.18).
narrative_ontology:measurement_basis(tota_be_t1962, observed).
narrative_ontology:measurement(tota_be_t1977, total_war_reachability_boundary__contraction_reading, base_extractiveness, 1977, 0.25).
narrative_ontology:measurement_basis(tota_be_t1977, observed).
narrative_ontology:measurement(tota_be_t1986, total_war_reachability_boundary__contraction_reading, base_extractiveness, 1986, 0.28).
narrative_ontology:measurement_basis(tota_be_t1986, observed).
narrative_ontology:measurement(tota_be_t2000, total_war_reachability_boundary__contraction_reading, base_extractiveness, 2000, 0.25).
narrative_ontology:measurement_basis(tota_be_t2000, observed).
narrative_ontology:measurement(tota_be_t2025, total_war_reachability_boundary__contraction_reading, base_extractiveness, 2025, 0.22).
narrative_ontology:measurement_basis(tota_be_t2025, projected).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(total_war_reachability_boundary__contraction_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(total_war_reachability_boundary__contraction_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(total_war_reachability_boundary__contraction_reading, total_war_reachability_boundary__dropping_reading).
narrative_ontology:affects_constraint(total_war_reachability_boundary__contraction_reading, total_war_reachability_boundary__contingent_reachability_reading).

% DUAL FORMULATION NOTE:
% Kernel family total_war_reachability_boundary: three readings of one commitment, each authored as its own invariant constraint. contraction_reading holds the boundary structural and irreversible; dropping_reading holds it probabilistic and maintained by coordination; contingent_reachability_reading holds it technology-contingent. They share the kernel but not the classification, so they are linked rather than merged.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(total_war_reachability_boundary__contraction_reading, powerless, 0.55).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

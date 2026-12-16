% ============================================================================
% CONSTRAINT STORY: war_winnability_post_1945__countervailing_thinkable
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_war_winnability_post_1945__countervailing_thinkable, []).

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
 *   constraint_id: war_winnability_post_1945__countervailing_thinkable
 *   human_readable: Counterforce Winnability Commitment (post-1945)
 *   domain: military/strategic/political
 *
 * SUMMARY:
 *   After 1945 the question was no longer whether war could be won but
 *   whether the concept survived the weapons. This story is the
 *   countervailing_thinkable reading of the war_winnability_post_1945 kernel:
 *   nuclear weapons impose costs and constraints on victory but do not remove
 *   it from reachable space, because counterforce targeting can in principle
 *   destroy enough of an adversary's military capability to make a political
 *   outcome attainable on favorable terms. On this reading the strategic
 *   planning apparatus is a genuine coordination structure (it defines
 *   limited options, allocates targeting responsibility, and underwrites
 *   alliance guarantees) that also extracts: mission continuity for the
 *   industrial base, eroded leverage for arms control, and escalation
 *   exposure carried by populations with no seat at the table. Base
 *   extractiveness is assessed over the standing arrangement (counterforce
 *   planning as it exists) by this reading's own lights, not over the
 *   arrangement the reading would prefer. The deterrence_unthinkable sibling
 *   assigns a much higher value to the same referent because it refuses the
 *   coordination story; the rhetorical_contraction sibling keeps roughly this
 *   operational picture and relocates the constraint to what may be said
 *   about it.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(war_winnability_post_1945__countervailing_thinkable, 0.52).
domain_priors:suppression_score(war_winnability_post_1945__countervailing_thinkable, 0.57).
domain_priors:theater_ratio(war_winnability_post_1945__countervailing_thinkable, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(war_winnability_post_1945__countervailing_thinkable, extractiveness, 0.52).
narrative_ontology:constraint_metric(war_winnability_post_1945__countervailing_thinkable, suppression_requirement, 0.57).
narrative_ontology:constraint_metric(war_winnability_post_1945__countervailing_thinkable, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(war_winnability_post_1945__countervailing_thinkable, accessibility_collapse, 0.48).
narrative_ontology:constraint_metric(war_winnability_post_1945__countervailing_thinkable, resistance, 0.5).

% --- Constraint claim ---
narrative_ontology:constraint_claim(war_winnability_post_1945__countervailing_thinkable, tangled_rope).
narrative_ontology:human_readable(war_winnability_post_1945__countervailing_thinkable, "Counterforce Winnability Commitment (post-1945)").
narrative_ontology:topic_domain(war_winnability_post_1945__countervailing_thinkable, "military/strategic/political").

domain_priors:requires_active_enforcement(war_winnability_post_1945__countervailing_thinkable).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(war_winnability_post_1945__countervailing_thinkable, '67dd4f9d-1206-4536-addb-73d8f3fc554d').
narrative_ontology:cs_kernel_codification('67dd4f9d-1206-4536-addb-73d8f3fc554d', formalized).
narrative_ontology:cs_authority_grounding('67dd4f9d-1206-4536-addb-73d8f3fc554d', practice).
narrative_ontology:cs_interpretation_layer_present('67dd4f9d-1206-4536-addb-73d8f3fc554d').
narrative_ontology:cs_reading_relation('67dd4f9d-1206-4536-addb-73d8f3fc554d', war_winnability_post_1945__deterrence_unthinkable, influences).
narrative_ontology:cs_reading_relation('67dd4f9d-1206-4536-addb-73d8f3fc554d', war_winnability_post_1945__rhetorical_contraction, coexists_with).
narrative_ontology:cs_axiom('67dd4f9d-1206-4536-addb-73d8f3fc554d', foundational, limited_victory_attainable_under_nuclear_constraint).
narrative_ontology:cs_axiom_status(limited_victory_attainable_under_nuclear_constraint, holdable).
narrative_ontology:cs_axiom_grounding('67dd4f9d-1206-4536-addb-73d8f3fc554d', limited_victory_attainable_under_nuclear_constraint, empirically_contingent).
narrative_ontology:cs_axiom('67dd4f9d-1206-4536-addb-73d8f3fc554d', secondary, counterforce_provides_escalation_control).
narrative_ontology:cs_axiom_status(counterforce_provides_escalation_control, holdable).
narrative_ontology:cs_axiom_grounding('67dd4f9d-1206-4536-addb-73d8f3fc554d', counterforce_provides_escalation_control, instrumental).
narrative_ontology:cs_reference_frame('67dd4f9d-1206-4536-addb-73d8f3fc554d', limited_victory_attainable).
narrative_ontology:cs_drift_state('67dd4f9d-1206-4536-addb-73d8f3fc554d', contemporary, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('67dd4f9d-1206-4536-addb-73d8f3fc554d', '').
narrative_ontology:cs_kernel_id(war_winnability_post_1945__countervailing_thinkable, war_winnability_post_1945).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(war_winnability_post_1945__countervailing_thinkable, military_industrial_complex).
narrative_ontology:constraint_victim(war_winnability_post_1945__countervailing_thinkable, arms_control_negotiators).
narrative_ontology:constraint_victim(war_winnability_post_1945__countervailing_thinkable, civilian_populations).
narrative_ontology:constraint_victim(war_winnability_post_1945__countervailing_thinkable, nuclear_armed_rival_states).
narrative_ontology:constraint_vindicates(war_winnability_post_1945__countervailing_thinkable, escalation_control_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Builds and maintains the delivery systems, warheads, command-and-control networks, and analytical support that counterforce options require. Its revenue and institutional continuity track the continued authorization of winnability-oriented planning, and it carries none of the operational risk those plans create. If one program line closes it can move to another mission area, so its position is secure compared with the seats that depend on the plans being right.
narrative_ontology:constraint_stakeholder(war_winnability_post_1945__countervailing_thinkable, military_industrial_complex, beneficiary,
    organized, generational, mobile, national).

% Translate political direction into targeting options, employment plans, and exercises. They are the ones who must answer whether a limited counterforce campaign can produce a political outcome, and their professional standing depends on the answer being credible. Their expertise is not portable outside the enterprise, dissent within it is career-limited, and the mission is the core of their professional identity. They set the agenda in the sense that they define what counts as an option.
narrative_ontology:constraint_stakeholder(war_winnability_post_1945__countervailing_thinkable, strategic_command_planners, agenda_setter,
    institutional, generational, constrained, global).

% Sustain the treaty architecture, verification institutions, and diplomatic channels that would constrain counterforce deployments and warhead numbers. Each new counterforce system and each doctrinal statement that assumes winnability gives the other side a reason to refuse limits, so their life's work erodes while the planning budgets grow. Leaving would mean abandoning the institutions they built; staying means watching them lose relevance.
narrative_ontology:constraint_stakeholder(war_winnability_post_1945__countervailing_thinkable, arms_control_negotiators, payer,
    moderate, biographical, constrained, global).

% Bear the escalation risk that limited-options planning claims to manage. A counterforce campaign is a scenario in which they are exposed to fallout, to the loss of the command structures that govern them, and to the possibility that limited control fails. They have no seat in targeting decisions and cannot opt out of the geography.
narrative_ontology:constraint_stakeholder(war_winnability_post_1945__countervailing_thinkable, civilian_populations, payer,
    powerless, biographical, trapped, global).

% Their strategic forces are the target set. They respond to counterforce planning by raising alert levels, dispersing, hardening, and building their own counterforce options, which is how the winnability premise propagates across the system. They cannot abandon their deterrent without losing their security, so their exit is constrained even though their power is institutional.
narrative_ontology:constraint_stakeholder(war_winnability_post_1945__countervailing_thinkable, nuclear_armed_rival_states, payer,
    institutional, generational, constrained, global).

% Model and debate whether counterforce options are stabilizing or destabilizing, and produce the war games the planners use and the arguments the negotiators cite. They are in the conversation but bear neither the budget benefit nor the escalation exposure.
narrative_ontology:constraint_stakeholder(war_winnability_post_1945__countervailing_thinkable, security_studies_scholars, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(war_winnability_post_1945__countervailing_thinkable, military_industrial_complex).
narrative_ontology:fixing_cost_class(war_winnability_post_1945__countervailing_thinkable, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a common operational standard for what a limited nuclear option is: it allocates targeting responsibilities across services, gives political leaders options short of annihilation, and underwrites extended deterrence commitments to allies by making the guarantee concrete rather than declaratory.
% TRANSFER_FUNCTION: Moves appropriations, institutional authority, and strategic decision latitude from publics and treaty bodies to the planning establishment and its industrial base; transfers escalation risk downward from the planners to civilian populations on both sides.
% ABSENT_VOICES: The publics of both the targeting state and the target state, and the arms-control constituencies whose enterprise is eroded by plans they never see. They would object to the assumption that limited control survives contact with a counterforce campaign; they are absent because targeting is classified and the decisions are made inside a small circle.
% DISAPPEARANCE_RATIONALE: If the winnability commitment vanished overnight, force structure, targeting plans, procurement lines, allied assurance arrangements, and the bargaining position in arms-control talks would all reorganize: several mission areas would lose their justification, and the rhetorical taboo would have less material to work against.
% FOUNDING_PROBLEM: Strategic bombing in the Second World War showed that destroying an enemy's war-making capacity could coerce surrender, and the atomic bomb seemed to complete that logic; the founding problem was to keep a usable strategic option, and therefore a meaningful concept of victory, when the weapons threatened the victor as well.
% FOUNDING_PROBLEM_CORROBORATION: The planning establishment attests the problem is live, citing crisis behavior and adversary build-ups. Arms-control negotiators and independent deterrence scholars attest that it has been resolved in the negative (war cannot be won) and that victory planning persists as institutional rent-seeking. No source outside the strategic enterprise attests that counterforce victory is achievable.
narrative_ontology:disappearance_verdict(war_winnability_post_1945__countervailing_thinkable, world_rearranges).
narrative_ontology:founding_problem_status(war_winnability_post_1945__countervailing_thinkable, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(war_winnability_post_1945__countervailing_thinkable, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(war_winnability_post_1945__countervailing_thinkable, 'none', 1).
narrative_ontology:epsilon_provenance(war_winnability_post_1945__countervailing_thinkable, 0.52, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(war_winnability_post_1945__countervailing_thinkable_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(war_winnability_post_1945__countervailing_thinkable, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(war_winnability_post_1945__countervailing_thinkable_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored as descriptively true of the arrangement, independently of the claimed type. Extractiveness is moderate-high (0.52): the planning apparatus consumes budget and institutional authority well beyond what the coordination function requires, though the reading holds that the capability it produces is real. Suppression is 0.57 because alternatives are excluded by classification, budget structure, and career incentives rather than by force. Theater is 0.45: war games, targeting lists, and simulations increasingly substitute for demonstrated capability, and the gap between planned and executable options is the widest part of the story. Accessibility collapse is 0.48 and resistance 0.50 because arms-control and abolitionist positions remain articulated and institutionalized. The temporal series runs on one shared grid (0, 10, 20, 35, 50, 65, 80 years from 1945) and shows the documented cycle: extraction rises with war-fighting revival (the Strategic Air Command era, the countervailing strategy around 1980), falls when arms control and the taboo dominate (the 1970s, the 1990s), and rises again with counterforce modernization. The oscillation is itself part of the mechanism: each revival resets the baseline and makes the next round of planning less contestable. Final measurement values match the base properties.
 *
 * PERSPECTIVAL GAP:
 *   From the planners' seat the arrangement is a hard-won professional capability: limited options are what stand between a crisis and a choice between surrender and annihilation. From the arms-control seat the same plans are the reason treaties fail. From the population's seat the arrangement is a promise that a war can be kept limited, made by the people who would not be present when it stops being limited. The engine computes these per-seat classifications from the structural data; this reading's claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   The industrial base and the planning establishment sit near the beneficiary end: they collect budget, authority, and mission continuity and bear little of the risk the plans create. Arms-control negotiators, civilian populations, and the targeted rival's strategic forces sit near the target end: the diplomats lose their enterprise, the populations carry escalation exposure, and the rival's deterrent is devalued by the very planning that justifies its modernization. The planners are dual: they administer the arrangement and are also bound by it, since their expertise is not portable and dissent is career-limited; they are declared as agenda_setter rather than as payers because the structurally decisive fact is that they define what counts as an option. No directionality overrides are declared: the beneficiary and victim declarations plus exit options already separate the seats, and overrides are keyed by power atom, so an override for 'institutional' would apply to both the planners and the rival state and would blur the distinction it was meant to sharpen.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether this is a genuine coordination structure with extraction riding on it or an extraction structure with a coordination cover story. The beneficiary and victim declarations alone do not settle it, since both shapes have beneficiaries and victims. What separates them is whether the coordination function is real independently of the extraction. Here the planners do produce something that would be missed: a shared operational definition of limited options and a concrete extended-deterrence guarantee. That is why the reading is authored as hybrid rather than as pure extraction, and why the counterforce_feasibility omega is the one that would move it: if counterforce victory is refuted, the coordination story collapses into cover and the constraint should reclassify. The reverse error is also guarded: treating the arrangement as pure coordination would ignore that the arms-control enterprise and civilian populations pay for a capability whose payoff is unproven.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where does the winnability disagreement sit: in the operational feasibility of counterforce-limited victory, or in the political acceptability of the costs it requires?',
    'Compare the readings against the same evidence base: declassified employment plans, war-game outcomes, and treaty records. A feasibility disagreement resolves if the capability question can be answered; an acceptability disagreement does not resolve on evidence.',
    'If the disagreement is about feasibility, this reading is an empirical claim that could be refuted and its extractiveness would collapse toward the deterrence_unthinkable value. If it is about acceptability, the two readings are different constraints with stable, different values and the kernel is a normative split.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Records that this constraint is one reading of kernel war_winnability_post_1945: the deterrence_unthinkable sibling would refuse the coordination story and treat the whole planning apparatus as extraction, while rhetorical_contraction would keep the operational picture but relocate the constraint to what may be said.').

omega_variable(
    counterforce_feasibility,
    'Can a counterforce-limited campaign actually produce a political outcome at a cost the victor could accept, given assured retaliation, submarine survivability, and command-and-control vulnerability?',
    'Independent modeling of a counterforce exchange with the adversary''s assured-retaliation posture held fixed, cross-checked against declassified war-game results and historical crisis behavior.',
    'If infeasible, the winnability commitment is a cover story and the constraint is closer to a snare with the whole strategic enterprise as beneficiary; if feasible in some band, the coordination component is real and the classification stays hybrid.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(counterforce_feasibility, empirical, 'Whether limited victory is an operational capability or a legitimating narrative.').

omega_variable(
    winnability_definition,
    'What counts as victory: destruction of the adversary''s leadership and forces, or the political settlement that follows?',
    'Specify the outcome criterion in advance and test whether counterforce targeting produces it, or only produces the military conditions a settlement might use.',
    'A narrow military criterion raises winnability and lowers measured extraction; a political criterion lowers winnability toward the deterrence_unthinkable value and raises the extraction the commitment imposes for a goal it cannot deliver.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(winnability_definition, conceptual, 'The criterion of victory on which the winnability claim depends.').

omega_variable(
    beneficiary_capture,
    'Does the gain accrue to a single capturer (the defense industrial base) or is mission continuity distributed across planners, contractors, legislators, and laboratories with no one seat capturing?',
    'Budget-incidence analysis tracing counterforce authorization through procurement, operations, and personnel accounts, plus the career paths of planners into industry.',
    'If diffuse, the gain_flow should be diffuse and the constraint reads closer to an inertial arrangement; if the industrial base captures, the named-seat gain_flow stands and the gain is concentrated.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(beneficiary_capture, empirical, 'Whether capture is concentrated or diffuse across the strategic enterprise.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(war_winnability_post_1945__countervailing_thinkable, 0, 80).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(war__tr_t0, war_winnability_post_1945__countervailing_thinkable, theater_ratio, 0, 0.2).
narrative_ontology:measurement(war__tr_t10, war_winnability_post_1945__countervailing_thinkable, theater_ratio, 10, 0.26).
narrative_ontology:measurement(war__tr_t20, war_winnability_post_1945__countervailing_thinkable, theater_ratio, 20, 0.31).
narrative_ontology:measurement(war__tr_t35, war_winnability_post_1945__countervailing_thinkable, theater_ratio, 35, 0.36).
narrative_ontology:measurement(war__tr_t50, war_winnability_post_1945__countervailing_thinkable, theater_ratio, 50, 0.31).
narrative_ontology:measurement(war__tr_t65, war_winnability_post_1945__countervailing_thinkable, theater_ratio, 65, 0.4).
narrative_ontology:measurement(war__tr_t80, war_winnability_post_1945__countervailing_thinkable, theater_ratio, 80, 0.45).

% Extraction over time
narrative_ontology:measurement(war__be_t0, war_winnability_post_1945__countervailing_thinkable, base_extractiveness, 0, 0.55).
narrative_ontology:measurement(war__be_t10, war_winnability_post_1945__countervailing_thinkable, base_extractiveness, 10, 0.68).
narrative_ontology:measurement(war__be_t20, war_winnability_post_1945__countervailing_thinkable, base_extractiveness, 20, 0.6).
narrative_ontology:measurement(war__be_t35, war_winnability_post_1945__countervailing_thinkable, base_extractiveness, 35, 0.66).
narrative_ontology:measurement(war__be_t50, war_winnability_post_1945__countervailing_thinkable, base_extractiveness, 50, 0.45).
narrative_ontology:measurement(war__be_t65, war_winnability_post_1945__countervailing_thinkable, base_extractiveness, 65, 0.5).
narrative_ontology:measurement(war__be_t80, war_winnability_post_1945__countervailing_thinkable, base_extractiveness, 80, 0.52).

% Suppression requirement over time
narrative_ontology:measurement(war__su_t0, war_winnability_post_1945__countervailing_thinkable, suppression_requirement, 0, 0.5).
narrative_ontology:measurement(war__su_t10, war_winnability_post_1945__countervailing_thinkable, suppression_requirement, 10, 0.6).
narrative_ontology:measurement(war__su_t20, war_winnability_post_1945__countervailing_thinkable, suppression_requirement, 20, 0.58).
narrative_ontology:measurement(war__su_t35, war_winnability_post_1945__countervailing_thinkable, suppression_requirement, 35, 0.62).
narrative_ontology:measurement(war__su_t50, war_winnability_post_1945__countervailing_thinkable, suppression_requirement, 50, 0.45).
narrative_ontology:measurement(war__su_t65, war_winnability_post_1945__countervailing_thinkable, suppression_requirement, 65, 0.52).
narrative_ontology:measurement(war__su_t80, war_winnability_post_1945__countervailing_thinkable, suppression_requirement, 80, 0.57).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(war_winnability_post_1945__countervailing_thinkable, enforcement_mechanism).
narrative_ontology:affects_constraint(war_winnability_post_1945__countervailing_thinkable, war_winnability_post_1945__deterrence_unthinkable).
narrative_ontology:affects_constraint(war_winnability_post_1945__countervailing_thinkable, war_winnability_post_1945__rhetorical_contraction).

% DUAL FORMULATION NOTE:
% The war_winnability_post_1945 kernel decomposes into three readings linked as a family. This story is the countervailing_thinkable reading; its extractiveness is assessed over the standing counterforce-planning arrangement by this reading's lights, while the deterrence_unthinkable reading assesses the same referent much higher because it rejects the coordination story, and the rhetorical_contraction reading keeps the operational picture but locates the constraint in the sayable space.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

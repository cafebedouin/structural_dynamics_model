% ============================================================================
% CONSTRAINT STORY: war_winnability_post_1945__deterrence_unthinkable
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_war_winnability_post_1945__deterrence_unthinkable, []).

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
 *   constraint_id: war_winnability_post_1945__deterrence_unthinkable
 *   human_readable: Nuclear Unwinnability: Great-Power Total War Exits the Reachable Space
 *   domain: strategic/nuclear/political
 *
 * SUMMARY:
 *   This constraint is one reading of the contested kernel
 *   war_winnability_post_1945. On this reading, nuclear weapons closed the
 *   question of victory in great-power total war - not by making victory
 *   harder or costlier, but by removing it from the space of reachable
 *   outcomes, so that planning for it is a category error rather than a risky
 *   bet. The reading is operational, not moral: it says nothing about whether
 *   nuclear use is permissible, only that strategy after 1945 is
 *   constitutively preventive. Its immediate beneficiaries are the civilian
 *   populations who are not killed in a great-power war; its immediate
 *   casualties are the military establishments whose classical object is
 *   declared incoherent while they remain responsible for executing plans
 *   that presuppose it. The constraint is claimed as a tangled rope rather
 *   than a mountain because the unwinnability may be a fact of the weapons
 *   while the order built on it is a maintained institution with
 *   beneficiaries - that ambiguity is carried as an omega, not resolved in
 *   the claim.
 *
 * KEY AGENTS:
 *   - nuclear_armed_states: agenda setter and beneficiary (institutional/constrained) - own the arsenals, set doctrine, convert unthinkability into leverage
 *   - military_establishments: primary target (powerful/constrained) - mission incoherence, custodianship without a winnable object
 *   - civilian_populations_of_nuclear_states: primary beneficiary (moderate/trapped) - protected from great-power war, held hostage to annihilation
 *   - nuclear_umbrella_allies: beneficiary (organized/constrained) - extended deterrence without ownership
 *   - peripheral_populations: target (powerless/trapped) - bear the violence the core's stability displaced
 *   - non_nuclear_states_outside_umbrella: excluded (moderate/trapped) - subject to the order without voice
 *   - future_generations: excluded (powerless/trapped) - inherit the risk
 *   - arms_control_epistemic_community: analytical observer (moderate/mobile)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(war_winnability_post_1945__deterrence_unthinkable, 0.66).
domain_priors:suppression_score(war_winnability_post_1945__deterrence_unthinkable, 0.68).
domain_priors:theater_ratio(war_winnability_post_1945__deterrence_unthinkable, 0.46).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(war_winnability_post_1945__deterrence_unthinkable, extractiveness, 0.66).
narrative_ontology:constraint_metric(war_winnability_post_1945__deterrence_unthinkable, suppression_requirement, 0.68).
narrative_ontology:constraint_metric(war_winnability_post_1945__deterrence_unthinkable, theater_ratio, 0.46).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(war_winnability_post_1945__deterrence_unthinkable, accessibility_collapse, 0.82).
narrative_ontology:constraint_metric(war_winnability_post_1945__deterrence_unthinkable, resistance, 0.5).

% --- Constraint claim ---
narrative_ontology:constraint_claim(war_winnability_post_1945__deterrence_unthinkable, tangled_rope).
narrative_ontology:human_readable(war_winnability_post_1945__deterrence_unthinkable, "Nuclear Unwinnability: Great-Power Total War Exits the Reachable Space").
narrative_ontology:topic_domain(war_winnability_post_1945__deterrence_unthinkable, "strategic/nuclear/political").

domain_priors:requires_active_enforcement(war_winnability_post_1945__deterrence_unthinkable).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(war_winnability_post_1945__deterrence_unthinkable, 'bf29ac64-18ee-430b-99ba-797987a4a8bc').
narrative_ontology:cs_kernel_codification('bf29ac64-18ee-430b-99ba-797987a4a8bc', formalized).
narrative_ontology:cs_authority_grounding('bf29ac64-18ee-430b-99ba-797987a4a8bc', expertise).
narrative_ontology:cs_interpretation_layer_present('bf29ac64-18ee-430b-99ba-797987a4a8bc').
narrative_ontology:cs_reading_relation('bf29ac64-18ee-430b-99ba-797987a4a8bc', war_winnability_post_1945__countervailing_thinkable, coexists_with).
narrative_ontology:cs_reading_relation('bf29ac64-18ee-430b-99ba-797987a4a8bc', war_winnability_post_1945__rhetorical_contraction, influences).
narrative_ontology:cs_axiom('bf29ac64-18ee-430b-99ba-797987a4a8bc', foundational, victory_in_great_power_nuclear_war_unreachable).
narrative_ontology:cs_axiom_status(victory_in_great_power_nuclear_war_unreachable, holdable).
narrative_ontology:cs_axiom_grounding('bf29ac64-18ee-430b-99ba-797987a4a8bc', victory_in_great_power_nuclear_war_unreachable, empirically_contingent).
narrative_ontology:cs_axiom('bf29ac64-18ee-430b-99ba-797987a4a8bc', secondary, planning_for_victory_is_operationally_incoherent).
narrative_ontology:cs_axiom_status(planning_for_victory_is_operationally_incoherent, holdable).
narrative_ontology:cs_axiom_grounding('bf29ac64-18ee-430b-99ba-797987a4a8bc', planning_for_victory_is_operationally_incoherent, instrumental).
narrative_ontology:cs_reference_frame('bf29ac64-18ee-430b-99ba-797987a4a8bc', absolute_weapon_unwinnability).
narrative_ontology:cs_drift_state('bf29ac64-18ee-430b-99ba-797987a4a8bc', contemporary_counterforce_modernization, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('bf29ac64-18ee-430b-99ba-797987a4a8bc', '').
narrative_ontology:cs_kernel_id(war_winnability_post_1945__deterrence_unthinkable, war_winnability_post_1945).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(war_winnability_post_1945__deterrence_unthinkable, civilian_populations_of_nuclear_states).
narrative_ontology:constraint_beneficiary(war_winnability_post_1945__deterrence_unthinkable, nuclear_umbrella_allies).
narrative_ontology:constraint_beneficiary(war_winnability_post_1945__deterrence_unthinkable, nuclear_armed_states).
narrative_ontology:constraint_victim(war_winnability_post_1945__deterrence_unthinkable, military_establishments).
narrative_ontology:constraint_victim(war_winnability_post_1945__deterrence_unthinkable, peripheral_populations).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(war_winnability_post_1945__deterrence_unthinkable, civilian_populations_of_nuclear_states).
narrative_ontology:constraint_vindicates(war_winnability_post_1945__deterrence_unthinkable, war_prevention_primacy).
narrative_ontology:constraint_vindicates(war_winnability_post_1945__deterrence_unthinkable, mutual_vulnerability_forecloses_victory).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Own and administer the arsenals, set targeting doctrine, extend or withhold security guarantees, and hold permanent veto positions in the postwar order. They collect the diplomatic leverage and the security that unthinkability produces, and they also carry the risk of being the object of another arsenal's plan. Exit would mean surrendering both the leverage and the protection, which no incumbent has been willing to do.
narrative_ontology:constraint_stakeholder(war_winnability_post_1945__deterrence_unthinkable, nuclear_armed_states, agenda_setter,
    institutional, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(war_winnability_post_1945__deterrence_unthinkable, nuclear_armed_states, beneficiary).

% Train, plan, and maintain forces whose classical object - defeat an enemy and impose terms - has been declared unreachable. They are evaluated on readiness for a war that cannot be won and persist as custodians of a deterrent whose use would destroy what they exist to protect. Careers, budgets, and doctrines continue; the mission they were built around does not.
narrative_ontology:constraint_stakeholder(war_winnability_post_1945__deterrence_unthinkable, military_establishments, payer,
    powerful, biographical, constrained, global).

% Are not killed in a great-power war, which is the largest single benefit any population has received in the modern era. They are also the target of any retaliation, with no individual exit from hostage status and only indirect influence over the doctrine that would decide their fate. They pay in risk rather than money, and the risk is not transferable.
narrative_ontology:constraint_stakeholder(war_winnability_post_1945__deterrence_unthinkable, civilian_populations_of_nuclear_states, beneficiary,
    moderate, biographical, trapped, national).
narrative_ontology:stakeholder_secondary_role(war_winnability_post_1945__deterrence_unthinkable, civilian_populations_of_nuclear_states, payer).

% Receive the protection of another state's arsenal without owning one, and are therefore both shielded and dependent: their security is a promise the guarantor could revoke. They are consulted on doctrine only at the margin, and a war fought on their territory would destroy them regardless of who 'wins'.
narrative_ontology:constraint_stakeholder(war_winnability_post_1945__deterrence_unthinkable, nuclear_umbrella_allies, beneficiary,
    organized, generational, constrained, regional).

% Are subject to an order they did not design and cannot leave: the non-proliferation regime grants them paper rights to peaceful use while the recognized armed states keep their arsenals. They would have much to say about the hierarchy and say it in review conferences with no binding effect. They bear the fallout, the precedent, and the strategic subordination.
narrative_ontology:constraint_stakeholder(war_winnability_post_1945__deterrence_unthinkable, non_nuclear_states_outside_umbrella, excluded,
    moderate, generational, trapped, global).

% Bear the wars that the great-power peace displaced rather than abolished: Korea, Vietnam, Afghanistan, Iraq, and the proxy and surrogate conflicts that continue. The stability purchased at the core is paid for at the edge. They have no voice in the doctrine that decides where the violence relocates and no exit from the territory it relocates to.
narrative_ontology:constraint_stakeholder(war_winnability_post_1945__deterrence_unthinkable, peripheral_populations, payer,
    powerless, biographical, trapped, regional).

% Analyzes arsenals, drafts treaties, and argues about verification. It has professional stakes in the arrangement's stability but no control over arsenal decisions, and it can move between institutions, states, and academic posts. Its assessments are the main external check on the official narratives of both the unthinkability and the winnability schools.
narrative_ontology:constraint_stakeholder(war_winnability_post_1945__deterrence_unthinkable, arms_control_epistemic_community, observer,
    moderate, generational, mobile, global).

% Inherit the stockpiles, the contaminated sites, and the risk without having been party to any decision that produced them. They cannot be consulted and cannot exit, and they would bear a failure of command and control whose cause would be decades old. They appear in the reasoning of the other seats mostly as a rhetorical resource.
narrative_ontology:constraint_stakeholder(war_winnability_post_1945__deterrence_unthinkable, future_generations, excluded,
    powerless, civilizational, trapped, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(war_winnability_post_1945__deterrence_unthinkable, nuclear_armed_states).
narrative_ontology:fixing_cost_class(war_winnability_post_1945__deterrence_unthinkable, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Prevents great-power total war by making the expected outcome of any attempt worse than any political gain it could achieve: the arrangement solves the problem of two industrial states that can annihilate each other by removing the payoff to trying.
% TRANSFER_FUNCTION: Moves security toward the civilian populations of nuclear states and their allies; money and institutional authority toward military and industrial establishments; and existential risk outward and downward onto populations without arsenal control - non-nuclear states, peripheral populations, future generations.
% ABSENT_VOICES: Non-nuclear states outside the umbrella, peripheral populations, and future generations would object to being held hostage by arsenals they do not control and to bearing the wars the core's stability displaced. They are absent from the rooms where targeting doctrine is set, and the treaty review process gives them a forum without authority. The military's warfighting branch is present but its objection - that its mission has been foreclosed - is the one the doctrine cannot hear.
% DISAPPEARANCE_RATIONALE: If the unwinnability disappeared overnight, great-power war would return to the space of thinkable strategy within a single planning cycle: mobilization plans, targeting packages, and alliance commitments are all built on the premise, and withdrawing it reopens the question of victory that the order exists to keep closed. The order would reorganize around renewed competition rather than persist intact.
% FOUNDING_PROBLEM: How to conduct strategy when the absolute weapon makes the classical object - defeat the enemy and impose terms - unreachable: what is a military for when it cannot win?
% FOUNDING_PROBLEM_CORROBORATION: Attested from outside the benefiting establishments by the strategic-studies record (Brodie's absolute weapon, Schelling's bargaining analyses, the war-gaming literature) and by the historical absence of great-power war since 1945. The countervailing school disputes that the problem is still live, citing counterforce, missile defense, and nuclear-superiority arguments; the abolitionist literature disputes that the arrangement solves it at all. No party outside the benefiting set disputes the destructiveness premise itself.
narrative_ontology:disappearance_verdict(war_winnability_post_1945__deterrence_unthinkable, world_rearranges).
narrative_ontology:founding_problem_status(war_winnability_post_1945__deterrence_unthinkable, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(war_winnability_post_1945__deterrence_unthinkable, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(war_winnability_post_1945__deterrence_unthinkable, 'none', 1).
narrative_ontology:epsilon_provenance(war_winnability_post_1945__deterrence_unthinkable, 0.66, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(war_winnability_post_1945__deterrence_unthinkable_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(war_winnability_post_1945__deterrence_unthinkable, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(war_winnability_post_1945__deterrence_unthinkable_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.66: the order delivers a genuine and enormous public good while transferring resources, existential risk, and strategic subordination. Suppression is 0.68 - not because debate is repressed (it is not) but because exit from the structure is nearly impossible for states and individuals alike, and the threat backing it is absolute. Theater is 0.46 and rising: under this reading, the persistence of counterforce targeting, limited-option planning, and victory-adjacent doctrine is ritual maintenance of a foreclosed object. Accessibility collapse is high (0.82) because the reading's core claim is precisely that the alternative space is empty. Resistance is moderate (0.50) because the countervailing school, missile-defense advocacy, modernization programs, and abolitionism all push back, in opposite directions. All three temporal series share a single grid - 1945, 1955, 1965, 1975, 1990, 2005, 2015, 2025 - so no row substitutes an end-state scalar for a missing value; the arcs are Cold War accumulation, post-1990 relaxation, and contemporary re-hardening.
 *
 * PERSPECTIVAL GAP:
 *   From the agenda-setter seat the order is stewardship of an unmanageable fact and a source of leverage; from the military seat it is a career and a doctrine organized around a foreclosed object; from the civilian seat it is safety purchased with hostage status; from the periphery it is a war that never stopped, only relocated. The engine computes these per-seat divergences from power and exit; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Civilian populations and umbrella allies are declarable beneficiaries - protected, no great-power war - so they derive toward the beneficiary end. Military establishments and peripheral populations are victims - one loses its mission, the other bears displaced violence - so they derive toward the target end. Nuclear-armed states are the awkward case: they appear as beneficiaries because they set the rules and capture the leverage, but they are also the first-strike object and bear command-and-control risk, so their structural position is nearer the middle than the civilians'. No override is authored because the beneficiary declaration plus constrained exit already places them where the structure puts them.
 *
 * MANDATROPHY ANALYSIS:
 *   The arrangement's mandate - make great-power war unthinkable - may have outlived the conditions that produced it (bipolarity, huge deployed arsenals), while the machinery persists. The classification prevents two errors: reading the order as pure extraction (the war-prevention function is real and large, which is the rope component), and reading it as pure coordination (the risk, the resources, and the periphery's wars are real transfers, which is the snare component). The R5 mismatch test is the relevant check: dead founding problem plus a world that would still rearrange on disappearance is the zombie signature. Here the founding problem is live by this reading's lights, so the flag should not fire - though a sibling reading could author it differently and honestly.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_locus,
    'This constraint is one reading of kernel war_winnability_post_1945 (reading: deterrence_unthinkable). Where exactly do the sibling readings diverge structurally?',
    'Compare against the sibling constraints war_winnability_post_1945__countervailing_thinkable and war_winnability_post_1945__rhetorical_contraction: if their victim sets and epsilon differ, the disagreement is on the operational status of winnability rather than on the destructiveness premise.',
    'If the sibling readings converge on the same victim set, this reading''s claim to a distinct beneficiary/victim structure is unsupported and the family should be re-decomposed.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_locus, conceptual, 'Kernel-reading locus: operational vs. rhetorical status of winnability.').

omega_variable(
    unwinnability_natural_fact_or_maintained_order,
    'Is the unwinnability of great-power total war a natural consequence of the weapons (mountain), or an institutionalized order that coordinates and extracts (tangled rope)?',
    'Counterfactual on maintenance: if warheads existed but doctrine and establishments vanished, would unwinnability persist? If yes, the mountain core dominates; if the order''s persistence depends on active institutional reproduction, the tangled-rope reading dominates.',
    'If mountain, no party could collect from the constraint and the beneficiary declaration is a false-summit signature; if tangled rope, the extraction metrics stand as authored.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(unwinnability_natural_fact_or_maintained_order, conceptual, 'Natural fact vs. maintained order.').

omega_variable(
    victory_definition_ambiguity,
    'What counts as victory: survival of the state, damage limitation, or achievement of political objectives?',
    'Specify the criterion and re-run historical cases (Hiroshima, the Cuban missile crisis, declassified war games) against it; different criteria give different answers for the same exchange.',
    'Under a survival criterion some exchanges have a winner; under a societal-integrity criterion none do. A narrow criterion would move this reading toward countervailing_thinkable and lower epsilon.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(victory_definition_ambiguity, conceptual, 'The criterion of victory determines whether the space is empty.').

omega_variable(
    existential_risk_net_effect,
    'Does the nuclear order net-reduce great-power war more than it net-increases existential risk (accidents, false alarms, proliferation, command-and-control failure)?',
    'Compare the historical war record against quantified accident and near-miss rates (e.g. 1979 NORAD, 1983, 1995) under a common risk model.',
    'If net-increase, coordination is overwhelmed by extraction and the type shifts toward snare; if net-decrease, toward rope.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(existential_risk_net_effect, empirical, 'Net war-prevention vs. net extinction risk.').

omega_variable(
    military_establishment_net_position,
    'Do military establishments net-lose (mission incoherence) or net-gain (budgets, authority, prestige) from the nuclear order?',
    'Compare procurement and institutional growth against the formal foreclosure of war-winning doctrine over the same interval.',
    'If net-gain, the victim declaration is wrong and the establishment belongs on the beneficiary side, strengthening a false-summit reading; if net-loss, the victim declaration stands.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(military_establishment_net_position, empirical, 'Victim or beneficiary of the order.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(war_winnability_post_1945__deterrence_unthinkable, 1945, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(war__tr_t1945, war_winnability_post_1945__deterrence_unthinkable, theater_ratio, 1945, 0.18).
narrative_ontology:measurement(war__tr_t1955, war_winnability_post_1945__deterrence_unthinkable, theater_ratio, 1955, 0.28).
narrative_ontology:measurement(war__tr_t1965, war_winnability_post_1945__deterrence_unthinkable, theater_ratio, 1965, 0.36).
narrative_ontology:measurement(war__tr_t1975, war_winnability_post_1945__deterrence_unthinkable, theater_ratio, 1975, 0.4).
narrative_ontology:measurement(war__tr_t1990, war_winnability_post_1945__deterrence_unthinkable, theater_ratio, 1990, 0.34).
narrative_ontology:measurement(war__tr_t2005, war_winnability_post_1945__deterrence_unthinkable, theater_ratio, 2005, 0.38).
narrative_ontology:measurement(war__tr_t2015, war_winnability_post_1945__deterrence_unthinkable, theater_ratio, 2015, 0.43).
narrative_ontology:measurement(war__tr_t2025, war_winnability_post_1945__deterrence_unthinkable, theater_ratio, 2025, 0.46).

% Extraction over time
narrative_ontology:measurement(war__be_t1945, war_winnability_post_1945__deterrence_unthinkable, base_extractiveness, 1945, 0.42).
narrative_ontology:measurement(war__be_t1955, war_winnability_post_1945__deterrence_unthinkable, base_extractiveness, 1955, 0.56).
narrative_ontology:measurement(war__be_t1965, war_winnability_post_1945__deterrence_unthinkable, base_extractiveness, 1965, 0.7).
narrative_ontology:measurement(war__be_t1975, war_winnability_post_1945__deterrence_unthinkable, base_extractiveness, 1975, 0.67).
narrative_ontology:measurement(war__be_t1990, war_winnability_post_1945__deterrence_unthinkable, base_extractiveness, 1990, 0.55).
narrative_ontology:measurement(war__be_t2005, war_winnability_post_1945__deterrence_unthinkable, base_extractiveness, 2005, 0.58).
narrative_ontology:measurement(war__be_t2015, war_winnability_post_1945__deterrence_unthinkable, base_extractiveness, 2015, 0.63).
narrative_ontology:measurement(war__be_t2025, war_winnability_post_1945__deterrence_unthinkable, base_extractiveness, 2025, 0.66).

% Suppression requirement over time
narrative_ontology:measurement(war__su_t1945, war_winnability_post_1945__deterrence_unthinkable, suppression_requirement, 1945, 0.3).
narrative_ontology:measurement(war__su_t1955, war_winnability_post_1945__deterrence_unthinkable, suppression_requirement, 1955, 0.55).
narrative_ontology:measurement(war__su_t1965, war_winnability_post_1945__deterrence_unthinkable, suppression_requirement, 1965, 0.72).
narrative_ontology:measurement(war__su_t1975, war_winnability_post_1945__deterrence_unthinkable, suppression_requirement, 1975, 0.7).
narrative_ontology:measurement(war__su_t1990, war_winnability_post_1945__deterrence_unthinkable, suppression_requirement, 1990, 0.48).
narrative_ontology:measurement(war__su_t2005, war_winnability_post_1945__deterrence_unthinkable, suppression_requirement, 2005, 0.54).
narrative_ontology:measurement(war__su_t2015, war_winnability_post_1945__deterrence_unthinkable, suppression_requirement, 2015, 0.62).
narrative_ontology:measurement(war__su_t2025, war_winnability_post_1945__deterrence_unthinkable, suppression_requirement, 2025, 0.68).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(war_winnability_post_1945__deterrence_unthinkable, enforcement_mechanism).
narrative_ontology:affects_constraint(war_winnability_post_1945__deterrence_unthinkable, war_winnability_post_1945__countervailing_thinkable).
narrative_ontology:affects_constraint(war_winnability_post_1945__deterrence_unthinkable, war_winnability_post_1945__rhetorical_contraction).

% DUAL FORMULATION NOTE:
% Constraint family war_winnability_post_1945. The three readings share the destructiveness premise and differ on the operational status of winnability: this reading holds it fully foreclosed (operational contraction), countervailing_thinkable holds it partially retained (counterforce and limited victory), rhetorical_contraction holds it foreclosed in speech but not in plan. Each reading carries its own epsilon, its own victim set, and its own claimed type; they are linked rather than merged because their epsilon values differ under a fixed referent.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

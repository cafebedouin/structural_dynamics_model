% ============================================================================
% CONSTRAINT STORY: total_war_possibility_space__deterrence_equilibrium_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_total_war_possibility_space__deterrence_equilibrium_reading, []).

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
    constraint_indexing:directionality_override/3,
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
    narrative_ontology:cs_created_at/2,
    narrative_ontology:epsilon_provenance/5,
    narrative_ontology:human_readable/2,
    narrative_ontology:topic_domain/2.

/* ==========================================================================
   1. NARRATIVE CONTEXT
   ========================================================================== */

/**
 * CONSTRAINT IDENTIFICATION
 *   constraint_id: total_war_possibility_space__deterrence_equilibrium_reading
 *   human_readable: Mutual Vulnerability Deterrence Equilibrium
 *   domain: international relations / strategic studies
 *
 * SUMMARY:
 *   This constraint is the deterrence_equilibrium_reading of the total-war
 *   possibility space: total war remains strategically reachable, and it is
 *   deterred because mutual vulnerability makes the expected cost of
 *   initiation exceed any plausible gain. On this reading the post-1945
 *   absence of great-power war is an equilibrium maintained by capability and
 *   credible resolve, not a normative prohibition and not a contraction of
 *   what can be thought. The reading predicts the apparatus it generates:
 *   doctrine development continues, counterforce targeting persists, and
 *   escalation ladders remain theorized, because a threat that cannot be
 *   executed is not a deterrent. The same structure that coordinates
 *   restraint also extracts: it holds civilian populations as target sets,
 *   converts public money into permanent armament, disciplines non-nuclear
 *   states, and displaces the great-power violence it suppresses onto
 *   peripheral theaters. Beneficiaries and payers are declared in
 *   base_properties; the engine computes each seat's classification from that
 *   structural data rather than from this prose.
 *
 * KEY AGENTS:
 *   - nuclear_armed_states: agenda setter and primary beneficiary (institutional, constrained) - sets posture, collects the security and status dividend, and is itself the target set
 *   - defense_industrial_base: beneficiary (organized, constrained) - receives the procurement flow
 *   - allied_states_under_security_umbrella: beneficiary (organized, constrained) - buys protection with dependence and hosting
 *   - civilian_populations_in_nuclear_armed_states: payer (powerless, trapped) - hostage and fiscal bearer
 *   - coerced_non_nuclear_states: payer (moderate, constrained) - objects of nuclear pressure
 *   - peripheral_conflict_populations: payer (powerless, trapped) - absorb the displaced violence
 *   - disarmament_coalitions: excluded (organized, constrained) - have the argument but not the decision rights
 *   - strategic_studies_analysts: observer (analytical, analytical) - model the escalation ladder they help legitimize
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(total_war_possibility_space__deterrence_equilibrium_reading, 0.62).
domain_priors:suppression_score(total_war_possibility_space__deterrence_equilibrium_reading, 0.65).
domain_priors:theater_ratio(total_war_possibility_space__deterrence_equilibrium_reading, 0.48).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(total_war_possibility_space__deterrence_equilibrium_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(total_war_possibility_space__deterrence_equilibrium_reading, suppression_requirement, 0.65).
narrative_ontology:constraint_metric(total_war_possibility_space__deterrence_equilibrium_reading, theater_ratio, 0.48).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(total_war_possibility_space__deterrence_equilibrium_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(total_war_possibility_space__deterrence_equilibrium_reading, resistance, 0.42).

% --- Constraint claim ---
narrative_ontology:constraint_claim(total_war_possibility_space__deterrence_equilibrium_reading, tangled_rope).
narrative_ontology:human_readable(total_war_possibility_space__deterrence_equilibrium_reading, "Mutual Vulnerability Deterrence Equilibrium").
narrative_ontology:topic_domain(total_war_possibility_space__deterrence_equilibrium_reading, "international relations / strategic studies").

domain_priors:requires_active_enforcement(total_war_possibility_space__deterrence_equilibrium_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(total_war_possibility_space__deterrence_equilibrium_reading, 'b55fc1e1-8308-4665-b77a-e69379489f05').
narrative_ontology:cs_kernel_codification('b55fc1e1-8308-4665-b77a-e69379489f05', distributed).
narrative_ontology:cs_authority_grounding('b55fc1e1-8308-4665-b77a-e69379489f05', expertise).
narrative_ontology:cs_interpretation_layer_present('b55fc1e1-8308-4665-b77a-e69379489f05').
narrative_ontology:cs_reading_relation('b55fc1e1-8308-4665-b77a-e69379489f05', total_war_possibility_space__nuclear_taboo_reading, influences).
narrative_ontology:cs_reading_relation('b55fc1e1-8308-4665-b77a-e69379489f05', total_war_possibility_space__space_contraction_reading, forecloses).
narrative_ontology:cs_axiom('b55fc1e1-8308-4665-b77a-e69379489f05', foundational, mutual_vulnerability_restrains_great_power_war).
narrative_ontology:cs_axiom_status(mutual_vulnerability_restrains_great_power_war, holdable).
narrative_ontology:cs_axiom_grounding('b55fc1e1-8308-4665-b77a-e69379489f05', mutual_vulnerability_restrains_great_power_war, empirically_contingent).
narrative_ontology:cs_axiom('b55fc1e1-8308-4665-b77a-e69379489f05', secondary, credible_deterrence_requires_executable_warfighting_options).
narrative_ontology:cs_axiom_status(credible_deterrence_requires_executable_warfighting_options, holdable).
narrative_ontology:cs_axiom_grounding('b55fc1e1-8308-4665-b77a-e69379489f05', credible_deterrence_requires_executable_warfighting_options, instrumental).
narrative_ontology:cs_axiom('b55fc1e1-8308-4665-b77a-e69379489f05', secondary, massive_retaliation_posture_alone_suffices).
narrative_ontology:cs_axiom_status(massive_retaliation_posture_alone_suffices, overridden).
narrative_ontology:cs_axiom_grounding('b55fc1e1-8308-4665-b77a-e69379489f05', massive_retaliation_posture_alone_suffices, instrumental).
narrative_ontology:cs_created_at('b55fc1e1-8308-4665-b77a-e69379489f05', '').
narrative_ontology:cs_kernel_id(total_war_possibility_space__deterrence_equilibrium_reading, total_war_possibility_space).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(total_war_possibility_space__deterrence_equilibrium_reading, nuclear_armed_states).
narrative_ontology:constraint_beneficiary(total_war_possibility_space__deterrence_equilibrium_reading, defense_industrial_base).
narrative_ontology:constraint_beneficiary(total_war_possibility_space__deterrence_equilibrium_reading, allied_states_under_security_umbrella).
narrative_ontology:constraint_victim(total_war_possibility_space__deterrence_equilibrium_reading, civilian_populations_in_nuclear_armed_states).
narrative_ontology:constraint_victim(total_war_possibility_space__deterrence_equilibrium_reading, coerced_non_nuclear_states).
narrative_ontology:constraint_victim(total_war_possibility_space__deterrence_equilibrium_reading, peripheral_conflict_populations).
narrative_ontology:constraint_vindicates(total_war_possibility_space__deterrence_equilibrium_reading, deterrence_theory).
narrative_ontology:constraint_vindicates(total_war_possibility_space__deterrence_equilibrium_reading, mutual_assured_destruction).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Sets alert levels, targeting plans, and force posture, and decides whether to modernize, negotiate reductions, or expand. Receives the security dividend of the arrangement and the diplomatic leverage that comes with fielding it, while its own cities sit inside the target sets of its rivals. Exit is constrained: unilateral disarmament would be read as weakness by rivals and by its own allies, and the state apparatus has no credible path back to a pre-nuclear posture.
narrative_ontology:constraint_stakeholder(total_war_possibility_space__deterrence_equilibrium_reading, nuclear_armed_states, agenda_setter,
    institutional, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(total_war_possibility_space__deterrence_equilibrium_reading, nuclear_armed_states, beneficiary).

% Builds and maintains warheads, delivery systems, and command infrastructure under state contracts. Receives a stable flow of public money that continues whichever strategic doctrine is in fashion, and its engineering and political capacity is one reason modernization programs are hard to cancel.
narrative_ontology:constraint_stakeholder(total_war_possibility_space__deterrence_equilibrium_reading, defense_industrial_base, beneficiary,
    organized, generational, constrained, national).

% Receives protection without owning the weapons, at the price of depending on the protector's decisions in a crisis. Its territory often hosts the forces and command nodes that would make it a target in a war it does not control, and the option of building an independent arsenal is kept costly by the same order that shelters it.
narrative_ontology:constraint_stakeholder(total_war_possibility_space__deterrence_equilibrium_reading, allied_states_under_security_umbrella, beneficiary,
    organized, generational, constrained, regional).

% Lives inside the target set. Pays the fiscal cost of the arsenal, bears the consequences of any failure of command and control, and has no exit from the geography that would be struck. Its voice in the posture that both protects and endangers it is indirect at best.
narrative_ontology:constraint_stakeholder(total_war_possibility_space__deterrence_equilibrium_reading, civilian_populations_in_nuclear_armed_states, payer,
    powerless, biographical, trapped, national).

% Faces nuclear-armed pressure in diplomacy and war, and is threatened with sanctions or strikes if it pursues the capability itself. The order that protects some states from invasion makes others objects of coercion; its options are to align with a protector, accept the pressure, or attempt acquisition and be punished.
narrative_ontology:constraint_stakeholder(total_war_possibility_space__deterrence_equilibrium_reading, coerced_non_nuclear_states, payer,
    moderate, generational, constrained, global).

% Lives where the wars that great powers cannot fight directly are fought by proxies and clients. The violence the central equilibrium suppresses is displaced onto this ground rather than eliminated, and the people here have no seat where the equilibrium is maintained.
narrative_ontology:constraint_stakeholder(total_war_possibility_space__deterrence_equilibrium_reading, peripheral_conflict_populations, payer,
    powerless, biographical, trapped, regional).

% Non-nuclear states, humanitarian organizations, and survivor communities argue that the arrangement's risks and costs are borne by people who never consented to it. They can speak at review conferences and in courts, but they cannot change posture or targeting, and their strongest arguments are addressed to the states that benefit.
narrative_ontology:constraint_stakeholder(total_war_possibility_space__deterrence_equilibrium_reading, disarmament_coalitions, excluded,
    organized, generational, constrained, global).

% Models escalation ladders, builds wargames, and interprets crises. Neither sets posture nor bears its risks directly, and the work is funded partly by the establishments it analyzes, which shapes which questions get asked.
narrative_ontology:constraint_stakeholder(total_war_possibility_space__deterrence_equilibrium_reading, strategic_studies_analysts, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(total_war_possibility_space__deterrence_equilibrium_reading, nuclear_armed_states).
narrative_ontology:fixing_cost_class(total_war_possibility_space__deterrence_equilibrium_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Sustains a stable expectation of restraint among great powers: it makes the expected cost of total war exceed any plausible gain, provides crisis signals and predictable limits on what each side will do, and underwrites the security guarantees that hold the alliance order together.
% TRANSFER_FUNCTION: Moves public money to military establishments; moves risk from decision-makers onto civilian populations; moves sovereignty from protected allies to protectors; and displaces great-power violence onto peripheral theaters.
% ABSENT_VOICES: The populations that would be annihilated in a nuclear war, the non-nuclear states that bear coercion, and the disarmament coalitions would object to the scale and permanence of the arrangement, but they hold no decision rights over posture or targeting. Survivor communities and test-site populations carry costs the planning documents do not record.
% DISAPPEARANCE_RATIONALE: If the equilibrium vanished overnight, the alliance system would lose its guarantee, conventionally powerful states would reopen the question of great-power war, and the doctrinal and industrial apparatus built around the arsenal would reorganize around other threats. Whether the result would be more or less war is precisely what the disputing readings disagree about.
% FOUNDING_PROBLEM: How to prevent great-power total war in a system of sovereign states that command industrialized destructive power.
% FOUNDING_PROBLEM_CORROBORATION: Historians and archival researchers outside the strategic establishment corroborate both the depth of past near-misses (the Cuban Missile Crisis, the 1983 warning-system incident) and the absence of great-power war since 1945; they dispute whether deterrence or other factors deserve the credit. The humanitarian disarmament coalition disputes the claim that the problem is solved rather than merely managed.
narrative_ontology:disappearance_verdict(total_war_possibility_space__deterrence_equilibrium_reading, world_rearranges).
narrative_ontology:founding_problem_status(total_war_possibility_space__deterrence_equilibrium_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(total_war_possibility_space__deterrence_equilibrium_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(total_war_possibility_space__deterrence_equilibrium_reading, 'none', 1).
narrative_ontology:epsilon_provenance(total_war_possibility_space__deterrence_equilibrium_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(total_war_possibility_space__deterrence_equilibrium_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(total_war_possibility_space__deterrence_equilibrium_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(total_war_possibility_space__deterrence_equilibrium_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is substantial (0.62) but not maximal: the arrangement delivers a real and enormous coordination benefit, and much of what it moves is risk rather than wealth. Suppression is higher (0.65) because exits are structurally closed - populations cannot leave the target set, non-nuclear states that seek the weapon are punished, and disarmament is procedurally blocked rather than merely unattractive. Theater is moderate and rising (0.48): warhead numbers, counterforce plans, and escalation-ladder documents have grown well beyond what assured retaliation requires, and much of the doctrinal apparatus is credibility signaling addressed to rivals and domestic audiences. Accessibility collapse is 0.55 because treaty-based and unilateral alternatives have existed and were partly used, so alternatives are constrained rather than annihilated. Resistance is 0.42: real opposition from non-nuclear states and disarmament coalitions, but no leverage over posture. All three time series run on one shared grid (1945, 1952, 1962, 1969, 1983, 1991, 2002, 2025) so no metric is silently backfilled at a time point where it was not assessed; the 1983 peak tracks the war-fighting buildup and the Able Archer episode, and the 1991 dip tracks treaty reductions and the end of bipolar competition.
 *
 * PERSPECTIVAL GAP:
 *   The agenda-setter seat and the payer seats should compute differently from the same structural facts. From the nuclear-armed state's position the arrangement is a working coordination mechanism it maintains at cost; from a target population's position the same arrangement is an irreversible exposure with no exit; from a non-nuclear state's position it is a hierarchy that offers protection to some and coercion to others; from the disarmament coalition's position it is an arrangement that refuses to hear its own objectors. The claimed type is the author's structural judgment; the metrics are authored independently and the engine decides each seat.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: the nuclear-armed states collect security, status, and leverage; the defense industrial base collects the procurement flow; allied states collect protection. Victims: civilian populations in nuclear-armed states are the target set and the fiscal bearer; coerced non-nuclear states are the objects of nuclear pressure; peripheral conflict populations absorb the displaced war. The derivation from beneficiary/victim declarations plus exit options is mostly right, with one override: the institutional seat is set at d = 0.35 instead of near the beneficiary end, because the nuclear-armed state is simultaneously the arrangement's principal collector and its principal hostage - it is constrained rather than mobile, and its own cities are inside the target set. Exit modulation: trapped populations sit nearer the target end than their power alone would imply; allied states sit nearer the beneficiary end because their alternative of independent arsenals is deliberately kept costly.
 *
 * MANDATROPHY ANALYSIS:
 *   The reading holds that the mandate is live: the founding problem - great-power total war - has not disappeared, and the arrangement's core function still operates, which is why founding_problem_status is live and disappearance_verdict is world_rearranges; the mismatch consumer reads that pair as no capture or zombie flag. The narrower mandatrophic question is whether the war-fighting, counterforce, and modernization apparatus has outlived the deterrent function it claims to serve. That question is kept open in the arsenal-scale omega rather than resolved by fiat, because resolving it would require declassified force-sizing data that the arrangement's own secrecy regime withholds.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_commitment,
    'Does post-1945 restraint come from mutual vulnerability and cost-benefit calculation (this reading), from a constructed normative taboo, or from a contraction of the strategically thinkable space?',
    'Comparative historical and experimental evidence: elite decision records, crisis behavior, survey evidence on acceptability of use, and cases where capability and norm diverge.',
    'If a sibling reading explains most of the variance, this reading''s beneficiary/victim structure and its war-fighting predictions are wrong about the mechanism, and the extraction this story attributes to the equilibrium would need to be re-attributed.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(kernel_reading_commitment, conceptual, 'Kernel-level under-determination: which reading of total_war_possibility_space is correct. This constraint instantiates the deterrence_equilibrium_reading; sibling readings would change the causal mechanism and the beneficiary structure.').

omega_variable(
    long_peace_attribution,
    'Is the absence of great-power war since 1945 caused by nuclear deterrence, or overdetermined by bipolarity, economic interdependence, satisfaction with the status quo, or luck?',
    'Counterfactual analysis of near-misses (Cuban Missile Crisis, Able Archer, the 1983 warning incident) and comparison with other great-power rivalries; process tracing of decisions where nuclear risk was a stated constraint.',
    'Weak attribution would lower the coordination value of the arrangement and raise its computed extraction, pushing seat classifications toward the extraction end; strong attribution would support the claimed tangled-rope structure.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(long_peace_attribution, empirical, 'Whether nuclear deterrence is the cause of the long peace.').

omega_variable(
    counterforce_credibility_stability_tradeoff,
    'Does counterforce targeting and war-fighting investment strengthen deterrence by making threats credible, or erode it by creating incentives to strike first in a crisis?',
    'Crisis simulation and archival study of launch incentives; comparison of doctrinal postures across states; analysis of command-and-control vulnerability under modern precision and cyber capabilities.',
    'If counterforce undermines stability, a large share of the theater ratio is extraction rather than coordination, and the defense-industrial and command seats are beneficiaries of a self-defeating posture.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(counterforce_credibility_stability_tradeoff, empirical, 'Whether war-fighting posture is credible deterrence or destabilizing investment.').

omega_variable(
    arsenal_scale_capture,
    'How much of the arsenal''s size and modernization is explained by security requirements rather than by bureaucratic, industrial, and status capture?',
    'Declassified force-sizing studies; comparison of planned force levels with stated targeting requirements; procurement histories showing programs that survived the strategic rationale that justified them.',
    'High capture would move the arrangement toward pure extraction for the payer seats and would justify naming the defense industrial base rather than the state as the primary gain receiver.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(arsenal_scale_capture, empirical, 'Whether the arsenal''s scale tracks security need or institutional capture.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(total_war_possibility_space__deterrence_equilibrium_reading, 1945, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(tota_tr_t1945, total_war_possibility_space__deterrence_equilibrium_reading, theater_ratio, 1945, 0.12).
narrative_ontology:measurement(tota_tr_t1952, total_war_possibility_space__deterrence_equilibrium_reading, theater_ratio, 1952, 0.22).
narrative_ontology:measurement(tota_tr_t1962, total_war_possibility_space__deterrence_equilibrium_reading, theater_ratio, 1962, 0.18).
narrative_ontology:measurement(tota_tr_t1969, total_war_possibility_space__deterrence_equilibrium_reading, theater_ratio, 1969, 0.3).
narrative_ontology:measurement(tota_tr_t1983, total_war_possibility_space__deterrence_equilibrium_reading, theater_ratio, 1983, 0.45).
narrative_ontology:measurement(tota_tr_t1991, total_war_possibility_space__deterrence_equilibrium_reading, theater_ratio, 1991, 0.38).
narrative_ontology:measurement(tota_tr_t2002, total_war_possibility_space__deterrence_equilibrium_reading, theater_ratio, 2002, 0.5).
narrative_ontology:measurement(tota_tr_t2025, total_war_possibility_space__deterrence_equilibrium_reading, theater_ratio, 2025, 0.48).

% Extraction over time
narrative_ontology:measurement(tota_be_t1945, total_war_possibility_space__deterrence_equilibrium_reading, base_extractiveness, 1945, 0.4).
narrative_ontology:measurement(tota_be_t1952, total_war_possibility_space__deterrence_equilibrium_reading, base_extractiveness, 1952, 0.48).
narrative_ontology:measurement(tota_be_t1962, total_war_possibility_space__deterrence_equilibrium_reading, base_extractiveness, 1962, 0.57).
narrative_ontology:measurement(tota_be_t1969, total_war_possibility_space__deterrence_equilibrium_reading, base_extractiveness, 1969, 0.58).
narrative_ontology:measurement(tota_be_t1983, total_war_possibility_space__deterrence_equilibrium_reading, base_extractiveness, 1983, 0.64).
narrative_ontology:measurement(tota_be_t1991, total_war_possibility_space__deterrence_equilibrium_reading, base_extractiveness, 1991, 0.54).
narrative_ontology:measurement(tota_be_t2002, total_war_possibility_space__deterrence_equilibrium_reading, base_extractiveness, 2002, 0.58).
narrative_ontology:measurement(tota_be_t2025, total_war_possibility_space__deterrence_equilibrium_reading, base_extractiveness, 2025, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(tota_su_t1945, total_war_possibility_space__deterrence_equilibrium_reading, suppression_requirement, 1945, 0.35).
narrative_ontology:measurement(tota_su_t1952, total_war_possibility_space__deterrence_equilibrium_reading, suppression_requirement, 1952, 0.48).
narrative_ontology:measurement(tota_su_t1962, total_war_possibility_space__deterrence_equilibrium_reading, suppression_requirement, 1962, 0.58).
narrative_ontology:measurement(tota_su_t1969, total_war_possibility_space__deterrence_equilibrium_reading, suppression_requirement, 1969, 0.66).
narrative_ontology:measurement(tota_su_t1983, total_war_possibility_space__deterrence_equilibrium_reading, suppression_requirement, 1983, 0.76).
narrative_ontology:measurement(tota_su_t1991, total_war_possibility_space__deterrence_equilibrium_reading, suppression_requirement, 1991, 0.58).
narrative_ontology:measurement(tota_su_t2002, total_war_possibility_space__deterrence_equilibrium_reading, suppression_requirement, 2002, 0.62).
narrative_ontology:measurement(tota_su_t2025, total_war_possibility_space__deterrence_equilibrium_reading, suppression_requirement, 2025, 0.65).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(total_war_possibility_space__deterrence_equilibrium_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(total_war_possibility_space__deterrence_equilibrium_reading, total_war_possibility_space__nuclear_taboo_reading).
narrative_ontology:affects_constraint(total_war_possibility_space__deterrence_equilibrium_reading, total_war_possibility_space__space_contraction_reading).

% DUAL FORMULATION NOTE:
% This constraint is one of three readings of the kernel total_war_possibility_space. The deterrence_equilibrium_reading treats restraint as cost-benefit calculation under mutual vulnerability; the nuclear_taboo_reading treats it as a constructed normative prohibition; the space_contraction_reading treats total war as removed from the strategically thinkable. The readings share a referent - the post-1945 strategic order - but differ in mechanism, so they are separate constraints rather than one constraint with a measurement parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(total_war_possibility_space__deterrence_equilibrium_reading, institutional, 0.35).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

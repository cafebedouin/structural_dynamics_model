% ============================================================================
% CONSTRAINT STORY: total_war_reachability_boundary__dropping_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-25
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_total_war_reachability_boundary__dropping_reading, []).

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
 *   constraint_id: total_war_reachability_boundary__dropping_reading
 *   human_readable: Nuclear Non-Use Equilibrium and the Residual Reachability of Total War
 *   domain: international relations/strategic studies/nuclear deterrence
 *
 * SUMMARY:
 *   This story is the dropping reading of the total-war reachability
 *   boundary. After 1945 the probability of general war between the major
 *   powers fell sharply, but it did not reach zero: the boundary is a
 *   probabilistic drop sustained by mutual expectations, not a physical
 *   impossibility. Deterrence is therefore a coordination equilibrium rather
 *   than an unchangeable limit. States coordinate on non-use, maintain the
 *   equilibrium through command-and-control, alliances, verification, and
 *   signaling, and face defection risk from escalation, accident, or
 *   misperception. The constraint is the standing nuclear order. Its
 *   extraction is real: the equilibrium transfers existential risk onto
 *   populations inside targeting sets and onto communities downwind of
 *   testing and production, while delivering security leverage to armed
 *   states, shelter to allies, and procurement revenue to the industrial
 *   base. The authored claim is tangled_rope: a genuine coordination function
 *   (non-use and crisis management) coexists with asymmetric risk
 *   distribution, and the equilibrium requires active enforcement to hold.
 *   Metrics are authored independently of the claim.
 *
 * KEY AGENTS:
 *   - nuclear_armed_states: Primary beneficiary and agenda setter (institutional/constrained) - holds the arsenals and sets posture
 *   - strategic_command_apparatus: Agenda setter (organized/constrained) - administers the launch chain and lives inside the target set
 *   - extended_deterrence_allies: Beneficiary and secondary payer (organized/constrained) - sheltered but targetable
 *   - nuclear_modernization_contractors: Beneficiary (powerful/mobile) - captures procurement revenue
 *   - populations_under_nuclear_threat: Primary target (powerless/trapped) - bears the risk without voice
 *   - nuclear_test_downwind_communities: Target (powerless/trapped) - bears realized harm
 *   - non_nuclear_states: Excluded (moderate/constrained) - subject to the equilibrium without setting it
 *   - strategic_stability_analysts: Analytical observer (analytical/analytical) - studies the equilibrium without setting or bearing it
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(total_war_reachability_boundary__dropping_reading, 0.6).
domain_priors:suppression_score(total_war_reachability_boundary__dropping_reading, 0.58).
domain_priors:theater_ratio(total_war_reachability_boundary__dropping_reading, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(total_war_reachability_boundary__dropping_reading, extractiveness, 0.6).
narrative_ontology:constraint_metric(total_war_reachability_boundary__dropping_reading, suppression_requirement, 0.58).
narrative_ontology:constraint_metric(total_war_reachability_boundary__dropping_reading, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(total_war_reachability_boundary__dropping_reading, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(total_war_reachability_boundary__dropping_reading, resistance, 0.35).

% --- Constraint claim ---
narrative_ontology:constraint_claim(total_war_reachability_boundary__dropping_reading, tangled_rope).
narrative_ontology:human_readable(total_war_reachability_boundary__dropping_reading, "Nuclear Non-Use Equilibrium and the Residual Reachability of Total War").
narrative_ontology:topic_domain(total_war_reachability_boundary__dropping_reading, "international relations/strategic studies/nuclear deterrence").

domain_priors:requires_active_enforcement(total_war_reachability_boundary__dropping_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(total_war_reachability_boundary__dropping_reading, 'f7577933-86ff-416a-83f0-1c9ad0553061').
narrative_ontology:cs_kernel_codification('f7577933-86ff-416a-83f0-1c9ad0553061', distributed).
narrative_ontology:cs_authority_grounding('f7577933-86ff-416a-83f0-1c9ad0553061', practice).
narrative_ontology:cs_interpretation_layer_present('f7577933-86ff-416a-83f0-1c9ad0553061').
narrative_ontology:cs_reading_relation('f7577933-86ff-416a-83f0-1c9ad0553061', total_war_reachability_boundary__contraction_reading, influences).
narrative_ontology:cs_reading_relation('f7577933-86ff-416a-83f0-1c9ad0553061', total_war_reachability_boundary__contingent_reachability_reading, coexists_with).
narrative_ontology:cs_axiom('f7577933-86ff-416a-83f0-1c9ad0553061', foundational, probability_drop_without_reachability_elimination).
narrative_ontology:cs_axiom_status(probability_drop_without_reachability_elimination, holdable).
narrative_ontology:cs_axiom_grounding('f7577933-86ff-416a-83f0-1c9ad0553061', probability_drop_without_reachability_elimination, empirically_contingent).
narrative_ontology:cs_axiom('f7577933-86ff-416a-83f0-1c9ad0553061', foundational, deterrence_as_coordination_equilibrium).
narrative_ontology:cs_axiom_status(deterrence_as_coordination_equilibrium, holdable).
narrative_ontology:cs_axiom_grounding('f7577933-86ff-416a-83f0-1c9ad0553061', deterrence_as_coordination_equilibrium, conventional).
narrative_ontology:cs_reference_frame('f7577933-86ff-416a-83f0-1c9ad0553061', coordination_equilibrium_boundary).
narrative_ontology:cs_drift_state('f7577933-86ff-416a-83f0-1c9ad0553061', contemporary_proliferation_and_emerging_technology_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('f7577933-86ff-416a-83f0-1c9ad0553061', '').
narrative_ontology:cs_kernel_id(total_war_reachability_boundary__dropping_reading, total_war_reachability_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(total_war_reachability_boundary__dropping_reading, nuclear_armed_states).
narrative_ontology:constraint_beneficiary(total_war_reachability_boundary__dropping_reading, extended_deterrence_allies).
narrative_ontology:constraint_beneficiary(total_war_reachability_boundary__dropping_reading, nuclear_modernization_contractors).
narrative_ontology:constraint_victim(total_war_reachability_boundary__dropping_reading, populations_under_nuclear_threat).
narrative_ontology:constraint_victim(total_war_reachability_boundary__dropping_reading, nuclear_test_downwind_communities).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(total_war_reachability_boundary__dropping_reading, extended_deterrence_allies).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hold the arsenals and set declaratory policy, alert levels, and modernization plans. They gain security leverage and standing inside the equilibrium, while physical risk is distributed across the populations inside targeting sets. Leaving the arrangement would mean giving up a central instrument of security and status; defecting from it would invite retaliation.
narrative_ontology:constraint_stakeholder(total_war_reachability_boundary__dropping_reading, nuclear_armed_states, agenda_setter,
    institutional, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(total_war_reachability_boundary__dropping_reading, nuclear_armed_states, beneficiary).

% Runs the launch chain: alert crews, early-warning sensors, and command-and-control. Its members make retaliation credible by being able to act under attack, and their readiness is judged in exercises rather than in use. They are bound by clearance, oath, and career structures; exit is possible but costly, and they live inside the target set as well.
narrative_ontology:constraint_stakeholder(total_war_reachability_boundary__dropping_reading, strategic_command_apparatus, agenda_setter,
    organized, generational, constrained, global).

% Shelter under another state's arsenal. They gain security without building their own weapons, but depend on a credibility they do not control and host facilities that would be targets in a war they would not decide. Exit would mean acquiring independent arsenals or accepting a different dependence.
narrative_ontology:constraint_stakeholder(total_war_reachability_boundary__dropping_reading, extended_deterrence_allies, beneficiary,
    organized, generational, constrained, regional).
narrative_ontology:stakeholder_secondary_role(total_war_reachability_boundary__dropping_reading, extended_deterrence_allies, payer).

% Build delivery systems, warheads, and command infrastructure under long-running programs. Modernization budgets flow to them as the equilibrium is maintained. Their options are commercial: they can move to other defense work if a program ends.
narrative_ontology:constraint_stakeholder(total_war_reachability_boundary__dropping_reading, nuclear_modernization_contractors, beneficiary,
    powerful, generational, mobile, national).

% Live inside the targeting sets of multiple states. They have no voice in posture decisions and no way to leave the geography of the risk; their exposure is what makes the retaliatory threat meaningful. What they bear is the possibility of annihilation in a war they did not choose.
narrative_ontology:constraint_stakeholder(total_war_reachability_boundary__dropping_reading, populations_under_nuclear_threat, payer,
    powerless, biographical, trapped, global).

% Bear the realized harm of arsenal maintenance: fallout from atmospheric testing, contamination from production sites, elevated cancers and displacement. They were not consulted when tests were scheduled and have little leverage over cleanup or compensation, though some have won legal settlements.
narrative_ontology:constraint_stakeholder(total_war_reachability_boundary__dropping_reading, nuclear_test_downwind_communities, payer,
    powerless, biographical, trapped, local).

% Would object that the equilibrium is maintained over their heads without their consent. They are in the room only as spectators or treaty parties; their security depends on a balance they do not set. Some pursue prohibition treaties, most accept the arrangement as the least-bad available option.
narrative_ontology:constraint_stakeholder(total_war_reachability_boundary__dropping_reading, non_nuclear_states, excluded,
    moderate, generational, constrained, global).

% Study whether the equilibrium is stable: models of crisis escalation, treaty verification, and assessment of posture changes. They neither set posture nor bear the physical risk disproportionately; their standing depends on getting the analysis right.
narrative_ontology:constraint_stakeholder(total_war_reachability_boundary__dropping_reading, strategic_stability_analysts, observer,
    analytical, biographical, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(total_war_reachability_boundary__dropping_reading, nuclear_armed_states).
narrative_ontology:fixing_cost_class(total_war_reachability_boundary__dropping_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Sustains mutual restraint from first use among armed states: each party's expectation of retaliation makes non-use the jointly preferred outcome, and shared command, communication, and verification arrangements coordinate crisis behavior so disputes stay bounded.
% TRANSFER_FUNCTION: Moves risk and security: existential danger borne by populations in target sets is converted into security leverage held by armed states and their allies, and into procurement revenue for the industrial base; decision authority over use sits with a small command set.
% ABSENT_VOICES: Populations in target sets, downwind communities, and non-nuclear states would object that the equilibrium is maintained over their heads; they sit outside the room where posture is decided. Future generations have no seat at all.
% DISAPPEARANCE_RATIONALE: If the equilibrium and the boundary vanished overnight, alliance commitments, force postures, and the non-use norm would reorganize within months; the populations now inside targeting sets would face a different risk profile. Whether the rearrangement would be safer is not settled by the story.
% FOUNDING_PROBLEM: The entry into the nuclear age made annihilation in a single exchange possible. The founding problem was how to pursue political aims between armed states without a general war that could destroy both.
% FOUNDING_PROBLEM_CORROBORATION: Independent historians and declassified crisis records attest that the problem remains live: the 1962, 1973, 1983, and 1995 incidents, ongoing modernization programs, and the proliferation record. No party outside the benefiting states attests that the founding problem is dead.
narrative_ontology:disappearance_verdict(total_war_reachability_boundary__dropping_reading, world_rearranges).
narrative_ontology:founding_problem_status(total_war_reachability_boundary__dropping_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(total_war_reachability_boundary__dropping_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(total_war_reachability_boundary__dropping_reading, 'none', 1).
narrative_ontology:epsilon_provenance(total_war_reachability_boundary__dropping_reading, 0.6, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(total_war_reachability_boundary__dropping_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(total_war_reachability_boundary__dropping_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(total_war_reachability_boundary__dropping_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.60: the arrangement delivers security to states while concentrating physical risk on populations that do not decide posture. Suppression is 0.58: exit from the geography of the risk is effectively unavailable to the exposed populations, and alternatives such as disarmament are institutionally weak. Theater ratio is 0.40: signaling, exercises, and posture displays are genuine parts of the mechanism, but they coexist with a functioning command-and-control system rather than replacing it. Accessibility collapse is 0.60: alternatives to deterrence are imaginable and argued for, but none is institutionalized. Resistance is 0.35: prohibition movements and disarmament advocacy exist without threatening the equilibrium. Temporal series share one grid (1945-2025, ten points). Extractiveness oscillates rather than drifting monotonically: cold-war peaks around 1962 and 1983, a post-1991 dip, and a second-nuclear-age rise. The oscillation tracks crisis exposure and arms-control cycles; it is not itself an extraction mechanism, though each crisis has ratcheted modernization. Theater ratio stays below 0.5, so no metric-substitution signal is authored.
 *
 * PERSPECTIVAL GAP:
 *   The seats should compute differently. From nuclear_armed_states the arrangement is a security guarantee that has held for decades; from populations_under_nuclear_threat the same arrangement is an imposed existential risk with no exit; from nuclear_test_downwind_communities the risk has already materialized as harm. Extended deterrence allies sit between: sheltered but targetable and dependent on a credibility they do not control. The story does not adjudicate these perspectives; the engine computes them from power and exit options.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are declared where the arrangement genuinely subsidizes an agent: armed states (security and standing), allies (shelter without an independent arsenal), and modernization contractors (sustained budgets). Victims are declared where the arrangement imposes costs without voice: populations inside targeting sets and downwind communities. The command apparatus is an agenda setter that is also inside the target set, so its seat is mixed rather than cleanly beneficiary. Excluded states and observer analysts are declared for completeness, not as beneficiaries or victims.
 *
 * MANDATROPHY ANALYSIS:
 *   No mandatrophy is declared. The founding problem - preventing general war while pursuing political aims - remains live because reachability persists; the arrangement has not outlived its function. The moderate theater ratio reflects performative maintenance (posture displays, exercises) but the mechanism still coordinates non-use. A piton diagnosis would require that no party benefits enough to maintain it and no party is harmed enough to fix it; here armed states benefit substantially and modernization budgets flow, so the cost asymmetry points away from degradation.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_commitment,
    'What is the structural delta between this reading and its siblings within the total_war_reachability_boundary kernel?',
    'Generate and compare all three readings as separate epsilon-invariant constraints: the contraction reading would push accessibility_collapse toward exclusion and residual reachability toward zero; the contingent reachability reading would raise theater_ratio and lower base_extractiveness by treating the current posture as an atrophied, reversible capability.',
    'If the contraction reading is correct, this story understates the boundary''s tightness; if the contingent reading is correct, the equilibrium''s persistence owes more to capability atrophy than to shared expectations.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_commitment, conceptual, 'Committer structure: dropping reading vs. contraction and contingent reachability readings; disagreement located on residual reachability and on what maintains the boundary.').

omega_variable(
    residual_reachability_mechanism,
    'Is the residual reachability of total war driven by deliberate escalation, by accident and misperception, or by command failure?',
    'Declassified near-miss records, incident analysis, and simulated escalation ladders can separate accident-dominated from deliberately chosen pathways.',
    'If accident-dominated, the equilibrium''s suppression is weaker than its theater ratio suggests and the coordination account is doing less work than claimed; if deliberate, deterrence credibility is the central mechanism.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(residual_reachability_mechanism, empirical, 'Mechanism behind the nonzero tail probability of total war.').

omega_variable(
    coordination_versus_natural_limit,
    'Is non-use a coordination equilibrium sustained by shared expectations and institutions, or a consequence of weapons physics that would hold regardless of beliefs?',
    'Comparative cases: states that acquired weapons and did not use them; non-use without explicit deterrence threats; counterfactual analysis of past crises.',
    'If natural, the constraint approaches a mountain and the measured extraction is incidental; if coordination, the equilibrium is fragile and its maintenance costs are real.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(coordination_versus_natural_limit, conceptual, 'Whether the boundary is coordination-maintained or natural.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(total_war_reachability_boundary__dropping_reading, 1945, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(tota_tr_t1945, total_war_reachability_boundary__dropping_reading, theater_ratio, 1945, 0.1).
narrative_ontology:measurement(tota_tr_t1955, total_war_reachability_boundary__dropping_reading, theater_ratio, 1955, 0.2).
narrative_ontology:measurement(tota_tr_t1962, total_war_reachability_boundary__dropping_reading, theater_ratio, 1962, 0.28).
narrative_ontology:measurement(tota_tr_t1973, total_war_reachability_boundary__dropping_reading, theater_ratio, 1973, 0.3).
narrative_ontology:measurement(tota_tr_t1983, total_war_reachability_boundary__dropping_reading, theater_ratio, 1983, 0.42).
narrative_ontology:measurement(tota_tr_t1991, total_war_reachability_boundary__dropping_reading, theater_ratio, 1991, 0.3).
narrative_ontology:measurement(tota_tr_t2001, total_war_reachability_boundary__dropping_reading, theater_ratio, 2001, 0.32).
narrative_ontology:measurement(tota_tr_t2014, total_war_reachability_boundary__dropping_reading, theater_ratio, 2014, 0.35).
narrative_ontology:measurement(tota_tr_t2022, total_war_reachability_boundary__dropping_reading, theater_ratio, 2022, 0.42).
narrative_ontology:measurement(tota_tr_t2025, total_war_reachability_boundary__dropping_reading, theater_ratio, 2025, 0.4).

% Extraction over time
narrative_ontology:measurement(tota_be_t1945, total_war_reachability_boundary__dropping_reading, base_extractiveness, 1945, 0.3).
narrative_ontology:measurement(tota_be_t1955, total_war_reachability_boundary__dropping_reading, base_extractiveness, 1955, 0.45).
narrative_ontology:measurement(tota_be_t1962, total_war_reachability_boundary__dropping_reading, base_extractiveness, 1962, 0.58).
narrative_ontology:measurement(tota_be_t1973, total_war_reachability_boundary__dropping_reading, base_extractiveness, 1973, 0.52).
narrative_ontology:measurement(tota_be_t1983, total_war_reachability_boundary__dropping_reading, base_extractiveness, 1983, 0.62).
narrative_ontology:measurement(tota_be_t1991, total_war_reachability_boundary__dropping_reading, base_extractiveness, 1991, 0.42).
narrative_ontology:measurement(tota_be_t2001, total_war_reachability_boundary__dropping_reading, base_extractiveness, 2001, 0.46).
narrative_ontology:measurement(tota_be_t2014, total_war_reachability_boundary__dropping_reading, base_extractiveness, 2014, 0.52).
narrative_ontology:measurement(tota_be_t2022, total_war_reachability_boundary__dropping_reading, base_extractiveness, 2022, 0.58).
narrative_ontology:measurement(tota_be_t2025, total_war_reachability_boundary__dropping_reading, base_extractiveness, 2025, 0.6).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(total_war_reachability_boundary__dropping_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(total_war_reachability_boundary__dropping_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(total_war_reachability_boundary__dropping_reading, total_war_reachability_boundary__contraction_reading).
narrative_ontology:affects_constraint(total_war_reachability_boundary__dropping_reading, total_war_reachability_boundary__contingent_reachability_reading).

% DUAL FORMULATION NOTE:
% The total-war reachability boundary decomposes into three readings over one kernel: contraction (the boundary as exclusion), dropping (probability dropped, reachability persists), and contingent reachability (the current contraction as an atrophied capability). Each reading has its own epsilon and type; this file is the dropping reading.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

% ============================================================================
% CONSTRAINT STORY: total_war_winnability_post1945__strategic_culture_drift
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_total_war_winnability_post1945__strategic_culture_drift, []).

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
 *   constraint_id: total_war_winnability_post1945__strategic_culture_drift
 *   human_readable: Post-1945 Total War Discourse Prohibition (Strategic Culture Drift Reading)
 *   domain: international_relations/strategic_studies/commitment_system_analysis
 *
 * SUMMARY:
 *   A strategic culture consolidated after 1945 in which total war stayed
 *   materially reachable but disappeared from elite discourse. Professional
 *   strategists, war colleges, policy journals, and grant panels came to
 *   treat large-scale war as an escalation problem to be managed rather than
 *   a victory problem to be planned. The arrangement coordinates a genuine
 *   vocabulary for limiting war, yet its maintenance has drifted toward
 *   performance: the apparatus restates the prohibition while planning for
 *   large-scale war persists in classified channels and the open profession
 *   loses the capacity to think about mobilization and war termination. This
 *   story reads the constraint as an inertial institution (claimed piton) and
 *   authors its operating metrics independently of that claim.
 *
 * KEY AGENTS:
 *   - strategic_studies_establishment: agenda setter (institutional/mobile) â administers the discourse and could revise it at low cost to itself
 *   - defense_intellectuals: beneficiary (moderate/mobile) â benefit from the limited-war framework's dominance without administering it
 *   - military_planners: payer (moderate/constrained) â bear the professional costs of the constrained vocabulary
 *   - mobilization_realists: excluded (moderate/constrained) â would object but are kept outside the discourse
 *   - military_historians: analytical observer (analytical/analytical) â can see both the functional core and the performative maintenance
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(total_war_winnability_post1945__strategic_culture_drift, 0.45).
domain_priors:suppression_score(total_war_winnability_post1945__strategic_culture_drift, 0.3).
domain_priors:theater_ratio(total_war_winnability_post1945__strategic_culture_drift, 0.55).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(total_war_winnability_post1945__strategic_culture_drift, extractiveness, 0.45).
narrative_ontology:constraint_metric(total_war_winnability_post1945__strategic_culture_drift, suppression_requirement, 0.3).
narrative_ontology:constraint_metric(total_war_winnability_post1945__strategic_culture_drift, theater_ratio, 0.55).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(total_war_winnability_post1945__strategic_culture_drift, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(total_war_winnability_post1945__strategic_culture_drift, resistance, 0.3).

% --- Constraint claim ---
narrative_ontology:constraint_claim(total_war_winnability_post1945__strategic_culture_drift, piton).
narrative_ontology:human_readable(total_war_winnability_post1945__strategic_culture_drift, "Post-1945 Total War Discourse Prohibition (Strategic Culture Drift Reading)").
narrative_ontology:topic_domain(total_war_winnability_post1945__strategic_culture_drift, "international_relations/strategic_studies/commitment_system_analysis").

domain_priors:requires_active_enforcement(total_war_winnability_post1945__strategic_culture_drift).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(total_war_winnability_post1945__strategic_culture_drift, '4ee510c7-302e-49f8-922b-30c7f15e5d15').
narrative_ontology:cs_kernel_codification('4ee510c7-302e-49f8-922b-30c7f15e5d15', implicit).
narrative_ontology:cs_authority_grounding('4ee510c7-302e-49f8-922b-30c7f15e5d15', practice).
narrative_ontology:cs_interpretation_layer_present('4ee510c7-302e-49f8-922b-30c7f15e5d15').
narrative_ontology:cs_reading_relation('4ee510c7-302e-49f8-922b-30c7f15e5d15', total_war_winnability_post1945__normative_reading_drop, coexists_with).
narrative_ontology:cs_reading_relation('4ee510c7-302e-49f8-922b-30c7f15e5d15', total_war_winnability_post1945__structural_contraction_reading, forecloses).
narrative_ontology:cs_axiom('4ee510c7-302e-49f8-922b-30c7f15e5d15', foundational, material_reachability_survives_discursive_abandonment).
narrative_ontology:cs_axiom_status(material_reachability_survives_discursive_abandonment, holdable).
narrative_ontology:cs_axiom_grounding('4ee510c7-302e-49f8-922b-30c7f15e5d15', material_reachability_survives_discursive_abandonment, empirically_contingent).
narrative_ontology:cs_axiom('4ee510c7-302e-49f8-922b-30c7f15e5d15', secondary, professional_discourse_constitutes_strategic_choice).
narrative_ontology:cs_axiom_status(professional_discourse_constitutes_strategic_choice, holdable).
narrative_ontology:cs_axiom_grounding('4ee510c7-302e-49f8-922b-30c7f15e5d15', professional_discourse_constitutes_strategic_choice, conventional).
narrative_ontology:cs_reference_frame('4ee510c7-302e-49f8-922b-30c7f15e5d15', discursive_total_war_prohibition).
narrative_ontology:cs_drift_state('4ee510c7-302e-49f8-922b-30c7f15e5d15', contemporary_great_power_competition, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('4ee510c7-302e-49f8-922b-30c7f15e5d15', '').
narrative_ontology:cs_kernel_id(total_war_winnability_post1945__strategic_culture_drift, total_war_winnability_post1945).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(total_war_winnability_post1945__strategic_culture_drift, defense_intellectuals).
narrative_ontology:constraint_victim(total_war_winnability_post1945__strategic_culture_drift, military_planners).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the vocabulary of serious strategy through journals, war colleges, doctrine shops, and grant panels, deciding which questions are respectable and which mark an author as unserious. It could reopen the discourse to planning for large-scale war at modest cost to itself, but it bears little of the cost of keeping the discourse closed, so it reproduces the existing frame by default. Its authority rests on professional practice rather than statute.
narrative_ontology:constraint_stakeholder(total_war_winnability_post1945__strategic_culture_drift, strategic_studies_establishment, agenda_setter,
    institutional, generational, mobile, global).

% Benefit from the dominance of the limited-war framework through status, research funding, and advisory access, though the resources of the apparatus are spread across institutions rather than captured by any one seat. They do not administer the discourse and most would deny profiting from it, but their expertise is defined by the vocabulary it maintains. Exit to a different research agenda is possible in principle and costly in reputation.
narrative_ontology:constraint_stakeholder(total_war_winnability_post1945__strategic_culture_drift, defense_intellectuals, beneficiary,
    moderate, biographical, mobile, national).

% Produce campaigns inside a vocabulary that treats large-scale war as an escalation problem rather than a planning problem. They carry the professional cost when plans do not fit reality and are blamed for outcomes the discourse gives them no language for. They can leave the service, but only by abandoning the career they are in.
narrative_ontology:constraint_stakeholder(total_war_winnability_post1945__strategic_culture_drift, military_planners, payer,
    moderate, biographical, constrained, national).

% Officers and analysts who argue that large-scale war remains possible and must be planned for. Their work is read out of mainstream journals, funding lines, and promotion paths, and their arguments are often treated as evidence of militarism rather than as strategic claims. They would object to the discourse's framing if admitted to it.
narrative_ontology:constraint_stakeholder(total_war_winnability_post1945__strategic_culture_drift, mobilization_realists, excluded,
    moderate, biographical, constrained, national).

% Read doctrine, curricula, and journals to document how the discourse changed after 1945. From the analytical seat they can see both the functional core and the performative maintenance, and they hold no direct stake in the arrangement's persistence.
narrative_ontology:constraint_stakeholder(total_war_winnability_post1945__strategic_culture_drift, military_historians, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(total_war_winnability_post1945__strategic_culture_drift, diffuse).
narrative_ontology:fixing_cost_class(total_war_winnability_post1945__strategic_culture_drift, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a shared professional vocabulary in which large-scale war is treated as an escalation problem rather than a victory problem, letting allies, planners, and analysts coordinate expectations about what force is for without reopening the question of unlimited war.
% TRANSFER_FUNCTION: Moves professional status, research funding, and doctrinal authority from planners who think in decisive-victory terms to the analytical framework that keeps war limited, and moves the diffuse cost of that framework onto officers who must fit real campaigns into its categories.
% ABSENT_VOICES: Mobilization realists, civil-defense advocates, and officers with large-scale war experience would object that the discourse has left the profession unable to recognize what it is preparing for. They are kept outside mainstream journals, funding, and promotion, and speak mainly from the margins; after large-scale war returned to Europe they are somewhat more audible but still outside the core curriculum.
% DISAPPEARANCE_RATIONALE: The professional field, its journals, curricula, and funding lines are organized around the discourse; if it vanished overnight, strategic studies would reorganize within a decade and planning vocabularies would change immediately. The conduct of war itself would change less, which is exactly why the functional core is in doubt.
% FOUNDING_PROBLEM: After 1945, elites needed a way to think and talk about war that did not presume decisive victory, because the weapons of the age made unlimited war self-defeating and the vocabulary of victory had become a liability.
% FOUNDING_PROBLEM_CORROBORATION: The strategic-studies establishment attests that the problem is live and that the discourse is its solution. Military historians and mobilization realists attest from outside the beneficiary set that the problem has migrated into deterrence institutions and that the discourse no longer addresses it. No party without a stake in the professional ecosystem has weighed in one way or the other.
narrative_ontology:disappearance_verdict(total_war_winnability_post1945__strategic_culture_drift, world_rearranges).
narrative_ontology:founding_problem_status(total_war_winnability_post1945__strategic_culture_drift, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(total_war_winnability_post1945__strategic_culture_drift, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(total_war_winnability_post1945__strategic_culture_drift, 'none', 1).
narrative_ontology:epsilon_provenance(total_war_winnability_post1945__strategic_culture_drift, 0.45, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(total_war_winnability_post1945__strategic_culture_drift_tests).
:- end_tests(total_war_winnability_post1945__strategic_culture_drift_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Claimed piton: the coordination function is real but atrophied, and the arrangement persists because the establishment that could revise it bears little of its cost while planners bear it professionally and the public bears it diffusely. Extractiveness 0.45 at the interval end: moderate, diffuse costs rather than concentrated rents. Theater ratio 0.55: more than half of the apparatus's activity is performative maintenance of the prohibition rather than functional planning support. Suppression 0.3: gatekeeping is real but weak, mostly career and funding exclusion rather than coercion. Accessibility collapse 0.45: alternatives remain imaginable (other states' strategic cultures, the historical record) but are not reachable through official channels. Resistance 0.3: heretics exist and are excluded. The interval 0â80 maps 1945â2025; the measurement series share one time grid (t = 0, 10, ..., 80), so every metric is authored at every examined point, and the final values equal the base properties.
 *
 * PERSPECTIVAL GAP:
 *   From the establishment's seat the arrangement looks like responsible stewardship: the discourse keeps war limited and the alternative is recklessness. From the planners' seat it looks like a vocabulary that leaves them unprepared and then blames them. From the excluded heretics' seat it looks like a closed guild protecting itself. Historians can see that both the functional and the performative readings have evidence. The engine computes these seats separately from power, exit options, and declared roles; the authored claim does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   Defense intellectuals are declared beneficiaries: they benefit from the framework's dominance and hold mobile exit, so their directionality sits near the beneficiary end. Military planners are the declared victims: they bear the professional costs and are constrained by the institutions they serve, so their directionality sits toward the target end. The establishment administers the constraint at low cost to itself, and mobilization realists are excluded rather than coordinated. No explicit overrides are needed because the beneficiary/victim declarations plus exit options already distinguish the seats.
 *
 * MANDATROPHY ANALYSIS:
 *   The main mislabeling risks are rope and snare. Rope: if the limited-war discourse still did the coordination work it claims, extractiveness would be low and beneficiaries would be net-served. Snare: if the professional class captured concentrated rents and suppressed exits to protect them, the arrangement would be pure extraction. The structural data support neither extreme: real coordination exists, benefit is class-wide and incidental, suppression is weak, and inertia is carried by cost asymmetry (the establishment can change the discourse cheaply but does not, because it is not the one paying). That is the inertial shape. If the theater ratio fell while extractiveness stayed flat, the rope reading would gain; if gain concentrated on one seat, the snare reading would gain.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_attribution,
    'Which reading of the total_war_winnability_post1945 kernel is correct: material contraction, normative-legal delegitimation, or ideational strategic-culture drift?',
    'Compare discourse trajectories across cases matched on material capability and legal regime: non-nuclear states with similar legal commitments, nuclear states with weak legal commitments, and periods in which discourse changed without commensurate material change (or vice versa).',
    'If material contraction explains the drop, this reading''s extractiveness is mislocated and the structural_contraction_reading governs; if legal norms explain it, normative_reading_drop governs. This reading holds only if the ideational shift is causally independent of the other two.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_attribution, conceptual, 'Kernel decomposition: this constraint instantiates the strategic_culture_drift reading of a contested kernel.').

omega_variable(
    theater_versus_function,
    'Is the limited-war discourse apparatus still doing the coordination work it claims (preventing escalation, enabling war termination), or has it become professional theater?',
    'Compare published doctrine and curricula with actual war plans, war-game behavior, and budget allocations; examine whether planning for large-scale war continued in classified channels while the open discourse denied it.',
    'If functional, the constraint is closer to rope and extractiveness is low; if theatrical, the piton claim is confirmed and the cost is inertial rather than extractive.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(theater_versus_function, empirical, 'Whether the discourse is functional coordination or performative maintenance.').

omega_variable(
    beneficiary_capture_versus_inertia,
    'Do defense intellectuals capture the constraint''s gains, making it a snare for the professional class, or is their benefit incidental and the extraction diffuse?',
    'Audit funding flows, advisory appointments, and career trajectories of limited-war framework proponents versus critics; measure whether dissent carries career penalties.',
    'Concentrated capture would reclassify toward snare; diffuse benefit supports the inertial reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(beneficiary_capture_versus_inertia, empirical, 'Whether the beneficiary class captures extraction or merely enjoys incidental status.').

omega_variable(
    total_war_definitional_boundary,
    'Does total war mean unlimited means (nuclear use), unlimited ends (regime destruction), or full societal mobilization, and does material reachability differ across those senses?',
    'Specify the sense used in each comparison: nuclear exchange between great powers, unlimited-aims war between non-nuclear states, and mobilization-based industrial war. Test reachability separately for each sense.',
    'If reachability survives only in the mobilization and unlimited-ends senses, the structural reading is correct for the nuclear sense while this reading remains correct for the others, and the kernel should be decomposed further.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(total_war_definitional_boundary, conceptual, 'Definitional ambiguity in ''total war'' that conditions the reachability claim.').

omega_variable(
    strategic_flexibility_as_real_cost,
    'Is lost strategic flexibility a genuine cost borne by identifiable agents, or a romanticized claim of the excluded heretics?',
    'Examine mobilization capacity, war-termination planning quality, and whether recent large-scale wars reveal capability gaps attributable to the discourse rather than to budgets or politics.',
    'If strategic flexibility is not a real cost, the victim set shrinks to the planners'' career costs and extractiveness falls.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(strategic_flexibility_as_real_cost, empirical, 'Whether the victim set is real.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(total_war_winnability_post1945__strategic_culture_drift, 0, 80).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(tota_tr_t0, total_war_winnability_post1945__strategic_culture_drift, theater_ratio, 0, 0.1).
narrative_ontology:measurement(tota_tr_t10, total_war_winnability_post1945__strategic_culture_drift, theater_ratio, 10, 0.16).
narrative_ontology:measurement(tota_tr_t20, total_war_winnability_post1945__strategic_culture_drift, theater_ratio, 20, 0.24).
narrative_ontology:measurement(tota_tr_t30, total_war_winnability_post1945__strategic_culture_drift, theater_ratio, 30, 0.32).
narrative_ontology:measurement(tota_tr_t40, total_war_winnability_post1945__strategic_culture_drift, theater_ratio, 40, 0.38).
narrative_ontology:measurement(tota_tr_t50, total_war_winnability_post1945__strategic_culture_drift, theater_ratio, 50, 0.42).
narrative_ontology:measurement(tota_tr_t60, total_war_winnability_post1945__strategic_culture_drift, theater_ratio, 60, 0.47).
narrative_ontology:measurement(tota_tr_t70, total_war_winnability_post1945__strategic_culture_drift, theater_ratio, 70, 0.51).
narrative_ontology:measurement(tota_tr_t80, total_war_winnability_post1945__strategic_culture_drift, theater_ratio, 80, 0.55).

% Extraction over time
narrative_ontology:measurement(tota_be_t0, total_war_winnability_post1945__strategic_culture_drift, base_extractiveness, 0, 0.15).
narrative_ontology:measurement(tota_be_t10, total_war_winnability_post1945__strategic_culture_drift, base_extractiveness, 10, 0.2).
narrative_ontology:measurement(tota_be_t20, total_war_winnability_post1945__strategic_culture_drift, base_extractiveness, 20, 0.27).
narrative_ontology:measurement(tota_be_t30, total_war_winnability_post1945__strategic_culture_drift, base_extractiveness, 30, 0.32).
narrative_ontology:measurement(tota_be_t40, total_war_winnability_post1945__strategic_culture_drift, base_extractiveness, 40, 0.36).
narrative_ontology:measurement(tota_be_t50, total_war_winnability_post1945__strategic_culture_drift, base_extractiveness, 50, 0.39).
narrative_ontology:measurement(tota_be_t60, total_war_winnability_post1945__strategic_culture_drift, base_extractiveness, 60, 0.41).
narrative_ontology:measurement(tota_be_t70, total_war_winnability_post1945__strategic_culture_drift, base_extractiveness, 70, 0.43).
narrative_ontology:measurement(tota_be_t80, total_war_winnability_post1945__strategic_culture_drift, base_extractiveness, 80, 0.45).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(total_war_winnability_post1945__strategic_culture_drift, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(total_war_winnability_post1945__strategic_culture_drift, identity_coordination).
narrative_ontology:affects_constraint(total_war_winnability_post1945__strategic_culture_drift, total_war_winnability_post1945__normative_reading_drop).
narrative_ontology:affects_constraint(total_war_winnability_post1945__strategic_culture_drift, total_war_winnability_post1945__structural_contraction_reading).

% DUAL FORMULATION NOTE:
% Constraint family decomposition of the total_war_winnability_post1945 kernel. The three readings share the referent (the post-1945 disappearance of total war) but locate the cause differently: material contraction (nuclear weapons), normative-legal delegitimation (Article 2(4), humanitarian law), and ideational strategic-culture drift (professional discourse). Each is authored as a separate constraint with its own extractiveness because the causal site changes the beneficiary/victim structure and the extraction profile. This reading holds that reachability survived and the discourse moved; the structural reading holds that reachability itself contracted.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

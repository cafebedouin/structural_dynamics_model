% ============================================================================
% CONSTRAINT STORY: total_war_winnability_post1945__structural_contraction_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_total_war_winnability_post1945__structural_contraction_reading, []).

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
 *   constraint_id: total_war_winnability_post1945__structural_contraction_reading
 *   human_readable: Nuclear Foreclosure of Total War (structural contraction reading)
 *   domain: international relations/strategic studies
 *
 * SUMMARY:
 *   This constraint is one reading of the kernel
 *   total_war_winnability_post1945. The structural-contraction reading holds
 *   that after 1945 the winnability of total war between major powers was
 *   removed from the reachable strategy space by assured retaliation: a
 *   general war would destroy victor and vanquished alike, so the option is
 *   not merely forbidden but unavailable to rational agents regardless of
 *   their values. On this reading the observed absence of great-power total
 *   war is a material fact about the structure of military options, not a
 *   norm that could be abandoned or a discourse that could drift back.
 *   Sibling readings of the same kernel locate the mechanism elsewhere:
 *   normative_reading_drop attributes it to Article 2(4) and humanitarian
 *   law, strategic_culture_drift to an ideational shift that dropped total
 *   war from elite discourse. All three agree on the observation and disagree
 *   on what would happen if the surrounding normative or ideational supports
 *   were removed. The committer structure of the kernel is recorded in the
 *   omegas rather than in the standard fields.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(total_war_winnability_post1945__structural_contraction_reading, 0.25).
domain_priors:suppression_score(total_war_winnability_post1945__structural_contraction_reading, 0.5).
domain_priors:theater_ratio(total_war_winnability_post1945__structural_contraction_reading, 0.28).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(total_war_winnability_post1945__structural_contraction_reading, extractiveness, 0.25).
narrative_ontology:constraint_metric(total_war_winnability_post1945__structural_contraction_reading, suppression_requirement, 0.5).
narrative_ontology:constraint_metric(total_war_winnability_post1945__structural_contraction_reading, theater_ratio, 0.28).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(total_war_winnability_post1945__structural_contraction_reading, accessibility_collapse, 0.9).
narrative_ontology:constraint_metric(total_war_winnability_post1945__structural_contraction_reading, resistance, 0.2).

% --- Constraint claim ---
narrative_ontology:constraint_claim(total_war_winnability_post1945__structural_contraction_reading, mountain).
narrative_ontology:human_readable(total_war_winnability_post1945__structural_contraction_reading, "Nuclear Foreclosure of Total War (structural contraction reading)").
narrative_ontology:topic_domain(total_war_winnability_post1945__structural_contraction_reading, "international relations/strategic studies").

domain_priors:emerges_naturally(total_war_winnability_post1945__structural_contraction_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(total_war_winnability_post1945__structural_contraction_reading, 'c265a2ea-19ec-4b22-ba70-ff4d3b574e44').
narrative_ontology:cs_kernel_codification('c265a2ea-19ec-4b22-ba70-ff4d3b574e44', distributed).
narrative_ontology:cs_authority_grounding('c265a2ea-19ec-4b22-ba70-ff4d3b574e44', distributed).
narrative_ontology:cs_reading_relation('c265a2ea-19ec-4b22-ba70-ff4d3b574e44', total_war_winnability_post1945__normative_reading_drop, forecloses).
narrative_ontology:cs_reading_relation('c265a2ea-19ec-4b22-ba70-ff4d3b574e44', total_war_winnability_post1945__strategic_culture_drift, influences).
narrative_ontology:cs_axiom('c265a2ea-19ec-4b22-ba70-ff4d3b574e44', foundational, assured_retaliation_forecloses_victory).
narrative_ontology:cs_axiom_status(assured_retaliation_forecloses_victory, holdable).
narrative_ontology:cs_axiom_grounding('c265a2ea-19ec-4b22-ba70-ff4d3b574e44', assured_retaliation_forecloses_victory, empirically_contingent).
narrative_ontology:cs_axiom('c265a2ea-19ec-4b22-ba70-ff4d3b574e44', secondary, avoidance_persists_without_shared_norm).
narrative_ontology:cs_axiom_status(avoidance_persists_without_shared_norm, holdable).
narrative_ontology:cs_axiom_grounding('c265a2ea-19ec-4b22-ba70-ff4d3b574e44', avoidance_persists_without_shared_norm, empirically_contingent).
narrative_ontology:cs_reference_frame('c265a2ea-19ec-4b22-ba70-ff4d3b574e44', post_hiroshima_material_foreclosure).
narrative_ontology:cs_drift_state('c265a2ea-19ec-4b22-ba70-ff4d3b574e44', contemporary_multipolar_nuclear_order, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('c265a2ea-19ec-4b22-ba70-ff4d3b574e44', '').
narrative_ontology:cs_kernel_id(total_war_winnability_post1945__structural_contraction_reading, total_war_winnability_post1945).

% --- Structural relationships ---
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(total_war_winnability_post1945__structural_contraction_reading, civilian_populations).
narrative_ontology:constraint_victim(total_war_winnability_post1945__structural_contraction_reading, nuclear_test_communities).
narrative_ontology:constraint_vindicates(total_war_winnability_post1945__structural_contraction_reading, deterrence_stability_thesis).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hold the arsenals whose assured retaliation generates the foreclosure, and set doctrine, targeting, and readiness. They cannot relinquish the structure unilaterally without risking the war it prevents, and each one's restraint depends on the others' - disarmament is a collective-action problem among adversaries. They collect the security benefit and the institutional status the arsenals confer, and they administer the risk that falls on everyone else.
narrative_ontology:constraint_stakeholder(total_war_winnability_post1945__structural_contraction_reading, nuclear_armed_states, agenda_setter,
    institutional, civilizational, constrained, global).

% Live inside the target set of every deployed arsenal. The risk they carry is the guarantee that the war does not happen: they are hostages whose death is the deterrent. They have no operational role in posture decisions and nowhere to exit to; their protection and their exposure are the same fact. They can organize politically, but not change the structure that holds them.
narrative_ontology:constraint_stakeholder(total_war_winnability_post1945__structural_contraction_reading, civilian_populations, payer,
    organized, biographical, trapped, global).

% Downwinders, uranium workers, and Pacific and Central Asian test-site residents absorb the material costs of building and testing the arsenals: cancer, displacement, contaminated land. Their harm is actual rather than hypothetical, and it is geographically local while the decision that caused it was global. They have no exit from contaminated homelands and little access to the decision process.
narrative_ontology:constraint_stakeholder(total_war_winnability_post1945__structural_contraction_reading, nuclear_test_communities, payer,
    powerless, biographical, trapped, local).

% Their security environment is set by arsenals they do not control. Some shelter under extended deterrence and host the bases and targeting arrangements of others; some stand outside any guarantee; a few pursue their own weapons as the only exit the structure offers. They can join the NPT, petition, and align, but they cannot change the posture that determines whether they are protected or targeted.
narrative_ontology:constraint_stakeholder(total_war_winnability_post1945__structural_contraction_reading, non_nuclear_states, excluded,
    moderate, generational, constrained, global).

% Contest the reading: they argue that the foreclosure is a maintained political arrangement rather than a physical limit, that deterrence stability is fragile, and that the costs are not distributed by consent. They have voice in civil society and marginal access to negotiations, but no access to posture decisions; the arrangement's defenders can treat their exclusion as evidence that the question is settled.
narrative_ontology:constraint_stakeholder(total_war_winnability_post1945__structural_contraction_reading, disarmament_movements, excluded,
    moderate, generational, constrained, global).

% Studies whether the post-1945 absence of total war is caused by material foreclosure, normative prohibition, or ideational drift. It has no operational control over the arsenals and cannot run the counterfactual; its classifications feed the policy debate and the kernel contest in which this reading is one position.
narrative_ontology:constraint_stakeholder(total_war_winnability_post1945__structural_contraction_reading, strategic_analyst_community, observer,
    analytical, civilizational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(total_war_winnability_post1945__structural_contraction_reading, diffuse).
narrative_ontology:fixing_cost_class(total_war_winnability_post1945__structural_contraction_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Makes the expected cost of a general war exceed any possible gain by guaranteeing retaliation, so adversaries can predict each other's limits and avoid the war without needing to share values.
% TRANSFER_FUNCTION: Nothing transfers to a capturer on this reading's account. What moves is risk and resource: populations are held as hostages in exchange for the war not being fought, states spend on arsenals, test communities absorb contamination, and non-nuclear states absorb dependence on, or exclusion from, others' guarantees.
% ABSENT_VOICES: Populations in a counterfactual nuclear exchange cannot speak from the counterfactual; test-site and downwind communities are geographically and politically distant from posture decisions; non-nuclear states outside the guarantee are excluded from the conversations that set their security environment; disarmament movements are excluded from agenda-setting.
% DISAPPEARANCE_RATIONALE: Alliances, force posture, the defense industrial base, and much of the post-1945 international order are built around the foreclosure. If the arsenals vanished overnight, great-power competition would be rearranged within a decade: force structures would reopen the question of general war, states relying on extended deterrence would need new guarantees, and the institutional seats that administer the structure would lose their function.
% FOUNDING_PROBLEM: Total war between industrialized great powers was winnable and was fought twice within thirty years at enormous cost; the problem was how to prevent a third.
% FOUNDING_PROBLEM_CORROBORATION: Attested from outside the nuclear establishment by strategic-studies scholarship, by the eighty-year record without great-power total war, and by the NPT's own preamble language. Test-community and disarmament advocates attest the problem while disputing that the arsenal is the answer. The nuclear-armed states' doctrine documents attest it too, but that attestation comes from inside the benefiting posture and would by itself be a cover-story generator.
narrative_ontology:disappearance_verdict(total_war_winnability_post1945__structural_contraction_reading, world_rearranges).
narrative_ontology:founding_problem_status(total_war_winnability_post1945__structural_contraction_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(total_war_winnability_post1945__structural_contraction_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(total_war_winnability_post1945__structural_contraction_reading, 'none', 1).
narrative_ontology:epsilon_provenance(total_war_winnability_post1945__structural_contraction_reading, 0.25, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(total_war_winnability_post1945__structural_contraction_reading_tests).

% OQ-194: diagnostic probe, NOT a gate. Failure here means the authored
% mountain claim diverges from the story's computed metrics (claim != actual
% is the DR core) -- contested/extractive territory, not a regression. Bars
% (E=<0.25, S=<0.05, AC>=0.85, R=<0.15) are hardcoded; recalibration -> OQ-48.
test(mountain_threshold_validation) :-
    config:param(extractiveness_metric_name, ExtMetricName),
    narrative_ontology:constraint_metric(total_war_winnability_post1945__structural_contraction_reading, ExtMetricName, E),
    domain_priors:suppression_score(total_war_winnability_post1945__structural_contraction_reading, S),
    E =< 0.25,
    S =< 0.05.

test(nl_profile_validation) :-
    domain_priors:emerges_naturally(total_war_winnability_post1945__structural_contraction_reading),
    narrative_ontology:constraint_metric(total_war_winnability_post1945__structural_contraction_reading, accessibility_collapse, AC),
    narrative_ontology:constraint_metric(total_war_winnability_post1945__structural_contraction_reading, resistance, R),
    AC >= 0.85,
    R =< 0.15.

:- end_tests(total_war_winnability_post1945__structural_contraction_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Claimed type: mountain. The reading's argument is that the foreclosure is a structural feature of thermonuclear physics plus survivable second-strike forces, not a social arrangement that must be actively defended. Metrics are authored independently of that claim, from what the record shows about the arrangement's actual operation. extractiveness = 0.25: the core operation is protective, but the arrangement carries real extraction - hostage risk borne by populations, resources diverted into arsenals, documented harm to test and downwind communities. suppression = 0.50: the foreclosure is coercive in form (it works by threat) and complete in effect (no alternative to avoidance), but structural rather than targeted. accessibility_collapse = 0.90: once assured retaliation exists, no strategy reopens general war as a winning option. resistance = 0.20: proliferation, disarmament advocacy, and doctrinal challenge are real but marginal. theater_ratio = 0.28: posture signaling, warhead counting, and doctrinal pronouncement are partly ritual. Measurements run on a single shared nine-point grid (1945-2025) so every metric is authored at every examined time point: suppression climbs through the Cold War, falls after 1991, and re-intensifies as arms control erodes.
 *
 * PERSPECTIVAL GAP:
 *   From the agenda-setter seat the arrangement is a manageable coordination structure that nuclear-armed states administer and that they experience as a service they provide. From the payer seats the same structure is a hostage arrangement whose risk is universal but whose material costs are unequally distributed. From the excluded seats it is a coercive order whose decisions are made without them. The engine computes these divergences from the power and exit data; this commentary does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   No beneficiary or victim groups are declared in base_properties. That is the reading's affirmative claim rather than an omission: the good produced - the non-occurrence of great-power total war - is non-excludable, and the reading holds that no seat captures the foreclosure. Where the reading is contestable is whether the nuclear enterprise is a beneficiary structure riding on the constraint; that is recorded as an omega because resolving it would change the classification. With no structural declarations, directionality falls back to the power atoms: institutional seats (states, the analyst community) sit near the middle; powerless seats (test communities) and trapped seats (populations) sit toward the target end through exit modulation; excluded seats sit toward the target end through exclusion.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether this is a live structural constraint or a vestigial arrangement maintained by inertia. The reading's answer: the founding problem (great-power war) is live and the arrangement is what prevents it, so no mandate atrophy has occurred. The competing answer: the foreclosure became self-sustaining once arsenals existed, and the institutional apparatus around it now persists for its own reasons - which would make the arrangement a piton at the institutional level even if the structural foreclosure is genuine. The R5 fields are internally consistent for this reading (founding_problem_status = live with disappearance_verdict = world_rearranges), so no zombie flag is generated by the reading's own testimony, and the corroboration field names non-beneficiary attestation so the genealogy is not self-asserted.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This story is one reading of the kernel total_war_winnability_post1945, and the sibling readings locate the cause of the post-1945 drop in total war elsewhere. Is the disagreement empirical - about which mechanism did the work - or conceptual, about what counts as ''possible''?',
    'Comparative process-tracing on cases where the mechanisms diverge: states that possessed nuclear capability and still fought limited wars, leaders who seriously considered nuclear use in 1950-62 archival cases, and non-nuclear states that restrained from total war. If restraint tracks capability rather than norm internalization or discourse, the structural reading dominates.',
    'If the normative or ideational reading better explains restraint, this constraint''s mountain classification is a false summit and the foreclosure is a maintained social arrangement - the engine''s per-seat classification would then be measuring the reading''s overreach rather than a physical limit.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Whether the post-1945 drop in total war is structurally or normatively caused - the kernel contest this reading is one position in.').

omega_variable(
    counterfactual_victim_set,
    'The victim set is hypothetical (populations in a counterfactual nuclear exchange) and the benefit is equally counterfactual (deaths averted). Can extractiveness be assessed when both sides of the ledger are unobservable counterfactuals?',
    'Separate the actual costs - arsenal expenditure, contamination, exposure risk, opportunity cost, real casualties at test sites - from counterfactual averted deaths, and account for each under a stated counterfactual baseline.',
    'If averted deaths dominate, extractiveness approaches zero and the mountain claim holds. If risk and institutional costs dominate, the constraint is a burden-bearing arrangement with identifiable payers and the classification moves away from mountain.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(counterfactual_victim_set, conceptual, 'Whether a constraint whose harms and benefits are both counterfactual can be scored for extraction at all.').

omega_variable(
    nuclear_enterprise_beneficiary_structure,
    'Is the nuclear enterprise - the weapons complex, the military establishment, the states whose status rests on arsenals - a beneficiary structure riding on the constraint, which would make the mountain claim a false summit?',
    'Budget and procurement analysis of the weapons complex; comparison of modernization decisions with the security environment they claim to answer; investigation of whether posture responds to threat or to institutional interest.',
    'If modernization is driven by institutional interest rather than structural necessity, a beneficiary structure exists inside the constraint, the false_summit signature should override the mountain claim, and the constraint is at least a tangled_rope.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(nuclear_enterprise_beneficiary_structure, empirical, 'Whether anyone captures the arrangement''s extraction, which decides between a mountain and a false summit.').

omega_variable(
    limited_war_displacement,
    'Does the foreclosure of total war displace large-scale violence into limited and proxy war rather than eliminating it?',
    'Casualty accounting for Korea, Vietnam, Afghanistan, Iraq, and Ukraine; comparison of great-power behavior under the nuclear shadow with pre-1945 behavior; test whether nuclear-armed states fight proxy wars more often than they otherwise would.',
    'If the constraint converts total war into persistent limited war, its extractiveness is higher than the reading claims and it partly functions as a coordination mechanism for fighting safely at lower levels.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(limited_war_displacement, empirical, 'Whether the contraction removes war or relocates it.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(total_war_winnability_post1945__structural_contraction_reading, 0, 80).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(tota_tr_t0, total_war_winnability_post1945__structural_contraction_reading, theater_ratio, 0, 0.08).
narrative_ontology:measurement(tota_tr_t10, total_war_winnability_post1945__structural_contraction_reading, theater_ratio, 10, 0.15).
narrative_ontology:measurement(tota_tr_t20, total_war_winnability_post1945__structural_contraction_reading, theater_ratio, 20, 0.22).
narrative_ontology:measurement(tota_tr_t30, total_war_winnability_post1945__structural_contraction_reading, theater_ratio, 30, 0.28).
narrative_ontology:measurement(tota_tr_t40, total_war_winnability_post1945__structural_contraction_reading, theater_ratio, 40, 0.32).
narrative_ontology:measurement(tota_tr_t50, total_war_winnability_post1945__structural_contraction_reading, theater_ratio, 50, 0.3).
narrative_ontology:measurement(tota_tr_t60, total_war_winnability_post1945__structural_contraction_reading, theater_ratio, 60, 0.28).
narrative_ontology:measurement(tota_tr_t70, total_war_winnability_post1945__structural_contraction_reading, theater_ratio, 70, 0.28).
narrative_ontology:measurement(tota_tr_t80, total_war_winnability_post1945__structural_contraction_reading, theater_ratio, 80, 0.28).

% Extraction over time
narrative_ontology:measurement(tota_be_t0, total_war_winnability_post1945__structural_contraction_reading, base_extractiveness, 0, 0.1).
narrative_ontology:measurement(tota_be_t10, total_war_winnability_post1945__structural_contraction_reading, base_extractiveness, 10, 0.18).
narrative_ontology:measurement(tota_be_t20, total_war_winnability_post1945__structural_contraction_reading, base_extractiveness, 20, 0.24).
narrative_ontology:measurement(tota_be_t30, total_war_winnability_post1945__structural_contraction_reading, base_extractiveness, 30, 0.28).
narrative_ontology:measurement(tota_be_t40, total_war_winnability_post1945__structural_contraction_reading, base_extractiveness, 40, 0.3).
narrative_ontology:measurement(tota_be_t50, total_war_winnability_post1945__structural_contraction_reading, base_extractiveness, 50, 0.28).
narrative_ontology:measurement(tota_be_t60, total_war_winnability_post1945__structural_contraction_reading, base_extractiveness, 60, 0.26).
narrative_ontology:measurement(tota_be_t70, total_war_winnability_post1945__structural_contraction_reading, base_extractiveness, 70, 0.26).
narrative_ontology:measurement(tota_be_t80, total_war_winnability_post1945__structural_contraction_reading, base_extractiveness, 80, 0.25).

% Suppression requirement over time
narrative_ontology:measurement(tota_su_t0, total_war_winnability_post1945__structural_contraction_reading, suppression_requirement, 0, 0.12).
narrative_ontology:measurement(tota_su_t10, total_war_winnability_post1945__structural_contraction_reading, suppression_requirement, 10, 0.28).
narrative_ontology:measurement(tota_su_t20, total_war_winnability_post1945__structural_contraction_reading, suppression_requirement, 20, 0.44).
narrative_ontology:measurement(tota_su_t30, total_war_winnability_post1945__structural_contraction_reading, suppression_requirement, 30, 0.58).
narrative_ontology:measurement(tota_su_t40, total_war_winnability_post1945__structural_contraction_reading, suppression_requirement, 40, 0.68).
narrative_ontology:measurement(tota_su_t50, total_war_winnability_post1945__structural_contraction_reading, suppression_requirement, 50, 0.56).
narrative_ontology:measurement(tota_su_t60, total_war_winnability_post1945__structural_contraction_reading, suppression_requirement, 60, 0.46).
narrative_ontology:measurement(tota_su_t70, total_war_winnability_post1945__structural_contraction_reading, suppression_requirement, 70, 0.46).
narrative_ontology:measurement(tota_su_t80, total_war_winnability_post1945__structural_contraction_reading, suppression_requirement, 80, 0.5).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(total_war_winnability_post1945__structural_contraction_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(total_war_winnability_post1945__structural_contraction_reading, total_war_winnability_post1945__normative_reading_drop).
narrative_ontology:affects_constraint(total_war_winnability_post1945__structural_contraction_reading, total_war_winnability_post1945__strategic_culture_drift).

% DUAL FORMULATION NOTE:
% Constraint family for the kernel total_war_winnability_post1945. The three readings share the observation (no great-power total war since 1945) and differ in the mechanism they assign: material foreclosure (this story), normative prohibition, and ideational drift. They are separate stories rather than one story with a measurement parameter because each assigns a different epsilon to the standing nuclear arrangement and a different failure mode if the mechanism were removed. This reading is upstream of the strategic-culture reading (structure conditions discourse) and contradictory to the normative reading on the premise that total war remains physically possible.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

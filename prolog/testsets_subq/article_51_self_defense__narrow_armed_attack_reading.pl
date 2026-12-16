% ============================================================================
% CONSTRAINT STORY: article_51_self_defense__narrow_armed_attack_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_article_51_self_defense__narrow_armed_attack_reading, []).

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
 *   constraint_id: article_51_self_defense__narrow_armed_attack_reading
 *   human_readable: Article 51 Self-Defense: Narrow Armed-Attack Reading (State Attribution Required)
 *   domain: international_law/security_studies/constitutional_interpretation
 *
 * SUMMARY:
 *   Article 51 of the UN Charter preserves an inherent right of self-defense
 *   'if an armed attack occurs.' This constraint is the narrow reading of
 *   that trigger: an armed attack means an actual or imminent use of force
 *   attributable to a state under international law, and force against a
 *   non-state group is defensive only insofar as the group's conduct is
 *   attributable to a state. Outside that, unilateral force requires Security
 *   Council authorization. The reading is the textual and jurisprudential
 *   core of the Charter's collective-security system: it treats the Article
 *   2(4) prohibition as primary and Article 51 as a confined exception. Its
 *   operation protects states that would otherwise be targets of force,
 *   preserves the Security Council's primacy and the ICJ's interpretive
 *   authority, and constrains the military freedom of powerful states.
 *
 * KEY AGENTS:
 *   - un_security_council: institutional beneficiary and administrator (institutional/constrained) - its Chapter VII primacy is preserved by a narrow trigger
 *   - weaker_states: primary beneficiary (moderate/constrained) - protected from unilateral force by the attribution requirement
 *   - powerful_military_states: primary target (powerful/constrained) - bears the constraint on strategic freedom
 *   - populations_under_nonstate_threat: cost-bearing non-party (powerless/trapped) - protection depends on host-state attribution
 *   - non_state_armed_groups: excluded (organized/constrained) - no legal voice; protected incidentally from external force
 *   - international_court_of_justice: analytical observer (institutional/analytical) - supplies the reading's jurisprudence without enforcement power
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(article_51_self_defense__narrow_armed_attack_reading, 0.45).
domain_priors:suppression_score(article_51_self_defense__narrow_armed_attack_reading, 0.55).
domain_priors:theater_ratio(article_51_self_defense__narrow_armed_attack_reading, 0.35).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(article_51_self_defense__narrow_armed_attack_reading, extractiveness, 0.45).
narrative_ontology:constraint_metric(article_51_self_defense__narrow_armed_attack_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(article_51_self_defense__narrow_armed_attack_reading, theater_ratio, 0.35).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(article_51_self_defense__narrow_armed_attack_reading, accessibility_collapse, 0.4).
narrative_ontology:constraint_metric(article_51_self_defense__narrow_armed_attack_reading, resistance, 0.58).

% --- Constraint claim ---
narrative_ontology:constraint_claim(article_51_self_defense__narrow_armed_attack_reading, tangled_rope).
narrative_ontology:human_readable(article_51_self_defense__narrow_armed_attack_reading, "Article 51 Self-Defense: Narrow Armed-Attack Reading (State Attribution Required)").
narrative_ontology:topic_domain(article_51_self_defense__narrow_armed_attack_reading, "international_law/security_studies/constitutional_interpretation").

domain_priors:requires_active_enforcement(article_51_self_defense__narrow_armed_attack_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(article_51_self_defense__narrow_armed_attack_reading, '1acc345c-17e8-4e77-9ab1-b279063912b1').
narrative_ontology:cs_kernel_codification('1acc345c-17e8-4e77-9ab1-b279063912b1', fixed_text).
narrative_ontology:cs_authority_grounding('1acc345c-17e8-4e77-9ab1-b279063912b1', lineage).
narrative_ontology:cs_interpretation_layer_present('1acc345c-17e8-4e77-9ab1-b279063912b1').
narrative_ontology:cs_reading_relation('1acc345c-17e8-4e77-9ab1-b279063912b1', article_51_self_defense__expansive_preventive_reading, coexists_with).
narrative_ontology:cs_reading_relation('1acc345c-17e8-4e77-9ab1-b279063912b1', article_51_self_defense__unable_unwilling_doctrine_reading, influences).
narrative_ontology:cs_axiom('1acc345c-17e8-4e77-9ab1-b279063912b1', foundational, armed_attack_requires_state_attribution).
narrative_ontology:cs_axiom_status(armed_attack_requires_state_attribution, holdable).
narrative_ontology:cs_axiom_grounding('1acc345c-17e8-4e77-9ab1-b279063912b1', armed_attack_requires_state_attribution, conventional).
narrative_ontology:cs_axiom('1acc345c-17e8-4e77-9ab1-b279063912b1', foundational, nonstate_threat_alone_does_not_trigger_self_defense).
narrative_ontology:cs_axiom_status(nonstate_threat_alone_does_not_trigger_self_defense, holdable).
narrative_ontology:cs_axiom_grounding('1acc345c-17e8-4e77-9ab1-b279063912b1', nonstate_threat_alone_does_not_trigger_self_defense, conventional).
narrative_ontology:cs_axiom('1acc345c-17e8-4e77-9ab1-b279063912b1', secondary, imminence_limited_to_demonstrable_state_attack_preparation).
narrative_ontology:cs_axiom_status(imminence_limited_to_demonstrable_state_attack_preparation, holdable).
narrative_ontology:cs_axiom_grounding('1acc345c-17e8-4e77-9ab1-b279063912b1', imminence_limited_to_demonstrable_state_attack_preparation, conventional).
narrative_ontology:cs_reference_frame('1acc345c-17e8-4e77-9ab1-b279063912b1', charter_collective_security_restraint).
narrative_ontology:cs_drift_state('1acc345c-17e8-4e77-9ab1-b279063912b1', contemporary_post_2001_practice, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('1acc345c-17e8-4e77-9ab1-b279063912b1', '').
narrative_ontology:cs_kernel_id(article_51_self_defense__narrow_armed_attack_reading, article_51_self_defense).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(article_51_self_defense__narrow_armed_attack_reading, weaker_states).
narrative_ontology:constraint_beneficiary(article_51_self_defense__narrow_armed_attack_reading, un_security_council).
narrative_ontology:constraint_victim(article_51_self_defense__narrow_armed_attack_reading, powerful_military_states).
narrative_ontology:constraint_victim(article_51_self_defense__narrow_armed_attack_reading, populations_under_nonstate_threat).
narrative_ontology:constraint_vindicates(article_51_self_defense__narrow_armed_attack_reading, article_2_4_force_prohibition_primacy).
narrative_ontology:constraint_vindicates(article_51_self_defense__narrow_armed_attack_reading, collective_security_primacy).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the collective-security system that Article 51 defers to: self-defense runs only until the Council takes measures necessary to maintain international peace and security. A narrow trigger pushes unilateral force back under its authority, which it collects as primacy over decisions about force. It is constrained by the veto, which often leaves it unable to act, and it can always authorize force under Chapter VII, the one route that does not require an armed attack.
narrative_ontology:constraint_stakeholder(article_51_self_defense__narrow_armed_attack_reading, un_security_council, beneficiary,
    institutional, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(article_51_self_defense__narrow_armed_attack_reading, un_security_council, agenda_setter).

% Rely on the prohibition of force as their main protection. Under this reading a powerful state cannot lawfully strike them unless an armed attack is attributable to them, so they are shielded even when non-state groups operate from their soil. They have little enforcement capacity of their own: the protection holds only while powerful states and institutions keep accepting the norm, and they cannot leave the international system that houses it.
narrative_ontology:constraint_stakeholder(article_51_self_defense__narrow_armed_attack_reading, weaker_states, beneficiary,
    moderate, generational, constrained, global).

% Bear the constraint's cost: they may use force against a non-state attack only if it is attributable to a state, otherwise they must seek Security Council authorization or absorb the risk. They hold far more military capacity than any other seat, and they press continuously for a wider trigger, sometimes acting without clear attribution and paying legitimacy costs for it. Their exit is interpretive rather than physical: they can argue about what counts as attribution or imminence, but they cannot leave the framework that makes their force defensible.
narrative_ontology:constraint_stakeholder(article_51_self_defense__narrow_armed_attack_reading, powerful_military_states, payer,
    powerful, biographical, constrained, global).

% Live where non-state armed groups operate and have no legal standing. Because the trigger runs through host-state attribution, protection depends on a state's consent or capacity, and an attack on them does not itself open the door to a response. They bear the cost of the constraint's restraint, and their only exit is flight.
narrative_ontology:constraint_stakeholder(article_51_self_defense__narrow_armed_attack_reading, populations_under_nonstate_threat, payer,
    powerless, biographical, trapped, local).

% Have no seat in the legal conversation: they are classified as criminals or as parties to non-international conflict rather than as subjects who could invoke or contest Article 51. The attribution requirement incidentally protect them from external force where no state link exists, though that protection is a side effect of a doctrine aimed at states rather than a recognition of them.
narrative_ontology:constraint_stakeholder(article_51_self_defense__narrow_armed_attack_reading, non_state_armed_groups, excluded,
    organized, biographical, constrained, regional).

% Adjudicates disputes between states over the use of force and supplies the reading's clearest jurisprudence. It has no enforcement power of its own and states can decline its jurisdiction, so its authority depends on whether its reasoning is taken up by the parties and by other institutions.
narrative_ontology:constraint_stakeholder(article_51_self_defense__narrow_armed_attack_reading, international_court_of_justice, observer,
    institutional, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(article_51_self_defense__narrow_armed_attack_reading, diffuse).
narrative_ontology:fixing_cost_class(article_51_self_defense__narrow_armed_attack_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared, bright-line standard for when unilateral force is permissible: an armed attack attributable to a state. That standard lets states distinguish defense from aggression without case-by-case adjudication, reduces escalation risk, preserves the Security Council as the collective decision point, and gives potential target states a stable expectation that force will not be used against them for the conduct of groups they do not control.
% TRANSFER_FUNCTION: Moves strategic freedom from the states with the most military capacity to the states and institutions that rely on legal restraint: powerful states give up the option of unilateral response to non-state threats, potential target states receive protection from attack, and the Security Council and the ICJ receive decision and interpretive authority they would not hold if force were discretionary.
% ABSENT_VOICES: Non-state armed groups and the populations under their control have no seat: the groups are classified as criminals or conflict parties rather than participants who could invoke or contest Article 51, and civilian victims appear only indirectly, through the host state's consent or capacity. States that shelter non-state groups also collect the protection without having to defend it openly.
% DISAPPEARANCE_RATIONALE: If the narrow trigger vanished overnight, militarily capable states would answer non-state attacks directly and the attribution question would lose its legal force; the Security Council would lose primacy over decisions about force, the ICJ's self-defense jurisprudence would become obsolete, and states hosting non-state groups would lose their principal protection against external attack. The security system would reorganize around unilateral threat assessment rather than around an armed-attack trigger.
% FOUNDING_PROBLEM: The Charter needed a rule that preserved the inherent right of self-defense without leaving unilateral force discretionary: states must be able to defend themselves before the Security Council can act, but an open-ended right of self-preservation had historically justified almost any use of force. The trigger was meant to confine the right to clear cases and to subordinate it to collective security.
% FOUNDING_PROBLEM_CORROBORATION: The ICJ attests the problem from the bench, reaffirming the armed-attack requirement in Nicaragua (1986), Oil Platforms (2003), the Wall advisory opinion (2004) and Armed Activities (2005); the General Assembly attests it from the Charter record, including the 1970 Friendly Relations Declaration. Powerful states and their legal advisers attest the opposite: that the founding problem has shifted to non-state violence and that an inter-state trigger no longer fits it, citing post-2001 practice. No attestation is dispositive; the record is genuinely split.
narrative_ontology:disappearance_verdict(article_51_self_defense__narrow_armed_attack_reading, world_rearranges).
narrative_ontology:founding_problem_status(article_51_self_defense__narrow_armed_attack_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(article_51_self_defense__narrow_armed_attack_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(article_51_self_defense__narrow_armed_attack_reading, 'none', 1).
narrative_ontology:epsilon_provenance(article_51_self_defense__narrow_armed_attack_reading, 0.45, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(article_51_self_defense__narrow_armed_attack_reading_tests).
:- end_tests(article_51_self_defense__narrow_armed_attack_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored from what the constraint's operation looks like, not from the claim. Extractiveness is moderate (0.45): the reading is protective for most states most of the time, but it concentrates real costs on the states with the most military capacity and on populations exposed to non-state violence, and those costs rise as non-state conflict becomes more common. Suppression is 0.55: the norm operates through legitimacy, reciprocal expectation, Security Council authority and the cost of being seen as an aggressor, not through centralized coercion, so powerful states can act around it when they carry a justification. Theater is 0.35: legal argumentation remains functional (even great powers frame force as Article 51 or collective self-defense) but a growing share of the argumentative activity is post-hoc justification. Accessibility collapse is 0.40 because alternative readings and outright non-compliance remain available; resistance is 0.58 because the states whose freedom is constrained press continuously against the trigger. The claimed type is tangled_rope: the same structure that coordinates states around a shared trigger also distributes asymmetrically, protecting states with non-state groups on their soil while leaving exposed populations dependent on host-state consent or capacity, and it survives only because states, courts and institutions keep arguing for it. The three temporal series share one time grid across the interval so no metric is sampled on a grid another does not use; the series record rising extraction and rising justificatory theater as the threat environment shifts away from inter-state attack. The receipt surface is authored as diffuse because the protective benefit is a non-excludable public good: no seat captures the extraction, the Security Council included, since its authority is itself constrained by the Article 51 exception. Fixing cost is prohibitive: dismantling the trigger would require replacing the collective-security architecture, and the legitimacy cost to any state that abandoned it exceeds what it could gain.
 *
 * PERSPECTIVAL GAP:
 *   From the Security Council and from weaker states the arrangement computes as protection: a rule that keeps force under law and preserves sovereignty. From powerful military states it computes as constraint: a legal ceiling on response whose only exit is interpretive. From populations under non-state threat it computes as a cost with no seat: the rule that protects a host state also delays protection for them. The engine computes these divergences from the structural data; the authored claim does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: weaker_states, protected from force and constrained in exit, sit toward the beneficiary end; un_security_council collects primacy over force decisions and sits toward the beneficiary end as well. Targets: powerful_military_states bear the constraint on their freedom with constrained exit, which keeps them near the target end, and populations_under_nonstate_threat are trapped and sit at the highest directionality. Non-state armed groups are excluded rather than coordinated, and the ICJ is an analytical seat. No overrides are authored: the beneficiary/victim declarations plus exit options already produce the correct directionality, and no seat's structural position is misdescribed by the derivation.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate question is whether the inter-state armed-attack trigger still serves the problem it was built for now that the dominant threats come from non-state actors. The honest answer is contested rather than resolved: the norm still coordinates (states still invoke it, including in the 2022 war in Ukraine), and it still protects host states, but its fit to the threat environment has weakened. The classification prevents two mislabels. Reading it as a snare would treat the protective function as pure cover and miss the genuine coordination that keeps even powerful states arguing inside the frame. Reading it as a rope would treat the asymmetric costs as symmetric benefit and miss that persistence depends on active argumentative enforcement by the states and institutions that gain from it. Tangled rope records both: coordination function and asymmetric extraction through the same structure.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    attribution_standard_ambiguity,
    'What counts as state attribution of a non-state group''s armed attack: effective control, overall control, or toleration of the group''s operations on the state''s territory?',
    'Incident-by-incident comparison of how courts and states apply the standard, alongside the ILC Articles on State Responsibility and the ICJ''s Nicaragua and Bosnian Genocide formulations.',
    'A looser attribution standard narrows the protection this reading gives to states with non-state groups on their soil; a stricter standard widens it and confines force to clear state conduct.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(attribution_standard_ambiguity, empirical, 'The attribution threshold underdetermines how much the narrow reading actually restrains force.').

omega_variable(
    imminence_window,
    'How long may the ''imminent'' window be before force becomes preventive rather than defensive?',
    'Compare the Caroline formulation, the 2002 National Security Strategy, and state justifications in specific crises against the criteria courts and scholars apply.',
    'A broad imminence construction performs most of the work a wider trigger would perform; a strict construction confines force to the eve of an attack.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(imminence_window, conceptual, 'Where restraint ends and prevention begins inside the narrow reading itself.').

omega_variable(
    kernel_reading_under_determination,
    'Is the Article 51 trigger properly read as requiring state attribution of an actual or imminent armed attack, or does the ''inherent right'' language support a wider trigger?',
    'Reading of the Charter text, travaux preparatoires and subsequent practice, with sibling readings instantiated as separate constraints in the same family.',
    'This story reports only the narrow reading: if the wider trigger is correct, the extraction from powerful states here is overstated and the protection of states hosting non-state groups overstated.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(kernel_reading_under_determination, conceptual, 'This constraint is one reading of the article_51_self_defense kernel; the disagreement is located at the trigger condition and its attribution requirement.').

omega_variable(
    sanctuary_protection_benefit,
    'Does the narrow reading''s protection flow to genuinely weaker states, or mainly to states that tolerate non-state armed groups on their territory?',
    'Map incidents where force was withheld or delayed against the host state''s capacity and intent, and compare with incidents where force was used anyway.',
    'If the benefit concentrates on states that shelter or tolerate non-state groups, the beneficiary set in this story is misdescribed and the constraint''s distributional profile changes.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(sanctuary_protection_benefit, empirical, 'Who actually collects the protective benefit.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(article_51_self_defense__narrow_armed_attack_reading, 0, 80).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(arti_tr_t0, article_51_self_defense__narrow_armed_attack_reading, theater_ratio, 0, 0.12).
narrative_ontology:measurement(arti_tr_t15, article_51_self_defense__narrow_armed_attack_reading, theater_ratio, 15, 0.15).
narrative_ontology:measurement(arti_tr_t30, article_51_self_defense__narrow_armed_attack_reading, theater_ratio, 30, 0.2).
narrative_ontology:measurement(arti_tr_t45, article_51_self_defense__narrow_armed_attack_reading, theater_ratio, 45, 0.22).
narrative_ontology:measurement(arti_tr_t60, article_51_self_defense__narrow_armed_attack_reading, theater_ratio, 60, 0.28).
narrative_ontology:measurement(arti_tr_t70, article_51_self_defense__narrow_armed_attack_reading, theater_ratio, 70, 0.32).
narrative_ontology:measurement(arti_tr_t80, article_51_self_defense__narrow_armed_attack_reading, theater_ratio, 80, 0.35).

% Extraction over time
narrative_ontology:measurement(arti_be_t0, article_51_self_defense__narrow_armed_attack_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(arti_be_t15, article_51_self_defense__narrow_armed_attack_reading, base_extractiveness, 15, 0.34).
narrative_ontology:measurement(arti_be_t30, article_51_self_defense__narrow_armed_attack_reading, base_extractiveness, 30, 0.38).
narrative_ontology:measurement(arti_be_t45, article_51_self_defense__narrow_armed_attack_reading, base_extractiveness, 45, 0.4).
narrative_ontology:measurement(arti_be_t60, article_51_self_defense__narrow_armed_attack_reading, base_extractiveness, 60, 0.42).
narrative_ontology:measurement(arti_be_t70, article_51_self_defense__narrow_armed_attack_reading, base_extractiveness, 70, 0.44).
narrative_ontology:measurement(arti_be_t80, article_51_self_defense__narrow_armed_attack_reading, base_extractiveness, 80, 0.45).

% Suppression requirement over time
narrative_ontology:measurement(arti_su_t0, article_51_self_defense__narrow_armed_attack_reading, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(arti_su_t15, article_51_self_defense__narrow_armed_attack_reading, suppression_requirement, 15, 0.36).
narrative_ontology:measurement(arti_su_t30, article_51_self_defense__narrow_armed_attack_reading, suppression_requirement, 30, 0.42).
narrative_ontology:measurement(arti_su_t45, article_51_self_defense__narrow_armed_attack_reading, suppression_requirement, 45, 0.48).
narrative_ontology:measurement(arti_su_t60, article_51_self_defense__narrow_armed_attack_reading, suppression_requirement, 60, 0.52).
narrative_ontology:measurement(arti_su_t70, article_51_self_defense__narrow_armed_attack_reading, suppression_requirement, 70, 0.54).
narrative_ontology:measurement(arti_su_t80, article_51_self_defense__narrow_armed_attack_reading, suppression_requirement, 80, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(article_51_self_defense__narrow_armed_attack_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(article_51_self_defense__narrow_armed_attack_reading, article_51_self_defense__expansive_preventive_reading).
narrative_ontology:affects_constraint(article_51_self_defense__narrow_armed_attack_reading, article_51_self_defense__unable_unwilling_doctrine_reading).

% DUAL FORMULATION NOTE:
% This constraint is one member of the article_51_self_defense kernel family. The narrow reading confines the trigger to an actual or imminent armed attack attributable to a state; the expansive reading widens it to non-state and emerging threats; the unable-or-unwilling reading makes host-state incapacity or unwillingness the trigger. The readings share the Charter text but instantiate structurally distinct constraints with different extractiveness and different beneficiary/victim sets, so they are authored as separate linked stories rather than as one story with a measurement parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

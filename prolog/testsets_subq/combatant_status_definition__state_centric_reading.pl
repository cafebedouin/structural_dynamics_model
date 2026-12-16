% ============================================================================
% CONSTRAINT STORY: combatant_status_definition__state_centric_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_combatant_status_definition__state_centric_reading, []).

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
 *   constraint_id: combatant_status_definition__state_centric_reading
 *   human_readable: State-Centric Combatant Status Determination (Geneva Convention III Article 4)
 *   domain: legal/international-humanitarian-law
 *
 * SUMMARY:
 *   Combatant status under the Geneva Conventions is allocated by a closed
 *   list of categories: members of the armed forces of a Party to the
 *   conflict, members of militias and volunteer corps satisfying the four
 *   Article 4A(2) criteria (responsible command, fixed distinctive sign, open
 *   carrying of arms, compliance with the laws of war), and a few
 *   accompanying categories. A fighter who belongs to an organized armed
 *   group without state military organization falls outside the list. On
 *   capture he is not a prisoner of war: he may be held for the duration of
 *   hostilities or prosecuted in a domestic court for acts that would be
 *   lawful for a state soldier, and the tribunal that decides his status is
 *   staffed and run by the detaining power. This story treats that allocation
 *   as one constraint with a real coordination core (a determinate status
 *   line, reciprocal treatment among peers, and the combatant/civilian
 *   distinction it underwrites) and a real asymmetric transfer (criminal
 *   exposure allocated by organizational form rather than by conduct).
 *
 * KEY AGENTS:
 *   - state_armed_forces_personnel: primary beneficiary (organized/constrained) - hold POW immunity and reciprocal protection
 *   - non_state_armed_group_fighters: primary target (powerless/trapped) - bear detention and domestic prosecution for belligerent acts
 *   - detaining_state_governments: agenda setter and seat capturing the exclusion's material gain (institutional/arbitrage)
 *   - civilian_population_in_conflict_zones: beneficiary and payer (powerless/trapped) - protected by distinction rules, exposed when fighters lose the incentive to distinguish
 *   - national_liberation_movements: excluded (organized/constrained) - would contest the membership criterion but do not sit at the status table
 *   - private_military_contractors: payer (moderate/constrained) - no intermediate status category
 *   - international_committee_of_the_red_cross: analytical observer (institutional/analytical)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(combatant_status_definition__state_centric_reading, 0.72).
domain_priors:suppression_score(combatant_status_definition__state_centric_reading, 0.78).
domain_priors:theater_ratio(combatant_status_definition__state_centric_reading, 0.35).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(combatant_status_definition__state_centric_reading, extractiveness, 0.72).
narrative_ontology:constraint_metric(combatant_status_definition__state_centric_reading, suppression_requirement, 0.78).
narrative_ontology:constraint_metric(combatant_status_definition__state_centric_reading, theater_ratio, 0.35).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(combatant_status_definition__state_centric_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(combatant_status_definition__state_centric_reading, resistance, 0.62).

% --- Constraint claim ---
narrative_ontology:constraint_claim(combatant_status_definition__state_centric_reading, tangled_rope).
narrative_ontology:human_readable(combatant_status_definition__state_centric_reading, "State-Centric Combatant Status Determination (Geneva Convention III Article 4)").
narrative_ontology:topic_domain(combatant_status_definition__state_centric_reading, "legal/international-humanitarian-law").

domain_priors:requires_active_enforcement(combatant_status_definition__state_centric_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(combatant_status_definition__state_centric_reading, 'bf28e160-2566-45a5-a97e-cd114f61d175').
narrative_ontology:cs_kernel_codification('bf28e160-2566-45a5-a97e-cd114f61d175', fixed_text).
narrative_ontology:cs_authority_grounding('bf28e160-2566-45a5-a97e-cd114f61d175', practice).
narrative_ontology:cs_interpretation_layer_present('bf28e160-2566-45a5-a97e-cd114f61d175').
narrative_ontology:cs_reading_relation('bf28e160-2566-45a5-a97e-cd114f61d175', combatant_status_definition__national_liberation_reading, forecloses).
narrative_ontology:cs_reading_relation('bf28e160-2566-45a5-a97e-cd114f61d175', combatant_status_definition__functional_protection_reading, influences).
narrative_ontology:cs_axiom('bf28e160-2566-45a5-a97e-cd114f61d175', foundational, state_membership_necessary_for_combatant_status).
narrative_ontology:cs_axiom_status(state_membership_necessary_for_combatant_status, holdable).
narrative_ontology:cs_axiom_grounding('bf28e160-2566-45a5-a97e-cd114f61d175', state_membership_necessary_for_combatant_status, conventional).
narrative_ontology:cs_axiom('bf28e160-2566-45a5-a97e-cd114f61d175', secondary, protection_is_reciprocal_among_state_parties).
narrative_ontology:cs_axiom_status(protection_is_reciprocal_among_state_parties, holdable).
narrative_ontology:cs_axiom_grounding('bf28e160-2566-45a5-a97e-cd114f61d175', protection_is_reciprocal_among_state_parties, conventional).
narrative_ontology:cs_reference_frame('bf28e160-2566-45a5-a97e-cd114f61d175', state_forces_membership_model).
narrative_ontology:cs_drift_state('bf28e160-2566-45a5-a97e-cd114f61d175', contemporary_predominantly_non_international_conflicts, gap(authority_erosion, substantial, false)).
narrative_ontology:cs_created_at('bf28e160-2566-45a5-a97e-cd114f61d175', '').
narrative_ontology:cs_kernel_id(combatant_status_definition__state_centric_reading, combatant_status_definition).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(combatant_status_definition__state_centric_reading, state_armed_forces_personnel).
narrative_ontology:constraint_beneficiary(combatant_status_definition__state_centric_reading, civilian_population_in_conflict_zones).
narrative_ontology:constraint_beneficiary(combatant_status_definition__state_centric_reading, detaining_state_governments).
narrative_ontology:constraint_victim(combatant_status_definition__state_centric_reading, non_state_armed_group_fighters).
narrative_ontology:constraint_victim(combatant_status_definition__state_centric_reading, private_military_contractors).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(combatant_status_definition__state_centric_reading, civilian_population_in_conflict_zones).
narrative_ontology:constraint_vindicates(combatant_status_definition__state_centric_reading, combatant_civilian_distinction).
narrative_ontology:constraint_vindicates(combatant_status_definition__state_centric_reading, reciprocal_pow_protection).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Members of a state's armed forces. When captured by an opposing state they hold prisoner-of-war status: immunity from prosecution for lawful acts of war, humane detention standards, and repatriation at the end of hostilities. Their protection is reciprocal and administered by peer states, and their own military justice system handles their misconduct.
narrative_ontology:constraint_stakeholder(combatant_status_definition__state_centric_reading, state_armed_forces_personnel, beneficiary,
    organized, biographical, constrained, global).

% Fighters of organized armed groups without formal state military organization. When captured they are not prisoners of war: they may be held without charge for the duration of hostilities, or prosecuted in domestic courts for killing or wounding government soldiers, acts for which a captured state soldier faces no criminal liability. Military strength of their group does not convert into legal standing, and group membership follows them into detention.
narrative_ontology:constraint_stakeholder(combatant_status_definition__state_centric_reading, non_state_armed_group_fighters, payer,
    powerless, biographical, trapped, regional).

% The governments that capture, hold, and try fighters. They run the tribunals that determine status, classify a conflict as international or non-international, choose between detention and prosecution, and control the courts that hear the cases. The status gate is largely theirs to administer, and they gain security and legal latitude from the exclusion of non-state fighters.
narrative_ontology:constraint_stakeholder(combatant_status_definition__state_centric_reading, detaining_state_governments, agenda_setter,
    institutional, generational, arbitrage, global).

% People living where fighting happens. They benefit when fighters carry arms openly and wear distinctive signs, because the status rules reward separation from civilians. They also bear the cost when fighters, denied status anyway, have weaker reason to distinguish themselves. Their safety depends on incentives the status line creates for other people's conduct.
narrative_ontology:constraint_stakeholder(combatant_status_definition__state_centric_reading, civilian_population_in_conflict_zones, beneficiary,
    powerless, immediate, trapped, regional).
narrative_ontology:stakeholder_secondary_role(combatant_status_definition__state_centric_reading, civilian_population_in_conflict_zones, payer).

% Organized movements fighting colonial, occupation, or racist regimes. They claim combatant status for their fighters and argue that organizational form should not decide protection. They are not seated in status determination; their legal position is argued through diplomats, treaty review conferences, and the ICRC rather than decided by them.
narrative_ontology:constraint_stakeholder(combatant_status_definition__state_centric_reading, national_liberation_movements, excluded,
    organized, generational, constrained, global).

% Employees of private military companies working for states or corporations. They are civilians unless formally incorporated into a state's armed forces, and they lose civilian protection when they take direct part in hostilities. They can be prosecuted by the state that employs them or by the state where they operate, and the status line offers them no intermediate category.
narrative_ontology:constraint_stakeholder(combatant_status_definition__state_centric_reading, private_military_contractors, payer,
    moderate, biographical, constrained, global).

% The neutral humanitarian institution that visits detainees, publishes legal commentary on status questions, and advocates interpretations of the Geneva Conventions. It cannot determine status or compel release; its influence runs through confidentiality, persuasion, and legal doctrine.
narrative_ontology:constraint_stakeholder(combatant_status_definition__state_centric_reading, international_committee_of_the_red_cross, observer,
    institutional, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(combatant_status_definition__state_centric_reading, detaining_state_governments).
narrative_ontology:fixing_cost_class(combatant_status_definition__state_centric_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Establishes a determinate, reciprocal status line in an anarchic system: it identifies who may be targeted as a fighter, who must be protected when captured, and it gives state forces a stable legal identity so that capture is answered by capture. It also underwrites the combatant/civilian distinction by tying privileged participation to visible markers and responsible command.
% TRANSFER_FUNCTION: Moves legal immunity from prosecution to state-organized fighters and moves criminal liability onto fighters without state organizational membership; it also shifts exposure to violence onto civilians where the distinction incentive is weakened.
% ABSENT_VOICES: Fighters of non-state armed groups who comply with the laws of war, and the movements that claim their status, would argue that conduct rather than organizational form should decide protection. They are not in the room: status is decided by the detaining power's tribunals, and their claims reach legal forums only through the ICRC, human rights bodies, and scholars.
% DISAPPEARANCE_RATIONALE: If the status gate vanished overnight, the detention, prosecution, and repatriation regimes for captured fighters would reorganize within days: state militaries would lose the reciprocal protection they rely on, domestic courts would lose the jurisdictional basis for trying enemy fighters, and detention facilities would have to justify holding people under a different legal framework.
% FOUNDING_PROBLEM: How to regulate violence between organized armed forces without a world sovereign: protect captured soldiers, separate fighters from civilians, and create reciprocal incentives for restraint.
% FOUNDING_PROBLEM_CORROBORATION: State militaries and the ICRC attest that the distinction and reciprocal-protection problems remain live and that Article 4 still addresses them. Human rights tribunals, national liberation movements, and legal scholars outside the beneficiary set attest that the problem has shifted: most contemporary conflicts are non-international and fought by non-state groups, so a status line keyed to state membership no longer matches the violence it was built to regulate.
narrative_ontology:disappearance_verdict(combatant_status_definition__state_centric_reading, world_rearranges).
narrative_ontology:founding_problem_status(combatant_status_definition__state_centric_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(combatant_status_definition__state_centric_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(combatant_status_definition__state_centric_reading, 'none', 1).
narrative_ontology:epsilon_provenance(combatant_status_definition__state_centric_reading, 0.72, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(combatant_status_definition__state_centric_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(combatant_status_definition__state_centric_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(combatant_status_definition__state_centric_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Base extractiveness is 0.72 at the end of the interval because the costliest operation is not detention standards but the legal asymmetry: identical battlefield conduct yields immunity for a state soldier and criminal liability for a non-state fighter, and the asymmetry scales with how many conflicts are fought by non-state groups. Suppression is 0.78 because status determination is administered by the detaining power, with no neutral adjudicator and no enforceable remedy for a wrong determination; that coercion falls primarily on the payer seats rather than on all parties. Theater is moderate at 0.35: review tribunals and humanitarian language are partly functional and partly performative, and the performative share rises as detention outruns adjudication. Accessibility collapse is 0.55 because alternatives exist in doctrine (Common Article 3, AP I, human rights law) but are weakly enforceable inside detention. Resistance is 0.62, from excluded movements, rights litigants, and some domestic courts. The measurement series share one time grid (0, 10, 20, 30, 40, 50, 60) so every examined point carries a value for all three tracked metrics, and the terminal values equal the base_properties scores.
 *
 * PERSPECTIVAL GAP:
 *   From the state-soldier seat the constraint is a protective order: capture is survivable, repatriation is expected, and criminal liability for lawful combat does not arise. From the non-state fighter seat the same structure is a liability regime attached to identity: the same act that is privileged for a soldier is a domestic crime for him, and the tribunal deciding his status is his captor's. From the civilian seat it is double-edged: the distinctive-sign rules reduce the blurring of fighters into civilian space, while denying status to fighters removes their reason to keep carrying arms openly. The engine computes these seat differences from the stakeholder data; the story does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   State armed forces personnel and the civilian population are beneficiaries: protection, reciprocity, and distinction flow to them, with civilians modulated upward in effective extraction by their trapped exit and their exposure. Non-state fighters and private military contractors are the targets: legal immunity is withheld and criminal exposure imposed, near the full-target pole for fighters because they are trapped and group membership is identity-marking. Detaining governments hold the administrative role and are the seat to which the exclusion's gain accrues, placing them on the beneficiary side despite setting the agenda. National liberation movements are excluded rather than coordinated, and the ICRC sits analytically: neither collecting nor paying.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification separates coordination from extraction rather than collapsing one into the other. Calling the constraint pure extraction would mislabel a genuine function: the status line gives states a workable, reciprocal answer to who is a fighter and who is protected, and the distinction rule it underwrites has real protective value. Calling it pure coordination would mislabel the asymmetric consequence: a fighter who complies with the laws of war can be prosecuted for lawful belligerency while his state counterpart cannot. Tangled rope carries both. On the genealogy question, the arrangement was built for inter-state warfare and persists into an era where most fighting is non-international; whether its founding problem is live or dead is contested between the states and ICRC that attest the distinction problem remains and the scholars, tribunals, and movements that attest the problem has changed shape. The fixing-cost judgment is prohibitive: any fix would require states to extend immunity to fighters they treat as insurgents and criminals, which touches the monopoly on legitimate violence and reciprocal deterrence, and the modest amendments attempted (AP I 1(4), human rights inroads) have not moved the status line itself.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    reading_dependence_of_epsilon,
    'How much of the measured extraction depends on which reading of the combatant_status_definition kernel is adopted?',
    'Compare the sibling readings on the same referent: the national_liberation_reading would extend status to organized self-determination fighters (lowering their extraction), and the functional_protection_reading would decouple protection from status (lowering extraction for all detainees irrespective of membership).',
    'If either sibling reading were operative, the extraction borne by non-state fighters would fall substantially; the authored extractiveness is therefore a property of this reading, not of the underlying legal facts alone.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(reading_dependence_of_epsilon, conceptual, 'Extractiveness is indexed to the state-centric reading of the combatant status kernel.').

omega_variable(
    compliance_versus_membership_criterion,
    'In practice, does protection track compliance with the laws of war or organizational membership?',
    'Pairwise comparison of outcomes for similarly situated acts: state soldiers prosecuted for lawful combat acts versus non-state fighters prosecuted for the same acts, and compliant versus non-compliant fighters within each category.',
    'If membership dominates, the reading''s coordination justification (an incentive to distinguish and comply) is weakened and the extraction borne by the payer seats is higher than the reading''s own account allows.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(compliance_versus_membership_criterion, empirical, 'Whether conduct or membership governs protection in practice.').

omega_variable(
    civilian_protection_effect_direction,
    'Does denying combatant status to non-state fighters increase or decrease protection for civilians?',
    'Cross-conflict comparison of civilian harm under differing recognition practices, combined with field evidence on whether fighters in unrecognized groups carry arms openly more or less often than recognized ones.',
    'A net protective effect would justify part of the extraction as the price of civilian protection; a net harmful effect would falsify the reading''s claimed function on its own terms.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(civilian_protection_effect_direction, empirical, 'Sign of the civilian-protection effect of status denial.').

omega_variable(
    reciprocity_in_detention_practice,
    'Is the reciprocity the reading invokes actually operative, or do states extend POW protection only to peers?',
    'Audit of status determinations, detention reviews, and repatriation records by detainee origin, comparing state soldiers and non-state fighters held by the same power.',
    'Selective application would narrow the beneficiary set to state militaries and raise effective extraction for everyone else, strengthening the asymmetric-transfer side of the classification.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(reciprocity_in_detention_practice, empirical, 'Whether reciprocity among states is real or selective.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(combatant_status_definition__state_centric_reading, 0, 60).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(comb_tr_t0, combatant_status_definition__state_centric_reading, theater_ratio, 0, 0.12).
narrative_ontology:measurement(comb_tr_t10, combatant_status_definition__state_centric_reading, theater_ratio, 10, 0.15).
narrative_ontology:measurement(comb_tr_t20, combatant_status_definition__state_centric_reading, theater_ratio, 20, 0.18).
narrative_ontology:measurement(comb_tr_t30, combatant_status_definition__state_centric_reading, theater_ratio, 30, 0.22).
narrative_ontology:measurement(comb_tr_t40, combatant_status_definition__state_centric_reading, theater_ratio, 40, 0.27).
narrative_ontology:measurement(comb_tr_t50, combatant_status_definition__state_centric_reading, theater_ratio, 50, 0.31).
narrative_ontology:measurement(comb_tr_t60, combatant_status_definition__state_centric_reading, theater_ratio, 60, 0.35).

% Extraction over time
narrative_ontology:measurement(comb_be_t0, combatant_status_definition__state_centric_reading, base_extractiveness, 0, 0.52).
narrative_ontology:measurement(comb_be_t10, combatant_status_definition__state_centric_reading, base_extractiveness, 10, 0.55).
narrative_ontology:measurement(comb_be_t20, combatant_status_definition__state_centric_reading, base_extractiveness, 20, 0.58).
narrative_ontology:measurement(comb_be_t30, combatant_status_definition__state_centric_reading, base_extractiveness, 30, 0.62).
narrative_ontology:measurement(comb_be_t40, combatant_status_definition__state_centric_reading, base_extractiveness, 40, 0.66).
narrative_ontology:measurement(comb_be_t50, combatant_status_definition__state_centric_reading, base_extractiveness, 50, 0.69).
narrative_ontology:measurement(comb_be_t60, combatant_status_definition__state_centric_reading, base_extractiveness, 60, 0.72).

% Suppression requirement over time
narrative_ontology:measurement(comb_su_t0, combatant_status_definition__state_centric_reading, suppression_requirement, 0, 0.52).
narrative_ontology:measurement(comb_su_t10, combatant_status_definition__state_centric_reading, suppression_requirement, 10, 0.58).
narrative_ontology:measurement(comb_su_t20, combatant_status_definition__state_centric_reading, suppression_requirement, 20, 0.62).
narrative_ontology:measurement(comb_su_t30, combatant_status_definition__state_centric_reading, suppression_requirement, 30, 0.66).
narrative_ontology:measurement(comb_su_t40, combatant_status_definition__state_centric_reading, suppression_requirement, 40, 0.72).
narrative_ontology:measurement(comb_su_t50, combatant_status_definition__state_centric_reading, suppression_requirement, 50, 0.75).
narrative_ontology:measurement(comb_su_t60, combatant_status_definition__state_centric_reading, suppression_requirement, 60, 0.78).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(combatant_status_definition__state_centric_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(combatant_status_definition__state_centric_reading, combatant_status_definition__national_liberation_reading).
narrative_ontology:affects_constraint(combatant_status_definition__state_centric_reading, combatant_status_definition__functional_protection_reading).

% DUAL FORMULATION NOTE:
% Constraint family for the combatant_status_definition kernel. This state-centric reading is the upstream, most established statement of the status line; the national-liberation reading contests the membership criterion and the functional-protection reading contests whether status should govern protection at all. The upstream reading influences the downstream ones because its exclusions are the facts they respond to, and the family members share a referent while authoring different extractiveness values.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

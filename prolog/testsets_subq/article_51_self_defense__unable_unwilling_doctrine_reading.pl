% ============================================================================
% CONSTRAINT STORY: article_51_self_defense__unable_unwilling_doctrine_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-15
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_article_51_self_defense__unable_unwilling_doctrine_reading, []).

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
 *   constraint_id: article_51_self_defense__unable_unwilling_doctrine_reading
 *   human_readable: Article 51 Self-Defense: Unable-or-Unwilling Host State Doctrine
 *   domain: international_law/security_studies
 *
 * SUMMARY:
 *   Article 51 of the UN Charter preserves the 'inherent right of
 *   self-defence' after an armed attack. This constraint is one reading of
 *   that kernel: the unable-or-unwilling doctrine, under which force may be
 *   used against a non-state armed group in a host state's territory when the
 *   host state cannot or will not suppress the threat. It sits between the
 *   narrow state-attribution reading and the expansive preventive reading: an
 *   actual non-state armed attack is still required, but the attack need not
 *   be attributable to the host state, because host-state failure substitutes
 *   for attribution. The doctrine crystallized in post-9/11 practice (UNSC
 *   Resolutions 1368 and 1373; Afghanistan 2001, then Pakistan, Yemen,
 *   Somalia, Syria, Iraq). Its coordination function is real: it gives states
 *   a legal path against sanctuary-based groups and shields host states that
 *   do police their territory. Its extraction is also real: host-state
 *   sovereignty is bypassed, the determination is unilateral, and civilian
 *   populations bear the lethal risk. The three readings are authored as
 *   separate constraints in a family, each with its own epsilon, not as one
 *   constraint with a measurement parameter.
 *
 * KEY AGENTS:
 *   - intervening_states: agenda setter and beneficiary (powerful/arbitrage) - makes the unable-or-unwilling determination and uses the force
 *   - host_states: primary target of the sovereignty bypass (moderate/constrained) - bears the costs and protests without a veto
 *   - affected_civilian_populations: target of the lethal risk (powerless/trapped) - no seat in the determination
 *   - non_state_armed_group_members: designated threat class (powerless/constrained) - the object of the authorized force
 *   - un_security_council: excluded authority (institutional/constrained) - its Chapter VII authorization role is bypassed
 *   - international_jurists: analytical observer (analytical/analytical) - interprets Article 51 without enforcement power
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(article_51_self_defense__unable_unwilling_doctrine_reading, 0.6).
domain_priors:suppression_score(article_51_self_defense__unable_unwilling_doctrine_reading, 0.7).
domain_priors:theater_ratio(article_51_self_defense__unable_unwilling_doctrine_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(article_51_self_defense__unable_unwilling_doctrine_reading, extractiveness, 0.6).
narrative_ontology:constraint_metric(article_51_self_defense__unable_unwilling_doctrine_reading, suppression_requirement, 0.7).
narrative_ontology:constraint_metric(article_51_self_defense__unable_unwilling_doctrine_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(article_51_self_defense__unable_unwilling_doctrine_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(article_51_self_defense__unable_unwilling_doctrine_reading, resistance, 0.5).

% --- Constraint claim ---
narrative_ontology:constraint_claim(article_51_self_defense__unable_unwilling_doctrine_reading, tangled_rope).
narrative_ontology:human_readable(article_51_self_defense__unable_unwilling_doctrine_reading, "Article 51 Self-Defense: Unable-or-Unwilling Host State Doctrine").
narrative_ontology:topic_domain(article_51_self_defense__unable_unwilling_doctrine_reading, "international_law/security_studies").

domain_priors:requires_active_enforcement(article_51_self_defense__unable_unwilling_doctrine_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(article_51_self_defense__unable_unwilling_doctrine_reading, 'ee5e7617-a83b-4cb8-9936-f9870141eb42').
narrative_ontology:cs_kernel_codification('ee5e7617-a83b-4cb8-9936-f9870141eb42', fixed_text).
narrative_ontology:cs_authority_grounding('ee5e7617-a83b-4cb8-9936-f9870141eb42', distributed).
narrative_ontology:cs_reading_relation('ee5e7617-a83b-4cb8-9936-f9870141eb42', article_51_self_defense__narrow_armed_attack_reading, coexists_with).
narrative_ontology:cs_reading_relation('ee5e7617-a83b-4cb8-9936-f9870141eb42', article_51_self_defense__expansive_preventive_reading, influences).
narrative_ontology:cs_axiom('ee5e7617-a83b-4cb8-9936-f9870141eb42', foundational, host_state_failure_substitutes_for_state_attribution).
narrative_ontology:cs_axiom_status(host_state_failure_substitutes_for_state_attribution, holdable).
narrative_ontology:cs_axiom_grounding('ee5e7617-a83b-4cb8-9936-f9870141eb42', host_state_failure_substitutes_for_state_attribution, conventional).
narrative_ontology:cs_axiom('ee5e7617-a83b-4cb8-9936-f9870141eb42', foundational, unilateral_response_requires_armed_attack_occurrence).
narrative_ontology:cs_axiom_status(unilateral_response_requires_armed_attack_occurrence, holdable).
narrative_ontology:cs_axiom_grounding('ee5e7617-a83b-4cb8-9936-f9870141eb42', unilateral_response_requires_armed_attack_occurrence, instrumental).
narrative_ontology:cs_reference_frame('ee5e7617-a83b-4cb8-9936-f9870141eb42', inherent_right_including_sanctuary_response).
narrative_ontology:cs_drift_state('ee5e7617-a83b-4cb8-9936-f9870141eb42', contemporary_targeted_killing_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('ee5e7617-a83b-4cb8-9936-f9870141eb42', '').
narrative_ontology:cs_kernel_id(article_51_self_defense__unable_unwilling_doctrine_reading, article_51_self_defense).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(article_51_self_defense__unable_unwilling_doctrine_reading, intervening_states).
narrative_ontology:constraint_victim(article_51_self_defense__unable_unwilling_doctrine_reading, host_states).
narrative_ontology:constraint_victim(article_51_self_defense__unable_unwilling_doctrine_reading, affected_civilian_populations).
narrative_ontology:constraint_victim(article_51_self_defense__unable_unwilling_doctrine_reading, non_state_armed_group_members).
narrative_ontology:constraint_vindicates(article_51_self_defense__unable_unwilling_doctrine_reading, article_51_applies_to_non_state_armed_attacks).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% States that invoke the doctrine to use force in another state's territory against a non-state armed group. They make the inability-or-unwillingness determination themselves, through legal advisers and targeting committees, and report to the Security Council after acting. What flows to them is freedom of action, the strategic effect of disrupting the group, and domestic-political credit for responding to attacks; what flows from them is lethal force and the legal precedent. Exit is easy in the arbitrage sense: they can choose among legal framings (host consent, Article 51, unable/unwilling, imminence) or stop invoking the doctrine, and their exposure is reputational rather than coercive.
narrative_ontology:constraint_stakeholder(article_51_self_defense__unable_unwilling_doctrine_reading, intervening_states, agenda_setter,
    powerful, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(article_51_self_defense__unable_unwilling_doctrine_reading, intervening_states, beneficiary).

% Territorial states whose consent is bypassed. Governments protest strikes and incursions, pass parliamentary resolutions, and summon ambassadors, but they are usually unable or unwilling to suppress the group, and open confrontation with the intervening state is riskier than protest. They are cast as 'unable or unwilling' whether or not they agree with the characterization, and their sovereignty is the resource the doctrine spends. Exit is constrained: they cannot leave the international legal system, and resistance risks escalation.
narrative_ontology:constraint_stakeholder(article_51_self_defense__unable_unwilling_doctrine_reading, host_states, payer,
    moderate, biographical, constrained, national).

% People living where the force is used. They bear the lethal risk of the doctrine's application, including mis-targeting and the indirect effects of displacement, and they have no seat in the determination of whether their state is able or willing. Displacement is the only exit and is often impossible; their horizon is biographical and their scope local.
narrative_ontology:constraint_stakeholder(article_51_self_defense__unable_unwilling_doctrine_reading, affected_civilian_populations, payer,
    powerless, biographical, trapped, local).

% Members of the groups designated as the threat. They are the object of the authorized force and supply the armed attack that triggers the doctrine. Individuals can sometimes surrender, disperse, or flee, so exit is constrained rather than closed, but the group as a class is the target. Their horizon is immediate.
narrative_ontology:constraint_stakeholder(article_51_self_defense__unable_unwilling_doctrine_reading, non_state_armed_group_members, payer,
    powerless, immediate, constrained, local).

% Receives Article 51 reports and holds the Charter's collective-security authority. Its Chapter VII authorization role is bypassed when a state acts first and reports later, and its Permanent Members include the same states that intervene, so it neither authorizes nor restrains consistently. It has no exit from the Charter arrangement; its options are constrained by the veto structure.
narrative_ontology:constraint_stakeholder(article_51_self_defense__unable_unwilling_doctrine_reading, un_security_council, excluded,
    institutional, generational, constrained, global).

% Courts and scholars who interpret Article 51. The ICJ has been skeptical (Nicaragua 1986; Armed Activities 2005), while many academic commentators treat unable/unwilling as settled post-9/11 practice. They have no enforcement power; their authority is interpretive and their exit is analytical.
narrative_ontology:constraint_stakeholder(article_51_self_defense__unable_unwilling_doctrine_reading, international_jurists, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(article_51_self_defense__unable_unwilling_doctrine_reading, intervening_states).
narrative_ontology:fixing_cost_class(article_51_self_defense__unable_unwilling_doctrine_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: The doctrine supplies a legal basis for using force against a transnational armed group operating from a sanctuary state, without requiring the host state's consent or attributing the group's attack to the host. It also preserves the ordinary rule for host states that do police their territory: force is justified only after the host state fails, which gives capable and willing host states a shield against intervention.
% TRANSFER_FUNCTION: It moves the decision to use force, and the lethal risk that accompanies it, from the host state's consent (or the Security Council's authorization) to the intervening state's own determination. It also transfers the burden of demonstrating ability and willingness onto the host state's record, which the host state does not control.
% ABSENT_VOICES: Host-state governments and the populations under strike are the most directly affected but have no seat in the determination; the Security Council's authorization function is bypassed by self-judged invocation; the ICJ's narrow reading and global-south scholars are marginalized in practice. They would argue that 'unable or unwilling' is a self-certification and that the doctrine converts sovereignty into a variable the powerful state sets.
% DISAPPEARANCE_RATIONALE: Without the doctrine, and with the narrow attribution reading governing, counterterrorism operations in Pakistan, Yemen, Somalia, Syria, and Iraq would require host consent or Council authorization. Strikes would contract sharply, host states would regain veto leverage, and states would have to either attribute attacks to host states (with the escalation risk that entails) or forgo force. Military practice, alliance bargaining, and the legal-justification apparatus would all reorganize.
% FOUNDING_PROBLEM: Transnational non-state armed groups with external sanctuaries: after 9/11, the Security Council recognized self-defense against terrorism (Resolutions 1368 and 1373), but the state-attribution requirement left states unable to respond when the host state could not or would not suppress the threat.
% FOUNDING_PROBLEM_CORROBORATION: Intervening states (US, Turkey, Israel, Kenya, Colombia) attest the problem is live, citing active sanctuaries. Host-state governments (Pakistan, Iraq, Syria, Yemen) attest the determinations are self-serving, and the ICJ has never endorsed the doctrine (Nicaragua 1986; Armed Activities 2005). Independent scholars split between treating it as settled practice and as cover for great-power force. No authority outside the intervening-state beneficiary set corroborates the doctrine's necessity.
narrative_ontology:disappearance_verdict(article_51_self_defense__unable_unwilling_doctrine_reading, world_rearranges).
narrative_ontology:founding_problem_status(article_51_self_defense__unable_unwilling_doctrine_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(article_51_self_defense__unable_unwilling_doctrine_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(article_51_self_defense__unable_unwilling_doctrine_reading, 'none', 1).
narrative_ontology:epsilon_provenance(article_51_self_defense__unable_unwilling_doctrine_reading, 0.6, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(article_51_self_defense__unable_unwilling_doctrine_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(article_51_self_defense__unable_unwilling_doctrine_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(article_51_self_defense__unable_unwilling_doctrine_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.60: the doctrine's direct transfer is the right to use lethal force in another state's territory, plus the political gains of appearing responsive. Suppression is 0.70: the host state has no veto and no adjudicative forum; the determination is made by the state that acts, and Article 51's reporting requirement is post hoc. Theater is 0.45: the counterterrorism function is genuine, but the unable/unwilling determination is often a legal conclusion attached to an operational decision rather than an independent inquiry, and the distinction between 'willing but incapable' and 'unwilling' is rarely tested. Accessibility collapse is 0.55: consent and Security Council authorization remain available in principle, but veto politics and host-state fragility make them unreliable. Resistance is 0.50: host-state protests, ICJ skepticism, and scholarly criticism are real but have not constrained practice. The claim (tangled_rope) and the metrics are authored independently: the claim records that a genuine coordination function coexists with asymmetric extraction; the metrics describe how much.
 *
 * PERSPECTIVAL GAP:
 *   From the intervening state's seat the doctrine is a coordination achievement: it supplies a legal basis where the host is a sanctuary and avoids a wider war with the host state. From the host state's seat it is a sovereignty bypass dressed as a capacity test the host never gets to contest. From the civilian seat it is the arrival of lethal force under a label. The engine computes these per-seat classifications from the declared structural data; the claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Intervening states are the declared beneficiary: they make the determination, use the force, and capture the strategic, legal, and domestic-political gains; their exit is arbitrage because they can choose among legal framings and can stop invoking the doctrine. Host states, civilian populations, and the armed group are the declared victims: costs flow to them. Host states have constrained exit (they cannot leave the legal system and confrontation escalates), civilians are trapped (displacement is the only exit), and the armed group is constrained (individuals may surrender or flee; the group is the target class). Beneficiary/payer declarations plus exit options are what the engine reads; no override is needed.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint is not a piton: the function is live (states actually respond to attacks) and there is a concentrated beneficiary that maintains it. The risk runs the other way: the coordination function (sanctuary response) may be outliving the conditions that justified its narrow form, as practice drifts toward preventive claims. The R5 genealogy records the founding problem as contested rather than dead, and the disappearance verdict is world_rearranges, so the mismatch consumer should not flag a zombie. Calling the doctrine pure extraction would mislabel the sanctuary problem; calling it pure coordination would mislabel the sovereignty bypass.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement among the readings of article_51_self_defense located?',
    'Comparative structural analysis of the sibling readings: narrow_armed_attack_reading (state attribution required), unable_unwilling_doctrine_reading (host-state failure substitutes), expansive_preventive_reading (anticipated threats included).',
    'If the readings differ only in the trigger condition, they can coexist as doctrinal tracks; if they differ in beneficiary structure, they are separate constraints in the family.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Committer-frame note: this constraint is one reading of kernel article_51_self_defense.').

omega_variable(
    unable_unwilling_reviewability,
    'Who determines whether a host state is unable or unwilling, and is that determination reviewable by any body?',
    'Survey of state practice and ICJ jurisdiction: has any court or Council organ ever reviewed a determination? Evidence from Afghanistan 2001, Colombia/Ecuador 2008, Turkey/Iraq, and US drone operations.',
    'If the determination is unilateral and unreviewable, effective suppression is nearer the authored 0.70 and the extraction is one-sided; if a genuine review practice existed, directionality would shift toward symmetric for host states.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(unable_unwilling_reviewability, empirical, 'Whether ''unable or unwilling'' is a test or a self-certification.').

omega_variable(
    consent_or_authorization_counterfactual,
    'Absent the doctrine, would host-state consent or Security Council authorization have been available for the same operations?',
    'Case-by-case reconstruction: whether host states consented (Iraq basing, Somalia''s requests, Syrian consent for some strikes) or whether Council action was blocked.',
    'If consent or authorization would usually have been available, the doctrine''s coordination function is thin and extraction dominates; if they were usually unavailable, the doctrine is doing real coordination work.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(consent_or_authorization_counterfactual, empirical, 'Whether the doctrine solves a real collective-action problem or supplies cover.').

omega_variable(
    host_state_agency_ambiguity,
    'Is ''unwilling'' a finding about the host state''s choices or a label for the intervening state''s political preferences?',
    'Documented host-state conduct: offers to police, capability assessments, and whether the intervening state engaged with offered alternatives.',
    'If unwillingness tracks policy disagreement rather than incapacity or bad faith, the extraction from host states is higher and the coordination story thinner.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(host_state_agency_ambiguity, conceptual, 'Whether unwillingness is a genuine finding or a cover label.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(article_51_self_defense__unable_unwilling_doctrine_reading, 0, 25).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(arti_tr_t0, article_51_self_defense__unable_unwilling_doctrine_reading, theater_ratio, 0, 0.22).
narrative_ontology:measurement(arti_tr_t5, article_51_self_defense__unable_unwilling_doctrine_reading, theater_ratio, 5, 0.26).
narrative_ontology:measurement(arti_tr_t10, article_51_self_defense__unable_unwilling_doctrine_reading, theater_ratio, 10, 0.31).
narrative_ontology:measurement(arti_tr_t15, article_51_self_defense__unable_unwilling_doctrine_reading, theater_ratio, 15, 0.36).
narrative_ontology:measurement(arti_tr_t20, article_51_self_defense__unable_unwilling_doctrine_reading, theater_ratio, 20, 0.41).
narrative_ontology:measurement(arti_tr_t25, article_51_self_defense__unable_unwilling_doctrine_reading, theater_ratio, 25, 0.45).

% Extraction over time
narrative_ontology:measurement(arti_be_t0, article_51_self_defense__unable_unwilling_doctrine_reading, base_extractiveness, 0, 0.42).
narrative_ontology:measurement(arti_be_t5, article_51_self_defense__unable_unwilling_doctrine_reading, base_extractiveness, 5, 0.47).
narrative_ontology:measurement(arti_be_t10, article_51_self_defense__unable_unwilling_doctrine_reading, base_extractiveness, 10, 0.52).
narrative_ontology:measurement(arti_be_t15, article_51_self_defense__unable_unwilling_doctrine_reading, base_extractiveness, 15, 0.56).
narrative_ontology:measurement(arti_be_t20, article_51_self_defense__unable_unwilling_doctrine_reading, base_extractiveness, 20, 0.59).
narrative_ontology:measurement(arti_be_t25, article_51_self_defense__unable_unwilling_doctrine_reading, base_extractiveness, 25, 0.6).

% Suppression requirement over time
narrative_ontology:measurement(arti_su_t0, article_51_self_defense__unable_unwilling_doctrine_reading, suppression_requirement, 0, 0.48).
narrative_ontology:measurement(arti_su_t5, article_51_self_defense__unable_unwilling_doctrine_reading, suppression_requirement, 5, 0.54).
narrative_ontology:measurement(arti_su_t10, article_51_self_defense__unable_unwilling_doctrine_reading, suppression_requirement, 10, 0.6).
narrative_ontology:measurement(arti_su_t15, article_51_self_defense__unable_unwilling_doctrine_reading, suppression_requirement, 15, 0.65).
narrative_ontology:measurement(arti_su_t20, article_51_self_defense__unable_unwilling_doctrine_reading, suppression_requirement, 20, 0.68).
narrative_ontology:measurement(arti_su_t25, article_51_self_defense__unable_unwilling_doctrine_reading, suppression_requirement, 25, 0.7).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(article_51_self_defense__unable_unwilling_doctrine_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(article_51_self_defense__unable_unwilling_doctrine_reading, article_51_self_defense__narrow_armed_attack_reading).
narrative_ontology:affects_constraint(article_51_self_defense__unable_unwilling_doctrine_reading, article_51_self_defense__expansive_preventive_reading).

% DUAL FORMULATION NOTE:
% Article 51 is decomposed into three readings with distinct epsilon values and distinct beneficiary/victim structures: narrow_armed_attack_reading (state attribution; minimal force, high restraint), unable_unwilling_doctrine_reading (moderate extraction; host-state sovereignty bypassed after a non-state attack), and expansive_preventive_reading (highest extraction; force before an attack). The family is linked so contamination analysis can propagate. The readings share the kernel text but not a measurement basis: each has its own epsilon.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

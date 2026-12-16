% ============================================================================
% CONSTRAINT STORY: geneva_conventions_1949__humanitarian_ceiling_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_geneva_conventions_1949__humanitarian_ceiling_reading, []).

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
 *   constraint_id: geneva_conventions_1949__humanitarian_ceiling_reading
 *   human_readable: Geneva Conventions as Absolute Humanitarian Floor (Ceiling Reading)
 *   domain: international_law/armed_conflict/political_philosophy
 *
 * SUMMARY:
 *   The Geneva Conventions of 1949, with their 1977 Protocols, are the
 *   standing legal arrangement for the protection of persons in armed
 *   conflict: wounded and sick combatants, prisoners of war, detainees,
 *   civilians, medical and relief personnel, and occupied populations. This
 *   constraint is the humanitarian ceiling reading of that arrangement, which
 *   holds that the Conventions establish absolute minimums that bind a party
 *   regardless of whether its adversary complies and regardless of
 *   reciprocity. On this reading the floor is not a bargain among
 *   belligerents but a limit on state violence as such: irregular combatants
 *   keep basic protections even without prisoner-of-war status, detainee
 *   treatment does not depend on status determinations, and a state
 *   military's own restraint is owed even when it is not returned.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(geneva_conventions_1949__humanitarian_ceiling_reading, 0.55).
domain_priors:suppression_score(geneva_conventions_1949__humanitarian_ceiling_reading, 0.7).
domain_priors:theater_ratio(geneva_conventions_1949__humanitarian_ceiling_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(geneva_conventions_1949__humanitarian_ceiling_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(geneva_conventions_1949__humanitarian_ceiling_reading, suppression_requirement, 0.7).
narrative_ontology:constraint_metric(geneva_conventions_1949__humanitarian_ceiling_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(geneva_conventions_1949__humanitarian_ceiling_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(geneva_conventions_1949__humanitarian_ceiling_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(geneva_conventions_1949__humanitarian_ceiling_reading, tangled_rope).
narrative_ontology:human_readable(geneva_conventions_1949__humanitarian_ceiling_reading, "Geneva Conventions as Absolute Humanitarian Floor (Ceiling Reading)").
narrative_ontology:topic_domain(geneva_conventions_1949__humanitarian_ceiling_reading, "international_law/armed_conflict/political_philosophy").

domain_priors:requires_active_enforcement(geneva_conventions_1949__humanitarian_ceiling_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(geneva_conventions_1949__humanitarian_ceiling_reading, '7b4c12e7-2a5c-4339-a5c3-6022968281af').
narrative_ontology:cs_kernel_codification('7b4c12e7-2a5c-4339-a5c3-6022968281af', fixed_text).
narrative_ontology:cs_authority_grounding('7b4c12e7-2a5c-4339-a5c3-6022968281af', lineage).
narrative_ontology:cs_interpretation_layer_present('7b4c12e7-2a5c-4339-a5c3-6022968281af').
narrative_ontology:cs_reading_relation('7b4c12e7-2a5c-4339-a5c3-6022968281af', geneva_conventions_1949__conditional_reciprocity_reading, forecloses).
narrative_ontology:cs_reading_relation('7b4c12e7-2a5c-4339-a5c3-6022968281af', geneva_conventions_1949__security_maximization_reading, influences).
narrative_ontology:cs_axiom('7b4c12e7-2a5c-4339-a5c3-6022968281af', foundational, humanitarian_minimum_binds_irrespective_of_adversary_compliance).
narrative_ontology:cs_axiom_status(humanitarian_minimum_binds_irrespective_of_adversary_compliance, holdable).
narrative_ontology:cs_axiom_grounding('7b4c12e7-2a5c-4339-a5c3-6022968281af', humanitarian_minimum_binds_irrespective_of_adversary_compliance, deontological).
narrative_ontology:cs_axiom('7b4c12e7-2a5c-4339-a5c3-6022968281af', secondary, detainee_protection_independent_of_lawful_combatant_status).
narrative_ontology:cs_axiom_status(detainee_protection_independent_of_lawful_combatant_status, holdable).
narrative_ontology:cs_axiom_grounding('7b4c12e7-2a5c-4339-a5c3-6022968281af', detainee_protection_independent_of_lawful_combatant_status, conventional).
narrative_ontology:cs_reference_frame('7b4c12e7-2a5c-4339-a5c3-6022968281af', absolute_unconditional_humanitarian_floor).
narrative_ontology:cs_drift_state('7b4c12e7-2a5c-4339-a5c3-6022968281af', contemporary_asymmetric_conflict, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('7b4c12e7-2a5c-4339-a5c3-6022968281af', '').
narrative_ontology:cs_kernel_id(geneva_conventions_1949__humanitarian_ceiling_reading, geneva_conventions_1949).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(geneva_conventions_1949__humanitarian_ceiling_reading, protected_civilians).
narrative_ontology:constraint_beneficiary(geneva_conventions_1949__humanitarian_ceiling_reading, detainees_and_captured_combatants).
narrative_ontology:constraint_victim(geneva_conventions_1949__humanitarian_ceiling_reading, state_military_forces).
narrative_ontology:constraint_victim(geneva_conventions_1949__humanitarian_ceiling_reading, irregular_combatants).
narrative_ontology:constraint_vindicates(geneva_conventions_1949__humanitarian_ceiling_reading, humanitarian_minimum_nonreciprocity).
narrative_ontology:constraint_vindicates(geneva_conventions_1949__humanitarian_ceiling_reading, common_article_three_minimum_guarantee).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The states that drafted, ratified, and now administer and enforce the Conventions. They make reservations, staff the tribunals, train their forces, and argue over whether a given protection is absolute or conditioned on an adversary's conduct. They are bound by the same text they interpret, and their interpretive choices decide which reading governs in a particular conflict. They carry the legitimacy benefits of the arrangement and the diplomatic cost of its failures.
narrative_ontology:constraint_stakeholder(geneva_conventions_1949__humanitarian_ceiling_reading, high_contracting_parties, agenda_setter,
    institutional, generational, constrained, global).

% The International Committee of the Red Cross: the treaty's custodian, commentator, and principal monitor. It visits detainees, protects and assists affected populations, keeps confidential the abuses it documents, and issues the interpretive commentaries that shape what the text is taken to mean. Its institutional identity is constituted by this custodianship, so it cannot exit the role without ceasing to be what it is; its authority depends on being read as a servant of the floor rather than a party to the conflicts.
narrative_ontology:constraint_stakeholder(geneva_conventions_1949__humanitarian_ceiling_reading, icrc, agenda_setter,
    organized, generational, identity_locked, global).

% The armed forces and legal staffs of the belligerent states. They bear the operating burden of the floor: targeting restrictions, detention standards, mandatory investigations, training, and exposure to war-crimes prosecution. Their restraint is the resource the Conventions spend. They argue the burden is asymmetric in practice, since irregular adversaries blend with civilians and face fewer enforceable obligations, and they press interpretive claims (military necessity, status determinations) that would narrow the floor. They are bound with no meaningful option to leave the regime.
narrative_ontology:constraint_stakeholder(geneva_conventions_1949__humanitarian_ceiling_reading, state_military_forces, payer,
    powerful, biographical, constrained, national).

% The people the floor is meant to shelter from the direct effects of hostilities. They may not be targeted, must be spared disproportionate harm, and must be allowed relief and medical care. They have no exit from the conflict zone and no standing in the interpretive disputes that decide how much protection the floor actually delivers; when the ceiling is read down into necessity, they absorb the difference. They receive the protection the arrangement delivers, unevenly.
narrative_ontology:constraint_stakeholder(geneva_conventions_1949__humanitarian_ceiling_reading, protected_civilians, beneficiary,
    powerless, immediate, trapped, regional).

% Prisoners of war and other persons in a captor's custody. Their protection rests on the floor being read as absolute: humane treatment, judicial guarantees, no coercion to extract information, access by monitors. How much the regime delivers to them depends on the status the captor assigns them, and they have no voice in that assignment; they depend on the captor's classification and on external visitation.
narrative_ontology:constraint_stakeholder(geneva_conventions_1949__humanitarian_ceiling_reading, detainees_and_captured_combatants, beneficiary,
    powerless, biographical, trapped, regional).

% Fighters in non-state armed groups, bound by the Conventions' minimums but not party to the treaties that made them, and never at the table when the readings are argued. Under the ceiling reading they keep basic humanitarian protections even without prisoner-of-war status; in the operating arrangement they are the group whose status is most often contested, whose detention is least protected, and whose non-compliance is the standing argument used to read the floor down for everyone else. They bear the burdens of the floor without receiving its status-based protections.
narrative_ontology:constraint_stakeholder(geneva_conventions_1949__humanitarian_ceiling_reading, irregular_combatants, payer,
    moderate, biographical, constrained, regional).
narrative_ontology:stakeholder_secondary_role(geneva_conventions_1949__humanitarian_ceiling_reading, irregular_combatants, excluded).

% The international, hybrid, and domestic courts that adjudicate violations. They take testimony, fix the meaning of the floor in individual cases, and can convict the individuals who carried out or ordered violations. They are the seat where the reading is enforced against the payer seats, and they are structurally insulated from the risks that the parties in the field carry.
narrative_ontology:constraint_stakeholder(geneva_conventions_1949__humanitarian_ceiling_reading, war_crimes_tribunals, observer,
    institutional, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(geneva_conventions_1949__humanitarian_ceiling_reading, protected_civilians).
narrative_ontology:fixing_cost_class(geneva_conventions_1949__humanitarian_ceiling_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a single shared standard of restraint in armed conflict so that belligerents can predict each other's conduct, medical and relief work can proceed, captured fighters can be held and exchanged humanely, and non-combatants can be distinguished from fighters. It solves a genuine collective-action problem: unilateral restraint is costly, and a common floor lets all parties restrain without surrendering relative advantage.
% TRANSFER_FUNCTION: Moves operational freedom and legal exposure away from belligerents (above all state military forces) and toward protected persons as safety, medical access, and humane custody; it also moves interpretive authority to the states, the ICRC, and the tribunals. The extraction from irregular combatants, whose status and custody are least protected, is transferred to belligerent states as security.
% ABSENT_VOICES: Non-state armed groups are bound by the minimums but were not party to the treaty-making and are not seated at the interpretive table. Conflict-affected populations in non-international conflicts also have no voice in the reading disputes that decide how much of the floor applies to them, since their legal protection is thinner (Common Article 3 and Protocol II rather than the full regime).
% DISAPPEARANCE_RATIONALE: If the Conventions and their interpretive apparatus vanished overnight, the prisoner-of-war regime, the medical-protection regime, and the occupation-law framework would go with them: belligerents would revert to ad hoc reciprocity and captor discretion, hospitals and relief convoys would lose their protected status, and the legal vocabulary that lets tribunals, military lawyers, and the ICRC operate would disappear. Some restraint would persist out of reciprocity and self-interest, but the structure that delivers it would have to be rebuilt.
% FOUNDING_PROBLEM: Industrial interstate warfare produced mass, unaccountable harm to the people it caught: captured soldiers with no guaranteed treatment, wounded left to die, occupied populations with no legal protections, and civilians exposed to total war. The 1949 Conventions, building on the 1864, 1906, and 1929 texts and on the Second World War's experience, were meant to codify minimum protections for persons in the hands of a party to the conflict.
% FOUNDING_PROBLEM_CORROBORATION: Armed conflict continues and continues to produce detainees, wounded, and affected civilians, which independent conflict-casualty research, tribunal records, and the military legal doctrine of states outside the benefiting apparatus all attest. The ICRC also attests that the problem is live, but it sits inside the regime's apparatus, so its testimony is not independent; the corroboration rests on the outside record.
narrative_ontology:disappearance_verdict(geneva_conventions_1949__humanitarian_ceiling_reading, world_rearranges).
narrative_ontology:founding_problem_status(geneva_conventions_1949__humanitarian_ceiling_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(geneva_conventions_1949__humanitarian_ceiling_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(geneva_conventions_1949__humanitarian_ceiling_reading, 'none', 1).
narrative_ontology:epsilon_provenance(geneva_conventions_1949__humanitarian_ceiling_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(geneva_conventions_1949__humanitarian_ceiling_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(geneva_conventions_1949__humanitarian_ceiling_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(geneva_conventions_1949__humanitarian_ceiling_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The metrics describe the arrangement's operation, not the reading's aspiration. Extractiveness is moderate (0.55): the floor spends real operational freedom and legal exposure, mostly from state military forces, and it also legitimates the residual violence it does not prohibit (proportionality permits collateral harm; distinction permits killing fighters), so the governed are not simply protected. Suppression is high (0.70) because the legal framework withdraws legitimacy from open necessity and reciprocity claims even when states act on them: a belligerent can argue necessity, but it must argue it inside the ceiling's vocabulary. Theater is moderate (0.45): reporting ceremonies, national committees, and professed compliance run ahead of delivered protection, yet the protective function is not merely ceremonial, since the prisoner, medical, and occupation regimes deliver concrete structure. Accessibility collapse is partial (0.55) and resistance substantial (0.60) because the alternative justifications remain available in practice and states press them. The measurement series share one time grid so every tracked metric is authored at every examined point; the receipt of the arrangement's gains is assigned to the protected seat, and fixing is classed prohibitive because removal would be costly for every party, including the militaries that bear the floor's burden.
 *
 * PERSPECTIVAL GAP:
 *   From the protected seats (civilians, detainees) the arrangement is a shelter that is often late and unequal: the promise is absolute and the delivery is contingent on the captor's classification and the belligerent's interpretation. From the payer seats (state military forces, irregular combatants) it is a burden that falls unevenly: the state military is legally exposed and operationally restricted, while the irregular is bound by minimums it never consented to and denied the status protections that would make the burden reciprocal. From the agenda-setting seats (states, the ICRC) it is an interpretive responsibility and an authority-conferring structure. The same text computes differently depending on which seat you occupy.
 *
 * DIRECTIONALITY LOGIC:
 *   Protected civilians and prisoners of war are beneficiaries: the floor's restraint is spent on their safety and they bear little of its cost, so their directionality sits near the beneficiary end, though trapped exit keeps them from the full-beneficiary end since they cannot leave the conflict the floor governs. State military forces and irregular combatants are on the target side: the constraint binds their conduct, exposes them to prosecution, and (for irregulars) leaves their status and custody unprotected; constrained exit keeps them near the full-target end. The states administer the constraint and are also bound by it; the ICRC and the tribunals occupy the interpretive and adjudicative seats, accruing authority rather than bearing the floor's costs.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate has not atrophied in the way that would make this a piton: the founding problem (protecting persons in armed conflict) is live, and the protective apparatus still delivers structure that would have to be rebuilt if it vanished. The classification as a hybrid of coordination and extraction rather than pure extraction rests on that delivered coordination: the extraction (military burden, status-based detention) rides on the same structure that protects. If the theater series kept rising while delivered protection fell, the same story would drift toward inert theatrical maintenance or toward legitimacy cover for extraction; the omegas record that fork, and the measurement series are authored so the drift can be dated rather than assumed.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_commitment,
    'This constraint is the humanitarian ceiling reading of the Geneva Conventions kernel; which structural elements would change under a sibling reading, and is the absolute floor the operative commitment rather than a surface interpretation of a conditional text?',
    'Compare the compiled constraint files across the kernel family (humanitarian ceiling, conditional reciprocity, security maximization) provision by provision, and trace which reading the interpretive record (commentaries, tribunals, state practice) actually instantiates in a given conflict.',
    'The sibling readings invert the beneficiary/victim structure: under conditional reciprocity the compliant state becomes the principal victim of an adversary''s non-compliance and protected persons lose their unconditional claim; under security maximization military forces become the beneficiaries of suspended restraint and detainees and civilians the payers. If a sibling were operative, this story''s directionality and type would be those of a different constraint.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_commitment, conceptual, 'Committer structure: one reading of the Geneva Conventions kernel; sibling readings instantiate different constraints from the same text.').

omega_variable(
    reciprocity_residue_in_treaty_structure,
    'Does the Conventions'' own structure retain reciprocal elements (prisoner exchange, the requirement that parties to the conflict be bound, the historical general-participation clause) that make the absolute reading a partial rather than complete description?',
    'Provision-by-provision analysis of the 1949 texts and the 1977 Protocols against the humanitarian-treaty exception in the law of treaties, plus jurisprudence on whether material breach can suspend any Convention obligation.',
    'If reciprocal provisions are structurally load-bearing, the ceiling reading describes the non-derogable core but not the whole regime, and the foreclosure relation to the reciprocity sibling would weaken to coexistence.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(reciprocity_residue_in_treaty_structure, empirical, 'Whether the treaty''s reciprocal provisions leave the absolute reading partial.').

omega_variable(
    compliance_gap_vs_protective_function,
    'Is the measured theater (ceremonial reporting, national committees, professed compliance) a small fraction of a real protective function, or does the compliance gap mean the floor delivers mainly legitimacy rather than protection?',
    'Independent measurement of protection outcomes (civilian casualties in conflicts with and without legal engagement, detainee treatment records, attacks on hospitals) against the volume of legal activity, compared with tribunal enforcement records.',
    'A large gap would move the constraint toward inert theatrical maintenance of an atrophied function or toward legitimacy cover for extraction; a small gap confirms the hybrid coordination/extraction classification.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(compliance_gap_vs_protective_function, empirical, 'Whether compliance ceremonies outrun delivered protection.').

omega_variable(
    necessity_boundary_location,
    'Where does military necessity legitimately operate within the ceiling reading: is it an internal legal exception with a narrow scope, or does its interpretive breadth reintroduce the security maximization reading under the ceiling''s name?',
    'Jurisprudential analysis of necessity clauses (destruction of property, starvation, attacks on dual-use objects) and the proportionality standard, compared across military manuals and court decisions.',
    'If necessity''s scope is broad, the ceiling reading converges with the maximization sibling and its suppression of security rationales is nominal; if narrow, the reading is genuinely distinct.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(necessity_boundary_location, conceptual, 'Boundary between the ceiling reading and military necessity.').

omega_variable(
    receipt_of_gains,
    'Do the gains of the arrangement accrue to protected persons, or to the state parties and the humanitarian legal apparatus as legitimacy and authority?',
    'Trace concrete flows: protection delivered to civilians and detainees versus institutional resources, legitimacy, and interpretive power accruing to states and the ICRC.',
    'If the apparatus captures the gains, the receipt seat changes and the constraint tilts toward pure extraction; if protected persons capture them, the current receipt stands.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(receipt_of_gains, conceptual, 'Who actually receives the arrangement''s gains.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(geneva_conventions_1949__humanitarian_ceiling_reading, 1949, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(gene_tr_t1949, geneva_conventions_1949__humanitarian_ceiling_reading, theater_ratio, 1949, 0.2).
narrative_ontology:measurement(gene_tr_t1960, geneva_conventions_1949__humanitarian_ceiling_reading, theater_ratio, 1960, 0.28).
narrative_ontology:measurement(gene_tr_t1977, geneva_conventions_1949__humanitarian_ceiling_reading, theater_ratio, 1977, 0.3).
narrative_ontology:measurement(gene_tr_t1990, geneva_conventions_1949__humanitarian_ceiling_reading, theater_ratio, 1990, 0.3).
narrative_ontology:measurement(gene_tr_t2001, geneva_conventions_1949__humanitarian_ceiling_reading, theater_ratio, 2001, 0.38).
narrative_ontology:measurement(gene_tr_t2014, geneva_conventions_1949__humanitarian_ceiling_reading, theater_ratio, 2014, 0.43).
narrative_ontology:measurement(gene_tr_t2025, geneva_conventions_1949__humanitarian_ceiling_reading, theater_ratio, 2025, 0.45).

% Extraction over time
narrative_ontology:measurement(gene_be_t1949, geneva_conventions_1949__humanitarian_ceiling_reading, base_extractiveness, 1949, 0.35).
narrative_ontology:measurement(gene_be_t1960, geneva_conventions_1949__humanitarian_ceiling_reading, base_extractiveness, 1960, 0.4).
narrative_ontology:measurement(gene_be_t1977, geneva_conventions_1949__humanitarian_ceiling_reading, base_extractiveness, 1977, 0.46).
narrative_ontology:measurement(gene_be_t1990, geneva_conventions_1949__humanitarian_ceiling_reading, base_extractiveness, 1990, 0.48).
narrative_ontology:measurement(gene_be_t2001, geneva_conventions_1949__humanitarian_ceiling_reading, base_extractiveness, 2001, 0.52).
narrative_ontology:measurement(gene_be_t2014, geneva_conventions_1949__humanitarian_ceiling_reading, base_extractiveness, 2014, 0.54).
narrative_ontology:measurement(gene_be_t2025, geneva_conventions_1949__humanitarian_ceiling_reading, base_extractiveness, 2025, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(gene_su_t1949, geneva_conventions_1949__humanitarian_ceiling_reading, suppression_requirement, 1949, 0.45).
narrative_ontology:measurement(gene_su_t1960, geneva_conventions_1949__humanitarian_ceiling_reading, suppression_requirement, 1960, 0.42).
narrative_ontology:measurement(gene_su_t1977, geneva_conventions_1949__humanitarian_ceiling_reading, suppression_requirement, 1977, 0.52).
narrative_ontology:measurement(gene_su_t1990, geneva_conventions_1949__humanitarian_ceiling_reading, suppression_requirement, 1990, 0.58).
narrative_ontology:measurement(gene_su_t2001, geneva_conventions_1949__humanitarian_ceiling_reading, suppression_requirement, 2001, 0.66).
narrative_ontology:measurement(gene_su_t2014, geneva_conventions_1949__humanitarian_ceiling_reading, suppression_requirement, 2014, 0.72).
narrative_ontology:measurement(gene_su_t2025, geneva_conventions_1949__humanitarian_ceiling_reading, suppression_requirement, 2025, 0.7).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(geneva_conventions_1949__humanitarian_ceiling_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(geneva_conventions_1949__humanitarian_ceiling_reading, geneva_conventions_1949__conditional_reciprocity_reading).
narrative_ontology:affects_constraint(geneva_conventions_1949__humanitarian_ceiling_reading, geneva_conventions_1949__security_maximization_reading).

% DUAL FORMULATION NOTE:
% The Geneva Conventions kernel decomposes into structurally distinct readings of one text: the humanitarian ceiling (absolute minimums), conditional reciprocity (protection conditioned on adversary compliance), and security maximization (aspirations yielding to necessity). Each reading has its own base extractiveness, beneficiary/victim structure, and type; linking them records that they are readings of the same kernel, not variants of one constraint. Invariance holds per file: no single file averages across readings.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

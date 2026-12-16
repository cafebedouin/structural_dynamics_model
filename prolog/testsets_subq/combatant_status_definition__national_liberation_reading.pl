% ============================================================================
% CONSTRAINT STORY: combatant_status_definition__national_liberation_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-20
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_combatant_status_definition__national_liberation_reading, []).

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
 *   constraint_id: combatant_status_definition__national_liberation_reading
 *   human_readable: Combatant Status for National Liberation Forces under AP I Article 1(4)
 *   domain: legal/international_humanitarian_law
 *
 * SUMMARY:
 *   In armed conflicts where a people fights against colonial domination,
 *   alien occupation, or a racist regime, AP I Article 1(4) makes the
 *   conflict international. On this reading a national liberation movement is
 *   a Party to the conflict: its armed forces are the armed forces of a
 *   Party, and members who fall into the power of the adverse Party qualify
 *   for prisoner-of-war status under GC III Article 4A(1) when the movement
 *   is organized and command-controlled. The reading treats the standing
 *   arrangement as one in which the detaining power owes combatant immunity
 *   and prisoner-of-war treatment to such fighters, while those fighters
 *   remain in the custody of the power that decides whether their movement
 *   satisfied the criteria. The authored metrics describe the arrangement's
 *   actual operation rather than its promise: extraction is substantial
 *   (detention, adversary-adjudicated status, criminal prosecution),
 *   suppression is high (designation, security detention, the practical
 *   impossibility of contesting the criteria), and a genuine coordination
 *   function persists (exchange, command responsibility, the fighter/civilian
 *   distinction) in conflicts with no uniforms or front lines.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(combatant_status_definition__national_liberation_reading, 0.62).
domain_priors:suppression_score(combatant_status_definition__national_liberation_reading, 0.7).
domain_priors:theater_ratio(combatant_status_definition__national_liberation_reading, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(combatant_status_definition__national_liberation_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(combatant_status_definition__national_liberation_reading, suppression_requirement, 0.7).
narrative_ontology:constraint_metric(combatant_status_definition__national_liberation_reading, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(combatant_status_definition__national_liberation_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(combatant_status_definition__national_liberation_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(combatant_status_definition__national_liberation_reading, tangled_rope).
narrative_ontology:human_readable(combatant_status_definition__national_liberation_reading, "Combatant Status for National Liberation Forces under AP I Article 1(4)").
narrative_ontology:topic_domain(combatant_status_definition__national_liberation_reading, "legal/international_humanitarian_law").

domain_priors:requires_active_enforcement(combatant_status_definition__national_liberation_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(combatant_status_definition__national_liberation_reading, '96668b5e-8d06-4c93-bc1e-0fbae614e8ce').
narrative_ontology:cs_kernel_codification('96668b5e-8d06-4c93-bc1e-0fbae614e8ce', fixed_text).
narrative_ontology:cs_authority_grounding('96668b5e-8d06-4c93-bc1e-0fbae614e8ce', distributed).
narrative_ontology:cs_reading_relation('96668b5e-8d06-4c93-bc1e-0fbae614e8ce', combatant_status_definition__state_centric_reading, forecloses).
narrative_ontology:cs_reading_relation('96668b5e-8d06-4c93-bc1e-0fbae614e8ce', combatant_status_definition__functional_protection_reading, coexists_with).
narrative_ontology:cs_axiom('96668b5e-8d06-4c93-bc1e-0fbae614e8ce', foundational, self_determination_conflict_is_international).
narrative_ontology:cs_axiom_status(self_determination_conflict_is_international, holdable).
narrative_ontology:cs_axiom_grounding('96668b5e-8d06-4c93-bc1e-0fbae614e8ce', self_determination_conflict_is_international, deontological).
narrative_ontology:cs_axiom('96668b5e-8d06-4c93-bc1e-0fbae614e8ce', foundational, organized_command_structure_conditions_combatant_status).
narrative_ontology:cs_axiom_status(organized_command_structure_conditions_combatant_status, holdable).
narrative_ontology:cs_axiom_grounding('96668b5e-8d06-4c93-bc1e-0fbae614e8ce', organized_command_structure_conditions_combatant_status, instrumental).
narrative_ontology:cs_axiom('96668b5e-8d06-4c93-bc1e-0fbae614e8ce', secondary, fixed_distinctive_sign_required_for_irregular_forces).
narrative_ontology:cs_axiom_status(fixed_distinctive_sign_required_for_irregular_forces, overridden).
narrative_ontology:cs_axiom_grounding('96668b5e-8d06-4c93-bc1e-0fbae614e8ce', fixed_distinctive_sign_required_for_irregular_forces, conventional).
narrative_ontology:cs_reference_frame('96668b5e-8d06-4c93-bc1e-0fbae614e8ce', ap_i_1_4_self_determination_framework).
narrative_ontology:cs_drift_state('96668b5e-8d06-4c93-bc1e-0fbae614e8ce', contemporary_counterterrorism_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('96668b5e-8d06-4c93-bc1e-0fbae614e8ce', '').
narrative_ontology:cs_kernel_id(combatant_status_definition__national_liberation_reading, combatant_status_definition).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(combatant_status_definition__national_liberation_reading, national_liberation_movements).
narrative_ontology:constraint_beneficiary(combatant_status_definition__national_liberation_reading, occupied_civilian_population).
narrative_ontology:constraint_victim(combatant_status_definition__national_liberation_reading, liberation_fighters_in_detention).
narrative_ontology:constraint_victim(combatant_status_definition__national_liberation_reading, colonial_or_occupying_powers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(combatant_status_definition__national_liberation_reading, national_liberation_movements).
narrative_ontology:constraint_vindicates(combatant_status_definition__national_liberation_reading, self_determination_is_a_legal_entitlement).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Organizes armed forces against a colonial or occupying administration and claims Party status under AP I Article 1(4). If it can show organization and command control it gains legal standing and prisoner-of-war protection for captured members; if its structure is judged decentralized it loses both. It bears the discipline that status requires (visible command, responsible conduct, records) and the counterterrorism designation that follows from the adversary's framing. Exit is constrained: it can demobilize or negotiate, but abandoning armed struggle abandons the self-determination claim it exists to pursue.
narrative_ontology:constraint_stakeholder(combatant_status_definition__national_liberation_reading, national_liberation_movements, beneficiary,
    organized, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(combatant_status_definition__national_liberation_reading, national_liberation_movements, payer).

% Captured while fighting for a liberation movement and held by the adverse Party. Whether they are treated as prisoners of war turns on a judgment their captor makes about whether their movement was organized and command-controlled. They face long detention, prosecution under the captor's domestic law as criminals or terrorists, or release. They have almost no standing in the proceeding that decides their status and no control over the movement structure on which it turns.
narrative_ontology:constraint_stakeholder(combatant_status_definition__national_liberation_reading, liberation_fighters_in_detention, payer,
    powerless, biographical, trapped, local).
narrative_ontology:stakeholder_secondary_role(combatant_status_definition__national_liberation_reading, liberation_fighters_in_detention, excluded).

% Administers the territory and holds captured fighters. Under this reading it owes combatant immunity and prisoner-of-war treatment to organized liberation forces, an obligation it must satisfy or openly evade. It also controls custody and, in practice, the status determination, so the fighters' legal position runs through its own institutions. Its exits are constrained: compliance is legally required, evasion invites international criticism, and withdrawal from the territory is a political decision its courts do not make.
narrative_ontology:constraint_stakeholder(combatant_status_definition__national_liberation_reading, colonial_or_occupying_powers, payer,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(combatant_status_definition__national_liberation_reading, colonial_or_occupying_powers, agenda_setter).

% Lives under the colonial or occupying administration and is the nominal object of the self-determination claim. Gains from the internationalization of the conflict, since the full body of humanitarian law applies, and from the fighter/civilian distinction that combatant status preserves; also bears the fighting itself. Has no seat in either party's status determination and no control over either party's compliance.
narrative_ontology:constraint_stakeholder(combatant_status_definition__national_liberation_reading, occupied_civilian_population, beneficiary,
    powerless, generational, trapped, local).

% Visits detainees, advises on the classification of conflicts, and promotes the treaty framework under which the reading is made. It does not determine status and cannot compel a detaining power to grant it; it documents the distance between the legal reading and the practice, and its access depends on the detaining power's consent.
narrative_ontology:constraint_stakeholder(combatant_status_definition__national_liberation_reading, icrc, observer,
    institutional, civilizational, constrained, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(combatant_status_definition__national_liberation_reading, national_liberation_movements).
narrative_ontology:fixing_cost_class(combatant_status_definition__national_liberation_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Solves the reciprocity and identification problem of armed conflict: by tying combatant status to organized, command-controlled forces, it creates an identifiable counterpart for exchange and repatriation, assigns responsibility for a force's conduct to a command, and keeps a workable line between fighters and civilians in conflicts without uniforms or front lines.
% TRANSFER_FUNCTION: Moves legal immunity and prisoner-of-war protection from the detaining power to captured fighters, and legal standing from the international order to the movement; in the opposite direction it moves custody, adjudicative authority, and the legitimacy of detention from fighters to the detaining power.
% ABSENT_VOICES: Detained fighters are normally absent from the status determination that decides their fate and rarely have counsel or a tribunal of their own; the occupied civilian population is not represented when a movement decides whether to accept the command discipline that status requires; decentralized resistance groups that cannot meet the command criterion never enter the regime at all and have no seat from which to object.
% DISAPPEARANCE_RATIONALE: If the rule vanished overnight, captured liberation fighters would fall back on Common Article 3 and the detaining power's domestic criminal law. The detaining power would lose the exchange framework and the movement would lose the legal standing that makes it a Party. Detention would continue, but its legal form, the exchange channel, and the monitoring role of the ICRC would all have to be rebuilt.
% FOUNDING_PROBLEM: Anti-colonial and occupation conflicts were legally internal matters of the ruling power, so captured fighters were tried under metropolitan criminal law, the prisoner-of-war regime did not apply, and no international legal handle existed on the conflict.
% FOUNDING_PROBLEM_CORROBORATION: The ICRC Commentary to AP I Article 1(4) and its field practice attest the problem of internal legal framing; UN General Assembly Resolution 3103 (1973) attests it from the self-determination side; the diplomatic conference record shows Western states opposing the provision and Soviet-bloc and non-aligned states supporting it. The detaining powers attest that the problem is dead, arguing the colonial limb is spent and the provision is misused. No party outside the beneficiary set attests that the problem is fully live for the colonial limb; the occupation limb has independent attestation from the ICRC and from UN bodies.
narrative_ontology:disappearance_verdict(combatant_status_definition__national_liberation_reading, world_rearranges).
narrative_ontology:founding_problem_status(combatant_status_definition__national_liberation_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(combatant_status_definition__national_liberation_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(combatant_status_definition__national_liberation_reading, 'none', 1).
narrative_ontology:epsilon_provenance(combatant_status_definition__national_liberation_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(combatant_status_definition__national_liberation_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(combatant_status_definition__national_liberation_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(combatant_status_definition__national_liberation_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   extractiveness 0.62: protection is delivered conditionally, and the condition is judged by the party holding the prisoner, so the material transfer (liberty, legal immunity) runs from fighters toward the detaining power in the normal case. suppression 0.70: the coercive component is not incidental. A captured fighter cannot contest the organization criterion, the movement faces designation as a terrorist organization, and custody is the default state. theater_ratio 0.30: part of the regime is functional (exchange, camp administration, ICRC visits) and a growing share is declaratory, since treaty invocations frequently do not alter classification outcomes. accessibility_collapse 0.45: alternatives persist on both sides, namely demobilization, exile, Common Article 3 and Article 75 minimum guarantees, domestic prosecution, and negotiation, but none restores what the status regime promises. resistance 0.55: the detaining power resists the obligation while the movement resists the discipline, so the constraint is contested from both directions. The claimed type is tangled rope because a genuine coordination function and an asymmetric extraction run through the same structure. The measurement series runs on one shared grid from the adoption of AP I to the contemporary period; extraction rises as the counterterrorism framework hardens while the humanitarian function stays roughly constant, which is why the theater ratio rises with it.
 *
 * PERSPECTIVAL GAP:
 *   Seat divergence is sharp. From the movement's seat this is a recognition regime: it converts fighters into protected persons and the movement into a Party. From the fighter's seat the same regime is a custody regime: it confers a status the captor decides, and its failure mode is prosecution under domestic law as a criminal or a terrorist. From the occupying power's seat it is an obligation that constrains the security response and legitimizes the adversary. From the civilian seat it is a distinction that limits harm but also legitimizes the fighting that harms them. The engine computes these divergences from power, exit, and role; they are not authored into the stakes.
 *
 * DIRECTIONALITY LOGIC:
 *   national_liberation_movements and occupied_civilian_population are beneficiaries: the movement collects Party status, prisoner-of-war protection for its members, and international standing; the civilian population collects the application of full humanitarian law and the fighter/civilian distinction. liberation_fighters_in_detention and colonial_or_occupying_powers are the seats the constraint extracts from, in opposite directions: the fighters lose liberty and face status determination by their captor, while the occupying power owes combatant immunity and prisoner-of-war treatment it would rather not grant. That opposition is the reading's structural core, and it is why the same rule produces a subsidy-shaped relation for the movement and a target-shaped relation for both the prisoner and the detainer.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate was to internationalize anti-colonial conflicts and to give captured fighters a protected status. The colonial limb is largely spent after decolonization, the racist-regime limb is historically spent, and the alien-occupation limb remains live. Classifying the constraint as tangled rope rather than snare is deliberate: the coordination is real (exchange and repatriation have occurred, movements did obtain standing, the distinction protects civilians) and the extraction is real (the criteria are applied in custody and the practical result is usually detention rather than a prisoner-of-war camp). A pure-extraction classification would deny the genuine function; a pure-coordination classification would deny that the function is administered by the party that benefits from denying it. The receipt of the arrangement's legal gains is authored as landing with the movement, while the material custody stays with the detaining power, and that split is the capture the omegas leave open.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_contest,
    'Which reading of the combatant_status_definition kernel governs: the national-liberation reading (organized liberation movements are Parties whose forces are combatants) or a sibling reading (state-centric categorical exclusion, or status-independent functional protection)?',
    'Apply the readings to the same referent (the standing combatant-status arrangement) against AP I Articles 1(4), 43 and 44, GC III Article 4, the ICRC Commentary, Article 5 tribunal determinations, and jurisprudence from specific conflicts.',
    'Under this reading the detaining power carries a substantial immunity obligation; under the state-centric reading the fighters become domestic criminals and that obligation disappears; under the functional-protection reading status is irrelevant and protection rests on minimum guarantees alone.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_contest, conceptual, 'Kernel contest over whether non-state Party status is legally possible.').

omega_variable(
    organization_criterion_determination_seat,
    'Who decides whether a liberation movement is ''organized and command-controlled'', and is that decision made independently of the detaining power?',
    'Compare Article 5 tribunal practice, ICRC detention findings, and determinations across movements with different degrees of centralization.',
    'If the detaining power decides, the condition reproduces categorical exclusion under liberation rhetoric and effective extraction on fighters rises; if an independent body decides, the reading genuinely extends status.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(organization_criterion_determination_seat, empirical, 'Whether the organizational criterion is applied by the captor or independently.').

omega_variable(
    civilian_protection_effect_of_status_extension,
    'Does extending combatant status to organized liberation forces improve or worsen protection of civilians in the conflicts concerned?',
    'Comparative study of civilian harm in conflicts where movements claimed AP I Article 1(4) status versus those where they did not, controlling for force ratios, urban terrain, and external support.',
    'If protection worsens, the coordination function is weakened and the case for the extraction reading strengthens; if it improves, the humanitarian function is corroborated.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(civilian_protection_effect_of_status_extension, empirical, 'Humanitarian consequence of extending status without uniform requirements.').

omega_variable(
    occupying_power_obligation_versus_capture,
    'Is the occupying power primarily a target of this constraint (bearing the immunity obligation) or its practical capturer (holding custody and controlling the status determination)?',
    'Count prisoner-of-war determinations actually granted against detentions in conflicts where AP I Article 1(4) was invoked, and examine who made the determination.',
    'If capture dominates, the occupying power''s directionality moves toward the beneficiary end and the constraint is capture-shaped at that seat; if obligation dominates, it stays a target.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(occupying_power_obligation_versus_capture, empirical, 'Whether the occupying power pays the obligation or captures its administration.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(combatant_status_definition__national_liberation_reading, 0, 50).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(comb_tr_t0, combatant_status_definition__national_liberation_reading, theater_ratio, 0, 0.08).
narrative_ontology:measurement(comb_tr_t10, combatant_status_definition__national_liberation_reading, theater_ratio, 10, 0.13).
narrative_ontology:measurement(comb_tr_t20, combatant_status_definition__national_liberation_reading, theater_ratio, 20, 0.19).
narrative_ontology:measurement(comb_tr_t30, combatant_status_definition__national_liberation_reading, theater_ratio, 30, 0.24).
narrative_ontology:measurement(comb_tr_t40, combatant_status_definition__national_liberation_reading, theater_ratio, 40, 0.28).
narrative_ontology:measurement(comb_tr_t50, combatant_status_definition__national_liberation_reading, theater_ratio, 50, 0.3).

% Extraction over time
narrative_ontology:measurement(comb_be_t0, combatant_status_definition__national_liberation_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(comb_be_t10, combatant_status_definition__national_liberation_reading, base_extractiveness, 10, 0.4).
narrative_ontology:measurement(comb_be_t20, combatant_status_definition__national_liberation_reading, base_extractiveness, 20, 0.48).
narrative_ontology:measurement(comb_be_t30, combatant_status_definition__national_liberation_reading, base_extractiveness, 30, 0.55).
narrative_ontology:measurement(comb_be_t40, combatant_status_definition__national_liberation_reading, base_extractiveness, 40, 0.6).
narrative_ontology:measurement(comb_be_t50, combatant_status_definition__national_liberation_reading, base_extractiveness, 50, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(comb_su_t0, combatant_status_definition__national_liberation_reading, suppression_requirement, 0, 0.25).
narrative_ontology:measurement(comb_su_t10, combatant_status_definition__national_liberation_reading, suppression_requirement, 10, 0.35).
narrative_ontology:measurement(comb_su_t20, combatant_status_definition__national_liberation_reading, suppression_requirement, 20, 0.45).
narrative_ontology:measurement(comb_su_t30, combatant_status_definition__national_liberation_reading, suppression_requirement, 30, 0.55).
narrative_ontology:measurement(comb_su_t40, combatant_status_definition__national_liberation_reading, suppression_requirement, 40, 0.66).
narrative_ontology:measurement(comb_su_t50, combatant_status_definition__national_liberation_reading, suppression_requirement, 50, 0.7).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(combatant_status_definition__national_liberation_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(combatant_status_definition__national_liberation_reading, combatant_status_definition__state_centric_reading).
narrative_ontology:affects_constraint(combatant_status_definition__national_liberation_reading, combatant_status_definition__functional_protection_reading).

% DUAL FORMULATION NOTE:
% The combatant_status_definition kernel decomposes into readings that share one referent (the standing combatant-status arrangement) but assign different epsilon to it: the state-centric reading finds the arrangement largely protective of state prerogative and cheap for states; the national-liberation reading finds a conditional protection controlled by the detainer; the functional-protection reading finds status irrelevant and measures only the minimum-guarantee floor. They are linked so that contamination in one propagates to the others.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

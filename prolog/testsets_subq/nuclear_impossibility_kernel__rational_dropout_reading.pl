% ============================================================================
% CONSTRAINT STORY: nuclear_impossibility_kernel__rational_dropout_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_nuclear_impossibility_kernel__rational_dropout_reading, []).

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
    narrative_ontology:measurement_basis/2,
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
 *   constraint_id: nuclear_impossibility_kernel__rational_dropout_reading
 *   human_readable: Nuclear Cost-Prohibitive Victory Constraint (Rational-Dropout Reading)
 *   domain: strategic_studies/international_relations/nuclear_deterrence
 *
 * SUMMARY:
 *   The nuclear order is a standing arrangement that prices great-power war
 *   out of the decision calculus. This story is one reading of the
 *   nuclear-impossibility kernel: the rational-dropout reading, on which
 *   victory remains structurally reachable (arsenals are finite, defenses
 *   exist, counterforce targets exist) but the cost of pursuing it exceeds
 *   any conceivable benefit, so war is dropped from active consideration
 *   rather than made physically impossible. The arrangement coordinates
 *   genuine mutual restraint and simultaneously extracts: it holds civilian
 *   populations as hostages, concentrates decision authority in the armed
 *   states, funds a permanent enterprise, and displaces great-power violence
 *   into non-nuclear theaters.
 *
 * KEY AGENTS:
 *   - nuclear_armed_state_leaderships: agenda setter and primary beneficiary (institutional/constrained) â holds custody, decides doctrine, captures security and status
 *   - strategic_forces_command: agenda setter with identity cost (institutional/identity_locked) â administers readiness, fused with the mission
 *   - nuclear_modernization_contractors: beneficiary (organized/mobile) â collects procurement revenue from persistence
 *   - allied_states_under_umbrella: beneficiary without decision authority (moderate/constrained) â protected and exposed
 *   - civilian_populations_of_nuclear_states: primary target (powerless/trapped) â hostage pool with no exit
 *   - non_nuclear_states_without_umbrella: target and excluded seat (moderate/constrained) â bears risk without voice
 *   - proxy_conflict_populations: target (powerless/trapped) â absorbs the wars the arrangement does not prevent
 *   - disarmament_advocacy_coalition: excluded (organized/constrained) â argues the risk is common, the decision private
 *   - deterrence_theory_community: analytical observer (analytical/analytical) â models the logic and shapes legitimation
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(nuclear_impossibility_kernel__rational_dropout_reading, 0.66).
domain_priors:suppression_score(nuclear_impossibility_kernel__rational_dropout_reading, 0.7).
domain_priors:theater_ratio(nuclear_impossibility_kernel__rational_dropout_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(nuclear_impossibility_kernel__rational_dropout_reading, extractiveness, 0.66).
narrative_ontology:constraint_metric(nuclear_impossibility_kernel__rational_dropout_reading, suppression_requirement, 0.7).
narrative_ontology:constraint_metric(nuclear_impossibility_kernel__rational_dropout_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(nuclear_impossibility_kernel__rational_dropout_reading, accessibility_collapse, 0.58).
narrative_ontology:constraint_metric(nuclear_impossibility_kernel__rational_dropout_reading, resistance, 0.42).

% --- Constraint claim ---
narrative_ontology:constraint_claim(nuclear_impossibility_kernel__rational_dropout_reading, tangled_rope).
narrative_ontology:human_readable(nuclear_impossibility_kernel__rational_dropout_reading, "Nuclear Cost-Prohibitive Victory Constraint (Rational-Dropout Reading)").
narrative_ontology:topic_domain(nuclear_impossibility_kernel__rational_dropout_reading, "strategic_studies/international_relations/nuclear_deterrence").

domain_priors:requires_active_enforcement(nuclear_impossibility_kernel__rational_dropout_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(nuclear_impossibility_kernel__rational_dropout_reading, 'b4453f90-7757-43ed-9f38-77f08fc4d4e1').
narrative_ontology:cs_kernel_codification('b4453f90-7757-43ed-9f38-77f08fc4d4e1', distributed).
narrative_ontology:cs_authority_grounding('b4453f90-7757-43ed-9f38-77f08fc4d4e1', practice).
narrative_ontology:cs_interpretation_layer_present('b4453f90-7757-43ed-9f38-77f08fc4d4e1').
narrative_ontology:cs_reading_relation('b4453f90-7757-43ed-9f38-77f08fc4d4e1', nuclear_impossibility_kernel__structural_contraction_reading, coexists_with).
narrative_ontology:cs_reading_relation('b4453f90-7757-43ed-9f38-77f08fc4d4e1', nuclear_impossibility_kernel__credibility_paradox_reading, influences).
narrative_ontology:cs_axiom('b4453f90-7757-43ed-9f38-77f08fc4d4e1', foundational, nuclear_war_remains_structurally_reachable).
narrative_ontology:cs_axiom_status(nuclear_war_remains_structurally_reachable, holdable).
narrative_ontology:cs_axiom_grounding('b4453f90-7757-43ed-9f38-77f08fc4d4e1', nuclear_war_remains_structurally_reachable, empirically_contingent).
narrative_ontology:cs_axiom('b4453f90-7757-43ed-9f38-77f08fc4d4e1', foundational, cost_exceeds_any_conceivable_benefit).
narrative_ontology:cs_axiom_status(cost_exceeds_any_conceivable_benefit, holdable).
narrative_ontology:cs_axiom_grounding('b4453f90-7757-43ed-9f38-77f08fc4d4e1', cost_exceeds_any_conceivable_benefit, instrumental).
narrative_ontology:cs_reference_frame('b4453f90-7757-43ed-9f38-77f08fc4d4e1', war_reachable_but_priced_out).
narrative_ontology:cs_drift_state('b4453f90-7757-43ed-9f38-77f08fc4d4e1', contemporary_multipolar_modernization_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('b4453f90-7757-43ed-9f38-77f08fc4d4e1', '').
narrative_ontology:cs_kernel_id(nuclear_impossibility_kernel__rational_dropout_reading, nuclear_impossibility_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(nuclear_impossibility_kernel__rational_dropout_reading, nuclear_armed_state_leaderships).
narrative_ontology:constraint_beneficiary(nuclear_impossibility_kernel__rational_dropout_reading, nuclear_modernization_contractors).
narrative_ontology:constraint_beneficiary(nuclear_impossibility_kernel__rational_dropout_reading, allied_states_under_umbrella).
narrative_ontology:constraint_victim(nuclear_impossibility_kernel__rational_dropout_reading, civilian_populations_of_nuclear_states).
narrative_ontology:constraint_victim(nuclear_impossibility_kernel__rational_dropout_reading, non_nuclear_states_without_umbrella).
narrative_ontology:constraint_victim(nuclear_impossibility_kernel__rational_dropout_reading, proxy_conflict_populations).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hold custody of the arsenal and the authority to decide whether war stays in the consideration set. They set doctrine, targeting, and posture, and negotiate the treaties that define who may hold weapons. Security, status, and bargaining leverage accrue to the state, but a leadership cannot simply leave: the state's security is constituted by the arsenal it would have to give up, and any leader who moved to disarm would face domestic and allied opposition.
narrative_ontology:constraint_stakeholder(nuclear_impossibility_kernel__rational_dropout_reading, nuclear_armed_state_leaderships, agenda_setter,
    institutional, generational, constrained, global).

% Operates the alert forces, maintenance, targeting, and readiness that make the threat real. Career, doctrine, and the organization's reason for existing are fused with maintaining the arsenal, so exit would be a professional and personal rupture rather than a posting change. It supplies the expert judgment that the arrangement is necessary, and receives budget, prestige, and organizational growth in return.
narrative_ontology:constraint_stakeholder(nuclear_impossibility_kernel__rational_dropout_reading, strategic_forces_command, agenda_setter,
    institutional, generational, identity_locked, national).

% Build and maintain warheads, delivery systems, and command infrastructure. They collect procurement revenue as long as the arsenal is sustained and modernized, and have no stake in any particular use. They could shift to other defense programs if the arrangement ended, but they lobby to keep the modernization pipeline funded and distributed across electoral jurisdictions.
narrative_ontology:constraint_stakeholder(nuclear_impossibility_kernel__rational_dropout_reading, nuclear_modernization_contractors, beneficiary,
    organized, biographical, mobile, national).

% Receive an extended security guarantee without any authority over use. They are protected by the arrangement and simultaneously exposed as potential targets. Building their own arsenal or realigning are both costly options; mostly they work to keep the guarantor committed and the umbrella credible.
narrative_ontology:constraint_stakeholder(nuclear_impossibility_kernel__rational_dropout_reading, allied_states_under_umbrella, beneficiary,
    moderate, generational, constrained, regional).

% Live and work inside the target set. They receive the general peace the arrangement buys and carry the risk of being destroyed if it fails. They have no voice in targeting or deployment decisions and no exit from being targets; their exposure is a condition of their residence.
narrative_ontology:constraint_stakeholder(nuclear_impossibility_kernel__rational_dropout_reading, civilian_populations_of_nuclear_states, payer,
    powerless, biographical, trapped, national).

% Are bound by nonproliferation rules they did not write, bear the fallout and climate risk of a war they cannot influence, and are absent from the councils where decisions are made. They can seek an umbrella, build their own weapons, or press for disarmament; each path is constrained by the great powers' interests.
narrative_ontology:constraint_stakeholder(nuclear_impossibility_kernel__rational_dropout_reading, non_nuclear_states_without_umbrella, payer,
    moderate, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(nuclear_impossibility_kernel__rational_dropout_reading, non_nuclear_states_without_umbrella, excluded).

% Live in the theaters where the rivalry is fought without nuclear weapons. Their wars are the ones the arrangement does not prevent; they bear the direct violence that the great powers avoid among themselves. Exit is usually impossible, and flight is the only option and is often closed.
narrative_ontology:constraint_stakeholder(nuclear_impossibility_kernel__rational_dropout_reading, proxy_conflict_populations, payer,
    powerless, biographical, trapped, regional).

% Argues that the arrangement's risks are held collectively while its benefits and decisions are held privately. It has moral standing and treaty-process access but no authority over the arsenal. Its exclusion is maintained by the same rules that keep the decision inside the armed states; it can keep pushing through the humanitarian initiative and the prohibition treaty but cannot enter the operational conversation.
narrative_ontology:constraint_stakeholder(nuclear_impossibility_kernel__rational_dropout_reading, disarmament_advocacy_coalition, excluded,
    organized, generational, constrained, global).

% Studies the arrangement's logic, models crisis stability, and argues over whether the constraint is a cost calculus, a norm, or a physical limit. It neither collects from nor pays for the arrangement directly, but its models shape doctrine and legitimation.
narrative_ontology:constraint_stakeholder(nuclear_impossibility_kernel__rational_dropout_reading, deterrence_theory_community, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(nuclear_impossibility_kernel__rational_dropout_reading, nuclear_armed_state_leaderships).
narrative_ontology:fixing_cost_class(nuclear_impossibility_kernel__rational_dropout_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Coordinates mutual restraint between states that cannot verify each other's intentions: it gives adversaries a shared and observable reason not to pursue total war, stabilizes expectations in crises, and underwrites alliance commitments so that security does not require every state to build its own arsenal.
% TRANSFER_FUNCTION: Moves existential risk and financial cost onto civilian populations and the nuclear enterprise, and decision authority onto the nuclear-armed states; in return it delivers security, status, and bargaining leverage to the armed states and their allies, and a measure of great-power peace to the system.
% ABSENT_VOICES: Populations of non-nuclear states without an umbrella, proxy-conflict populations, and future generations exposed to accident risk are not in the room where arsenal size and doctrine are decided. If present they would argue that the risk is common but the decision is private, and that the arrangement's costs are distributed to those who did not choose it.
% DISAPPEARANCE_RATIONALE: If the arrangement vanished overnight (every warhead inert), great-power competition would revert to conventional terms, alliance guarantees would lose their backing, and near-term major-war risk would rise even as accident risk fell; the nuclear enterprise, its budgets, and its doctrines would dissolve within a decade, and states would scramble to rebuild or renegotiate security arrangements.
% FOUNDING_PROBLEM: Two general wars showed that industrial great-power war was total and repeatable; nuclear weapons then made a third war potentially final. The arrangement was built to prevent general war and to secure states without the mass mobilization that made the first two wars total.
% FOUNDING_PROBLEM_CORROBORATION: Defending governments and the deterrence-theory community attest the problem is live, citing the absence of great-power war since 1945. Independent historians of the long peace, the Correlates of War record of the many wars fought by and around nuclear-armed states since 1945, humanitarian disarmament groups, and non-nuclear states' statements attest that the problem has been partly displaced rather than solved, and that the arrangement now serves status and institutional interests beyond its founding purpose. No one outside the benefiting parties attests that current arsenal scale is required by the founding problem.
narrative_ontology:disappearance_verdict(nuclear_impossibility_kernel__rational_dropout_reading, world_rearranges).
narrative_ontology:founding_problem_status(nuclear_impossibility_kernel__rational_dropout_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(nuclear_impossibility_kernel__rational_dropout_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(nuclear_impossibility_kernel__rational_dropout_reading, 'none', 1).
narrative_ontology:epsilon_provenance(nuclear_impossibility_kernel__rational_dropout_reading, 0.66, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(nuclear_impossibility_kernel__rational_dropout_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(nuclear_impossibility_kernel__rational_dropout_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(nuclear_impossibility_kernel__rational_dropout_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.66) and suppression (0.70) are authored from the hostage structure rather than from warhead counts: populations cannot exit the target set, non-nuclear states cannot exit the fallout risk, and the decision is held privately. Theater ratio (0.42) is substantial but not dominant: the deterrent function is exercised, while modernization, credibility posturing, and stockpiles far above any plausible target set are sustained by institutional interest. Accessibility collapse (0.58) is moderate: alternatives (no-first-use, minimum deterrence, disarmament, defensive postures) remain thinkable and are actively argued, but no state has found an exit that preserves its security. Resistance (0.42): disarmament coalitions, non-nuclear states, and some military reformers press against the arrangement, but not at a scale that threatens it. The measurement series runs on one shared grid (0, 16, 32, 48, 64, 80 years from 1945) so every tracked metric is authored at every point; the post-Cold-War trough and the contemporary rise track the real drawdown and the modernization cycle.
 *
 * PERSPECTIVAL GAP:
 *   From the leadership seat the arrangement is a successful coordination device that has prevented great-power war; from the hostage seat it is a standing threat held over people who never consented; from the non-nuclear state seat it is a two-tier order in which a few states hold the decision for everyone. The engine computes these seat-level differences from power and exit; the authored claim is the generating model's reading, not an adjudication.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries sit near the low-d end: armed-state leaderships collect security, status, and bargaining leverage and control the rules; contractors collect procurement revenue; allies collect protection without decision authority. Victims sit near the high-d end: civilian populations are the hostage pool with no exit, non-nuclear states bear risk without voice, and proxy-conflict populations absorb the wars the arrangement does not prevent. Strategic command is an agenda setter that also bears identity cost, which is why it is authored as identity-locked rather than as a pure beneficiary.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem is contested rather than dead, so the story does not resolve to mandatrophy: the deterrent function is still exercised (alliances still depend on the umbrella, crises still turn on nuclear signals), while a substantial share of the enterprise persists because its beneficiaries are organized and its victims are diffuse and powerless. Classifying the arrangement as tangled rope rather than as a natural limit keeps the extraction visible; classifying it as tangled rope rather than as pure extraction keeps the real coordination function visible. The omega on deterrence function versus status rent is where the question is left open.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    reading_location_reachability_vs_impossibility,
    'Where does the nuclear constraint bite for this reading of the nuclear-impossibility kernel: is war physically foreclosed by guaranteed mutual annihilation (structural_contraction_reading), or does it remain in the reachable set and get dropped by a cost calculus (this rational_dropout_reading)?',
    'Posture and war-plan analysis: if counterforce options, missile defenses, and limited-war plans leave any survivable path, reachability is confirmed; if no such path survives scrutiny, the structural-contraction reading is. Ongoing strategic debates about war-winning doctrine and limited nuclear options are themselves evidence that practitioners treat the reachable set as non-empty.',
    'If the structural-contraction reading is correct, the arrangement sits close to a natural limit and most of its measured extraction is the price of coordination; if this reading is correct, the reachable set is non-empty and the arrangement is a maintained convention whose beneficiaries could in principle accept a different one.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(reading_location_reachability_vs_impossibility, conceptual, 'Which reading correctly locates the constraint: physical annihilation or rational cost calculus.').

omega_variable(
    rationality_model_of_dropout,
    'Does the dropout from active consideration run through a shared cost-benefit calculus, or through taboo, organizational routine, and identity that merely resemble one?',
    'Compare decision records across crises (Cuban missile crisis, Able Archer, Ukraine) against a rational-actor model; if consideration is suppressed even where a limited-use calculus would favor it, the mechanism is normative or organizational rather than rational.',
    'If the mechanism is not rational, the arrangement''s persistence depends on norm maintenance and organizational structure, which changes which seats bear the cost of keeping it in place and weakens the reading''s claim that the constraint is self-enforcing.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(rationality_model_of_dropout, conceptual, 'Whether the observed dropout is rational calculation or norm internalization.').

omega_variable(
    deterrence_function_versus_status_rent,
    'How much of the arsenal and its modernization serves deterrence function versus status competition and institutional rent?',
    'Decompose requirements by mission: if a credible minimum deterrent needs far fewer warheads and far less modernization than are deployed, the excess is not explained by the deterrent logic.',
    'A large excess raises measured extraction and supports the reading that beneficiaries sustain the arrangement beyond any coordination need; a small excess supports the coordination account.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(deterrence_function_versus_status_rent, empirical, 'Whether arsenal scale tracks deterrence need or institutional interest.').

omega_variable(
    displacement_of_violence,
    'Does the arrangement prevent war or displace it into non-nuclear theaters?',
    'Compare battle deaths in proxy and conventional wars involving nuclear patrons against counterfactual estimates, and count the wars fought by or around nuclear-armed states since 1945.',
    'If violence is displaced rather than suppressed, proxy-conflict populations belong in the victim set and the long-peace justification for the arrangement''s extraction is partial.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(displacement_of_violence, empirical, 'Whether the arrangement suppresses war or relocates it.').

omega_variable(
    accident_risk_versus_deterrence_benefit,
    'Is the risk of accidental or unauthorized detonation bounded below by the same arrangement that provides deterrence?',
    'Historical near-miss audits combined with reliability engineering of command-and-control; compare expected loss from accident against the war risk removed.',
    'If the expected accident loss is comparable to the risk removed, the extraction account dominates the coordination account.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(accident_risk_versus_deterrence_benefit, empirical, 'Whether the arrangement''s accident risk rivals the war risk it removes.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(nuclear_impossibility_kernel__rational_dropout_reading, 0, 80).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(nucl_tr_t0, nuclear_impossibility_kernel__rational_dropout_reading, theater_ratio, 0, 0.15).
narrative_ontology:measurement_basis(nucl_tr_t0, observed).
narrative_ontology:measurement(nucl_tr_t16, nuclear_impossibility_kernel__rational_dropout_reading, theater_ratio, 16, 0.4).
narrative_ontology:measurement_basis(nucl_tr_t16, observed).
narrative_ontology:measurement(nucl_tr_t32, nuclear_impossibility_kernel__rational_dropout_reading, theater_ratio, 32, 0.45).
narrative_ontology:measurement_basis(nucl_tr_t32, observed).
narrative_ontology:measurement(nucl_tr_t48, nuclear_impossibility_kernel__rational_dropout_reading, theater_ratio, 48, 0.3).
narrative_ontology:measurement_basis(nucl_tr_t48, observed).
narrative_ontology:measurement(nucl_tr_t64, nuclear_impossibility_kernel__rational_dropout_reading, theater_ratio, 64, 0.32).
narrative_ontology:measurement_basis(nucl_tr_t64, observed).
narrative_ontology:measurement(nucl_tr_t80, nuclear_impossibility_kernel__rational_dropout_reading, theater_ratio, 80, 0.42).
narrative_ontology:measurement_basis(nucl_tr_t80, observed).

% Extraction over time
narrative_ontology:measurement(nucl_be_t0, nuclear_impossibility_kernel__rational_dropout_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement_basis(nucl_be_t0, observed).
narrative_ontology:measurement(nucl_be_t16, nuclear_impossibility_kernel__rational_dropout_reading, base_extractiveness, 16, 0.58).
narrative_ontology:measurement_basis(nucl_be_t16, observed).
narrative_ontology:measurement(nucl_be_t32, nuclear_impossibility_kernel__rational_dropout_reading, base_extractiveness, 32, 0.66).
narrative_ontology:measurement_basis(nucl_be_t32, observed).
narrative_ontology:measurement(nucl_be_t48, nuclear_impossibility_kernel__rational_dropout_reading, base_extractiveness, 48, 0.5).
narrative_ontology:measurement_basis(nucl_be_t48, observed).
narrative_ontology:measurement(nucl_be_t64, nuclear_impossibility_kernel__rational_dropout_reading, base_extractiveness, 64, 0.55).
narrative_ontology:measurement_basis(nucl_be_t64, observed).
narrative_ontology:measurement(nucl_be_t80, nuclear_impossibility_kernel__rational_dropout_reading, base_extractiveness, 80, 0.66).
narrative_ontology:measurement_basis(nucl_be_t80, observed).

% Suppression requirement over time
narrative_ontology:measurement(nucl_su_t0, nuclear_impossibility_kernel__rational_dropout_reading, suppression_requirement, 0, 0.3).
narrative_ontology:measurement_basis(nucl_su_t0, observed).
narrative_ontology:measurement(nucl_su_t16, nuclear_impossibility_kernel__rational_dropout_reading, suppression_requirement, 16, 0.65).
narrative_ontology:measurement_basis(nucl_su_t16, observed).
narrative_ontology:measurement(nucl_su_t32, nuclear_impossibility_kernel__rational_dropout_reading, suppression_requirement, 32, 0.8).
narrative_ontology:measurement_basis(nucl_su_t32, observed).
narrative_ontology:measurement(nucl_su_t48, nuclear_impossibility_kernel__rational_dropout_reading, suppression_requirement, 48, 0.55).
narrative_ontology:measurement_basis(nucl_su_t48, observed).
narrative_ontology:measurement(nucl_su_t64, nuclear_impossibility_kernel__rational_dropout_reading, suppression_requirement, 64, 0.58).
narrative_ontology:measurement_basis(nucl_su_t64, observed).
narrative_ontology:measurement(nucl_su_t80, nuclear_impossibility_kernel__rational_dropout_reading, suppression_requirement, 80, 0.7).
narrative_ontology:measurement_basis(nucl_su_t80, observed).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(nuclear_impossibility_kernel__rational_dropout_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(nuclear_impossibility_kernel__rational_dropout_reading, nuclear_impossibility_kernel__structural_contraction_reading).
narrative_ontology:affects_constraint(nuclear_impossibility_kernel__rational_dropout_reading, nuclear_impossibility_kernel__credibility_paradox_reading).

% DUAL FORMULATION NOTE:
% The nuclear-impossibility kernel decomposes into three readings of one persisting commitment. This reading (rational dropout) treats war as reachable but cost-prohibitive; structural contraction treats it as physically foreclosed; credibility paradox treats the use-threat as inherently incredible. They share the same referent arrangement but differ in where the constraint bites, so each is authored as its own constraint with its own epsilon.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

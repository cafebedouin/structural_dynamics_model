% ============================================================================
% CONSTRAINT STORY: article_27_veto_power__oligopoly_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_article_27_veto_power__oligopoly_reading, []).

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
 *   constraint_id: article_27_veto_power__oligopoly_reading
 *   human_readable: P5 Veto as Entrenched Oligopoly (UN Charter Article 27(3))
 *   domain: political/legal/international
 *
 * SUMMARY:
 *   Article 27(3) gives each permanent Security Council member a veto over
 *   substantive resolutions, and Article 108 makes any Charter amendment
 *   contingent on ratification by those same five states. This story is the
 *   oligopoly reading of that arrangement: the 1945 great-power bargain has
 *   become an incumbency system that converts formal equality among member
 *   states into permanent authority for five, and the amendment lock converts
 *   a revisable procedural rule into structural entrenchment. The veto's
 *   extraction on this reading is not primarily any single blocked
 *   resolution; it is the standing rent of immunity from Chapter VII
 *   measures, the ability to shield clients, and the certainty that no
 *   institutional evolution occurs without P5 consent. The victims are the
 *   non-P5 majority, which has no legal path to reform, and the populations
 *   the Council cannot protect when enforcement is vetoed. The reading does
 *   not deny that the Council sometimes coordinates; it denies that
 *   coordination is what the arrangement is for.
 *
 * KEY AGENTS:
 *   - p5_permanent_members: agenda setter and beneficiary (institutional power, arbitrage exit) - hold the veto and the amendment gate
 *   - non_p5_member_states: payer (organized power, constrained exit) - bound by a Charter they cannot amend
 *   - civilians_in_conflict_zones: payer (powerless, trapped) - bear the protection gap when enforcement is vetoed
 *   - charter_reform_coalitions: excluded (organized power, constrained exit) - have standing in the General Assembly but not at the ratification gate
 *   - secretary_general_secretariat: agenda setter (institutional power, constrained exit) - administers Council mandates it does not control
 *   - regional_security_organizations: excluded (organized power, constrained exit) - act where the Council cannot authorize
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(article_27_veto_power__oligopoly_reading, 0.72).
domain_priors:suppression_score(article_27_veto_power__oligopoly_reading, 0.82).
domain_priors:theater_ratio(article_27_veto_power__oligopoly_reading, 0.6).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(article_27_veto_power__oligopoly_reading, extractiveness, 0.72).
narrative_ontology:constraint_metric(article_27_veto_power__oligopoly_reading, suppression_requirement, 0.82).
narrative_ontology:constraint_metric(article_27_veto_power__oligopoly_reading, theater_ratio, 0.6).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(article_27_veto_power__oligopoly_reading, accessibility_collapse, 0.72).
narrative_ontology:constraint_metric(article_27_veto_power__oligopoly_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(article_27_veto_power__oligopoly_reading, snare).
narrative_ontology:human_readable(article_27_veto_power__oligopoly_reading, "P5 Veto as Entrenched Oligopoly (UN Charter Article 27(3))").
narrative_ontology:topic_domain(article_27_veto_power__oligopoly_reading, "political/legal/international").

domain_priors:requires_active_enforcement(article_27_veto_power__oligopoly_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(article_27_veto_power__oligopoly_reading, '604afaf8-ef46-4e65-b88e-9366407a9e18').
narrative_ontology:cs_kernel_codification('604afaf8-ef46-4e65-b88e-9366407a9e18', fixed_text).
narrative_ontology:cs_authority_grounding('604afaf8-ef46-4e65-b88e-9366407a9e18', extraction).
narrative_ontology:cs_interpretation_layer_present('604afaf8-ef46-4e65-b88e-9366407a9e18').
narrative_ontology:cs_reading_relation('604afaf8-ef46-4e65-b88e-9366407a9e18', article_27_veto_power__coordination_reading, influences).
narrative_ontology:cs_reading_relation('604afaf8-ef46-4e65-b88e-9366407a9e18', article_27_veto_power__sovereignty_reading, coexists_with).
narrative_ontology:cs_axiom('604afaf8-ef46-4e65-b88e-9366407a9e18', foundational, p5_privilege_constitutes_oligopoly).
narrative_ontology:cs_axiom_status(p5_privilege_constitutes_oligopoly, holdable).
narrative_ontology:cs_axiom_grounding('604afaf8-ef46-4e65-b88e-9366407a9e18', p5_privilege_constitutes_oligopoly, empirically_contingent).
narrative_ontology:cs_axiom('604afaf8-ef46-4e65-b88e-9366407a9e18', foundational, amendment_lock_entrenches_incumbents).
narrative_ontology:cs_axiom_status(amendment_lock_entrenches_incumbents, holdable).
narrative_ontology:cs_axiom_grounding('604afaf8-ef46-4e65-b88e-9366407a9e18', amendment_lock_entrenches_incumbents, conventional).
narrative_ontology:cs_reference_frame('604afaf8-ef46-4e65-b88e-9366407a9e18', great_power_incumbency_framework).
narrative_ontology:cs_drift_state('604afaf8-ef46-4e65-b88e-9366407a9e18', contemporary_multipolar_era, gap(authority_erosion, substantial, false)).
narrative_ontology:cs_created_at('604afaf8-ef46-4e65-b88e-9366407a9e18', '').
narrative_ontology:cs_kernel_id(article_27_veto_power__oligopoly_reading, article_27_veto_power).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(article_27_veto_power__oligopoly_reading, p5_permanent_members).
narrative_ontology:constraint_victim(article_27_veto_power__oligopoly_reading, non_p5_member_states).
narrative_ontology:constraint_victim(article_27_veto_power__oligopoly_reading, civilians_in_conflict_zones).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hold the permanent Council seats and with them the veto over substantive resolutions and the ratification gate on any Charter amendment. They can invoke the Council when it serves them, route around it when it does not, and shield aligned states from Chapter VII measures. Their leverage is portable: the same states act through regional organizations, alliances, and unilateral enforcement whenever the Council is inconvenient.
narrative_ontology:constraint_stakeholder(article_27_veto_power__oligopoly_reading, p5_permanent_members, agenda_setter,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(article_27_veto_power__oligopoly_reading, p5_permanent_members, beneficiary).

% Are bound by Charter obligations and Council decisions they did not authorize, while their General Assembly majorities cannot amend the text: any amendment needs ratification by the five states the reform would bind. They can leave the UN, forfeiting legal personality and the collective goods membership provides, or stay and press reform through non-binding resolutions and coalitions. Eight decades of changed membership and geopolitical weight have not moved the ratification gate.
narrative_ontology:constraint_stakeholder(article_27_veto_power__oligopoly_reading, non_p5_member_states, payer,
    organized, generational, constrained, global).

% Bear the protection gap. When enforcement, referral, or humanitarian authorization is vetoed, they experience it as a specific failure in a specific place: a convoy not protected, a referral not made, a siege not condemned. They hold no standing in the Council and no route to petition it; the mechanism that would protect them is the same mechanism the permanent members are exempt from.
narrative_ontology:constraint_stakeholder(article_27_veto_power__oligopoly_reading, civilians_in_conflict_zones, payer,
    powerless, biographical, trapped, regional).

% Organize around Council enlargement and veto restraint: the G4 states, the African Union's Ezulwini consensus, the Uniting for Consensus group, and the ACT veto-restraint initiative. They have full procedural voice in the General Assembly but no place at the ratification gate; their proposals compete with each other as well as with the P5's preference for no change.
narrative_ontology:constraint_stakeholder(article_27_veto_power__oligopoly_reading, charter_reform_coalitions, excluded,
    organized, generational, constrained, global).

% Administers the Council's machinery: convenes meetings, files reports, implements mandates, and publicly urges restraint after vetoes it cannot prevent. Its authority depends on the Council it serves; it can set the agenda's tone but not the outcome, and its criticism of the veto is bounded by the need to keep the P5 engaged.
narrative_ontology:constraint_stakeholder(article_27_veto_power__oligopoly_reading, secretary_general_secretariat, agenda_setter,
    institutional, generational, constrained, global).

% The African Union, ECOWAS, the Arab League, NATO and others seek Council authorization for enforcement and are refused or ignored when a permanent member objects. They sometimes act anyway at the cost of legal cover. They are the practical alternative to Council paralysis and the reason the arrangement's suppression is not total.
narrative_ontology:constraint_stakeholder(article_27_veto_power__oligopoly_reading, regional_security_organizations, excluded,
    organized, generational, constrained, regional).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(article_27_veto_power__oligopoly_reading, p5_permanent_members).
narrative_ontology:fixing_cost_class(article_27_veto_power__oligopoly_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides the standing forum in which the five major powers communicate, authorize collective measures, and commit not to fight through the UN machinery; the veto ensures no enforcement action is adopted over a permanent member's objection.
% TRANSFER_FUNCTION: Moves decision authority over war, sanctions, referrals, membership, and the Charter itself from the member-state majority to five permanent members, who convert it into immunity, alliance protection, and bargaining leverage.
% ABSENT_VOICES: The non-P5 majority, whose only floor is the General Assembly (emergency special sessions, reform coalitions), and the civilians in conflict zones, who have no seat at all. Both would argue for veto restraint or abolition; neither is present at the ratification gate.
% DISAPPEARANCE_RATIONALE: With the veto gone, the Council could adopt enforcement measures against P5 interests; the P5 would either be bound by the Charter or leave it, and states would reorganize around regional or coalition arrangements. The Charter's universality and the P5's participation both depend on the privilege, so its removal reorganizes the order rather than leaving it unchanged.
% FOUNDING_PROBLEM: How to keep the five major wartime powers inside a collective security organization after 1945, ensuring that enforcement could not be turned against a great power without its consent.
% FOUNDING_PROBLEM_CORROBORATION: The P5 governments attest the problem is live, citing the absence of direct great-power war since 1945. From outside the beneficiary set: General Assembly reform coalitions (G4, African Union, Uniting for Consensus), the ACT veto-restraint initiative, and independent international-law scholarship attest the function has atrophied into incumbency protection. No neutral adjudicator exists for the counterfactual, which is why the status is contested rather than dead.
narrative_ontology:disappearance_verdict(article_27_veto_power__oligopoly_reading, world_rearranges).
narrative_ontology:founding_problem_status(article_27_veto_power__oligopoly_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(article_27_veto_power__oligopoly_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(article_27_veto_power__oligopoly_reading, 'none', 1).
narrative_ontology:epsilon_provenance(article_27_veto_power__oligopoly_reading, 0.72, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(article_27_veto_power__oligopoly_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(article_27_veto_power__oligopoly_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(article_27_veto_power__oligopoly_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.72: the veto's extraction is authority rent rather than material transfer, but it compounds. The P5 convert a 1945 war-ending bargain into permanent immunity from Chapter VII measures, a gate on institutional evolution, and a bargaining asset in alliance relations. Suppression is higher (0.82) because the operative lock is Article 108, not the veto itself: Charter amendment, binding enforcement against a P5, and judicial review of Council decisions are all closed by a rule the beneficiaries must consent to change. Accessibility collapse (0.72) records that workarounds exist (General Assembly emergency special sessions, regional organizations, coalitions of the willing, advisory opinions) but none binds a P5. Resistance (0.55) records the reform coalitions, the ACT veto-restraint initiative, and the Liechtenstein veto-initiative resolution: real pressure, structurally outflanked. Theater is moderate-high (0.60): Council debates, presidential statements, and humanitarian briefings are real activity, but a growing share addresses resolutions the veto will kill. The temporal series runs on one shared grid (0, 16, 32, 48, 64, 80 = 1945, 1961, 1977, 1993, 2009, 2025). Extraction rises monotonically as the gap between the 1945 configuration and the geopolitical order widens. Theater peaks during the Cold War deadlock, dips in the early 1990s when the Council briefly produced enforcement output, and rises again with the Syria, Ukraine, and Gaza veto sequences. Suppression-requirement follows the same dip and rise: while the Council delivered, the arrangement cost less to justify; as it stopped delivering, defending the privilege required more legitimation work.
 *
 * PERSPECTIVAL GAP:
 *   From the P5 seat the arrangement is a security guarantee and a responsibility: the veto prevents enforcement they judge against their interests, and the amendment rule protects an order they underwrote. From the non-P5 seat the same structure is a lock: a General Assembly majority can pass the same resolution for eighty years without producing a binding change. From the civilians' seat it is not a structure at all but the specific afternoon a convoy is not protected or a referral is not made. The engine should compute these seats differently from the same structural data; the authored claim does not adjudicate among them in advance.
 *
 * DIRECTIONALITY LOGIC:
 *   Declared beneficiaries are the P5: the arrangement subsidizes them with immunity, agenda control, and the amendment gate, and their arbitrage exit (use the Council when useful, bypass it when not) puts them nearest the beneficiary end. Declared victims are the non-P5 member states (organized, constrained exit: bound by decisions and Charter obligations, unable to amend) and civilians in conflict zones (powerless, trapped: no standing at all), who sit nearest the full-target end. The Secretariat and regional organizations are neither collectors nor targets: their authority is contingent on P5 tolerance, so they fall mid-range. No directionality overrides are authored; the beneficiary/victim declarations plus exit options already differentiate the seats.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether the Council is a coordination mechanism that turned extractive or a cover story over extraction. This reading holds the latter: the coordination residue (peacekeeping mandates, sanctions, humanitarian authorizations where the P5 agree) is real, but it is not what the veto protects. The veto protects the P5's exemption from the mechanism exactly where it would bind them, and the amendment lock keeps the arrangement from being corrected through its own coordination function. The residue question is held open in the coordination_residue omega rather than settled by fiat, so later adjudication can move the classification without re-authoring this reading's structural data.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement between the oligopoly reading and its sibling readings located?',
    'Structural comparison of the three readings of article_27_veto_power (coordination_reading, sovereignty_reading, oligopoly_reading): each classifies the same Article 27(3) text under a different beneficiary/victim structure.',
    'If the war-prevention function dominates, the veto is a coordination mechanism with low extraction; if the consent principle is accepted, the P5 exemption is a sovereignty entailment; if the oligopoly reading holds, it is extraction whose epsilon derives from blocked exit and suppressed alternatives. This story instantiates the oligopoly reading; the siblings are separate constraints, not alternative observables folded into this one.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Kernel-reading location: the Article 27(3) text is shared; the structural referent (whose consent, whose security, whose rents) is what differs.').

omega_variable(
    amendment_lock_causality,
    'Is the Article 108 ratification barrier the operative cause of the veto''s persistence, or would P5 privilege survive an amendable Charter through withdrawal or extra-UN power?',
    'Counterfactual comparison with institutions that lack an incumbent ratification lock (WTO consensus practice, NATO unanimity, League of Nations withdrawal, national treaty powers) and with P5 behavior outside the UN when the Council is bypassed.',
    'If the amendment lock is operative, the arrangement is a designed entrenchment mechanism and the authored suppression value stands. If P5 privilege is epiphenomenal to raw capability, the veto is closer to a capability fact and the extraction claim overstates the institutional cause.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(amendment_lock_causality, empirical, 'Whether Charter immutability or raw capability explains the veto''s persistence.').

omega_variable(
    client_state_beneficiary_scope,
    'Does the veto''s protection extend to P5 client states and allies, widening the beneficiary set beyond the five permanent members?',
    'Coding of vetoed resolutions by which state''s conduct was shielded (US vetoes shielding Israel, Russian vetoes shielding Syria) versus vetoes directly shielding a P5''s own conduct.',
    'If client protection is a large share, the oligopoly is a bloc structure rather than a five-seat structure, and future readings should widen the beneficiary class; the P5 remain the veto-holders either way.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(client_state_beneficiary_scope, empirical, 'Whether the effective beneficiary set is the P5 alone or P5 plus protected clients.').

omega_variable(
    coordination_residue,
    'How much genuine coordination output (peacekeeping mandates, sanctions, humanitarian authorizations, crisis communication) would be lost if the veto were removed or restrained?',
    'Comparison of Council output under veto-restraint episodes (abstentions in place of vetoes, the 1990-2010 period) with periods of heavy veto use, plus assessment of whether the P5 would remain engaged under a restrained regime.',
    'High residue would push the constraint toward hybrid coordination-plus-extraction; low residue supports the pure extraction claim. The claimed type is authored independently of this resolution.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(coordination_residue, conceptual, 'The boundary between genuine coordination and extraction for the veto.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(article_27_veto_power__oligopoly_reading, 0, 80).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(arti_tr_t0, article_27_veto_power__oligopoly_reading, theater_ratio, 0, 0.25).
narrative_ontology:measurement(arti_tr_t16, article_27_veto_power__oligopoly_reading, theater_ratio, 16, 0.5).
narrative_ontology:measurement(arti_tr_t32, article_27_veto_power__oligopoly_reading, theater_ratio, 32, 0.55).
narrative_ontology:measurement(arti_tr_t48, article_27_veto_power__oligopoly_reading, theater_ratio, 48, 0.4).
narrative_ontology:measurement(arti_tr_t64, article_27_veto_power__oligopoly_reading, theater_ratio, 64, 0.5).
narrative_ontology:measurement(arti_tr_t80, article_27_veto_power__oligopoly_reading, theater_ratio, 80, 0.6).

% Extraction over time
narrative_ontology:measurement(arti_be_t0, article_27_veto_power__oligopoly_reading, base_extractiveness, 0, 0.48).
narrative_ontology:measurement(arti_be_t16, article_27_veto_power__oligopoly_reading, base_extractiveness, 16, 0.55).
narrative_ontology:measurement(arti_be_t32, article_27_veto_power__oligopoly_reading, base_extractiveness, 32, 0.6).
narrative_ontology:measurement(arti_be_t48, article_27_veto_power__oligopoly_reading, base_extractiveness, 48, 0.63).
narrative_ontology:measurement(arti_be_t64, article_27_veto_power__oligopoly_reading, base_extractiveness, 64, 0.68).
narrative_ontology:measurement(arti_be_t80, article_27_veto_power__oligopoly_reading, base_extractiveness, 80, 0.72).

% Suppression requirement over time
narrative_ontology:measurement(arti_su_t0, article_27_veto_power__oligopoly_reading, suppression_requirement, 0, 0.6).
narrative_ontology:measurement(arti_su_t16, article_27_veto_power__oligopoly_reading, suppression_requirement, 16, 0.7).
narrative_ontology:measurement(arti_su_t32, article_27_veto_power__oligopoly_reading, suppression_requirement, 32, 0.72).
narrative_ontology:measurement(arti_su_t48, article_27_veto_power__oligopoly_reading, suppression_requirement, 48, 0.62).
narrative_ontology:measurement(arti_su_t64, article_27_veto_power__oligopoly_reading, suppression_requirement, 64, 0.75).
narrative_ontology:measurement(arti_su_t80, article_27_veto_power__oligopoly_reading, suppression_requirement, 80, 0.82).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(article_27_veto_power__oligopoly_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(article_27_veto_power__oligopoly_reading, article_27_veto_power__coordination_reading).
narrative_ontology:affects_constraint(article_27_veto_power__oligopoly_reading, article_27_veto_power__sovereignty_reading).

% DUAL FORMULATION NOTE:
% Article 27(3) is one kernel text with three declared readings, each a separate constraint with its own epsilon: coordination_reading (war prevention), sovereignty_reading (consent), oligopoly_reading (this story: incumbency rents). They share the text and the P5 seats but assign different beneficiary/victim structures, so their epsilon values are not averaged into one story. This constraint is the oligopoly member of that family; the sibling readings are linked here rather than folded into this classification.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

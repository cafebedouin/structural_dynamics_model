% ============================================================================
% CONSTRAINT STORY: feud_obligation_kernel__extraction_cycle_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-05
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_feud_obligation_kernel__extraction_cycle_reading, []).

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
 *   constraint_id: feud_obligation_kernel__extraction_cycle_reading
 *   human_readable: Blood-Feud Obligation as Destructive Extraction Cycle (Extraction-Cycle Reading)
 *   domain: legal-anthropology/medieval-history/comparative-political-systems
 *
 * SUMMARY:
 *   Blood-feud obligations bind kin to avenge or answer for a killing and to
 *   transmit the resulting debt across generations. This reading holds that
 *   the obligation is a destructive extraction cycle: it consumes the men,
 *   stores, and marriages of the households bound by it, burns the surplus of
 *   the cultivators who fund it, closes the roads on which trade depends, and
 *   prevents the territorial consolidation that would permit any other form
 *   of order. The crown and the church appear in this reading as
 *   beneficiaries rather than neutral pacifiers: the crown converts disorder
 *   into levies, forfeitures, and obedience, and the church administers the
 *   moral accounting that prices killing and receives the endowments that
 *   follow. Suppression is high because the obligation is enforced by honor
 *   and kin discipline rather than by any external power a participant could
 *   exit.
 *
 * KEY AGENTS:
 *   - feuding_kin_groups: Primary target (organized/constrained) - bear mortality, resource depletion, and the inherited debt.
 *   - avenging_warriors: Primary target (moderate/identity_locked) - carry the highest mortality and cannot exit without losing standing.
 *   - peasant_tenants: Primary target (powerless/trapped) - fund the cycle and absorb its violence without standing in the dispute.
 *   - royal_authority: Primary beneficiary (institutional/arbitrage) - converts disorder into revenue, obedience, and a claimed monopoly on violence.
 *   - ecclesiastical_institutions: Secondary beneficiary (organized/arbitrage) - administer the penitential pricing of killing and receive the endowments it generates.
 *   - merchant_towns: Excluded (organized/constrained) - bear closed roads and seized goods but have no voice in the honor councils.
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(feud_obligation_kernel__extraction_cycle_reading, 0.72).
domain_priors:suppression_score(feud_obligation_kernel__extraction_cycle_reading, 0.8).
domain_priors:theater_ratio(feud_obligation_kernel__extraction_cycle_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(feud_obligation_kernel__extraction_cycle_reading, extractiveness, 0.72).
narrative_ontology:constraint_metric(feud_obligation_kernel__extraction_cycle_reading, suppression_requirement, 0.8).
narrative_ontology:constraint_metric(feud_obligation_kernel__extraction_cycle_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(feud_obligation_kernel__extraction_cycle_reading, accessibility_collapse, 0.48).
narrative_ontology:constraint_metric(feud_obligation_kernel__extraction_cycle_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(feud_obligation_kernel__extraction_cycle_reading, tangled_rope).
narrative_ontology:human_readable(feud_obligation_kernel__extraction_cycle_reading, "Blood-Feud Obligation as Destructive Extraction Cycle (Extraction-Cycle Reading)").
narrative_ontology:topic_domain(feud_obligation_kernel__extraction_cycle_reading, "legal-anthropology/medieval-history/comparative-political-systems").

domain_priors:requires_active_enforcement(feud_obligation_kernel__extraction_cycle_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(feud_obligation_kernel__extraction_cycle_reading, '43a9cb38-d6b1-41fe-a6ea-f9e8a9e2f144').
narrative_ontology:cs_kernel_codification('43a9cb38-d6b1-41fe-a6ea-f9e8a9e2f144', distributed).
narrative_ontology:cs_authority_grounding('43a9cb38-d6b1-41fe-a6ea-f9e8a9e2f144', lineage).
narrative_ontology:cs_interpretation_layer_present('43a9cb38-d6b1-41fe-a6ea-f9e8a9e2f144').
narrative_ontology:cs_reading_relation('43a9cb38-d6b1-41fe-a6ea-f9e8a9e2f144', feud_obligation_kernel__stateless_coordination_reading, coexists_with).
narrative_ontology:cs_reading_relation('43a9cb38-d6b1-41fe-a6ea-f9e8a9e2f144', feud_obligation_kernel__christianized_pacification_reading, influences).
narrative_ontology:cs_axiom('43a9cb38-d6b1-41fe-a6ea-f9e8a9e2f144', foundational, feud_obligation_reproduces_extraction_cycle).
narrative_ontology:cs_axiom_status(feud_obligation_reproduces_extraction_cycle, holdable).
narrative_ontology:cs_axiom_grounding('43a9cb38-d6b1-41fe-a6ea-f9e8a9e2f144', feud_obligation_reproduces_extraction_cycle, empirically_contingent).
narrative_ontology:cs_axiom('43a9cb38-d6b1-41fe-a6ea-f9e8a9e2f144', secondary, honor_debt_is_inheritable_and_collectable).
narrative_ontology:cs_axiom_status(honor_debt_is_inheritable_and_collectable, holdable).
narrative_ontology:cs_axiom_grounding('43a9cb38-d6b1-41fe-a6ea-f9e8a9e2f144', honor_debt_is_inheritable_and_collectable, conventional).
narrative_ontology:cs_reference_frame('43a9cb38-d6b1-41fe-a6ea-f9e8a9e2f144', honor_bound_reciprocity_cycle).
narrative_ontology:cs_drift_state('43a9cb38-d6b1-41fe-a6ea-f9e8a9e2f144', late_medieval_state_consolidation, gap(axiom_overriding, substantial, true)).
narrative_ontology:cs_created_at('43a9cb38-d6b1-41fe-a6ea-f9e8a9e2f144', '').
narrative_ontology:cs_kernel_id(feud_obligation_kernel__extraction_cycle_reading, feud_obligation_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(feud_obligation_kernel__extraction_cycle_reading, royal_authority).
narrative_ontology:constraint_beneficiary(feud_obligation_kernel__extraction_cycle_reading, ecclesiastical_institutions).
narrative_ontology:constraint_victim(feud_obligation_kernel__extraction_cycle_reading, feuding_kin_groups).
narrative_ontology:constraint_victim(feud_obligation_kernel__extraction_cycle_reading, avenging_warriors).
narrative_ontology:constraint_victim(feud_obligation_kernel__extraction_cycle_reading, peasant_tenants).
narrative_ontology:constraint_vindicates(feud_obligation_kernel__extraction_cycle_reading, honor_as_jural_personality).
narrative_ontology:constraint_vindicates(feud_obligation_kernel__extraction_cycle_reading, collective_kin_liability).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Households bound to pursue or answer for a killing. Each death opens a debt the kin must collect or discharge by payment; renouncing it forfeits standing and leaves the kin defenseless, while pursuing it consumes men, horses, stores, and the marriages that would otherwise fund the next generation. They can buy peace by composition if the opposing kin will take it, but the price is set by honor and rises with each escalation.
narrative_ontology:constraint_stakeholder(feud_obligation_kernel__extraction_cycle_reading, feuding_kin_groups, payer,
    organized, generational, constrained, regional).

% Young kinsmen whose standing, marriage prospects, and place in the household depend on taking part in the vengeance. Flight is possible in fact but means permanent dishonor and loss of kin support; the obligation is not experienced as an external demand but as who one is. They carry the highest mortality of the cycle.
narrative_ontology:constraint_stakeholder(feud_obligation_kernel__extraction_cycle_reading, avenging_warriors, payer,
    moderate, biographical, identity_locked, regional).

% Cultivators whose fields, granaries, and animals are burned or requisitioned by whichever retinue passes. They have no standing in the honor dispute and no way to claim compensation from either side; their surplus funds the feud and their bodies absorb its violence. Flight to towns or wilderness is the only exit and is itself costly.
narrative_ontology:constraint_stakeholder(feud_obligation_kernel__extraction_cycle_reading, peasant_tenants, payer,
    powerless, biographical, trapped, local).

% The crown and the princes who imitate it sell protection and peace: they issue truces, offer courts, and demand levies, fines, and forfeitures in exchange for restraining the feud. Each feud arbitrated converts private disorder into revenue and into a claim of obedience. The crown can play feuding houses against each other and gains whether the feud continues, as a source of forfeiture and dependence, or is settled, as a source of legitimacy and taxation.
narrative_ontology:constraint_stakeholder(feud_obligation_kernel__extraction_cycle_reading, royal_authority, beneficiary,
    institutional, generational, arbitrage, national).
narrative_ontology:stakeholder_secondary_role(feud_obligation_kernel__extraction_cycle_reading, royal_authority, agenda_setter).

% Monasteries, bishoprics, and clergy who administer the moral accounting of the feud: penitentials price each killing, penance is commuted into pilgrimage, donation, and endowment, and masses for the slain are paid for by survivors. They receive land and rents from both sides and are exempt from reprisal under the peace of the church. They also preach peace, but the moral economy they administer is funded by the cycle they condemn.
narrative_ontology:constraint_stakeholder(feud_obligation_kernel__extraction_cycle_reading, ecclesiastical_institutions, beneficiary,
    organized, generational, arbitrage, continental).

% Towns and merchants whose markets depend on roads the feud closes, whose goods are seized by retinues, and who pay both sides for passage. They would argue for a peace binding the nobility and for courts that enforce it; they are outside the honor conversation that decides whether a feud continues, and their petitions carry no weight in kin councils. Their walls are their only answer, and walls are expensive.
narrative_ontology:constraint_stakeholder(feud_obligation_kernel__extraction_cycle_reading, merchant_towns, excluded,
    organized, biographical, constrained, regional).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(feud_obligation_kernel__extraction_cycle_reading, royal_authority).
narrative_ontology:fixing_cost_class(feud_obligation_kernel__extraction_cycle_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Underwrites the security of persons and property among armed kin groups where no central court can compel a wrongdoer to appear: a wrong is answered by the kin of the wronged, and the credible prospect of retaliation makes aggression costly. It also supplies a settlement procedure (composition, arbitration, oath-helpers, marriage alliance) for disputes that would otherwise end in extermination.
% TRANSFER_FUNCTION: Moves men, horses, stores, and future obligations between households: the kin of the slain acquire a claim on the killer's kin, discharged in blood or in composition silver. The crown converts the disorder into fines, forfeitures, wardships, and war levies; the church converts killing into penance, pilgrimage, and land endowment. The surplus of peasant cultivators funds the whole circuit.
% ABSENT_VOICES: Peasant cultivators who bear burning and requisition, and the towns whose trade the feud closes, have no standing in the honor councils that decide whether a feud continues; women whose marriages are the currency of settlement are spoken for rather than speaking. They would argue for a peace binding the nobility and for courts with enforcement behind them.
% DISAPPEARANCE_RATIONALE: If the obligation vanished overnight, kin security would have no enforcement behind it until a substitute appeared; the composition economy, the honor standing of households, the moral revenues of the church, and the crown's bargaining leverage would all lose their object. Crown courts would inherit the disputes, but not overnight, and households that had invested generations in vengeance claims would find them worthless.
% FOUNDING_PROBLEM: To secure persons and property and to settle disputes among armed kin groups when no central power can compel a wrongdoer to answer.
% FOUNDING_PROBLEM_CORROBORATION: The feuding kin groups themselves attest that the obligation was the only enforcement available to them, and the stateless-coordination reading rests on that attestation. From outside the beneficiary set, town charters and merchant petitions attest the disorder's costs, and peace legislation of councils and princes presupposes that kin violence endangered non-combatants. The royal and ecclesiastical beneficiaries attest that the problem is solved and their authority required; their attestation is interested and is not counted as corroboration.
narrative_ontology:disappearance_verdict(feud_obligation_kernel__extraction_cycle_reading, world_rearranges).
narrative_ontology:founding_problem_status(feud_obligation_kernel__extraction_cycle_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(feud_obligation_kernel__extraction_cycle_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(feud_obligation_kernel__extraction_cycle_reading, 'none', 1).
narrative_ontology:epsilon_provenance(feud_obligation_kernel__extraction_cycle_reading, 0.72, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(feud_obligation_kernel__extraction_cycle_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(feud_obligation_kernel__extraction_cycle_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(feud_obligation_kernel__extraction_cycle_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is high (0.72) because the cycle's costs fall on the households that must sustain it and on the cultivators who fund it, while the surplus it destroys is not replaced. Suppression is higher (0.80) because exit from the obligation is governed by honor and kin discipline rather than by choice; the arrangement holds its participants without an external enforcer. Theater is moderate (0.45) and rising: as the crown claims the monopoly on violence, honor discourse keeps organizing noble conduct while effective coercion migrates to princely courts, so a growing share of feud activity is display and status maintenance rather than settlement. Accessibility collapse is moderate (0.48): composition, royal courts, church peace, flight, and monastic exit were all real alternatives, but each was costly and none was reliably available. Resistance (0.55) is the standing pressure from towns, peasants, preachers of peace, and the crown's own courts. The temporal series share one grid so every metric is authored at every examined point.
 *
 * PERSPECTIVAL GAP:
 *   From the household's seat the obligation is justice and defense: without it a killing goes unpunished and the kin are prey. From the crown's seat it is disorder to be licensed, arbitrated, or sold. From the peasant's seat it is weather - an unresisted burning whose cause is invisible and whose compensation is unavailable. From the church's seat it is sin to be priced and forgiven. The engine computes these seats separately from the structural data; the authored metrics do not adjudicate among them.
 *
 * DIRECTIONALITY LOGIC:
 *   The feuding kin, the warriors, and the peasant tenants are the targets: they pay in lives, stores, and surplus, and their exit options are constrained, identity-locked, or trapped. The crown and the church are beneficiaries: they collect revenue, land, obedience, and moral authority without bearing the violence. The towns are excluded rather than coordinated - they pay, but are not admitted to the conversation that decides whether the feud continues.
 *
 * MANDATROPHY ANALYSIS:
 *   The disputed question is whether the feud is a Snare hidden under a coordination story or a Tangled Rope whose extraction is the price of order. The classification does not settle that by assertion: the beneficiary and victim declarations record who collects and who pays, requires_active_enforcement records that kin discipline maintains the arrangement, and the omega coordination_extraction_separability records the test that would resolve it. If the coordination function survives removal of the extraction, the type is Snare; if it does not, the extraction is the cost of stateless order.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement between this reading and its siblings located: in the feud''s net product, in the beneficiary set, or in the legitimacy of the violence?',
    'Cross-reading comparison of the three constraints emitted from feud_obligation_kernel: if their extractiveness values differ mainly through beneficiary and victim assignment while suppression agrees, the disagreement is distributive; if suppression itself differs, the disagreement is about the mechanism.',
    'If the disagreement is distributive, the readings are compatible descriptions of one arrangement; if it is about mechanism, at least one reading is structurally false.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Locates this reading''s disagreement with its sibling readings of the same kernel.').

omega_variable(
    coordination_extraction_separability,
    'Does the feud''s dispute-settlement and deterrence function survive when its extraction is removed, or is the extraction the price of the coordination?',
    'Compare feud regimes against composition-heavy alternatives (Icelandic arbitration, royal courts, church peace) on homicide rates and the durability of settlements: if order persists without the cycle, coordination is separable.',
    'If separable, the feud is a Snare with a coordination cover story; if inseparable, it is a Tangled Rope whose extraction is the cost of stateless order.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(coordination_extraction_separability, empirical, 'Whether the feud''s order-producing function and its extraction are separable.').

omega_variable(
    royal_beneficiary_attribution,
    'Does royal authority benefit from the feud''s persistence or only from its resolution?',
    'Ledger analysis of royal revenue from forfeitures, fines, wardships, and war levies against the cost of peace enforcement: if crown revenue rises with feud activity, the crown is a beneficiary of the cycle and not only of its suppression.',
    'If the crown profits from the cycle, the beneficiary seat is structurally implicated in its reproduction and the monopoly-on-violence account of pacification is partly legitimization; if not, the crown benefits only from resolution and the beneficiary claim is weaker.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(royal_beneficiary_attribution, empirical, 'Whether royal authority profits from the feud cycle itself or only from ending it.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(feud_obligation_kernel__extraction_cycle_reading, 0, 100).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(feud_tr_t0, feud_obligation_kernel__extraction_cycle_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(feud_tr_t20, feud_obligation_kernel__extraction_cycle_reading, theater_ratio, 20, 0.26).
narrative_ontology:measurement(feud_tr_t40, feud_obligation_kernel__extraction_cycle_reading, theater_ratio, 40, 0.31).
narrative_ontology:measurement(feud_tr_t60, feud_obligation_kernel__extraction_cycle_reading, theater_ratio, 60, 0.36).
narrative_ontology:measurement(feud_tr_t80, feud_obligation_kernel__extraction_cycle_reading, theater_ratio, 80, 0.41).
narrative_ontology:measurement(feud_tr_t100, feud_obligation_kernel__extraction_cycle_reading, theater_ratio, 100, 0.45).

% Extraction over time
narrative_ontology:measurement(feud_be_t0, feud_obligation_kernel__extraction_cycle_reading, base_extractiveness, 0, 0.55).
narrative_ontology:measurement(feud_be_t20, feud_obligation_kernel__extraction_cycle_reading, base_extractiveness, 20, 0.62).
narrative_ontology:measurement(feud_be_t40, feud_obligation_kernel__extraction_cycle_reading, base_extractiveness, 40, 0.68).
narrative_ontology:measurement(feud_be_t60, feud_obligation_kernel__extraction_cycle_reading, base_extractiveness, 60, 0.71).
narrative_ontology:measurement(feud_be_t80, feud_obligation_kernel__extraction_cycle_reading, base_extractiveness, 80, 0.72).
narrative_ontology:measurement(feud_be_t100, feud_obligation_kernel__extraction_cycle_reading, base_extractiveness, 100, 0.72).

% Suppression requirement over time
narrative_ontology:measurement(feud_su_t0, feud_obligation_kernel__extraction_cycle_reading, suppression_requirement, 0, 0.55).
narrative_ontology:measurement(feud_su_t20, feud_obligation_kernel__extraction_cycle_reading, suppression_requirement, 20, 0.62).
narrative_ontology:measurement(feud_su_t40, feud_obligation_kernel__extraction_cycle_reading, suppression_requirement, 40, 0.68).
narrative_ontology:measurement(feud_su_t60, feud_obligation_kernel__extraction_cycle_reading, suppression_requirement, 60, 0.73).
narrative_ontology:measurement(feud_su_t80, feud_obligation_kernel__extraction_cycle_reading, suppression_requirement, 80, 0.77).
narrative_ontology:measurement(feud_su_t100, feud_obligation_kernel__extraction_cycle_reading, suppression_requirement, 100, 0.8).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(feud_obligation_kernel__extraction_cycle_reading, enforcement_mechanism).

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

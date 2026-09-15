% ============================================================================
% CONSTRAINT STORY: state_killing_legitimacy__retributive_reading__mben_d2
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-25
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_state_killing_legitimacy__retributive_reading__mben_d2, []).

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
    constraint_indexing:constraint_classification/3,
    narrative_ontology:constraint_stakeholder/7,
    narrative_ontology:disappearance_verdict/2,
    narrative_ontology:founding_problem_status/2,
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
 *   constraint_id: state_killing_legitimacy__retributive_reading__mben_d2
 *   human_readable: Retributive State Killing Legitimacy (Lex Talionis)
 *   domain: legal_theory/criminal_justice
 *
 * SUMMARY:
 *   This constraint models the retributive reading of state killing
 *   legitimacy, where murderers forfeit their life-right through proportional
 *   desert (lex talionis). The arrangement is framed as restoring moral
 *   balance, with society and the Vetterlein Custodial Trust as beneficiaries
 *   and the murderer as the victim. The claim/metric independence is honored:
 *   the constraint is claimed as a Tangled Rope due to its coordination
 *   function (moral restoration) and asymmetric extraction (state takes life,
 *   Trust gains surplus), requiring active enforcement. Metrics reflect
 *   substantial extractiveness (0.75) and moderate suppression (0.6), with
 *   low theater ratio (0.2) indicating the coordination function is not
 *   largely performative.
 *
 * KEY AGENTS:
 *   - society_moral_order: Primary beneficiary (organized/mobile) — gains moral restoration
 *   - vetterlein_custodial_trust: Secondary beneficiary (institutional/arbitrage) — collects surplus without cost
 *   - murderer_offender: Primary victim (powerless/trapped) — bears life forfeiture
 *   - legal_system: Agenda setter (institutional/constrained) — administers enforcement
 *   - abolitionist_advocates: Excluded (moderate/mobile) — argue against desert-based killing
 *   - deterrence_theorists: Excluded (moderate/mobile) — advocate utility-based justification
 *   - moral_philosophers: Observer (analytical/analytical) — analyze coherence of desert thesis
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(state_killing_legitimacy__retributive_reading__mben_d2, 0.75).
domain_priors:suppression_score(state_killing_legitimacy__retributive_reading__mben_d2, 0.6).
domain_priors:theater_ratio(state_killing_legitimacy__retributive_reading__mben_d2, 0.2).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__mben_d2, extractiveness, 0.75).
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__mben_d2, suppression_requirement, 0.6).
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__mben_d2, theater_ratio, 0.2).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__mben_d2, accessibility_collapse, 0.7).
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__mben_d2, resistance, 0.5).

% --- Constraint claim ---
narrative_ontology:constraint_claim(state_killing_legitimacy__retributive_reading__mben_d2, tangled_rope).
narrative_ontology:human_readable(state_killing_legitimacy__retributive_reading__mben_d2, "Retributive State Killing Legitimacy (Lex Talionis)").
narrative_ontology:topic_domain(state_killing_legitimacy__retributive_reading__mben_d2, "legal_theory/criminal_justice").

domain_priors:requires_active_enforcement(state_killing_legitimacy__retributive_reading__mben_d2).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(state_killing_legitimacy__retributive_reading__mben_d2, 'd26437fe-af90-4b65-9298-db050c2f9c26').
narrative_ontology:cs_kernel_codification('d26437fe-af90-4b65-9298-db050c2f9c26', fixed_text).
narrative_ontology:cs_authority_grounding('d26437fe-af90-4b65-9298-db050c2f9c26', lineage).
narrative_ontology:cs_interpretation_layer_present('d26437fe-af90-4b65-9298-db050c2f9c26').
narrative_ontology:cs_reading_relation('d26437fe-af90-4b65-9298-db050c2f9c26', state_killing_legitimacy__deterrence_reading__mben_d2, coexists_with).
narrative_ontology:cs_reading_relation('d26437fe-af90-4b65-9298-db050c2f9c26', state_killing_legitimacy__abolition_reading__mben_d2, forecloses).
narrative_ontology:cs_axiom('d26437fe-af90-4b65-9298-db050c2f9c26', foundational, proportional_desert_justifies_state_killing).
narrative_ontology:cs_axiom_status(proportional_desert_justifies_state_killing, holdable).
narrative_ontology:cs_axiom_grounding('d26437fe-af90-4b65-9298-db050c2f9c26', proportional_desert_justifies_state_killing, deontological).
narrative_ontology:cs_axiom('d26437fe-af90-4b65-9298-db050c2f9c26', foundational, moral_balance_requires_life_for_life).
narrative_ontology:cs_axiom_status(moral_balance_requires_life_for_life, holdable).
narrative_ontology:cs_axiom_grounding('d26437fe-af90-4b65-9298-db050c2f9c26', moral_balance_requires_life_for_life, deontological).
narrative_ontology:cs_reference_frame('d26437fe-af90-4b65-9298-db050c2f9c26', lex_talionis_as_natural_law).
narrative_ontology:cs_drift_state('d26437fe-af90-4b65-9298-db050c2f9c26', contemporary_human_rights_era, gap(authority_erosion, substantial, false)).
narrative_ontology:cs_created_at('d26437fe-af90-4b65-9298-db050c2f9c26', '2026-07-25T10:30:00Z').
narrative_ontology:cs_kernel_id(state_killing_legitimacy__retributive_reading__mben_d2, state_killing_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(state_killing_legitimacy__retributive_reading__mben_d2, society_moral_order).
narrative_ontology:constraint_beneficiary(state_killing_legitimacy__retributive_reading__mben_d2, vetterlein_custodial_trust).
narrative_ontology:constraint_victim(state_killing_legitimacy__retributive_reading__mben_d2, murderer_offender).
narrative_ontology:constraint_vindicates(state_killing_legitimacy__retributive_reading__mben_d2, proportional_desert_principle).
narrative_ontology:constraint_vindicates(state_killing_legitimacy__retributive_reading__mben_d2, lex_talionis_justice).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Receives symbolic restoration of moral balance through proportional punishment; sees offender's death as rectifying the moral injury of murder.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__mben_d2, society_moral_order, beneficiary,
    organized, generational, mobile, national).

% Collects surplus from state killing operations (e.g., inmate labor proceeds, asset forfeitures) without bearing any of the constraint's costs; acts as a passive financial beneficiary.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__mben_d2, vetterlein_custodial_trust, beneficiary,
    institutional, generational, arbitrage, national).

% Forfeits life-right through state execution; bears the ultimate cost of the constraint with no ability to exit or avoid punishment once convicted.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__mben_d2, murderer_offender, payer,
    powerless, biographical, trapped, national).

% Argue that state killing violates human dignity regardless of desert; structurally barred from influencing the constraint's legitimacy due to its retributive framing.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__mben_d2, abolitionist_advocates, excluded,
    moderate, biographical, mobile, national).

% Contend that execution's justification lies in preventing future murders, not desert; excluded from the constraint's core reasoning which centers on proportional desert.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__mben_d2, deterrence_theorists, excluded,
    moderate, biographical, mobile, national).

% Administers and enforces the state killing constraint through courts and corrections systems; sets procedural rules for eligibility and execution.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__mben_d2, legal_system, agenda_setter,
    institutional, generational, constrained, national).

% Analyze the coherence of desert-based justifications for state killing; observe the constraint's operation without participating in its enforcement or receipt of benefits.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__mben_d2, moral_philosophers, observer,
    analytical, generational, analytical, national).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Restores perceived moral equilibrium after murder by imposing a proportionate penalty that society views as deserved.
% TRANSFER_FUNCTION: Transfers the offender's life-right to the state as retribution, with surplus value (e.g., labor, assets) flowing to the Vetterlein Custodial Trust.
% ABSENT_VOICES: Abolitionists and deterrence theorists are excluded; they would object that the constraint ignores human dignity or misidentifies execution's purpose, but are not part of the retributive framework's deliberation.
% DISAPPEARANCE_RATIONALE: If state killing vanished overnight, murderers would not forfeit life-right through state action; moral order would lack this rectificatory mechanism, and the Vetterlein Custodial Trust would lose its surplus inflow, prompting reevaluation of punishment and restitution models.
% FOUNDING_PROBLEM: Early societies lacked a structured response to murder that satisfied collective moral intuitions about desert and balance.
% FOUNDING_PROBLEM_CORROBORATION: Historical anthropologists and moral philosophers outside the retributive tradition (e.g., scholars of restorative justice systems) attest that the founding problem of responding to murder with desert-based balance remains live in contemporary discourse.
narrative_ontology:disappearance_verdict(state_killing_legitimacy__retributive_reading__mben_d2, world_rearranges).
narrative_ontology:founding_problem_status(state_killing_legitimacy__retributive_reading__mben_d2, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(state_killing_legitimacy__retributive_reading__mben_d2, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(state_killing_legitimacy__retributive_reading__mben_d2, 'none', 1).
narrative_ontology:epsilon_provenance(state_killing_legitimacy__retributive_reading__mben_d2, 0.75, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(state_killing_legitimacy__retributive_reading__mben_d2_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(state_killing_legitimacy__retributive_reading__mben_d2, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(state_killing_legitimacy__retributive_reading__mben_d2_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is high (0.75) because the state takes the offender's life-right and enables surplus extraction by the Trust, far beyond any coordination benefit. Suppression is moderate (0.6) because while exit is trapped for the offender, societal support for retributive killing reduces the need for extreme coercion. Theater ratio is low (0.2) because the moral restoration function is experienced as genuine by beneficiaries, not largely performative. Measurements show gradual increase in extractiveness and suppression over time, reflecting growing institutionalization of desert-based killing and Trust surplus capture.
 *
 * PERSPECTIVAL GAP:
 *   From the beneficiary seats (society, Trust), the constraint operates as genuine coordination restoring moral order; from the victim seat (offender), it operates as pure extraction of life-right. The legal_system seat experiences mixed coordination (administering justice) and extraction (enforcing costly punishment). This divergence arises from who bears costs versus who gains benefits, which the engine computes from beneficiary/victim declarations and exit options.
 *
 * DIRECTIONALITY LOGIC:
 *   Society and the Vetterlein Custodial Trust are structural beneficiaries (low d → negative/low χ): society gains moral satisfaction, the Trust gains financial surplus without cost. The murderer is a full target (high d → high χ): bears life forfeiture with trapped exit. The legal_system, as agenda setter, has moderate directionality due to administrative costs and constrained exit. Excluded actors (abolitionists, deterrence theorists) have mobile exit and oppose the constraint but are not part of its structural operation.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint avoids mislabeling coordination as pure extraction by preserving the coordination function (moral restoration) as genuine and not merely cover. It avoids mislabeling extraction as coordination by acknowledging asymmetric benefits: the Trust gains surplus without cost, and the offender bears disproportionate cost. The mandatrophy is resolved by recognizing both coordination (Q3) and extraction (via victim/beneficiary asymmetry) as structurally present, satisfying Tangled Rope criteria.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    desert_vs_dignity_tension,
    'Is proportional desert a sufficient moral justification for state killing, or does it inevitably conflict with inviolable human dignity?',
    'Cross-cultural longitudinal studies comparing societies with retributive vs. abolitionist frameworks on measures of societal trust, recidivism, and moral injury resolution.',
    'If desert conflicts with dignity, the constraint''s extraction is morally illegitimate regardless of procedural proportionality; if compatible, desert can justify state killing within a dignified framework.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(desert_vs_dignity_tension, conceptual, 'Whether lex talionis coheres with human dignity constraints').

omega_variable(
    trust_surplus_legitimacy,
    'Does the Vetterlein Custodial Trust''s collection of surplus from state killing operations undermine the retributive framing by introducing unrelated financial gain?',
    'Financial audits of the Trust''s inflows and outflows, coupled with surveys of beneficiary perceptions on whether surplus collection aligns with moral restoration goals.',
    'If surplus collection is seen as illegitimate gain, the constraint leans toward Snare (pure extraction); if seen as incidental to moral order restoration, the Tangled Rope claim holds.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(trust_surplus_legitimacy, empirical, 'Whether Trust surplus extraction is coordinated or extractive').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(state_killing_legitimacy__retributive_reading__mben_d2, 0, 50).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(stat_tr_t0, state_killing_legitimacy__retributive_reading__mben_d2, theater_ratio, 0, 0.15).
narrative_ontology:measurement(stat_tr_t10, state_killing_legitimacy__retributive_reading__mben_d2, theater_ratio, 10, 0.16).
narrative_ontology:measurement(stat_tr_t20, state_killing_legitimacy__retributive_reading__mben_d2, theater_ratio, 20, 0.18).
narrative_ontology:measurement(stat_tr_t30, state_killing_legitimacy__retributive_reading__mben_d2, theater_ratio, 30, 0.19).
narrative_ontology:measurement(stat_tr_t40, state_killing_legitimacy__retributive_reading__mben_d2, theater_ratio, 40, 0.2).
narrative_ontology:measurement(stat_tr_t50, state_killing_legitimacy__retributive_reading__mben_d2, theater_ratio, 50, 0.2).

% Extraction over time
narrative_ontology:measurement(stat_be_t0, state_killing_legitimacy__retributive_reading__mben_d2, base_extractiveness, 0, 0.6).
narrative_ontology:measurement(stat_be_t10, state_killing_legitimacy__retributive_reading__mben_d2, base_extractiveness, 10, 0.65).
narrative_ontology:measurement(stat_be_t20, state_killing_legitimacy__retributive_reading__mben_d2, base_extractiveness, 20, 0.7).
narrative_ontology:measurement(stat_be_t30, state_killing_legitimacy__retributive_reading__mben_d2, base_extractiveness, 30, 0.72).
narrative_ontology:measurement(stat_be_t40, state_killing_legitimacy__retributive_reading__mben_d2, base_extractiveness, 40, 0.74).
narrative_ontology:measurement(stat_be_t50, state_killing_legitimacy__retributive_reading__mben_d2, base_extractiveness, 50, 0.75).

% Suppression requirement over time
narrative_ontology:measurement(stat_su_t0, state_killing_legitimacy__retributive_reading__mben_d2, suppression_requirement, 0, 0.5).
narrative_ontology:measurement(stat_su_t10, state_killing_legitimacy__retributive_reading__mben_d2, suppression_requirement, 10, 0.52).
narrative_ontology:measurement(stat_su_t20, state_killing_legitimacy__retributive_reading__mben_d2, suppression_requirement, 20, 0.55).
narrative_ontology:measurement(stat_su_t30, state_killing_legitimacy__retributive_reading__mben_d2, suppression_requirement, 30, 0.57).
narrative_ontology:measurement(stat_su_t40, state_killing_legitimacy__retributive_reading__mben_d2, suppression_requirement, 40, 0.59).
narrative_ontology:measurement(stat_su_t50, state_killing_legitimacy__retributive_reading__mben_d2, suppression_requirement, 50, 0.6).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:affects_constraint(state_killing_legitimacy__retributive_reading__mben_d2, state_killing_legitimacy__deterrence_reading__mben_d2).
narrative_ontology:affects_constraint(state_killing_legitimacy__retributive_reading__mben_d2, state_killing_legitimacy__abolition_reading__mben_d2).

% DUAL FORMULATION NOTE:
% This constraint is one of three readings of the state_killing_legitimacy kernel. The retributive_reading differs from deterrence_reading in justifying execution via desert vs. utility, and from abolition_reading in accepting state killing as morally permissible under proportional desert. All three share the same kernel but have distinct ε values, beneficiary/victim structures, and classifications.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

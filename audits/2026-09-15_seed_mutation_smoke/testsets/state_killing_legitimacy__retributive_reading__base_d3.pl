% ============================================================================
% CONSTRAINT STORY: state_killing_legitimacy__retributive_reading__base_d3
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_state_killing_legitimacy__retributive_reading__base_d3, []).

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
    narrative_ontology:boltzmann_floor_override/2,
    constraint_indexing:constraint_classification/3,
    narrative_ontology:constraint_stakeholder/7,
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
    narrative_ontology:cs_created_at/2,
    narrative_ontology:epsilon_provenance/5,
    narrative_ontology:human_readable/2,
    narrative_ontology:topic_domain/2.

/* ==========================================================================
   1. NARRATIVE CONTEXT
   ========================================================================== */

/**
 * CONSTRAINT IDENTIFICATION
 *   constraint_id: state_killing_legitimacy__retributive_reading__base_d3
 *   human_readable: Retributive State Killing Legitimacy (Lex Talionis)
 *   domain: criminal_justice/political_philosophy
 *
 * SUMMARY:
 *   The state claims legitimacy to kill convicted murderers based on the
 *   offender having forfeited their right to life through proportional desert
 *   (lex talionis). This retributive reading frames execution as restoring
 *   moral balance by making the offender pay the ultimate price for taking a
 *   life. Society/moral order is positioned as the beneficiary of this
 *   restoration, while convicted murderers are the victims who bear the cost.
 *   The constraint requires active enforcement to overcome moral objections
 *   and practical barriers to state killing.
 *
 * KEY AGENTS:
 *   - convicted_murderers: Primary target (powerless/exit_options: trapped) — bears extraction through loss of life-right
 *   - society_moral_order: Primary beneficiary (institutional/exit_options: arbitrage) — benefits from restored moral balance
 *   - executioners: Secondary agent (organized/exit_options: constrained) — administers the killing but does not collect the gain
 *   - abolitionist_advocates: Excluded voice (powerless/exit_options: mobile) — would object if present but structurally barred from influence
 *   - legal_theorists: Analytical observer (analytical/exit_options: analytical) — evaluates the coherence of desert-based legitimacy
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(state_killing_legitimacy__retributive_reading__base_d3, 0.82).
domain_priors:suppression_score(state_killing_legitimacy__retributive_reading__base_d3, 0.75).
domain_priors:theater_ratio(state_killing_legitimacy__retributive_reading__base_d3, 0.15).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__base_d3, extractiveness, 0.82).
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__base_d3, suppression_requirement, 0.75).
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__base_d3, theater_ratio, 0.15).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__base_d3, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__base_d3, resistance, 0.4).

% --- Constraint claim ---
narrative_ontology:constraint_claim(state_killing_legitimacy__retributive_reading__base_d3, tangled_rope).
narrative_ontology:human_readable(state_killing_legitimacy__retributive_reading__base_d3, "Retributive State Killing Legitimacy (Lex Talionis)").
narrative_ontology:topic_domain(state_killing_legitimacy__retributive_reading__base_d3, "criminal_justice/political_philosophy").

domain_priors:requires_active_enforcement(state_killing_legitimacy__retributive_reading__base_d3).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(state_killing_legitimacy__retributive_reading__base_d3, '5012e620-40b2-4175-bfdf-e124963728c7').
narrative_ontology:cs_kernel_codification('5012e620-40b2-4175-bfdf-e124963728c7', formalized).
narrative_ontology:cs_authority_grounding('5012e620-40b2-4175-bfdf-e124963728c7', extraction).
narrative_ontology:cs_interpretation_layer_present('5012e620-40b2-4175-bfdf-e124963728c7').
narrative_ontology:cs_reading_relation('5012e620-40b2-4175-bfdf-e124963728c7', state_killing_legitimacy__deterrence_reading__base_d3, coexists_with).
narrative_ontology:cs_reading_relation('5012e620-40b2-4175-bfdf-e124963728c7', state_killing_legitimacy__abolition_reading__base_d3, forecloses).
narrative_ontology:cs_axiom('5012e620-40b2-4175-bfdf-e124963728c7', foundational, life_right_forfeitable_via_desert).
narrative_ontology:cs_axiom_status(life_right_forfeitable_via_desert, holdable).
narrative_ontology:cs_axiom_grounding('5012e620-40b2-4175-bfdf-e124963728c7', life_right_forfeitable_via_desert, deontological).
narrative_ontology:cs_axiom('5012e620-40b2-4175-bfdf-e124963728c7', foundational, proportional_desert_restores_moral_order).
narrative_ontology:cs_axiom_status(proportional_desert_restores_moral_order, holdable).
narrative_ontology:cs_axiom_grounding('5012e620-40b2-4175-bfdf-e124963728c7', proportional_desert_restores_moral_order, deontological).
narrative_ontology:cs_created_at('5012e620-40b2-4175-bfdf-e124963728c7', '').
narrative_ontology:cs_kernel_id(state_killing_legitimacy__retributive_reading__base_d3, state_killing_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(state_killing_legitimacy__retributive_reading__base_d3, society_moral_order).
narrative_ontology:constraint_victim(state_killing_legitimacy__retributive_reading__base_d3, convicted_murderers).
narrative_ontology:constraint_vindicates(state_killing_legitimacy__retributive_reading__base_d3, proportional_justice_principle).
narrative_ontology:constraint_vindicates(state_killing_legitimacy__retributive_reading__base_d3, moral_desert_theory).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Have been convicted of murder and face state-administered execution based on proportional desert calculations. They bear the irreversible cost of life forfeiture, with legal barriers preventing appeals to private vengeance or alternative punishments in retributive frameworks. Their exit is trapped due to loss of legal personhood and state monopoly on lethal force.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__base_d3, convicted_murderers, payer,
    powerless, biographical, trapped, national).

% Positions itself as the beneficiary of restored moral balance through proportional state killing. Gains symbolic validation of justice norms and deterrence of personal vengeance, but does not collect material rents from the constraint's operation. Has arbitrage exit through ability to shift to alternative justice frameworks (e.g., restorative, rehabilitative) without material cost.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__base_d3, society_moral_order, beneficiary,
    institutional, civilizational, arbitrage, national).

% Administer the state killing process, from conviction review to carrying out execution. Bear psychological and occupational costs of performing lethal acts but gain professional status and lawful authority. Do not collect the life-right extraction; their role is functional rather than beneficiary.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__base_d3, executioners, agenda_setter,
    organized, biographical, constrained, national).

% Object to state killing on grounds of human dignity and risk of irreversible error. Are structurally excluded from influencing death penalty policy in retentionist jurisdictions but retain mobile exit through advocacy, persuasion, and jurisdictional shopping to abolitionist regions.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__base_d3, abolitionist_advocates, excluded,
    powerless, biographical, mobile, national).

% Evaluate the coherence of desert-based legitimacy claims, proportionality calculations, and moral order restoration arguments. Neither collect nor pay from the constraint but analyze its structural properties and moral foundations.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__base_d3, legal_theorists, observer,
    analytical, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(state_killing_legitimacy__retributive_reading__base_d3, society_moral_order).
narrative_ontology:fixing_cost_class(state_killing_legitimacy__retributive_reading__base_d3, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Restores moral balance through proportional response to murder, preventing private vengeance cycles and affirming societal norms about the gravity of taking life.
% TRANSFER_FUNCTION: Moves the irreversible right to life from convicted murderers to society/moral order as symbolic restitution for the violation of moral desert.
% ABSENT_VOICES: Abolitionist advocates and innocence project representatives would object if present but are excluded from formal influence in retentionist jurisdictions; their exclusion is maintained by legal barriers and social norms favoring retributive frameworks.
% DISAPPEARANCE_RATIONALE: If the constraint vanished overnight, states would lose the legitimacy to execute convicted murderers based on desert calculations, likely shifting to life imprisonment or restorative justice frameworks. Moral order restoration would shift from proportional desert to alternative foundations, and convicted murderers would retain life-right regardless of desert assessments.
% FOUNDING_PROBLEM: Early legal systems struggled with cycles of private vengeance and disproportionate punishment for murder, lacking a standardized response that satisfied moral intuitions of proportionality.
% FOUNDING_PROBLEM_CORROBORATION: Historical legal scholars and anthropologists attest the founding problem is still live, citing persistent homicide rates and ongoing debates over punishment proportionality. Retributive advocates attest the problem remains; abolitionists and deterrence theorists attest it is substantially solved but the arrangement persists as moral theater.
narrative_ontology:disappearance_verdict(state_killing_legitimacy__retributive_reading__base_d3, world_rearranges).
narrative_ontology:founding_problem_status(state_killing_legitimacy__retributive_reading__base_d3, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(state_killing_legitimacy__retributive_reading__base_d3, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(state_killing_legitimacy__retributive_reading__base_d3, 'none', 1).
narrative_ontology:epsilon_provenance(state_killing_legitimacy__retributive_reading__base_d3, 0.82, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(state_killing_legitimacy__retributive_reading__base_d3_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(state_killing_legitimacy__retributive_reading__base_d3, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(state_killing_legitimacy__retributive_reading__base_d3_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is high (0.82) because the state takes the irreversible right to life from convicted murderers based on desert calculations that may not track actual harm caused. Suppression is substantial (0.75) due to legal barriers preventing private vengeance and social norms opposing unauthorized killing, requiring state monopoly on lethal force. Theater ratio is low (0.15) because the core function — enforcing proportional desert through state killing — is largely non-performative when the conviction is secure. Accessibility collapse (0.6) reflects that alternatives like life imprisonment or restorative justice are partially collapsed in retributive frameworks but not eliminated. Resistance (0.4) comes from moral objections and innocence concerns but is muted by the perceived legitimacy of desert-based punishment.
 *
 * PERSPECTIVAL GAP:
 *   From the beneficiary seat (society/moral order), the constraint appears as genuine coordination restoring justice through proportional response. From the victim seat (convicted_murderers), the same structure operates as asymmetric extraction where the state takes life based on desert calculations that may not reflect actual culpability. The engine computes this divergence from structural data: beneficiaries experience low/negative effective extraction (subsidy), victims experience high effective extraction, with the gap amplifying due to scope and power asymmetries.
 *
 * DIRECTIONALITY LOGIC:
 *   Convicted murderers are structural victims (high d → high χ) as they bear the irreversible cost of life forfeiture despite potential for rehabilitation or innocence. Society/moral order is the structural beneficiary (low d → low/negative χ) as it gains symbolic restoration of moral order without direct material gain. Executioners have moderate directionality (d ≈ 0.5) as they incur psychological costs of administering killing while gaining professional status and obeying lawful orders. The beneficiary/victim declarations drive the engine's directionality derivation: victims get high d, beneficiaries get low d, with exit options modulating the exact values (trapped → higher d, arbitrage → lower d).
 *
 * MANDATROPHY ANALYSIS:
 *   The retributive reading avoids mislabeling coordination as pure extraction by recognizing the genuine coordination function of restoring moral balance through proportional desert — a function that would persist even if enforcement costs were low. However, it avoids mislabeling extraction as coordination by acknowledging that the constraint requires active enforcement to suppress alternatives like life imprisonment and that the extraction (life forfeiture) is asymmetric and substantial. The claimed type (tangled_rope) correctly captures this hybrid nature where coordination and extraction are structurally linked through the same mechanism.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    desert_based_legitimacy_source,
    'Is the legitimacy of retributive state killing grounded in objective moral desert or in socially constructed norms of vengeance?',
    'Cross-cultural historical analysis of societies with and without lex talionis traditions, controlling for state capacity and crime rates.',
    'If grounded in objective desert, the constraint''s extractiveness reflects real moral order; if socially constructed, extraction may be overstated due to cultural inertia.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(desert_based_legitimacy_source, empirical, 'Source of legitimacy for desert-based state killing').

omega_variable(
    moral_order_beneficiary_ambiguity,
    'Does society/moral order truly benefit from retributive killing, or is the beneficiary claim a cover for state power consolidation?',
    'Comparative analysis of homicide rates, state legitimacy indicators, and institutional trust in jurisdictions with vs. without death penalty for murder.',
    'If society benefits, the coordination function is genuine; if not, the constraint risks reclassification as snare due to asymmetric extraction without coordination.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(moral_order_beneficiary_ambiguity, conceptual, 'Whether society/moral order is a net beneficiary of retributive killing').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(state_killing_legitimacy__retributive_reading__base_d3, 0, 50).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(stat_tr_t0, state_killing_legitimacy__retributive_reading__base_d3, theater_ratio, 0, 0.1).
narrative_ontology:measurement(stat_tr_t10, state_killing_legitimacy__retributive_reading__base_d3, theater_ratio, 10, 0.12).
narrative_ontology:measurement(stat_tr_t20, state_killing_legitimacy__retributive_reading__base_d3, theater_ratio, 20, 0.13).
narrative_ontology:measurement(stat_tr_t30, state_killing_legitimacy__retributive_reading__base_d3, theater_ratio, 30, 0.14).
narrative_ontology:measurement(stat_tr_t40, state_killing_legitimacy__retributive_reading__base_d3, theater_ratio, 40, 0.14).
narrative_ontology:measurement(stat_tr_t50, state_killing_legitimacy__retributive_reading__base_d3, theater_ratio, 50, 0.15).

% Extraction over time
narrative_ontology:measurement(stat_be_t0, state_killing_legitimacy__retributive_reading__base_d3, base_extractiveness, 0, 0.65).
narrative_ontology:measurement(stat_be_t10, state_killing_legitimacy__retributive_reading__base_d3, base_extractiveness, 10, 0.7).
narrative_ontology:measurement(stat_be_t20, state_killing_legitimacy__retributive_reading__base_d3, base_extractiveness, 20, 0.75).
narrative_ontology:measurement(stat_be_t30, state_killing_legitimacy__retributive_reading__base_d3, base_extractiveness, 30, 0.78).
narrative_ontology:measurement(stat_be_t40, state_killing_legitimacy__retributive_reading__base_d3, base_extractiveness, 40, 0.8).
narrative_ontology:measurement(stat_be_t50, state_killing_legitimacy__retributive_reading__base_d3, base_extractiveness, 50, 0.82).

% Suppression requirement over time
narrative_ontology:measurement(stat_su_t0, state_killing_legitimacy__retributive_reading__base_d3, suppression_requirement, 0, 0.6).
narrative_ontology:measurement(stat_su_t10, state_killing_legitimacy__retributive_reading__base_d3, suppression_requirement, 10, 0.63).
narrative_ontology:measurement(stat_su_t20, state_killing_legitimacy__retributive_reading__base_d3, suppression_requirement, 20, 0.66).
narrative_ontology:measurement(stat_su_t30, state_killing_legitimacy__retributive_reading__base_d3, suppression_requirement, 30, 0.69).
narrative_ontology:measurement(stat_su_t40, state_killing_legitimacy__retributive_reading__base_d3, suppression_requirement, 40, 0.72).
narrative_ontology:measurement(stat_su_t50, state_killing_legitimacy__retributive_reading__base_d3, suppression_requirement, 50, 0.75).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(state_killing_legitimacy__retributive_reading__base_d3, enforcement_mechanism).
narrative_ontology:boltzmann_floor_override(state_killing_legitimacy__retributive_reading__base_d3, 0.1).
narrative_ontology:affects_constraint(state_killing_legitimacy__retributive_reading__base_d3, state_killing_legitimacy__deterrence_reading__base_d3).
narrative_ontology:affects_constraint(state_killing_legitimacy__retributive_reading__base_d3, state_killing_legitimacy__abolition_reading__base_d3).

% DUAL FORMULATION NOTE:
% This constraint family decomposes the kernel 'state_killing_legitimacy' into three structurally distinct readings: retributive (desert-based), deterrence (utility-based), and abolition (deontological prohibition). Each reading has different beneficiary/victim structures, extraction profiles, and legitimacy grounds, making them distinct constraints despite sharing a natural-language label.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

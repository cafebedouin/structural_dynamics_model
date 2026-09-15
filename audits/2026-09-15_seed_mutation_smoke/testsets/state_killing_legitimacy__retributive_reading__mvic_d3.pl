% ============================================================================
% CONSTRAINT STORY: state_killing_legitimacy__retributive_reading__mvic_d3
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_state_killing_legitimacy__retributive_reading__mvic_d3, []).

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
    narrative_ontology:suppression_profile/2,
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
 *   constraint_id: state_killing_legitimacy__retributive_reading__mvic_d3
 *   human_readable: Retributive State Killing Legitimacy (lex talionis)
 *   domain: criminal_justice/political_philosophy
 *
 * SUMMARY:
 *   The retributive reading of state killing legitimacy holds that a murderer
 *   forfeits their right to life through proportional desert (lex talionis),
 *   making execution a morally required response to restore moral balance.
 *   This constraint structures the relationship between the offender, the
 *   state as executor, and society/moral order as the beneficiary of restored
 *   justice. The offender bears the cost of losing life-rights, while society
 *   benefits from the symbolic rebalancing of the moral order. The constraint
 *   relies on active enforcement by the state to carry out executions, and
 *   while suppression is moderate (due to some legal and moral contestation),
 *   the extractiveness is high because the cost (loss of life) is substantial
 *   and morally framed as deserved.
 *
 * KEY AGENTS:
 *   - murderer: Primary target (powerless/identity_locked) — bears extraction
 *   - state: Agenda setter (institutional/constrained) — administers enforcement
 *   - society_moral_order: Primary beneficiary (organized/arbitrage) — benefits from constraint
 *   - ossary_ferrymen_guild: Cost-bearer (moderate/trapped) — carries burdens, receives no benefits
 *   - abolitionist_advocates: Excluded (powerless/mobile) — would object if present
 *   - deterrence_theorists: Observer (analytical/mobile) — sees full structure
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(state_killing_legitimacy__retributive_reading__mvic_d3, 0.8).
domain_priors:suppression_score(state_killing_legitimacy__retributive_reading__mvic_d3, 0.6).
domain_priors:theater_ratio(state_killing_legitimacy__retributive_reading__mvic_d3, 0.1).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__mvic_d3, extractiveness, 0.8).
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__mvic_d3, suppression_requirement, 0.6).
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__mvic_d3, theater_ratio, 0.1).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__mvic_d3, accessibility_collapse, 0.7).
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__mvic_d3, resistance, 0.4).

% --- Constraint claim ---
narrative_ontology:constraint_claim(state_killing_legitimacy__retributive_reading__mvic_d3, tangled_rope).
narrative_ontology:human_readable(state_killing_legitimacy__retributive_reading__mvic_d3, "Retributive State Killing Legitimacy (lex talionis)").
narrative_ontology:topic_domain(state_killing_legitimacy__retributive_reading__mvic_d3, "criminal_justice/political_philosophy").

domain_priors:requires_active_enforcement(state_killing_legitimacy__retributive_reading__mvic_d3).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(state_killing_legitimacy__retributive_reading__mvic_d3, 'ead59314-edd8-4ba1-9396-4c6506561c44').
narrative_ontology:cs_kernel_codification('ead59314-edd8-4ba1-9396-4c6506561c44', fixed_text).
narrative_ontology:cs_authority_grounding('ead59314-edd8-4ba1-9396-4c6506561c44', extraction).
narrative_ontology:cs_interpretation_layer_present('ead59314-edd8-4ba1-9396-4c6506561c44').
narrative_ontology:cs_reading_relation('ead59314-edd8-4ba1-9396-4c6506561c44', state_killing_legitimacy__deterrence_reading__mvic_d3, coexists_with).
narrative_ontology:cs_reading_relation('ead59314-edd8-4ba1-9396-4c6506561c44', state_killing_legitimacy__abolition_reading__mvic_d3, forecloses).
narrative_ontology:cs_axiom('ead59314-edd8-4ba1-9396-4c6506561c44', foundational, proportional_desert_justice).
narrative_ontology:cs_axiom_status(proportional_desert_justice, holdable).
narrative_ontology:cs_axiom_grounding('ead59314-edd8-4ba1-9396-4c6506561c44', proportional_desert_justice, deontological).
narrative_ontology:cs_axiom('ead59314-edd8-4ba1-9396-4c6506561c44', foundational, moral_balance_through_reciprocity).
narrative_ontology:cs_axiom_status(moral_balance_through_reciprocity, holdable).
narrative_ontology:cs_axiom_grounding('ead59314-edd8-4ba1-9396-4c6506561c44', moral_balance_through_reciprocity, deontological).
narrative_ontology:cs_reference_frame('ead59314-edd8-4ba1-9396-4c6506561c44', lex_talionis_as_cosmic_order).
narrative_ontology:cs_drift_state('ead59314-edd8-4ba1-9396-4c6506561c44', contemporary_human_rights_era, gap(authority_erosion, substantial, false)).
narrative_ontology:cs_created_at('ead59314-edd8-4ba1-9396-4c6506561c44', '').
narrative_ontology:cs_kernel_id(state_killing_legitimacy__retributive_reading__mvic_d3, state_killing_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(state_killing_legitimacy__retributive_reading__mvic_d3, society_moral_order).
narrative_ontology:constraint_victim(state_killing_legitimacy__retributive_reading__mvic_d3, murderer).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(state_killing_legitimacy__retributive_reading__mvic_d3, ossary_ferrymen_guild).
narrative_ontology:constraint_vindicates(state_killing_legitimacy__retributive_reading__mvic_d3, proportional_desert_justice).
narrative_ontology:constraint_vindicates(state_killing_legitimacy__retributive_reading__mvic_d3, moral_balance_through_reciprocity).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Has committed murder and is subject to state execution under lex talionis. Loses life-right as morally deserved punishment. Cannot exit moral desert — identity is fused with the offense. Receives no benefits from the arrangement; bears the full cost of life forfeiture.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__mvic_d3, murderer, payer,
    powerless, biographical, identity_locked, national).

% Administers the execution process as legal authority. Carries out the punishment via judicial and penal systems. Does not collect rents or benefits; acts as enforcer of the moral order. Exit options are constrained by duty to uphold the law.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__mvic_d3, state, agenda_setter,
    institutional, generational, constrained, national).

% Benefits from the symbolic restoration of moral balance through proportional punishment. Gains psychological and social coherence from seeing justice done. Does not bear costs or administer enforcement; receives the intangible benefit of moral rebalancing.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__mvic_d3, society_moral_order, beneficiary,
    organized, civilizational, arbitrage, national).

% Carries out the physical and ritual aspects of execution: body handling, preparation, and ceremonial duties. Receives no compensation or status benefit from performing these duties. Cannot exit due to occupational trapping, stigma, and lack of transferable skills for this specific role.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__mvic_d3, ossary_ferrymen_guild, payer,
    moderate, biographical, trapped, national).

% Object to state killing on dignity grounds regardless of desert. Would argue for abolition if permitted to speak, but are structurally excluded from influence in retentionist jurisdictions. Can exit by relocating to abolitionist zones or shifting advocacy focus.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__mvic_d3, abolitionist_advocates, excluded,
    powerless, biographical, mobile, national).

% Analyze state killing as a rational deterrent signal. Do not participate in or benefit from the constraint; observe its structural properties. Can freely enter or exit the discourse as their theoretical interests shift.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__mvic_d3, deterrence_theorists, observer,
    analytical, biographical, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(state_killing_legitimacy__retributive_reading__mvic_d3, diffuse).
narrative_ontology:fixing_cost_class(state_killing_legitimacy__retributive_reading__mvic_d3, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Restores moral balance and societal coherence through proportional response to murder, affirming a shared framework of justice and reciprocity.
% TRANSFER_FUNCTION: Moves the irreversible cost of life-forfeiture from the murderer to society/moral order as a symbolic rebalancing of the moral order, enacted via state enforcement.
% ABSENT_VOICES: Abolitionist advocates and restorative justice practitioners would object if present; they are excluded from influence in retentionist systems but exist in civil society and academic discourse.
% DISAPPEARANCE_RATIONALE: If state killing via lex talionis vanished overnight, murderers would not forfeit life-rights through state action, alternative punishments (life imprisonment, restorative measures) would expand, and society would need to find other ways to respond to murder and maintain moral coherence — potentially increasing reliance on communal forgiveness, victim-offender mediation, or long-term incarceration.
% FOUNDING_PROBLEM: Early societies faced the problem of uncontrolled vengeance and blood feuds following murder, threatening social order and requiring a regulated, proportional response to restore balance.
% FOUNDING_PROBLEM_CORROBORATION: Anthropologists and historians of law attest the founding problem is substantially solved in state societies, noting the decline of private vengeance; retentionist legal scholars and religious traditionalists attest it remains live due to persistent evil and moral disorder; secular humanist observers from outside the benefiting parties corroborate that while blood feuds are rare, the moral justification for state killing is increasingly contested.
narrative_ontology:disappearance_verdict(state_killing_legitimacy__retributive_reading__mvic_d3, world_rearranges).
narrative_ontology:founding_problem_status(state_killing_legitimacy__retributive_reading__mvic_d3, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(state_killing_legitimacy__retributive_reading__mvic_d3, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(state_killing_legitimacy__retributive_reading__mvic_d3, 'none', 1).
narrative_ontology:epsilon_provenance(state_killing_legitimacy__retributive_reading__mvic_d3, 0.8, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(state_killing_legitimacy__retributive_reading__mvic_d3_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(state_killing_legitimacy__retributive_reading__mvic_d3, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(state_killing_legitimacy__retributive_reading__mvic_d3_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is high (0.8-0.83) because the constraint imposes the irreversible cost of life-forfeiture on the murderer, justified as desert-based. Suppression is moderate (0.6) because while legal and moral alternatives exist (life imprisonment, abolition), they are actively contested and suppressed in retentionist jurisdictions. Theater ratio is low (0.1-0.13) because the core function — symbolic moral rebalancing through proportional response — is functionally performed, not merely theatrical. Resistance is moderate (0.4) due to ongoing abolitionist and deterrence-based challenges, but the constraint persists in many systems. Accessibility collapse is high (0.7) because once the desert-based legitimacy is accepted, alternatives like restorative justice or forgiveness are seen as morally inadequate, though not fully eliminated.
 *
 * PERSPECTIVAL GAP:
 *   From the murderer's seat, the constraint is experienced as pure extraction (snare-like) — life is taken with no reciprocity, justified only by contested desert. From society/moral order's seat, it is experienced as coordination (rope-like) — moral balance is restored through a shared symbolic framework. The engine computes this divergence from the structural data: same constraint, different directionalities based on who bears cost vs. who benefits.
 *
 * DIRECTIONALITY LOGIC:
 *   The murderer is the structural victim (full target, d ≈ 1.0) — they bear the irreversible cost of life loss with identity-locked exit (cannot exit moral desert). Society/moral order is the beneficiary (d ≈ 0.0) — gains symbolic restoration without direct cost. The state is the agenda_setter (d ≈ 0.5) — administers the constraint but does not net benefit; its power is institutional, exit options constrained by legal duty. The Ossary Ferrymen's Guild bears operational burdens (body handling, ritual execution) as a trapped cost-bearer (d ≈ 0.8) — they receive no benefits and cannot exit their role. Abolitionist advocates are excluded (d ≈ 0.2) — they would object but lack power to influence; deterrence theorists are analytical observers (d = 0.5) — they see the structure but do not participate.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint avoids mislabeling coordination as pure extraction because it genuinely coordinates a moral function — restoring societal balance through proportional response — while also extracting irreversibly from the offender. It is not a snare because the coordination function (moral rebalancing) is genuine and not merely cover; it is not a pure rope because extraction is asymmetric and substantial (life-forfeiture). The mandatrophy is resolved by recognizing both elements: the coordination solves a real collective problem (moral order maintenance), but does so through asymmetric extraction that requires active enforcement to persist.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    desert_basis_ambiguity,
    'Is the moral desert claimed by lex talionis objectively grounded in reciprocity, or is it a socially constructed justification for state power?',
    'Cross-cultural studies of punishment norms: if desert judgments track actual reciprocity patterns across societies, desert is empirically grounded; if they vary independently of social structure, desert is constructed.',
    'If desert is empirically grounded, the constraint''s legitimacy is stronger and less extractive; if constructed, the extraction is higher and more ideological.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(desert_basis_ambiguity, empirical, 'Whether proportional desert is factually grounded or ideologically constructed').

omega_variable(
    moral_order_beneficiary_question,
    'Does society/moral order actually benefit from restored moral balance through execution, or is the beneficiary claim ideological cover for state power or executioner guild interests?',
    'Longitudinal societal well-being metrics in retentionist vs. abolitionist jurisdictions: if societies exhibit measurable moral or psychological improvement post-execution (beyond deterrence), the beneficiary claim holds; if not, the benefit is symbolic or ideological.',
    'If society/moral order genuinely benefits, the constraint has coordination function; if not, the arrangement is more extractive and may function as a snare or piton.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(moral_order_beneficiary_question, empirical, 'Whether the claimed beneficiary (society/moral order) derives actual benefit from the constraint').

omega_variable(
    ossary_ferrymen_burden,
    'Why does the Ossary Ferrymen''s Guild bear the operational burdens of execution (body handling, ritual) without receiving benefits, and can they exit this role?',
    'Historical and ethnographic study of executioner guilds: if membership is hereditary, occupationally trapped, and excluded from alternative livelihoods, the role is structurally trapped; if members can leave and find equivalent work, the burden is avoidable.',
    'If the guild is trapped, the constraint relies on a structurally exploited subgroup; if not, the burden is voluntary or compensable, reducing hidden extraction.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(ossary_ferrymen_burden, empirical, 'Whether the cost-bearing guild is structurally trapped in its role').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(state_killing_legitimacy__retributive_reading__mvic_d3, 0, 100).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(stat_tr_t0, state_killing_legitimacy__retributive_reading__mvic_d3, theater_ratio, 0, 0.08).
narrative_ontology:measurement(stat_tr_t20, state_killing_legitimacy__retributive_reading__mvic_d3, theater_ratio, 20, 0.09).
narrative_ontology:measurement(stat_tr_t40, state_killing_legitimacy__retributive_reading__mvic_d3, theater_ratio, 40, 0.1).
narrative_ontology:measurement(stat_tr_t60, state_killing_legitimacy__retributive_reading__mvic_d3, theater_ratio, 60, 0.11).
narrative_ontology:measurement(stat_tr_t80, state_killing_legitimacy__retributive_reading__mvic_d3, theater_ratio, 80, 0.12).
narrative_ontology:measurement(stat_tr_t100, state_killing_legitimacy__retributive_reading__mvic_d3, theater_ratio, 100, 0.13).

% Extraction over time
narrative_ontology:measurement(stat_be_t0, state_killing_legitimacy__retributive_reading__mvic_d3, base_extractiveness, 0, 0.75).
narrative_ontology:measurement(stat_be_t20, state_killing_legitimacy__retributive_reading__mvic_d3, base_extractiveness, 20, 0.78).
narrative_ontology:measurement(stat_be_t40, state_killing_legitimacy__retributive_reading__mvic_d3, base_extractiveness, 40, 0.8).
narrative_ontology:measurement(stat_be_t60, state_killing_legitimacy__retributive_reading__mvic_d3, base_extractiveness, 60, 0.81).
narrative_ontology:measurement(stat_be_t80, state_killing_legitimacy__retributive_reading__mvic_d3, base_extractiveness, 80, 0.82).
narrative_ontology:measurement(stat_be_t100, state_killing_legitimacy__retributive_reading__mvic_d3, base_extractiveness, 100, 0.83).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(state_killing_legitimacy__retributive_reading__mvic_d3, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

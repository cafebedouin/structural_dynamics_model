% ============================================================================
% CONSTRAINT STORY: state_killing_legitimacy__retributive_reading__mpvic_d3
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2024-06-20
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_state_killing_legitimacy__retributive_reading__mpvic_d3, []).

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
    narrative_ontology:cs_created_at/2,
    narrative_ontology:epsilon_provenance/5,
    narrative_ontology:human_readable/2,
    narrative_ontology:topic_domain/2.

/* ==========================================================================
   1. NARRATIVE CONTEXT
   ========================================================================== */

/**
 * CONSTRAINT IDENTIFICATION
 *   constraint_id: state_killing_legitimacy__retributive_reading__mpvic_d3
 *   human_readable: State Killing Legitimacy - Retributive Reading (Lex Talionis)
 *   domain: political_philosophy/legal_theory/criminal_justice
 *
 * SUMMARY:
 *   The retributive reading of state killing legitimacy holds that a murderer
 *   forfeits their life-right through proportional desert (lex talionis),
 *   where the punishment is justified not by its consequences but by the
 *   moral desert of the offender. This reading treats the execution as a
 *   symbolic restoration of moral order, positioning society as the
 *   beneficiary of vindicated values and the offender and their families as
 *   bearers of proportional cost. The offender enters the victim set as
 *   morally deserving, while society/moral order is the beneficiary, and the
 *   effective extraction is high due to the desert-based legitimacy claim.
 *
 * KEY AGENTS:
 *   - state: agenda_setter (institutional/powerless/constrained/national) — administers the death penalty as desert-based justice
 *   - society_moral_order: beneficiary (organized/powerless/constrained/national) — receives moral vindication through proportional punishment
 *   - offender: payer (powerless/immediate/trapped/national) — forfeits life-right as desert for murder, with no exit post-sentence
 *   - families_of_executed: payer (powerless/biographical/identity_locked/national) — bear loss without offence, identity-locked by grief and stigma
 *   - abolitionist_advocates: excluded (moderate/biographical/mobile/national) — argue state killing violates dignity regardless of desert
 *   - deterrence_theorists: excluded (moderate/biographical/mobile/national) — maintain execution must be justified as rational signal, not desert
 *   - legal_scholars: observer (analytical/generational/analytical/national) — analyze coherence of retributive theory
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(state_killing_legitimacy__retributive_reading__mpvic_d3, 0.78).
domain_priors:suppression_score(state_killing_legitimacy__retributive_reading__mpvic_d3, 0.65).
domain_priors:theater_ratio(state_killing_legitimacy__retributive_reading__mpvic_d3, 0.12).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__mpvic_d3, extractiveness, 0.78).
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__mpvic_d3, suppression_requirement, 0.65).
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__mpvic_d3, theater_ratio, 0.12).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__mpvic_d3, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(state_killing_legitimacy__retributive_reading__mpvic_d3, resistance, 0.4).

% --- Constraint claim ---
narrative_ontology:constraint_claim(state_killing_legitimacy__retributive_reading__mpvic_d3, tangled_rope).
narrative_ontology:human_readable(state_killing_legitimacy__retributive_reading__mpvic_d3, "State Killing Legitimacy - Retributive Reading (Lex Talionis)").
narrative_ontology:topic_domain(state_killing_legitimacy__retributive_reading__mpvic_d3, "political_philosophy/legal_theory/criminal_justice").

domain_priors:requires_active_enforcement(state_killing_legitimacy__retributive_reading__mpvic_d3).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(state_killing_legitimacy__retributive_reading__mpvic_d3, '78550b6a-e58a-4146-aaff-8bc16a4ac2bd').
narrative_ontology:cs_kernel_codification('78550b6a-e58a-4146-aaff-8bc16a4ac2bd', formalized).
narrative_ontology:cs_authority_grounding('78550b6a-e58a-4146-aaff-8bc16a4ac2bd', extraction).
narrative_ontology:cs_interpretation_layer_present('78550b6a-e58a-4146-aaff-8bc16a4ac2bd').
narrative_ontology:cs_reading_relation('78550b6a-e58a-4146-aaff-8bc16a4ac2bd', state_killing_legitimacy__deterrence_reading__mpvic_d3, coexists_with).
narrative_ontology:cs_reading_relation('78550b6a-e58a-4146-aaff-8bc16a4ac2bd', state_killing_legitimacy__abolition_reading__mpvic_d3, coexists_with).
narrative_ontology:cs_axiom('78550b6a-e58a-4146-aaff-8bc16a4ac2bd', foundational, proportional_desert_restores_moral_order).
narrative_ontology:cs_axiom_status(proportional_desert_restores_moral_order, holdable).
narrative_ontology:cs_axiom_grounding('78550b6a-e58a-4146-aaff-8bc16a4ac2bd', proportional_desert_restores_moral_order, deontological).
narrative_ontology:cs_created_at('78550b6a-e58a-4146-aaff-8bc16a4ac2bd', '').
narrative_ontology:cs_kernel_id(state_killing_legitimacy__retributive_reading__mpvic_d3, state_killing_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(state_killing_legitimacy__retributive_reading__mpvic_d3, society_moral_order).
narrative_ontology:constraint_victim(state_killing_legitimacy__retributive_reading__mpvic_d3, families_of_executed).
narrative_ontology:constraint_victim(state_killing_legitimacy__retributive_reading__mpvic_d3, offender).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the death penalty as a proportional response to murder, claiming to uphold moral order through desert-based justice. Sets the legal criteria for when killing is justified and oversees the execution process.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__mpvic_d3, state, agenda_setter,
    institutional, generational, constrained, national).

% Receives symbolic restoration of moral balance through proportional punishment; sees the execution as affirming societal values and deterring future violations via moral reinforcement rather than rational calculation.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__mpvic_d3, society_moral_order, beneficiary,
    organized, generational, constrained, national).

% Forfeits life-right as proportional desert for murder; bears the ultimate cost of the punishment without having committed further harm after apprehension, with no legal or practical exit once sentenced.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__mpvic_d3, offender, payer,
    powerless, immediate, trapped, national).

% Bear the loss of a loved one without having committed the offence; experience grief and stigma directly tied to the state's action, receiving no compensatory benefit and unable to exit the emotional and social consequences.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__mpvic_d3, families_of_executed, payer,
    powerless, biographical, identity_locked, national).

% Argue that state killing violates human dignity regardless of desert; are systematically excluded from policy tables where retributive readings dominate, though they can seek influence through public advocacy and legal challenges.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__mpvic_d3, abolitionist_advocates, excluded,
    moderate, biographical, mobile, national).

% Maintain that execution is justified only as a rational signal preventing future murders; are excluded when retributive desert supersedes utility-based justification in legal reasoning, but can participate in debates where utility is considered.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__mpvic_d3, deterrence_theorists, excluded,
    moderate, biographical, mobile, national).

% Analyze the coherence of retributive justice as a legal theory, examining whether lex talionis provides a stable foundation for state killing or collapses under scrutiny of proportionality and moral agency.
narrative_ontology:constraint_stakeholder(state_killing_legitimacy__retributive_reading__mpvic_d3, legal_scholars, observer,
    analytical, generational, analytical, national).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Upholds moral order through proportional response to extreme wrongdoing, providing a shared framework for societal condemnation and reaffirmation of core values.
% TRANSFER_FUNCTION: Transfers the life-right of the offender to the symbolic balance of the moral order, executing the murderer to restore equilibrium violated by the original killing.
% ABSENT_VOICES: The families of the executed, who suffer collateral harm without culpability, and abolitionist advocates who reject state killing on principle, are structurally marginalized in retributive-dominant discourse.
% DISAPPEARANCE_RATIONALE: If state killing via lex talionis vanished overnight, society would need alternative frameworks to respond to murder—potentially shifting toward restorative justice, extended incarceration, or utilitarian deterrence models, fundamentally altering how communities process extreme violence and moral accountability.
% FOUNDING_PROBLEM: Early societies lacked a coherent moral response to murder that could satisfy both the need for communal condemnation and the belief that extreme wrongdoing demands extreme consequences.
% FOUNDING_PROBLEM_CORROBORATION: Historical anthropologists and moral philosophers outside the retributive tradition (e.g., scholars of restorative justice systems) attest that the founding problem of balancing condemnation with proportionality remains live, as evidenced by ongoing debates and experimental alternatives in jurisdictions that have abolished the death penalty.
narrative_ontology:disappearance_verdict(state_killing_legitimacy__retributive_reading__mpvic_d3, world_rearranges).
narrative_ontology:founding_problem_status(state_killing_legitimacy__retributive_reading__mpvic_d3, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(state_killing_legitimacy__retributive_reading__mpvic_d3, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(state_killing_legitimacy__retributive_reading__mpvic_d3, 'none', 1).
narrative_ontology:epsilon_provenance(state_killing_legitimacy__retributive_reading__mpvic_d3, 0.78, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(state_killing_legitimacy__retributive_reading__mpvic_d3_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(state_killing_legitimacy__retributive_reading__mpvic_d3, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(state_killing_legitimacy__retributive_reading__mpvic_d3_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is high (0.78) because the state takes an irreversible life based on desert, not measurable harm reduction; suppression is moderately high (0.65) because the constraint depends on excluding abolitionist and deterrence frameworks while relying on state monopoly over legitimate killing; theater ratio is low (0.12) as the ritual serves a genuine expressive function in moral order maintenance rather than being mostly performative; accessibility_collapse is moderate (0.50) as alternatives like life imprisonment or restorative justice exist but are seen as insufficient for extreme wrongdoing; resistance is moderate (0.40) due to persistent abolitionist challenges and moral unease, though not enough to overturn the retributive framework in retentionist jurisdictions.
 *
 * PERSPECTIVAL GAP:
 *   From the state and society_moral_order seats, the constraint reads as genuine coordination around moral desert and symbolic balance; from the offender and families_of_executed seats, the same structure operates as enforced extraction with irreversible cost. The engine computes this divergence from the structural data — beneficiaries get low d (damped χ), victims get high d (amplified χ), reflecting the asymmetry between moral vindication and borne loss.
 *
 * DIRECTIONALITY LOGIC:
 *   The state is the structural beneficiary (sets the rules of desert, claims to uphold moral order — d near beneficiary end). Society_moral_order benefits symbolically from the reaffirmation of values — also a beneficiary role. The offender is the primary target (pays the life-forfeit, trapped exit — d near target end). Families of the executed are secondary targets (bear collateral loss, identity-locked by grief — d high but not full target as they do not commit the offence). Abolitionist and deterrence theorists are excluded rather than coordinated — their views are systematically marginalized when desert supersedes utility or dignity in legal reasoning.
 *
 * MANDATROPHY ANALYSIS:
 *   The retributive reading avoids mislabeling coordination as pure extraction by affirming a real coordination function: the restoration of moral order through proportional response. It is not a snare because the coordination function is genuine (society receives non-excremental benefit from vindicated values), nor a pure rope because of the asymmetric extraction (offender and families bear high cost without equivalent benefit). The presence of both coordination and asymmetric extraction, requiring active enforcement to suppress alternative frameworks, makes it a Tangled Rope.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    desert_vs_dignity_contention,
    'Does proportional desert (lex talionis) genuinely restore moral order, or does state killing inherently violate human dignity regardless of desert?',
    'Cross-cultural longitudinal studies comparing societies with retributive, deterrence, and abolitionist frameworks measuring long-term social cohesion, trust in institutions, and psychological healing of victims'' families.',
    'If desert genuinely restores moral order, the retributive reading holds as a coherent Tangled Rope; if killing inherently violates dignity, the constraint leans toward Snare as the coordination story is exposed as cover for extraction.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(desert_vs_dignity_contention, empirical, 'Whether desert-based legitimacy provides genuine moral restoration or masks dignity violation.').

omega_variable(
    identity_locked_grief_mechanism,
    'Are the families of the executed identity-locked to their grief, or could their exit options shift with adequate social support and stigma reduction?',
    'Comparative analysis of families'' psychological trajectories in jurisdictions with varying levels of post-execution support, public memorialization, and stigma-reduction programs for families of the executed.',
    'If identity-locked is accurate, the constraint''s extraction on this group is structurally amplified; if social support can alter exit options, the effective extraction may be lower than modeled, shifting classification toward Rope or Scaffold.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(identity_locked_grief_mechanism, empirical, 'Whether grief and stigma create identity-locked exit for families of the executed.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(state_killing_legitimacy__retributive_reading__mpvic_d3, 0, 100).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(stat_tr_t0, state_killing_legitimacy__retributive_reading__mpvic_d3, theater_ratio, 0, 0.08).
narrative_ontology:measurement(stat_tr_t20, state_killing_legitimacy__retributive_reading__mpvic_d3, theater_ratio, 20, 0.09).
narrative_ontology:measurement(stat_tr_t40, state_killing_legitimacy__retributive_reading__mpvic_d3, theater_ratio, 40, 0.1).
narrative_ontology:measurement(stat_tr_t60, state_killing_legitimacy__retributive_reading__mpvic_d3, theater_ratio, 60, 0.11).
narrative_ontology:measurement(stat_tr_t80, state_killing_legitimacy__retributive_reading__mpvic_d3, theater_ratio, 80, 0.11).
narrative_ontology:measurement(stat_tr_t100, state_killing_legitimacy__retributive_reading__mpvic_d3, theater_ratio, 100, 0.12).

% Extraction over time
narrative_ontology:measurement(stat_be_t0, state_killing_legitimacy__retributive_reading__mpvic_d3, base_extractiveness, 0, 0.65).
narrative_ontology:measurement(stat_be_t20, state_killing_legitimacy__retributive_reading__mpvic_d3, base_extractiveness, 20, 0.7).
narrative_ontology:measurement(stat_be_t40, state_killing_legitimacy__retributive_reading__mpvic_d3, base_extractiveness, 40, 0.74).
narrative_ontology:measurement(stat_be_t60, state_killing_legitimacy__retributive_reading__mpvic_d3, base_extractiveness, 60, 0.76).
narrative_ontology:measurement(stat_be_t80, state_killing_legitimacy__retributive_reading__mpvic_d3, base_extractiveness, 80, 0.77).
narrative_ontology:measurement(stat_be_t100, state_killing_legitimacy__retributive_reading__mpvic_d3, base_extractiveness, 100, 0.78).

% Suppression requirement over time
narrative_ontology:measurement(stat_su_t0, state_killing_legitimacy__retributive_reading__mpvic_d3, suppression_requirement, 0, 0.55).
narrative_ontology:measurement(stat_su_t20, state_killing_legitimacy__retributive_reading__mpvic_d3, suppression_requirement, 20, 0.58).
narrative_ontology:measurement(stat_su_t40, state_killing_legitimacy__retributive_reading__mpvic_d3, suppression_requirement, 40, 0.6).
narrative_ontology:measurement(stat_su_t60, state_killing_legitimacy__retributive_reading__mpvic_d3, suppression_requirement, 60, 0.62).
narrative_ontology:measurement(stat_su_t80, state_killing_legitimacy__retributive_reading__mpvic_d3, suppression_requirement, 80, 0.64).
narrative_ontology:measurement(stat_su_t100, state_killing_legitimacy__retributive_reading__mpvic_d3, suppression_requirement, 100, 0.65).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

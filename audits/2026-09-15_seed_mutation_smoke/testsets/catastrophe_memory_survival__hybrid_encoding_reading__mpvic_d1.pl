% ============================================================================
% CONSTRAINT STORY: catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d1
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d1, []).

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
 *   constraint_id: catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d1
 *   human_readable: Catastrophe Memory Survival - Hybrid Encoding Reading
 *   domain: religious_studies/collective_memory/ritual_practice
 *
 * SUMMARY:
 *   This constraint represents the hybrid encoding reading of the catastrophe
 *   memory survival kernel, where ritual operates on dual registers: symbolic
 *   boundary-maintenance and embedded practical knowledge, with survival
 *   depending on both. Unlike readings that reduce ritual to one register
 *   (pure symbolism or pure competence transmission), this reading holds that
 *   the integration of both registers is essential for transmitting identity
 *   and practical survival knowledge after catastrophe. The hereditary ritual
 *   specialists bear the costs of maintaining both registers through
 *   specialized training and performance, while communities benefit from the
 *   cohesive transmission of identity and practical competence. Analysts
 *   forcing binary classification are excluded from the lived tradition but
 *   exert influence in academic discourse.
 *
 * KEY AGENTS:
 *   - communities_maintaining_both_registers: Primary beneficiary (organized/mobile) — benefits from integrated transmission of identity and practical knowledge
 *   - hereditary_ritual_specialists: Primary target (moderate/identity_locked) — bears costs of maintaining both registers without material benefit
 *   - analysts_forcing_binary_classification: Excluded actor (powerful/arbitrage) — demands theoretical purity that excludes hybrid encoding
 *   - comparative_religion_scholars: Analytical observer (institutional/analytical) — recognizes hybrid encoding as empirically valid
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d1, 0.3).
domain_priors:suppression_score(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d1, 0.2).
domain_priors:theater_ratio(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d1, 0.1).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d1, extractiveness, 0.3).
narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d1, suppression_requirement, 0.2).
narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d1, theater_ratio, 0.1).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d1, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d1, resistance, 0.4).

% --- Constraint claim ---
narrative_ontology:constraint_claim(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d1, rope).
narrative_ontology:human_readable(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d1, "Catastrophe Memory Survival - Hybrid Encoding Reading").
narrative_ontology:topic_domain(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d1, "religious_studies/collective_memory/ritual_practice").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d1, '7106c7b1-639b-4105-bfee-488f7d43268f').
narrative_ontology:cs_kernel_codification('7106c7b1-639b-4105-bfee-488f7d43268f', distributed).
narrative_ontology:cs_authority_grounding('7106c7b1-639b-4105-bfee-488f7d43268f', practice).
narrative_ontology:cs_interpretation_layer_present('7106c7b1-639b-4105-bfee-488f7d43268f').
narrative_ontology:cs_reading_relation('7106c7b1-639b-4105-bfee-488f7d43268f', catastrophe_memory_survival__symbol_survival_reading__mpvic_d1, coexists_with).
narrative_ontology:cs_reading_relation('7106c7b1-639b-4105-bfee-488f7d43268f', catastrophe_memory_survival__competence_transmission_reading__mpvic_d1, coexists_with).
narrative_ontology:cs_axiom('7106c7b1-639b-4105-bfee-488f7d43268f', foundational, symbolic_and_practical_registers_are_co_dependent_for_survival).
narrative_ontology:cs_axiom_status(symbolic_and_practical_registers_are_co_dependent_for_survival, holdable).
narrative_ontology:cs_axiom_grounding('7106c7b1-639b-4105-bfee-488f7d43268f', symbolic_and_practical_registers_are_co_dependent_for_survival, empirically_contingent).
narrative_ontology:cs_reference_frame('7106c7b1-639b-4105-bfee-488f7d43268f', integrated_symbolic_practical_transmission).
narrative_ontology:cs_drift_state('7106c7b1-639b-4105-bfee-488f7d43268f', contemporary_academic_discourse, gap(authority_erosion, minor, false)).
narrative_ontology:cs_created_at('7106c7b1-639b-4105-bfee-488f7d43268f', '2026-06-12T10:30:00Z').
narrative_ontology:cs_kernel_id(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d1, catastrophe_memory_survival).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d1, communities_maintaining_both_registers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d1, hereditary_ritual_specialists).
narrative_ontology:constraint_vindicates(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d1, dual_register_theory_of_ritual_survival).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Cultural communities that maintain ritual practices encoding both symbolic boundary-maintenance and embedded practical survival knowledge (e.g., timing, resource management, adaptation strategies) without requiring theoretical separation of the two registers. They benefit from the integrated transmission of identity and practical competence through ritual participation.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d1, communities_maintaining_both_registers, beneficiary,
    organized, generational, mobile, national).

% Hereditary ritual specialists who bear the direct costs of maintaining both symbolic and practical registers through years of training, performance, and knowledge preservation. They receive no direct material benefit from the arrangement and cannot exit their role without losing identity and social standing within the community.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d1, hereditary_ritual_specialists, payer,
    moderate, biographical, identity_locked, national).

% Academic analysts who insist on classifying ritual as either purely symbolic or purely practical, thereby excluding the hybrid encoding reading from discourse. They benefit from theoretical clarity but are excluded from participating in the lived ritual tradition that maintains both registers.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d1, analysts_forcing_binary_classification, excluded,
    powerful, immediate, arbitrage, global).

% Scholars who study ritual across cultures and recognize the hybrid encoding as a valid, empirically observed pattern in catastrophe memory survival. They provide analytical commentary but do not participate in the ritual practice itself.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d1, comparative_religion_scholars, observer,
    institutional, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d1, diffuse).
narrative_ontology:fixing_cost_class(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d1, cheap).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Transmits both symbolic identity-maintenance and practical survival knowledge (e.g., timing of migrations, resource management during scarcity, family protocols) through integrated ritual practice, ensuring community continuity after catastrophe.
% TRANSFER_FUNCTION: Moves time, energy, and attention from participants (especially hereditary specialists) into the reproduction of integrated symbolic-practical knowledge systems, with no clear separation of the two registers in lived practice.
% ABSENT_VOICES: Hereditary ritual specialists who maintain both registers at personal cost would object if their burden were recognized, but they are often excluded from academic discourse that demands theoretical purity.
% DISAPPEARANCE_RATIONALE: If the hybrid encoding constraint vanished overnight, communities would lose the integrated mechanism for transmitting both identity and practical survival knowledge, leading to fragmentation where symbolic practices continue without practical competence or practical knowledge is transmitted without identity-maintenance, reducing long-term resilience after catastrophe.
% FOUNDING_PROBLEM: Early human communities needed to preserve both group identity and practical survival knowledge after catastrophic events (e.g., famines, floods, invasions) to ensure continuity and adaptation.
% FOUNDING_PROBLEM_CORROBORATION: Comparative religion scholars and anthropologists studying oral traditions in catastrophe-prone regions attest that integrated symbolic-practical encoding is observed in lived ritual practice outside academic circles.
narrative_ontology:disappearance_verdict(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d1, world_rearranges).
narrative_ontology:founding_problem_status(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d1, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d1, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d1, 'none', 1).
narrative_ontology:epsilon_provenance(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d1, 0.3, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d1_tests).
:- end_tests(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d1_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is low (0.30) because the constraint does not systematically extract resources from participants; the costs borne by hereditary specialists are more accurately understood as investment in cultural continuity rather than extraction. Suppression is low (0.20) because exit is possible (though costly in identity terms) and alternatives exist, even if less integrated. Theater ratio is very low (0.10) because the practice is genuinely functional — both registers serve real purposes in catastrophe memory survival. Accessibility collapse (0.60) reflects that separating the registers diminishes the practice's effectiveness, though not completely. Resistance (0.40) comes from analysts pushing for binary classification, but the lived practice persists.
 *
 * PERSPECTIVAL GAP:
 *   From the community's perspective, the constraint is genuine coordination that solves the problem of transmitting both identity and practical knowledge. From the hereditary specialists' perspective, the same structure involves significant personal cost without material benefit, approaching extraction. From the analysts' perspective, the constraint is an obstacle to theoretical clarity. The engine computes these divergent experiences from the structural data.
 *
 * DIRECTIONALITY LOGIC:
 *   Communities maintaining both registers are beneficiaries (d ≈ 0.2): they gain identity continuity and practical knowledge without direct cost. Hereditary ritual specialists are targets (d ≈ 0.8): they bear the burden of maintaining both registers through training and performance, with identity-locked exit making departure costly. Analysts forcing binary classification are excluded but not targeted (d ≈ 0.4): they exert influence through discourse but do not participate in the practice. The engine computes directionality from beneficiary/victim declarations and exit options — identity_locked status for specialists increases their directionality toward the target end.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint shows no signs of mandatrophy — it remains functionally integrated in lived practice, with both registers actively maintained. There is no evidence of the arrangement persisting purely as performance after its practical function has atrophied; instead, the hybrid encoding appears to be adaptively maintained where it serves real survival functions. The low theater ratio (0.10) supports this — little of the activity is performative relative to function.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    integral_vs_separate_registers,
    'Is the integration of symbolic and practical registers in ritual structurally necessary for effective catastrophe memory survival, or can the two registers be separated without loss of function?',
    'Longitudinal comparison of communities that maintain integrated ritual practice versus those that have separated symbolic and practical transmission (e.g., through religious reform or secularization), measuring outcomes in identity continuity and practical knowledge retention after disruptive events.',
    'If separation preserves function, the hybrid encoding reading overstates the necessity of integration and may reflect an ideological preference for holism. If integration is necessary, the reading is supported as a structurally accurate model of how ritual functions in catastrophe-prone contexts.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(integral_vs_separate_registers, empirical, 'Whether symbolic and practical registers in ritual are functionally separable').

omega_variable(
    identity_locked_cost_burden,
    'To what extent does the identity_locked exit option for hereditary ritual specialists reflect a genuine constraint on exit versus internalized identity fusion that makes departure unthinkable?',
    'Studies of individuals who leave hereditary ritual specialist roles (e.g., through disaffiliation or conversion), measuring psychological distress, social rejection, and perceived loss of identity versus actual practical barriers to exiting the role.',
    'If identity_locked reflects primarily internalized fusion, the effective directionality of specialists may be lower than derived from structural data alone, as the burden includes psychological components that persist after exit. If it reflects structural constraints (e.g., lack of alternative roles), the directionality derivation is accurate.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(identity_locked_cost_burden, conceptual, 'Whether identity_locked status for ritual specialists stems from structural barriers or internalized identity fusion').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d1, 0, 50).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d1_tr_t0, catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d1, theater_ratio, 0, 0.08).
narrative_ontology:measurement(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d1_tr_t10, catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d1, theater_ratio, 10, 0.09).
narrative_ontology:measurement(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d1_tr_t20, catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d1, theater_ratio, 20, 0.09).
narrative_ontology:measurement(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d1_tr_t30, catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d1, theater_ratio, 30, 0.1).
narrative_ontology:measurement(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d1_tr_t40, catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d1, theater_ratio, 40, 0.1).
narrative_ontology:measurement(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d1_tr_t50, catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d1, theater_ratio, 50, 0.1).

% Extraction over time
narrative_ontology:measurement(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d1_be_t0, catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d1, base_extractiveness, 0, 0.25).
narrative_ontology:measurement(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d1_be_t10, catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d1, base_extractiveness, 10, 0.27).
narrative_ontology:measurement(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d1_be_t20, catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d1, base_extractiveness, 20, 0.28).
narrative_ontology:measurement(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d1_be_t30, catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d1, base_extractiveness, 30, 0.29).
narrative_ontology:measurement(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d1_be_t40, catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d1, base_extractiveness, 40, 0.3).
narrative_ontology:measurement(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d1_be_t50, catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d1, base_extractiveness, 50, 0.3).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d1, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

% ============================================================================
% CONSTRAINT STORY: catastrophe_memory_survival__hybrid_encoding_reading__base_d2
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_catastrophe_memory_survival__hybrid_encoding_reading__base_d2, []).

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
    narrative_ontology:omega_variable/3,
    narrative_ontology:cs_story_uid/2,
    narrative_ontology:cs_kernel_codification/2,
    narrative_ontology:cs_authority_grounding/2,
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
 *   constraint_id: catastrophe_memory_survival__hybrid_encoding_reading__base_d2
 *   human_readable: Hybrid Encoding Reading of Catastrophe Memory Survival
 *   domain: religious_studies/collective_memory/ritual_practice
 *
 * SUMMARY:
 *   This constraint story represents the hybrid_encoding_reading of the
 *   catastrophe_memory_survival kernel, where ritual operates on dual
 *   registers: symbolic boundary-maintenance AND embedded practical
 *   knowledge, with survival depending on both. Unlike readings that separate
 *   symbol from competence, this reading asserts that the integrated practice
 *   is functionally essential for community survival in catastrophe-prone
 *   environments. The beneficiary is the surviving communities maintaining
 *   both registers without theoretical resolution; the excluded analysts
 *   forcing binary classification experience constraint as an obstacle to
 *   their theoretical models but do not bear material costs or extraction.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(catastrophe_memory_survival__hybrid_encoding_reading__base_d2, 0.25).
domain_priors:suppression_score(catastrophe_memory_survival__hybrid_encoding_reading__base_d2, 0.15).
domain_priors:theater_ratio(catastrophe_memory_survival__hybrid_encoding_reading__base_d2, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__base_d2, extractiveness, 0.25).
narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__base_d2, suppression_requirement, 0.15).
narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__base_d2, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__base_d2, accessibility_collapse, 0.2).
narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__base_d2, resistance, 0.3).

% --- Constraint claim ---
narrative_ontology:constraint_claim(catastrophe_memory_survival__hybrid_encoding_reading__base_d2, rope).
narrative_ontology:human_readable(catastrophe_memory_survival__hybrid_encoding_reading__base_d2, "Hybrid Encoding Reading of Catastrophe Memory Survival").
narrative_ontology:topic_domain(catastrophe_memory_survival__hybrid_encoding_reading__base_d2, "religious_studies/collective_memory/ritual_practice").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(catastrophe_memory_survival__hybrid_encoding_reading__base_d2, '7756f107-87f3-4927-a702-1fa13f16fef6').
narrative_ontology:cs_kernel_codification('7756f107-87f3-4927-a702-1fa13f16fef6', distributed).
narrative_ontology:cs_authority_grounding('7756f107-87f3-4927-a702-1fa13f16fef6', practice).
narrative_ontology:cs_reading_relation('7756f107-87f3-4927-a702-1fa13f16fef6', catastrophe_memory_survival__symbol_survival_reading, coexists_with).
narrative_ontology:cs_reading_relation('7756f107-87f3-4927-a702-1fa13f16fef6', catastrophe_memory_survival__competence_transmission_reading, coexists_with).
narrative_ontology:cs_axiom('7756f107-87f3-4927-a702-1fa13f16fef6', foundational, symbolic_and_practical_registers_are_functionally_inseparable).
narrative_ontology:cs_axiom_status(symbolic_and_practical_registers_are_functionally_inseparable, holdable).
narrative_ontology:cs_axiom_grounding('7756f107-87f3-4927-a702-1fa13f16fef6', symbolic_and_practical_registers_are_functionally_inseparable, empirically_contingent).
narrative_ontology:cs_created_at('7756f107-87f3-4927-a702-1fa13f16fef6', '').
narrative_ontology:cs_kernel_id(catastrophe_memory_survival__hybrid_encoding_reading__base_d2, catastrophe_memory_survival).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(catastrophe_memory_survival__hybrid_encoding_reading__base_d2, surviving_communities_maintaining_both_registers).
narrative_ontology:constraint_vindicates(catastrophe_memory_survival__hybrid_encoding_reading__base_d2, dual_register_ritual_theory).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Maintain ritual practices that encode both symbolic identity markers and practical survival knowledge (e.g., flood timing, food preservation, kin obligations) without requiring theoretical separation of the registers; survival depends on the integrated practice.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__hybrid_encoding_reading__base_d2, surviving_communities_maintaining_both_registers, beneficiary,
    organized, generational, mobile, regional).

% Academic or institutional actors who require rituals to be classified as either purely symbolic or purely competence-transmitting for theoretical models, funding criteria, or disciplinary legitimacy; they find the hybrid encoding resistant to their analytical frameworks.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__hybrid_encoding_reading__base_d2, analysts_forcing_binary_classification, excluded,
    moderate, biographical, arbitrage, national).

% Institutions seeking to document, preserve, or transmit ritual practices but often constrained by funding mandates or academic paradigms that privilege one register over the other; they may support hybrid practices in practice but struggle to represent them in official classifications.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__hybrid_encoding_reading__base_d2, cultural_heritage_institutions, observer,
    institutional, generational, analytical, national).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains group continuity through practices that simultaneously reinforce symbolic boundaries and transmit embedded practical knowledge for survival in catastrophe-prone environments.
% TRANSFER_FUNCTION: Moves practical survival knowledge (timing, resource management, adaptation strategies) and symbolic identity markers from experienced practitioners to newcomers through integrated ritual performance, without theoretical separation of the registers.
% ABSENT_VOICES: Practitioners who maintain the integrated practice but lack the means or inclination to engage in theoretical debates about its classification; their voices are absent in academic and institutional discussions that demand binary categorization.
% DISAPPEARANCE_RATIONALE: If the hybrid encoding constraint vanished overnight, surviving communities would either lose practical survival knowledge embedded in ritual or experience weakening of symbolic boundaries, leading to reduced group coherence and adaptive capacity in catastrophe-prone contexts; the world would rearrange as communities adapt through alternative means or suffer diminished resilience.
% FOUNDING_PROBLEM: Early human groups in catastrophe-prone environments needed ways to preserve both group identity and practical survival knowledge across generations without reliable writing or formal education systems.
% FOUNDING_PROBLEM_CORROBORATION: Anthropological studies of flood-prone, earthquake-prone, and tsunami-prone communities outside the academic disciplines that demand binary classification attest that integrated ritual practices persist and are credited with survival.
narrative_ontology:disappearance_verdict(catastrophe_memory_survival__hybrid_encoding_reading__base_d2, world_rearranges).
narrative_ontology:founding_problem_status(catastrophe_memory_survival__hybrid_encoding_reading__base_d2, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(catastrophe_memory_survival__hybrid_encoding_reading__base_d2, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(catastrophe_memory_survival__hybrid_encoding_reading__base_d2, 'none', 1).
narrative_ontology:epsilon_provenance(catastrophe_memory_survival__hybrid_encoding_reading__base_d2, 0.25, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(catastrophe_memory_survival__hybrid_encoding_reading__base_d2_tests).
:- end_tests(catastrophe_memory_survival__hybrid_encoding_reading__base_d2_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is low (0.25) because the constraint does not extract meaningful resources from participants; suppression is low (0.15) as participation is generally voluntary and alternatives are not actively suppressed. Theater ratio is moderate (0.4) reflecting that while the practical knowledge component is functional, some performative elements may persist beyond immediate utility. Accessibility collapse is low (0.2) as alternative knowledge transmission methods exist, though less integrated. Resistance is low (0.3) as the constraint faces little active opposition.
 *
 * PERSPECTIVAL GAP:
 *   The beneficiary communities experience the constraint as enabling survival through integrated knowledge-identity practices, while the excluded analysts experience it as a challenge to their theoretical categories that demand binary classification. The engine computes this divergence from the structural data: beneficiaries gain coordination benefits with minimal cost (low d), while excluded agents face no extraction but encounter conceptual friction.
 *
 * DIRECTIONALITY LOGIC:
 *   The surviving communities maintaining both registers are beneficiaries (d near 0.0) as they gain survival-advantageous integrated knowledge and identity continuity without significant cost. Analysts forcing binary classification are excluded rather than victims or payers—they experience no material extraction but face intellectual friction when their analytical frameworks fail to accommodate the hybrid encoding. Their exit options are arbitrage as they can disengage from the debate or apply their skills elsewhere.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint does not suffer from mandatrophy; its hybrid encoding function remains live and valued by the beneficiary communities for survival adaptation. There is no decay of function requiring theatrical maintenance— the practical knowledge and symbolic boundary maintenance remain co-dependent and functionally relevant in catastrophe-prone contexts.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    hybrid_vs_binary_encoding_tension,
    'Is the resistance to binary classification of ritual an expression of the practice''s functional integrity, or a reluctance to abandon cherished symbolic forms in the face of analytical pressure?',
    'Longitudinal ethnographic study tracking whether communities that resist binary classification actually experience reduced survival outcomes when practical knowledge degrades, versus those that accept classification but lose symbolic coherence.',
    'If hybrid encoding correlates with survival outcomes independent of symbolic integrity, it supports functional integrity; if symbolic loss predicts outcomes regardless of practical knowledge, it suggests symbolic reluctance.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(hybrid_vs_binary_encoding_tension, empirical, 'Whether resistance to binary classification reflects functional necessity or symbolic attachment.').

omega_variable(
    kernel_reading_disambiguation,
    'Does the hybrid_encoding_reading represent a distinct structural constraint from the symbol_survival_reading and competence_transmission_reading, or are these analytical perspectives on a single integrated practice?',
    'Comparative analysis of ritual practices across catastrophe-prone regions: if practices classified as hybrid by practitioners show different knowledge transmission patterns and boundary maintenance mechanics than those classified as pure symbol or pure competence, it supports structural distinction.',
    'If structurally distinct, the kernel decomposes into multiple constraints; if not, the readings are analytical perspectives on a single phenomenon.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(kernel_reading_disambiguation, conceptual, 'Whether the hybrid encoding reading is structurally distinct from sibling readings.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(catastrophe_memory_survival__hybrid_encoding_reading__base_d2, 0, 100).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(cata_tr_t0, catastrophe_memory_survival__hybrid_encoding_reading__base_d2, theater_ratio, 0, 0.25).
narrative_ontology:measurement(cata_tr_t20, catastrophe_memory_survival__hybrid_encoding_reading__base_d2, theater_ratio, 20, 0.3).
narrative_ontology:measurement(cata_tr_t40, catastrophe_memory_survival__hybrid_encoding_reading__base_d2, theater_ratio, 40, 0.35).
narrative_ontology:measurement(cata_tr_t60, catastrophe_memory_survival__hybrid_encoding_reading__base_d2, theater_ratio, 60, 0.4).
narrative_ontology:measurement(cata_tr_t80, catastrophe_memory_survival__hybrid_encoding_reading__base_d2, theater_ratio, 80, 0.42).
narrative_ontology:measurement(cata_tr_t100, catastrophe_memory_survival__hybrid_encoding_reading__base_d2, theater_ratio, 100, 0.4).

% Extraction over time
narrative_ontology:measurement(cata_be_t0, catastrophe_memory_survival__hybrid_encoding_reading__base_d2, base_extractiveness, 0, 0.15).
narrative_ontology:measurement(cata_be_t20, catastrophe_memory_survival__hybrid_encoding_reading__base_d2, base_extractiveness, 20, 0.18).
narrative_ontology:measurement(cata_be_t40, catastrophe_memory_survival__hybrid_encoding_reading__base_d2, base_extractiveness, 40, 0.22).
narrative_ontology:measurement(cata_be_t60, catastrophe_memory_survival__hybrid_encoding_reading__base_d2, base_extractiveness, 60, 0.25).
narrative_ontology:measurement(cata_be_t80, catastrophe_memory_survival__hybrid_encoding_reading__base_d2, base_extractiveness, 80, 0.27).
narrative_ontology:measurement(cata_be_t100, catastrophe_memory_survival__hybrid_encoding_reading__base_d2, base_extractiveness, 100, 0.25).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(catastrophe_memory_survival__hybrid_encoding_reading__base_d2, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

% ============================================================================
% CONSTRAINT STORY: catastrophe_memory_survival__hybrid_encoding_reading__base_d3
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_catastrophe_memory_survival__hybrid_encoding_reading__base_d3, []).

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
 *   constraint_id: catastrophe_memory_survival__hybrid_encoding_reading__base_d3
 *   human_readable: Hybrid Encoding Reading of Catastrophe Memory Survival
 *   domain: religious_studies/collective_memory/ritual_practice
 *
 * SUMMARY:
 *   This constraint story represents the hybrid encoding reading of
 *   catastrophe memory survival, where ritual operates on dual registers:
 *   symbolic boundary-maintenance AND embedded practical knowledge, with
 *   survival depending on both. Unlike readings that force a binary
 *   classification (symbol-only or competence-only), this reading maintains
 *   that the survival value of ritual emerges from the inseparable
 *   integration of both registers. The beneficiary is communities that
 *   maintain this integrated practice without theoretical resolution; the
 *   excluded voices are analysts and advocates who insist on separating the
 *   registers for theoretical clarity. The constraint exhibits minimal
 *   extraction and suppression because it describes a coordinative practice
 *   that arises from embodied cognition rather than imposed structure.
 *
 * KEY AGENTS:
 *   - communities_maintaining_both_registers: Primary beneficiary (organized/arbitrage) — experiences ritual as a coherent survival practice
 *   - analysts_forcing_binary_classification: Excluded actor (moderate/mobile) — seeks theoretical resolution that would allow separation of registers
 *   - symbol_survival_reading_advocates: Excluded actor (moderate/constrained) — advocates for symbolic-only interpretation
 *   - competence_transmission_reading_advocates: Excluded actor (moderate/constrained) — advocates for competence-only interpretation
 *   - cultural_anthropologists: Observer (institutional/analytical) — documents integrated ritual practices across cultures
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(catastrophe_memory_survival__hybrid_encoding_reading__base_d3, 0.12).
domain_priors:suppression_score(catastrophe_memory_survival__hybrid_encoding_reading__base_d3, 0.08).
domain_priors:theater_ratio(catastrophe_memory_survival__hybrid_encoding_reading__base_d3, 0.15).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__base_d3, extractiveness, 0.12).
narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__base_d3, suppression_requirement, 0.08).
narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__base_d3, theater_ratio, 0.15).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__base_d3, accessibility_collapse, 0.18).
narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__base_d3, resistance, 0.05).

% --- Constraint claim ---
narrative_ontology:constraint_claim(catastrophe_memory_survival__hybrid_encoding_reading__base_d3, rope).
narrative_ontology:human_readable(catastrophe_memory_survival__hybrid_encoding_reading__base_d3, "Hybrid Encoding Reading of Catastrophe Memory Survival").
narrative_ontology:topic_domain(catastrophe_memory_survival__hybrid_encoding_reading__base_d3, "religious_studies/collective_memory/ritual_practice").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(catastrophe_memory_survival__hybrid_encoding_reading__base_d3, '80b7b334-3f59-460b-87f5-852df2e43d95').
narrative_ontology:cs_kernel_codification('80b7b334-3f59-460b-87f5-852df2e43d95', formalized).
narrative_ontology:cs_authority_grounding('80b7b334-3f59-460b-87f5-852df2e43d95', lineage).
narrative_ontology:cs_interpretation_layer_present('80b7b334-3f59-460b-87f5-852df2e43d95').
narrative_ontology:cs_reading_relation('80b7b334-3f59-460b-87f5-852df2e43d95', catastrophe_memory_survival__symbol_survival_reading, coexists_with).
narrative_ontology:cs_reading_relation('80b7b334-3f59-460b-87f5-852df2e43d95', catastrophe_memory_survival__competence_transmission_reading, coexists_with).
narrative_ontology:cs_axiom('80b7b334-3f59-460b-87f5-852df2e43d95', foundational, symbolic_practical_inseparability).
narrative_ontology:cs_axiom_status(symbolic_practical_inseparability, holdable).
narrative_ontology:cs_axiom_grounding('80b7b334-3f59-460b-87f5-852df2e43d95', symbolic_practical_inseparability, empirically_contingent).
narrative_ontology:cs_axiom('80b7b334-3f59-460b-87f5-852df2e43d95', foundational, survival_through_integrated_practice).
narrative_ontology:cs_axiom_status(survival_through_integrated_practice, holdable).
narrative_ontology:cs_axiom_grounding('80b7b334-3f59-460b-87f5-852df2e43d95', survival_through_integrated_practice, empirically_contingent).
narrative_ontology:cs_created_at('80b7b334-3f59-460b-87f5-852df2e43d95', '').
narrative_ontology:cs_kernel_id(catastrophe_memory_survival__hybrid_encoding_reading__base_d3, catastrophe_memory_survival).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(catastrophe_memory_survival__hybrid_encoding_reading__base_d3, communities_maintaining_both_registers).
narrative_ontology:constraint_vindicates(catastrophe_memory_survival__hybrid_encoding_reading__base_d3, dual_register_ritual_functionality).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Maintain rituals that simultaneously perform symbolic boundary maintenance and transmit practical survival knowledge; experience the practice as a coherent whole where both registers reinforce survival without theoretical separation.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__hybrid_encoding_reading__base_d3, communities_maintaining_both_registers, beneficiary,
    organized, generational, arbitrage, national).

% Attempt to classify ritual as either symbolic or instrumental, seeking theoretical resolution that would allow separation of registers; their analytical framework cannot accommodate dual-register functionality without reductionism.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__hybrid_encoding_reading__base_d3, analysts_forcing_binary_classification, excluded,
    moderate, immediate, mobile, national).

% Advocate for the interpretation that ritual survives solely through symbolic experience and identity continuity; view practical knowledge transmission as secondary or epiphenomenal to symbolic function.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__hybrid_encoding_reading__base_d3, symbol_survival_reading_advocates, excluded,
    moderate, biographical, constrained, national).

% Advocate for the interpretation that ritual's survival value lies exclusively in its encoding and transmission of practical survival knowledge; view symbolic elements as decorative or culturally variable accretions.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__hybrid_encoding_reading__base_d3, competence_transmission_reading_advocates, excluded,
    moderate, biographical, constrained, national).

% Study ritual practices across cultures, documenting both symbolic and practical dimensions; seek to understand how different traditions balance or integrate these registers without imposing external classification schemes.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__hybrid_encoding_reading__base_d3, cultural_anthropologists, observer,
    institutional, generational, analytical, global).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains group cohesion and survival capacity through practices that simultaneously reinforce symbolic boundaries and transmit practical environmental knowledge.
% TRANSFER_FUNCTION: Moves attention, participation, and intergenerational commitment from individual experience to collective practice, reinforcing both identity continuity and adaptive knowledge transfer without separating the registers.
% ABSENT_VOICES: Practitioners who experience ritual as an integrated whole without theoretical separation; their perspective is absent from academic debates that demand classification of ritual as either symbolic or instrumental.
% DISAPPEARANCE_RATIONALE: If the hybrid encoding understanding of ritual vanished overnight, symbolic-only and competence-only readings would dominate discourse, leading to fragmentation of practices that depend on both registers; communities would either lose practical knowledge through symbolic purism or lose boundary maintenance through instrumental reduction.
% FOUNDING_PROBLEM: Early human groups needed to maintain both group identity and adaptive knowledge transmission in the face of environmental catastrophe and social disruption.
% FOUNDING_PROBLEM_CORROBORATION: Archaeological records of Paleolithic sites showing concurrent symbolic artifacts and sophisticated tool kits; ethnographic records of Indigenous disaster response systems where ritual and practical knowledge are inseparable; cognitive science research on dual-process learning in ritual contexts.
narrative_ontology:disappearance_verdict(catastrophe_memory_survival__hybrid_encoding_reading__base_d3, world_rearranges).
narrative_ontology:founding_problem_status(catastrophe_memory_survival__hybrid_encoding_reading__base_d3, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(catastrophe_memory_survival__hybrid_encoding_reading__base_d3, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(catastrophe_memory_survival__hybrid_encoding_reading__base_d3, 'none', 1).
narrative_ontology:epsilon_provenance(catastrophe_memory_survival__hybrid_encoding_reading__base_d3, 0.12, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(catastrophe_memory_survival__hybrid_encoding_reading__base_d3_tests).
:- end_tests(catastrophe_memory_survival__hybrid_encoding_reading__base_d3_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extremely low extractiveness (0.12) because the constraint describes a coordinative practice where benefits are diffuse and no party extracts value from suppressing the dual-register nature; low suppression (0.08) because the practice persists through embodied transmission rather than coercion; low theater ratio (0.15) because the practice is functionally integrated rather than performative; minimal accessibility collapse (0.18) and resistance (0.05) because alternatives are not meaningfully suppressed and the practice faces little opposition as a descriptive framework.
 *
 * PERSPECTIVAL GAP:
 *   The beneficiary seat experiences ritual as a seamless survival technology where symbolic and practical dimensions reinforce each other; the excluded analyst seat experiences the same phenomenon as a theoretical problem requiring resolution; this creates a perspectival gap where the same practice is seen as either a coherent survival strategy or an analytical inconsistency depending on whether one seeks theoretical separation or accepts integrated functionality.
 *
 * DIRECTIONALITY LOGIC:
 *   Communities maintaining both registers are beneficiaries (d ≈ 0.1) because they gain survival value from the integrated practice without cost; analysts forcing binary classification are excluded with mobile exit (d ≈ 0.4) because they can abandon the analytical framework without significant cost; advocates for single-register readings are excluded with constrained exit (d ≈ 0.6) because their professional identity and theoretical commitment create moderate barriers to adopting the integrated view; cultural anthropologists are observers with analytical exit (d = 0.5) because they study the phenomenon without committing to either beneficiary or target position.
 *
 * MANDATROPHY ANALYSIS:
 *   The arrangement does not suffer from mandatrophy because it describes an emergent property of embodied cognition rather than an institutionalized claim; its persistence depends on the continued utility of integrated symbolic-practical transmission for group survival, not on theoretical enforcement or institutional inertia.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    integrated_vs_separate_registers,
    'Does ritual''s survival value fundamentally depend on the inseparable integration of symbolic and practical registers, or can these registers be functionally separated without loss of survival capacity?',
    'Longitudinal studies of communities undergoing forced separation of ritual registers (e.g., through colonization or state suppression of either symbolic or practical elements); measurement of survival outcomes when registers are maintained together versus when they are separated.',
    'If registers are functionally separable, the hybrid encoding reading overestimates the necessity of integration; if inseparable, the reading correctly identifies the structural basis of ritual survival in catastrophic contexts.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(integrated_vs_separate_registers, empirical, 'Whether symbolic and practical registers of ritual are functionally separable for survival purposes').

omega_variable(
    commiter_structure_disagreement,
    'What specific structural element do the hybrid_encoding_reading and symbol_survival_reading disagree on regarding the necessity of practical knowledge transmission for survival?',
    'Comparative analysis of ritual practices in groups that have lost practical knowledge transmission but maintained symbolic continuity versus groups that have lost symbolic continuity but maintained practical knowledge; assessment of long-term survival and adaptive capacity.',
    'If practical knowledge transmission is separable from survival, the symbol_survival_reading gains structural support; if inseparable, the hybrid_encoding_reading is validated as describing the true survival mechanism.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(commiter_structure_disagreement, empirical, 'Disagreement on whether practical knowledge transmission is necessary for survival beyond symbolic boundary maintenance').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(catastrophe_memory_survival__hybrid_encoding_reading__base_d3, 0, 50).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(cata_tr_t0, catastrophe_memory_survival__hybrid_encoding_reading__base_d3, theater_ratio, 0, 0.12).
narrative_ontology:measurement(cata_tr_t10, catastrophe_memory_survival__hybrid_encoding_reading__base_d3, theater_ratio, 10, 0.13).
narrative_ontology:measurement(cata_tr_t20, catastrophe_memory_survival__hybrid_encoding_reading__base_d3, theater_ratio, 20, 0.14).
narrative_ontology:measurement(cata_tr_t30, catastrophe_memory_survival__hybrid_encoding_reading__base_d3, theater_ratio, 30, 0.15).
narrative_ontology:measurement(cata_tr_t40, catastrophe_memory_survival__hybrid_encoding_reading__base_d3, theater_ratio, 40, 0.15).
narrative_ontology:measurement(cata_tr_t50, catastrophe_memory_survival__hybrid_encoding_reading__base_d3, theater_ratio, 50, 0.15).

% Extraction over time
narrative_ontology:measurement(cata_be_t0, catastrophe_memory_survival__hybrid_encoding_reading__base_d3, base_extractiveness, 0, 0.1).
narrative_ontology:measurement(cata_be_t10, catastrophe_memory_survival__hybrid_encoding_reading__base_d3, base_extractiveness, 10, 0.11).
narrative_ontology:measurement(cata_be_t20, catastrophe_memory_survival__hybrid_encoding_reading__base_d3, base_extractiveness, 20, 0.12).
narrative_ontology:measurement(cata_be_t30, catastrophe_memory_survival__hybrid_encoding_reading__base_d3, base_extractiveness, 30, 0.12).
narrative_ontology:measurement(cata_be_t40, catastrophe_memory_survival__hybrid_encoding_reading__base_d3, base_extractiveness, 40, 0.12).
narrative_ontology:measurement(cata_be_t50, catastrophe_memory_survival__hybrid_encoding_reading__base_d3, base_extractiveness, 50, 0.12).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(catastrophe_memory_survival__hybrid_encoding_reading__base_d3, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

% ============================================================================
% CONSTRAINT STORY: catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d3
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d3, []).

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
 *   constraint_id: catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d3
 *   human_readable: Hybrid Encoding Ritual for Catastrophe Memory Survival
 *   domain: social/religious_studies/collective_memory
 *
 * SUMMARY:
 *   This constraint story models the hybrid encoding reading of catastrophe
 *   memory survival rituals, which operate on dual registers: symbolic
 *   boundary-maintenance and embedded practical knowledge. Survival depends
 *   on both registers functioning together, not in isolation. The arrangement
 *   coordinates practical survival knowledge transmission while maintaining
 *   symbolic identity, with hereditary ritual specialists bearing the cost of
 *   maintaining both registers without material benefit.
 *
 * KEY AGENTS:
 *   - hereditary_ritual_specialists: Primary target (organized/identity_locked) — bears extraction
 *   - communities_maintaining_both_registers: Primary beneficiary (organized/constrained) — benefits from constraint
 *   - analysts_forcing_binary_classification: Excluded actor (moderate/arbitrage) — would object if present
 *   - cultural_anthropologists: Analytical observer — sees full structure
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d3, 0.35).
domain_priors:suppression_score(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d3, 0.45).
domain_priors:theater_ratio(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d3, 0.25).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d3, extractiveness, 0.35).
narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d3, suppression_requirement, 0.45).
narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d3, theater_ratio, 0.25).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d3, accessibility_collapse, 0.75).
narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d3, resistance, 0.3).

% --- Constraint claim ---
narrative_ontology:constraint_claim(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d3, rope).
narrative_ontology:human_readable(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d3, "Hybrid Encoding Ritual for Catastrophe Memory Survival").
narrative_ontology:topic_domain(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d3, "social/religious_studies/collective_memory").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d3, '6c363be3-24ec-4d12-866d-bb78685969f3').
narrative_ontology:cs_kernel_codification('6c363be3-24ec-4d12-866d-bb78685969f3', fixed_text).
narrative_ontology:cs_authority_grounding('6c363be3-24ec-4d12-866d-bb78685969f3', lineage).
narrative_ontology:cs_interpretation_layer_present('6c363be3-24ec-4d12-866d-bb78685969f3').
narrative_ontology:cs_reading_relation('6c363be3-24ec-4d12-866d-bb78685969f3', catastrophe_memory_survival__symbol_survival_reading, influences).
narrative_ontology:cs_reading_relation('6c363be3-24ec-4d12-866d-bb78685969f3', catastrophe_memory_survival__competence_transmission_reading, influences).
narrative_ontology:cs_axiom('6c363be3-24ec-4d12-866d-bb78685969f3', foundational, dual_register_necessity).
narrative_ontology:cs_axiom_status(dual_register_necessity, holdable).
narrative_ontology:cs_axiom_grounding('6c363be3-24ec-4d12-866d-bb78685969f3', dual_register_necessity, empirically_contingent).
narrative_ontology:cs_reference_frame('6c363be3-24ec-4d12-866d-bb78685969f3', integrated_survival_knowledge_system).
narrative_ontology:cs_drift_state('6c363be3-24ec-4d12-866d-bb78685969f3', contemporary_academic_discourse, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('6c363be3-24ec-4d12-866d-bb78685969f3', '').
narrative_ontology:cs_kernel_id(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d3, catastrophe_memory_survival).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d3, communities_maintaining_both_registers).
narrative_ontology:constraint_victim(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d3, analysts_forcing_binary_classification).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d3, hereditary_ritual_specialists).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hereditary ritual specialists who bear the full cost of maintaining both symbolic and practical registers of ritual knowledge. They receive no direct material benefit from the arrangement and cannot exit their role due to identity fusion with the tradition; their knowledge is transmitted through apprenticeship and embodied practice.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d3, hereditary_ritual_specialists, payer,
    organized, generational, identity_locked, regional).

% Communities that sustain ritual practice by maintaining both symbolic boundary-maintenance and embedded practical knowledge registers. They benefit from identity continuity, social cohesion, and practical survival guidance, but do not administer the ritual or extract material gains from it.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d3, communities_maintaining_both_registers, beneficiary,
    organized, generational, constrained, regional).

% Academic analysts who attempt to classify ritual as either purely symbolic or purely practical, thereby missing its dual-register nature. They are excluded from the ritual's benefits and bear no costs, but their analytical frameworks create external pressure that misrepresents the ritual's function.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d3, analysts_forcing_binary_classification, excluded,
    moderate, immediate, arbitrage, regional).

% Scholars who study ritual as a complex adaptive system, recognizing its dual registers without reducing it to a single function. They observe the arrangement without participating in or bearing its costs.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d3, cultural_anthropologists, observer,
    institutional, generational, analytical, global).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains social continuity and practical survival knowledge across generations through integrated symbolic and embodied practice.
% TRANSFER_FUNCTION: Moves practical survival knowledge (timing, resource management, adaptation strategies) and symbolic identity markers from experienced practitioners to novices through participatory ritual performance.
% ABSENT_VOICES: Practitioners who experience ritual as an integrated whole would object to analytical attempts to split its registers; they are present in the communities maintaining both registers but not in academic discourse that demands binary classification.
% DISAPPEARANCE_RATIONALE: If the hybrid encoding ritual vanished overnight, communities would lose integrated survival knowledge and symbolic cohesion, leading to fragmentation of practical adaptation strategies and weakened group identity during crises.
% FOUNDING_PROBLEM: Preserving both symbolic identity boundaries and practical survival knowledge across generations in the face of environmental catastrophes and cultural disruption.
% FOUNDING_PROBLEM_CORROBORATION: Indigenous elders and traditional knowledge keepers attest that the founding problem remains live, citing ongoing environmental pressures and the need for integrated knowledge systems; academic analysts outside the beneficiary set confirm that separating symbol from competence leads to knowledge loss in practice.
narrative_ontology:disappearance_verdict(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d3, world_rearranges).
narrative_ontology:founding_problem_status(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d3, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d3, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d3, 'none', 1).
narrative_ontology:epsilon_provenance(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d3, 0.35, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d3_tests).
:- end_tests(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d3_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.35) because while ritual specialists bear significant costs in maintaining dual registers, they do so as part of their identity role rather than under overt coercion. Suppression is moderate (0.45) due to social expectations and identity constraints, but alternatives are not actively suppressed — exit is blocked by identity fusion, not external barriers. Theater ratio is low (0.25) indicating the ritual has genuine functional value in both symbolic and practical domains, with minimal performative emptiness. Accessibility collapse is high (0.75) because understanding the dual-register nature makes purely symbolic or purely practical alternatives inadequate for survival. Resistance is low (0.30) as participants generally uphold the tradition willingly due to its integrated value.
 *
 * PERSPECTIVAL GAP:
 *   From the ritual specialists' perspective, the arrangement is a costly identity-bound duty to preserve essential knowledge; from the communities' perspective, it is a beneficial coordination mechanism providing integrated survival guidance and identity continuity; from the analysts' perspective, the same structure appears as a candidate for functional decomposition that would actually destroy its viability. The engine computes these divergent seat classifications from the structural data — beneficiary/victim declarations and exit options — without needing to observe subjective experience.
 *
 * DIRECTIONALITY LOGIC:
 *   Hereditary ritual specialists are the structural bearers of cost (d ≈ 0.8) — they maintain both registers at personal cost, receive no material benefit, and cannot exit due to identity fusion with the ritual role. Communities maintaining both registers are net beneficiaries (d ≈ 0.2) — they gain identity continuity, practical knowledge, and social cohesion without administering the ritual or extracting rents. Analysts forcing binary classification are excluded (d ≈ 0.0) — they neither bear costs nor receive benefits, but their analytical frameworks create external misrepresentation. Cultural anthropologists are analytical observers (d = 0.5) — they engage with the structure without participating in or being affected by its operation.
 *
 * MANDATROPHY ANALYSIS:
 *   The arrangement avoids mandatrophy because it continues to solve a live problem: preserving both symbolic and practical knowledge across generations in catastrophe-prone contexts. The founding problem remains live, and the hybrid encoding reading correctly identifies that survival depends on maintaining both registers together — separating them would undermine the very function the ritual exists to serve. There is no atrophy of function; rather, the dual-register structure is essential to the constraint's persistence.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    dual_register_inseparability,
    'Are the symbolic boundary-maintenance and embedded practical knowledge registers of catastrophe memory rituals structurally inseparable for survival function, or can they be functionally decomposed without loss?',
    'Longitudinal comparative study of communities that maintain integrated rituals versus those that have separated symbolic and practical components, measuring survival outcomes during actual catastrophes.',
    'If inseparable, analyses that split the registers are conceptually flawed and lead to maladaptive practices; if separable, specialized transmission systems could evolve for each register.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(dual_register_inseparability, empirical, 'Whether symbolic and practical registers can be separated without functional loss').

omega_variable(
    identity_fusion_mechanism,
    'What specific mechanism fuses the identity of hereditary ritual specialists with their role — is it professional identity, relational identity, ideological identity, or institutional identity?',
    'Ethnographic interviews with ritual specialists exploring self-concept, role exit possibilities, and sources of meaning, combined with observation of knowledge transmission patterns.',
    'If professional or institutional identity, exit may be possible with retraining; if relational or ideological identity, exit requires profound personal and social transformation.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(identity_fusion_mechanism, conceptual, 'The nature of identity fusion binding ritual specialists to their role').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d3, 0, 50).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(cata_tr_t0, catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d3, theater_ratio, 0, 0.2).
narrative_ontology:measurement(cata_tr_t10, catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d3, theater_ratio, 10, 0.22).
narrative_ontology:measurement(cata_tr_t20, catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d3, theater_ratio, 20, 0.24).
narrative_ontology:measurement(cata_tr_t30, catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d3, theater_ratio, 30, 0.25).
narrative_ontology:measurement(cata_tr_t40, catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d3, theater_ratio, 40, 0.25).
narrative_ontology:measurement(cata_tr_t50, catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d3, theater_ratio, 50, 0.25).

% Extraction over time
narrative_ontology:measurement(cata_be_t0, catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d3, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(cata_be_t10, catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d3, base_extractiveness, 10, 0.32).
narrative_ontology:measurement(cata_be_t20, catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d3, base_extractiveness, 20, 0.34).
narrative_ontology:measurement(cata_be_t30, catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d3, base_extractiveness, 30, 0.35).
narrative_ontology:measurement(cata_be_t40, catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d3, base_extractiveness, 40, 0.35).
narrative_ontology:measurement(cata_be_t50, catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d3, base_extractiveness, 50, 0.35).

% Suppression requirement over time
narrative_ontology:measurement(cata_su_t0, catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d3, suppression_requirement, 0, 0.4).
narrative_ontology:measurement(cata_su_t10, catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d3, suppression_requirement, 10, 0.42).
narrative_ontology:measurement(cata_su_t20, catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d3, suppression_requirement, 20, 0.44).
narrative_ontology:measurement(cata_su_t30, catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d3, suppression_requirement, 30, 0.45).
narrative_ontology:measurement(cata_su_t40, catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d3, suppression_requirement, 40, 0.45).
narrative_ontology:measurement(cata_su_t50, catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d3, suppression_requirement, 50, 0.45).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

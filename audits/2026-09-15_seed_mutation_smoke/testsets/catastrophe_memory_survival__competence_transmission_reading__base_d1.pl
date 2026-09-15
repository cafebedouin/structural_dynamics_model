% ============================================================================
% CONSTRAINT STORY: catastrophe_memory_survival__competence_transmission_reading__base_d1
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_catastrophe_memory_survival__competence_transmission_reading__base_d1, []).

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
 *   constraint_id: catastrophe_memory_survival__competence_transmission_reading__base_d1
 *   human_readable: Competence Transmission Reading of Catastrophe Memory Survival
 *   domain: social/religious_studies
 *
 * SUMMARY:
 *   This constraint story models the competence transmission reading of
 *   catastrophe memory survival, where ritual functions as a vehicle for
 *   encoding and transmitting practical survival knowledge (timing, resource
 *   management, family protocols, adaptation strategies) across generations.
 *   The reading emphasizes the instrumental, adaptive function of ritual in
 *   maintaining community resilience through discrete, transmissible
 *   competencies rather than symbolic continuity alone. The claimed type is
 *   Rope, reflecting the genuine coordination function of knowledge
 *   transmission without significant extraction, while the metrics describe
 *   low-level operation consistent with a beneficial coordination mechanism.
 *
 * KEY AGENTS:
 *   - diaspora_communities: Primary beneficiary (moderate/mobile) — gains adaptive capacity through transmitted knowledge
 *   - tradition_retaining_communities: Primary target (organized/constrained) — bears cost of hollow ritual form lacking practical content
 *   - anthropological_observers: Analytical seat — documents knowledge transmission fidelity across populations
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(catastrophe_memory_survival__competence_transmission_reading__base_d1, 0.3).
domain_priors:suppression_score(catastrophe_memory_survival__competence_transmission_reading__base_d1, 0.1).
domain_priors:theater_ratio(catastrophe_memory_survival__competence_transmission_reading__base_d1, 0.15).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(catastrophe_memory_survival__competence_transmission_reading__base_d1, extractiveness, 0.3).
narrative_ontology:constraint_metric(catastrophe_memory_survival__competence_transmission_reading__base_d1, suppression_requirement, 0.1).
narrative_ontology:constraint_metric(catastrophe_memory_survival__competence_transmission_reading__base_d1, theater_ratio, 0.15).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(catastrophe_memory_survival__competence_transmission_reading__base_d1, accessibility_collapse, 0.7).
narrative_ontology:constraint_metric(catastrophe_memory_survival__competence_transmission_reading__base_d1, resistance, 0.1).

% --- Constraint claim ---
narrative_ontology:constraint_claim(catastrophe_memory_survival__competence_transmission_reading__base_d1, rope).
narrative_ontology:human_readable(catastrophe_memory_survival__competence_transmission_reading__base_d1, "Competence Transmission Reading of Catastrophe Memory Survival").
narrative_ontology:topic_domain(catastrophe_memory_survival__competence_transmission_reading__base_d1, "social/religious_studies").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(catastrophe_memory_survival__competence_transmission_reading__base_d1, 'f8cd1ba7-cfc7-4315-9155-ed62a02198eb').
narrative_ontology:cs_kernel_codification('f8cd1ba7-cfc7-4315-9155-ed62a02198eb', distributed).
narrative_ontology:cs_authority_grounding('f8cd1ba7-cfc7-4315-9155-ed62a02198eb', practice).
narrative_ontology:cs_reading_relation('f8cd1ba7-cfc7-4315-9155-ed62a02198eb', catastrophe_memory_survival__symbol_survival_reading__base_d1, coexists_with).
narrative_ontology:cs_reading_relation('f8cd1ba7-cfc7-4315-9155-ed62a02198eb', catastrophe_memory_survival__hybrid_encoding_reading__base_d1, coexists_with).
narrative_ontology:cs_axiom('f8cd1ba7-cfc7-4315-9155-ed62a02198eb', foundational, practical_knowledge_transmission_necessity).
narrative_ontology:cs_axiom_status(practical_knowledge_transmission_necessity, holdable).
narrative_ontology:cs_axiom_grounding('f8cd1ba7-cfc7-4315-9155-ed62a02198eb', practical_knowledge_transmission_necessity, empirically_contingent).
narrative_ontology:cs_created_at('f8cd1ba7-cfc7-4315-9155-ed62a02198eb', '').
narrative_ontology:cs_kernel_id(catastrophe_memory_survival__competence_transmission_reading__base_d1, catastrophe_memory_survival).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(catastrophe_memory_survival__competence_transmission_reading__base_d1, diaspora_communities).
narrative_ontology:constraint_victim(catastrophe_memory_survival__competence_transmission_reading__base_d1, tradition_retaining_communities).
narrative_ontology:constraint_vindicates(catastrophe_memory_survival__competence_transmission_reading__base_d1, practical_survival_knowledge_necessity).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Displaced communities that have lost direct access to local ecological knowledge but gain adaptive capacity through transmitted ritual-encoded practices for timing, resource management, and family protocols in new environments.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__competence_transmission_reading__base_d1, diaspora_communities, beneficiary,
    moderate, generational, mobile, global).

% Communities maintaining ritual form but experiencing degradation of practical knowledge content; they bear the cost of performing empty forms while lacking the adaptive transmission that once conferred survival advantages.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__competence_transmission_reading__base_d1, tradition_retaining_communities, payer,
    organized, generational, constrained, local).

% Researchers documenting the correlation between ritual form and practical content across catastrophe-affected populations, noting divergence in knowledge transmission fidelity.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__competence_transmission_reading__base_d1, anthropological_observers, observer,
    analytical, generational, analytical, global).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Transmits time-sensitive survival knowledge across generations within communities facing environmental catastrophe or displacement.
% TRANSFER_FUNCTION: Moves practical knowledge about seasonal timing, resource allocation, and family crisis protocols from elder knowledge-holders to younger community members through ritual performance.
% ABSENT_VOICES: Knowledge-holders in communities where ritual form persists but practical content has eroded; they would object to the hollowing-out of adaptive transmission but lack authority to restore content.
% DISAPPEARANCE_RATIONALE: If ritual-encoded practical knowledge transmission vanished overnight, catastrophe-affected communities would lose adaptive timing and resource management strategies, leading to increased vulnerability in subsequent crises despite maintaining ritual form.
% FOUNDING_PROBLEM: How to preserve and transmit actionable survival knowledge across generations when written records are destroyed or inaccessible during catastrophic events.
% FOUNDING_PROBLEM_CORROBORATION: Disaster response agencies and indigenous knowledge preservation groups attest that practical transmission remains critical for community resilience, noting cases where ritual form persisted but practical knowledge loss correlated with higher mortality in recurrent crises.
narrative_ontology:disappearance_verdict(catastrophe_memory_survival__competence_transmission_reading__base_d1, world_rearranges).
narrative_ontology:founding_problem_status(catastrophe_memory_survival__competence_transmission_reading__base_d1, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(catastrophe_memory_survival__competence_transmission_reading__base_d1, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(catastrophe_memory_survival__competence_transmission_reading__base_d1, 'none', 1).
narrative_ontology:epsilon_provenance(catastrophe_memory_survival__competence_transmission_reading__base_d1, 0.3, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(catastrophe_memory_survival__competence_transmission_reading__base_d1_tests).
:- end_tests(catastrophe_memory_survival__competence_transmission_reading__base_d1_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is low (0.30) because the constraint primarily coordinates knowledge transfer without significant rent-seeking; suppression is minimal (0.10) as participation relies on cultural valuation rather than coercion; theater ratio is low (0.15) indicating strong alignment between ritual performance and practical knowledge transfer; accessibility collapse is high (0.70) reflecting the difficulty of replacing ritual-encoded knowledge transmission once understood as the primary adaptive channel; resistance is low (0.10) as communities generally value the transmission function. Measurements show stable operation across the interval with minor fluctuations consistent with natural variation in transmission fidelity.
 *
 * PERSPECTIVAL GAP:
 *   From the diaspora community's perspective, the constraint is a vital coordination mechanism that adapts knowledge to new contexts; from the tradition-retaining community's perspective, the same structure imposes the cost of maintaining empty forms while failing to deliver the adaptive transmission that once justified the practice. This structural asymmetry in experience drives divergent classifications despite shared participation in the ritual form.
 *
 * DIRECTIONALITY LOGIC:
 *   Diaspora communities are structural beneficiaries (constraint subsidizes their adaptive capacity in displaced contexts — d near 0.0). Tradition-retaining communities are the primary targets (they bear the cost of maintaining form without regaining practical extraction value — d near 0.7–0.8). The engine derives directionality from beneficiary/victim declarations and exit options: beneficiaries receive low d (damped/negative effective extraction), victims receive high d (amplified positive effective extraction). Anthropological observers sit near symmetric (d ≈ 0.5) as their analytical role incurs neither significant cost nor benefit from the constraint's operation.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint avoids mislabeling coordination as extraction by maintaining a clear instrumental function: practical knowledge transmission delivers measurable adaptive benefits. The low theater ratio confirms that performance aligns with function, and the absence of significant suppression or extraction indicates the mechanism persists due to genuine utility rather than coercive maintenance. Mandatrophy is resolved because the constraint's mandate (knowledge transmission) remains functionally aligned with its operation.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    practical_knowledge_fidelity_measurement,
    'How can the fidelity of practical knowledge transmission through ritual be objectively measured across diverse cultural forms and catastrophe contexts?',
    'Development of cross-culturally valid assessment tools that measure the correlation between ritual performance and adaptive outcomes in controlled disaster simulations or historical case studies.',
    'Without reliable measurement, claims about practical knowledge extraction remain contestable, affecting ε valuation and beneficiary/victim structural assignments.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(practical_knowledge_fidelity_measurement, empirical, 'Measurement challenge for practical knowledge transmission fidelity').

omega_variable(
    beneficiary_victim_structure_stability,
    'Are the beneficiary (diaspora communities) and victim (tradition-retaining communities) structural assignments stable across different catastrophe types and transmission pathways, or do they reverse in specific contexts?',
    'Comparative analysis of post-catastrophe knowledge transmission across displacement scenarios (voluntary migration, forced relocation, enclave formation) to identify conditions under which practical knowledge flow reverses or becomes bidirectional.',
    'If structural assignments reverse in certain contexts, the constraint''s ε and classification would require context-sensitive modeling rather than a stable reading-specific value.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(beneficiary_victim_structure_stability, conceptual, 'Stability of beneficiary/victim structural assignments across catastrophe modalities').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(catastrophe_memory_survival__competence_transmission_reading__base_d1, 0, 50).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(catastrophe_memory_survival__competence_transmission_reading__base_d1_tr_t0, catastrophe_memory_survival__competence_transmission_reading__base_d1, theater_ratio, 0, 0.12).
narrative_ontology:measurement(catastrophe_memory_survival__competence_transmission_reading__base_d1_tr_t10, catastrophe_memory_survival__competence_transmission_reading__base_d1, theater_ratio, 10, 0.13).
narrative_ontology:measurement(catastrophe_memory_survival__competence_transmission_reading__base_d1_tr_t20, catastrophe_memory_survival__competence_transmission_reading__base_d1, theater_ratio, 20, 0.15).
narrative_ontology:measurement(catastrophe_memory_survival__competence_transmission_reading__base_d1_tr_t30, catastrophe_memory_survival__competence_transmission_reading__base_d1, theater_ratio, 30, 0.14).
narrative_ontology:measurement(catastrophe_memory_survival__competence_transmission_reading__base_d1_tr_t40, catastrophe_memory_survival__competence_transmission_reading__base_d1, theater_ratio, 40, 0.16).
narrative_ontology:measurement(catastrophe_memory_survival__competence_transmission_reading__base_d1_tr_t50, catastrophe_memory_survival__competence_transmission_reading__base_d1, theater_ratio, 50, 0.15).

% Extraction over time
narrative_ontology:measurement(catastrophe_memory_survival__competence_transmission_reading__base_d1_be_t0, catastrophe_memory_survival__competence_transmission_reading__base_d1, base_extractiveness, 0, 0.25).
narrative_ontology:measurement(catastrophe_memory_survival__competence_transmission_reading__base_d1_be_t10, catastrophe_memory_survival__competence_transmission_reading__base_d1, base_extractiveness, 10, 0.28).
narrative_ontology:measurement(catastrophe_memory_survival__competence_transmission_reading__base_d1_be_t20, catastrophe_memory_survival__competence_transmission_reading__base_d1, base_extractiveness, 20, 0.3).
narrative_ontology:measurement(catastrophe_memory_survival__competence_transmission_reading__base_d1_be_t30, catastrophe_memory_survival__competence_transmission_reading__base_d1, base_extractiveness, 30, 0.29).
narrative_ontology:measurement(catastrophe_memory_survival__competence_transmission_reading__base_d1_be_t40, catastrophe_memory_survival__competence_transmission_reading__base_d1, base_extractiveness, 40, 0.31).
narrative_ontology:measurement(catastrophe_memory_survival__competence_transmission_reading__base_d1_be_t50, catastrophe_memory_survival__competence_transmission_reading__base_d1, base_extractiveness, 50, 0.3).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(catastrophe_memory_survival__competence_transmission_reading__base_d1, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

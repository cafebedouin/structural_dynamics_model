% ============================================================================
% CONSTRAINT STORY: catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d2
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-25
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d2, []).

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
 *   constraint_id: catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d2
 *   human_readable: Hybrid Encoding of Catastrophe Memory
 *   domain: religious_studies/collective_memory
 *
 * SUMMARY:
 *   This constraint models ritual as operating on dual registers: symbolic
 *   boundary-maintenance and embedded practical knowledge, with survival
 *   depending on both registers. The hybrid_encoding_reading insists that
 *   neither register can be reduced to the other without loss of survival
 *   function. Cost-bearers are hereditary ritual specialists who maintain
 *   both registers at personal cost without direct benefit. Analysts forcing
 *   binary classification are excluded vertices whose absence preserves the
 *   integrated practice. The constraint exhibits rope-like coordination with
 *   low extraction because the dual-register system provides genuine survival
 *   coordination without asymmetric enrichment.
 *
 * KEY AGENTS:
 *   - transmission_communities: Primary beneficiary (organized/constrained) — gains identity continuity and practical preparedness
 *   - hereditary_ritual_specialists: Primary target (moderate/identity_locked) — bears cost of maintaining both registers without benefit
 *   - analytical_anthropologists: Excluded vertex (analytical/analytical) — seeks binary classification that practitioners reject
 *   - cultural_memory_institutions: Analytical observer (institutional/analytical) — studies dual-register operation without cost or benefit
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d2, 0.32).
domain_priors:suppression_score(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d2, 0.18).
domain_priors:theater_ratio(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d2, 0.25).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d2, extractiveness, 0.32).
narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d2, suppression_requirement, 0.18).
narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d2, theater_ratio, 0.25).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d2, accessibility_collapse, 0.72).
narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d2, resistance, 0.22).

% --- Constraint claim ---
narrative_ontology:constraint_claim(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d2, rope).
narrative_ontology:human_readable(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d2, "Hybrid Encoding of Catastrophe Memory").
narrative_ontology:topic_domain(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d2, "religious_studies/collective_memory").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d2, 'f04255be-5f70-426c-bf1c-96962c95749c').
narrative_ontology:cs_kernel_codification('f04255be-5f70-426c-bf1c-96962c95749c', distributed).
narrative_ontology:cs_authority_grounding('f04255be-5f70-426c-bf1c-96962c95749c', practice).
narrative_ontology:cs_reading_relation('f04255be-5f70-426c-bf1c-96962c95749c', catastrophe_memory_survival__symbol_survival_reading, coexists_with).
narrative_ontology:cs_reading_relation('f04255be-5f70-426c-bf1c-96962c95749c', catastrophe_memory_survival__competence_transmission_reading, coexists_with).
narrative_ontology:cs_axiom('f04255be-5f70-426c-bf1c-96962c95749c', foundational, dual_register_necessity_for_survival).
narrative_ontology:cs_axiom_status(dual_register_necessity_for_survival, holdable).
narrative_ontology:cs_axiom_grounding('f04255be-5f70-426c-bf1c-96962c95749c', dual_register_necessity_for_survival, empirically_contingent).
narrative_ontology:cs_created_at('f04255be-5f70-426c-bf1c-96962c95749c', '').
narrative_ontology:cs_kernel_id(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d2, catastrophe_memory_survival).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d2, transmission_communities).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d2, hereditary_ritual_specialists).
narrative_ontology:constraint_vindicates(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d2, dual_register_survival_thesis).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Maintain ritual practices that combine symbolic boundary-marking with embedded practical knowledge for catastrophe survival. Benefit from identity continuity and practical preparedness without theoretical separation of registers.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d2, transmission_communities, beneficiary,
    organized, generational, constrained, regional).

% Bear the full cost of maintaining both symbolic and practical registers through lineage-specific training and performance. Receive no direct benefits; exit would require abandoning inherited role and knowledge system.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d2, hereditary_ritual_specialists, payer,
    moderate, biographical, identity_locked, local).

% Seek to classify ritual as either symbolic or competent transmission, pressuring communities to choose one register. Their exclusion stems from insistence on binary classification where practitioners maintain both.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d2, analytical_anthropologists, excluded,
    analytical, immediate, analytical, global).

% Archive and study ritual practices as cultural heritage. Observe the dual-register operation without direct involvement in transmission or performance costs.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d2, cultural_memory_institutions, observer,
    institutional, generational, analytical, national).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains integrated symbolic and practical knowledge systems for group survival against catastrophic events through ritual performance.
% TRANSFER_FUNCTION: Moves time, effort, and knowledge from hereditary ritual specialists to transmission communities via enforced practice of dual-register rituals.
% ABSENT_VOICES: Analytical anthropologists insisting on binary classification (symbolic vs. competent) are excluded; they would object if present but are kept out by practitioner commitment to maintaining both registers without resolution.
% DISAPPEARANCE_RATIONALE: If the dual-register ritual constraint vanished overnight, transmission communities would lose integrated survival knowledge, hereditary specialists would be relieved of identity-locked performance burdens, and analytical pressure for binary classification would cease — but group catastrophe preparedness would degrade due to separation of registers.
% FOUNDING_PROBLEM: Early human groups needed to preserve both identity-marking symbols and practical survival knowledge (timing, resources, protocols) through successive generations despite catastrophes disrupting linear transmission.
% FOUNDING_PROBLEM_CORROBORATION: Transmission communities attest the problem is live through ongoing practice; cultural memory institutions corroborate via cross-cultural observation of dual-register survival rituals in catastrophe-prone regions. No analyst outside the benefiting parties endorses binary classification as sufficient.
narrative_ontology:disappearance_verdict(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d2, world_rearranges).
narrative_ontology:founding_problem_status(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d2, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d2, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d2, 'none', 1).
narrative_ontology:epsilon_provenance(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d2, 0.32, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d2_tests).
:- end_tests(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d2_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is low (0.32) because the dual-register system coordinates genuine survival benefits for communities; suppression is low (0.18) because persistence relies on identity-locked commitment of specialists rather than coercion. Theater ratio (0.25) reflects some performative elements in boundary-marking, but practical knowledge transmission remains functional. Accessibility collapse is high (0.72) because understanding the dual-register nature makes separating the registers nearly impossible without losing survival value. Resistance is low (0.22) because specialists accept their role as identity-bound, and communities see clear survival value.
 *
 * PERSPECTIVAL GAP:
 *   From the transmission community's position, the arrangement is genuine coordination providing integrated survival knowledge. From the hereditary specialist's position, the same structure operates as identity-locked cost-bearing with no direct benefit. The engine computes this divergence from structural data — beneficiaries get low d → damping of effective extraction; identity-locked targets get high d → amplification despite low base ε.
 *
 * DIRECTIONALITY LOGIC:
 *   Transmission communities are beneficiaries (collect coordinated survival benefits — d near beneficiary end). Hereditary ritual specialists are targets (bear costs of dual-register maintenance, identity-locked exit — d near target end). Analytical anthropologists are excluded, not coordinated or extracted from — their pressure to choose one register is structurally outside the constraint's operation.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint shows no signs of mandatrophy: the dual-register function remains live, specialists continue to bear costs as part of inherited role, and communities retain survival benefits. No atrophied function is maintained theatrically; the practical knowledge register remains functionally necessary for catastrophe survival.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    register_separation_feasibility,
    'Can symbolic boundary-maintenance and embedded practical knowledge be functionally separated in ritual without loss of catastrophe survival value?',
    'Longitudinal study of communities attempting to practice only one register: if survival outcomes degrade when either register is omitted, separation is infeasible.',
    'If separation is infeasible, the hybrid reading''s claim of dual dependence is validated; if feasible, the symbol_survival_reading or competence_transmission_reading may suffice.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(register_separation_feasibility, empirical, 'Whether the two registers are functionally separable for survival outcomes').

omega_variable(
    analyst_pressure_as_extraction,
    'Does analytical pressure for binary classification constitute extractive suppression when practitioners maintain both registers?',
    'Compare specialist burnout rates in high-pressure vs. low-pressure analytical environments controlling for actual performance demands.',
    'If pressure increases burnout without improving outcomes, it functions as extractive suppression; if neutral, it is merely excluded commentary.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(analyst_pressure_as_extraction, conceptual, 'Whether excluded analytical voices create extractive pressure through insistence on binary classification').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d2, 0, 40).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(cata_tr_t0, catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d2, theater_ratio, 0, 0.2).
narrative_ontology:measurement(cata_tr_t10, catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d2, theater_ratio, 10, 0.22).
narrative_ontology:measurement(cata_tr_t20, catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d2, theater_ratio, 20, 0.24).
narrative_ontology:measurement(cata_tr_t30, catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d2, theater_ratio, 30, 0.25).
narrative_ontology:measurement(cata_tr_t40, catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d2, theater_ratio, 40, 0.25).

% Extraction over time
narrative_ontology:measurement(cata_be_t0, catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d2, base_extractiveness, 0, 0.28).
narrative_ontology:measurement(cata_be_t10, catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d2, base_extractiveness, 10, 0.3).
narrative_ontology:measurement(cata_be_t20, catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d2, base_extractiveness, 20, 0.31).
narrative_ontology:measurement(cata_be_t30, catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d2, base_extractiveness, 30, 0.32).
narrative_ontology:measurement(cata_be_t40, catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d2, base_extractiveness, 40, 0.32).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d2, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

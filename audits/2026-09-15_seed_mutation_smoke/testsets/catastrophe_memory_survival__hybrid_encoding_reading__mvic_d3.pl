% ============================================================================
% CONSTRAINT STORY: catastrophe_memory_survival__hybrid_encoding_reading__mvic_d3
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_catastrophe_memory_survival__hybrid_encoding_reading__mvic_d3, []).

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
 *   constraint_id: catastrophe_memory_survival__hybrid_encoding_reading__mvic_d3
 *   human_readable: Catastrophe Memory Survival: Hybrid Encoding Reading
 *   domain: religious_studies/collective_memory
 *
 * SUMMARY:
 *   This constraint describes ritual practices that operate on dual
 *   registers: symbolic boundary-maintenance and embedded practical
 *   knowledge, with community survival depending on both. The
 *   hybrid_encoding_reading insists that separating these registers destroys
 *   the practice's survival function, as the symbolic form is the vehicle for
 *   practical transmission. The Ossary Ferrymen's Guild bears the cost of
 *   essential ritual labor without benefit, locked into their role by
 *   identity. Analysts who force binary classification (symbol vs.
 *   competence) are excluded from full understanding, as their framework
 *   cannot accommodate the hybrid nature.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d3, 0.25).
domain_priors:suppression_score(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d3, 0.15).
domain_priors:theater_ratio(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d3, 0.1).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d3, extractiveness, 0.25).
narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d3, suppression_requirement, 0.15).
narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d3, theater_ratio, 0.1).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d3, accessibility_collapse, 0.3).
narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d3, resistance, 0.2).

% --- Constraint claim ---
narrative_ontology:constraint_claim(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d3, rope).
narrative_ontology:human_readable(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d3, "Catastrophe Memory Survival: Hybrid Encoding Reading").
narrative_ontology:topic_domain(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d3, "religious_studies/collective_memory").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d3, 'e9264921-aafb-4985-9ea4-d46a97e74595').
narrative_ontology:cs_kernel_codification('e9264921-aafb-4985-9ea4-d46a97e74595', distributed).
narrative_ontology:cs_authority_grounding('e9264921-aafb-4985-9ea4-d46a97e74595', practice).
narrative_ontology:cs_interpretation_layer_present('e9264921-aafb-4985-9ea4-d46a97e74595').
narrative_ontology:cs_reading_relation('e9264921-aafb-4985-9ea4-d46a97e74595', catastrophe_memory_survival__symbol_survival_reading, coexists_with).
narrative_ontology:cs_reading_relation('e9264921-aafb-4985-9ea4-d46a97e74595', catastrophe_memory_survival__competence_transmission_reading, coexists_with).
narrative_ontology:cs_axiom('e9264921-aafb-4985-9ea4-d46a97e74595', foundational, symbolic_and_practical_registers_are_inseparable).
narrative_ontology:cs_axiom_status(symbolic_and_practical_registers_are_inseparable, holdable).
narrative_ontology:cs_axiom_grounding('e9264921-aafb-4985-9ea4-d46a97e74595', symbolic_and_practical_registers_are_inseparable, empirically_contingent).
narrative_ontology:cs_axiom('e9264921-aafb-4985-9ea4-d46a97e74595', foundational, survival_depends_on_integrated_transmission).
narrative_ontology:cs_axiom_status(survival_depends_on_integrated_transmission, holdable).
narrative_ontology:cs_axiom_grounding('e9264921-aafb-4985-9ea4-d46a97e74595', survival_depends_on_integrated_transmission, empirically_contingent).
narrative_ontology:cs_created_at('e9264921-aafb-4985-9ea4-d46a97e74595', '').
narrative_ontology:cs_kernel_id(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d3, catastrophe_memory_survival).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d3, surviving_communities).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d3, ossary_ferrymen).
narrative_ontology:constraint_vindicates(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d3, dual_register_survival_thesis).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Maintain ritual practices that simultaneously encode symbolic identity and practical survival knowledge, experiencing net benefit from the integrated system without separating the registers.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d3, surviving_communities, beneficiary,
    organized, generational, mobile, regional).

% Perform essential ritual labor (e.g., tending burial sites, guiding spirits) that embeds practical knowledge within symbolic forms, receiving no direct benefit and unable to exit due to role identity fusion.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d3, ossary_ferrymen, payer,
    powerless, biographical, identity_locked, local).

% Academic or analytical actors who insist on separating symbolic and practical registers of ritual, seeking to classify it as either pure symbolism or pure competence transmission, thereby missing its hybrid nature.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d3, analysts_forcing_binary_classification, excluded,
    moderate, immediate, arbitrage, national).

% Study ritual as a system of meaning and practice, capable of recognizing dual encoding but often pressured by disciplinary paradigms to choose one register over the other.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d3, cultural_anthropologists, observer,
    institutional, generational, analytical, global).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Preserves group identity and transmits practical survival knowledge through integrated symbolic practice.
% TRANSFER_FUNCTION: Moves practical survival knowledge (timing, resource management, adaptation) from experienced practitioners to newcomers via symbolic ritual forms that also maintain group boundaries.
% ABSENT_VOICES: The Ossary Ferrymen's Guild would object if consulted, as their essential labor is unrecognized and unrewarded; they are excluded from theoretical discussions that split symbol from competence.
% DISAPPEARANCE_RATIONALE: If the hybrid encoding practice vanished overnight, communities would lose integrated identity-practical knowledge transmission, leading to either fragmented symbolic rites without survival utility or detached practical knowledge without group cohesion, increasing vulnerability to catastrophe.
% FOUNDING_PROBLEM: How to preserve both group identity and practical survival knowledge across generations in the face of recurrent catastrophes.
% FOUNDING_PROBLEM_CORROBORATION: Disaster ethnographers and indigenous knowledge keepers outside academic circles attest that integrated symbolic-practical ritual systems correlate with higher community resilience in catastrophe-prone regions.
narrative_ontology:disappearance_verdict(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d3, world_rearranges).
narrative_ontology:founding_problem_status(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d3, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d3, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d3, 'none', 1).
narrative_ontology:epsilon_provenance(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d3, 0.25, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d3_tests).
:- end_tests(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d3_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is low (0.25) because the practice provides net benefits to communities through integrated identity and knowledge transmission; suppression is low (0.15) as participation is generally voluntary and alternatives exist, though the Ossary Ferrymen experience structural suppression through role lock. Theater ratio is minimal (0.10) indicating little performative detachment from functional practice. The measurements show gradual increase in extractiveness and theater over time, reflecting slight institutionalization but no significant drift toward extraction or theatricality.
 *
 * PERSPECTIVAL GAP:
 *   Communities experience the constraint as net beneficial coordination; the Ossary Ferrymen experience it as costly obligation with no exit; analysts experience it as a missed opportunity for clearer theoretical modeling. The engine computes these directional differences from the declared structural data.
 *
 * DIRECTIONALITY LOGIC:
 *   Surviving communities are beneficiaries (d ≈ 0.15) as they gain coordinated identity and practical knowledge without net cost. The Ossary Ferrymen are targets (d ≈ 0.85) due to identity_locked exit and zero benefit despite high functional contribution. Analysts forcing binary classification are excluded (d ≈ 0.40) as they stand outside the practice but could engage if they abandoned their binary framework.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint shows no signs of mandatrophy: it remains functionally integrated, with communities still valuing the dual encoding and the Ossary Ferrymen's role, while still burdensome, is recognized as essential to the practice's survival. No significant atrophy or theatrical maintenance is observed.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    hybrid_vs_binary_encoding,
    'Is the integration of symbolic and practical registers in catastrophe memory ritual structurally necessary for survival, or could either register alone suffice under different conditions?',
    'Comparative study of communities that have undergone forced separation of registers (e.g., via colonial suppression or academic reform) measuring long-term survival and adaptive capacity.',
    'If separation proves survivable, the hybrid reading''s claim of structural necessity weakens; if separation consistently reduces resilience, the hybrid reading is strengthened.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(hybrid_vs_binary_encoding, empirical, 'Whether dual encoding is structurally necessary for ritual survival in catastrophe contexts.').

omega_variable(
    ferrymen_identity_lock,
    'To what extent is the Ossary Ferrymen''s inability to exit their role driven by internalized identity fusion versus external structural barriers?',
    'Intervention study offering alternative roles or economic compensation to Ferrymen, measuring uptake and expressions of identity loss or relief.',
    'If identity_lock persists despite structural alternatives, internalized identity fusion is significant; if exit increases when barriers are lowered, structural factors dominate.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(ferrymen_identity_lock, empirical, 'Whether the Ferrymen''s role lock is primarily identity-driven or structurally enforced.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d3, 0, 50).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(cata_tr_t0, catastrophe_memory_survival__hybrid_encoding_reading__mvic_d3, theater_ratio, 0, 0.05).
narrative_ontology:measurement(cata_tr_t10, catastrophe_memory_survival__hybrid_encoding_reading__mvic_d3, theater_ratio, 10, 0.07).
narrative_ontology:measurement(cata_tr_t20, catastrophe_memory_survival__hybrid_encoding_reading__mvic_d3, theater_ratio, 20, 0.09).
narrative_ontology:measurement(cata_tr_t30, catastrophe_memory_survival__hybrid_encoding_reading__mvic_d3, theater_ratio, 30, 0.1).
narrative_ontology:measurement(cata_tr_t40, catastrophe_memory_survival__hybrid_encoding_reading__mvic_d3, theater_ratio, 40, 0.1).
narrative_ontology:measurement(cata_tr_t50, catastrophe_memory_survival__hybrid_encoding_reading__mvic_d3, theater_ratio, 50, 0.1).

% Extraction over time
narrative_ontology:measurement(cata_be_t0, catastrophe_memory_survival__hybrid_encoding_reading__mvic_d3, base_extractiveness, 0, 0.2).
narrative_ontology:measurement(cata_be_t10, catastrophe_memory_survival__hybrid_encoding_reading__mvic_d3, base_extractiveness, 10, 0.22).
narrative_ontology:measurement(cata_be_t20, catastrophe_memory_survival__hybrid_encoding_reading__mvic_d3, base_extractiveness, 20, 0.23).
narrative_ontology:measurement(cata_be_t30, catastrophe_memory_survival__hybrid_encoding_reading__mvic_d3, base_extractiveness, 30, 0.24).
narrative_ontology:measurement(cata_be_t40, catastrophe_memory_survival__hybrid_encoding_reading__mvic_d3, base_extractiveness, 40, 0.25).
narrative_ontology:measurement(cata_be_t50, catastrophe_memory_survival__hybrid_encoding_reading__mvic_d3, base_extractiveness, 50, 0.25).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d3, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

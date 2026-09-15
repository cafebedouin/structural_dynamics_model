% ============================================================================
% CONSTRAINT STORY: catastrophe_memory_survival__hybrid_encoding_reading__base_d1
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_catastrophe_memory_survival__hybrid_encoding_reading__base_d1, []).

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
    narrative_ontology:suppression_profile/2,
    constraint_indexing:constraint_classification/3,
    narrative_ontology:constraint_stakeholder/7,
    narrative_ontology:disappearance_verdict/2,
    narrative_ontology:founding_problem_status/2,
    domain_priors:emerges_naturally/1,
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
 *   constraint_id: catastrophe_memory_survival__hybrid_encoding_reading__base_d1
 *   human_readable: Hybrid Encoding of Catastrophe Memory in Ritual for Catastrophe Survival
 *   domain: religious_studies/collective_memory/ritual_practice
 *
 * SUMMARY:
 *   Ritual operates on dual registers: symbolic boundary-maintenance AND
 *   embedded practical knowledge, with survival depending on both. This
 *   constraint represents the hybrid_encoding_reading of the
 *   catastrophe_memory_survival kernel, where the integrated practice itself
 *   is the constraint. Communities maintaining both registers benefit from
 *   the coordination of identity and knowledge transmission, while analysts
 *   forcing binary classification are excluded because their theoretical
 *   framework disrupts the lived practice. The low extractiveness reflects
 *   the near-zero cost of maintaining the integrated practice when survival
 *   depends on it; suppression is low because alternatives (e.g., separating
 *   symbol from competence) are not actively suppressed but simply fail to
 *   support survival. The constraint is claimed as a Mountain because it
 *   describes a structural feature of adaptive human cognition in
 *   catastrophe-prone environments, not a constructed arrangement.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(catastrophe_memory_survival__hybrid_encoding_reading__base_d1, 0.1).
domain_priors:suppression_score(catastrophe_memory_survival__hybrid_encoding_reading__base_d1, 0.2).
domain_priors:theater_ratio(catastrophe_memory_survival__hybrid_encoding_reading__base_d1, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__base_d1, extractiveness, 0.1).
narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__base_d1, suppression_requirement, 0.2).
narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__base_d1, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__base_d1, accessibility_collapse, 0.3).
narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__base_d1, resistance, 0.15).

% --- Constraint claim ---
narrative_ontology:constraint_claim(catastrophe_memory_survival__hybrid_encoding_reading__base_d1, mountain).
narrative_ontology:human_readable(catastrophe_memory_survival__hybrid_encoding_reading__base_d1, "Hybrid Encoding of Catastrophe Memory in Ritual for Catastrophe Survival").
narrative_ontology:topic_domain(catastrophe_memory_survival__hybrid_encoding_reading__base_d1, "religious_studies/collective_memory/ritual_practice").

domain_priors:emerges_naturally(catastrophe_memory_survival__hybrid_encoding_reading__base_d1).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(catastrophe_memory_survival__hybrid_encoding_reading__base_d1, 'd4d714b5-9a33-49d7-b7d0-99a9be01a661').
narrative_ontology:cs_kernel_codification('d4d714b5-9a33-49d7-b7d0-99a9be01a661', distributed).
narrative_ontology:cs_authority_grounding('d4d714b5-9a33-49d7-b7d0-99a9be01a661', practice).
narrative_ontology:cs_reading_relation('d4d714b5-9a33-49d7-b7d0-99a9be01a661', catastrophe_memory_survival__symbol_survival_reading__base_d1, coexists_with).
narrative_ontology:cs_reading_relation('d4d714b5-9a33-49d7-b7d0-99a9be01a661', catastrophe_memory_survival__competence_transmission_reading__base_d1, coexists_with).
narrative_ontology:cs_axiom('d4d714b5-9a33-49d7-b7d0-99a9be01a661', foundational, symbolic_and_practical_knowledge_are_inseparable_in_adaptive_ritual).
narrative_ontology:cs_axiom_status(symbolic_and_practical_knowledge_are_inseparable_in_adaptive_ritual, holdable).
narrative_ontology:cs_axiom_grounding('d4d714b5-9a33-49d7-b7d0-99a9be01a661', symbolic_and_practical_knowledge_are_inseparable_in_adaptive_ritual, empirically_contingent).
narrative_ontology:cs_created_at('d4d714b5-9a33-49d7-b7d0-99a9be01a661', '').
narrative_ontology:cs_kernel_id(catastrophe_memory_survival__hybrid_encoding_reading__base_d1, catastrophe_memory_survival).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(catastrophe_memory_survival__hybrid_encoding_reading__base_d1, surviving_communities_maintaining_dual_registers).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Maintain ritual practices that encode both symbolic identity and practical survival knowledge (e.g., seasonal timing, resource locations, kinship protocols), with survival depending on the integration of both registers; they experience the constraint as a coordinated benefit without theoretical resolution of the duality.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__hybrid_encoding_reading__base_d1, surviving_communities_maintaining_dual_registers, beneficiary,
    organized, generational, mobile, regional).

% Attempt to classify ritual as either purely symbolic or purely instrumental, advocating for theoretical purity that would separate the registers; they are excluded from the constraint's beneficiary set because their analytical frame disrupts the integrated practice.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__hybrid_encoding_reading__base_d1, analysts_forcing_binary_classification, excluded,
    moderate, biographical, constrained, regional).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Coordinates the transmission of both symbolic identity and practical survival knowledge through integrated ritual practice, ensuring communities retain adaptive capacity across generations without theoretical separation of the registers.
% TRANSFER_FUNCTION: Moves symbolic meaning and embedded practical knowledge from experienced practitioners to novices through participatory ritual performance, with survival depending on the inseparability of the two registers.
% ABSENT_VOICES: Analysts insisting on binary classification (symbolic vs. instrumental) would object if present; they are excluded from practice communities because their framework cannot accommodate the dual-register reality of living tradition.
% DISAPPEARANCE_RATIONALE: If the constraint vanished overnight, communities would lose the integrated mechanism for transmitting both identity and practical survival knowledge, leading to fragmentation of symbolic practice from applied knowledge and reduced adaptive capacity in catastrophe-prone environments.
% FOUNDING_PROBLEM: Early human communities faced recurrent catastrophes requiring both symbolic cohesion for group maintenance and practical knowledge for survival; ritual evolved as an integrated system encoding both registers without theoretical separation.
% FOUNDING_PROBLEM_CORROBORATION: Anthropologists studying disaster-resilient Indigenous traditions (e.g., Pacific Islander tsunami lore, Andean agricultural calendars) attest that the founding problem remains live and that successful survival strategies depend on ritual's dual-register encoding.
narrative_ontology:disappearance_verdict(catastrophe_memory_survival__hybrid_encoding_reading__base_d1, world_rearranges).
narrative_ontology:founding_problem_status(catastrophe_memory_survival__hybrid_encoding_reading__base_d1, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(catastrophe_memory_survival__hybrid_encoding_reading__base_d1, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(catastrophe_memory_survival__hybrid_encoding_reading__base_d1, 'none', 1).
narrative_ontology:epsilon_provenance(catastrophe_memory_survival__hybrid_encoding_reading__base_d1, 0.1, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(catastrophe_memory_survival__hybrid_encoding_reading__base_d1_tests).

% OQ-194: diagnostic probe, NOT a gate. Failure here means the authored
% mountain claim diverges from the story's computed metrics (claim != actual
% is the DR core) -- contested/extractive territory, not a regression. Bars
% (E=<0.25, S=<0.05, AC>=0.85, R=<0.15) are hardcoded; recalibration -> OQ-48.
test(mountain_threshold_validation) :-
    config:param(extractiveness_metric_name, ExtMetricName),
    narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__base_d1, ExtMetricName, E),
    domain_priors:suppression_score(catastrophe_memory_survival__hybrid_encoding_reading__base_d1, S),
    E =< 0.25,
    S =< 0.05.

test(nl_profile_validation) :-
    domain_priors:emerges_naturally(catastrophe_memory_survival__hybrid_encoding_reading__base_d1),
    narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__base_d1, accessibility_collapse, AC),
    narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__base_d1, resistance, R),
    AC >= 0.85,
    R =< 0.15.

:- end_tests(catastrophe_memory_survival__hybrid_encoding_reading__base_d1_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is very low (0.10) because the constraint does not extract from its beneficiaries; instead, it enables survival through coordinated transmission of both symbolic and practical knowledge. Suppression is low (0.20) because there is no active enforcement to maintain the dual-register form — communities abandon it when it fails to serve survival, not because of coercion. Theater ratio is moderate (0.45) because some ritual performance may become detached from practical application over time, but the core constraint remains functional when survival depends on integration. Accessibility collapse is moderate (0.30) because while separating the registers is theoretically possible, such alternatives collapse in practice when survival depends on the integrated form. Resistance is low (0.15) because the constraint faces little opposition — its persistence is due to utility, not enforcement.
 *
 * PERSPECTIVAL GAP:
 *   Beneficiaries experience the constraint as a seamless coordination function that enables survival; excluded analysts experience it as a barrier to their theoretical purity. The engine computes this divergence from the structural data: beneficiaries have low directionality (subsidy) from the constraint, while excluded agents have a structural relationship that prevents them from accessing the beneficiary set without abandoning their framework.
 *
 * DIRECTIONALITY LOGIC:
 *   Surviving communities maintaining dual registers are beneficiaries (d near 0.0): the constraint subsidizes their survival by encoding both identity and practical knowledge in a single adaptive system. Analysts forcing binary classification are excluded rather than victims: they do not bear costs from the constraint but are unable to participate in the beneficiary set because their analytical frame requires theoretical separation that undermines the integrated practice. Their exclusion is not coercive but epistemic — they self-exclude when confronted with practices that resist binary classification.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint does not suffer from mandatrophy because its function — integrating symbolic and practical knowledge for survival — remains live and useful. There is no gap between mandate and function; the constraint persists because it works, not because of inertia. The beneficiary set actively maintains the practice because it serves survival, not because of theatrical performance.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    dual_register_inseparability,
    'Is the integration of symbolic and practical knowledge in ritual structurally inseparable for survival, or can the registers be separated without loss of adaptive capacity?',
    'Comparative study of disaster response in communities that maintain integrated ritual versus those that have symbolically or practically purified their practices; measure survival outcomes and knowledge retention across generations.',
    'If separable, the constraint''s claimed low extractiveness may need re-evaluation as separation could reduce coordination costs; if inseparable, the hybrid encoding is a structural feature of adaptive tradition.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(dual_register_inseparability, empirical, 'Whether symbolic and practical knowledge in ritual can be separated without functional loss.').

omega_variable(
    analyst_exclusion_mechanism,
    'Is the exclusion of analysts forcing binary classification due to active suppression of their views, or does it arise from the incompatibility of their framework with lived practice?',
    'Ethnographic study of analyst engagement with living ritual traditions: document whether exclusion is enforced (e.g., barred from participation) or arises from analysts'' inability to reconcile their binary framework with integrated practice.',
    'If suppression is active, the constraint may have higher effective suppression than measured; if exclusion arises from framework incompatibility, the low suppression score is structurally accurate.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(analyst_exclusion_mechanism, empirical, 'Whether analyst exclusion stems from suppression or epistemic incompatibility.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(catastrophe_memory_survival__hybrid_encoding_reading__base_d1, 0, 100).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(cata_tr_t0, catastrophe_memory_survival__hybrid_encoding_reading__base_d1, theater_ratio, 0, 0.2).
narrative_ontology:measurement(cata_tr_t25, catastrophe_memory_survival__hybrid_encoding_reading__base_d1, theater_ratio, 25, 0.3).
narrative_ontology:measurement(cata_tr_t50, catastrophe_memory_survival__hybrid_encoding_reading__base_d1, theater_ratio, 50, 0.4).
narrative_ontology:measurement(cata_tr_t75, catastrophe_memory_survival__hybrid_encoding_reading__base_d1, theater_ratio, 75, 0.45).
narrative_ontology:measurement(cata_tr_t100, catastrophe_memory_survival__hybrid_encoding_reading__base_d1, theater_ratio, 100, 0.45).

% Extraction over time
narrative_ontology:measurement(cata_be_t0, catastrophe_memory_survival__hybrid_encoding_reading__base_d1, base_extractiveness, 0, 0.05).
narrative_ontology:measurement(cata_be_t25, catastrophe_memory_survival__hybrid_encoding_reading__base_d1, base_extractiveness, 25, 0.07).
narrative_ontology:measurement(cata_be_t50, catastrophe_memory_survival__hybrid_encoding_reading__base_d1, base_extractiveness, 50, 0.08).
narrative_ontology:measurement(cata_be_t75, catastrophe_memory_survival__hybrid_encoding_reading__base_d1, base_extractiveness, 75, 0.09).
narrative_ontology:measurement(cata_be_t100, catastrophe_memory_survival__hybrid_encoding_reading__base_d1, base_extractiveness, 100, 0.1).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(catastrophe_memory_survival__hybrid_encoding_reading__base_d1, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

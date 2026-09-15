% ============================================================================
% CONSTRAINT STORY: catastrophe_memory_survival__competence_transmission_reading__msun_d2
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_catastrophe_memory_survival__competence_transmission_reading__msun_d2, []).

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
 *   constraint_id: catastrophe_memory_survival__competence_transmission_reading__msun_d2
 *   human_readable: Competence Transmission Reading of Catastrophe Memory Survival
 *   domain: social/religious_studies/collective_memory
 *
 * SUMMARY:
 *   This constraint story models the competence transmission reading of
 *   catastrophe memory survival, where ritual functions as a mechanism for
 *   encoding and transmitting practical survival knowledge (timing, resource
 *   management, family protocols, adaptation strategies) across generations.
 *   The arrangement carries an explicit sunset clause terminating on 31
 *   December 2031 unless renewed. Diaspora communities benefit by gaining
 *   adaptive capacity through access to this knowledge, while
 *   tradition-holding communities bear the cost of maintaining ritual forms
 *   that may no longer convey practical content due to identity-locked
 *   commitment to the form itself. The claimed type is Rope, reflecting the
 *   genuine coordination function in knowledge transmission, though metrics
 *   show moderate extractiveness due to asymmetric benefits and costs between
 *   beneficiary and victim groups.
 *
 * KEY AGENTS:
 *   - diaspora_communities: Primary beneficiary (organized/mobile) — gains adaptive capacity from practical knowledge transmission
 *   - tradition_holding_communities: Primary target (organized/identity_locked) — bears cost of maintaining form without practical content
 *   - cultural_anthropologists: Analytical observer (institutional/analytical) — studies transmission mechanics
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(catastrophe_memory_survival__competence_transmission_reading__msun_d2, 0.45).
domain_priors:suppression_score(catastrophe_memory_survival__competence_transmission_reading__msun_d2, 0.3).
domain_priors:theater_ratio(catastrophe_memory_survival__competence_transmission_reading__msun_d2, 0.25).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(catastrophe_memory_survival__competence_transmission_reading__msun_d2, extractiveness, 0.45).
narrative_ontology:constraint_metric(catastrophe_memory_survival__competence_transmission_reading__msun_d2, suppression_requirement, 0.3).
narrative_ontology:constraint_metric(catastrophe_memory_survival__competence_transmission_reading__msun_d2, theater_ratio, 0.25).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(catastrophe_memory_survival__competence_transmission_reading__msun_d2, accessibility_collapse, 0.4).
narrative_ontology:constraint_metric(catastrophe_memory_survival__competence_transmission_reading__msun_d2, resistance, 0.35).

% --- Constraint claim ---
narrative_ontology:constraint_claim(catastrophe_memory_survival__competence_transmission_reading__msun_d2, rope).
narrative_ontology:human_readable(catastrophe_memory_survival__competence_transmission_reading__msun_d2, "Competence Transmission Reading of Catastrophe Memory Survival").
narrative_ontology:topic_domain(catastrophe_memory_survival__competence_transmission_reading__msun_d2, "social/religious_studies/collective_memory").

narrative_ontology:has_sunset_clause(catastrophe_memory_survival__competence_transmission_reading__msun_d2).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(catastrophe_memory_survival__competence_transmission_reading__msun_d2, 'c353e979-4196-4037-8ced-eb07fb0da2b4').
narrative_ontology:cs_kernel_codification('c353e979-4196-4037-8ced-eb07fb0da2b4', distributed).
narrative_ontology:cs_authority_grounding('c353e979-4196-4037-8ced-eb07fb0da2b4', practice).
narrative_ontology:cs_interpretation_layer_present('c353e979-4196-4037-8ced-eb07fb0da2b4').
narrative_ontology:cs_reading_relation('c353e979-4196-4037-8ced-eb07fb0da2b4', catastrophe_memory_survival__symbol_survival_reading__msun_d2, coexists_with).
narrative_ontology:cs_reading_relation('c353e979-4196-4037-8ced-eb07fb0da2b4', catastrophe_memory_survival__hybrid_encoding_reading__msun_d2, influences).
narrative_ontology:cs_axiom('c353e979-4196-4037-8ced-eb07fb0da2b4', foundational, practical_knowledge_is_primary_survival_value).
narrative_ontology:cs_axiom_status(practical_knowledge_is_primary_survival_value, holdable).
narrative_ontology:cs_axiom_grounding('c353e979-4196-4037-8ced-eb07fb0da2b4', practical_knowledge_is_primary_survival_value, empirically_contingent).
narrative_ontology:cs_axiom('c353e979-4196-4037-8ced-eb07fb0da2b4', secondary, ritual_form_must_encode_functional_content).
narrative_ontology:cs_axiom_status(ritual_form_must_encode_functional_content, holdable).
narrative_ontology:cs_axiom_grounding('c353e979-4196-4037-8ced-eb07fb0da2b4', ritual_form_must_encode_functional_content, empirically_contingent).
narrative_ontology:cs_created_at('c353e979-4196-4037-8ced-eb07fb0da2b4', '').
narrative_ontology:cs_kernel_id(catastrophe_memory_survival__competence_transmission_reading__msun_d2, catastrophe_memory_survival).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(catastrophe_memory_survival__competence_transmission_reading__msun_d2, diaspora_communities).
narrative_ontology:constraint_victim(catastrophe_memory_survival__competence_transmission_reading__msun_d2, tradition_holding_communities).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Diaspora communities that have migrated from catastrophe-prone regions use ritual to transmit practical survival knowledge (timing of seasonal migrations, resource management during scarcity, family protocols for cohesion, adaptation strategies) to younger generations. This knowledge enhances their adaptive capacity in new environments. They benefit from the constraint by gaining practical know-how without having to rediscover it through individual trial and error.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__competence_transmission_reading__msun_d2, diaspora_communities, beneficiary,
    organized, generational, mobile, global).

% Communities that remain in the original catastrophe-prone regions maintain ritual forms but may lose the practical knowledge embedded within them due to changing conditions, interrupted transmission, or symbolic drift. They bear the cost of performing rituals that no longer convey functional survival knowledge, yet they continue the practice due to identity fusion with the ritual form, making exit unthinkable even when the practical content has eroded.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__competence_transmission_reading__msun_d2, tradition_holding_communities, payer,
    organized, generational, identity_locked, regional).

% Researchers who study the ritual to document both its symbolic and practical dimensions. They do not collect from or pay into the constraint but analyze its transmission mechanisms and effectiveness in encoding survival knowledge.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__competence_transmission_reading__msun_d2, cultural_anthropologists, observer,
    institutional, generational, analytical, global).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Coordinates the transmission of practical survival knowledge across generations within communities facing environmental catastrophe risks.
% TRANSFER_FUNCTION: Moves practical survival knowledge (timing, resource management, family protocols, adaptation strategies) from elder knowledge-holders to younger community members through ritual performance and repetition.
% ABSENT_VOICES: Younger generations within tradition-holding communities who might question the relevance of ritual forms when practical knowledge has diverged from current conditions, but are socialized to defer to elder authority and not voice dissent.
% DISAPPEARANCE_RATIONALE: If the ritual constraint vanished overnight, tradition-holding communities would lose a coordinated mechanism for transmitting practical survival knowledge, leading to increased vulnerability during catastrophes as each generation would need to rediscover survival strategies individually. Diaspora communities would lose a key adaptive tool for maintaining cohesion and environmental competence in new settings.
% FOUNDING_PROBLEM: How to ensure that practical survival knowledge for coping with recurrent environmental catastrophes is reliably transmitted across generations despite high mortality events disrupting ordinary teaching channels.
% FOUNDING_PROBLEM_CORROBORATION: Disaster response agencies and humanitarian organizations attest that communities with strong traditional knowledge systems show higher resilience during catastrophes, corroborating the founding problem's live status from outside the benefiting diaspora communities.
narrative_ontology:disappearance_verdict(catastrophe_memory_survival__competence_transmission_reading__msun_d2, world_rearranges).
narrative_ontology:founding_problem_status(catastrophe_memory_survival__competence_transmission_reading__msun_d2, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(catastrophe_memory_survival__competence_transmission_reading__msun_d2, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(catastrophe_memory_survival__competence_transmission_reading__msun_d2, 'none', 1).
narrative_ontology:epsilon_provenance(catastrophe_memory_survival__competence_transmission_reading__msun_d2, 0.45, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(catastrophe_memory_survival__competence_transmission_reading__msun_d2_tests).
:- end_tests(catastrophe_memory_survival__competence_transmission_reading__msun_d2_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.45 at interval end) because while the constraint successfully transmits practical knowledge to diaspora communities, tradition-holding communities experience a mismatch between ritual form and functional content, imposing a cost of continued practice without full benefit. Suppression is low (0.3) as participation is generally voluntary within communities, though social pressure maintains adherence. Theater ratio is low (0.25) indicating most activity is functional knowledge transmission rather than performative maintenance. The measurement series show theater ratio peaking mid-interval then slightly declining, and extractiveness rising then slightly decreasing, reflecting fluctuations in knowledge transmission fidelity over time.
 *
 * PERSPECTIVAL GAP:
 *   From the diaspora community's perspective, the ritual is a valuable coordination tool that enhances adaptive capacity. From the tradition-holding community's perspective, the same structure operates as a costly maintenance of form that may no longer serve its original survival function, leading to different experienced types despite the same structural constraint.
 *
 * DIRECTIONALITY LOGIC:
 *   Diaspora communities are structural beneficiaries: they collect practical survival knowledge without bearing the transmission cost (d near beneficiary end). Tradition-holding communities are structural targets: they bear the cost of maintaining ritual forms that may have lost practical knowledge, yet remain identity-locked to the practice (d near target end). Cultural anthropologists are neutral observers with analytical exit, neither collecting nor paying.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint is not mandatrous because it carries an explicit sunset clause (expiring 31 December 2031) and its justification is transitional — the practical knowledge it transmits remains relevant for adaptation to ongoing catastrophe risks. The arrangement persists due to its coordination function in knowledge transmission, not inertial maintenance.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    practical_knowledge_fidelity,
    'What proportion of the practical survival knowledge originally encoded in the ritual remains accurately transmitted in contemporary practice?',
    'Intergenerational knowledge testing: compare elder knowledge-holders'' practical survival skills with those of younger ritual practitioners to measure transmission fidelity decay.',
    'Low fidelity would support the view that the constraint operates more as symbolic tradition than practical knowledge transmission, increasing effective extraction for tradition-holding communities. High fidelity would confirm its coordination function in survival knowledge transfer.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(practical_knowledge_fidelity, empirical, 'Fidelity of practical survival knowledge transmission across generations').

omega_variable(
    identity_lock_vs_practical_utility,
    'Is the persistence of ritual in tradition-holding communities driven more by identity fusion with the form or by residual practical utility?',
    'Longitudinal studies measuring community survival outcomes during catastrophes correlated with ritual participation and practical knowledge assessments, controlling for identity strength.',
    'If identity lock dominates, the constraint trends toward Snare as extraction increases without proportional benefit. If practical utility remains significant, it sustains the Rope classification through ongoing coordination benefits.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(identity_lock_vs_practical_utility, empirical, 'Driver of ritual persistence: identity fusion vs. practical utility').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(catastrophe_memory_survival__competence_transmission_reading__msun_d2, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(cata_tr_t0, catastrophe_memory_survival__competence_transmission_reading__msun_d2, theater_ratio, 0, 0.1).
narrative_ontology:measurement(cata_tr_t6, catastrophe_memory_survival__competence_transmission_reading__msun_d2, theater_ratio, 6, 0.15).
narrative_ontology:measurement(cata_tr_t12, catastrophe_memory_survival__competence_transmission_reading__msun_d2, theater_ratio, 12, 0.2).
narrative_ontology:measurement(cata_tr_t18, catastrophe_memory_survival__competence_transmission_reading__msun_d2, theater_ratio, 18, 0.25).
narrative_ontology:measurement(cata_tr_t24, catastrophe_memory_survival__competence_transmission_reading__msun_d2, theater_ratio, 24, 0.27).
narrative_ontology:measurement(cata_tr_t30, catastrophe_memory_survival__competence_transmission_reading__msun_d2, theater_ratio, 30, 0.25).

% Extraction over time
narrative_ontology:measurement(cata_be_t0, catastrophe_memory_survival__competence_transmission_reading__msun_d2, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(cata_be_t6, catastrophe_memory_survival__competence_transmission_reading__msun_d2, base_extractiveness, 6, 0.35).
narrative_ontology:measurement(cata_be_t12, catastrophe_memory_survival__competence_transmission_reading__msun_d2, base_extractiveness, 12, 0.4).
narrative_ontology:measurement(cata_be_t18, catastrophe_memory_survival__competence_transmission_reading__msun_d2, base_extractiveness, 18, 0.45).
narrative_ontology:measurement(cata_be_t24, catastrophe_memory_survival__competence_transmission_reading__msun_d2, base_extractiveness, 24, 0.47).
narrative_ontology:measurement(cata_be_t30, catastrophe_memory_survival__competence_transmission_reading__msun_d2, base_extractiveness, 30, 0.45).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(catastrophe_memory_survival__competence_transmission_reading__msun_d2, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

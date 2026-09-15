% ============================================================================
% CONSTRAINT STORY: catastrophe_memory_survival__hybrid_encoding_reading__msun_d2
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_catastrophe_memory_survival__hybrid_encoding_reading__msun_d2, []).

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
 *   constraint_id: catastrophe_memory_survival__hybrid_encoding_reading__msun_d2
 *   human_readable: Catastrophe Memory Survival — Hybrid Encoding Reading
 *   domain: social/cultural
 *
 * SUMMARY:
 *   Ritual operates on dual registers: symbolic boundary-maintenance AND
 *   embedded practical knowledge, with survival depending on both. This
 *   constraint represents the hybrid_encoding_reading of the
 *   catastrophe_memory_survival kernel, where the arrangement's survival
 *   value comes from maintaining both registers without theoretical
 *   resolution. The claimed type is rope because the constraint solves a
 *   genuine collective-action problem (preserving integrated knowledge for
 *   catastrophe survival) with minimal coercive overhead; participants are
 *   net beneficiaries. The low extractiveness (0.18) reflects that no party
 *   extracts significant value from the arrangement — it sustains itself
 *   through co-encoding rather than transfer. The victim set is analysts
 *   forcing binary classification, who are excluded rather than harmed, as
 *   their framework cannot accommodate the hybrid encoding.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(catastrophe_memory_survival__hybrid_encoding_reading__msun_d2, 0.18).
domain_priors:suppression_score(catastrophe_memory_survival__hybrid_encoding_reading__msun_d2, 0.22).
domain_priors:theater_ratio(catastrophe_memory_survival__hybrid_encoding_reading__msun_d2, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__msun_d2, extractiveness, 0.18).
narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__msun_d2, suppression_requirement, 0.22).
narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__msun_d2, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__msun_d2, accessibility_collapse, 0.75).
narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__msun_d2, resistance, 0.1).

% --- Constraint claim ---
narrative_ontology:constraint_claim(catastrophe_memory_survival__hybrid_encoding_reading__msun_d2, rope).
narrative_ontology:human_readable(catastrophe_memory_survival__hybrid_encoding_reading__msun_d2, "Catastrophe Memory Survival — Hybrid Encoding Reading").
narrative_ontology:topic_domain(catastrophe_memory_survival__hybrid_encoding_reading__msun_d2, "social/cultural").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(catastrophe_memory_survival__hybrid_encoding_reading__msun_d2, '6ee47f02-76e1-4113-b5cb-d999b6a6f853').
narrative_ontology:cs_kernel_codification('6ee47f02-76e1-4113-b5cb-d999b6a6f853', distributed).
narrative_ontology:cs_authority_grounding('6ee47f02-76e1-4113-b5cb-d999b6a6f853', practice).
narrative_ontology:cs_interpretation_layer_present('6ee47f02-76e1-4113-b5cb-d999b6a6f853').
narrative_ontology:cs_reading_relation('6ee47f02-76e1-4113-b5cb-d999b6a6f853', catastrophe_memory_survival__symbol_survival_reading, coexists_with).
narrative_ontology:cs_reading_relation('6ee47f02-76e1-4113-b5cb-d999b6a6f853', catastrophe_memory_survival__competence_transmission_reading, coexists_with).
narrative_ontology:cs_axiom('6ee47f02-76e1-4113-b5cb-d999b6a6f853', foundational, dual_register_necessity_for_survival).
narrative_ontology:cs_axiom_status(dual_register_necessity_for_survival, holdable).
narrative_ontology:cs_axiom_grounding('6ee47f02-76e1-4113-b5cb-d999b6a6f853', dual_register_necessity_for_survival, empirically_contingent).
narrative_ontology:cs_created_at('6ee47f02-76e1-4113-b5cb-d999b6a6f853', '').
narrative_ontology:cs_kernel_id(catastrophe_memory_survival__hybrid_encoding_reading__msun_d2, catastrophe_memory_survival).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(catastrophe_memory_survival__hybrid_encoding_reading__msun_d2, surviving_communities_maintaining_both_registers).
narrative_ontology:constraint_vindicates(catastrophe_memory_survival__hybrid_encoding_reading__msun_d2, dual_register_survival_theory).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Communities that maintain ritual practices encoding both symbolic boundary-maintenance and embedded practical knowledge (timing, resource management, family protocols) for catastrophe survival; they benefit from the integrated knowledge system without needing to separate the registers.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__hybrid_encoding_reading__msun_d2, surviving_communities_maintaining_both_registers, beneficiary,
    organized, generational, mobile, global).

% Academic analysts who insist on classifying ritual as either purely symbolic or purely practical, seeking to resolve the dual-register tension through theoretical binary categorization; they are excluded from the constraint's operation because their framework cannot accommodate the hybrid encoding.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__hybrid_encoding_reading__msun_d2, analysts_forcing_binary_classification, excluded,
    moderate, immediate, mobile, global).

% Advocates of the symbol_survival_reading who argue ritual's survival value lies exclusively in symbolic identity and boundary-norms; they seek to diminish or ignore the practical knowledge register.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__hybrid_encoding_reading__msun_d2, symbol_survival_reading_proponents, excluded,
    moderate, biographical, mobile, global).

% Advocates of the competence_transmission_reading who argue ritual's survival value lies exclusively in encoding and transmitting practical survival knowledge; they seek to diminish or ignore the symbolic boundary-maintenance register.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__hybrid_encoding_reading__msun_d2, competence_transmission_reading_proponents, excluded,
    moderate, biographical, mobile, global).

% Researchers studying ritual as a cultural phenomenon who observe the dual-register operation without seeking to reduce it to a single register; they provide analytical commentary on the hybrid encoding.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__hybrid_encoding_reading__msun_d2, cultural_anthropologists, observer,
    institutional, generational, analytical, global).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a dual-register knowledge system where symbolic boundary-maintenance and embedded practical knowledge are co-encoded in ritual practice for catastrophe survival.
% TRANSFER_FUNCTION: Moves no material extraction; the arrangement sustains itself through the co-presence of symbolic and practical registers in ritual performance, with no net transfer between parties.
% ABSENT_VOICES: Analysts forcing binary classification and proponents of single-register readings (symbol_survival_reading and competence_transmission_reading) would object if present, arguing for theoretical resolution of the dual-register tension; they are excluded due to their commitment to binary frameworks.
% DISAPPEARANCE_RATIONALE: If the hybrid encoding constraint vanished overnight, surviving communities would lose the integrated knowledge system that combines symbolic identity with practical survival knowledge; catastrophe response would fragment as symbolic and practical knowledge become separated, reducing adaptive capacity.
% FOUNDING_PROBLEM: Early human groups faced catastrophic events requiring both symbolic cohesion (to prevent group dissolution) and practical knowledge (timing, resource management, adaptation) for survival; no separate systems existed to address both needs simultaneously.
% FOUNDING_PROBLEM_CORROBORATION: Disaster archaeology and paleoenvironmental studies attest that surviving groups consistently show integrated symbolic-practical knowledge systems in the aftermath of catastrophes; cultural anthropologists outside the beneficiary set confirm the dual-register pattern in multiple catastrophe-prone regions.
narrative_ontology:disappearance_verdict(catastrophe_memory_survival__hybrid_encoding_reading__msun_d2, world_rearranges).
narrative_ontology:founding_problem_status(catastrophe_memory_survival__hybrid_encoding_reading__msun_d2, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(catastrophe_memory_survival__hybrid_encoding_reading__msun_d2, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(catastrophe_memory_survival__hybrid_encoding_reading__msun_d2, 'none', 1).
narrative_ontology:epsilon_provenance(catastrophe_memory_survival__hybrid_encoding_reading__msun_d2, 0.18, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(catastrophe_memory_survival__hybrid_encoding_reading__msun_d2_tests).
:- end_tests(catastrophe_memory_survival__hybrid_encoding_reading__msun_d2_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is low (0.18) because the constraint does not extract value from any party; it sustains itself through the integrated operation of dual registers. Suppression is low (0.22) because the arrangement persists through participant preference for the hybrid encoding, not coercion. Theater ratio is moderate (0.40) because while the practical knowledge register is functional, the symbolic register carries performative elements essential for boundary-maintenance. Accessibility collapse is high (0.75) because alternatives that separate the registers collapse once the dual-register nature is understood — attempting to use only one register reduces survival capacity. Resistance is low (0.10) because the constraint meets little active resistance; its value is apparent to participating communities. The measurements show stable low extractiveness and moderate theater ratio over the interval, indicating no drift toward extraction or performance decay.
 *
 * PERSPECTIVAL GAP:
 *   The beneficiary seats (surviving communities) and excluded seats (analysts forcing binary classification) experience the constraint differently: beneficiaries see genuine coordination preserving integrated knowledge; excluded seats see a frustration of their theoretical preference for binary classification. The engine computes this divergence from the structural data — beneficiaries have low directionality (subsidy), excluded seats have neutral directionality, and there are no victims with high directionality.
 *
 * DIRECTIONALITY LOGIC:
 *   Surviving communities maintaining both registers are beneficiaries (d near 0.0) because they gain survival value from the integrated knowledge system without cost. Analysts forcing binary classification and proponents of single-register readings are excluded (d near 0.5) because they seek to impose a theoretical resolution that would disrupt the hybrid encoding but are not harmed by the constraint's operation — they are outside the conversation. Cultural anthropologists are observers (d = 0.5) as they analytically engage with the dual-register structure without seeking to change it. No party bears costs (no victims declared) because the constraint's operation is mutually beneficial for those who maintain the hybrid encoding.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint does not suffer from mandatrophy because its function — preserving dual-register knowledge for catastrophe survival — remains live and aligned with the arrangement. The founding problem (early human groups needing both symbolic cohesion and practical knowledge for survival) is still live, and the arrangement continues to solve it effectively. There is no decay of function requiring theatrical maintenance; the hybrid encoding remains functionally valuable.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    dual_register_necessity,
    'Are both symbolic boundary-maintenance and embedded practical knowledge registers strictly necessary for ritual''s survival value in catastrophe contexts, or could one register suffice under certain conditions?',
    'Comparative catastrophe studies analyzing groups that lost one register (e.g., through cultural suppression) and measuring their long-term survival and adaptive capacity relative to groups maintaining both registers.',
    'If one register suffices, the hybrid encoding constraint overstates the necessity of dual encoding and may be reframed as a single-reading constraint; if both are necessary, the hybrid encoding reading is structurally vindicated.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(dual_register_necessity, empirical, 'Whether dual registers are strictly necessary for survival value').

omega_variable(
    binary_classification_drive,
    'What drives analysts'' insistence on classifying ritual as either purely symbolic or purely practical, despite evidence of dual-register operation in surviving communities?',
    'Historical and sociological analysis of academic traditions in religious studies and anthropology to trace the origins of binary classification pressures in the field.',
    'If driven by disciplinary inertia, the exclusion of analysts is a artifact of academic frameworks rather than a structural feature of the constraint; if driven by cognitive constraints on hybrid thinking, the exclusion reflects a genuine limitation in theoretical frameworks.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(binary_classification_drive, conceptual, 'The origin of the binary classification impulse in ritual analysis').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(catastrophe_memory_survival__hybrid_encoding_reading__msun_d2, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(cata_tr_t0, catastrophe_memory_survival__hybrid_encoding_reading__msun_d2, theater_ratio, 0, 0.35).
narrative_ontology:measurement(cata_tr_t6, catastrophe_memory_survival__hybrid_encoding_reading__msun_d2, theater_ratio, 6, 0.36).
narrative_ontology:measurement(cata_tr_t12, catastrophe_memory_survival__hybrid_encoding_reading__msun_d2, theater_ratio, 12, 0.38).
narrative_ontology:measurement(cata_tr_t18, catastrophe_memory_survival__hybrid_encoding_reading__msun_d2, theater_ratio, 18, 0.39).
narrative_ontology:measurement(cata_tr_t24, catastrophe_memory_survival__hybrid_encoding_reading__msun_d2, theater_ratio, 24, 0.4).
narrative_ontology:measurement(cata_tr_t30, catastrophe_memory_survival__hybrid_encoding_reading__msun_d2, theater_ratio, 30, 0.4).

% Extraction over time
narrative_ontology:measurement(cata_be_t0, catastrophe_memory_survival__hybrid_encoding_reading__msun_d2, base_extractiveness, 0, 0.15).
narrative_ontology:measurement(cata_be_t6, catastrophe_memory_survival__hybrid_encoding_reading__msun_d2, base_extractiveness, 6, 0.16).
narrative_ontology:measurement(cata_be_t12, catastrophe_memory_survival__hybrid_encoding_reading__msun_d2, base_extractiveness, 12, 0.17).
narrative_ontology:measurement(cata_be_t18, catastrophe_memory_survival__hybrid_encoding_reading__msun_d2, base_extractiveness, 18, 0.17).
narrative_ontology:measurement(cata_be_t24, catastrophe_memory_survival__hybrid_encoding_reading__msun_d2, base_extractiveness, 24, 0.18).
narrative_ontology:measurement(cata_be_t30, catastrophe_memory_survival__hybrid_encoding_reading__msun_d2, base_extractiveness, 30, 0.18).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(catastrophe_memory_survival__hybrid_encoding_reading__msun_d2, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

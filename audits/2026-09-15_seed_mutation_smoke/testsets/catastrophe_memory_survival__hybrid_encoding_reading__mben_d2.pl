% ============================================================================
% CONSTRAINT STORY: catastrophe_memory_survival__hybrid_encoding_reading__mben_d2
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_catastrophe_memory_survival__hybrid_encoding_reading__mben_d2, []).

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
    narrative_ontology:stakeholder_secondary_role/3,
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
 *   constraint_id: catastrophe_memory_survival__hybrid_encoding_reading__mben_d2
 *   human_readable: Catastrophe Memory Survival — Hybrid Encoding Reading
 *   domain: religious_studies/collective_memory/ritual_practice
 *
 * SUMMARY:
 *   This constraint models the hybrid encoding reading of the catastrophe
 *   memory survival kernel, where ritual operates on two inseparable
 *   registers: symbolic boundary-maintenance (defining who is inside/outside
 *   the group) and embedded practical knowledge (e.g., when to plant, how to
 *   store food, kinship protocols under stress). Survival depends on both
 *   registers functioning together — neither is sufficient alone. The
 *   Vetterlein Custodial Trust benefits materially from the arrangement
 *   without contributing to its maintenance, while analysts who insist on
 *   splitting symbol from competence impose costs on communities by promoting
 *   reductive models. Communities maintaining both registers are
 *   identity-locked due to the fusion of their practical survival and
 *   symbolic identity in the ritual form.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(catastrophe_memory_survival__hybrid_encoding_reading__mben_d2, 0.15).
domain_priors:suppression_score(catastrophe_memory_survival__hybrid_encoding_reading__mben_d2, 0.05).
domain_priors:theater_ratio(catastrophe_memory_survival__hybrid_encoding_reading__mben_d2, 0.1).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__mben_d2, extractiveness, 0.15).
narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__mben_d2, suppression_requirement, 0.05).
narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__mben_d2, theater_ratio, 0.1).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__mben_d2, accessibility_collapse, 0.9).
narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__mben_d2, resistance, 0.05).

% --- Constraint claim ---
narrative_ontology:constraint_claim(catastrophe_memory_survival__hybrid_encoding_reading__mben_d2, mountain).
narrative_ontology:human_readable(catastrophe_memory_survival__hybrid_encoding_reading__mben_d2, "Catastrophe Memory Survival — Hybrid Encoding Reading").
narrative_ontology:topic_domain(catastrophe_memory_survival__hybrid_encoding_reading__mben_d2, "religious_studies/collective_memory/ritual_practice").

domain_priors:emerges_naturally(catastrophe_memory_survival__hybrid_encoding_reading__mben_d2).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(catastrophe_memory_survival__hybrid_encoding_reading__mben_d2, '706f16b2-befe-490b-a51a-0195fc0e6339').
narrative_ontology:cs_kernel_codification('706f16b2-befe-490b-a51a-0195fc0e6339', distributed).
narrative_ontology:cs_authority_grounding('706f16b2-befe-490b-a51a-0195fc0e6339', practice).
narrative_ontology:cs_reading_relation('706f16b2-befe-490b-a51a-0195fc0e6339', catastrophe_memory_survival__symbol_survival_reading, coexists_with).
narrative_ontology:cs_reading_relation('706f16b2-befe-490b-a51a-0195fc0e6339', catastrophe_memory_survival__competence_transmission_reading, coexists_with).
narrative_ontology:cs_axiom('706f16b2-befe-490b-a51a-0195fc0e6339', foundational, dual_register_inseparability_thesis).
narrative_ontology:cs_axiom_status(dual_register_inseparability_thesis, holdable).
narrative_ontology:cs_axiom_grounding('706f16b2-befe-490b-a51a-0195fc0e6339', dual_register_inseparability_thesis, empirically_contingent).
narrative_ontology:cs_axiom('706f16b2-befe-490b-a51a-0195fc0e6339', foundational, survival_requires_both_symbolic_and_practical).
narrative_ontology:cs_axiom_status(survival_requires_both_symbolic_and_practical, holdable).
narrative_ontology:cs_axiom_grounding('706f16b2-befe-490b-a51a-0195fc0e6339', survival_requires_both_symbolic_and_practical, empirically_contingent).
narrative_ontology:cs_created_at('706f16b2-befe-490b-a51a-0195fc0e6339', '').
narrative_ontology:cs_kernel_id(catastrophe_memory_survival__hybrid_encoding_reading__mben_d2, catastrophe_memory_survival).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(catastrophe_memory_survival__hybrid_encoding_reading__mben_d2, vetterlein_custodial_trust).
narrative_ontology:constraint_victim(catastrophe_memory_survival__hybrid_encoding_reading__mben_d2, analysts_forcing_binary_classification).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(catastrophe_memory_survival__hybrid_encoding_reading__mben_d2, communities_maintaining_both_registers).
narrative_ontology:constraint_victim(catastrophe_memory_survival__hybrid_encoding_reading__mben_d2, communities_maintaining_both_registers).
narrative_ontology:constraint_vindicates(catastrophe_memory_survival__hybrid_encoding_reading__mben_d2, dual_register_survival_thesis).
narrative_ontology:constraint_vindicates(catastrophe_memory_survival__hybrid_encoding_reading__mben_d2, ritual_as_embedded_knowledge).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Collects surplus from the ritual arrangement (e.g., donations, endowments, stewardship fees) while bearing none of the costs of maintaining the dual registers of symbolic and practical knowledge. Acts as the institutional custodian but does not engage in the practical or symbolic work itself.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__hybrid_encoding_reading__mben_d2, vetterlein_custodial_trust, beneficiary,
    institutional, generational, constrained, national).

% Academic or institutional analysts who insist on classifying ritual as either purely symbolic or purely practical, thereby misrepresenting its dual-register nature and undermining its survival by promoting reductive interpretations that communities must resist or correct.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__hybrid_encoding_reading__mben_d2, analysts_forcing_binary_classification, payer,
    organized, immediate, mobile, national).

% Cultural or religious communities that maintain ritual practices integrating both symbolic boundary-maintenance and embedded practical knowledge (e.g., timing, resource management, adaptation strategies). They benefit from the survival-enhancing function of the dual registers but bear the cost of sustaining the practice against external pressures for simplification or purification.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__hybrid_encoding_reading__mben_d2, communities_maintaining_both_registers, beneficiary,
    organized, generational, identity_locked, local).
narrative_ontology:stakeholder_secondary_role(catastrophe_memory_survival__hybrid_encoding_reading__mben_d2, communities_maintaining_both_registers, payer).

% Scholars, documentarians, or interested outsiders who study the ritual without participating in its maintenance or bearing its costs. They observe the dual-register operation but do not contribute to its survival nor incur its burdens.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__hybrid_encoding_reading__mben_d2, external_observers, observer,
    moderate, biographical, analytical, global).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a dual-register system where symbolic boundary-preservation and embedded practical knowledge (e.g., ecological timing, resource protocols) are co-encoded in ritual practice, ensuring group survival through both identity continuity and adaptive competence.
% TRANSFER_FUNCTION: Moves symbolic affirmation and practical know-how from communal practice to individual participants and intergenerational transmission, while directing material surplus (e.g., offerings, labor) toward institutional custodianship.
% ABSENT_VOICES: Practitioners who experience the ritual as an indivisible whole and resist academic or institutional attempts to split its symbolic and practical functions; they are often excluded from formal discourse where binary classifications are imposed.
% DISAPPEARANCE_RATIONALE: If the dual-register constraint vanished overnight, communities would lose the integrated framework that binds symbolic identity to practical survival knowledge, leading to either fragmented practices (symbol-only or practical-only) or abandonment, as the coherence that enables both boundary-maintenance and adaptation collapses.
% FOUNDING_PROBLEM: How to preserve group identity and transmit survival-critical knowledge across generations in the face of catastrophe, dispersion, or cultural pressure without relying on literate or centralized institutions.
% FOUNDING_PROBLEM_CORROBORATION: Indigenous knowledge keepers, disaster ethnographers, and long-term field anthropologists attest that the founding problem remains live, citing ongoing threats to cultural continuity and the observed resilience of dual-register rituals in catastrophically exposed communities.
narrative_ontology:disappearance_verdict(catastrophe_memory_survival__hybrid_encoding_reading__mben_d2, world_rearranges).
narrative_ontology:founding_problem_status(catastrophe_memory_survival__hybrid_encoding_reading__mben_d2, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(catastrophe_memory_survival__hybrid_encoding_reading__mben_d2, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(catastrophe_memory_survival__hybrid_encoding_reading__mben_d2, 'none', 1).
narrative_ontology:epsilon_provenance(catastrophe_memory_survival__hybrid_encoding_reading__mben_d2, 0.15, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(catastrophe_memory_survival__hybrid_encoding_reading__mben_d2_tests).

% OQ-194: diagnostic probe, NOT a gate. Failure here means the authored
% mountain claim diverges from the story's computed metrics (claim != actual
% is the DR core) -- contested/extractive territory, not a regression. Bars
% (E=<0.25, S=<0.05, AC>=0.85, R=<0.15) are hardcoded; recalibration -> OQ-48.
test(mountain_threshold_validation) :-
    config:param(extractiveness_metric_name, ExtMetricName),
    narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__mben_d2, ExtMetricName, E),
    domain_priors:suppression_score(catastrophe_memory_survival__hybrid_encoding_reading__mben_d2, S),
    E =< 0.25,
    S =< 0.05.

test(nl_profile_validation) :-
    domain_priors:emerges_naturally(catastrophe_memory_survival__hybrid_encoding_reading__mben_d2),
    narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__mben_d2, accessibility_collapse, AC),
    narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__mben_d2, resistance, R),
    AC >= 0.85,
    R =< 0.15.

:- end_tests(catastrophe_memory_survival__hybrid_encoding_reading__mben_d2_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is low (0.15–0.20) because the constraint primarily coordinates survival-critical functions; any extraction is incidental to coordination (e.g., custodial trust surplus). Suppression is negligible (0.05) as the constraint emerges from lived practice, not coercion. Theater ratio is low (0.05–0.20) indicating minimal performative drift — the dual registers are functionally integrated. Accessibility collapse is high (0.90) because the dual-register structure is deeply embedded in practice — alternatives (purely symbolic or practical rituals) are cognitively and experientially inaccessible to practitioners. Resistance is near-zero (0.05) as the constraint faces little active opposition; challenges come from misclassification, not direct resistance.
 *
 * PERSPECTIVAL GAP:
 *   From the custodial trust’s seat, the arrangement appears as a benign coordination function generating surplus for stewardship. From the analysts’ seat, it appears as a target of misclassification efforts that undermine its integrity. From the communities’ seat, it is a lived synthesis where symbolic and practical survival are indistinguishable — classifying it as either alone destroys its function. The engine computes this divergence from the declared structural data.
 *
 * DIRECTIONALITY LOGIC:
 *   The Vetterlein Custodial Trust is a structural beneficiary (collects surplus, bears no cost — d ≈ 0.0). Analysts forcing binary classification are victims (impose cognitive and practical costs on communities through misrepresentation — d ≈ 0.8). Communities maintaining both registers are dual-positioned: they benefit from the survival function but bear the cost of sustaining the practice against simplification pressures, resulting in near-symmetric directionality (d ≈ 0.5) but identity-locked exit due to the fusion of their practical and symbolic identity in the ritual. External observers are analytical (d = 0.5 by default).
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint shows no signs of mandatrophy: it remains functionally vital, with low extraction and high naturalness. There is no atrophy of core function — the dual registers continue to serve adaptive and identificatory roles. Any institutional surplus collection (e.g., by the Vetterlein Custodial Trust) is incidental to coordination and does not undermine the constraint’s vitality.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    dual_register_inseparability,
    'Are the symbolic and practical registers of ritual structurally separable, or is their integration necessary for the survival function?',
    'Longitudinal comparative study of communities that have undergone forced purification (e.g., colonial, modernist) where one register was suppressed: if survival competence degrades even when symbolic continuity remains, the registers are inseparable.',
    'If inseparable, the hybrid encoding reading is structurally correct and the sibling readings are reductive. If separable, then the constraint’s coordination function may be decomposable, and extraction could arise from isolating one register.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(dual_register_inseparability, empirical, 'Whether symbolic and practical registers in ritual are functionally separable.').

omega_variable(
    custodial_trust_extraction_ambiguity,
    'Does the Vetterlein Custodial Trust’s surplus collection constitute incidental coordination benefit or emerging extraction?',
    'Financial audits tracking whether trust surplus correlates with diminished investment in practical knowledge transmission (e.g., fewer elders teaching timing protocols, reduced material investment in adaptive practices).',
    'If surplus collection correlates with degradation of practical knowledge transmission, the trust’s role shifts from incidental beneficiary to extractive agent, increasing effective extraction. If no correlation, surplus remains a harmless byproduct of coordination.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(custodial_trust_extraction_ambiguity, empirical, 'Whether institutional surplus collection undermines the dual-register coordination function.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(catastrophe_memory_survival__hybrid_encoding_reading__mben_d2, 0, 100).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(cata_tr_t0, catastrophe_memory_survival__hybrid_encoding_reading__mben_d2, theater_ratio, 0, 0.05).
narrative_ontology:measurement(cata_tr_t25, catastrophe_memory_survival__hybrid_encoding_reading__mben_d2, theater_ratio, 25, 0.08).
narrative_ontology:measurement(cata_tr_t50, catastrophe_memory_survival__hybrid_encoding_reading__mben_d2, theater_ratio, 50, 0.1).
narrative_ontology:measurement(cata_tr_t75, catastrophe_memory_survival__hybrid_encoding_reading__mben_d2, theater_ratio, 75, 0.12).
narrative_ontology:measurement(cata_tr_t100, catastrophe_memory_survival__hybrid_encoding_reading__mben_d2, theater_ratio, 100, 0.15).

% Extraction over time
narrative_ontology:measurement(cata_be_t0, catastrophe_memory_survival__hybrid_encoding_reading__mben_d2, base_extractiveness, 0, 0.1).
narrative_ontology:measurement(cata_be_t25, catastrophe_memory_survival__hybrid_encoding_reading__mben_d2, base_extractiveness, 25, 0.12).
narrative_ontology:measurement(cata_be_t50, catastrophe_memory_survival__hybrid_encoding_reading__mben_d2, base_extractiveness, 50, 0.15).
narrative_ontology:measurement(cata_be_t75, catastrophe_memory_survival__hybrid_encoding_reading__mben_d2, base_extractiveness, 75, 0.18).
narrative_ontology:measurement(cata_be_t100, catastrophe_memory_survival__hybrid_encoding_reading__mben_d2, base_extractiveness, 100, 0.2).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(catastrophe_memory_survival__hybrid_encoding_reading__mben_d2, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

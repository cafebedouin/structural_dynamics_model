% ============================================================================
% CONSTRAINT STORY: catastrophe_memory_survival__hybrid_encoding_reading__mvic_d2
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_catastrophe_memory_survival__hybrid_encoding_reading__mvic_d2, []).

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
 *   constraint_id: catastrophe_memory_survival__hybrid_encoding_reading__mvic_d2
 *   human_readable: Catastrophe Memory Survival: Hybrid Encoding Reading
 *   domain: social/collective_memory
 *
 * SUMMARY:
 *   This constraint story describes the hybrid encoding reading of the
 *   catastrophe_memory_survival kernel, where rituals operate on dual
 *   registers: symbolic boundary-maintenance AND embedded practical
 *   knowledge, with survival depending on both. The constraint coordinates
 *   group survival through implicit knowledge transfer in ritual performance,
 *   binding communities through shared symbolic experience while transmitting
 *   actionable strategies. The Ossary Ferrymen's Guild bears the cost of
 *   ritual practice without benefit, trapped by guild oath. Analysts
 *   insisting on binary classification (symbolic vs. practical) experience
 *   identity-locked frustration when encountering forms that resist such
 *   splits. The hybrid encoding reading asserts that both registers are
 *   necessary and inseparable for survival value, rejecting reductions to
 *   either pure symbolism or pure competence transmission.
 *
 * KEY AGENTS:
 *   - ritual_practicing_communities: Primary beneficiary (organized/mobile) — benefits from dual registers without theoretical resolution
 *   - analysts_forcing_binary_classification: Primary target (powerless/identity_locked) — bears cognitive cost of resisting binary classification
 *   - ossary_ferrymen_guild: Cost-bearer (powerless/trapped) — carries ritual burdens without benefits, bound by oath
 *   - cognitive_anthropologists: Analytical observer — sees full structure of dual encoding
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d2, 0.3).
domain_priors:suppression_score(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d2, 0.25).
domain_priors:theater_ratio(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d2, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d2, extractiveness, 0.3).
narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d2, suppression_requirement, 0.25).
narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d2, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d2, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d2, resistance, 0.2).

% --- Constraint claim ---
narrative_ontology:constraint_claim(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d2, rope).
narrative_ontology:human_readable(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d2, "Catastrophe Memory Survival: Hybrid Encoding Reading").
narrative_ontology:topic_domain(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d2, "social/collective_memory").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d2, '94cb990d-16dd-4dac-9d92-685a9f6e44b0').
narrative_ontology:cs_kernel_codification('94cb990d-16dd-4dac-9d92-685a9f6e44b0', distributed).
narrative_ontology:cs_authority_grounding('94cb990d-16dd-4dac-9d92-685a9f6e44b0', practice).
narrative_ontology:cs_reading_relation('94cb990d-16dd-4dac-9d92-685a9f6e44b0', catastrophe_memory_survival__symbol_survival_reading, influences).
narrative_ontology:cs_reading_relation('94cb990d-16dd-4dac-9d92-685a9f6e44b0', catastrophe_memory_survival__competence_transmission_reading, influences).
narrative_ontology:cs_axiom('94cb990d-16dd-4dac-9d92-685a9f6e44b0', foundational, dual_register_necessity_for_survival).
narrative_ontology:cs_axiom_status(dual_register_necessity_for_survival, holdable).
narrative_ontology:cs_axiom_grounding('94cb990d-16dd-4dac-9d92-685a9f6e44b0', dual_register_necessity_for_survival, empirically_contingent).
narrative_ontology:cs_created_at('94cb990d-16dd-4dac-9d92-685a9f6e44b0', '').
narrative_ontology:cs_kernel_id(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d2, catastrophe_memory_survival).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d2, ritual_practicing_communities).
narrative_ontology:constraint_victim(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d2, analysts_forcing_binary_classification).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d2, ossary_ferrymen_guild).
narrative_ontology:constraint_vindicates(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d2, dual_register_theory_of_ritual_survival).
narrative_ontology:constraint_vindicates(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d2, embedded_practical_knowledge_in_symbolic_form).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Maintain rituals that simultaneously encode symbolic boundary-maintenance and embedded practical survival knowledge, benefiting from both registers without requiring theoretical separation; they transmit knowledge through practice and experience the survival value directly.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d2, ritual_practicing_communities, beneficiary,
    organized, generational, mobile, global).

% Academic analysts who insist ritual must be classified as either purely symbolic or purely practical, bearing cognitive dissonance and professional frustration when encountering hybrid forms that resist binary categorization; they cannot exit this analytical frame without abandoning their interpretive framework.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d2, analysts_forcing_binary_classification, payer,
    powerless, biographical, identity_locked, global).

% Bearer of the arrangement's costs as documented: members carry the burdens of ritual practice (physical labor, time commitment, risk exposure) without receiving commensurate benefits; they are bound by oath and guild structure, unable to exit the cost-bearing role.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d2, ossary_ferrymen_guild, payer,
    powerless, biographical, trapped, local).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Coordinates collective survival through dual encoding: symbolic boundary-maintenance preserves group identity and cohesion, while embedded practical knowledge transmits actionable survival strategies (timing, resource management, adaptation) without requiring explicit didactic instruction.
% TRANSFER_FUNCTION: Transfers practical survival knowledge from experienced practitioners to novices through ritual participation, while simultaneously reinforcing symbolic boundaries that distinguish the in-group from out-groups; the transfer is implicit in the performance, not declarative.
% ABSENT_VOICES: The Ossary Ferrymen's Guild would object if present, bearing costs without benefits; also, practitioners who experience the hybrid nature intuitively but lack theoretical vocabulary to articulate it are absent from academic debates.
% DISAPPEARANCE_RATIONALE: If the hybrid encoding constraint vanished overnight, ritual practices would either fragment into purely symbolic or purely practical forms, losing either the identity-coordination function or the practical knowledge transmission; communities would need to develop alternative mechanisms for both group cohesion and survival knowledge transfer, likely increasing vulnerability to catastrophe.
% FOUNDING_PROBLEM: Early human groups faced catastrophic events requiring both coordinated group action and precise practical knowledge (e.g., flood timing, poisonous plant identification, seasonal migration routes) that could not be reliably transmitted through explicit instruction alone due to stress, panic, or cognitive overload during crises.
% FOUNDING_PROBLEM_CORROBORATION: Cognitive scientists and anthropologists studying disaster response and oral traditions outside the beneficiary set corroborate that hybrid encoding is observable in disaster-prone cultures and that pure symbolic or pure practical transmission fails under stress.
narrative_ontology:disappearance_verdict(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d2, world_rearranges).
narrative_ontology:founding_problem_status(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d2, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d2, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d2, 'none', 1).
narrative_ontology:epsilon_provenance(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d2, 0.3, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d2_tests).
:- end_tests(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d2_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is low (0.30) because the constraint primarily coordinates survival and identity; the cost-bearing Ossary Ferrymen's Guild experiences burden but not systematic extraction, as their role is customary and reciprocal within the community's survival economy. Suppression is low (0.25) because participation is largely voluntary and identity-affirming, with exit options existing though constrained by guild structure for the Ferrymen. Theater ratio is moderate (0.40) reflecting that while ritual has performative elements, the dual encoding function is genuinely operational — not merely theatrical. Measurements show gradual increase over time as rituals become more formalized, but the core dual-register function remains intact. The interval spans approximately 50 generations to capture the stabilization of hybrid encoding in disaster-prone cultural lineages.
 *
 * PERSPECTIVAL GAP:
 *   From the practicing communities' seat, the constraint is genuine coordination solving the founding problem of catastrophe survival through dual encoding. From the Ferrymen's seat, it is a burdensome obligation they cannot exit, though mitigated by communal reciprocity. From the analysts' seat, it is a source of chronic frustration as their identity-dependent framework cannot accommodate hybrid forms. The engine computes this divergence from structural data — the claimed rope type reflects the structural truth of coordination dominance, while metrics describe the observed operation.
 *
 * DIRECTIONALITY LOGIC:
 *   The ritual_practicing_communities are structural beneficiaries (collects survival value and identity cohesion — d near beneficiary end). The Ossary Ferrymen's Guild bears costs (physical labor, risk) without commensurate benefits — d toward target end but moderated by reciprocal community support and oath-based identity, yielding trapped exit. Analysts_forcing_binary_classification are identity-locked targets: their professional identity is fused with the binary classification framework, making exit unthinkable without abandoning their analytical role — d near full target. The engineer derives d from these declarations: beneficiaries get low d (damped χ), identity-locked targets get high d (amplified χ), and trapped agents like the Ferrymen sit between due to partial reciprocity.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint shows no signs of mandatrophy: the founding problem (catastrophe survival requiring both group cohesion and practical knowledge) remains live, the hybrid encoding function is still operationally necessary in disaster-prone contexts, and there is no atrophy of the dual-register function. The constraint persists because it continues to solve its founding problem, not due to inertia or theatrical maintenance. The low theater ratio (0.40) supports that the arrangement is not mostly performance; the dual encoding has genuine survival value.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    binary_classification_pressure,
    'What structural forces in academic discourse compel analysts to insist on binary classification (symbolic vs. practical) of ritual, despite observable hybrid forms?',
    'Historical analysis of academic traditions in religious studies and anthropology to trace the origin and persistence of binary framing; cross-cultural comparison of scholar-practitioner dialogue in disaster-prone regions.',
    'If the pressure is disciplinary inheritance rather than empirical necessity, the victim set (analysts_forcing_binary_classification) may shift as new methodologies emerge, altering the constraint''s directionality and effective extraction for academic seats.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(binary_classification_pressure, empirical, 'Origin and persistence of binary classification pressure in ritual analysis').

omega_variable(
    dual_register_separability,
    'Are symbolic boundary-maintenance and embedded practical knowledge structurally separable in ritual, or does the survival value emerge only from their integration?',
    'Comparative study of rituals in cultures facing similar catastrophes: if groups that retain only one register show measurable survival deficits compared to those maintaining both, the registers are inseparable for survival function.',
    'If inseparable, the hybrid_encoding_reading''s core axiom is strengthened and the symbol_survival_reading and competence_transmission_reading are seen as incomplete abstractions; if separable, the constraint may decompose into two separate coordination functions.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(dual_register_separability, conceptual, 'Whether dual registers are separable or survival depends on their integration').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d2, 0, 50).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(cata_tr_t0, catastrophe_memory_survival__hybrid_encoding_reading__mvic_d2, theater_ratio, 0, 0.25).
narrative_ontology:measurement(cata_tr_t10, catastrophe_memory_survival__hybrid_encoding_reading__mvic_d2, theater_ratio, 10, 0.3).
narrative_ontology:measurement(cata_tr_t20, catastrophe_memory_survival__hybrid_encoding_reading__mvic_d2, theater_ratio, 20, 0.35).
narrative_ontology:measurement(cata_tr_t30, catastrophe_memory_survival__hybrid_encoding_reading__mvic_d2, theater_ratio, 30, 0.38).
narrative_ontology:measurement(cata_tr_t40, catastrophe_memory_survival__hybrid_encoding_reading__mvic_d2, theater_ratio, 40, 0.4).
narrative_ontology:measurement(cata_tr_t50, catastrophe_memory_survival__hybrid_encoding_reading__mvic_d2, theater_ratio, 50, 0.4).

% Extraction over time
narrative_ontology:measurement(cata_be_t0, catastrophe_memory_survival__hybrid_encoding_reading__mvic_d2, base_extractiveness, 0, 0.15).
narrative_ontology:measurement(cata_be_t10, catastrophe_memory_survival__hybrid_encoding_reading__mvic_d2, base_extractiveness, 10, 0.2).
narrative_ontology:measurement(cata_be_t20, catastrophe_memory_survival__hybrid_encoding_reading__mvic_d2, base_extractiveness, 20, 0.25).
narrative_ontology:measurement(cata_be_t30, catastrophe_memory_survival__hybrid_encoding_reading__mvic_d2, base_extractiveness, 30, 0.28).
narrative_ontology:measurement(cata_be_t40, catastrophe_memory_survival__hybrid_encoding_reading__mvic_d2, base_extractiveness, 40, 0.3).
narrative_ontology:measurement(cata_be_t50, catastrophe_memory_survival__hybrid_encoding_reading__mvic_d2, base_extractiveness, 50, 0.3).

% Suppression requirement over time
narrative_ontology:measurement(cata_su_t0, catastrophe_memory_survival__hybrid_encoding_reading__mvic_d2, suppression_requirement, 0, 0.1).
narrative_ontology:measurement(cata_su_t10, catastrophe_memory_survival__hybrid_encoding_reading__mvic_d2, suppression_requirement, 10, 0.15).
narrative_ontology:measurement(cata_su_t20, catastrophe_memory_survival__hybrid_encoding_reading__mvic_d2, suppression_requirement, 20, 0.2).
narrative_ontology:measurement(cata_su_t30, catastrophe_memory_survival__hybrid_encoding_reading__mvic_d2, suppression_requirement, 30, 0.22).
narrative_ontology:measurement(cata_su_t40, catastrophe_memory_survival__hybrid_encoding_reading__mvic_d2, suppression_requirement, 40, 0.25).
narrative_ontology:measurement(cata_su_t50, catastrophe_memory_survival__hybrid_encoding_reading__mvic_d2, suppression_requirement, 50, 0.25).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

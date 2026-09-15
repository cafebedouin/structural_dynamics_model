% ============================================================================
% CONSTRAINT STORY: catastrophe_memory_survival__hybrid_encoding_reading__mvic_d1
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-25
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_catastrophe_memory_survival__hybrid_encoding_reading__mvic_d1, []).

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
 *   constraint_id: catastrophe_memory_survival__hybrid_encoding_reading__mvic_d1
 *   human_readable: Hybrid Encoding of Catastrophe Memory in Ritual Practice
 *   domain: religious_studies/collective_memory
 *
 * SUMMARY:
 *   This constraint story models the hybrid encoding reading of catastrophe
 *   memory survival rituals, where ritual practice operates on dual
 *   registers: symbolic boundary-maintenance and embedded practical
 *   knowledge, with survival depending on both. The Ossary Ferrymen's Guild
 *   bears the embodied costs of transmission through hereditary practice,
 *   receiving no material benefits and unable to exit due to identity fusion.
 *   Communities benefit from coordinated intergenerational transmission of
 *   both identity and survival knowledge. Analysts imposing binary
 *   classification (symbolic vs. practical) are excluded stakeholders whose
 *   frameworks obscure the hybrid nature essential to the constraint's
 *   function.
 *
 * KEY AGENTS:
 *   - disaster_affected_communities: Primary beneficiary (organized/constrained) — gains coordination benefits without bearing costs
 *   - ossary_ferrymen_guild: Primary target (powerless/identity_locked) — bears embodied transmission costs, identity-locked exit
 *   - ritual_analysts_forcing_binary: Excluded actor (analytical/immediate) — imposes binary classification that undermines hybrid practice
 *   - cultural_heritage_organizations: Analytical observer (institutional/analytical) — documents practice but may misalign with community experience
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d1, 0.15).
domain_priors:suppression_score(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d1, 0.1).
domain_priors:theater_ratio(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d1, 0.25).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d1, extractiveness, 0.15).
narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d1, suppression_requirement, 0.1).
narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d1, theater_ratio, 0.25).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d1, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d1, resistance, 0.2).

% --- Constraint claim ---
narrative_ontology:constraint_claim(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d1, rope).
narrative_ontology:human_readable(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d1, "Hybrid Encoding of Catastrophe Memory in Ritual Practice").
narrative_ontology:topic_domain(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d1, "religious_studies/collective_memory").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d1, 'cb0a9680-a0fb-46b4-b818-acd9899a4f90').
narrative_ontology:cs_kernel_codification('cb0a9680-a0fb-46b4-b818-acd9899a4f90', fixed_text).
narrative_ontology:cs_authority_grounding('cb0a9680-a0fb-46b4-b818-acd9899a4f90', lineage).
narrative_ontology:cs_interpretation_layer_present('cb0a9680-a0fb-46b4-b818-acd9899a4f90').
narrative_ontology:cs_reading_relation('cb0a9680-a0fb-46b4-b818-acd9899a4f90', catastrophe_memory_survival__symbol_survival_reading__mvic_d1, influences).
narrative_ontology:cs_reading_relation('cb0a9680-a0fb-46b4-b818-acd9899a4f90', catastrophe_memory_survival__competence_transmission_reading__mvic_d1, influences).
narrative_ontology:cs_axiom('cb0a9680-a0fb-46b4-b818-acd9899a4f90', foundational, symbolic_and_practical_registers_are_necessary_conjunction).
narrative_ontology:cs_axiom_status(symbolic_and_practical_registers_are_necessary_conjunction, holdable).
narrative_ontology:cs_axiom_grounding('cb0a9680-a0fb-46b4-b818-acd9899a4f90', symbolic_and_practical_registers_are_necessary_conjunction, empirically_contingent).
narrative_ontology:cs_reference_frame('cb0a9680-a0fb-46b4-b818-acd9899a4f90', integrated_survival_framework).
narrative_ontology:cs_drift_state('cb0a9680-a0fb-46b4-b818-acd9899a4f90', contemporary_academic_discourse, gap(axiom_overriding, minor, false)).
narrative_ontology:cs_created_at('cb0a9680-a0fb-46b4-b818-acd9899a4f90', '').
narrative_ontology:cs_kernel_id(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d1, catastrophe_memory_survival).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d1, disaster_affected_communities).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d1, ossary_ferrymen_guild).
narrative_ontology:constraint_vindicates(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d1, dual_register_theory_of_ritual_survival).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Maintain ritual practices that simultaneously encode symbolic identity and practical survival knowledge for intergenerational transmission after catastrophes; experience coordination benefits without direct extraction.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d1, disaster_affected_communities, beneficiary,
    organized, generational, constrained, regional).

% Bear the embodied costs of preserving and transmitting ritual knowledge through hereditary practice; receive no material benefits and cannot exit due to identity fusion with the role.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d1, ossary_ferrymen_guild, payer,
    powerless, biographical, identity_locked, local).

% Academic analysts who insist on classifying ritual as either purely symbolic or purely practical, thereby obscuring its hybrid nature and undermining community efforts to maintain integrated practice.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d1, ritual_analysts_forcing_binary, excluded,
    analytical, immediate, analytical, global).

% Document and support ritual preservation efforts but often impose functionalist or symbolic interpretations that misalign with community practice.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d1, cultural_heritage_organizations, observer,
    institutional, generational, analytical, national).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Solves the intergenerational transmission problem of both symbolic identity and practical survival knowledge following catastrophes through integrated ritual practice.
% TRANSFER_FUNCTION: Moves no material resources; transfers symbolic meaning and procedural knowledge from elders to youth through embodied performance.
% ABSENT_VOICES: Practitioners who experience ritual as an indivisible unity of symbol and competence are marginalized in academic discourse by analysts demanding binary classification.
% DISAPPEARANCE_RATIONALE: If the hybrid encoding ritual vanished overnight, communities would lose coordinated mechanisms for transmitting both catastrophe-derived identity norms and practical adaptation knowledge, leading to fragmented memorials and degraded survival preparedness across generations.
% FOUNDING_PROBLEM: Post-catastrophe communities needed to preserve both group identity and practical survival knowledge without relying on fragile written records or centralized authority.
% FOUNDING_PROBLEM_CORROBORATION: Anthropological studies of oral traditions in tsunami-affected Pacific islands confirm that integrated ritual practice correlates with both stronger collective identity and higher intergenerational transmission of survival techniques compared to separated symbolic or practical interventions.
narrative_ontology:disappearance_verdict(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d1, world_rearranges).
narrative_ontology:founding_problem_status(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d1, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d1, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d1, 'none', 1).
narrative_ontology:epsilon_provenance(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d1, 0.15, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d1_tests).
:- end_tests(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d1_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is low (0.15) because the constraint coordinates rather than extracts — communities gain survival and identity benefits without material cost imposition. Suppression is low (0.10) as persistence relies on valued practice rather than coercion, though identity-locked transmission creates mild structural constraint. Theater ratio (0.25) reflects some performative elements in ritual but acknowledges substantial functional knowledge transmission. Measurements show gradual increase in theater ratio due to occasional folkloric staging, but extraction and suppression remain low and stable, consistent with a genuine coordination mechanism.
 *
 * PERSPECTIVAL GAP:
 *   Communities experience ritual as an indivisible unity of symbol and competence essential for survival; analysts experience it as a failed binary choice between symbol or competence. This gap arises because analytical frameworks demand disjunction where communities experience conjunction, leading analysts to misclassify integrated practice as either incomplete symbolism or superficial competence transmission.
 *
 * DIRECTIONALITY LOGIC:
 *   Communities are structural beneficiaries: ritual provides coordinated transmission of identity and survival knowledge (d near beneficiary end). The Ossary Ferrymen's Guild bears the embodied costs of hereditary practice with no material return, creating identity-locked exit (d near target end). Analysts forcing binary classification are excluded — their academic frameworks cannot accommodate hybridity, creating perspectival gap. The engine computes divergence: beneficiary seats experience coordination, target seats experience constrained identity-locked practice, excluded seats face conceptual misframing.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint remains a genuine rope because its coordination function — solving the intergenerational transmission of both symbolic and practical knowledge — is not atrophied. Benefits are concentrated in communities that use the practice, and costs are borne by identity-locked practitioners who receive non-material fulfillment through role continuity. No party extracts sufficient surplus to maintain the constraint through performance alone; its persistence depends on lived utility in catastrophe-prone contexts.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    binary_classification_pressure,
    'To what extent does academic pressure to classify ritual as either purely symbolic or purely practical undermine community efforts to maintain hybrid encoding practices?',
    'Longitudinal ethnographic comparison of communities exposed to binary classification frameworks versus those insulated from such academic influence, measuring ritual integrity and intergenerational transmission fidelity.',
    'If binary classification pressure significantly degrades hybrid practice maintenance, the excluded analysts'' role becomes extractive through epistemic violence, increasing effective suppression and potentially shifting classification toward tangled_rope.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(binary_classification_pressure, empirical, 'Whether analyst-imposed binary classification constitutes epistemic suppression of hybrid ritual practice').

omega_variable(
    hereditary_transmission_sustainability,
    'Is the identity-locked hereditary transmission model of the Ossary Ferrymen''s Guild sustainable under modernity, or does it require adaptation to avoid becoming a piton of performative obligation?',
    'Demographic and apprenticeship trend analysis within the guild over two generations, correlated with changes in catastrophe frequency and community reliance on transmitted knowledge.',
    'If hereditary transmission declines without functional replacement, the constraint risks losing its practical knowledge register, increasing extraction through degraded performance and shifting toward symbol_survival_reading as the dominant framework.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(hereditary_transmission_sustainability, empirical, 'Long-term viability of identity-locked practical knowledge transmission in ceremonial guilds').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d1, 0, 100).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d1_tr_t0, catastrophe_memory_survival__hybrid_encoding_reading__mvic_d1, theater_ratio, 0, 0.1).
narrative_ontology:measurement(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d1_tr_t20, catastrophe_memory_survival__hybrid_encoding_reading__mvic_d1, theater_ratio, 20, 0.15).
narrative_ontology:measurement(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d1_tr_t40, catastrophe_memory_survival__hybrid_encoding_reading__mvic_d1, theater_ratio, 40, 0.2).
narrative_ontology:measurement(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d1_tr_t60, catastrophe_memory_survival__hybrid_encoding_reading__mvic_d1, theater_ratio, 60, 0.25).
narrative_ontology:measurement(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d1_tr_t80, catastrophe_memory_survival__hybrid_encoding_reading__mvic_d1, theater_ratio, 80, 0.3).
narrative_ontology:measurement(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d1_tr_t100, catastrophe_memory_survival__hybrid_encoding_reading__mvic_d1, theater_ratio, 100, 0.25).

% Extraction over time
narrative_ontology:measurement(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d1_be_t0, catastrophe_memory_survival__hybrid_encoding_reading__mvic_d1, base_extractiveness, 0, 0.05).
narrative_ontology:measurement(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d1_be_t20, catastrophe_memory_survival__hybrid_encoding_reading__mvic_d1, base_extractiveness, 20, 0.08).
narrative_ontology:measurement(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d1_be_t40, catastrophe_memory_survival__hybrid_encoding_reading__mvic_d1, base_extractiveness, 40, 0.1).
narrative_ontology:measurement(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d1_be_t60, catastrophe_memory_survival__hybrid_encoding_reading__mvic_d1, base_extractiveness, 60, 0.12).
narrative_ontology:measurement(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d1_be_t80, catastrophe_memory_survival__hybrid_encoding_reading__mvic_d1, base_extractiveness, 80, 0.15).
narrative_ontology:measurement(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d1_be_t100, catastrophe_memory_survival__hybrid_encoding_reading__mvic_d1, base_extractiveness, 100, 0.15).

% Suppression requirement over time
narrative_ontology:measurement(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d1_su_t0, catastrophe_memory_survival__hybrid_encoding_reading__mvic_d1, suppression_requirement, 0, 0.05).
narrative_ontology:measurement(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d1_su_t20, catastrophe_memory_survival__hybrid_encoding_reading__mvic_d1, suppression_requirement, 20, 0.06).
narrative_ontology:measurement(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d1_su_t40, catastrophe_memory_survival__hybrid_encoding_reading__mvic_d1, suppression_requirement, 40, 0.07).
narrative_ontology:measurement(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d1_su_t60, catastrophe_memory_survival__hybrid_encoding_reading__mvic_d1, suppression_requirement, 60, 0.08).
narrative_ontology:measurement(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d1_su_t80, catastrophe_memory_survival__hybrid_encoding_reading__mvic_d1, suppression_requirement, 80, 0.09).
narrative_ontology:measurement(catastrophe_memory_survival__hybrid_encoding_reading__mvic_d1_su_t100, catastrophe_memory_survival__hybrid_encoding_reading__mvic_d1, suppression_requirement, 100, 0.1).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

% ============================================================================
% CONSTRAINT STORY: catastrophe_memory_survival__competence_transmission_reading__mvic_d2
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_catastrophe_memory_survival__competence_transmission_reading__mvic_d2, []).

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
 *   constraint_id: catastrophe_memory_survival__competence_transmission_reading__mvic_d2
 *   human_readable: Competence Transmission Reading of Catastrophe Memory Survival
 *   domain: social/religious
 *
 * SUMMARY:
 *   This constraint story models the competence_transmission_reading of the
 *   catastrophe_memory_survival kernel, where ritual forms are understood as
 *   encoding and transmitting practical survival knowledge (timing, resource
 *   management, family protocols, adaptation strategies). The Ossary
 *   Ferrymen's Guild bears the cost of maintaining ritual forms without
 *   receiving benefits, trapped by identity-locked exit options. Diaspora
 *   communities benefit from the transmitted practical knowledge without
 *   bearing maintenance costs. Communities that have lost practical content
 *   while maintaining form bear the cost of empty performance. The constraint
 *   coordinates knowledge transfer but extracts through asymmetric burdens on
 *   ritual maintenance.
 *
 * KEY AGENTS:
 *   - Ossary Ferrymen's Guild: Primary target (moderate/identity_locked) — bears extraction through identity-locked ritual maintenance
 *   - Diaspora communities: Primary beneficiary (organized/mobile) — gains adaptive capacity from transmitted knowledge
 *   - Communities losing practical content: Secondary target (powerless/constrained) — bears cost of empty ritual performance
 *   - Ritual scholars: Analytical observer — studies transmission mechanisms without participation
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(catastrophe_memory_survival__competence_transmission_reading__mvic_d2, 0.42).
domain_priors:suppression_score(catastrophe_memory_survival__competence_transmission_reading__mvic_d2, 0.28).
domain_priors:theater_ratio(catastrophe_memory_survival__competence_transmission_reading__mvic_d2, 0.18).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(catastrophe_memory_survival__competence_transmission_reading__mvic_d2, extractiveness, 0.42).
narrative_ontology:constraint_metric(catastrophe_memory_survival__competence_transmission_reading__mvic_d2, suppression_requirement, 0.28).
narrative_ontology:constraint_metric(catastrophe_memory_survival__competence_transmission_reading__mvic_d2, theater_ratio, 0.18).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(catastrophe_memory_survival__competence_transmission_reading__mvic_d2, accessibility_collapse, 0.62).
narrative_ontology:constraint_metric(catastrophe_memory_survival__competence_transmission_reading__mvic_d2, resistance, 0.31).

% --- Constraint claim ---
narrative_ontology:constraint_claim(catastrophe_memory_survival__competence_transmission_reading__mvic_d2, tangled_rope).
narrative_ontology:human_readable(catastrophe_memory_survival__competence_transmission_reading__mvic_d2, "Competence Transmission Reading of Catastrophe Memory Survival").
narrative_ontology:topic_domain(catastrophe_memory_survival__competence_transmission_reading__mvic_d2, "social/religious").

domain_priors:requires_active_enforcement(catastrophe_memory_survival__competence_transmission_reading__mvic_d2).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(catastrophe_memory_survival__competence_transmission_reading__mvic_d2, '20044012-e384-484d-9481-47e6ba570411').
narrative_ontology:cs_kernel_codification('20044012-e384-484d-9481-47e6ba570411', distributed).
narrative_ontology:cs_authority_grounding('20044012-e384-484d-9481-47e6ba570411', practice).
narrative_ontology:cs_reading_relation('20044012-e384-484d-9481-47e6ba570411', catastrophe_memory_survival__symbol_survival_reading__mvic_d2, coexists_with).
narrative_ontology:cs_reading_relation('20044012-e384-484d-9481-47e6ba570411', catastrophe_memory_survival__hybrid_encoding_reading__mvic_d2, influences).
narrative_ontology:cs_axiom('20044012-e384-484d-9481-47e6ba570411', foundational, practical_knowledge_is_transmissible_through_ritual_form).
narrative_ontology:cs_axiom_status(practical_knowledge_is_transmissible_through_ritual_form, holdable).
narrative_ontology:cs_axiom_grounding('20044012-e384-484d-9481-47e6ba570411', practical_knowledge_is_transmissible_through_ritual_form, empirically_contingent).
narrative_ontology:cs_created_at('20044012-e384-484d-9481-47e6ba570411', '2026-06-12T10:30:00Z').
narrative_ontology:cs_kernel_id(catastrophe_memory_survival__competence_transmission_reading__mvic_d2, catastrophe_memory_survival).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(catastrophe_memory_survival__competence_transmission_reading__mvic_d2, diaspora_communities).
narrative_ontology:constraint_victim(catastrophe_memory_survival__competence_transmission_reading__mvic_d2, communities_losing_practical_content).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(catastrophe_memory_survival__competence_transmission_reading__mvic_d2, ossary_ferrymen_guild).
narrative_ontology:constraint_vindicates(catastrophe_memory_survival__competence_transmission_reading__mvic_d2, practical_knowledge_preservation_through_ritual).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Maintains and transmits ritual forms encoding practical survival knowledge without receiving material benefits; members bear the burden of performance and preservation with no exit due to identity fusion with the guild's ritual role.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__competence_transmission_reading__mvic_d2, ossary_ferrymen_guild, payer,
    moderate, generational, identity_locked, regional).

% Gain adaptive capacity from practical survival knowledge embedded in ritual forms; they benefit from transmitted competence without bearing the cost of ritual maintenance.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__competence_transmission_reading__mvic_d2, diaspora_communities, beneficiary,
    organized, biographical, mobile, global).

% Maintain ritual forms but have lost the practical survival knowledge they once encoded; they bear the cost of empty performance while lacking adaptive benefits.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__competence_transmission_reading__mvic_d2, communities_losing_practical_content, payer,
    powerless, biographical, constrained, regional).

% Study the relationship between ritual form and practical content; they analyze transmission mechanisms without participating in ritual performance or bearing its costs.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__competence_transmission_reading__mvic_d2, ritual_scholars, observer,
    institutional, generational, analytical, global).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Coordinates the transmission of practical survival knowledge across generations through ritual forms that encode timing, resource management, family protocols, and adaptation strategies.
% TRANSFER_FUNCTION: Moves practical survival knowledge from communities that possess it to diaspora communities seeking adaptive capacity, mediated by ritual performance and the Ossary Ferrymen's Guild's maintenance of form.
% ABSENT_VOICES: Communities that have completely abandoned ritual forms would object to the claim that ritual is necessary for survival knowledge transmission; they are absent from the conversation because they operate outside the ritual framework.
% DISAPPEARANCE_RATIONALE: If the ritual constraint vanished overnight, communities would lose the coordinated mechanism for transmitting practical survival knowledge, leading to fragmented adaptation and loss of region-specific competencies; diaspora communities would lose a key source of adaptive capacity, while the Ossary Ferrymen's Guild would be liberated from identity-locked performance burdens.
% FOUNDING_PROBLEM: Early human communities faced catastrophic environmental shifts requiring rapid transmission of practical survival knowledge (e.g., flood timing, drought-resistant crops, kinship protocols) across generations without written records.
% FOUNDING_PROBLEM_CORROBORATION: Anthropologists and disaster preparedness specialists outside the beneficiary set attest that practical survival knowledge transmission remains a live problem in regions prone to recurrent catastrophes, and that ritual forms continue to play a role in encoding such knowledge where formal systems are absent or untrusted.
narrative_ontology:disappearance_verdict(catastrophe_memory_survival__competence_transmission_reading__mvic_d2, world_rearranges).
narrative_ontology:founding_problem_status(catastrophe_memory_survival__competence_transmission_reading__mvic_d2, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(catastrophe_memory_survival__competence_transmission_reading__mvic_d2, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(catastrophe_memory_survival__competence_transmission_reading__mvic_d2, 'none', 1).
narrative_ontology:epsilon_provenance(catastrophe_memory_survival__competence_transmission_reading__mvic_d2, 0.42, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(catastrophe_memory_survival__competence_transmission_reading__mvic_d2_tests).
:- end_tests(catastrophe_memory_survival__competence_transmission_reading__mvic_d2_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.42) because the constraint coordinates genuine knowledge transfer while imposing costs on those who maintain form without content. Suppression is low (0.28) because alternatives for knowledge transmission exist (e.g., written records, apprenticeship systems), though they are less accessible in catastrophically disrupted regions. Theater ratio is low (0.18) indicating the coordination function dominates over performative empty ritual. Accessibility collapse is moderate-high (0.62) as practical survival knowledge alternatives collapse in catastrophically isolated regions. Resistance is low-moderate (0.31) as the constraint faces little active opposition — most resistance comes from those who have abandoned ritual entirely.
 *
 * PERSPECTIVAL GAP:
 *   From the Ossary Ferrymen's Guild's perspective, the constraint is a burdensome identity-locked duty with no benefit. From diaspora communities' perspective, it is a valuable source of adaptive capacity. From communities losing practical content's perspective, it is a hollow obligation that drains resources without return. The engine computes these divergent experiences from the declared beneficiary/victim structure and exit options.
 *
 * DIRECTIONALITY LOGIC:
 *   The Ossary Ferrymen's Guild is identity-locked and bears the full cost of ritual maintenance without benefits (d near 1.0). Diaspora communities are mobile beneficiaries who gain adaptive capacity without costs (d near 0.0). Communities losing practical content are constrained payers who maintain form but lack content (d ~0.7). The structural asymmetry creates directional extraction: beneficiaries experience subsidy-like effects, victims experience amplified extraction, and identity-locked targets sit near full-target due to inability to exit.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint avoids pure extraction classification because it coordinates a genuine function (practical survival knowledge transmission) that benefits diaspora communities. However, it extracts through asymmetric burdens on the Ossary Ferrymen's Guild and communities that have lost practical content. This makes it a Tangled Rope: coordination and extraction are structurally intertwined, requiring active enforcement (via identity-locked ritual obligations) to maintain the knowledge transmission function.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    practical_vs_symbolic_knowledge_split,
    'To what extent does the ritual form separate practical survival knowledge from symbolic identity maintenance, and can the practical component be transmitted independently?',
    'Comparative studies of ritual forms in regions with and without written records, measuring knowledge retention in practical domains (e.g., agriculture, navigation) versus symbolic domains (e.g., myth, identity markers).',
    'If practical knowledge can be transmitted independently of ritual form, the constraint''s extractiveness decreases as the coordination function becomes less dependent on the specific ritual structure. If inseparable, the ritual form is necessary for practical knowledge transmission, supporting the current extraction level.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(practical_vs_symbolic_knowledge_split, empirical, 'Whether practical survival knowledge is structurally separable from symbolic ritual maintenance').

omega_variable(
    identity_locked_burden_assessment,
    'Is the Ossary Ferrymen''s Guild''s identity lock a adaptive response to catastrophe-prone environments or a maladaptive trap that persists after its original function fades?',
    'Longitudinal tracking of guild members'' well-being and adaptive capacity following exogenous shocks that reduce catastrophe frequency, compared to control groups in stable environments.',
    'If the identity lock is maladaptive, the constraint''s suppression and extractiveness increase over time as the burden becomes pure theatrical maintenance (moving toward Piton). If adaptive, the current structural asymmetry represents a functional response to environmental volatility.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(identity_locked_burden_assessment, conceptual, 'Whether the identity-locked burden on the Ossary Ferrymen''s Guild is adaptive or maladaptive').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(catastrophe_memory_survival__competence_transmission_reading__mvic_d2, 0, 50).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(cms_comp_tx_tr_t0, catastrophe_memory_survival__competence_transmission_reading__mvic_d2, theater_ratio, 0, 0.12).
narrative_ontology:measurement(cms_comp_tx_tr_t10, catastrophe_memory_survival__competence_transmission_reading__mvic_d2, theater_ratio, 10, 0.14).
narrative_ontology:measurement(cms_comp_tx_tr_t20, catastrophe_memory_survival__competence_transmission_reading__mvic_d2, theater_ratio, 20, 0.16).
narrative_ontology:measurement(cms_comp_tx_tr_t30, catastrophe_memory_survival__competence_transmission_reading__mvic_d2, theater_ratio, 30, 0.18).
narrative_ontology:measurement(cms_comp_tx_tr_t40, catastrophe_memory_survival__competence_transmission_reading__mvic_d2, theater_ratio, 40, 0.17).
narrative_ontology:measurement(cms_comp_tx_tr_t50, catastrophe_memory_survival__competence_transmission_reading__mvic_d2, theater_ratio, 50, 0.18).

% Extraction over time
narrative_ontology:measurement(cms_comp_tx_be_t0, catastrophe_memory_survival__competence_transmission_reading__mvic_d2, base_extractiveness, 0, 0.35).
narrative_ontology:measurement(cms_comp_tx_be_t10, catastrophe_memory_survival__competence_transmission_reading__mvic_d2, base_extractiveness, 10, 0.38).
narrative_ontology:measurement(cms_comp_tx_be_t20, catastrophe_memory_survival__competence_transmission_reading__mvic_d2, base_extractiveness, 20, 0.4).
narrative_ontology:measurement(cms_comp_tx_be_t30, catastrophe_memory_survival__competence_transmission_reading__mvic_d2, base_extractiveness, 30, 0.42).
narrative_ontology:measurement(cms_comp_tx_be_t40, catastrophe_memory_survival__competence_transmission_reading__mvic_d2, base_extractiveness, 40, 0.41).
narrative_ontology:measurement(cms_comp_tx_be_t50, catastrophe_memory_survival__competence_transmission_reading__mvic_d2, base_extractiveness, 50, 0.42).

% Suppression requirement over time
narrative_ontology:measurement(cms_comp_tx_su_t0, catastrophe_memory_survival__competence_transmission_reading__mvic_d2, suppression_requirement, 0, 0.22).
narrative_ontology:measurement(cms_comp_tx_su_t10, catastrophe_memory_survival__competence_transmission_reading__mvic_d2, suppression_requirement, 10, 0.24).
narrative_ontology:measurement(cms_comp_tx_su_t20, catastrophe_memory_survival__competence_transmission_reading__mvic_d2, suppression_requirement, 20, 0.26).
narrative_ontology:measurement(cms_comp_tx_su_t30, catastrophe_memory_survival__competence_transmission_reading__mvic_d2, suppression_requirement, 30, 0.28).
narrative_ontology:measurement(cms_comp_tx_su_t40, catastrophe_memory_survival__competence_transmission_reading__mvic_d2, suppression_requirement, 40, 0.27).
narrative_ontology:measurement(cms_comp_tx_su_t50, catastrophe_memory_survival__competence_transmission_reading__mvic_d2, suppression_requirement, 50, 0.28).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

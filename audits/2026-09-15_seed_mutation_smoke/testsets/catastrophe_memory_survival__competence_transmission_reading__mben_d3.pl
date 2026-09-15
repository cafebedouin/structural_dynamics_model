% ============================================================================
% CONSTRAINT STORY: catastrophe_memory_survival__competence_transmission_reading__mben_d3
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-01
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_catastrophe_memory_survival__competence_transmission_reading__mben_d3, []).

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
    narrative_ontology:stakeholder_secondary_role/3,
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
 *   constraint_id: catastrophe_memory_survival__competence_transmission_reading__mben_d3
 *   human_readable: Competence Transmission of Catastrophe Memory Ritual
 *   domain: social/religious
 *
 * SUMMARY:
 *   This reading interprets ritual as a mechanism for encoding and
 *   transmitting practical survival knowledge—timing of seasonal activities,
 *   resource management techniques, family coordination protocols, and
 *   adaptation strategies for environmental catastrophes. The constraint
 *   persists because communities that maintain the ritual form retain access
 *   to hard-won practical knowledge, while those that lose the ritual's
 *   practical content (while preserving symbolic form) become maladapted to
 *   local hazards. Diaspora communities benefit by gaining adaptive capacity
 *   through ritual participation, whereas tradition-bearing communities bear
 *   the cost of maintaining both ritual performance and practical knowledge
 *   transmission without direct compensation.
 *
 * KEY AGENTS:
 *   - diaspora_communities: Primary beneficiary (organized/powerful, arbitrage exit) — gains adaptive survival knowledge without bearing transmission costs
 *   - tradition_bearing_communities: Primary victim (organized/powerful, constrained exit) — bears cost of maintaining ritual and practical knowledge without surplus capture
 *   - vetterlein_custodial_trust: Institutional beneficiary (institutional, generational, arbitrage) — collects arrangement surplus through custodial oversight
 *   - ritual_practitioners: Secondary actor (moderate, biographical, constrained) — perform ritual and transmit knowledge, split between beneficiary and payer roles
 *   - external_observers: Analytical observer (analytical, civilizational, analytical) — study ritual as cultural adaptation mechanism
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(catastrophe_memory_survival__competence_transmission_reading__mben_d3, 0.35).
domain_priors:suppression_score(catastrophe_memory_survival__competence_transmission_reading__mben_d3, 0.15).
domain_priors:theater_ratio(catastrophe_memory_survival__competence_transmission_reading__mben_d3, 0.1).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(catastrophe_memory_survival__competence_transmission_reading__mben_d3, extractiveness, 0.35).
narrative_ontology:constraint_metric(catastrophe_memory_survival__competence_transmission_reading__mben_d3, suppression_requirement, 0.15).
narrative_ontology:constraint_metric(catastrophe_memory_survival__competence_transmission_reading__mben_d3, theater_ratio, 0.1).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(catastrophe_memory_survival__competence_transmission_reading__mben_d3, accessibility_collapse, 0.4).
narrative_ontology:constraint_metric(catastrophe_memory_survival__competence_transmission_reading__mben_d3, resistance, 0.05).

% --- Constraint claim ---
narrative_ontology:constraint_claim(catastrophe_memory_survival__competence_transmission_reading__mben_d3, rope).
narrative_ontology:human_readable(catastrophe_memory_survival__competence_transmission_reading__mben_d3, "Competence Transmission of Catastrophe Memory Ritual").
narrative_ontology:topic_domain(catastrophe_memory_survival__competence_transmission_reading__mben_d3, "social/religious").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(catastrophe_memory_survival__competence_transmission_reading__mben_d3, '1e01fe01-1f6e-4cc8-9090-ae641f8cba59').
narrative_ontology:cs_kernel_codification('1e01fe01-1f6e-4cc8-9090-ae641f8cba59', fixed_text).
narrative_ontology:cs_authority_grounding('1e01fe01-1f6e-4cc8-9090-ae641f8cba59', lineage).
narrative_ontology:cs_interpretation_layer_present('1e01fe01-1f6e-4cc8-9090-ae641f8cba59').
narrative_ontology:cs_reading_relation('1e01fe01-1f6e-4cc8-9090-ae641f8cba59', catastrophe_memory_survival__symbol_survival_reading__mben_d3, coexists_with).
narrative_ontology:cs_reading_relation('1e01fe01-1f6e-4cc8-9090-ae641f8cba59', catastrophe_memory_survival__hybrid_encoding_reading__mben_d3, influences).
narrative_ontology:cs_axiom('1e01fe01-1f6e-4cc8-9090-ae641f8cba59', foundational, practical_knowledge_is_rituals_core_survival_function).
narrative_ontology:cs_axiom_status(practical_knowledge_is_rituals_core_survival_function, holdable).
narrative_ontology:cs_axiom_grounding('1e01fe01-1f6e-4cc8-9090-ae641f8cba59', practical_knowledge_is_rituals_core_survival_function, empirically_contingent).
narrative_ontology:cs_axiom('1e01fe01-1f6e-4cc8-9090-ae641f8cba59', foundational, diaspora_participation_confers_adaptive_capacity_without_cost_transfer).
narrative_ontology:cs_axiom_status(diaspora_participation_confers_adaptive_capacity_without_cost_transfer, holdable).
narrative_ontology:cs_axiom_grounding('1e01fe01-1f6e-4cc8-9090-ae641f8cba59', diaspora_participation_confers_adaptive_capacity_without_cost_transfer, empirically_contingent).
narrative_ontology:cs_reference_frame('1e01fe01-1f6e-4cc8-9090-ae641f8cba59', ecological_adaptation_baseline).
narrative_ontology:cs_drift_state('1e01fe01-1f6e-4cc8-9090-ae641f8cba59', contemporary_diaspora_formation_era, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('1e01fe01-1f6e-4cc8-9090-ae641f8cba59', '').
narrative_ontology:cs_kernel_id(catastrophe_memory_survival__competence_transmission_reading__mben_d3, catastrophe_memory_survival).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(catastrophe_memory_survival__competence_transmission_reading__mben_d3, diaspora_communities).
narrative_ontology:constraint_victim(catastrophe_memory_survival__competence_transmission_reading__mben_d3, tradition_bearing_communities).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(catastrophe_memory_survival__competence_transmission_reading__mben_d3, vetterlein_custodial_trust).
narrative_ontology:constraint_beneficiary(catastrophe_memory_survival__competence_transmission_reading__mben_d3, ritual_practitioners).
narrative_ontology:constraint_victim(catastrophe_memory_survival__competence_transmission_reading__mben_d3, ritual_practitioners).
narrative_ontology:constraint_vindicates(catastrophe_memory_survival__competence_transmission_reading__mben_d3, practical_knowledge_survival_through_ritual).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Gain adaptive survival knowledge through ritual participation without bearing transmission costs; can apply knowledge across contexts to improve catastrophe resilience.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__competence_transmission_reading__mben_d3, diaspora_communities, beneficiary,
    organized, biographical, arbitrage, global).

% Bear the cost of maintaining ritual performance and practical knowledge transmission without capturing the surplus knowledge value; exit is constrained by embeddedness in local ecological knowledge systems.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__competence_transmission_reading__mben_d3, tradition_bearing_communities, payer,
    organized, biographical, constrained, local).

% Collects the arrangement's surplus through custodial oversight of ritual practice and knowledge transmission; bears none of the arrangement's costs.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__competence_transmission_reading__mben_d3, vetterlein_custodial_trust, beneficiary,
    institutional, generational, arbitrage, national).

% Perform ritual and transmit practical knowledge; benefit from knowledge receipt but bear performance costs, resulting in mixed beneficiary/payer positioning.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__competence_transmission_reading__mben_d3, ritual_practitioners, beneficiary,
    moderate, biographical, constrained, local).
narrative_ontology:stakeholder_secondary_role(catastrophe_memory_survival__competence_transmission_reading__mben_d3, ritual_practitioners, payer).

% Study ritual as a cultural adaptation mechanism for catastrophe survival; neither collect nor pay from the constraint's operation.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__competence_transmission_reading__mben_d3, external_observers, observer,
    analytical, civilizational, analytical, universal).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Solves the problem of transmitting complex, context-specific practical survival knowledge across generations where written records are insufficient and apprenticeship systems are limited by catastrophe frequency.
% TRANSFER_FUNCTION: Moves practical survival knowledge (timing, resource management, family protocols, adaptation strategies) from tradition-bearing communities to diaspora communities and ritual practitioners, while the Vetterlein Custodial Trust collects surplus value from the knowledge transmission process.
% ABSENT_VOICES: Communities that have lost both ritual form and practical content (fully assimilated or displaced) would object if present, as they lack access to the adaptive knowledge transmitted through the constraint but are not included in ritual participation networks.
% DISAPPEARANCE_RATIONALE: If the constraint vanished overnight, tradition-bearing communities would gradually lose practical survival knowledge as apprenticeship systems fail to replicate context-specific transmission, diaspora communities would lose access to adaptive knowledge reserves, and catastrophe resilience would decline until alternative knowledge systems (written records, institutional training) matured to fill the gap.
% FOUNDING_PROBLEM: Early human societies faced recurrent catastrophes (floods, droughts, volcanic events) where practical survival knowledge was critical but difficult to preserve due to low literacy, infrequent events, and the mortality of knowledgeable elders.
% FOUNDING_PROBLEM_CORROBORATION: Anthropologists specializing in disaster ecology and cultural transmission attest that the founding problem remains live in regions with high catastrophe frequency and limited written knowledge transmission, citing ongoing practical knowledge loss in communities that have abandoned ritual forms despite symbolic continuity.
narrative_ontology:disappearance_verdict(catastrophe_memory_survival__competence_transmission_reading__mben_d3, world_rearranges).
narrative_ontology:founding_problem_status(catastrophe_memory_survival__competence_transmission_reading__mben_d3, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(catastrophe_memory_survival__competence_transmission_reading__mben_d3, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(catastrophe_memory_survival__competence_transmission_reading__mben_d3, 'none', 1).
narrative_ontology:epsilon_provenance(catastrophe_memory_survival__competence_transmission_reading__mben_d3, 0.35, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(catastrophe_memory_survival__competence_transmission_reading__mben_d3_tests).
:- end_tests(catastrophe_memory_survival__competence_transmission_reading__mben_d3_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is moderate (0.35) because diaspora communities gain practical knowledge without proportional cost-bearing, while tradition-bearing communities incur opportunity costs in knowledge maintenance. Suppression is low (0.15) as ritual participation is largely voluntary and alternatives (written records, apprenticeships) persist, though practical knowledge decay creates soft pressure to continue. Theater ratio is low (0.10) indicating minimal performative detachment—ritual remains closely tied to practical transmission. Accessibility collapse is moderate (0.40) as some knowledge alternatives exist but are less effective for embodied, context-specific survival skills. Resistance is near-zero (0.05) as the constraint faces little active opposition; decay occurs through neglect rather than conflict.
 *
 * PERSPECTIVAL GAP:
 *   From the diaspora beneficiary seat, the constraint appears as near-pure coordination—gaining vital survival knowledge at low personal cost. From the tradition-bearing victim seat, the same structure feels like enforced extraction—bearing maintenance costs while others capture the knowledge value. The engine computes this divergence from declared structural data; the claimed rope type reflects the structural presence of both coordination (knowledge transmission) and asymmetric extraction (surplus capture by non-transmitters).
 *
 * DIRECTIONALITY LOGIC:
 *   Diaspora communities are structural beneficiaries (d ≈ 0.2): they gain adaptive survival knowledge through ritual participation while bearing minimal transmission costs. Tradition-bearing communities are structural victims (d ≈ 0.8): they bear the full cost of maintaining both ritual performance and practical knowledge transmission without capturing the surplus knowledge value. The Vetterlein Custodial Trust collects surplus but does not bear transmission costs, placing it near beneficiary end (d ≈ 0.15). Ritual practitioners have mixed roles: they benefit from knowledge receipt but pay performance costs, yielding near-symmetric directionality (d ≈ 0.5). Exit options reflect real-world constraints: diaspora communities can arbitrage knowledge across contexts; tradition-bearing communities face constrained exit due to embeddedness in local ecological knowledge systems; custodial trust has arbitrage exit via institutional mobility.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint avoids mandatrophy because its core function—practical knowledge transmission—remains instrumentally valuable. Unlike degraded institutions where performance outlives function, here the ritual's persistence is justified by ongoing adaptive utility. Diaspora communities actively seek participation for knowledge gain, and tradition-bearing communities continue transmission where ecological pressures persist, indicating the function has not atrophied. The low theater ratio confirms minimal theatrical maintenance relative to functional knowledge transfer.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    practical_vs_symbolic_degradation,
    'Does ritual participation degrade practical knowledge transmission over time as symbolic forms become detached from functional content?',
    'Longitudinal studies comparing practical knowledge retention in ritual-practicing vs. non-practicing communities facing identical environmental hazards, controlling for education and external knowledge access.',
    'If practical knowledge degrades despite ritual continuity, the constraint may function more as symbolic boundary maintenance (supporting symbol_survival_reading) than as practical knowledge transmission. If practical knowledge remains robust, this reading''s coordination-extraction balance is validated.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(practical_vs_symbolic_degradation, empirical, 'Whether ritual form becomes decoupled from practical survival knowledge over time').

omega_variable(
    vetterlein_trust_extraction_ambiguity,
    'Does the Vetterlein Custodial Trust''s surplus collection constitute extraction from tradition-bearing communities, or is it a coordination fee for maintaining ritual integrity?',
    'Financial audits of the Trust comparing operational costs (custodial oversight, ritual validation) against surplus collected, with benchmarking against comparable cultural preservation trusts.',
    'If surplus collection exceeds coordination costs by a significant margin, the Trust acts as an extractive beneficiary, reinforcing the competence_transmission_reading''s victim-beneficiary asymmetry. If surplus approximates costs, the Trust''s role is coordinative, potentially supporting hybrid_encoding_reading.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(vetterlein_trust_extraction_ambiguity, empirical, 'Whether the Vetterlein Custodial Trust''s surplus collection is extractive or coordinative').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(catastrophe_memory_survival__competence_transmission_reading__mben_d3, 0, 100).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(cata_tr_t0, catastrophe_memory_survival__competence_transmission_reading__mben_d3, theater_ratio, 0, 0.05).
narrative_ontology:measurement(cata_tr_t25, catastrophe_memory_survival__competence_transmission_reading__mben_d3, theater_ratio, 25, 0.08).
narrative_ontology:measurement(cata_tr_t50, catastrophe_memory_survival__competence_transmission_reading__mben_d3, theater_ratio, 50, 0.1).
narrative_ontology:measurement(cata_tr_t75, catastrophe_memory_survival__competence_transmission_reading__mben_d3, theater_ratio, 75, 0.09).
narrative_ontology:measurement(cata_tr_t100, catastrophe_memory_survival__competence_transmission_reading__mben_d3, theater_ratio, 100, 0.1).

% Extraction over time
narrative_ontology:measurement(cata_be_t0, catastrophe_memory_survival__competence_transmission_reading__mben_d3, base_extractiveness, 0, 0.25).
narrative_ontology:measurement(cata_be_t25, catastrophe_memory_survival__competence_transmission_reading__mben_d3, base_extractiveness, 25, 0.3).
narrative_ontology:measurement(cata_be_t50, catastrophe_memory_survival__competence_transmission_reading__mben_d3, base_extractiveness, 50, 0.35).
narrative_ontology:measurement(cata_be_t75, catastrophe_memory_survival__competence_transmission_reading__mben_d3, base_extractiveness, 75, 0.33).
narrative_ontology:measurement(cata_be_t100, catastrophe_memory_survival__competence_transmission_reading__mben_d3, base_extractiveness, 100, 0.35).

% Suppression requirement over time
narrative_ontology:measurement(cata_su_t0, catastrophe_memory_survival__competence_transmission_reading__mben_d3, suppression_requirement, 0, 0.1).
narrative_ontology:measurement(cata_su_t25, catastrophe_memory_survival__competence_transmission_reading__mben_d3, suppression_requirement, 25, 0.12).
narrative_ontology:measurement(cata_su_t50, catastrophe_memory_survival__competence_transmission_reading__mben_d3, suppression_requirement, 50, 0.15).
narrative_ontology:measurement(cata_su_t75, catastrophe_memory_survival__competence_transmission_reading__mben_d3, suppression_requirement, 75, 0.14).
narrative_ontology:measurement(cata_su_t100, catastrophe_memory_survival__competence_transmission_reading__mben_d3, suppression_requirement, 100, 0.15).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

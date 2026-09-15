% ============================================================================
% CONSTRAINT STORY: catastrophe_memory_survival__competence_transmission_reading__base_d3
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_catastrophe_memory_survival__competence_transmission_reading__base_d3, []).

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
 *   constraint_id: catastrophe_memory_survival__competence_transmission_reading__base_d3
 *   human_readable: Ritual as Practical Knowledge Transmission System
 *   domain: religious_studies/collective_memory/ritual_practice
 *
 * SUMMARY:
 *   This constraint models ritual as a system for encoding and transmitting
 *   practical survival knowledge (timing, resource management, family
 *   protocols, adaptation strategies) in catastrophically prone environments.
 *   The competence_transmission_reading views ritual primarily as a vehicle
 *   for functional knowledge transfer, where the constraint's persistence
 *   depends on active enforcement by ritual specialists to maintain practical
 *   content amid pressures toward symbolic simplification. Diaspora
 *   communities benefit from adaptive capacity gained through this knowledge,
 *   while displaced communities that lose practical content while maintaining
 *   ritual form bear the cost of increased vulnerability. The claimed type is
 *   tangled_rope due to the coordination function (preserving survival
 *   knowledge) combined with asymmetric extraction (beneficiaries vs.
 *   victims).
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(catastrophe_memory_survival__competence_transmission_reading__base_d3, 0.42).
domain_priors:suppression_score(catastrophe_memory_survival__competence_transmission_reading__base_d3, 0.28).
domain_priors:theater_ratio(catastrophe_memory_survival__competence_transmission_reading__base_d3, 0.18).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(catastrophe_memory_survival__competence_transmission_reading__base_d3, extractiveness, 0.42).
narrative_ontology:constraint_metric(catastrophe_memory_survival__competence_transmission_reading__base_d3, suppression_requirement, 0.28).
narrative_ontology:constraint_metric(catastrophe_memory_survival__competence_transmission_reading__base_d3, theater_ratio, 0.18).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(catastrophe_memory_survival__competence_transmission_reading__base_d3, accessibility_collapse, 0.35).
narrative_ontology:constraint_metric(catastrophe_memory_survival__competence_transmission_reading__base_d3, resistance, 0.22).

% --- Constraint claim ---
narrative_ontology:constraint_claim(catastrophe_memory_survival__competence_transmission_reading__base_d3, tangled_rope).
narrative_ontology:human_readable(catastrophe_memory_survival__competence_transmission_reading__base_d3, "Ritual as Practical Knowledge Transmission System").
narrative_ontology:topic_domain(catastrophe_memory_survival__competence_transmission_reading__base_d3, "religious_studies/collective_memory/ritual_practice").

domain_priors:requires_active_enforcement(catastrophe_memory_survival__competence_transmission_reading__base_d3).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(catastrophe_memory_survival__competence_transmission_reading__base_d3, '29edbcbc-f701-4e27-8db7-424c60815a76').
narrative_ontology:cs_kernel_codification('29edbcbc-f701-4e27-8db7-424c60815a76', distributed).
narrative_ontology:cs_authority_grounding('29edbcbc-f701-4e27-8db7-424c60815a76', practice).
narrative_ontology:cs_reading_relation('29edbcbc-f701-4e27-8db7-424c60815a76', catastrophe_memory_survival__symbol_survival_reading__base_d3, coexists_with).
narrative_ontology:cs_reading_relation('29edbcbc-f701-4e27-8db7-424c60815a76', catastrophe_memory_survival__hybrid_encoding_reading__base_d3, influences).
narrative_ontology:cs_axiom('29edbcbc-f701-4e27-8db7-424c60815a76', foundational, practical_knowledge_is_primary_survival_function).
narrative_ontology:cs_axiom_status(practical_knowledge_is_primary_survival_function, holdable).
narrative_ontology:cs_axiom_grounding('29edbcbc-f701-4e27-8db7-424c60815a76', practical_knowledge_is_primary_survival_function, empirically_contingent).
narrative_ontology:cs_created_at('29edbcbc-f701-4e27-8db7-424c60815a76', '').
narrative_ontology:cs_kernel_id(catastrophe_memory_survival__competence_transmission_reading__base_d3, catastrophe_memory_survival).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(catastrophe_memory_survival__competence_transmission_reading__base_d3, diaspora_communities).
narrative_ontology:constraint_victim(catastrophe_memory_survival__competence_transmission_reading__base_d3, displaced_communities_losing_practical_content).
narrative_ontology:constraint_vindicates(catastrophe_memory_survival__competence_transmission_reading__base_d3, practical_knowledge_is_essential_for_survival_in_catastrophic_contexts).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Gain adaptive capacity through access to transmitted practical survival knowledge (e.g., famine-response timing, water-source identification, kinship-based resource pooling) encoded in ritual practice, enabling resilience in new environments despite displacement.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__competence_transmission_reading__base_d3, diaspora_communities, beneficiary,
    moderate, generational, mobile, global).

% Maintain ritual forms but lose embedded practical survival knowledge due to disruption of intergenerational transmission; experience increased vulnerability to environmental stressors despite apparent cultural continuity.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__competence_transmission_reading__base_d3, displaced_communities_losing_practical_content, payer,
    powerless, biographical, identity_locked, global).

% Responsible for encoding and transmitting practical survival knowledge within ritual forms; face pressure to simplify or symbolize knowledge due to transmission breakdowns, yet lack authority to enforce full practical content retention.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__competence_transmission_reading__base_d3, ritual_specialists_elders, agenda_setter,
    organized, generational, constrained, regional).

% Study ritual practices to discern embedded practical knowledge; often prioritize symbolic interpretation over functional analysis due to disciplinary training and methodological constraints.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__competence_transmission_reading__base_d3, academic_observers, observer,
    analytical, immediate, analytical, global).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Solves the problem of preserving and transmitting complex, context-specific survival knowledge across generations in catastrophically prone environments where written records are unreliable or absent.
% TRANSFER_FUNCTION: Moves practical survival knowledge (timing, resource management, family protocols, adaptation strategies) from elder knowledge-holders to younger community members through embodied ritual practice, with diaspora communities benefiting from adaptive insights while displaced communities bear the cost of knowledge loss.
% ABSENT_VOICES: Displaced communities that have lost practical content while maintaining ritual form would object if present; they are often excluded from cultural preservation discussions that prioritize symbolic continuity over functional efficacy.
% DISAPPEARANCE_RATIONALE: If the ritual-based transmission of practical survival knowledge vanished overnight, communities would lose adaptive capacity to environmental stressors, leading to increased mortality and social disruption in catastrophically exposed regions; diaspora communities would lose a key resilience resource, while displaced groups would face heightened vulnerability despite cultural continuity.
% FOUNDING_PROBLEM: How to preserve and transmit life-critical practical survival knowledge across generations in the absence of reliable writing or external records, especially in environments prone to catastrophic disruption.
% FOUNDING_PROBLEM_CORROBORATION: Disaster response agencies and environmental psychologists attest that practical knowledge transmission through embodied practice remains a live problem in climate-vulnerable regions; academic literature outside the benefiting parties (e.g., studies on indigenous disaster resilience) corroborates the ongoing relevance of this challenge.
narrative_ontology:disappearance_verdict(catastrophe_memory_survival__competence_transmission_reading__base_d3, world_rearranges).
narrative_ontology:founding_problem_status(catastrophe_memory_survival__competence_transmission_reading__base_d3, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(catastrophe_memory_survival__competence_transmission_reading__base_d3, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(catastrophe_memory_survival__competence_transmission_reading__base_d3, 'none', 1).
narrative_ontology:epsilon_provenance(catastrophe_memory_survival__competence_transmission_reading__base_d3, 0.42, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(catastrophe_memory_survival__competence_transmission_reading__base_d3_tests).
:- end_tests(catastrophe_memory_survival__competence_transmission_reading__base_d3_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.42) because while practical knowledge transmission provides real adaptive benefits, the constraint also extracts effort and attention from communities maintaining ritual forms without gaining equivalent practical utility. Suppression is low (0.28) because alternatives to ritual-based knowledge transmission (e.g., written records, digital archives) exist but are often inaccessible or distrusted in the target contexts. Theater ratio is low (0.18) indicating most ritual activity retains functional practical knowledge rather than being purely performative. Accessibility collapse (0.35) reflects that while some alternatives exist, they are not widely adopted or trusted in the communities served. Resistance (0.22) is low because the constraint aligns with community survival interests, though transmission breakdowns cause friction.
 *
 * PERSPECTIVAL GAP:
 *   The beneficiary and payer seats experience different constraint types: diaspora communities may perceive the arrangement as rope-like coordination providing net benefits, while displaced communities losing practical content experience it as snare-like extraction due to identity-locked exit and misaligned costs/benefits. The engine computes this divergence from structural data — beneficiaries derive low directionality (damped effective extraction), victims high directionality (amplified effective extraction).
 *
 * DIRECTIONALITY LOGIC:
 *   Diaspora communities are beneficiaries (low d) as they gain adaptive capacity without bearing transmission costs. Displaced communities losing practical content are victims (high d) as they invest in ritual practice but lose embedded survival knowledge, increasing vulnerability. Ritual specialists are agenda_setters with moderate power and constrained exit options, attempting to maintain practical content amid transmission challenges. Academic observers have analytical exit options and study the system without direct involvement.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint avoids mislabeling coordination as pure extraction by maintaining both a genuine coordination function (preserving practical survival knowledge) and asymmetric extraction (some benefit, some pay through the same structure). The requiring active enforcement flag is critical: without active maintenance by ritual specialists, practical knowledge would degrade due to transmission pressures, making enforcement necessary to sustain the coordination-extraction balance. This prevents misclassification as a pure snare (which would lack coordination) or a pure rope (which would lack asymmetric costs).
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    practical_vs_symbolic_knowledge_balance,
    'What is the actual balance between practical survival knowledge and symbolic identity content in the ritual forms under study, and how does this balance affect the constraint''s extractiveness?',
    'Ethnographic fieldwork comparing ritual practices in disaster-resilient communities versus those experiencing knowledge loss, using cognitive task analysis to isolate practical knowledge components.',
    'If practical knowledge constitutes a minor fraction of ritual content, the constraint''s effective extraction may be higher than modeled due to misaligned effort/benefit ratios; if substantial, the coordination function is stronger relative to extraction.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(practical_vs_symbolic_knowledge_balance, empirical, 'Balancing practical and symbolic knowledge in ritual transmission').

omega_variable(
    transmission_mechanism_fidelity,
    'How faithfully is practical survival knowledge transmitted through ritual embodiment, and what factors cause degradation or transformation of the embedded content over time?',
    'Longitudinal studies tracking knowledge transfer in ritual apprenticeships, combined with experimental archaeology testing the efficacy of transmitted procedures in simulated catastrophic scenarios.',
    'Low transmission fidelity would increase effective extraction as communities bear costs of maintaining forms without gaining proportional practical benefits; high fidelity supports the coordination-extraction balance of the tangled_rope classification.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(transmission_mechanism_fidelity, empirical, 'Fidelity of practical knowledge transmission through ritual embodiment').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(catastrophe_memory_survival__competence_transmission_reading__base_d3, 0, 50).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(cata_tr_t0, catastrophe_memory_survival__competence_transmission_reading__base_d3, theater_ratio, 0, 0.1).
narrative_ontology:measurement(cata_tr_t10, catastrophe_memory_survival__competence_transmission_reading__base_d3, theater_ratio, 10, 0.12).
narrative_ontology:measurement(cata_tr_t20, catastrophe_memory_survival__competence_transmission_reading__base_d3, theater_ratio, 20, 0.14).
narrative_ontology:measurement(cata_tr_t30, catastrophe_memory_survival__competence_transmission_reading__base_d3, theater_ratio, 30, 0.16).
narrative_ontology:measurement(cata_tr_t40, catastrophe_memory_survival__competence_transmission_reading__base_d3, theater_ratio, 40, 0.17).
narrative_ontology:measurement(cata_tr_t50, catastrophe_memory_survival__competence_transmission_reading__base_d3, theater_ratio, 50, 0.18).

% Extraction over time
narrative_ontology:measurement(cata_be_t0, catastrophe_memory_survival__competence_transmission_reading__base_d3, base_extractiveness, 0, 0.25).
narrative_ontology:measurement(cata_be_t10, catastrophe_memory_survival__competence_transmission_reading__base_d3, base_extractiveness, 10, 0.3).
narrative_ontology:measurement(cata_be_t20, catastrophe_memory_survival__competence_transmission_reading__base_d3, base_extractiveness, 20, 0.35).
narrative_ontology:measurement(cata_be_t30, catastrophe_memory_survival__competence_transmission_reading__base_d3, base_extractiveness, 30, 0.38).
narrative_ontology:measurement(cata_be_t40, catastrophe_memory_survival__competence_transmission_reading__base_d3, base_extractiveness, 40, 0.4).
narrative_ontology:measurement(cata_be_t50, catastrophe_memory_survival__competence_transmission_reading__base_d3, base_extractiveness, 50, 0.42).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(catastrophe_memory_survival__competence_transmission_reading__base_d3, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

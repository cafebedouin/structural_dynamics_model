% ============================================================================
% CONSTRAINT STORY: catastrophe_memory_survival__competence_transmission_reading__mpvic_d1
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-13
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_catastrophe_memory_survival__competence_transmission_reading__mpvic_d1, []).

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
 *   constraint_id: catastrophe_memory_survival__competence_transmission_reading__mpvic_d1
 *   human_readable: Ritual as Competence Transmission Mechanism
 *   domain: religious_studies/collective_memory/ritual_practice
 *
 * SUMMARY:
 *   Ritual functions as a mechanism for encoding and transmitting practical
 *   survival knowledge — including timing of seasonal activities, resource
 *   management techniques, family safety protocols, and environmental
 *   adaptation strategies. This reading views the constraint as primarily
 *   coordinative, with moderate extraction falling on adolescents who bear
 *   the learning burden without direct benefit, while diaspora communities
 *   gain adaptive capacity. The claim of 'rope' reflects the structural
 *   coordination function, while the metrics describe observed operation
 *   where some extraction occurs due to identity-locked transmission demands.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(catastrophe_memory_survival__competence_transmission_reading__mpvic_d1, 0.45).
domain_priors:suppression_score(catastrophe_memory_survival__competence_transmission_reading__mpvic_d1, 0.3).
domain_priors:theater_ratio(catastrophe_memory_survival__competence_transmission_reading__mpvic_d1, 0.1).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(catastrophe_memory_survival__competence_transmission_reading__mpvic_d1, extractiveness, 0.45).
narrative_ontology:constraint_metric(catastrophe_memory_survival__competence_transmission_reading__mpvic_d1, suppression_requirement, 0.3).
narrative_ontology:constraint_metric(catastrophe_memory_survival__competence_transmission_reading__mpvic_d1, theater_ratio, 0.1).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(catastrophe_memory_survival__competence_transmission_reading__mpvic_d1, accessibility_collapse, 0.2).
narrative_ontology:constraint_metric(catastrophe_memory_survival__competence_transmission_reading__mpvic_d1, resistance, 0.15).

% --- Constraint claim ---
narrative_ontology:constraint_claim(catastrophe_memory_survival__competence_transmission_reading__mpvic_d1, rope).
narrative_ontology:human_readable(catastrophe_memory_survival__competence_transmission_reading__mpvic_d1, "Ritual as Competence Transmission Mechanism").
narrative_ontology:topic_domain(catastrophe_memory_survival__competence_transmission_reading__mpvic_d1, "religious_studies/collective_memory/ritual_practice").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(catastrophe_memory_survival__competence_transmission_reading__mpvic_d1, '9e13d896-b91b-4640-8b35-df7aa51464a3').
narrative_ontology:cs_kernel_codification('9e13d896-b91b-4640-8b35-df7aa51464a3', fixed_text).
narrative_ontology:cs_authority_grounding('9e13d896-b91b-4640-8b35-df7aa51464a3', lineage).
narrative_ontology:cs_interpretation_layer_present('9e13d896-b91b-4640-8b35-df7aa51464a3').
narrative_ontology:cs_reading_relation('9e13d896-b91b-4640-8b35-df7aa51464a3', catastrophe_memory_survival__symbol_survival_reading__mpvic_d1, coexists_with).
narrative_ontology:cs_reading_relation('9e13d896-b91b-4640-8b35-df7aa51464a3', catastrophe_memory_survival__hybrid_encoding_reading__mpvic_d1, influences).
narrative_ontology:cs_axiom('9e13d896-b91b-4640-8b35-df7aa51464a3', foundational, practical_knowledge_is_primary_survival_function).
narrative_ontology:cs_axiom_status(practical_knowledge_is_primary_survival_function, holdable).
narrative_ontology:cs_axiom_grounding('9e13d896-b91b-4640-8b35-df7aa51464a3', practical_knowledge_is_primary_survival_function, empirically_contingent).
narrative_ontology:cs_axiom('9e13d896-b91b-4640-8b35-df7aa51464a3', secondary, transmission_burden_is_justified_by_survival_utility).
narrative_ontology:cs_axiom_status(transmission_burden_is_justified_by_survival_utility, holdable).
narrative_ontology:cs_axiom_grounding('9e13d896-b91b-4640-8b35-df7aa51464a3', transmission_burden_is_justified_by_survival_utility, instrumental).
narrative_ontology:cs_created_at('9e13d896-b91b-4640-8b35-df7aa51464a3', '').
narrative_ontology:cs_kernel_id(catastrophe_memory_survival__competence_transmission_reading__mpvic_d1, catastrophe_memory_survival).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(catastrophe_memory_survival__competence_transmission_reading__mpvic_d1, diaspora_communities).
narrative_ontology:constraint_victim(catastrophe_memory_survival__competence_transmission_reading__mpvic_d1, adolescents).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Adolescents bear the cost of mastering complex survival protocols before adulthood. They receive no direct benefits from the transmission burden and cannot exit the learning requirement due to identity fusion with the group's survival narrative.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__competence_transmission_reading__mpvic_d1, adolescents, payer,
    powerless, biographical, identity_locked, local).

% Diaspora communities gain adaptive capacity through transmitted practical knowledge (timing, resource management, family protocols). They benefit from the constraint without administering it, as the knowledge enhances their resilience in new environments.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__competence_transmission_reading__mpvic_d1, diaspora_communities, beneficiary,
    moderate, generational, mobile, global).

% Elders administer the ritual transmission process, setting the curriculum and enforcing participation. They do not extract direct material benefits but gain status and authority through their role as knowledge keepers.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__competence_transmission_reading__mpvic_d1, elders, agenda_setter,
    organized, generational, constrained, local).

% Anthropologists observe and document the ritual's encoding of practical survival knowledge. They analyze its function without participating in or benefiting from the transmission mechanism.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__competence_transmission_reading__mpvic_d1, anthropologists, observer,
    analytical, generational, analytical, global).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Coordinates the reliable transmission of practical survival knowledge across generations, ensuring critical adaptation strategies (timing, resource management, family protocols) are preserved and applied.
% TRANSFER_FUNCTION: Transfers practical survival knowledge from elders to adolescents, encoding timing, resource management, family protocols, and adaptation strategies into ritual practice.
% ABSENT_VOICES: Adolescents who question the relevance of specific protocols would object if present; they are often silenced by identity-locked expectations to uphold tradition without critique.
% DISAPPEARANCE_RATIONALE: If the ritual transmission mechanism vanished overnight, adolescents would lack structured guidance on survival-critical practices, leading to increased vulnerability during resource scarcity or environmental shifts. Diaspora communities would lose a key adaptive tool, while elders would lose their role as knowledge authorities.
% FOUNDING_PROBLEM: Early human groups faced high mortality from failing to transmit time-sensitive survival knowledge (e.g., seasonal foraging cycles, poison avoidance, shelter construction) across generations, especially during periods of disruption or migration.
% FOUNDING_PROBLEM_CORROBORATION: Archaeologists and paleoecologists attest that knowledge gaps in adolescent competence correlate with increased mortality in prehistoric and traditional societies, based on settlement patterns and tool assemblages outside the benefiting elder set.
narrative_ontology:disappearance_verdict(catastrophe_memory_survival__competence_transmission_reading__mpvic_d1, world_rearranges).
narrative_ontology:founding_problem_status(catastrophe_memory_survival__competence_transmission_reading__mpvic_d1, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(catastrophe_memory_survival__competence_transmission_reading__mpvic_d1, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(catastrophe_memory_survival__competence_transmission_reading__mpvic_d1, 'none', 1).
narrative_ontology:epsilon_provenance(catastrophe_memory_survival__competence_transmission_reading__mpvic_d1, 0.45, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(catastrophe_memory_survival__competence_transmission_reading__mpvic_d1_tests).
:- end_tests(catastrophe_memory_survival__competence_transmission_reading__mpvic_d1_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.45) because while the constraint coordinates vital knowledge transfer, adolescents bear significant opportunity costs in mastering protocols that may not always align with immediate survival needs. Suppression is low (0.3) as exit is primarily identity-locked rather than coercively enforced — departure is rare due to internalized belief in the knowledge's necessity, not external punishment. Theater ratio is low (0.1) indicating the ritual's functional knowledge transmission dominates over performative elements. Measurements show gradual increase in extractiveness as ritual becomes more formalized, then slight decline as adaptive flexibility is reintroduced.
 *
 * PERSPECTIVAL GAP:
 *   From the adolescent perspective, the constraint feels like an imposed burden with delayed or diffuse benefits, creating a sense of extraction. From the elder perspective, it is a meaningful role in preserving group survival through knowledge transfer. From the diaspora community perspective, it is a valuable adaptive resource they benefit from without direct participation costs. These divergent experiences arise from the same structural arrangement due to differing directionalities.
 *
 * DIRECTIONALITY LOGIC:
 *   Adolescents are structural targets (high d): they bear the cost of learning complex protocols before adulthood, receive no direct benefits, and are identity-locked into accepting the transmission as necessary for group survival. Elders are agenda-setters with moderate d: they administer the process but gain mainly status and authority, not material extraction. Diaspora communities are beneficiaries (low d): they gain adaptive capacity from the knowledge without running the transmission system. The identity-locked exit for adolescents increases their effective extraction burden despite moderate base ε, as they cannot easily exit the learning requirement.
 *
 * MANDATROPHY ANALYSIS:
 *   The arrangement has not suffered mandatrophy because the practical knowledge it transmits remains relevant to survival challenges. The knowledge continues to solve real coordination problems (e.g., avoiding poisoning, timing harvests), so the constraint persists due to ongoing function rather than inertia. If the knowledge became obsolete, the ritual might degrade into a piton, but currently it maintains functional utility.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    knowledge_obsolescence_risk,
    'Is the practical survival knowledge transmitted by the ritual at risk of obsolescence due to rapid environmental change, potentially turning the constraint into extractive theatre?',
    'Longitudinal studies tracking the alignment between transmitted knowledge and actual survival outcomes in changing climates, combined with elder observations of knowledge relevance.',
    'If knowledge becomes obsolete but transmission persists due to identity-locked expectations, the constraint would shift from rope to piton as maintenance becomes theatrical. If knowledge remains adaptive, the coordinative function persists.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(knowledge_obsolescence_risk, empirical, 'Risk of practical knowledge obsolescence undermining the constraint''s coordination function').

omega_variable(
    identity_locked_burden_amplification,
    'Does the identity-locked nature of adolescent participation amplify the effective extraction burden beyond what base extractiveness suggests?',
    'Comparative studies of knowledge transmission in identity-locked vs. voluntary learning contexts, measuring opportunity costs and retention of practical skills under both conditions.',
    'If identity lock significantly amplifies burden, the effective extraction (χ) for adolescents is higher than base ε indicates, potentially shifting per-seat classification toward snare-like dynamics for this group despite the constraint''s overall rope classification.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(identity_locked_burden_amplification, empirical, 'Whether identity lock increases the effective cost of knowledge transmission for adolescents').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(catastrophe_memory_survival__competence_transmission_reading__mpvic_d1, 0, 50).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(cata_tr_t0, catastrophe_memory_survival__competence_transmission_reading__mpvic_d1, theater_ratio, 0, 0.05).
narrative_ontology:measurement(cata_tr_t10, catastrophe_memory_survival__competence_transmission_reading__mpvic_d1, theater_ratio, 10, 0.06).
narrative_ontology:measurement(cata_tr_t20, catastrophe_memory_survival__competence_transmission_reading__mpvic_d1, theater_ratio, 20, 0.08).
narrative_ontology:measurement(cata_tr_t30, catastrophe_memory_survival__competence_transmission_reading__mpvic_d1, theater_ratio, 30, 0.1).
narrative_ontology:measurement(cata_tr_t40, catastrophe_memory_survival__competence_transmission_reading__mpvic_d1, theater_ratio, 40, 0.11).
narrative_ontology:measurement(cata_tr_t50, catastrophe_memory_survival__competence_transmission_reading__mpvic_d1, theater_ratio, 50, 0.1).

% Extraction over time
narrative_ontology:measurement(cata_be_t0, catastrophe_memory_survival__competence_transmission_reading__mpvic_d1, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(cata_be_t10, catastrophe_memory_survival__competence_transmission_reading__mpvic_d1, base_extractiveness, 10, 0.35).
narrative_ontology:measurement(cata_be_t20, catastrophe_memory_survival__competence_transmission_reading__mpvic_d1, base_extractiveness, 20, 0.4).
narrative_ontology:measurement(cata_be_t30, catastrophe_memory_survival__competence_transmission_reading__mpvic_d1, base_extractiveness, 30, 0.45).
narrative_ontology:measurement(cata_be_t40, catastrophe_memory_survival__competence_transmission_reading__mpvic_d1, base_extractiveness, 40, 0.47).
narrative_ontology:measurement(cata_be_t50, catastrophe_memory_survival__competence_transmission_reading__mpvic_d1, base_extractiveness, 50, 0.45).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(catastrophe_memory_survival__competence_transmission_reading__mpvic_d1, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
